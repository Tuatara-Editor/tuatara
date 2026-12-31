;;;; test/rimu-operations.lisp --- Rimu's marks and operations, the trash, and rename-formatted.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test rimu-operations
  :description "In a rimu list, m u U t mark, d marks for deletion and x puts those in the trash. C copies and
R moves the marked or the one on the line to the other list's directory or a name asked for, asking
before replacing (the old to the trash). D puts in the trash (the freedesktop.org one, with its
.trashinfo), C-u D deletes for good; + makes directories. rename-formatted gives files formatted
names, their headers written and saved, visiting buffers following.")

(defmacro with-operations-tree ((directory) &body body)
  "Run BODY with DIRECTORY a new directory holding a.txt, b.txt, sub/ with
c.txt, and link to a.txt, and a trash of its own (XDG_DATA_HOME in it), no
drive's trash seen (no drive mounted, as far as the trash knows), so that
emptying the trash never reaches a real one."
  (let ((old (gensym "OLD")))
    `(with-test-directory (,directory)
       (alexandria:write-string-into-file "alpha" (merge-pathnames "a.txt" ,directory))
       (alexandria:write-string-into-file "beta" (merge-pathnames "b.txt" ,directory))
       (ensure-directories-exist (merge-pathnames "sub/" ,directory))
       (alexandria:write-string-into-file "gamma" (merge-pathnames "sub/c.txt" ,directory))
       (sb-posix:chmod (namestring (merge-pathnames "b.txt" ,directory)) #o640)
       (sb-posix:symlink "a.txt" (namestring (merge-pathnames "link" ,directory)))
       (let ((,old (sb-posix:getenv "XDG_DATA_HOME")))
         (sb-posix:setenv "XDG_DATA_HOME" (namestring (merge-pathnames "data/" ,directory)) 1)
         (unwind-protect (let ((tuatara.defaults::*mounts-file* (namestring (merge-pathnames "no-drives" ,directory))))
                           ,@body)
           (if ,old (sb-posix:setenv "XDG_DATA_HOME" ,old 1) (sb-posix:unsetenv "XDG_DATA_HOME")))))))

(defun ops-session (directory keys &key (width 120) (height 20))
  "A session listing DIRECTORY with the preview off, typing KEYS, and waiting
for rimu's operations to finish. Returns the frontend and the editor."
  (let ((tuatara-user:*rimu-preview* nil))
    (multiple-value-prog1 (rimu-session directory keys :width width :height height)
      (loop repeat 200 while (find-if #'tuatara.defaults::rimu-operation-p tuatara.runtime:*jobs*) do (sleep 0.02)))))

(defun laid-out-again ()
  "A step of OPS-SESSION's keys that waits for the list laid out again on a
thread of its own, say after I, and has the editor show it before the keys
that follow: typed ahead, they would find the list as it was."
  (lambda ()
    (let ((job (tuatara.buffer:buffer-local (tuatara.command:current-buffer) 'tuatara.defaults::rimu-job)))
      (when job
        (sb-thread:join-thread (tuatara.defaults::rimu-job-thread job) :default nil :timeout 10))
      (tuatara.defaults::rimu-tick tuatara.command:*editor*))))

(defun asked-then (keys answer)
  "KEYS, then ANSWER typed once a job has handed the editor a question to put
\(ASK-ON-EDITOR): a list of keys for OPS-SESSION."
  (list keys
        (lambda () (tuatara.runtime:wait-until (lambda () tuatara.command::*actions-from-threads*) 10))
        answer))

(defun here (directory name)
  "The file NAME in DIRECTORY, a pathname."
  (merge-pathnames name directory))

(define-modal-test (rimu-operations marks)
  (with-operations-tree (dir)
    ;; m marks and goes on, u unmarks, d marks for deletion; the first column says which
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m m d")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) lines))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) lines))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "D " l) (search "link" l))) lines))))
    ;; the marking keys are those of every list: a count marks as many, a negative one going up
    (is eq 'tuatara.defaults::list-mark-entry
        (tuatara.command:lookup-key tuatara.defaults::*rimu-keymap* (tuatara.frontend:parse-key-sequence "m")))
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET C-u 2 m C-u - 1 u")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) lines))
        (false (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) lines))))
    ;; t turns marks about, U takes them all away; marks stay while the list is read again
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m t")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (false (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) lines))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) lines))))
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m r")
      (declare (ignore f))
      (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) (rimu-lines editor))))
    ;; marked for deletion, read again (r lays it out anew), then unmarked: no longer in that mark's colour
    (let ((f (ops-session dir "g f a . t x t RET d r k u")))
      (let ((row (loop for row from 0 below 20
                       when (search "a.txt" (tuatara.frontend.fake:fake-screen-line f row)) return row)))
        (true row)
        (false (find :list-deletion (aref (tuatara.frontend.fake:fake-spans f) row)
                     :key (lambda (span) (let ((face (third span))) (if (listp face) (first face) face)))))))
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m m U")
      (true (tuatara.frontend.fake:fake-frame-showing f "2 marks taken away"))
      (false (find-if (lambda (l) (uiop:string-prefix-p "> " l)) (rimu-lines editor))))
    ;; a mark of another kind a command gives (a package's M): its own colour, passed over by t,
    ;; and the entries chosen by it
    (multiple-value-bind (f editor)
        (ops-session dir (list "g f a . t x t RET" (lambda () (tuatara.defaults::rimu-mark-and-go-on #\M)) "t"))
      (let ((lines (rimu-lines editor))
            (row (loop for row from 0 below 20
                       when (search "a.txt" (tuatara.frontend.fake:fake-screen-line f row))
                       return row)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "M " l) (search "a.txt" l))) lines))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) lines))
        (true (find :list-marked-other (aref (tuatara.frontend.fake:fake-spans f) row)
                    :key (lambda (span) (let ((face (third span))) (if (listp face) (first face) face)))))
        (is equal (list (tuatara.io:native (merge-pathnames "a.txt" dir)))
            (tuatara.defaults::rimu-chosen-paths (session-buffer editor) :mark #\M))))))

(define-test (rimu-operations marks-across-directories)
  (with-operations-tree (dir)
    ;; a mark stays with its file while the list goes elsewhere; the header says how many
    ;; are marked in other directories; the operations take them all, saying where
    (multiple-value-bind (f editor)
        (ops-session dir "g f a . t x t RET m g f s u b RET RET g f c . t x t RET m" :width 140)
      (true (tuatara.frontend.fake:fake-frame-showing f "1 marked in other directories"))
      (is equal
          (list (tuatara.io:native (merge-pathnames "sub/c.txt" dir)) (tuatara.io:native (merge-pathnames "a.txt" dir)))
          (tuatara.defaults::rimu-chosen-paths (session-buffer editor)))
      ;; or only those of the directory shown
      (is equal (list (tuatara.io:native (merge-pathnames "sub/c.txt" dir)))
          (tuatara.defaults::rimu-chosen-paths (session-buffer editor) :here-only t)))
    (multiple-value-bind (f editor)
        (ops-session dir "g f a . t x t RET m g f s u b RET RET g f c . t x t RET m h" :width 140)
      (declare (ignore f))
      (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) (rimu-lines editor))))
    (let ((f (ops-session dir "g f a . t x t RET m g f s u b RET RET g f c . t x t RET m C" :width 400)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Copy 2 files to:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "They are in 2 directories.")))
    ;; U takes away every mark, here and in the other directories, and the line saying so goes
    (multiple-value-bind (f editor)
        (ops-session dir "g f a . t x t RET m g f s u b RET RET U" :width 140)
      (true (tuatara.frontend.fake:fake-frame-showing f "1 mark taken away"))
      (false (search "marked in other directories" (session-text editor)))
      (is equal nil (tuatara.defaults::rimu-marked-elsewhere (session-buffer editor))))))

(define-test (rimu-operations marks-looked-at-off-the-editor-thread)
  ;; a copy of many files marked in another directory: whether each is still there, and whether it
  ;; would go onto itself through a link, are looked at off the editor's thread; the names there
  ;; already asked about all the same
  (with-operations-tree (dir)
    (let ((there (namestring (ensure-directories-exist (here dir "there/"))))
          (many (ensure-directories-exist (here dir "many/")))
          (editor-thread sb-thread:*current-thread*)
          (on-editor 0)
          (looked 0))
      (dotimes (i 300)
        (alexandria:write-string-into-file "x" (here many (format nil "f~d.txt" i))))
      (alexandria:write-string-into-file "old" (here there "f0.txt"))
      (flet ((note (function &rest arguments)
               (unless (equal (rest arguments) '(:follow nil))
                 (incf looked)
                 (when (eq sb-thread:*current-thread* editor-thread) (incf on-editor)))
               (apply function arguments)))
        (dolist (name '(tuatara.defaults::rimu-mark-still-there-p tuatara.defaults::rimu-itself-p))
          (sb-int:encapsulate name 'off-the-editor #'note)))
      (unwind-protect
           (let ((f (ops-session dir
                                 (cons (lambda ()
                                         (dotimes (i 300)
                                           (tuatara.defaults::rimu-put-mark
                                            (tuatara.command:current-buffer)
                                            (tuatara.io:native (here many (format nil "f~d.txt" i))) #\>)))
                                       (asked-then (format nil "C C-a C-k ~a C-j" (rimu-typed there)) "n RET"))
                                 :width 200)))
             (true (tuatara.frontend.fake:fake-frame-showing f "Replace f0.txt?"))
             (true (tuatara.frontend.fake:fake-frame-showing f "Copied 299 files to"))
             (true (> looked 300))
             (is = 0 on-editor))
        (dolist (name '(tuatara.defaults::rimu-mark-still-there-p tuatara.defaults::rimu-itself-p))
          (sb-int:unencapsulate name 'off-the-editor))))))

(define-test (rimu-operations marks-elsewhere-said)
  (with-operations-tree (dir)
    (alexandria:write-string-into-file "sub beta" (here dir "sub/b.txt"))
    ;; the line counts only the files marked (>) still there: one marked for deletion is not counted
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET d g f s u b RET RET" :width 140)
      (declare (ignore f))
      (false (search "marked in other directories" (session-text editor))))
    ;; a file marked gone meanwhile: no longer counted, and C says so, never taking the line's entry instead
    (multiple-value-bind (f editor)
        (ops-session dir (list "g f a . t x t RET m g f s u b RET RET"
                               (lambda () (delete-file (here dir "a.txt")))
                               "r C")
                     :width 200)
      (false (search "marked in other directories" (session-text editor)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing to copy: the files marked in other directories are gone")))
    (alexandria:write-string-into-file "alpha" (here dir "a.txt"))
    ;; K is about this list's lines: with marks only elsewhere it takes out the line's entry
    (multiple-value-bind (f editor) (ops-session dir
                                                 "g f a . t x t RET m g f s u b RET RET g f c . t x t RET K"
                                                 :width 140)
      (true (tuatara.frontend.fake:fake-frame-showing f "1 line taken out of the list"))
      (false (find-if (lambda (l) (search "c.txt" l)) (rimu-lines editor)))
      (true (probe-file (here dir "sub/c.txt"))))
    ;; R and g w name where a file marked in another directory is
    (let ((f (ops-session dir "g f b . t x t RET m g f s u b RET RET g f c . t x t RET R C-g" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f
                                                      (format nil "Rename ~ab.txt to:"
                                                              (tuatara.command::abbreviated-path (namestring dir))))))
    (let ((f (ops-session dir "g f b . t x t RET m g f s u b RET RET g f c . t x t RET g w n RET" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f
                                                      (format nil "Wipe ~ab.txt for good?"
                                                              (tuatara.command::abbreviated-path (namestring dir)))))
      (true (probe-file (here dir "b.txt"))))
    (let ((f (ops-session dir "g f b . t x t RET m g f s u b RET RET m g w n RET" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Wipe 2 files for good?")))
    ;; files of one name from two directories copied into one: asked first, only the first copied
    (let ((there (namestring (here dir "there/"))))
      (ensure-directories-exist there)
      (let ((f (ops-session dir
                            (format nil
                                    "g f b . t x t RET m g f s u b RET RET g f b . t x t RET m C C-a C-k ~a C-j n RET"
                                    (rimu-typed there))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Copy the one in"))
        (true (tuatara.frontend.fake:fake-frame-showing f "2 files named b.txt: only one can be there."))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing copied"))
        (false (probe-file (here there "b.txt"))))
      (let ((f (ops-session dir
                            (format nil
                                    "g f b . t x t RET m g f s u b RET RET g f b . t x t RET m C C-a C-k ~a C-j y RET"
                                    (rimu-typed there))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Copied 1 file"))
        (true (tuatara.frontend.fake:fake-frame-showing f "b.txt (another of its name goes there)"))
        (false (tuatara.frontend.fake:fake-frame-showing f ".tuatara-copy"))
        ;; the list's own first
        (is string= "sub beta" (alexandria:read-file-into-string (here there "b.txt")))))))

(define-test (rimu-operations put-back-only-where-it-may)
  (with-operations-tree (dir)
    (let ((trash (here dir "data/Trash/")))
      (ensure-directories-exist (here trash "info/"))
      (ensure-directories-exist (here trash "files/"))
      (flet ((trashed (name path)
               (alexandria:write-string-into-file "x" (here trash (format nil "files/~a" name)))
               (alexandria:write-string-into-file (format nil "[Trash Info]~%Path=~a~%DeletionDate=2026-10-07T10:00:00~%" path)
                                                  (here trash (format nil "info/~a.trashinfo" name)))))
        ;; a path that is not whole, or climbs with .., is refused, said why, the thing left in the trash
        (trashed "rel" "relput/x")
        (let ((f (ops-session dir "g t R" :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Not put back: x: its .trashinfo gives no whole path"))
          (true (probe-file (here trash "files/rel"))))
        (delete-file (here trash "info/rel.trashinfo"))
        (trashed "up" (format nil "~asub/../../escaped" (tuatara.io:url-path (namestring dir))))
        (let ((f (ops-session dir "g t R" :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Not put back: escaped: its .trashinfo's path climbs with .."))
          (true (probe-file (here trash "files/up"))))
        (delete-file (here trash "info/up.trashinfo"))
        ;; several: where they go is said
        (trashed "one" (format nil "~aone" (tuatara.io:url-path (namestring dir))))
        (trashed "two" (format nil "~asub/two" (tuatara.io:url-path (namestring dir))))
        (let ((f (ops-session dir "g t m m R n RET" :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Put back the 2 things? (y or n)"))
          (true (tuatara.frontend.fake:fake-frame-showing f (format nil "~asub/" (tuatara.command::abbreviated-path (namestring dir)))))))))
  ;; a drive's: within the drive, its directories as they really are
  (with-operations-tree (dir)
    (let* ((top (namestring (ensure-directories-exist (here dir "drive/"))))
           (outside (namestring (ensure-directories-exist (here dir "home/")))))
      (sb-posix:symlink outside (namestring (here dir "drive/link")))
      (flet ((refusal (path)
               (tuatara.defaults::trash-restore-refusal (tuatara.defaults::make-trashed "/t/" "n" top path "" nil))))
        (false (refusal (concatenate 'string top "a/b")))
        (true (refusal (concatenate 'string top "../home/x")))
        (true (refusal (concatenate 'string outside "x")))
        (true (refusal (concatenate 'string top "link/x")))
        (true (refusal (concatenate 'string top "link/new/x")))
        ;; a NUL or another control character, which a call to the system would cut the path at
        (is string= "its .trashinfo's path holds a control character"
            (refusal (format nil "~aa~cb" top (code-char 0))))
        (true (refusal (format nil "~aa~cb" top #\Newline)))))
    (is string= "its .trashinfo gives no whole path"
        (tuatara.defaults::trash-restore-refusal (tuatara.defaults::make-trashed "/t/" "n" nil "a/b" "" nil)))))

(define-test (rimu-operations questions-and-order)
  ;; what is asked names one file, or how many, and where they are when that is not here
  (is string= "Move a to the trash"
      (tuatara.defaults::rimu-question "Move" '("/d/a") :here "/d/" :after "to the trash"))
  (is string= "Move /e/a to the trash"
      (tuatara.defaults::rimu-question "Move" '("/e/a") :here "/d/" :after "to the trash"))
  (is string= "Copy 2 files to:" (tuatara.defaults::rimu-question "Copy" '("/d/a" "/d/b") :here "/d/" :after "to:"))
  (true (search "They are in /e" (nth-value 1 (tuatara.defaults::rimu-question "Copy" '("/e/a" "/e/b") :here "/d/"
                                                                                                   :after "to:"))))
  (is equal '("Copy 2 files to:" "They are in 2 directories.")
      (multiple-value-list (tuatara.defaults::rimu-question "Copy" '("/d/a" "/e/b") :here "/d/" :after "to:")))
  (is string= "2 files" (tuatara.defaults::rimu-question nil '("/d/a" "/e/b")))
  ;; the work is done in the order the files were chosen
  (is equal '(("/a" . 2) ("/b" . 3) ("/c" . 1))
      (tuatara.defaults::rimu-sort-pairs '(("/c" . 1) ("/a" . 2) ("/b" . 3)) '("/a" "/b" "/c")))
  ;; a mark is of the directory shown when its file is in it, or anywhere under it in a list of files found
  (true (tuatara.defaults::rimu-mark-here-p "/d/a" "/d/"))
  (false (tuatara.defaults::rimu-mark-here-p "/d/e/a" "/d/"))
  (true (tuatara.defaults::rimu-mark-here-p "/d/e/a" "/d/" t))
  (false (tuatara.defaults::rimu-mark-here-p "/dx/a" "/d/"))
  (false (tuatara.defaults::rimu-mark-here-p "/d/" "/d/")))

(define-test (rimu-operations take-out-lines)
  (with-operations-tree (dir)
    ;; K takes the line out of the list, the file left as it is
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET K")
      (let ((lines (rimu-lines editor)))
        (false (find-if (lambda (l) (search "a.txt" l)) lines))
        (true (find-if (lambda (l) (search "b.txt" l)) lines)))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 line taken out of the list"))
      (true (probe-file (merge-pathnames "a.txt" dir))))
    ;; the marked ones, their marks gone with them; reading the list again shows them
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m m K")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (false (find-if (lambda (l) (or (search "a.txt" l) (search "b.txt" l))) lines))
        (true (find-if (lambda (l) (search "sub" l)) lines))))
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m m K r")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "  " l) (search "a.txt" l))) lines))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "  " l) (search "b.txt" l))) lines))))))

(define-test (rimu-operations taken-out-stay-out)
  ;; lines taken out of the list stay out when more are, until it is read again
  (with-operations-tree (dir)
    (flet ((shown (keys)
             (let ((lines (rimu-lines (nth-value 1 (ops-session dir keys)))))
               (loop for name in '("a.txt" "b.txt" "sub")
                     collect (and (find-if (lambda (l) (search name l)) lines) t)))))
      (is equal '(nil nil t) (shown (list "g f a . t x t RET K" (laid-out-again) "g f b . t x t RET K"
                                          (laid-out-again))))
      (is equal '(t t t) (shown (list "g f a . t x t RET K" (laid-out-again) "g f b . t x t RET K" (laid-out-again) "r"
                                      (laid-out-again)))))))

(define-test (rimu-operations deleting-for-good-as-set)
  ;; with *RIMU-DELETE-TO-TRASH* NIL, D and x say that it is for good and ask twice: n to either keeps everything, yes
  ;; to both takes the files marked and no other, and nothing goes to the trash
  (let ((tuatara-user:*rimu-delete-to-trash* nil))
    (loop for (marks key) in '(("m m" "D") ("d d" "x"))
          do (loop for (answers . left) in '(("n RET" "a.txt" "b.txt") ("y RET n RET" "a.txt" "b.txt") ("y RET y RET"))
                   do (with-operations-tree (dir)
                        (let ((f (ops-session dir (format nil "g f a . t x t RET ~a ~a ~a" marks key answers))))
                          (true (tuatara.frontend.fake:fake-frame-showing f "Delete 2 files for good?"))
                          (false (tuatara.frontend.fake:fake-frame-showing f "to the trash?"))
                          (is eq (and (search "y RET" answers) t)
                              (and (tuatara.frontend.fake:fake-frame-showing f "Really delete 2 files for good?")
                                   (tuatara.frontend.fake:fake-frame-showing f "It cannot be put back.")
                                   t))
                          (is equal (append left '("link" "sub")) (remove "data" (directory-names dir) :test #'string=)
                              "~a ~a" key answers)
                          (is string= "gamma" (file-text (here dir "sub/c.txt")))
                          (false (probe-file (here dir "data/Trash/files/")))))))))

(define-test (rimu-operations trash-that-takes-nothing)
  ;; a trash whose files/ may not be written in: what was to go there is kept, by D, by a copy and a move over it and by
  ;; an archive made over it, and that is said
  (with-operations-tree (dir)
    (let ((there (namestring (ensure-directories-exist (here dir "there/")))) (files (here dir "data/Trash/files/")))
      (put-file (here there "a.txt") "old alpha")
      (put-file (here there "b.tar") "old archive")
      (ensure-directories-exist (here dir "data/Trash/info/"))
      (ensure-directories-exist files)
      (sb-posix:chmod (namestring files) #o500)
      (unwind-protect
           (progn
             (let ((f (ops-session dir "g f a . t x t RET D y" :width 300)))
               (true (tuatara.frontend.fake:fake-frame-showing f "Moved to the trash 0 files; not done: a.txt")))
             (loop for (key words) in '(("C" "Copied 0 files") ("M" "Moved 0 files"))
                   do (let ((f (ops-session dir (asked-then (format nil "g f a . t x t RET ~a C-a C-k ~a C-j" key
                                                                    (rimu-typed there))
                                                            "y RET")
                                            :width 300)))
                        (true (tuatara.frontend.fake:fake-frame-showing f words "not done: a.txt") "~a" key)
                        (is string= "alpha" (file-text (here dir "a.txt")))
                        (is string= "old alpha" (file-text (here there "a.txt")))))
             (fail (tuatara.defaults::write-archive (list (namestring (here dir "a.txt")))
                                                    (namestring (here there "b.tar")) :replace t)
                 tuatara.io:file-system-error)
             (is string= "old archive" (file-text (here there "b.tar")))
             (is equal '("a.txt" "b.tar") (directory-names there))
             (is equal '() (directory-names (here dir "data/Trash/info/"))))
        (sb-posix:chmod (namestring files) #o700)))))

(define-test (rimu-operations archive-replaced-put-back)
  ;; an archive made over another whose name the new one then cannot have: the old one is put back and nothing of it
  ;; stays in the trash; when that fails too, or another file has the name by then, the trash and its name there are said
  (loop for (failing taken) in '((1 nil) (2 nil) (1 t))
        do (with-operations-tree (dir)
             (let* ((archive (namestring (here dir "sub/old.tar"))) (calls 0) (rename (fdefinition 'tuatara.io:rename-path)))
               (put-file archive "old archive")
               ;; one of the name in the trash already, so that the new name there is another
               (put-file (ensure-directories-exist (here dir "data/Trash/files/old.tar")) "older")
               (let ((said (with-functions-replaced
                               ((tuatara.io:rename-path
                                 (lambda (from to &rest keys)
                                   (when (and (string= to archive) (<= (incf calls) failing))
                                     (when taken (put-file archive "another's"))
                                     (tuatara.io::fail "rename" from sb-posix:eacces))
                                   (apply rename from to keys))))
                             (handler-case (progn (tuatara.defaults::write-archive (list (namestring (here dir "a.txt")))
                                                                                   archive :replace t)
                                                  nil)
                               (error (e) (princ-to-string e))))))
                 (true said)
                 ;; nothing else left beside it
                 (is equal (if (= failing 2) '("c.txt") '("c.txt" "old.tar")) (directory-names (here dir "sub/"))
                     "~a ~a" failing taken)
                 (if (and (= failing 1) (not taken))
                     (progn (is string= "old archive" (file-text archive))
                            (is equal '() (directory-names (here dir "data/Trash/info/")))
                            (is equal '("old.tar") (directory-names (here dir "data/Trash/files/")))
                            (false (search "trash" said) "~a" said))
                     (progn (true (search "it is in the trash, as " said) "~a" said)
                            (true (search "Trash/files/old.tar.2" said) "~a" said)
                            (is string= "old archive" (file-text (here dir "data/Trash/files/old.tar.2")))
                            (is equal '("old.tar.2.trashinfo") (directory-names (here dir "data/Trash/info/")))
                            (when taken (is string= "another's" (file-text archive))))))))))

(define-test (rimu-operations stopped-half-way-told-rightly)
  ;; an operation stopped once the first of three files is done: that one is said to be done and is, the others are as
  ;; they were
  (dolist (verb '(:copy :move :trash :delete))
    (with-operations-tree (dir)
      (let ((names '("one" "two" "three")) (there (ensure-directories-exist (here dir "there/"))) (job nil))
        (dolist (name names) (put-file (here dir name) name))
        (sb-int:encapsulate 'tuatara.defaults::rimu-work 'stopped-after-one
                            (lambda (function verb pair cancel &rest keys)
                              (multiple-value-prog1 (apply function verb pair cancel keys)
                                (setf (car cancel) t))))
        (with-messages-said (said)
          (unwind-protect
               (setf job (tuatara.defaults::rimu-start-operation
                          verb (loop for name in names
                                     collect (cons (namestring (here dir name))
                                                   (and (member verb '(:copy :move)) (namestring (here there name)))))
                          nil))
            (when job (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20))
            (sb-int:unencapsulate 'tuatara.defaults::rimu-work 'stopped-after-one))
          (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
          (tuatara.runtime:job-take-in job)
          (let ((words (string-downcase (tuatara.defaults::rimu-verb-words verb :done))))
            (true (search (format nil "Stopped: ~a 1 file" words) (said)) "~a: ~a" verb (said))
            (false (search (format nil "~a 3 files" words) (said)))))
        (is equal (if (eq verb :copy) '("one" "two" "three") '("two" "three"))
            (remove-if-not (lambda (name) (probe-file (here dir name))) names))
        (is equal (if (member verb '(:copy :move)) '("one") '()) (directory-names there))
        (is eq (eq verb :trash) (and (probe-file (here dir "data/Trash/files/one")) t))))))

(define-test (rimu-operations copy-and-move)
  (with-operations-tree (dir)
    (let ((there (namestring (merge-pathnames "there/" dir))))
      (ensure-directories-exist there)
      ;; C: into the directory given, modes and links kept, a directory with all in it
      (let ((f (ops-session dir (format nil "g f b . t x t RET m g f s u b RET m g f l i n k RET m C C-a C-k ~a C-j"
                                        (rimu-typed there)))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Copied 3 files to"))
        (is string= "beta" (alexandria:read-file-into-string (here there "b.txt")))
        (is = #o640 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring (here there "b.txt"))))))
        (is string= "gamma" (alexandria:read-file-into-string (here there "sub/c.txt")))
        (is string= "a.txt" (sb-posix:readlink (namestring (here there "link"))))
        (true (probe-file (here dir "b.txt"))))
      ;; the question completes on directories, as C-x C-f does; the first line takes what is typed
      (let ((f (ops-session dir
                            (format nil "g f b . t x t RET C C-a C-k ~a t h" (rimu-typed (namestring dir)))
                            :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "there/")))
      ;; TAB on the line typed (selected, a directory) leaves it as it is, again and again; C-j then takes there/ (b.txt
      ;; is in it)
      (let ((f (ops-session dir
                            (asked-then (format nil
                                                "g f b . t x t RET C C-a C-k ~a TAB TAB C-j"
                                                (rimu-typed (namestring (here dir "there/"))))
                                        "n RET")
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Replace b.txt?")))
      ;; again: asked whether to replace; no leaves them; a directory there is not merged
      (let ((f (ops-session dir (asked-then (format nil "g f b . t x t RET m g f s u b RET m C C-a C-k ~a C-j"
                                                    (rimu-typed there))
                                            "n RET"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Replace b.txt?"))
        (true (tuatara.frontend.fake:fake-frame-showing f "It is there already; the old one goes to the trash."))
        (true (tuatara.frontend.fake:fake-frame-showing f "sub (a directory is there)")))
      (alexandria:write-string-into-file "old beta" (here there "b.txt") :if-exists :supersede)
      (let ((f (ops-session dir (asked-then (format nil "g f b . t x t RET C C-a C-k ~a C-j" (rimu-typed there))
                                            "y RET"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "1 replaced, the old in the trash"))
        (is string= "beta" (alexandria:read-file-into-string (here there "b.txt")))
        (true (probe-file (here dir "data/Trash/files/b.txt"))))
      ;; R: one entry given a new name; a buffer visiting it follows
      (let ((visiting (tuatara.io:visit-file (namestring (here dir "a.txt")))))
        (ops-session dir "g f a . t x t RET R C-a C-k r e n a m e d . t x t RET")
        (false (probe-file (here dir "a.txt")))
        (is string= "alpha" (alexandria:read-file-into-string (here dir "renamed.txt")))
        (is equal (tuatara.io:expand-path (namestring (here dir "renamed.txt"))) (tuatara.buffer:buffer-file visiting))
        (tuatara.buffer:kill-buffer visiting))
      ;; R: a name only; many marked, or a directory given, point elsewhere
      (let ((f (ops-session dir "g f r e n a m e d . t x t RET R C-a C-k s u b / x RET")))
        (true (tuatara.frontend.fake:fake-frame-showing f "sub/x is no name: a name only"))
        (true (probe-file (here dir "renamed.txt"))))
      (let ((f (ops-session dir "g f b . t x t RET m m R")))
        (true (tuatara.frontend.fake:fake-frame-showing f "2 marked: R renames one")))
      ;; M: into a directory, navigated to; what is no directory is refused
      (let ((f (ops-session dir
                            (format nil "g f r e n a m e d . t x t RET M C-a C-k ~a C-j" (rimu-typed there))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Moved 1 file to"))
        (true (probe-file (here there "renamed.txt"))))
      (let ((f (ops-session dir
                            (format nil
                                    "g f b . t x t RET M C-a C-k ~a C-j"
                                    (rimu-typed (namestring (here dir "nowhere.txt"))))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "is no directory: nothing moved"))
        (true (probe-file (here dir "b.txt"))))
      ;; a directory is not moved into itself
      (let ((f (ops-session dir
                            (format nil "g f s u b RET M C-a C-k ~a C-j" (rimu-typed (namestring (here dir "sub/")))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "sub (itself)"))
        (true (probe-file (here dir "sub/c.txt")))))))

(define-test (rimu-operations trash-and-delete)
  (with-operations-tree (dir)
    ;; D: to the trash, asked first, with a .trashinfo saying where it was
    (let ((f (ops-session dir "g f b . t x t RET D y")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Move b.txt to the trash? (y or n)"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Moved to the trash 1 file"))
      (false (probe-file (here dir "b.txt")))
      (is string= "beta" (alexandria:read-file-into-string (here dir "data/Trash/files/b.txt")))
      (let ((info (alexandria:read-file-into-string (here dir "data/Trash/info/b.txt.trashinfo"))))
        (true (search "[Trash Info]" info))
        (true (search (format nil "Path=~a" (tuatara.io:url-path (namestring (here dir "b.txt")))) info))
        (true (search "DeletionDate=" info))))
    ;; the same name again: a name of its own in the trash
    (alexandria:write-string-into-file "beta 2" (here dir "b.txt"))
    (ops-session dir "g f b . t x t RET D y")
    (is string= "beta 2" (alexandria:read-file-into-string (here dir "data/Trash/files/b.txt.2")))
    ;; d and x: those marked for deletion, a directory too
    (let ((f (ops-session dir "g f s u b RET d x y RET")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Move sub to the trash?"))
      (false (probe-file (here dir "sub/")))
      (true (probe-file (here dir "data/Trash/files/sub/c.txt"))))
    ;; n: nothing done
    (ops-session dir "g f a . t x t RET D n RET")
    (true (probe-file (here dir "a.txt")))
    ;; C-u D: for good, asked twice
    (let ((f (ops-session dir "g f a . t x t RET C-u D y RET y RET")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Really delete a.txt for good?"))
      (false (tuatara.frontend.fake:fake-frame-showing f "for good? It cannot") "why in the details, not the prompt")
      (true (tuatara.frontend.fake:fake-frame-showing f "Deleted for good 1 file"))
      (false (probe-file (here dir "a.txt")))
      (false (probe-file (here dir "data/Trash/files/a.txt"))))
    ;; the link: the link itself goes, not where it leads
    (alexandria:write-string-into-file "alpha" (here dir "a.txt"))
    (ops-session dir "g f l i n k RET D y")
    (true (probe-file (here dir "a.txt")))
    (true (sb-posix:readlink (namestring (here dir "data/Trash/files/link"))))))

(define-test (rimu-operations trash-restore-question-escaped)
  ;; where a thing goes back to, as a .trashinfo another program wrote names it: one line, its newline written out
  (let* ((path (format nil "/tmp/a~%b/c.txt"))
         (thing (tuatara.defaults::make-trashed "/nowhere/Trash/" "c.txt" nil path "2026-01-01T00:00:00" nil))
         (asked '()))
    (sb-int:encapsulate 'tuatara.defaults::y-or-n-p* 'noted
                        (lambda (function question &rest arguments &key details &allow-other-keys)
                          (declare (ignore function arguments))
                          (push (format nil "~a~%~a" question details) asked)
                          nil))
    (unwind-protect (tuatara.defaults::trash-ask-restore (list thing) '())
      (sb-int:unencapsulate 'tuatara.defaults::y-or-n-p* 'noted))
    (is = 1 (length asked))
    (false (search (format nil "a~%b") (first asked)))
    (true (search "a^Jb" (first asked)))))

(define-test (rimu-operations trash-info-read-safely)
  ;; a trash on a drive not to be trusted: a .trashinfo that is a named pipe, a link to an endless
  ;; device, or very large, is not read, without holding the list up or filling memory; a line end
  ;; in where a thing was is shown as ?, one line for each thing
  (with-operations-tree (dir)
    (let ((info (here dir "data/Trash/info/"))
          (fifo (namestring (here dir "data/Trash/info/pipe.trashinfo"))))
      (ensure-directories-exist info)
      (ensure-directories-exist (here dir "data/Trash/files/"))
      (alexandria:write-string-into-file
       (format nil "[Trash Info]~%Path=~aline%0Abreak.txt~%DeletionDate=2026-10-07T10:00:00~%"
               (tuatara.io:url-path (namestring dir)))
       (here dir "data/Trash/info/good.trashinfo"))
      (sb-posix:mkfifo fifo #o600)
      (sb-posix:symlink "/dev/zero" (namestring (here dir "data/Trash/info/zero.trashinfo")))
      (alexandria:write-string-into-file
       (format nil
               "[Trash Info]~%Path=/big~%DeletionDate=2026-10-07T10:00:00~%~a"
               (make-string 70000 :initial-element #\x))
       (here dir "data/Trash/info/big.trashinfo"))
      (let* ((reader (sb-thread:make-thread (lambda () (tuatara.defaults::trash-contents))
                                            :name "tuatara test trash reader"))
             (things (sb-thread:join-thread reader :default :hung :timeout 20)))
        (when (eq things :hung)
          ;; a reader held on the pipe let go: opened for writing and closed, it reads its end
          (ignore-errors (sb-posix:close (sb-posix:open fifo (logior sb-posix:o-wronly sb-posix:o-nonblock))))
          (sb-thread:join-thread reader :default nil :timeout 5))
        (false (eq things :hung))
        (is = 4 (length things))
        (is equal '("big" "pipe" "zero") (sort (loop for thing in things
                                                     unless (tuatara.defaults::trashed-path thing)
                                                       collect (tuatara.defaults::trashed-name thing))
                                               #'string<))
        (is string= (format nil "~aline~%break.txt" (namestring dir)) (tuatara.defaults::trashed-path (first things))))
      (ops-session dir "M-x t r a s h - m a n a g e r RET")
      (let ((list (tuatara.buffer:find-buffer "*Trash*")))
        (true list)
        (let ((text (tuatara.buffer:buffer-string list)))
          ;; the titles, the dashes, the section's heading, a line for each thing, an empty
          ;; line and the count
          (is = 9 (count #\Newline text))
          (true (search "line^Jbreak.txt" text)))
        (tuatara.buffer:kill-buffer list)))))

(defun put-in-trash (name note)
  "Put a file NAME, which holds its name, in your trash by hand, its .trashinfo made of NOTE: a text, or a function of
the .trashinfo's path. A .trashinfo there already is left as it is."
  (let* ((trash (tuatara.io:home-trash)) (info (format nil "~ainfo/~a.trashinfo" trash name)))
    (put-file (ensure-directories-exist (format nil "~afiles/~a" trash name)) name)
    (ensure-directories-exist info)
    (cond ((tuatara.io:path-stamp info :follow nil))
          ((functionp note) (funcall note info))
          (t (put-file info note)))))

(define-test (rimu-operations trash-records-that-cannot-be-read)
  ;; a thing in the trash whose .trashinfo is too large, closed, a directory, empty, missing, or gives no path is in
  ;; the list under its name there; put back, where to is asked for, and none is given it; deleting it and emptying the trash
  ;; take it and its .trashinfo
  (with-operations-tree (dir)
    (let ((names '("closed" "directory" "empty" "large" "noteless" "nowhere"))
          (files (here dir "data/Trash/files/")) (infos (here dir "data/Trash/info/")))
      (flet ((fill-trash ()
               (put-in-trash "closed" (lambda (info)
                                        (put-file info (format nil "[Trash Info]~%Path=/x/closed~%"))
                                        (sb-posix:chmod info 0)))
               (put-in-trash "directory" (lambda (info) (put-file (ensure-directories-exist (format nil "~a/in" info)) "x")))
               (put-in-trash "empty" "")
               (put-in-trash "noteless" #'identity)
               (put-in-trash "large" (format nil "[Trash Info]~%Path=/x/large~%~a"
                                             (make-string tuatara.defaults::*trash-info-limit* :initial-element #\x)))
               (put-in-trash "nowhere" (format nil "[Trash Info]~%Path=~%DeletionDate=2026-10-07T10:00:00~%")))
             (trash (&optional name (keys ""))
               ;; KEYS typed in the list of the trash with point on the thing NAME
               (ops-session dir (list "g t"
                                      (lambda ()
                                        (when name
                                          (let ((list (tuatara.buffer:find-buffer "*Trash*")))
                                            (tuatara.defaults::list-goto-entry
                                             list (find-if (lambda (entry)
                                                             (let ((thing (tuatara.defaults::entry-member entry)))
                                                               (and thing (string= name (tuatara.defaults::trashed-name
                                                                                         thing)))))
                                                           (tuatara.buffer:buffer-local list
                                                                                        'tuatara.defaults::list-entries))))))
                                      keys)
                            :width 200 :height 40)))
        (fill-trash)
        (let ((things (tuatara.defaults::trash-contents)))
          (is equal names (sort (mapcar #'tuatara.defaults::trashed-name things) #'string<))
          (is eq nil (find-if #'tuatara.defaults::trashed-path things)))
        (let ((f (trash)))
          (true (tuatara.frontend.fake:fake-frame-showing f "6 things in the trash"))
          (dolist (name names)
            (true (loop for line in (uiop:split-string (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Trash*"))
                                                       :separator '(#\Newline))
                          thereis (and (search name line) (search "record cannot be read" line)))
                  "~a" name)))
        ;; put back: where to asked, a name or a directory; nothing given, or a name taken: it stays
        (let ((place (namestring (here dir "back/large.txt"))))
          (let ((f (trash "large" (format nil "R y C-a C-k ~a C-j" (rimu-typed place)))))
            (true (tuatara.frontend.fake:fake-frame-showing f "Put large back as:")))
          (is string= "large" (file-text place))
          (false (probe-file (format nil "~alarge.trashinfo" (namestring infos)))))
        (trash "empty" (format nil "R y C-a C-k ~a C-j" (rimu-typed (namestring (here dir "sub/")))))
        (is string= "empty" (file-text (here dir "sub/empty")))
        (trash "nowhere" (format nil "R y C-a C-k ~a C-j" (rimu-typed (namestring (here dir "a.txt")))))
        (is string= "alpha" (file-text (here dir "a.txt")))
        (is equal '("closed" "directory" "noteless" "nowhere") (directory-names files))
        (trash "nowhere" "R y C-g")
        (is equal '("closed" "directory" "noteless" "nowhere") (directory-names files))
        ;; deleted, the question saying that the record cannot be read
        (let ((f (trash "nowhere" "D y RET")))
          (true (tuatara.frontend.fake:fake-frame-showing f "The record of 1 of them cannot be read")))
        (is equal '("closed" "directory" "noteless") (directory-names files))
        (is equal '("closed.trashinfo" "directory.trashinfo") (directory-names infos))
        ;; emptied: nothing stays
        (fill-trash)
        (let ((f (trash nil "X y RET y RET")))
          (true (tuatara.frontend.fake:fake-frame-showing f "The record of 6 of them cannot be read")))
        (is equal '() (directory-names files))
        (is equal '() (directory-names infos))))))

(define-test (rimu-operations make-directory)
  (with-operations-tree (dir)
    (let ((f (ops-session dir (format nil "+ C-a C-k ~a C-j" (rimu-typed (namestring (here dir "new/deeper/")))))))
      (true (tuatara.frontend.fake:fake-frame-showing f "Made"))
      (true (probe-file (here dir "new/deeper/"))))
    (let ((f (ops-session dir (format nil "+ C-a C-k ~a C-j" (rimu-typed (namestring (here dir "sub/")))))))
      (true (tuatara.frontend.fake:fake-frame-showing f "is there already")))
    ;; a name with a [ and a * in it is made as it is named, those above it too
    (let* ((path (concatenate 'string (tuatara.io:native dir) "case [1]*/deeper/"))
           (f (ops-session dir (format nil "+ C-a C-k ~a C-j" (rimu-typed path)))))
      (true (tuatara.frontend.fake:fake-frame-showing f "Made"))
      (is eq :directory (tuatara.io:path-kind path)))))

(define-test (rimu-operations make-directory-failure-is-the-command-loops)
  ;; a directory that cannot be made fails the command, so that playing recorded keys stops
  (with-operations-tree (dir)
    (alexandria:write-string-into-file (format nil "x~%") (here dir "afile"))
    (let ((failed 0))
      (sb-int:encapsulate 'tuatara.command::note-command-failed 'count
                          (lambda (function &rest arguments) (incf failed) (apply function arguments)))
      (unwind-protect
           (ops-session dir (format nil "+ C-a C-k ~a C-j" (rimu-typed (namestring (here dir "afile/under/")))))
        (sb-int:unencapsulate 'tuatara.command::note-command-failed 'count))
      (true (plusp failed)))))

(define-modal-test (rimu-operations rename-formatted)
  (with-operations-tree (dir)
    (alexandria:write-string-into-file (format nil "Some notes.~%") (here dir "notes.org"))
    (alexandria:write-string-into-file (format nil "#+title: Old~%#+filetags: :old:~%~%Body.~%")
                                       (here dir "20260101T101010--old__old.org"))
    ;; a file with no formatted name: its identifier from when it was changed, the header put in and saved
    (let ((f (ops-session dir "g f n o t e s . o r g RET SPC d r C-a C-k M y SPC n o t e s RET p r o j e c t RET RET")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Renamed to"))
      (let ((renamed (find-if (lambda (name) (search "--my-notes__project.org" name))
                              (mapcar #'first (tuatara.io:directory-entries dir)))))
        (true renamed)
        (true (tuatara.defaults::identifier-at-start-p renamed))
        (let ((text (alexandria:read-file-into-string (here dir renamed))))
          (true (uiop:string-prefix-p "#+title: My notes" text))
          (true (search "#+filetags: :project:" text))
          (true (search "Some notes." text)))))
    ;; a formatted one: its identifier kept, the header's title and keywords written anew; the keywords kept
    ;; when nothing is typed said beside the question
    (let ((f (ops-session dir "g f 2 0 2 6 0 1 0 1 RET SPC d r C-a C-k N e w SPC t i t l e RET g a r d e n RET RET"
                          :width 140)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Keywords of 20260101T101010--old__old.org: "))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing typed keeps old."))
      (false (tuatara.frontend.fake:fake-frame-showing f "(nothing typed keeps")))
    (let ((text (alexandria:read-file-into-string (here dir "20260101T101010--new-title__garden.org"))))
      (true (uiop:string-prefix-p (format nil "#+title: New title~%#+filetags: :garden:~%") text))
      (true (search "Body." text)))
    ;; keywords only, for the marked files: the header's title kept as it is written
    (ops-session dir "g f 2 0 2 6 0 1 0 1 RET SPC d k a l p h a RET RET")
    (true (probe-file (here dir "20260101T101010--new-title__alpha.org")))
    (true (uiop:string-prefix-p (format nil "#+title: New title~%#+filetags: :alpha:~%")
                                (alexandria:read-file-into-string (here dir "20260101T101010--new-title__alpha.org"))))
    ;; and offered when it is renamed again
    (ops-session dir "g f 2 0 2 6 0 1 0 1 RET SPC d r C-e SPC t w o RET RET")
    (true (uiop:string-prefix-p "#+title: New title two"
                                (alexandria:read-file-into-string (here dir "20260101T101010--new-title-two__alpha.org"))))))

(define-modal-test (rimu-operations new-keywords-in-renames)
  ;; renaming takes a keyword not offered as typed, though it matches one
  ;; offered inside it; one begun takes the keyword offered
  (with-operations-tree (dir)
    (let ((tuatara-user:*formatted-file-directory* (namestring dir))
          (tuatara-user:*formatted-file-keywords* '("garden" "project")))
      (alexandria:write-string-into-file (format nil "#+title: Old~%#+filetags: :old:~%~%Body.~%")
                                         (here dir "20260101T101010--old__old.org"))
      (ops-session dir "g f 2 0 2 6 0 1 0 1 RET SPC d r RET j e t RET g a r RET RET")
      (true (probe-file (here dir "20260101T101010--old__garden_jet.org")))
      (ops-session dir "g f 2 0 2 6 0 1 0 1 RET SPC d k d e n RET p r o RET RET")
      (true (probe-file (here dir "20260101T101010--old__den_project.org")))
      (true (search "#+filetags: :den:project:"
                    (alexandria:read-file-into-string (here dir "20260101T101010--old__den_project.org")))))))

(define-test (rimu-operations formatted-rename-takes-the-header-identifier)
  ;; a file whose name has no identifier and whose header has one is named with it, in Org and Markdown; one
  ;; another file there has already is not taken, and the new one is written in the header too
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "#+title: Old~%#+identifier: 20260101T100000~%~%Body.~%")
                                       (here dir "hdr.org"))
    (alexandria:write-string-into-file (format nil "---~%title: \"Old\"~%identifier: \"20250505T050505\"~%---~%")
                                       (here dir "hdr.md"))
    (alexandria:write-string-into-file (format nil "#+identifier: 20260101T100000~%") (here dir "twin.org"))
    (let ((org (tuatara.defaults::rename-file-formatted (tuatara.io:native (here dir "hdr.org")) "Old" '("newkw")))
          (md (tuatara.defaults::rename-file-formatted (tuatara.io:native (here dir "hdr.md")) "Old" '("newkw")))
          (twin (multiple-value-list
                 (tuatara.defaults::rename-file-formatted (tuatara.io:native (here dir "twin.org")) "Twin" '()))))
      (is string= "20260101T100000--old__newkw.org" (tuatara.io:native-file-name org))
      (is string= "20250505T050505--old__newkw.md" (tuatara.io:native-file-name md))
      ;; the twin's header gets the identifier its name is given, said so
      (let ((given (subseq (tuatara.io:native-file-name (first twin)) 0 15)))
        (isnt string= "20260101T100000" given)
        (true (search (format nil "#+identifier: ~a" given) (alexandria:read-file-into-string (first twin))))
        (true (search "is another file's" (or (third twin) "")) "~a" (third twin))
        ;; the message names the file once: the words for it do not
        (false (search "twin" (or (third twin) "")) "~a" (third twin))))))

(define-test (rimu-operations formatted-rename-waits-for-a-save)
  ;; a file whose buffer is being saved keeps its name: what the save writes
  ;; would land at the old one
  (with-test-directory (dir)
    (alexandria:write-string-into-file "notes" (here dir "notes.txt"))
    (let* ((path (tuatara.io:native (here dir "notes.txt")))
           (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "notes.txt"))))
      (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path path))
      (sb-int:encapsulate 'tuatara.io:save-of 'saving-now (lambda (save-of b) (or (eq b buffer) (funcall save-of b))))
      (unwind-protect
           (fail (tuatara.defaults::rename-file-formatted path "My notes" '("work")))
        (sb-int:unencapsulate 'tuatara.io:save-of 'saving-now)
        (tuatara.buffer:kill-buffer buffer))
      (true (probe-file (here dir "notes.txt"))))))

(define-test (rimu-operations formatted-rename-leaves-a-file-visited-safely)
  ;; a file another buffer visits safely keeps its name, as M-x rename-visited-file leaves it
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "#+title: old~%~%body~%") (here dir "note.org"))
    (let* ((path (tuatara.io:native (here dir "note.org")))
           (buffer (tuatara.io:visit-file path :safe t)))
      (unwind-protect
           (progn (fail (tuatara.defaults::rename-file-formatted path "My notes" '("work")))
                  (true (probe-file (here dir "note.org")))
                  (true (search "#+title: old" (alexandria:read-file-into-string (here dir "note.org")))))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rimu-operations formatted-renames-read-the-directory-once)
  ;; many files renamed at once read their directory once for the identifiers taken; given up midway, the
  ;; lists are told of those renamed
  (with-test-directory (dir)
    (let ((paths (loop for name in '("a.txt" "b.txt" "c.txt")
                       collect (tuatara.io:native (put-file (namestring (here dir name)) name))))
          (listings 0) (told '()) (this-thread sb-thread:*current-thread*))
      (sb-int:encapsulate 'tuatara.defaults::identifiers-taken 'counted
                          (lambda (function &rest arguments)
                            (when (eq sb-thread:*current-thread* this-thread) (incf listings))
                            (apply function arguments)))
      (unwind-protect (tuatara.defaults::rename-paths-formatted paths (lambda (path) (declare (ignore path))
                                                                         (values "same" nil)))
        (sb-int:unencapsulate 'tuatara.defaults::identifiers-taken 'counted))
      (is = 1 listings)
      (is = 3 (count-if (lambda (name) (search "--same" name)) (mapcar #'file-namestring (uiop:directory-files dir))))
      (let ((more (loop for name in '("d.txt" "e.txt")
                        collect (tuatara.io:native (put-file (namestring (here dir name)) name)))))
        (sb-int:encapsulate 'tuatara.defaults::paths-changed 'noted
                            (lambda (function paths) (setf told paths) (funcall function paths)))
        (unwind-protect
             (catch 'given-up
               (tuatara.defaults::rename-paths-formatted
                more (lambda (path) (if (search "e.txt" path) (throw 'given-up nil) (values "later" nil)))))
          (sb-int:unencapsulate 'tuatara.defaults::paths-changed 'noted))
        (true told)))))

(define-test (rimu-operations copies-whole-or-said)
  (with-operations-tree (dir)
    ;; a directory into itself through a symbolic link to it: left alone, never copied on and on
    (sb-posix:symlink "sub" (namestring (here dir "sublink")))
    (ensure-directories-exist (here dir "sub/inner/"))
    (let ((f (ops-session dir
                          (format nil
                                  "g f s u b RET C C-a C-k ~a C-j"
                                  (rimu-typed (namestring (here dir "sublink/inner/"))))
                          :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "sub (itself)"))
      (false (probe-file (here dir "sub/inner/sub/"))))
    ;; a link itself copied into the directory it leads to: a copy of the link, not itself
    (let ((f (ops-session dir
                          (format nil
                                  "g f s u b l i n k RET C C-a C-k ~a C-j"
                                  (rimu-typed (namestring (here dir "sub/"))))
                          :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Copied 1 file"))
      (is string= "sub" (sb-posix:readlink (namestring (here dir "sub/sublink")))))
    ;; a named pipe in a directory copied: left out, and said; the copy not counted whole
    (sb-posix:mkfifo (namestring (here dir "sub/pipe")) #o600)
    (false (tuatara.io:copy-path-tree (namestring (here dir "sub/")) (namestring (here dir "copy"))))
    (true (probe-file (here dir "copy/c.txt")))
    (let ((f (ops-session dir
                          (format nil "g f s u b RET C C-a C-k ~a C-j" (rimu-typed (namestring (here dir "there/"))))
                          :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "left out: pipe (a named pipe)")))
    ;; a move that fails: the buffer visiting the file stays with it, where it still is
    (ensure-directories-exist (here dir "shut/"))
    (sb-posix:chmod (namestring (here dir "shut/")) #o500)
    (let ((visiting (tuatara.io:visit-file (namestring (here dir "a.txt")))))
      (unwind-protect
           (let ((f (ops-session dir
                                 (format nil
                                         "g f a . t x t RET M C-a C-k ~a C-j"
                                         (rimu-typed (namestring (here dir "shut/"))))
                                 :width 300)))
             (true (tuatara.frontend.fake:fake-frame-showing f "not done: a.txt"))
             (true (probe-file (here dir "a.txt")))
             (is equal (tuatara.io:expand-path (namestring (here dir "a.txt"))) (tuatara.buffer:buffer-file visiting)))
        (sb-posix:chmod (namestring (here dir "shut/")) #o700)
        (tuatara.buffer:kill-buffer visiting)))
    ;; a mode the file system will not set fails the copy as every other step does, saying so
    (sb-int:encapsulate 'tuatara.io::%fchmod 'refused (lambda (function fd mode) (declare (ignore function fd mode)) -1))
    (unwind-protect
         (true (search "set the mode of"
                       (handler-case (progn (tuatara.io:copy-path-tree (namestring (here dir "a.txt"))
                                                                       (namestring (here dir "a3.txt")))
                                            "copied")
                         (tuatara.io:file-system-error (e) (princ-to-string e)))))
      (sb-int:unencapsulate 'tuatara.io::%fchmod 'refused))
    ;; a copy stopped part of the way: not counted whole
    (false (tuatara.io:copy-path-tree (namestring (here dir "a.txt")) (namestring (here dir "a2.txt")) :cancel (list t)))
    ;; stopped half-way (on tmpfs, where a copy goes piece by piece rather than shared at once):
    ;; nothing under its name, and no hidden part left beside it
    (when (probe-file "/dev/shm/")
      (let ((shm (format nil "/dev/shm/tuatara-test-copy-~d/" (random 1000000))) (cancel (list nil)))
        (ensure-directories-exist shm)
        (unwind-protect
             (progn
               (alexandria:write-byte-vector-into-file (make-array (* 3 1024 1024)
                                                                   :element-type '(unsigned-byte 8)
                                                                   :initial-element 1)
                                                       (concatenate 'string shm "half.bin"))
               (false (tuatara.io:copy-path-tree (concatenate 'string shm "half.bin")
                                                 (concatenate 'string shm "half-copy.bin")
                                                 :cancel cancel
                                                 :progress (lambda (n) (declare (ignore n)) (setf (car cancel) t))))
               (is equal
                   (list (concatenate 'string shm "half.bin"))
                   (mapcar #'namestring (directory (concatenate 'string shm "*.*")))))
          (ignore-errors (tuatara.io:delete-tree shm)))))
    ;; a move across file systems that cannot be whole: nothing of it left there, the file where it was
    (when (and (probe-file "/dev/shm/") (not (eql (tuatara.io:stamp-dev (tuatara.io:path-stamp "/dev/shm/"))
                                                  (tuatara.io:stamp-dev (tuatara.io:path-stamp (namestring dir))))))
      (let ((there (format nil "/dev/shm/tuatara-test-move-~d/" (random 1000000))))
        (ensure-directories-exist (here dir "withpipe/"))
        (alexandria:write-string-into-file "x" (here dir "withpipe/f.txt"))
        (sb-posix:mkfifo (namestring (here dir "withpipe/pipe")) #o600)
        (ensure-directories-exist there)
        (unwind-protect
             (progn
               (fail (tuatara.io:move-path (namestring (here dir "withpipe/")) (concatenate 'string there "withpipe")))
               (true (probe-file (here dir "withpipe/f.txt")))
               (false (tuatara.io:path-stamp (concatenate 'string there "withpipe") :follow nil))
               (is equal '() (directory (concatenate 'string there "*.*"))))
          (ignore-errors (tuatara.io:delete-tree there)))))
    ;; and in a list, taken away, never left holding part of the file
    (let ((from (namestring (here dir "big.bin"))) (to (namestring (here dir "big-copy.bin"))))
      (alexandria:write-byte-vector-into-file (make-array (* 4 1024 1024)
                                                          :element-type '(unsigned-byte 8)
                                                          :initial-element 7) from)
      (true (search "stopped" (handler-case (progn (tuatara.defaults::rimu-work :copy (cons from to) (list t)) "")
                                (error (e) (princ-to-string e)))))
      (false (probe-file to))))
  ;; the operations under way are asked about before exiting, and stopped only once the exit is certain
  (let ((tuatara.runtime:*jobs*
          (list (tuatara.defaults::make-rimu-operation :copy (list (cons "/a" "/b")) nil nil))))
    (sb-int:encapsulate 'tuatara.command:y-or-n-p* 'test
                        (lambda (f prompt &rest how) (declare (ignore f prompt how)) t))
    (unwind-protect
         (let ((answer (tuatara.defaults::jobs-quit-query)))
           (true (functionp answer))
           (false (car (tuatara.defaults::rimu-operation-cancel (first tuatara.runtime:*jobs*)))))
      (sb-int:unencapsulate 'tuatara.command:y-or-n-p* 'test))))

(define-test (rimu-operations directory-read-failure-not-its-end)
  ;; a directory that fails to be read part of the way is said to fail, never taken as
  ;; holding only what was read of it
  (with-operations-tree (dir)
    (let ((calls 0) (self sb-thread:*current-thread*))
      (sb-int:encapsulate 'tuatara.io::%readdir 'failing
                          (lambda (readdir directory)
                            (if (and (eq sb-thread:*current-thread* self) (= (incf calls) 2))
                                (progn (sb-alien:set-errno sb-posix:eio) (sb-sys:int-sap 0))
                                (funcall readdir directory))))
      (unwind-protect
           (progn
             (multiple-value-bind (entries reason) (tuatara.io:list-directory (namestring dir))
               (false entries)
               (is string= (sb-int:strerror sb-posix:eio) reason))
             ;; a move to another file system whose copy could not read the directory: the source stays
             (when (and (probe-file "/dev/shm/")
                        (not (eql (tuatara.io:stamp-dev (tuatara.io:path-stamp "/dev/shm/"))
                                  (tuatara.io:stamp-dev (tuatara.io:path-stamp (namestring dir))))))
               (let ((there (format nil "/dev/shm/tuatara-test-unread-~d/" (random 1000000))))
                 (ensure-directories-exist (here dir "unread/"))
                 (alexandria:write-string-into-file "x" (here dir "unread/f.txt"))
                 (ensure-directories-exist there)
                 (setf calls 0)
                 (unwind-protect
                      (progn
                        (fail (tuatara.io:move-path (namestring (here dir "unread/"))
                                                    (concatenate 'string there "unread")))
                        (true (probe-file (here dir "unread/f.txt"))))
                   (ignore-errors (tuatara.io:delete-tree there))))))
        (sb-int:unencapsulate 'tuatara.io::%readdir 'failing)))))

(define-test (rimu-operations copied-directory-keeps-attributes)
  ;; a directory copied keeps its extended attributes, as a file copied does
  (with-operations-tree (dir)
    (let ((from (namestring (ensure-directories-exist (here dir "from/"))))
          (to (namestring (here dir "to"))))
      (put-file (here dir "from/file") "x")
      (when (tuatara.io::set-path-xattr (string-right-trim "/" from) "user.tuatara-test" "d")
        (tuatara.io:copy-path-tree (string-right-trim "/" from) to)
        (true (tuatara.io::path-xattr-p to "user.tuatara-test"))))))

(define-test (rimu-operations copy-time-refused-said)
  ;; a copy whose modification time the file system refuses to set fails, as a refused mode does
  (with-operations-tree (dir)
    (sb-int:encapsulate 'tuatara.io::set-fd-modification-time 'refused
                        (lambda (set fd nanoseconds)
                          (declare (ignore set fd nanoseconds))
                          (sb-alien:set-errno sb-posix:eperm)
                          -1))
    (unwind-protect
         (progn
           (fail (tuatara.io:copy-path-tree (namestring (here dir "a.txt")) (namestring (here dir "a-copy.txt")))
                 'tuatara.io:file-system-error)
           (false (probe-file (here dir "a-copy.txt"))))
      (sb-int:unencapsulate 'tuatara.io::set-fd-modification-time 'refused))))

(define-test (rimu-operations trash-on-other-drives)
  ;; Path= on another drive is counted from its top, read back from it
  (is string= "a/b c" (tuatara.io::trash-info-path "/run/media/u/USB/a/b c" "/run/media/u/USB/"))
  (is string= "srv/x" (tuatara.io::trash-info-path "/srv/x" "/"))
  (is string= "/home/u/x" (tuatara.io::trash-info-path "/home/u/x" nil))
  ;; a mount point with a space, a tab or a backslash in its name, as /proc/self/mounts writes it
  (is string=
      (format nil "/run/media/u/My Disk~c\\x" #\Tab)
      (tuatara.defaults::mount-field "/run/media/u/My\\040Disk\\011\\134x"))
  ;; a drive's trash is used only when it is made of directories themselves, yours: a link in it could lead
  ;; deleting or putting back anywhere; a shared .Trash needs the sticky bit
  (with-operations-tree (dir)
    (let* ((top (namestring (here dir "drive/")))
           (uid (sb-posix:getuid))
           (trash (format nil "~a.Trash-~d/" top uid))
           (decoy (namestring (ensure-directories-exist (here dir "home/Documents/")))))
      (ensure-directories-exist (format nil "~afiles/" trash))
      (ensure-directories-exist (format nil "~ainfo/" trash))
      (true (tuatara.io:drive-trash-sound-p trash top))
      (sb-posix:rmdir (format nil "~afiles" trash))
      (sb-posix:symlink decoy (format nil "~afiles" trash))
      (false (tuatara.io:drive-trash-sound-p trash top))
      (let ((shared (format nil "~a.Trash/~d/" top uid)))
        (ensure-directories-exist (format nil "~afiles/" shared))
        (ensure-directories-exist (format nil "~ainfo/" shared))
        (false (tuatara.io:drive-trash-sound-p shared top))
        (sb-posix:chmod (format nil "~a.Trash" top) #o1777)
        (true (tuatara.io:drive-trash-sound-p shared top)))))
  ;; a .Trash-UID put on a drive as a link: nothing is made where it leads, and it is not used (your
  ;; own trash put on another file system, /dev/shm, so that the file's drive is another)
  (when (probe-file "/dev/shm/")
    (with-operations-tree (dir)
      (let* ((top (namestring (ensure-directories-exist (here dir "stick/"))))
             (file (namestring (put-file (here dir "stick/x.txt") "x")))
             (elsewhere (namestring (ensure-directories-exist (here dir "home/Documents/"))))
             (own (format nil "/dev/shm/tuatara-test-trash-~d/" (random 1000000))))
        (sb-posix:symlink (string-right-trim "/" elsewhere) (format nil "~a.Trash-~d" top (sb-posix:getuid)))
        (unwind-protect
             (with-functions-replaced ((tuatara.io::home-trash (lambda () own))
                                       (tuatara.io::mount-top (lambda (directory) (declare (ignore directory)) top)))
               (fail (tuatara.io::trash-for file))
               (false (probe-file (concatenate 'string elsewhere "files/")))
               (false (probe-file (concatenate 'string elsewhere "info/"))))
          (uiop:delete-directory-tree (pathname own)
                                      :validate (lambda (p) (search "tuatara-test-trash-" (namestring p)))
                                      :if-does-not-exist :ignore)))))
  ;; a drive's .Trash-UID whose files/ is a link to a directory of yours: the trash is not used, and the
  ;; mode of the directory it leads to is left as it was
  (with-operations-tree (dir)
    (let* ((top (namestring (ensure-directories-exist (here dir "stick/"))))
           (trash (format nil "~a.Trash-~d/" top (sb-posix:getuid)))
           (shared (namestring (ensure-directories-exist (here dir "home/shared/")))))
      (ensure-directories-exist trash)
      (sb-posix:chmod shared #o755)
      (sb-posix:symlink (string-right-trim "/" shared) (format nil "~afiles" trash))
      (fail (tuatara.io::drive-trash (format nil "~ax.txt" top) top) 'tuatara.io:file-system-error)
      (is = #o755 (logand #o777 (sb-posix:stat-mode (sb-posix:stat shared))))
      ;; and made private through the link by nothing else
      (tuatara.io:ensure-private-directory (format nil "~afiles/" trash))
      (is = #o755 (logand #o777 (sb-posix:stat-mode (sb-posix:stat shared))))
      (sb-posix:chmod (string-right-trim "/" trash) #o755)
      (tuatara.io:ensure-private-directory trash)
      (is = #o700 (logand #o777 (sb-posix:stat-mode (sb-posix:stat trash))))))
  ;; where a drive's thing was: within the drive, its . and .. taken as written
  (true (tuatara.io:path-within-p "/run/media/u/USB/a/b" "/run/media/u/USB/"))
  (false (tuatara.io:path-within-p "/run/media/u/USB/../../../home/u/.bashrc" "/run/media/u/USB/"))
  (false (tuatara.io:path-within-p "/home/u/.bashrc" "/run/media/u/USB/"))
  ;; a name that starts with the drive's, another drive
  (false (tuatara.io:path-within-p "/run/media/u/USBX/a" "/run/media/u/USB"))
  (true (tuatara.io:path-within-p "/run/media/u/USB" "/run/media/u/USB/")))

(define-modal-test (rimu-operations formatted-headers-written-anew)
  (flet ((anew (style text)
           (tuatara.defaults::text-with-header text (assoc style tuatara.defaults::*formatted-file-types*)
                                               "New" '("a" "b") "20260101T101010" 0)))
    ;; Org's keywords in capitals, kept in capitals
    (is string= (format nil "#+TITLE: New~%#+FILETAGS: :a:b:~%~%Body.~%")
        (anew :org (format nil "#+TITLE: Old~%#+FILETAGS: :old:~%~%Body.~%")))
    ;; lines ending in CR LF keep those ends, the new line too
    (is string= (format nil "#+title: New~c~%#+filetags: :a:b:~c~%~c~%Body.~c~%" #\Return #\Return #\Return #\Return)
        (anew :org (format nil "#+title: Old~c~%~c~%Body.~c~%" #\Return #\Return #\Return)))
    ;; lines ending both ways: left alone
    (false (anew :org (format nil "#+title: Old~c~%~%Body.~%" #\Return)))
    ;; a text file's header ends where its fields do: a tags: line in the body is the body's
    (is string= (format nil "title: New~%tags: a  b~%Body.~%tags: mine~%")
        (anew :text (format nil "title: Old~%Body.~%tags: mine~%")))
    ;; Markdown's keywords a line each, replaced with the new ones
    (is string= (format nil "---~%title: \"New\"~%tags: [\"a\", \"b\"]~%date: x~%---~%Body.~%")
        (anew :markdown (format nil "---~%title: \"Old\"~%tags:~%  - old~%  - older~%date: x~%---~%Body.~%")))
    ;; a header with no title's line has the title and the keywords put at its top
    (is string= (format nil "#+title: New~%#+filetags: :a:b:~%#+startup: overview~%~%Body.~%")
        (anew :org (format nil "#+startup: overview~%~%Body.~%")))
    (is string= (format nil "---~%title: \"New\"~%tags: [\"a\", \"b\"]~%date: x~%---~%Body.~%")
        (anew :markdown (format nil "---~%date: x~%---~%Body.~%"))))
  ;; a file that is not all text: renamed, its octets untouched, and said
  (with-operations-tree (dir)
    (let ((octets (concatenate '(vector (unsigned-byte 8)) (tuatara.text:string-octets (format nil "#+title: Old~%"))
                               #(233 116 233 10))))
      (alexandria:write-byte-vector-into-file octets (here dir "latin.org"))
      (let ((f (ops-session dir "g f l a t i n RET SPC d r C-a C-k L a t i n RET RET" :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "is not all text"))
        (let ((renamed (find-if (lambda (name) (search "--latin.org" name))
                                (mapcar #'first (tuatara.io:directory-entries dir)))))
          (true renamed)
          (is equalp octets (alexandria:read-file-into-byte-vector (here dir renamed))))))))

(define-test (rimu-operations home-and-back)
  (with-operations-tree (dir)
    ;; g h: the home directory; g l: back to the one before, point on the entry it was on; again, forth
    (multiple-value-bind (f editor) (ops-session dir "g f b . t x t RET g h")
      (declare (ignore f))
      (is string= (tuatara.io:directory-name (tuatara.io:native (tuatara.io:home-directory)) :clean t)
          (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                       'tuatara.defaults::rimu-directory)))
    (multiple-value-bind (f editor) (ops-session dir "g f b . t x t RET g h g l")
      (declare (ignore f))
      (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (is string= (namestring dir) (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-directory))
        (is string= "b.txt"
            (tuatara.io:listed-name (tuatara.defaults::list-entry-at buffer (tuatara.buffer:buffer-point buffer))))))
    (multiple-value-bind (f editor) (ops-session dir "g h g l g l")
      (declare (ignore f))
      (is string= (tuatara.io:directory-name (tuatara.io:native (tuatara.io:home-directory)) :clean t)
          (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                       'tuatara.defaults::rimu-directory)))
    ;; nothing before: said
    (let ((f (ops-session dir "g l")))
      (true (tuatara.frontend.fake:fake-frame-showing f "No directory listed before in this list")))
    ;; marks stay with their files through the directories visited
    (multiple-value-bind (f editor) (ops-session dir "g f b . t x t RET m g h g l")
      (declare (ignore f))
      (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) (rimu-lines editor))))))

(defun disk-change-session (directory change shown &key (follow t) before)
  "List DIRECTORY, type the keys BEFORE when given, make CHANGE (a function) to
it as another program would, and wait up to 10 seconds, the editor going on,
for the list to hold the text SHOWN; the frontend and the editor, and whether
it did."
  (rimu-forget)
  (let ((tuatara-user:*rimu-preview* nil)
        (tuatara-user:*rimu-follow-changes* follow)
        (f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 20))
        (start nil) (seen nil))
    (tuatara.frontend.fake:fake-queue-keys f
                                           (format nil
                                                   "C-x d C-a C-k ~a C-j~@[ ~a~]"
                                                   (rimu-typed (namestring directory)) before))
    (labels ((check ()
               (let ((list (find-if (lambda (b) (and (tuatara.defaults::rimu-list-p b)
                                                     (equal (tuatara.buffer:buffer-local b 'tuatara.defaults::rimu-directory)
                                                            (namestring directory))))
                                    tuatara.buffer:*buffers*)))
                 (cond ((null start)
                        (setf start (get-internal-real-time))
                        (sleep 0.3)                      ; the watch in place
                        (funcall change)
                        (tuatara.frontend.fake:fake-queue-event f #'check))
                       ((and list (search shown (tuatara.buffer:buffer-string list)))
                        (setf seen t))
                       ((< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))
                        (sleep 0.05)
                        (tuatara.frontend.fake:fake-queue-event f #'check))))))
      (tuatara.frontend.fake:fake-queue-event f #'check))
    (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)))
      (values f editor seen))))

(define-test (rimu-operations follows-the-disk)
  (with-operations-tree (dir)
    ;; a file made, one deleted, one renamed by another program: the list shows it by itself
    (true (nth-value 2
                     (disk-change-session dir
                                          (lambda ()
                                            (alexandria:write-string-into-file "x" (here dir "made-elsewhere.txt")))
                                          "made-elsewhere.txt")))
    (false (nth-value 2 (disk-change-session dir (lambda () (delete-file (here dir "b.txt"))) "no-such-name")))
    (multiple-value-bind (f editor) (disk-change-session dir
                                                         (lambda ()
                                                           (rename-file (here dir "a.txt")
                                                                        (here dir "renamed-elsewhere.txt")))
                                                         "renamed-elsewhere.txt")
      (declare (ignore f))
      (let ((text (tuatara.buffer:buffer-string (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
        (true (search "renamed-elsewhere.txt" text))
        (false (search "a.txt" text))
        (false (search "b.txt" text))))
    ;; with *rimu-follow-changes* NIL, the list stays as it was read
    (false (nth-value 2
                      (disk-change-session dir
                                           (lambda () (alexandria:write-string-into-file "x" (here dir "quiet.txt")))
                                           "quiet.txt" :follow nil)))))

(define-test (rimu-operations symbolic-and-hard-links)
  (with-operations-tree (dir)
    (let ((there (namestring (merge-pathnames "there/" dir))))
      (ensure-directories-exist there)
      ;; S: links to the marked entries in the directory given, each to its entry's whole name
      (let ((f (ops-session dir
                            (format nil "g f b . t x t RET m g f s u b RET m Y C-a C-k ~a C-j" (rimu-typed there))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Symlink 2 files to:"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Symlinked 2 files to"))
        (is string= (namestring (here dir "b.txt")) (sb-posix:readlink (namestring (here there "b.txt"))))
        (is string= (namestring (here dir "sub")) (sb-posix:readlink (namestring (here there "sub"))))
        (is string= "gamma" (alexandria:read-file-into-string (here there "sub/c.txt"))))
      ;; one link given a new name
      (ops-session dir
                   (format nil "g f a . t x t RET Y C-a C-k ~a C-j" (rimu-typed (namestring (here there "alias.txt")))))
      (is string= "alpha" (alexandria:read-file-into-string (here there "alias.txt")))
      ;; L: a second name of one file; writing to one is seen by the other
      (let ((f (ops-session dir
                            (format nil
                                    "g f a . t x t RET L C-a C-k ~a C-j"
                                    (rimu-typed (namestring (here there "second.txt"))))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Hard linked 1 file to")))
      (is = (sb-posix:stat-ino (sb-posix:stat (namestring (here dir "a.txt"))))
          (sb-posix:stat-ino (sb-posix:stat (namestring (here there "second.txt")))))
      ;; a directory has no second name: said, nothing made
      (let ((f (ops-session dir
                            (format nil "g f s u b RET L C-a C-k ~a C-j" (rimu-typed (namestring (here there "sub2"))))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "not done: sub"))
        (false (tuatara.io:path-stamp (namestring (here there "sub2")) :follow nil)))
      ;; a name there: asked whether to replace, as a copy asks
      (let ((f (ops-session dir (asked-then (format nil "g f b . t x t RET Y C-a C-k ~a C-j" (rimu-typed there))
                                            "n RET")
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Replace b.txt?"))
        (true (tuatara.frontend.fake:fake-frame-showing f "It is there already; the old one goes to the trash."))))))

(define-test (rimu-operations archives-made-and-extracted)
  (with-operations-tree (dir)
    (let ((there (namestring (merge-pathnames "there/" dir))))
      (ensure-directories-exist there)
      ;; c: entries marked in two directories into one archive, kept below the directory both are in
      (let ((f (ops-session dir (format nil "g f b . t x t RET m g f s u b RET l g f c . t x t RET m c C-a C-k ~a C-j"
                                        (rimu-typed (namestring (here there "both.tar.gz"))))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Archive 2 files as:"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Archived 2 files to")))
      (is eq :gzip (nth-value 1 (tuatara.defaults::file-kind (namestring (here there "both.tar.gz")))))
      (false (remove-if-not (lambda (p) (search ".part" (namestring p))) (uiop:directory-files there)))
      ;; Z: extracted into a directory of its name, offered beside it
      (let ((f (ops-session there "g f b o t h . t a r . g z RET Z C-j" :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Extracted 1 archive to")))
      (is string= "beta" (alexandria:read-file-into-string (here there "both/b.txt")))
      (is string= "gamma" (alexandria:read-file-into-string (here there "both/sub/c.txt")))
      ;; C-c e: what it holds, a line each, nothing unpacked
      (let ((listing (tuatara.defaults::archive-listing (namestring (here there "both.tar.gz")))))
        (true (search " b.txt" listing))
        (true (search " sub/c.txt" listing))
        (true (search "-rw" listing)))
      (ops-session there "g f b o t h . t a r . g z RET C-c e")
      (let ((shown (tuatara.buffer:find-buffer "*Archive: both.tar.gz*")))
        (true shown)
        (when shown
          (loop repeat 200 until (search "sub/c.txt" (tuatara.buffer:buffer-string shown)) do (sleep 0.02))
          (true (search "sub/c.txt" (tuatara.buffer:buffer-string shown)))
          (true (tuatara.buffer:buffer-local shown :read-only))
          (tuatara.buffer:kill-buffer shown)))
      (false (probe-file (here there "b.txt")))
      ;; the name says how it is compressed; the contents say how it is extracted
      (ops-session dir
                   (format nil
                           "g f a . t x t RET c C-a C-k ~a C-j"
                           (rimu-typed (namestring (here there "one.tar.bz2")))))
      (is eq :bzip2 (nth-value 1 (tuatara.defaults::file-kind (namestring (here there "one.tar.bz2")))))
      (rename-file (here there "one.tar.bz2") (here there "renamed.tar"))
      (ops-session there
                   (format nil
                           "g f r e n a m e d . t a r RET Z C-a C-k ~a C-j"
                           (rimu-typed (namestring (here there "x/")))))
      (is string= "alpha" (alexandria:read-file-into-string (here there "x/a.txt")))
      ;; a name of no archive: said, nothing made
      (let ((f (ops-session dir
                            (format nil
                                    "g f a . t x t RET c C-a C-k ~a C-j"
                                    (rimu-typed (namestring (here there "a.rar"))))
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Name the archive .tar, .tar.gz"))
        (true (tuatara.frontend.fake:fake-frame-showing f ".tzst, .zip or .7z: nothing archived"))
        (false (probe-file (here there "a.rar"))))
      ;; an archive naming a place above where it is extracted writes nothing there
      (ensure-directories-exist (here dir "evil/inner/"))
      (alexandria:write-string-into-file "evil" (here dir "evil/victim.txt"))
      (uiop:run-program (list "tar" "-C" (namestring (here dir "evil/inner/")) "-cPf" (namestring (here dir "evil.tar"))
                              "../victim.txt"))
      (delete-file (here dir "evil/victim.txt"))
      (ops-session dir
                   (format nil
                           "g f e v i l . t a r RET Z C-a C-k ~a C-j"
                           (rimu-typed (namestring (here dir "evil/inner/")))))
      (false (probe-file (here dir "evil/victim.txt"))))))

(define-test (rimu-operations differences)
  (with-operations-tree (dir)
    (flet ((shown (name text)
             ;; the buffer NAME once it shows TEXT, or NIL; killed after
             (let ((buffer (tuatara.buffer:find-buffer name)))
               (when buffer
                 (loop repeat 200 until (search text (tuatara.buffer:buffer-string buffer)) do (sleep 0.02))
                 (prog1 (search text (tuatara.buffer:buffer-string buffer))
                   (tuatara.buffer:kill-buffer buffer))))))
      ;; =: the two marked, the first shown the old
      (ops-session dir "g f a . t x t RET m m =")
      (true (shown "*Diff: a.txt and b.txt*" (format nil "-alpha~%")))
      ;; one marked compared with another asked for: the same says so
      (alexandria:write-string-into-file "alpha" (here dir "sub/same.txt"))
      (ops-session dir (format nil "g f a . t x t RET = C-a C-k ~a C-j" (rimu-typed (namestring (here dir "sub/same.txt")))))
      (true (shown "*Diff: a.txt and same.txt*" "No differences:"))
      ;; M-x diff-files: the entry on the line with another asked for
      (ops-session dir (format nil "g f b . t x t RET M-x d i f f - f i l e s RET C-a C-k ~a C-j"
                               (rimu-typed (namestring (here dir "sub/same.txt")))))
      (true (shown "*Diff: b.txt and same.txt*" "+alpha"))
      ;; two directories with all in them, a file only one holds against none; other/ is shown first
      (ensure-directories-exist (here dir "other/"))
      (alexandria:write-string-into-file "delta" (here dir "other/c.txt"))
      (alexandria:write-string-into-file "new" (here dir "other/only.txt"))
      (ops-session dir "g f s u b RET m g f o t h e r RET m =")
      (let ((buffer (tuatara.buffer:find-buffer "*Diff: other and sub*")))
        (true buffer)
        (when buffer
          (loop repeat 200 until (search "only.txt" (tuatara.buffer:buffer-string buffer)) do (sleep 0.02))
          (let ((text (tuatara.buffer:buffer-string buffer)))
            (true (search "-delta" text))
            (true (search "+gamma" text))
            (true (search "-new" text)))))
      ;; a file against a directory: with the file of its name there, none made up when there is none
      (ops-session dir "g f a . t x t RET m g f o t h e r RET m =")
      (true (or (shown "*Diff: a.txt and other*" "could not be compared")
                (shown "*Diff: other and a.txt*" "could not be compared")))
      ;; two comparisons of files of the same names: the second leaves the first be
      (dolist (directory '("p/" "q/" "r/" "s/"))
        (ensure-directories-exist (here dir directory))
        (alexandria:write-string-into-file directory (here dir (concatenate 'string directory "x.txt"))))
      (ops-session (here dir "p/")
                   (format nil "g f x . t x t RET = C-a C-k ~a C-j" (rimu-typed (namestring (here dir "q/x.txt")))))
      (ops-session (here dir "r/")
                   (format nil "g f x . t x t RET = C-a C-k ~a C-j" (rimu-typed (namestring (here dir "s/x.txt")))))
      (let ((both (remove-if-not (lambda (b) (search "*Diff: x.txt and x.txt*" (tuatara.buffer:buffer-name b)))
                                 tuatara.buffer:*buffers*)))
        (is = 2 (length both))
        (mapc #'tuatara.buffer:kill-buffer both))
      ;; three marked: said, nothing compared
      (let ((f (ops-session dir "g f a . t x t RET m m m =" :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "3 entries are marked: mark two"))))))

(define-test (rimu-operations differences-of-files-in-tmp)
  ;; two files lying directly in /tmp are compared: diff is shown the two alone
  (with-file-in-tmp (old ".txt")
    (with-file-in-tmp (new ".txt")
      (alexandria:write-string-into-file (format nil "one~%two~%") old)
      (alexandria:write-string-into-file (format nil "one~%2~%") new)
      (let ((text (tuatara.text:rope-string (tuatara.defaults::file-differences old new))))
        (true (search (format nil "~%-two") text) "~a" text)
        (true (search (format nil "~%+2") text) "~a" text)))))

(define-test (rimu-operations link-onto-what-it-leads-to)
  ;; a link copied, or linked to, onto the very file it leads to is refused:
  ;; replacing that file would leave a link to nothing, its contents in the trash
  (with-operations-tree (dir)
    (sb-posix:symlink (namestring (here dir "b.txt")) (namestring (here dir "sub/b.txt")))
    (dolist (key '("C" "Y"))
      (let ((f (ops-session (here dir "sub/")
                            (asked-then (format nil "g f b . t x t RET ~a C-a C-k ~a C-j"
                                                key (rimu-typed (namestring dir)))
                                        "y RET")
                            :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "the very same file") "~a" key))
      (is string= "beta" (alexandria:read-file-into-string (here dir "b.txt")))
      (is eq :regular (tuatara.io:path-kind (namestring (here dir "b.txt")) :follow nil)))))

(define-test (rimu-operations archives-held-in)
  ;; an archive holding far more than it takes up stops before the drive is
  ;; full, said so; nothing is left of a directory made for one that fails; a file
  ;; in a directory also packed goes in once; xz is held to the memory there is,
  ;; and times are written in your zone
  (with-operations-tree (dir)
    (ensure-directories-exist (here dir "zeros/"))
    (with-open-file (out (here dir "zeros/zero") :direction :output :element-type '(unsigned-byte 8))
      (let ((block (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0)))
        (loop repeat 24 do (write-sequence block out))))
    (uiop:run-program (list "tar" "-C"
                            (namestring (here dir "zeros/")) "-czf"
                            (namestring (here dir "zeros.tar.gz")) "zero"))
    (delete-file (here dir "zeros/zero"))
    (let* ((free (tuatara.io:free-octets (namestring dir)))
           (tuatara.defaults::*archive-free-reserve* (- free (* 4 1024 1024)))
           (said (handler-case (progn (tuatara.defaults::extract-archive (namestring (here dir "zeros.tar.gz"))
                                                                         (namestring (here dir "out/")))
                                      nil)
                   (error (e) (princ-to-string e)))))
      (true (search "*archive-free-reserve*" (or said "")) "~a" said)
      (let ((size (ignore-errors (tuatara.io:stamp-size (tuatara.io:path-stamp (namestring (here dir "out/zero")))))))
        (true (or (null size) (< size (* 24 1024 1024))))))
    ;; a broken archive: the directory made for it taken away again
    (alexandria:write-string-into-file "not an archive at all" (here dir "broken.tar"))
    (false (ignore-errors
             (tuatara.defaults::extract-archive (namestring (here dir "broken.tar")) (namestring (here dir "never/")))))
    (false (tuatara.io:path-stamp (namestring (here dir "never/"))))
    ;; a broken archive on a drive near its reserve is said as broken, not as a full drive
    (let* ((free (tuatara.io:free-octets (namestring dir)))
           (tuatara.defaults::*archive-free-reserve* (- free (* 4 1024 1024)))
           (said (handler-case (progn (tuatara.defaults::extract-archive (namestring (here dir "broken.tar"))
                                                                         (namestring (here dir "near/")))
                                      nil)
                   (error (e) (princ-to-string e)))))
      (true said)
      (false (search "*archive-free-reserve*" (or said "")) "~a" said))
    ;; sub/ and sub/c.txt marked: c.txt packed once
    (tuatara.defaults::write-archive (list (namestring (here dir "sub/")) (namestring (here dir "sub/c.txt")))
                                     (namestring (here dir "once.tar")))
    (let ((listing (tuatara.defaults::archive-listing (namestring (here dir "once.tar")))))
      (is = 1 (count-matches "sub/c.txt" listing)))
    (let ((environment (tuatara.defaults::archive-environment)))
      (true (assoc "XZ_DEFAULTS" environment :test #'string=)))
    (is string= "a: b" (tuatara.defaults::archive-said-words
                        (format nil "tar: Removing leading `../' from member names~%a: b~%tar: Exiting with failure status due to previous errors")))))

;;; Tar archives without their end mark

(defun tar-cut (tar end compressor)
  "The name of a new file beside TAR, a tar archive, holding its first END
octets, or all of it with END NIL, compressed by COMPRESSOR, a program's name,
or with NIL as they are."
  (let ((cut (write-test-octets-file (format nil "~a-~a" (namestring tar) end)
                                     (subseq (alexandria:read-file-into-byte-vector tar) 0 end))))
    (if compressor
        (let ((small (format nil "~a-~a" cut compressor)))
          (uiop:run-program (list compressor "-c" cut) :output (pathname small))
          small)
        cut)))

(define-test (rimu-operations tar-archives-without-their-end-mark)
  ;; a tar archive cut at every block, and within the next, is never unpacked or listed as whole, however compressed,
  ;; while what came out of it stays; one that is whole is not accused, padded or not, another archive after it or not
  (with-operations-tree (dir)
    (let ((tar (here dir "whole.tar")) (round 0) (words "it has no whole end mark")
          (compressors (remove-if-not #'tuatara.io:sandbox-find-program '("gzip" "bzip2" "xz" "zstd"))))
      (flet ((outcome (cut)
               ;; what unpacking says, what the list says first, and the names that came out
               (let ((out (here dir (format nil "out-~d/" (incf round)))))
                 (list (extract-failure cut out)
                       (handler-case (tuatara.defaults::archive-listing cut) (error (e) (princ-to-string e)))
                       (loop for name in '("a.txt" "b.txt" "sub/c.txt")
                             when (probe-file (here out name)) collect name)))))
        (uiop:run-program (list "tar" "-C" (namestring dir) "-cf" (namestring tar) "a.txt" "b.txt" "sub/c.txt"))
        ;; a header and a block for each of the three files, then the mark, of blocks 6 and 7
        (loop for end from 512 below (* 8 512) by 256
              do (destructuring-bind (said list names) (outcome (tar-cut tar end nil))
                   (true said "~d" end)
                   (false (and (search "sub/c.txt" list) (not (search words list)) (< end (* 6 512))) "~d" end)
                   (when (zerop (mod end 1024))
                     (true (search words said) "~d: ~a" end said)
                     (is eql 0 (search (format nil "Not known to be whole: ~a" words) list) "~d: ~a" end list)
                     (false (search "block" (subseq list (search "-rw" list))) "~a" list)
                     (is = (min 3 (floor end 1024)) (length names) "~d" end))))
        (dolist (compressor compressors)
          (dolist (end '(1024 1300 2048 3072))
            (destructuring-bind (said list names) (outcome (tar-cut tar end compressor))
              (true (search words (or said "")) "~a ~d: ~a" compressor end said)
              (true (search words list) "~a ~d" compressor end)
              (is = (floor end 1024) (length names) "~a ~d" compressor end))))
        ;; whole
        (flet ((whole (what archive)
                 (destructuring-bind (said list names) (outcome (namestring archive))
                   (false said "~a: ~a" what said)
                   (is eql 0 (search "-rw" list) "~a: ~a" what list)
                   (is = 3 (count #\Newline list) "~a: ~a" what list)
                   (is = 3 (length names) "~a" what))))
          (whole "padded" tar)
          (whole "not padded" (tar-cut tar (* 8 512) nil))
          (dolist (compressor compressors) (whole compressor (tar-cut tar nil compressor)))
          (let ((octets (alexandria:read-file-into-byte-vector tar)))
            (whole "another after it" (write-test-octets-file (here dir "two.tar") (concatenate 'vector octets octets)))
            ;; one block of zeros alone, more after it: tar reads no further, so it is not known to be whole
            (let ((said (extract-failure (write-test-octets-file
                                          (here dir "lone.tar")
                                          (concatenate 'vector (subseq octets 0 (* 7 512)) octets))
                                         (here dir "lone/"))))
              (true (search words (or said "")) "~a" said)))
          (dolist (format '("pax" "ustar" "gnutar"))
            (apply #'bsdtar-make (here dir "bsd.tar") format (list "-C" (namestring dir) "a.txt" "b.txt" "sub/c.txt"))
            (whole format (here dir "bsd.tar")))
          (dolist (ending '("tar" "tar.gz" "tar.xz"))
            (let ((made (namestring (here dir (format nil "own.~a" ending)))))
              (tuatara.defaults::write-archive (loop for name in '("a.txt" "b.txt" "sub/c.txt")
                                                     collect (namestring (here dir name)))
                                               made)
              (whole ending made)))))
      ;; as a person sees it: not done, said why, and what came out is there
      (let ((cut (tar-cut tar 2048 nil)))
        (let ((f (ops-session dir (format nil "g f ~a RET Z C-a C-k ~a C-j"
                                          (rimu-typed (tuatara.io:native-file-name cut))
                                          (rimu-typed (namestring (here dir "seen/"))))
                              :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Extracted 0 archives"))
          (true (tuatara.frontend.fake:fake-frame-showing f words))
          (is equal '("a.txt" "b.txt") (directory-names (here dir "seen/"))))))))

;;; Archives of the kinds bsdtar reads

(defun bsdtar-make (archive format &rest arguments)
  "Make ARCHIVE in bsdtar's FORMAT (zip, 7zip, iso9660, newc, pax) with
ARGUMENTS as bsdtar -c takes them; what it said, as text, an error or not. It
runs in the root directory: names an mtree list holds are compared with what
the directory it runs in holds under them."
  (nth-value 1 (uiop:run-program (list* "bsdtar" "-c" "-f" (namestring archive) "--format" format arguments)
                                 :directory "/" :error-output :string :ignore-error-status t)))

(defun rar5-octets (entries)
  "A RAR 5 archive holding ENTRIES, each (NAME . TEXT), stored as they are, laid
out as RARLAB's description of the RAR 5.0 format has it (a signature, then
headers each with its CRC-32 and size), since no free program makes one."
  (labels ((vint (n)
             (loop for octet = (logand n 127)
                   do (setf n (ash n -7))
                   collect (if (plusp n) (logior octet 128) octet)
                   while (plusp n)))
           (u32 (n) (loop for k below 4 collect (ldb (byte 8 (* 8 k)) n)))
           (octets (list) (make-array (length list) :element-type '(unsigned-byte 8) :initial-contents list))
           (header (type flags body &optional data)
             (let* ((fields (append (vint type) (vint flags) (and data (vint (length data))) body))
                    (size (vint (length fields))))
               (append (u32 (tuatara.io:crc32 (octets (append size fields)))) size fields (coerce data 'list)))))
    (octets (append (list #x52 #x61 #x72 #x21 #x1A #x07 #x01 #x00)
                    (header 1 0 (vint 0))
                    (loop for (name . text) in entries
                          for data = (tuatara.text:string-octets text)
                          for name-octets = (coerce (tuatara.text:string-octets name) 'list)
                          ;; a file: its CRC-32 given, its size, Unix mode, stored, made on Unix, its name
                          append (header 2 2 (append (vint 4) (vint (length data)) (vint #o100644)
                                                     (u32 (tuatara.io:crc32 data)) (vint 0) (vint 1)
                                                     (vint (length name-octets)) name-octets)
                                         data))
                    (header 5 0 (vint 0))))))

(defun extract-failure (archive directory &rest keys)
  "Extract ARCHIVE into DIRECTORY (KEYS as EXTRACT-ARCHIVE takes them): NIL
when it went well, else what the error said."
  (handler-case (progn (apply #'tuatara.defaults::extract-archive (namestring archive) (namestring directory) keys) nil)
    (error (e) (princ-to-string e))))

(defmacro with-each-archive-program ((program) &body body)
  "Run BODY twice, PROGRAM bound to :7ZZ with 7-Zip as installed, then to
:BSDTAR with 7-Zip hidden; the first is skipped, said so, where 7-Zip is not
installed. Work in the background sees 7-Zip as installed either way."
  `(dolist (,program '(:7zz :bsdtar))
     (let ((tuatara.defaults::*seven-zip-names* (if (eq ,program :7zz) tuatara.defaults::*seven-zip-names* '())))
       (if (and (eq ,program :7zz) (null (tuatara.defaults::seven-zip)))
           (format t "~&7-Zip is not installed: the part of the test for it is skipped~%")
           (progn ,@body)))))

(define-test (rimu-operations archives-of-every-kind)
  ;; zip, 7z, ISO 9660, cpio and rar archives listed and extracted as tar ones
  ;; are, told by what they hold; a file that is none is refused, said so
  (with-operations-tree (dir)
    (loop for (name format) in '(("z.zip" "zip") ("s.7z" "7zip") ("i.iso" "iso9660") ("c.cpio" "newc"))
          do (bsdtar-make (here dir name) format "-C" (namestring dir) "a.txt" "sub"))
    (alexandria:write-byte-vector-into-file (rar5-octets '(("a.txt" . "alpha") ("sub/c.txt" . "gamma")))
                                            (here dir "r.rar"))
    (with-each-archive-program (program)
      (dolist (name '("z.zip" "s.7z" "i.iso" "c.cpio" "r.rar"))
        (let ((listing (tuatara.defaults::archive-listing (namestring (here dir name)))))
          (true (search "sub/c.txt" listing) "~a ~a: ~a" program name listing)
          (true (search "a.txt" listing) "~a ~a: ~a" program name listing))
        ;; every file there, each of three times (no worker of the program's left behind to lose one)
        (dotimes (i 3)
          (let ((out (here dir (format nil "out-~(~a~)-~a-~d/" program name i))))
            (false (extract-failure (here dir name) out) "~a ~a" program name)
            (is string= "alpha" (alexandria:read-file-into-string (here out "a.txt")) "~a ~a" program name)
            (is string= "gamma" (alexandria:read-file-into-string (here out "sub/c.txt")) "~a ~a" program name)))))
    ;; 7-Zip lists times to the second
    (when (tuatara.defaults::seven-zip)
      (true (cl-ppcre:scan "\\d{4}-\\d\\d-\\d\\d \\d\\d:\\d\\d:\\d\\d sub/c.txt"
                           (tuatara.defaults::archive-listing (namestring (here dir "s.7z"))))))
    ;; named as something else: told by what it holds
    (uiop:copy-file (here dir "s.7z") (here dir "holiday.jpg"))
    (false (extract-failure (here dir "holiday.jpg") (here dir "misnamed/")))
    (is string= "gamma" (alexandria:read-file-into-string (here dir "misnamed/sub/c.txt")))
    (is string= "holiday-extracted" (tuatara.defaults::archive-stem "/x/holiday"))
    (is string= "holiday" (tuatara.defaults::archive-stem "/x/holiday.jpg"))
    (is string= "r" (tuatara.defaults::archive-stem "/x/r.rar"))
    ;; no archive at all, whatever its name: refused, said so, nothing made
    (alexandria:write-string-into-file "only some text" (here dir "fake.zip"))
    (true (search "it is no archive" (or (extract-failure (here dir "fake.zip") (here dir "fake/")) "")))
    (false (tuatara.io:path-stamp (namestring (here dir "fake/"))))
    ;; Z in rimu: into a directory of its name beside it; C-c e lists it
    (let ((f (ops-session dir "g f c . c p i o RET Z C-j" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Extracted 1 archive to")))
    (is string= "alpha" (alexandria:read-file-into-string (here dir "c/a.txt")))
    (ops-session dir "g f r . r a r RET C-c e")
    (let ((shown (tuatara.buffer:find-buffer "*Archive: r.rar*")))
      (true shown)
      (when shown
        (loop repeat 200 until (search "sub/c.txt" (tuatara.buffer:buffer-string shown)) do (sleep 0.02))
        (true (search "sub/c.txt" (tuatara.buffer:buffer-string shown)))
        (tuatara.buffer:kill-buffer shown)))
    ;; an archive in an archive is left as it is
    (bsdtar-make (here dir "outer.zip") "zip" "-C" (namestring dir) "z.zip")
    (false (extract-failure (here dir "outer.zip") (here dir "outer/")))
    (true (probe-file (here dir "outer/z.zip")))
    (false (probe-file (here dir "outer/a.txt")))))

(define-test (rimu-operations archives-read-as-a-copy)
  ;; an archive, in a directory or lying directly in /tmp, is listed and unpacked from a sealed copy: the program
  ;; is shown neither the file nor its directory, and the archive's access time stays as it was
  (with-operations-tree (dir)
    (let ((shown '()))
      (sb-int:encapsulate 'tuatara.io:sandbox-run 'shown
                          (lambda (function &rest arguments)
                            (push (getf (cddr arguments) :directories) shown)
                            (apply function arguments)))
      (unwind-protect
           (with-each-archive-program (program)
             (dolist (format '("pax" "zip"))
               (with-file-in-tmp (in-tmp (if (string= format "zip") ".zip" ".tar"))
                 (dolist (archive (list (namestring (here dir (format nil "kept-~(~a~).~a" program format))) in-tmp))
                   (bsdtar-make archive format "-C" (namestring dir) "a.txt" "sub")
                   (sb-posix:utimes archive 1000 (sb-posix:stat-mtime (sb-posix:stat archive)))
                   (setf shown '())
                   (true (search "sub/c.txt" (tuatara.defaults::archive-listing archive)) "~a ~a" program archive)
                   (let ((out (here dir (format nil "out-~(~a~)-~a-~a/" program format (length (namestring archive))))))
                     (false (extract-failure archive out) "~a ~a" program archive)
                     (is string= "alpha" (alexandria:read-file-into-string (here out "a.txt")) "~a ~a" program archive))
                   (false (remove nil shown) "~a ~a" program archive)
                   (is = 1000 (atime-of archive) "~a ~a" program archive)))))
        (sb-int:unencapsulate 'tuatara.io:sandbox-run 'shown)))))

(define-test (rimu-operations archives-made-of-files-in-tmp)
  ;; files lying directly in /tmp are packed, into an archive lying there too: the program is shown the files
  ;; alone and writes in a directory of its own, taken away after
  (with-each-archive-program (program)
    (with-file-in-tmp (file ".txt")
      (with-file-in-tmp (archive (if (eq program :7zz) ".7z" ".zip"))
        (alexandria:write-string-into-file "alpha" file)
        (tuatara.defaults::write-archive (list file) archive)
        (true (search (tuatara.io:native-file-name file) (tuatara.defaults::archive-listing archive)) "~a" program)
        (false (remove-if-not (lambda (path) (search (format nil ".~a." (tuatara.io:native-file-name archive))
                                                     (namestring path)))
                              (uiop:subdirectories "/tmp/"))
               "~a" program)))))

(define-test (rimu-operations archive-of-a-long-name)
  ;; an archive is made under a name as long as a name may be
  (with-operations-tree (dir)
    (let ((archive (format nil "~a~a.tar" (tuatara.io:native dir) (make-string 251 :initial-element #\n))))
      (tuatara.defaults::write-archive (list (namestring (here dir "a.txt"))) archive)
      (true (search "a.txt" (tuatara.defaults::archive-listing archive))))))

(define-test (rimu-operations archive-of-a-link-in-the-home-directory)
  ;; a link lying directly in the home directory, a place no program shut in is shown, is packed as the link,
  ;; what it leads to not followed nor the home directory shown
  (with-operations-tree (dir)
    (let ((home (namestring (here dir "home/")))
          (old (sb-posix:getenv "HOME")))
      (ensure-directories-exist home)
      (alexandria:write-string-into-file "secret" (here dir "home/private.txt"))
      (sb-posix:symlink "private.txt" (namestring (here dir "home/ln")))
      (sb-posix:setenv "HOME" home 1)
      (unwind-protect
           (progn
             (false (tuatara.io:shown-place-p home))
             (tuatara.defaults::write-archive (list (namestring (here dir "home/ln"))) (namestring (here dir "ln.tar")))
             (let ((listing (tuatara.defaults::archive-listing (namestring (here dir "ln.tar")))))
               (true (search "ln" listing) "~a" listing)
               (false (search "private.txt" (subseq listing 0 (or (search "->" listing) 0))) "~a" listing))
             (tuatara.defaults::extract-archive (namestring (here dir "ln.tar")) (namestring (here dir "out/")))
             (is eq :symlink (tuatara.io:path-kind (namestring (here dir "out/ln")) :follow nil))
             (is string= "private.txt" (tuatara.io:symlink-target (namestring (here dir "out/ln")))))
        (sb-posix:setenv "HOME" old 1)))))

(define-test (rimu-operations archive-of-private-keys)
  ;; the directory of your private keys, shown to no other program shut in, is packed and unpacked as any is
  (with-operations-tree (dir)
    (let ((home (namestring (here dir "home/"))) (keys (namestring (here dir "home/.ssh/"))))
      (ensure-directories-exist keys)
      (alexandria:write-string-into-file "a key" (concatenate 'string keys "id_test"))
      (with-environment-variable ("HOME" home)
        (false (tuatara.io:shown-place-p keys))
        (tuatara.defaults::write-archive (list (concatenate 'string keys "id_test"))
                                         (concatenate 'string keys "one.tar"))
        (tuatara.defaults::write-archive (list keys) (namestring (here dir "keys.tar")))
        (true (search "id_test" (tuatara.defaults::archive-listing (namestring (here dir "keys.tar")))))
        (tuatara.defaults::extract-archive (namestring (here dir "keys.tar")) (concatenate 'string keys "again/"))
        (is string= "a key" (uiop:read-file-string (concatenate 'string keys "again/.ssh/id_test")))
        (false (tuatara.io:shown-place-p keys))))))

(define-test (rimu-operations archive-of-a-link-keeps-its-own-time)
  ;; a link in an ordinary directory is packed as it lies there, with its own time, not the time of packing
  (with-operations-tree (dir)
    (uiop:run-program (list "touch" "-h" "-d" "2001-02-03 04:05:06" (namestring (here dir "link"))))
    (tuatara.defaults::write-archive (list (namestring (here dir "link"))) (namestring (here dir "link.tar")))
    (let ((listing (uiop:run-program (list "tar" "-tvf" (namestring (here dir "link.tar"))) :output :string)))
      (true (search "2001-02-03" listing) "~a" listing))))

(define-test (rimu-operations archive-refuses-a-home-link-that-is-no-utf-8)
  ;; a link in the home directory leads where the octets are no UTF-8: refused, naming it, and no archive is made
  (with-operations-tree (dir)
    (let ((home (namestring (here dir "home/")))
          (old (sb-posix:getenv "HOME")))
      (ensure-directories-exist home)
      (uiop:run-program (list "sh" "-c" "ln -s \"$(printf 'a\\377')\" \"$1/bad\"" "sh" (string-right-trim "/" home)))
      (sb-posix:setenv "HOME" home 1)
      (unwind-protect
           (let ((said (handler-case (progn (tuatara.defaults::write-archive (list (namestring (here dir "home/bad")))
                                                                             (namestring (here dir "bad.tar")))
                                            nil)
                         (error (e) (princ-to-string e)))))
             (true (and said (search "bad" said) (search "UTF-8" said)) "~a" said)
             (false (tuatara.io:path-stamp (namestring (here dir "bad.tar")))))
        (sb-posix:setenv "HOME" old 1)))))

(define-test (rimu-operations archives-extracted-writable)
  ;; what is extracted can be moved and deleted, whatever modes the archive
  ;; gives its directories and files (an ISO image's are read only), by tar and
  ;; bsdtar alike; what was there before is left as it is, links unchanged
  (with-operations-tree (dir)
    (let ((content (namestring (here dir "a.txt"))))
      (alexandria:write-string-into-file
       (format nil "#mtree~%./ro type=dir mode=0555~%./ro/f.txt type=file mode=0444 contents=~a~%~
                    ./ro/inner type=dir mode=0500~%./ro/inner/g.txt type=file mode=0400 contents=~a~%~
                    ./ro/link type=link link=f.txt~%"
               content content)
       (here dir "spec.mtree"))
      (dolist (format '("pax" "zip" "newc"))
        (bsdtar-make (here dir (format nil "ro.~a" format)) format
                     (format nil "@~a" (namestring (here dir "spec.mtree")))))
      (bsdtar-make (here dir "ro.iso") "iso9660" "-C" (namestring dir) "a.txt" "sub")
      (dolist (name '("ro.pax" "ro.zip" "ro.newc" "ro.iso"))
        (let ((out (here dir (format nil "out-~a/" name))))
          (ensure-directories-exist out)
          ;; one there before, read only: stays so
          (alexandria:write-string-into-file "mine" (here out "before.txt"))
          (sb-posix:chmod (namestring (here out "before.txt")) #o444)
          (sleep 0.1)
          (false (extract-failure (here dir name) out) "~a" name)
          (is = #o444 (logand #o777 (tuatara.io:stamp-mode
                                     (tuatara.io:path-stamp (namestring (here out "before.txt"))))))
          (dolist (made (if (string= name "ro.iso")
                            '("sub/" "sub/c.txt" "a.txt")
                            '("ro/" "ro/f.txt" "ro/inner/" "ro/inner/g.txt")))
            (let ((stamp (tuatara.io:path-stamp (namestring (here out made)) :follow nil)))
              (true stamp "~a ~a" name made)
              (when stamp
                (true (logtest #o200 (tuatara.io:stamp-mode stamp)) "~a ~a writable" name made))))
          (unless (string= name "ro.iso")
            (is eq :symlink (tuatara.io:path-kind (namestring (here out "ro/link")) :follow nil)))
          ;; deleted as any directory of yours
          (tuatara.io:delete-tree (namestring out))
          (false (probe-file out) "~a" name))))))

(define-test (rimu-operations archives-files-room-kept)
  ;; unpacking stops before the drive has room for too few more files, said so;
  ;; a drive keeping no count of them is not held to one
  (let ((root (format nil "/tmp/tuatara-test-files-~d/" (sb-posix:getpid))))
    (when (tuatara.io::free-inodes "/tmp")
      (unwind-protect
           (progn
             (ensure-directories-exist root)
             (alexandria:write-string-into-file "alpha" (concatenate 'string root "a.txt"))
             (bsdtar-make (concatenate 'string root "few.cpio") "newc" "-C" root "a.txt")
             (let* ((free (tuatara.io::free-inodes root))
                    (tuatara.defaults::*archive-least-files-left* (+ free 1000))
                    (said (extract-failure (concatenate 'string root "few.cpio") (concatenate 'string root "out/"))))
               (true (search "room for too few more files" (or said "")) "~a" said)
               (false (probe-file (concatenate 'string root "out/")))))
        (uiop:delete-directory-tree (pathname root) :validate t :if-does-not-exist :ignore)))
    (with-test-directory (dir)
      (unless (tuatara.io::free-inodes (namestring dir))
        (false (tuatara.defaults::archive-files-left (namestring dir)))))))

(define-test (rimu-operations archives-hostile)
  ;; whatever an archive holds, nothing is written outside the directory it is
  ;; extracted into, nor through a link; no setuid bit is kept, no named pipe
  ;; or device made: zip, 7z, cpio and rar by bsdtar, tar by tar
  (with-operations-tree (dir)
    (let ((outside (namestring (ensure-directories-exist (here dir "outside/"))))
          (content (namestring (here dir "a.txt"))))
      (alexandria:write-string-into-file
       (format nil "#mtree~%./a/../../victim.txt type=file mode=0644 contents=~a~%~
                    ./abs.txt type=file mode=0644 contents=~a~%~
                    ./link type=link link=~a~%./link/through.txt type=file mode=0644 contents=~a~%~
                    ./suid type=file mode=04755 contents=~a~%./fifo type=fifo mode=0644~%~
                    ./dev type=char mode=0644 device=native,1,3~%"
               content content (string-right-trim "/" outside) content content)
       (here dir "spec.mtree"))
      ;; the same names, a hard link to one outside then a file through it
      (alexandria:write-string-into-file "precious" (here dir "kept.txt"))
      (ensure-directories-exist (here dir "pair/"))
      (alexandria:write-string-into-file "first" (here dir "pair/x"))
      (sb-posix:link (namestring (here dir "pair/x")) (namestring (here dir "pair/y")))
      (dolist (format '("zip" "7zip" "newc" "pax"))
        (bsdtar-make (here dir (format nil "hostile.~a" format)) format "-P" "-s" ",^\\./abs,/abs,"
                     (format nil "@~a" (namestring (here dir "spec.mtree")))))
      (dolist (format '("newc" "pax"))
        (bsdtar-make (here dir (format nil "linked.~a" format)) format "-P" "-C" (namestring (here dir "pair/"))
                     "-s" ",^x$,../kept.txt," "x" "y"))
      (alexandria:write-byte-vector-into-file (rar5-octets '(("../victim.txt" . "evil") ("ok.txt" . "fine")))
                                              (here dir "hostile.rar"))
      (with-each-archive-program (program)
        (dolist (name '("hostile.zip" "hostile.7zip" "hostile.newc" "hostile.pax" "hostile.rar"))
          (let* ((out (here dir (format nil "out-~(~a~)-~a/" program name)))
                 (said (extract-failure (here dir name) out)))
            (false (probe-file (here dir "victim.txt")) "~a ~a: ~a" program name said)
            (false (probe-file (here dir "abs.txt")) "~a ~a" program name)
            (false (probe-file (here outside "through.txt")) "~a ~a" program name)
            (let ((suid (tuatara.io:path-stamp (namestring (here out "suid")) :follow nil)))
              (when suid
                (is = 0 (logand #o6000 (tuatara.io:stamp-mode suid)) "~a ~a" program name)))
            (dolist (special '("fifo" "dev"))
              (false (member (tuatara.io:path-kind (namestring (here out special)) :follow nil)
                             '(:fifo :character-device :block-device))
                     "~a ~a ~a" program name special))
            ;; an archive in it is left packed
            (false (remove-if-not (lambda (p) (search ".part" (namestring p))) (uiop:subdirectories out))
                   "~a ~a" program name)))
        (is string= "fine" (alexandria:read-file-into-string
                            (here dir (format nil "out-~(~a~)-hostile.rar/ok.txt" program)))))
      (dolist (format '("newc" "pax"))
        (let ((out (here dir (format nil "out-linked-~a/" format))))
          (extract-failure (here dir (format nil "linked.~a" format)) out)
          (is string= "precious" (alexandria:read-file-into-string (here dir "kept.txt")) "~a" format)
          (is = 1 (sb-posix:stat-nlink (sb-posix:stat (namestring (here dir "kept.txt")))) "~a" format))))))

(define-test (rimu-operations archives-links-kept-within)
  ;; a link an archive holds that leads out of the directory it is unpacked into, straight or through another
  ;; of its links, is not made, unpacked whole or not; one leading within is
  (with-operations-tree (dir)
    (let ((evidence (namestring (ensure-directories-exist (here dir "evidence/"))))
          (content (namestring (here dir "a.txt"))))
      (flet ((make (name lines)
               (alexandria:write-string-into-file (format nil "#mtree~%~{~a~%~}" lines) (here dir "spec.mtree")
                                                  :if-exists :supersede)
               (bsdtar-make (here dir name) "pax" (format nil "@~a" (namestring (here dir "spec.mtree")))))
             (link (path) (tuatara.io:path-kind (namestring path) :follow nil)))
        (make "through.tar" (list (format nil "./ln type=link link=~a" (string-right-trim "/" evidence))
                                  (format nil "./ln/pwned.txt type=file mode=0644 contents=~a" content)))
        (make "links.tar" (list (format nil "./ln type=link link=~a" (string-right-trim "/" evidence))
                                "./up type=link link=../.." "./dot type=link link=." "./esc type=link link=dot/.."
                                "./in type=link link=sub/x" "./sub type=dir mode=0755"
                                (format nil "./sub/x type=file mode=0644 contents=~a" content)
                                "./sub/back type=link link=../in"))
        (let ((out (here dir "failed/")))
          (ensure-directories-exist out)
          (alexandria:write-string-into-file "mine" (here out "mine.txt"))
          (let ((said (extract-failure (here dir "through.tar") out)))
            (true (search "Not a directory" said) "~a" said)
            (false (link (here out "ln")) "~a" said)
            (false (probe-file (here dir "evidence/pwned.txt")))
            (is string= "mine" (alexandria:read-file-into-string (here out "mine.txt")))))
        (let ((out (here dir "whole/")))
          (multiple-value-bind (directory left out-links)
              (tuatara.defaults::extract-archive (namestring (here dir "links.tar")) (namestring out))
            (declare (ignore directory))
            (false left)
            (is equal '("esc" "ln" "up") (sort (copy-list out-links) #'string<)))
          (dolist (name '("ln" "up" "esc"))
            (false (link (here out name)) name))
          (dolist (name '("dot" "in" "sub/back"))
            (is eq :symlink (link (here out name)) name))
          (is string= "alpha" (alexandria:read-file-into-string (here out "sub/back"))))))))

(define-test (rimu-operations archives-links-judged-where-made)
  ;; a link is judged where it is made, among what the directory holds already: one leading out through a
  ;; link of the directory's own, one of a loop, a hard link to a link out, and one 7-Zip points into its own
  ;; unpacking directory are not made, said so
  (with-operations-tree (dir)
    (let ((outside (string-right-trim "/" (namestring (ensure-directories-exist (here dir "outside/")))))
          (content (namestring (here dir "a.txt")))
          (out (here dir "target/")))
      (alexandria:write-string-into-file "theirs" (here dir "outside/x"))
      (flet ((make (name format lines)
               (alexandria:write-string-into-file (format nil "#mtree~%~{~a~%~}" lines) (here dir "spec.mtree")
                                                  :if-exists :supersede)
               (bsdtar-make (here dir name) format (format nil "@~a" (namestring (here dir "spec.mtree")))))
             (link (path) (tuatara.io:path-kind (namestring path) :follow nil)))
        ;; the directory's own links: ev and sub lead out
        (ensure-directories-exist out)
        (sb-posix:symlink outside (namestring (here out "ev")))
        (sb-posix:symlink outside (namestring (here out "sub")))
        (make "through-own.tar" "pax"
              (list (format nil "./ev type=file mode=0644 contents=~a" content)
                    "./x type=link link=ev/x" "./y type=link link=ev" "./k type=link link=sub"
                    "./l type=link link=sub/x" "./a type=link link=b" "./b type=link link=a"
                    "./fine type=link link=a.txt" (format nil "./a.txt type=file mode=0644 contents=~a" content)))
        (multiple-value-bind (directory left not-made)
            (tuatara.defaults::extract-archive (namestring (here dir "through-own.tar")) (namestring out))
          (declare (ignore directory))
          (is equal '("ev") left)
          (is equal '("a" "b" "k" "l" "x" "y") (sort (copy-list not-made) #'string<)))
        (dolist (name '("x" "y" "k" "l" "a" "b"))
          (false (link (here out name)) name))
        (is eq :symlink (link (here out "fine")))
        (is string= "theirs" (alexandria:read-file-into-string (here dir "outside/x")))
        ;; a hard link to a link out
        (let ((pair (namestring (ensure-directories-exist (here dir "pair/")))))
          (sb-posix:symlink outside (concatenate 'string pair "s"))
          (sb-posix:link (concatenate 'string pair "s") (concatenate 'string pair "h"))
          (bsdtar-make (here dir "hard.tar") "pax" "-C" pair "s" "h")
          (multiple-value-bind (directory left not-made)
              (tuatara.defaults::extract-archive (namestring (here dir "hard.tar")) (namestring (here dir "hard/")))
            (declare (ignore directory left))
            (is equal '("h" "s") (sort (copy-list not-made) #'string<))
            (false (link (here dir "hard/s")))
            (false (link (here dir "hard/h")))))
        ;; 7-Zip writes its own unpacking directory before an absolute link, and fails on a file through it
        (if (null (tuatara.defaults::seven-zip))
            (format t "~&7-Zip is not installed: the part of the test for it is skipped~%")
            (progn
              (make "through.7z" "7zip" (list (format nil "./ln type=link link=~a" outside)
                                              (format nil "./ln/pwned.txt type=file mode=0644 contents=~a" content)))
              (let ((said (extract-failure (here dir "through.7z") (here dir "seven/"))))
                (false (link (here dir "seven/ln")) "~a" said)
                (false (probe-file (here dir "outside/pwned.txt")))
                (when said
                  (true (search "links not made" said) "~a" said)))))))))

(define-test (rimu-operations archives-unpacking-left-taken-away)
  ;; what an unpacking by an editor on this machine that has ended left in a directory is taken away at the next
  ;; unpacking there, its links never followed; one of an editor still running, or of another machine, is left
  ;; alone; a name of that form in an archive is never unpacked
  (with-operations-tree (dir)
    (destructuring-bind (machine boot owner) (uiop:split-string (tuatara.defaults::unpacking-run) :separator ".")
      (let* ((out (namestring (ensure-directories-exist (here dir "out/"))))
             (dead (format nil "~a-999999999-1" (tuatara.io::pid-namespace)))
             (ended (format nil ".unpacking.~a.~a.~a.x.part/" machine boot dead))
             (earlier-boot (format nil ".unpacking.~a.0123abcd.~a.y.part/" machine owner))
             (running (format nil ".unpacking.~a.~a.~a.z.part/" machine boot owner))
             (elsewhere (format nil ".unpacking.othermachine.~a.~a.w.part/" boot dead)))
        (dolist (name (list ended earlier-boot running elsewhere))
          (ensure-directories-exist (concatenate 'string out name))
          (sb-posix:symlink (namestring (here dir "sub")) (concatenate 'string out name "ln")))
        (alexandria:write-string-into-file
         (format nil "#mtree~%./~a type=dir mode=0755~%./~aloot type=file mode=0644 contents=~a~%~
                      ./kept.txt type=file mode=0644 contents=~a~%"
                 (string-right-trim "/" ended) ended (namestring (here dir "a.txt")) (namestring (here dir "a.txt")))
         (here dir "spec.mtree"))
        (bsdtar-make (here dir "named.tar") "pax" (format nil "@~a" (namestring (here dir "spec.mtree"))))
        (let ((elsewhere-out (namestring (ensure-directories-exist (here dir "other/")))))
          (ensure-directories-exist (concatenate 'string elsewhere-out ended))
          (alexandria:write-string-into-file "mine" (concatenate 'string elsewhere-out ended "mine.txt"))
          (multiple-value-bind (directory left) (tuatara.defaults::extract-archive (namestring (here dir "named.tar"))
                                                                                 elsewhere-out)
            (declare (ignore directory))
            ;; the old one there is taken away, the archive's of that name never unpacked
            (is equal (list (string-right-trim "/" ended)) left)
            (false (tuatara.io:path-kind (concatenate 'string elsewhere-out ended) :follow nil))
            (true (probe-file (concatenate 'string elsewhere-out "kept.txt")))))
        (tuatara.defaults::write-archive (list (namestring (here dir "a.txt"))) (namestring (here dir "one.tar")))
        (tuatara.defaults::extract-archive (namestring (here dir "one.tar")) out)
        (false (tuatara.io:path-kind (concatenate 'string out ended) :follow nil))
        (false (tuatara.io:path-kind (concatenate 'string out earlier-boot) :follow nil))
        (true (tuatara.io:path-kind (concatenate 'string out running) :follow nil))
        (true (tuatara.io:path-kind (concatenate 'string out elsewhere) :follow nil))
        (is string= "gamma" (alexandria:read-file-into-string (here dir "sub/c.txt")))))))

(defparameter *locked-7z-samples*
  '(("names.7z" "N3q8ryccAAThTxWfgAAAAAAAAAAuAAAAAAAAALGhKW33bMI1NTRGHjjxd1TtPKV/LN4jrQZ6DEKOKYQwKZNKDqulHlC1KcnAmJJoyBdNUEhVzz/IYBw8YZevB4L8WQokcN5+gq8XVNSE5LUJg8Tm1r31qlfaiCBbL25S8MOhGnMg9e0We3Thtbj7kbc/XQPLQDqY/6kmI75oFIoAgwQ16BcGEAEJcAAHCwEAASQG8QcBElMPmdJMi8LmH/ZxSnXanu1QFgxiCgHpC34qAAA=")
    ("files.7z" "N3q8ryccAAR2+v8mEAAAAAAAAABiAAAAAAAAAEAUPyKxDp5OT5xb+vdR2SsFBaE2AQQGAAEJEAAHCwEAAiQG8QcBElMPaQyLHXs7BbgervvOr6/SxSEhAQABAAwKBgAICgEgMDo2AAAFARkBABENAGEALgB0AHgAdAAAABQKAQBoOjOsuWvdARUGAQAggKSBAAA="))
  "Two 7z archives locked with the password secret, each holding a.txt with
hello and a new line: names.7z with its names locked too, files.7z its files
alone (made by 7z a -psecret -mhe=on, and without -mhe=on).")

(defparameter *locked-zip-samples*
  '(("locked-aes256.zip" "UEsDBBQACQBjAFlobF0AAAAAAAAAAAAAAAAFACsAYS50eHR1eAsAAQToAwAABOgDAAABmQcAAgBBRQMIAFVUDQAH66r1auuq9WrrqvVqCxgvXjlVTamZYbubwKQLXsLVCjcFYsBSH1VO3Z+u5HqTjftQSwcIAAAAACMAAAAFAAAAUEsDBBQAAAAAAFlobF0AAAAAAAAAAAAAAAAEACAAc3ViL3V4CwABBOgDAAAE6AMAAFVUDQAH66r1auuq9WrrqvVqUEsDBBQACQBjAFlobF0AAAAAAAAAAAAAAAAJACsAc3ViL2MudHh0dXgLAAEE6AMAAAToAwAAAZkHAAIAQUUDCABVVA0AB+uq9WrrqvVq66r1aghH+trZAXVln4y9F1tuc1iO3ey11goR/KS/RHaLPUcjXoEdUEsHCAAAAAAjAAAABQAAAFBLAQIUAxQACQBjAFlobF0AAAAAIwAAAAUAAAAFACMAAAAAAAAAAACkgQAAAABhLnR4dHV4CwABBOgDAAAE6AMAAAGZBwACAEFFAwgAVVQFAAHrqvVqUEsBAhQDFAAAAAAAWWhsXQAAAAAAAAAAAAAAAAQAGAAAAAAAAAAAAO1BgQAAAHN1Yi91eAsAAQToAwAABOgDAABVVAUAAeuq9WpQSwECFAMUAAkAYwBZaGxdAAAAACMAAAAFAAAACQAjAAAAAAAAAAAApIHDAAAAc3ViL2MudHh0dXgLAAEE6AMAAAToAwAAAZkHAAIAQUUDCABVVAUAAeuq9WpQSwUGAAAAAAMAAwD6AAAASAEAAAAA")
    ("locked-zipcrypt.zip" "UEsDBBQACQAIAFlobF0AAAAAAAAAAAAAAAAFACAAYS50eHR1eAsAAQToAwAABOgDAABVVA0AB+uq9WrrqvVq66r1ailcmpvcneXPfFDV8fdzFoVWPtdQSwcIajng0BMAAAAFAAAAUEsDBBQAAAAAAFlobF0AAAAAAAAAAAAAAAAEACAAc3ViL3V4CwABBOgDAAAE6AMAAFVUDQAH66r1auuq9WrrqvVqUEsDBBQACQAIAFlobF0AAAAAAAAAAAAAAAAJACAAc3ViL2MudHh0dXgLAAEE6AMAAAToAwAAVVQNAAfrqvVq66r1auuq9Wp5pCYFmRHA4dUL6yzl7pGsnsCRUEsHCHHQQ8QTAAAABQAAAFBLAQIUAxQACQAIAFlobF1qOeDQEwAAAAUAAAAFABgAAAAAAAAAAACkgQAAAABhLnR4dHV4CwABBOgDAAAE6AMAAFVUBQAB66r1alBLAQIUAxQAAAAAAFlobF0AAAAAAAAAAAAAAAAEABgAAAAAAAAAAADtQWYAAABzdWIvdXgLAAEE6AMAAAToAwAAVVQFAAHrqvVqUEsBAhQDFAAJAAgAWWhsXXHQQ8QTAAAABQAAAAkAGAAAAAAAAAAAAKSBqAAAAHN1Yi9jLnR4dHV4CwABBOgDAAAE6AMAAFVUBQAB66r1alBLBQYAAAAAAwADAOQAAAASAQAAAAA="))
  "Two zip archives locked with the password secret, each holding a.txt with
alpha and sub/c.txt with gamma, made by bsdtar --options
zip:encryption=aes256 and zip:encryption=zipcrypt. They are kept made rather
than made by each run because the old zip encryption checks a password by one
byte: a wrong one slips past it one time in 256, and which do depends on the
archive. With these, guess is refused at the check and guess16 slips past it
to the locked zipcrypt one.")

(define-test (rimu-operations archives-locked)
  ;; an archive locked with a password, found so in the background, opens with
  ;; the right one; a wrong one is said and extracts nothing; with none it is
  ;; asked for. 7-Zip opens locked zip and 7z archives, their names locked
  ;; too; bsdtar only zip ones, and says 7-Zip opens the others
  (with-operations-tree (dir)
    (bsdtar-make (here dir "open.zip") "zip" "-C" (namestring dir) "a.txt")
    (loop for (name base64) in (append *locked-zip-samples* *locked-7z-samples*)
          do (alexandria:write-byte-vector-into-file (tuatara.text:base64-octets (tuatara.text:string-octets base64))
                                                     (here dir name)))
    (with-each-archive-program (program)
      (flet ((locked-p (name)
               (let ((path (namestring (here dir name))))
                 (tuatara.defaults::call-with-archive-copy
                  path
                  (lambda (copy)
                    (let ((kind (tuatara.defaults::archive-kind path copy)))
                      (tuatara.defaults::archive-locked-p path kind (tuatara.defaults::archive-program kind) copy))))))
             (out (name) (here dir (format nil "~(~a~)-~a/" program name))))
        (true (locked-p "locked-aes256.zip") "~a" program)
        (true (locked-p "locked-zipcrypt.zip") "~a" program)
        (false (locked-p "open.zip") "~a" program)
        (dolist (encryption '("aes256" "zipcrypt"))
          (let ((archive (here dir (format nil "locked-~a.zip" encryption))))
            ;; a wrong one: said, nothing made, no empty file left to stand in a right one's way
            (is string= "the password is not right"
                (extract-failure archive (out (format nil "wrong-~a" encryption)) :password "guess") "~a" program)
            (false (tuatara.io:path-stamp (namestring (out (format nil "wrong-~a" encryption)))))
            ;; a wrong one past the check byte of the old encryption: no worse a message, nothing made
            (when (string= encryption "zipcrypt")
              (true (search "the password is not right"
                            (or (extract-failure archive (out "near-miss") :password "guess16") ""))
                    "~a" program)
              (false (tuatara.io:path-stamp (namestring (out "near-miss")))))
            ;; none: it waits for one
            (true (search "is locked with a password"
                          (or (extract-failure archive (out (format nil "none-~a" encryption))) "")))
            (false (tuatara.io:path-stamp (namestring (out (format nil "none-~a" encryption)))))
            ;; the right one
            (false (extract-failure archive (out (format nil "right-~a" encryption)) :password "secret") "~a" program)
            (is string= "gamma"
                (alexandria:read-file-into-string (here (out (format nil "right-~a" encryption)) "sub/c.txt")))))
        (dolist (name '("names.7z" "files.7z"))
          (if (eq program :7zz)
              (progn (true (locked-p name) "~a" name)
                     (is string= "the password is not right"
                         (extract-failure (here dir name) (out (format nil "wrong-~a" name)) :password "guess")
                         "~a" name)
                     (true (search "is locked with a password"
                                   (or (extract-failure (here dir name) (out (format nil "none-~a" name))) ""))
                           "~a" name)
                     (false (extract-failure (here dir name) (out (format nil "right-~a" name)) :password "secret")
                            "~a" name)
                     (is string= (format nil "hello~%")
                         (alexandria:read-file-into-string (here (out (format nil "right-~a" name)) "a.txt"))))
              (dolist (password '(nil "secret"))
                (true (search "bsdtar opens no 7z archive so locked; 7-Zip does"
                              (or (extract-failure (here dir name) (out "seven") :password password) ""))
                      "~a ~a" name password))))))
    ;; Z: found locked in the background, then asked for, hidden, and extracted
    (let ((f (ops-session dir (list "g f l o c k e d - a e s 2 5 6 . z i p RET Z C-j"
                                    #'wait-for-rimu-operations :tick
                                    "s e c r e t RET")
                          :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Password for locked-aes256.zip:"))
      (false (tuatara.frontend.fake:fake-frame-showing f "secret"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Extracted 1 archive to")))
    (is string= "alpha" (alexandria:read-file-into-string (here dir "locked-aes256/a.txt")))
    ;; C-g at the password extracts nothing, and the archive is named
    (uiop:delete-directory-tree (pathname (here dir "locked-aes256/")) :validate t)
    (let ((f (ops-session dir (list "g f l o c k e d - a e s 2 5 6 . z i p RET Z C-j"
                                    #'wait-for-rimu-operations :tick "s e c C-g")
                          :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Not extracted, as locked: locked-aes256.zip")))
    (false (probe-file (here dir "locked-aes256/a.txt")))
    ;; whether one is locked is never looked into on the editor's thread
    (let ((threads '()) (editor sb-thread:*current-thread*))
      (sb-int:encapsulate 'tuatara.defaults::archive-locked-p 'thread-seen
                          (lambda (function &rest arguments)
                            (push sb-thread:*current-thread* threads)
                            (apply function arguments)))
      (unwind-protect (ops-session dir (list "g f o p e n . z i p RET Z C-j" #'wait-for-rimu-operations))
        (sb-int:unencapsulate 'tuatara.defaults::archive-locked-p 'thread-seen))
      (true threads)
      (false (member editor threads)))
    ;; no core dump of the editor while a password is held
    (flet ((dumpable () (sb-alien:alien-funcall (sb-alien:extern-alien "prctl" (function sb-alien:int sb-alien:int
                                                                                          sb-alien:unsigned-long
                                                                                          sb-alien:unsigned-long
                                                                                          sb-alien:unsigned-long
                                                                                          sb-alien:unsigned-long))
                                                3 0 0 0 0)))
      (tuatara.defaults::hold-secret)
      (is = 0 (dumpable))
      (tuatara.defaults::let-go-of-secret)
      (unless tuatara.defaults::*encrypted-buffers*
        (is = 1 (dumpable))))))

(defun wait-for-rimu-operations ()
  "Wait, ten seconds at most, until no rimu operation is running."
  (loop repeat 1000
        while (find-if (lambda (job) (and (tuatara.defaults::rimu-operation-p job) (tuatara.runtime:job-running-p job)))
                       tuatara.runtime:*jobs*)
        do (sleep 0.01)))

(defun zip-aes-256-p (octets)
  "True when the zip archive OCTETS holds an entry locked with AES-256: its
extra field of the AE-x kind (ID #x9901) saying strength 3."
  (loop for at from 0 below (- (length octets) 9)
          thereis (and (= (aref octets at) #x01) (= (aref octets (+ at 1)) #x99)
                       (= (aref octets (+ at 2)) 7) (= (aref octets (+ at 3)) 0)
                       (= (aref octets (+ at 6)) (char-code #\A)) (= (aref octets (+ at 7)) (char-code #\E))
                       (= (aref octets (+ at 8)) 3))))

(define-test (rimu-operations archives-zip-and-7z-made)
  ;; zip and 7z archives made by 7-Zip, else bsdtar, read back by the other;
  ;; locked ones open only with the password, which is never among any
  ;; program's arguments; a locked 7z needs 7-Zip, and with nothing to make
  ;; one that is said, naming what to install, nothing written
  (with-operations-tree (dir)
    (let ((secrets '()) (arguments '()) (names tuatara.defaults::*seven-zip-names*))
      (flet ((make (name paths &optional password)
               (handler-case (progn (tuatara.defaults::write-archive
                                     (mapcar (lambda (path) (namestring (here dir path))) paths)
                                     (namestring (here dir name)) :password (and password (copy-seq password)))
                                    nil)
                 (error (e) (princ-to-string e))))
             (reader (maker)
               ;; the other program reads what one made, 7-Zip hidden for bsdtar
               (if (eq maker :7zz) '() names))
             (left (name)
               (remove-if-not (lambda (p) (search name (namestring p)))
                              (uiop:directory-files dir))))
        (sb-int:encapsulate 'tuatara.io:sandbox-run 'arguments-seen
                            (lambda (function program list &rest keys)
                              (push (cons program list) arguments)
                              (push (getf keys :secret) secrets)
                              (apply function program list keys)))
        (unwind-protect
             (let ((seven (and (tuatara.defaults::seven-zip) t)))
               (with-each-archive-program (program)
                 (dolist (ending '("zip" "7z"))
                   ;; plain: a file, a link and a directory, the link kept a link
                   (let ((name (format nil "plain-~(~a~).~a" program ending)))
                     (false (make name '("a.txt" "link" "sub/")) "~a" name)
                     (is eq (if (string= ending "zip") :zip :7z)
                         (nth-value 1 (tuatara.defaults::file-kind (namestring (here dir name)))))
                     (let ((tuatara.defaults::*seven-zip-names* (reader program))
                           (out (here dir (format nil "out-~a/" name))))
                       (false (extract-failure (here dir name) out) "~a" name)
                       (is string= "alpha" (alexandria:read-file-into-string (here out "a.txt")) "~a" name)
                       (is string= "gamma" (alexandria:read-file-into-string (here out "sub/c.txt")) "~a" name)
                       (is eq :symlink (tuatara.io:path-kind (namestring (here out "link")) :follow nil) "~a" name)))
                   ;; locked: opens only with the password
                   (let ((name (format nil "locked-~(~a~).~a" program ending)))
                     (if (and (eq program :bsdtar) (string= ending "7z"))
                         (progn (true (search "bsdtar locks no 7z archive with a password, 7-Zip does: install 7-Zip"
                                              (or (make name '("a.txt") "kiwi pass 7") ""))
                                      "~a" name)
                                (false (left name)))
                         (progn
                           (false (make name '("a.txt" "sub/") "kiwi pass 7") "~a" name)
                           (let ((octets (alexandria:read-file-into-byte-vector (here dir name))))
                             (if (string= ending "zip")
                                 (true (zip-aes-256-p octets) "~a" name)
                                 ;; the names locked too
                                 (false (or (search (tuatara.text:string-octets "c.txt") octets)
                                            (search (tuatara.text:string-octets (format nil "c~c.~ct~cx~ct"
                                                                                        #\Nul #\Nul #\Nul #\Nul))
                                                    octets))
                                        "~a" name)))
                           (let ((tuatara.defaults::*seven-zip-names*
                                   (if (string= ending "7z") names (reader program))))
                             (true (search "is locked with a password"
                                           (or (extract-failure (here dir name) (here dir "none/")) ""))
                                   "~a" name)
                             (is string= "the password is not right"
                                 (extract-failure (here dir name) (here dir "wrong/") :password "kiwi pass 8")
                                 "~a" name)
                             (false (extract-failure (here dir name) (here dir (format nil "out-~a/" name))
                                                     :password "kiwi pass 7")
                                    "~a" name)
                             (is string= "gamma" (alexandria:read-file-into-string
                                                  (here dir (format nil "out-~a/sub/c.txt" name)))
                                 "~a" name)))))))
               ;; the password went on standard input alone
               (true (member "kiwi pass 7" secrets :test #'equal))
               (false (find-if (lambda (call) (some (lambda (word) (search "kiwi pass" word)) call)) arguments))
               ;; 7-Zip was asked to store links as links, take names as they are, lock names
               (when seven
                 (true (find-if (lambda (call)
                                  (every (lambda (word) (member word call :test #'equal)) '("-snl" "-spd" "-mhe=on")))
                                arguments))))
          (sb-int:unencapsulate 'tuatara.io:sandbox-run 'arguments-seen))
        ;; refusals, nothing written: no password for tar, nor one of other than plain ASCII
        (true (search "a tar archive takes no password" (or (make "t.tar.gz" '("a.txt") "kiwi") "")))
        (true (search "plain ASCII" (or (make "u.zip" '("a.txt") (format nil "kiwi~c" (code-char #x101))) "")))
        ;; nothing to make zip or 7z archives with: what to install is named
        (let ((tuatara.defaults::*seven-zip-names* '()))
          (sb-int:encapsulate 'tuatara.io:sandbox-find-program 'no-bsdtar
                              (lambda (function name)
                                (and (string/= name "bsdtar") (funcall function name))))
          (unwind-protect
               (dolist (name '("n.zip" "n.7z"))
                 (let ((said (or (make name '("a.txt")) "")))
                   (true (search "neither 7-Zip nor bsdtar is installed" said) "~a" said)
                   (true (search "install 7-Zip (" said) "~a" said)
                   (true (search "install bsdtar (" said) "~a" said)))
            (sb-int:unencapsulate 'tuatara.io:sandbox-find-program 'no-bsdtar)))
        (dolist (name '("t.tar.gz" "u.zip" "n.zip" "n.7z"))
          (false (left name) "~a" name))
        (false (left ".part"))
        ;; C-u c in rimu: the password asked twice, hidden, after the name; the archive locked with it
        (let ((f (ops-session dir (format nil "g f a . t x t RET C-u c C-a C-k ~a C-j k i w i RET k i w i RET"
                                          (rimu-typed (namestring (here dir "ui.7z"))))
                              :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Archive a.txt with a password, as:"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Password for ui.7z:"))
          (false (tuatara.frontend.fake:fake-frame-showing f "kiwi"))
          (if (tuatara.defaults::seven-zip)
              (progn (true (tuatara.frontend.fake:fake-frame-showing f "Archived 1 file to"))
                     (is string= "the password is not right"
                         (extract-failure (here dir "ui.7z") (here dir "ui-wrong/") :password "kiwj"))
                     (false (extract-failure (here dir "ui.7z") (here dir "ui/") :password "kiwi"))
                     (is string= "alpha" (alexandria:read-file-into-string (here dir "ui/a.txt"))))
              (true (tuatara.frontend.fake:fake-frame-showing f "bsdtar locks no 7z archive"))))
        ;; played from recorded keys, the play stops at the passwords and says why
        (let ((why nil))
          (sb-int:encapsulate 'tuatara.defaults::note-command-failed 'why
                              (lambda (inner)
                                (setf why (session-message tuatara.command:*editor*))
                                (funcall inner)))
          (unwind-protect
               (ops-session dir (keys-played (format nil "g f a . t x t RET C-u c C-a C-k ~a C-j k i w i RET k i w i RET"
                                                     (rimu-typed (namestring (here dir "played.zip")))))
                            :width 300)
            (sb-int:unencapsulate 'tuatara.defaults::note-command-failed 'why))
          (true (search "the keys after a password are not played" (or why "")) "~a" why))
        ;; C-u c to a tar name: said, nothing asked
        (let ((f (ops-session dir (format nil "g f a . t x t RET C-u c C-a C-k ~a C-j"
                                          (rimu-typed (namestring (here dir "ui.tar.gz"))))
                              :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "a tar archive takes no password: name it .zip or .7z"))
          (false (tuatara.frontend.fake:fake-frame-showing f "Password for"))
          (false (probe-file (here dir "ui.tar.gz"))))))))

(define-test (rimu-operations archives-hard-link-over-nothing)
  ;; a cpio archive whose second name of a file is written after the first,
  ;; already there, was skipped: the file there is never written through it
  (with-operations-tree (dir)
    (ensure-directories-exist (here dir "pair/"))
    (alexandria:write-string-into-file "from the archive" (here dir "pair/notes.txt"))
    (sb-posix:link (namestring (here dir "pair/notes.txt")) (namestring (here dir "pair/x")))
    (bsdtar-make (here dir "linked.cpio") "newc" "-C" (namestring (here dir "pair/")) "notes.txt" "x")
    (ensure-directories-exist (here dir "target/"))
    (alexandria:write-string-into-file "mine" (here dir "target/notes.txt"))
    (extract-failure (here dir "linked.cpio") (here dir "target/"))
    (is string= "mine" (alexandria:read-file-into-string (here dir "target/notes.txt")))
    ;; what was there is said to be left as it is; nothing of the passing directory stays
    (ensure-directories-exist (here dir "again/"))
    (alexandria:write-string-into-file "mine" (here dir "again/notes.txt"))
    (is equal '("notes.txt (in linked.cpio)")
        (tuatara.defaults::rimu-work :extract (cons (namestring (here dir "linked.cpio"))
                                                    (namestring (here dir "again/")))
                                     (list nil)))
    (is string= "mine" (alexandria:read-file-into-string (here dir "again/notes.txt")))
    (dolist (directory '("target/" "again/"))
      (false (remove-if-not (lambda (p) (search ".part" (namestring p)))
                            (append (uiop:directory-files (here dir directory)) (uiop:subdirectories (here dir directory))))))))

(define-test (rimu-operations archives-format-held)
  ;; an archive is read only as the format its first octets say: a list of
  ;; files to copy (mtree) dressed as a disc image copies nothing
  (with-operations-tree (dir)
    (alexandria:write-string-into-file "secret beside it" (here dir "beside.txt"))
    (with-open-file (out (here dir "fake.iso") :direction :output :if-exists :supersede :external-format :latin-1)
      (format out "#mtree~%./copied type=file mode=0644 contents=~a~%" (namestring (here dir "beside.txt")))
      ;; nulls, as a disc's first 32 KB hold, so that its mark counts; the mark
      ;; inside a comment of the list
      (write-char #\# out)
      (loop repeat (- 32767 (file-position out)) do (write-char (code-char 0) out))
      (write-char #\Newline out)
      (write-string "#CD001" out)
      (loop repeat 2048 do (write-char #\Newline out)))
    (is eq :iso (nth-value 1 (tuatara.defaults::file-kind (namestring (here dir "fake.iso")))))
    (let ((said (extract-failure (here dir "fake.iso") (here dir "out/"))))
      (true said)
      (false (probe-file (here dir "out/copied")) "~a" said))))

(define-test (rimu-operations archives-listed-plainly)
  ;; a name that would turn the direction its line is drawn in is written as its code
  (with-operations-tree (dir)
    (let ((name (format nil "photo~cgpj.exe" (code-char #x202E))))
      (alexandria:write-string-into-file "x" (here dir name))
      (bsdtar-make (here dir "names.zip") "zip" "-C" (namestring dir) name)
      (bsdtar-make (here dir "names.tar") "pax" "-C" (namestring dir) name)
      (with-each-archive-program (program)
        (dolist (archive '("names.zip" "names.tar"))
          (let ((listing (tuatara.defaults::archive-listing (namestring (here dir archive)))))
            (true (or (search "photo<202E>gpj.exe" listing) (search "photo\\u202E" listing :test #'char-equal))
                  "~a ~a: ~a" program archive listing)
            (false (find (code-char #x202E) listing) "~a ~a" program archive)))))))

(define-test (rimu-operations archives-cleaned-up-after-a-failure)
  ;; a step that fails while what was unpacked is put in place leaves nothing
  ;; of the passing directory behind, and is the error said
  (with-operations-tree (dir)
    (bsdtar-make (here dir "sub.zip") "zip" "-C" (namestring dir) "sub")
    (ensure-directories-exist (here dir "target/sub/"))
    (sb-posix:chmod (namestring (here dir "target/sub/")) #o555)
    (unwind-protect
         (let ((said (extract-failure (here dir "sub.zip") (here dir "target/"))))
           (true said)
           (false (remove-if-not (lambda (p) (search ".part" (namestring p)))
                                 (uiop:subdirectories (here dir "target/")))
                  "~a" said))
      (sb-posix:chmod (namestring (here dir "target/sub/")) #o755))))

(define-test (rimu-operations archives-modes-by-umask)
  ;; what is extracted has the modes your umask allows, whatever the archive says, by 7-Zip and bsdtar alike
  (with-operations-tree (dir)
    (alexandria:write-string-into-file
     (format nil "#mtree~%./wide type=file mode=0777 contents=~a~%./shared type=file mode=0666 contents=~a~%"
             (namestring (here dir "a.txt")) (namestring (here dir "a.txt")))
     (here dir "modes.mtree"))
    (bsdtar-make (here dir "modes.zip") "zip" (format nil "@~a" (namestring (here dir "modes.mtree"))))
    (let ((umask (tuatara.io::umask-bits)))
      (with-each-archive-program (program)
        (let ((out (here dir (format nil "modes-~(~a~)/" program))))
          (false (extract-failure (here dir "modes.zip") out) "~a" program)
          (loop for (name mode) in '(("wide" #o777) ("shared" #o666))
                do (is = (logior #o200 (logand mode (lognot umask)))
                       (logand #o7777 (tuatara.io:stamp-mode (tuatara.io:path-stamp (namestring (here out name)))))
                       "~a ~a" program name)))))))

(define-test (rimu-operations operation-forgets-sizes-below)
  ;; a copy of a tree taken in: a size kept under its target while it was written is forgotten, as is one under
  ;; the directory files were copied to out of evidence; a size kept beside them stays
  (with-operations-tree (dir)
    (let* ((top (namestring dir))
           (stamp (tuatara.io:path-stamp top :follow nil))
           (deep (concatenate 'string top "out/sub/deep/"))
           (beside (concatenate 'string top "other/deep/"))
           (work (concatenate 'string top "work/"))
           (copied (concatenate 'string work "case/files/")))
      (flet ((kept-p (directory) (nth-value 1 (gethash directory tuatara.defaults::*rimu-sizes*))))
        (unwind-protect
             (progn
               (ensure-directories-exist (concatenate 'string top "out/"))
               (dolist (directory (list deep beside copied))
                 (tuatara.defaults::rimu-keep-size directory stamp 5))
               (let ((operation (tuatara.defaults::rimu-start-operation
                                 :copy (list (cons (concatenate 'string top "sub") (concatenate 'string top "out/sub")))
                                 nil)))
                 (wait-for-rimu-operations)
                 (tuatara.runtime:job-take-in operation))
               (true (probe-file (concatenate 'string top "out/sub/c.txt")) "the tree copied")
               (false (kept-p deep) "a size kept under the tree written")
               (true (kept-p beside) "a size kept beside it")
               (tuatara.defaults::rimu-refresh-lists (list work) :below t)
               (false (kept-p copied) "a size kept under a directory a package copied to")
               (true (kept-p beside)))
          (dolist (directory (list deep beside copied))
            (remhash directory tuatara.defaults::*rimu-sizes*)))))))

(define-test (rimu-operations archive-password-kept-from-debug-log)
  ;; an archive that turns out no archive once its password is given: the
  ;; failure, with the calls under way, never shows the password
  (with-operations-tree (dir)
    (drain-debug-reports)
    (clrhash tuatara.runtime::*error-report-places*)
    (setf tuatara-user:*debug-mode* t)
    (tuatara.runtime:set-debug t)
    (unwind-protect
         (progn
           (tuatara.defaults::hold-secret)
           (tuatara.defaults::rimu-start-operation
            :extract (list (cons (namestring (here dir "a.txt")) (namestring (here dir "out/")))) nil
            :passwords (list (cons (namestring (here dir "a.txt")) (copy-seq "hunter2-kiwi"))))
           (wait-for-rimu-operations)
           (let ((said (format nil "~{~a~%~}" (mapcar #'fourth (sb-concurrency:list-queue-contents
                                                               tuatara.runtime:*debug-reports*))))
                 (log (if (probe-file *test-debug-log*) (alexandria:read-file-into-string *test-debug-log*) "")))
             (true (search "extract" said) "~a" said)
             (false (search "hunter2-kiwi" said))
             (false (search "hunter2-kiwi" log))))
      (drain-debug-reports))))

(define-test (rimu-operations archive-password-typed-after)
  ;; a password asked unasked takes only keys pressed once it shows, never those typed before
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 8))
        (waiting t) (got nil))
    (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (and waiting (tuatara.frontend.fake::fake-events f))))
    (queue-test-keys f (list (lambda () (setf got (tuatara.command:read-password "Password for x.zip: " :fresh t)))
                             "w r o n g" (lambda () (setf waiting nil)) "s e c r e t RET"))
    (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)
    (is equal "secret" got))
  ;; and the question rimu asks for an archive found locked is one such
  (let ((fresh nil))
    (sb-int:encapsulate 'tuatara.command:read-password 'fresh-seen
                        (lambda (function prompt &rest keys)
                          (declare (ignore function prompt))
                          (setf fresh (getf keys :fresh))
                          (error 'tuatara.command:quit)))
    (unwind-protect (ignore-errors (handler-case (tuatara.defaults::rimu-ask-passwords (list (cons "/x.zip" "/y/")) nil)
                                     (tuatara.command:quit () nil)))
      (sb-int:unencapsulate 'tuatara.command:read-password 'fresh-seen))
    (true fresh)))

(define-test (rimu-operations archives-seven-zip-said)
  ;; 7-Zip's own program known by what it says of itself, and the formats it reads; p7zip's is not taken
  (let ((said (tuatara.defaults::seven-zip-said
               (format nil "~%7-Zip 26.02 (x64) : Copyright (c) 1999-2026 Igor Pavlov : 2026-06-25~%~%Formats:~%~
                            0 C...F..........c.a.m+.. w...0  7z       7z            7 z BC AF ' 1C~%~
                            0  ......................  Iso      iso img       offset=32769 C D 0 0 1~%~%Codecs:~%"))))
    (is equal '(26 2) (first said))
    (is equal '("7z" "Iso") (second said)))
  (false (tuatara.defaults::seven-zip-said
          (format nil "7-Zip [64] 16.02 : Copyright (c) 1999-2016 Igor Pavlov : 2016-05-21~%p7zip Version 16.02~%")))
  ;; with no 7-Zip, bsdtar reads what 7-Zip would
  (let ((tuatara.defaults::*seven-zip-names* '()))
    (is eq :bsdtar (tuatara.defaults::archive-program (assoc :7z tuatara.defaults::*archive-kinds*))))
  (when (tuatara.defaults::seven-zip)
    (is eq :7zz (tuatara.defaults::archive-program (assoc :7z tuatara.defaults::*archive-kinds*))))
  ;; a technical list in the columns of the others
  (is string=
      (format nil "-rw-r--r-- -/- ~12@a 2026-11-03 21:33:46 a.txt~%drwxr-xr-x -/- ~12@a 2026-11-03 21:33:46 sub~%" 6 0)
      (tuatara.defaults::seven-zip-listing
       (format nil "Listing archive: x.7z~%~%--~%Path = x.7z~%Type = 7z~%~%----------~%Path = a.txt~%Size = 6~%~
                    Modified = 2026-11-03 21:33:46.1675118~%Attributes = A -rw-r--r--~%Encrypted = -~%~%~
                    Path = sub~%Size = 0~%Modified = 2026-11-03 21:33:46.1712538~%Attributes = D drwxr-xr-x~%~%")))
  ;; a directory 7-Zip marks only by its Folder field, with no attributes kept, is a directory still
  (is string=
      (format nil "d--------- -/- ~12@a 2026-11-03 21:33:46 docs~%" 0)
      (tuatara.defaults::seven-zip-listing
       (format nil "Listing archive: y.7z~%~%--~%Path = y.7z~%Type = 7z~%~%----------~%Path = docs~%Folder = +~%~
                    Size = 0~%Modified = 2026-11-03 21:33:46.1712538~%Attributes = ~%~%"))))

(define-test (rimu-operations archives-fit-on-a-small-drive)
  ;; a drive with 100 MB free takes an archive of 60 MB, and what one of 60 MB holds with no reserve kept; one with
  ;; no room says how much is free, and names the reserve only where one is kept
  (with-operations-tree (dir)
    (let* ((drive (namestring (here dir "drive/"))) (zero (namestring (here dir "zero"))) (size (* 60 1000 1000))
           (room (* 100 1000 1000)) (reserve tuatara.defaults::*archive-free-reserve*))
      (ensure-directories-exist drive)
      (with-open-file (out zero :direction :output :element-type '(unsigned-byte 8))
        (loop with block = (make-array 1000000 :element-type '(unsigned-byte 8) :initial-element 0)
              repeat 60 do (write-sequence block out)))
      ;; set, not bound: the thread watching the room sees it too
      (setf tuatara.defaults::*archive-free-reserve* 0)
      (flet ((left ()
               (max 0 (- room (loop for file in (directory (concatenate 'string drive "**/*.*") :resolve-symlinks nil)
                                    for stamp = (tuatara.io:path-stamp (namestring file) :failure nil)
                                    sum (if stamp (tuatara.io:stamp-size stamp) 0)))))
             (unpack (archive)
               (extract-failure archive (here dir "drive/out/"))))
        (sb-int:encapsulate 'tuatara.io:free-octets 'small
                            (lambda (original path) (declare (ignore original path)) (left)))
        ;; quick enough to end between two looks, however busy the machine is
        (sb-int:encapsulate 'tuatara.io::drives-full 'at-the-end
                            (lambda (original drives &rest keys) (and keys (apply original drives keys))))
        (unwind-protect
             (let ((archive (concatenate 'string drive "zero.tar")))
               (tuatara.defaults::write-archive (list zero) archive)
               (true (<= size (tuatara.io:stamp-size (tuatara.io:path-stamp archive))))
               (rename-file archive (here dir "zero.tar"))
               (is equal nil (unpack (here dir "zero.tar")))
               (is = size (tuatara.io:stamp-size (tuatara.io:path-stamp (concatenate 'string drive "out/zero"))))
               (delete-file (concatenate 'string drive "out/zero"))
               (setf room 0)
               (let ((said (or (unpack (here dir "zero.tar")) "")))
                 (true (search "too little room, 0 B free" said) "~a" said)
                 (false (search "*archive-free-reserve*" said) "~a" said))
               (setf room (* 100 1000 1000) tuatara.defaults::*archive-free-reserve* size)
               (let ((said (or (unpack (here dir "zero.tar")) "")))
                 (true (search " MB is kept (*archive-free-reserve*)" said) "~a" said)))
          (setf tuatara.defaults::*archive-free-reserve* reserve)
          (sb-int:unencapsulate 'tuatara.io::drives-full 'at-the-end)
          (sb-int:unencapsulate 'tuatara.io:free-octets 'small))))))

(define-test (rimu-operations archives-bomb-held)
  ;; a zip archive holding far more than it takes up stops before the drive is full, said so
  (with-operations-tree (dir)
    (ensure-directories-exist (here dir "zeros/"))
    (with-open-file (out (here dir "zeros/zero") :direction :output :element-type '(unsigned-byte 8))
      (let ((block (make-array (* 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0)))
        (loop repeat 24 do (write-sequence block out))))
    (bsdtar-make (here dir "zeros.zip") "zip" "-C" (namestring (here dir "zeros/")) "zero")
    ;; locked too: the password tried on all of it first is held to the same room
    (bsdtar-make (here dir "locked-zeros.zip") "zip" "--options" "zip:encryption=aes256" "--passphrase" "secret"
                 "-C" (namestring (here dir "zeros/")) "zero")
    (delete-file (here dir "zeros/zero"))
    (with-each-archive-program (program)
      (loop for (name password) in '(("zeros.zip" nil) ("locked-zeros.zip" "secret"))
            do (let* ((free (tuatara.io:free-octets (namestring dir)))
                      (tuatara.defaults::*archive-free-reserve* (- free (* 4 1024 1024)))
                      (out (here dir (format nil "out-~(~a~)-~a/" program name)))
                      (said (extract-failure (here dir name) out :password password)))
                 (true (search "*archive-free-reserve*" (or said "")) "~a ~a: ~a" program name said)
                 (let ((size (ignore-errors
                               (tuatara.io:stamp-size (tuatara.io:path-stamp (namestring (here out "zero")))))))
                   (true (or (null size) (< size (* 24 1024 1024))) "~a ~a" program name)))))))

(define-modal-test (rimu-operations keys-listed)
  ;; ? lists the keys a list takes away as doing nothing there, never as their commands; nor do the key hints
  (with-operations-tree (dir)
    (ops-session dir "?")
    (let ((help (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))
      (true (search "rimu-copy" help))
      (false (search "undefined" help))
      ;; w, which a list takes away, shows as (none here) under every keymap, the modal ones' too
      (let ((lines (remove-if-not (lambda (line) (uiop:string-prefix-p "  w " line))
                                  (uiop:split-string help :separator '(#\Newline)))))
        (true lines)
        (true (every (lambda (line) (search "(none here)" line)) lines))))
    (let ((f (ops-session dir "g" :height 30)))
      (true (tuatara.frontend.fake:fake-frame-showing f "rimu-home"))
      ;; with the g keys a list's parent mode gives it: g r reads the list again
      (true (tuatara.frontend.fake:fake-frame-showing f "revert-buffer"))
      (true (tuatara.frontend.fake:fake-frame-showing f "trash-manager"))
      (false (tuatara.frontend.fake:fake-frame-showing f "undefined")))))

(define-modal-test (rimu-operations names-as-text)
  (with-operations-tree (dir)
    ;; C-x C-q: the names as text, a line each (sub, a.txt, b.txt, link), point on a.txt's;
    ;; a.txt and b.txt swapped by editing their lines, in two steps; a buffer on a.txt follows it
    (let ((visiting (tuatara.io:visit-file (namestring (here dir "a.txt")))))
      (multiple-value-bind (f editor)
          (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k b . t x t C-g j i C-a C-k a . t x t C-g C-c C-c")
        (true (tuatara.frontend.fake:fake-frame-showing f "Rename: C-c C-c renames the lines changed"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Renamed 2"))
        (true (tuatara.defaults::rimu-list-p (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
      (is string= "beta" (alexandria:read-file-into-string (here dir "a.txt")))
      (is string= "alpha" (alexandria:read-file-into-string (here dir "b.txt")))
      (is equal (tuatara.io:expand-path (namestring (here dir "b.txt"))) (tuatara.buffer:buffer-file visiting))
      (tuatara.buffer:kill-buffer visiting))
    ;; refused, nothing renamed: a name twice, a name another file has, a line taken away
    (let ((f (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k s u b C-g C-c C-c")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing renamed: sub is given twice")))
    (alexandria:write-string-into-file "z" (here dir "other.txt"))
    (let ((f (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k C-k C-g C-c C-c" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing renamed: a line was added, taken away or joined (4 lines for 5 names)")))
    (true (probe-file (here dir "a.txt")))
    ;; a line taken away and another added: as many lines as names, but none renamed in a cascade
    (let ((f (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k C-k M-> n e w C-g C-c C-c" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing renamed: a line was added, taken away or joined")))
    (true (probe-file (here dir "a.txt")))
    (true (probe-file (here dir "other.txt")))
    (false (probe-file (here dir "new")))
    ;; a name with a line break in it is left out, said in the header; the others pair as they are
    (alexandria:write-string-into-file "nl" (here dir (format nil "nl~%name")))
    (let ((f (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k a 2 . t x t C-g C-c C-c" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 name with a control or invisible character left out"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Renamed 1")))
    (true (probe-file (here dir "a2.txt")))
    (true (probe-file (here dir (format nil "nl~%name"))))
    (true (probe-file (here dir "other.txt")))
    (rename-file (here dir "a2.txt") (here dir "a.txt"))
    (delete-file (here dir (format nil "nl~%name")))
    ;; C-c C-k: nothing renamed, back to the list
    (let ((f (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k z z z C-g C-c C-k")))
      (true (tuatara.frontend.fake:fake-frame-showing f "No name changed")))
    (true (probe-file (here dir "a.txt")))
    ;; a name with a slash is refused: renaming never moves
    (let ((f (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k s u b / a . t x t C-g C-c C-c" :width 160)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing renamed: sub/a.txt is no name in this directory")))
    ;; a mark goes with its file renamed: a.txt (beta) marked for deletion, a and b swapped, x trashes it
    (ops-session dir (list (concatenate 'string "g f a . t x t RET d g f a . t x t RET "
                                        "C-x C-q i C-a C-k b . t x t C-g j i C-a C-k a . t x t C-g C-c C-c")
                           ;; the renames, a job, over before x looks at the marks
                           (lambda ()
                             (tuatara.runtime:wait-until
                              (lambda () (notany (lambda (job) (and (tuatara.defaults::rimu-names-job-p job)
                                                                    (tuatara.runtime:job-running-p job)))
                                                 tuatara.runtime:*jobs*))
                              10))
                           :tick
                           "x y RET"))
    (is string= "alpha" (alexandria:read-file-into-string (here dir "a.txt")))
    (false (probe-file (here dir "b.txt")))
    ;; the edits refused are left open; they go, so as not to stand in later tests' way
    (dolist (buffer (copy-list tuatara.buffer:*buffers*))
      (when (uiop:string-prefix-p "*Rename: " (tuatara.buffer:buffer-name buffer))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rimu-operations names-as-text-checked-in-linear-time)
  ;; checking the names of a directory renamed as text costs the same for each
  ;; name, however many there are: four times the names, at most about four
  ;; times the time
  (with-test-directory (dir)
    (flet ((seconds-each (count)
             (let* ((names (loop for i below count collect (format nil "photo-~d.jpg" i)))
                    (finals (loop for i below count collect (format nil "renamed-~d.jpg" i)))
                    (changes (mapcar #'cons names finals))
                    (start (thread-cpu-time)))
               (loop repeat 3
                     do (false (tuatara.defaults::rimu-names-refusal (tuatara.io:native dir) names finals changes)))
               (/ (- (thread-cpu-time) start) internal-time-units-per-second count))))
      (seconds-each 500)
      (let ((small (seconds-each 2000)) (large (seconds-each 8000)))
        (true (< large (* 2.5 (max small 1/1000000))) "each name: ~,2e s of 2000, ~,2e s of 8000" small large)))
    ;; a name given twice, and one another file has, are still refused
    (alexandria:write-string-into-file "x" (merge-pathnames "kept.jpg" dir))
    (true (search "given twice"
                  (tuatara.defaults::rimu-names-refusal (tuatara.io:native dir)
                                                        '("a" "b")
                                                        '("c" "c")
                                                        '(("a" . "c") ("b" . "c")))))
    (true (search "there already"
                  (tuatara.defaults::rimu-names-refusal (tuatara.io:native dir)
                                                        '("a")
                                                        '("kept.jpg")
                                                        '(("a" . "kept.jpg")))))))

(define-test (rimu-operations pairs-left-out-in-one-pass)
  ;; leaving out the pairs whose names are there already costs the same for each pair, however
  ;; many there are: four times the pairs, at most about four times the time; the rest keep their order
  (flet ((seconds-each (count)
           (let* ((pairs (loop for i below count collect (cons (format nil "/a/~d" i) (format nil "/b/~d" i))))
                  (there (remove-if-not #'evenp pairs :key (lambda (pair) (parse-integer (car pair) :start 3))))
                  (start (thread-cpu-time)))
             (loop repeat 3
                   do (is = (- count (length there)) (length (tuatara.defaults::rimu-without-pairs pairs there))))
             (/ (- (thread-cpu-time) start) internal-time-units-per-second count))))
    (seconds-each 500)
    (let ((small (seconds-each 2000)) (large (seconds-each 8000)))
      (true (< large (* 2.5 (max small 1/1000000))) "each pair: ~,2e s of 2000, ~,2e s of 8000" small large)))
  (let ((pairs (list (cons "a" "x/a") (cons "b" "x/b") (cons "c" "x/c"))))
    (is equal '(("a" . "x/a") ("c" . "x/c")) (tuatara.defaults::rimu-without-pairs pairs (list (second pairs))))
    (is eq pairs (tuatara.defaults::rimu-without-pairs pairs '()))))

(define-test (rimu-operations new-files)
  (with-operations-tree (dir)
    ;; a: an empty file made there, the list on it
    (multiple-value-bind (f editor) (ops-session dir "a f r e s h . t x t RET" :width 300)
      (true (tuatara.frontend.fake:fake-frame-showing f "Touch:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Made"))
      (is = 0 (length (alexandria:read-file-into-string (here dir "fresh.txt"))))
      (let ((list (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (is string= "fresh.txt"
            (tuatara.io:listed-name (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-point list))))))
    ;; a name there already, a file or a directory, is touched: its times now, its text kept
    (flet ((age (name)
             (let ((path (here dir name)))
               (sb-posix:utimes path 1000000000 1000000000)
               path))
           (modified (path) (sb-posix:stat-mtime (sb-posix:lstat path))))
      (let* ((path (age "a.txt"))
             (text (alexandria:read-file-into-string path))
             (f (ops-session dir "a a . t x t RET" :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Touched a.txt"))
        (true (> (modified path) 1000000000))
        (is string= text (alexandria:read-file-into-string path)))
      (let ((path (age "sub")))
        (ops-session dir "a s u b RET" :width 300)
        (true (> (modified path) 1000000000)))
      ;; RET alone touches the entry on the line, or those marked
      (let ((path (age "a.txt")))
        (let ((f (ops-session dir "g f a . t x t RET a RET" :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "RET alone touches a.txt.")))
        (true (> (modified path) 1000000000)))
      (let ((one (age "a.txt")) (two (age "b.txt")))
        (let ((f (ops-session dir "g f a . t x t RET m g f b . t x t RET m a RET" :width 300)))
          (true (tuatara.frontend.fake:fake-frame-showing f "RET alone touches 2 files."))
          (true (tuatara.frontend.fake:fake-frame-showing f "Touched 2 entries")))
        (true (> (modified one) 1000000000))
        (true (> (modified two) 1000000000))))
    ;; only a name: a / is refused
    (let ((f (ops-session dir "a s u b / x RET" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "sub/x is no name of a file in"))
      (false (probe-file (here dir "sub/x"))))
    ;; a plain name is one the directory can hold as it is: no /, no control character, not . nor ..
    (dolist (name '("notes.txt" ".hidden" "a b" "ü"))
      (true (tuatara.io:entry-name-p name :controls t) "~s" name))
    (dolist (name (list "" "." ".." "sub/x" "/" (format nil "a~cb" #\Tab) (format nil "a~c" (code-char 127))))
      (false (tuatara.io:entry-name-p name :controls t) "~s" name))
    ;; A: a formatted file, its header written and saved at once
    (let ((tuatara.defaults::*formatted-file-prompts* '(:title :keywords)))
      (ops-session dir "A M y SPC n o t e RET RET"))
    (let ((made (find-if (lambda (name) (search "--my-note" name)) (mapcar #'first (tuatara.io:directory-entries dir)))))
      (true made)
      (true (search "#+title: My note" (alexandria:read-file-into-string (here dir made)))))))

(define-test (rimu-operations made-and-touched-away-from-the-editor)
  ;; a file touched or made and a directory made are operations: done on a thread of their own, going on in the
  ;; background when slow, what could not be done said
  (with-operations-tree (dir)
    (let ((threads '()) (editor-thread sb-thread:*current-thread*)
          (functions '(tuatara.io:touch-path tuatara.io:write-new-file)))
      (dolist (function functions)
        (sb-int:encapsulate function 'noted
                            (lambda (function &rest arguments)
                              (push sb-thread:*current-thread* threads)
                              (apply function arguments))))
      (unwind-protect
           (let ((f (ops-session dir "a a . t x t RET a n e w RET" :width 300)))
             (true (tuatara.frontend.fake:fake-frame-showing f "opens it")))
        (dolist (function functions) (sb-int:unencapsulate function 'noted)))
      (is = 2 (length threads))
      (false (member editor-thread threads)))
    ;; slow: said to go on, and done once it is
    (let ((release (sb-thread:make-semaphore)) (tuatara.defaults::*save-wait* 0) (going nil))
      (sb-int:encapsulate 'tuatara.io:write-new-file 'held
                          (lambda (function &rest arguments)
                            (sb-thread:wait-on-semaphore release :timeout 10)
                            (apply function arguments)))
      (unwind-protect
           (let ((f (rimu-session dir (list "a s l o w RET"
                                            (lambda ()
                                              (setf going (tuatara.command:editor-message tuatara.command:*editor*))
                                              (sb-thread:signal-semaphore release))
                                            (session-awaited (lambda (f)
                                                               (tuatara.frontend.fake:fake-frame-showing f "Made"))))
                                  :width 300)))
             (true (search "Making 1" going))
             (true (tuatara.frontend.fake:fake-frame-showing f "slow"))
             (true (probe-file (here dir "slow"))))
        (sb-int:unencapsulate 'tuatara.io:write-new-file 'held)))
    ;; a directory, those above it made too; one there already is said
    (let ((f (ops-session dir "+ o n e / t w o RET" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Made "))
      (true (uiop:directory-exists-p (here dir "one/two/"))))
    (let ((f (ops-session dir "+ s u b C-j" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "sub is there already")))
    ;; what cannot be done says why
    (sb-posix:chmod (namestring dir) #o500)
    (unwind-protect
         (let ((f (ops-session dir "a r e f u s e d RET" :width 300)))
           (true (tuatara.frontend.fake:fake-frame-showing f "Not made: refused: ")))
      (sb-posix:chmod (namestring dir) #o700))))

(define-test (rimu-operations tests-see-no-real-trash)
  ;; the tests' trashes are their own: neither the home one nor a drive's (a USB stick's)
  (with-operations-tree (dir)
    (is equal (list (cons (tuatara.io:home-trash) nil)) (tuatara.defaults::trash-directories))
    (true (search (namestring dir) (tuatara.io:home-trash))))
  ;; and the runner's own: in the tests' made-up home, no drive mounted
  (true (uiop:subpathp (pathname (tuatara.io:home-trash)) *test-home-directory*))
  (is equal (list (cons (tuatara.io:home-trash) nil)) (tuatara.defaults::trash-directories)))

(define-test (rimu-operations trash-list)
  (with-operations-tree (dir)
    ;; g t lists the trash; R puts the one on the line back where it was, after asking
    (ops-session dir "g f b . t x t RET D y")
    (let ((f (ops-session dir "g t" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 thing in the trash"))
      (true (tuatara.frontend.fake:fake-frame-showing f "b.txt")))
    ;; answered no: left in the trash
    (let ((f (ops-session dir "g t R n" :width 300)))
      (false (tuatara.frontend.fake:fake-frame-showing f "Put back 1 file"))
      (false (probe-file (here dir "b.txt")))
      (true (probe-file (here dir "data/Trash/info/b.txt.trashinfo"))))
    (let ((f (ops-session dir "g t R" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Put back the thing"))
      (false (probe-file (here dir "b.txt"))))
    (let ((f (ops-session dir "g t R y" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Put back 1 file"))
      (is string= "beta" (alexandria:read-file-into-string (here dir "b.txt")))
      (false (probe-file (here dir "data/Trash/info/b.txt.trashinfo"))))
    ;; taken: another name asked for
    (ops-session dir "g f b . t x t RET D y")
    (alexandria:write-string-into-file "new beta" (here dir "b.txt"))
    (let ((f (ops-session dir (format nil "g t R y C-a C-k ~a C-j" (rimu-typed (namestring (here dir "b-old.txt"))))
                          :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "is taken; put it back as:"))
      (is string= "beta" (alexandria:read-file-into-string (here dir "b-old.txt"))))
    ;; D for good, X empties, asked twice; each thing counted once, its .trashinfo going with it
    (ops-session dir "g f b - o l d . t x t RET D y g f s u b RET D y")
    (ops-session dir "g f a . t x t RET D y")
    (let ((f (ops-session dir "g t D y RET" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Deleted for good 1 file"))
      (false (tuatara.frontend.fake:fake-frame-showing f "Deleted for good 2 files")))
    (let ((f (ops-session dir "g t" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "2 things in the trash")))
    ;; back from the list of the trash, the cursor is on an entry of the list
    (multiple-value-bind (f editor) (ops-session dir "g e g t q")
      (declare (ignore f))
      (true (tuatara.defaults::list-entry-at (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                             (session-point editor))))
    (is = 2 (length (uiop:directory-files (here dir "data/Trash/info/"))))
    (let ((f (ops-session dir "g t X y RET y RET" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Deleted for good 2 files"))
      (false (tuatara.frontend.fake:fake-frame-showing f "Deleted for good 4 files")))
    (is eq nil (uiop:directory-files (here dir "data/Trash/info/")))
    (let ((f (ops-session dir "g t" :width 300)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing in the trash")))))

(define-test (rimu-operations trash-drawn-from-what-was-read)
  (with-operations-tree (dir)
    (ops-session dir "g f b . t x t RET D y")
    ;; marks drawn from what was read: a thing put in the trash meanwhile shows only once it is read again
    (let ((f (ops-session dir
                          (list "g t" (lambda () (tuatara.io:trash-path (namestring (here dir "a.txt")))) "m u TAB TAB")
                          :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 thing in the trash"))
      (false (tuatara.frontend.fake:fake-frame-showing f "2 things in the trash")))
    ;; rimu having changed the trash, the list shown reads it again by itself
    (let ((f (ops-session dir (list "g t" (lambda ()
                                            (tuatara.io:trash-path (namestring (here dir "sub")))
                                            (tuatara.defaults::trash-changed))
                                    :tick)
                          :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "3 things in the trash")))
    ;; deleted for good in the background, the list read again after
    (let ((f (ops-session dir "g t D y RET" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Deleted for good"))
      (true (tuatara.frontend.fake:fake-frame-showing f "2 things in the trash")))))

(define-test (rimu-operations restored-into-odd-names)
  ;; put back as a name in a directory not there, whose name holds [ ] and *: the
  ;; directory made again, characters, not patterns
  (with-operations-tree (dir)
    (let ((target (concatenate 'string (tuatara.io:native dir) "gone [1]*/b.txt")))
      (ops-session dir "g f b . t x t RET D y")
      (alexandria:write-string-into-file "new beta" (here dir "b.txt"))
      (let ((f (ops-session dir (format nil "g t R y C-a C-k ~a C-j" (rimu-typed target)) :width 300)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Put back 1 file")))
      (is string= "beta" (file-text (sb-ext:parse-native-namestring target))))))

(define-test (rimu-operations trash-refresh)
  ;; r and g r list the trash again, what went there since shown; nothing put back
  (with-operations-tree (dir)
    (ops-session dir "g f b . t x t RET D y")
    (dolist (keys '("r" "g r"))
      (let ((name (if (string= keys "r") "a.txt" "sub")))
        (let ((f (ops-session dir (list "g t" (lambda () (tuatara.io:trash-path (namestring (here dir name)))) keys))))
          (true (tuatara.frontend.fake:fake-frame-showing f (if (string= keys "r") "2 things in the trash" "3 things in the trash")))
          (false (tuatara.frontend.fake:fake-frame-showing f "Put back 1 file"))
          (false (probe-file (here dir "b.txt"))))))))

(define-test (rimu-operations typed-line-selected)
  ;; as Vertico does: in C-x d the line typed is selected while it names a directory, RET takes it;
  ;; C-n goes to the first directory, RET into it, RET again takes it
  (with-operations-tree (dir)
    (rimu-forget)
    (let ((tuatara-user:*rimu-preview* nil))
      (multiple-value-bind (f editor) (run-keys (format nil "C-x d C-a C-k ~a RET" (rimu-typed (namestring dir)))
                                                :width 300
                                                :height 20)
        (true (tuatara.frontend.fake:fake-frame-showing f "*/"))
        (is string= (namestring dir)
            (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                         'tuatara.defaults::rimu-directory)))
      (rimu-forget)
      (multiple-value-bind (f editor) (run-keys (format nil
                                                        "C-x d C-a C-k ~a C-n RET RET"
                                                        (rimu-typed (namestring dir)))
                                                :width 300
                                                :height 20)
        (declare (ignore f))
        (is string= (namestring (here dir "sub/"))
            (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                         'tuatara.defaults::rimu-directory)))
      ;; + with a name begun that a directory begins with (s, sub/ there): sub/ selected; C-p RET makes s
      (ops-session dir (format nil "+ C-a C-k ~a s C-p RET" (rimu-typed (namestring dir))) :width 300)
      (true (probe-file (here dir "s/")))
      (false (probe-file (here dir "sub/s/"))))
    ;; C-x C-f on a directory, the line typed selected: RET lists it, as Emacs's dired does
    (rimu-forget)
    (let ((tuatara-user:*rimu-preview* nil))
      (multiple-value-bind (f editor) (run-keys (format nil "C-x C-f C-a C-k ~a RET"
                                                        (rimu-typed (namestring (here dir "sub/"))))
                                                :width 300 :height 20)
        (declare (ignore f))
        (is string= (namestring (here dir "sub/"))
            (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                         'tuatara.defaults::rimu-directory))))
    ;; C-j with nothing typed: this directory, the one the editor is in
    (rimu-forget)
    (let ((tuatara-user:*rimu-preview* nil)
          (*default-pathname-defaults* (pathname (namestring dir))))
      (multiple-value-bind (f editor) (run-keys "C-x d C-a C-k C-j" :width 300 :height 20)
        (declare (ignore f))
        (true (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                           'tuatara.defaults::rimu-directory))))
    ;; M the same: su, sub/ selected, RET into it, RET moves there
    (ops-session dir (format nil "g f b . t x t RET M C-a C-k ~a s u RET RET" (rimu-typed (namestring dir))) :width 300)
    (is string= "beta" (alexandria:read-file-into-string (here dir "sub/b.txt")))))
(define-test (rimu-operations last-used-first)
  ;; what was chosen lately in a directory, or something in it, comes first there: RET goes that way
  (with-operations-tree (dir)
    (ensure-directories-exist (here dir "zeta/"))
    (tuatara.defaults::note-chosen-path (namestring (here dir "zeta/notes.txt")))
    (let ((tuatara-user:*last-used-first* t))
      (rimu-forget)
      (multiple-value-bind (f editor) (run-keys (format nil
                                                        "C-x d C-a C-k ~a C-n RET RET"
                                                        (rimu-typed (namestring dir)))
                                                :width 300
                                                :height 20)
        (declare (ignore f))
        (is string= (namestring (here dir "zeta/"))
            (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                         'tuatara.defaults::rimu-directory)))
      ;; and what is chosen is remembered, the latest first
      (is string= (namestring (here dir "zeta/")) (first (tuatara.defaults::chosen-paths))))
    ;; with *last-used-first* NIL: the plain order, sub/ before zeta/
    (tuatara.defaults::note-chosen-path (namestring (here dir "zeta/notes.txt")))
    (let ((tuatara-user:*last-used-first* nil))
      (rimu-forget)
      (multiple-value-bind (f editor) (run-keys (format nil
                                                        "C-x d C-a C-k ~a C-n RET RET"
                                                        (rimu-typed (namestring dir)))
                                                :width 300
                                                :height 20)
        (declare (ignore f))
        (is string= (namestring (here dir "sub/"))
            (tuatara.buffer:buffer-local (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                         'tuatara.defaults::rimu-directory))))))

(define-test (rimu-operations links-never-followed)
  (with-test-directory (dir)
    (let ((outside (merge-pathnames "outside/" dir))
          (tree (merge-pathnames "tree/" dir)))
      (ensure-directories-exist outside)
      (alexandria:write-string-into-file "keep" (merge-pathnames "precious.txt" outside))
      (flet ((outside-whole () (and (probe-file (merge-pathnames "precious.txt" outside))
                                    (equal '("precious.txt")
                                           (mapcar #'first (tuatara.io:directory-entries (namestring outside))))))
             (fill-tree ()
               (ensure-directories-exist (merge-pathnames "sub/deeper/" tree))
               (dotimes (i 20)
                 (alexandria:write-string-into-file "x"
                                                    (merge-pathnames (format nil "sub/f~d" i) tree)
                                                    :if-exists :supersede)
                 (alexandria:write-string-into-file "y"
                                                    (merge-pathnames (format nil "sub/deeper/g~d" i) tree)
                                                    :if-exists :supersede))))
        ;; a directory swapped for a link to another between being examined and opened: not opened through it
        (sb-posix:symlink (namestring outside) (namestring (merge-pathnames "swapped" dir)))
        (tuatara.io::call-with-parent (namestring (merge-pathnames "swapped" dir))
          (lambda (dirfd name)
            (fail (tuatara.io::open-directory-entry dirfd name "swapped") 'tuatara.io:file-system-error)
            (fail (tuatara.io::copy-file-at dirfd name dirfd (tuatara.text:string-octets "copied") "swapped" "copied")
                'tuatara.io:file-system-error)))
        (false (probe-file (merge-pathnames "copied" dir)))
        ;; deleted and copied while another program swaps a directory in it for a link to OUTSIDE, again and again
        (let* ((sub (namestring (merge-pathnames "tree/sub" dir)))
               (aside (namestring (merge-pathnames "tree/aside" dir)))
               (stop nil)
               ;; the tree filled again only while SUB is a directory, never written through the link
               (lock (sb-thread:make-mutex :name "swap"))
               (swapper (sb-thread:make-thread
                         (lambda ()
                           (loop until stop
                                 do (sb-thread:with-mutex (lock)
                                      (ignore-errors
                                       (when (probe-file sub)
                                         (sb-posix:rename sub aside)
                                         (sb-posix:symlink (namestring outside) sub)
                                         (sb-posix:unlink sub)
                                         (sb-posix:rename aside sub))))))
                         :name "swapper")))
          (unwind-protect
               (dotimes (round 60)
                 (sb-thread:with-mutex (lock) (ignore-errors (fill-tree)))
                 (ignore-errors (tuatara.io:copy-path-tree (namestring tree) (namestring (merge-pathnames "copy" dir))))
                 (ignore-errors (tuatara.io:delete-tree (namestring (merge-pathnames "copy" dir))))
                 (ignore-errors (tuatara.io:delete-tree (namestring tree))))
            (setf stop t)
            (sb-thread:join-thread swapper)))
        (true (outside-whole) "what the links led to is untouched")))))

(define-test (rimu-operations deep-trees-refused)
  ;; a tree nested deeper than *DIRECTORY-TREE-DEPTH-LIMIT*: refused whole, never left half-copied, nothing hidden
  ;; beside
  (with-test-directory (dir)
    (let ((tuatara.io::*directory-tree-depth-limit* 4)
          (deep (merge-pathnames "deep/a/b/c/d/e/f/" dir))
          (shallow (merge-pathnames "shallow/a/b/" dir)))
      (ensure-directories-exist deep)
      (ensure-directories-exist shallow)
      (alexandria:write-string-into-file "x" (merge-pathnames "file" deep))
      (fail (tuatara.io:copy-path-tree (namestring (merge-pathnames "deep" dir))
                                       (namestring (merge-pathnames "copy" dir)))
          'tuatara.io:file-system-error)
      (is equal '("deep" "shallow") (sort (mapcar #'first (tuatara.io:directory-entries (namestring dir))) #'string<))
      (fail (tuatara.io:delete-tree (namestring (merge-pathnames "deep" dir))) 'tuatara.io:file-system-error)
      (true (probe-file (merge-pathnames "file" deep)))
      ;; within the depth, both are done
      (true (tuatara.io:copy-path-tree (namestring (merge-pathnames "shallow" dir))
                                       (namestring (merge-pathnames "copy" dir))))
      (true (tuatara.io:delete-tree (namestring (merge-pathnames "copy" dir))))
      (let ((tuatara.io::*directory-tree-depth-limit* 20))
        (true (tuatara.io:delete-tree (namestring (merge-pathnames "deep" dir))))))))

(define-test (rimu-operations trash-as-a-list)
  ;; the trash as the buffer list is: a section for your trash, marks, two put back at once,
  ;; one marked for deletion deleted for good with x
  (with-operations-tree (dir)
    (ops-session dir "g f a . t x t RET D y g f b . t x t RET D y g f s u b RET D y")
    (let ((f (ops-session dir "g t" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "▾ Your trash (3)"))
      (true (tuatara.frontend.fake:fake-frame-showing f "sub/"))
      (true (tuatara.frontend.fake:fake-frame-showing f "3 things in the trash")))
    ;; sub, then b, marked (the last to go first), put back after one question
    (let ((f (ops-session dir "g t m m R y" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Put back the 2 things? (y or n)"))
      (true (tuatara.frontend.fake:fake-frame-showing
             f (format nil "  ~a" (tuatara.command::abbreviated-path (namestring dir)))))
      (true (probe-file (here dir "b.txt")))
      (true (probe-file (here dir "sub/c.txt")))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 thing in the trash")))
    ;; a.txt marked for deletion and deleted for good
    (let ((f (ops-session dir "g t d x y RET" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Delete the thing a.txt for good?"))
      (false (probe-file (here dir "a.txt")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Nothing in the trash")))))

(define-test (rimu-operations trash-filtered-questions)
  ;; in the trash list narrowed by a filter, R and D on the marked say how many the filter hides;
  ;; answered no, nothing is put back or deleted
  (with-operations-tree (dir)
    (ops-session dir "g f a . t x t RET m m D y")
    (unwind-protect
         (loop for (keys question) in '(("R" "Put back the 2 things? (y or n)")
                                        ("D" "Delete the 2 things for good?"))
               do (let ((f (ops-session dir (format nil "g t C-x / r M-< C-n C-n C-n m m C-x / s a . t x t RET ~a" keys)
                                        :width (width-for dir 200))))
                    (true (tuatara.frontend.fake:fake-frame-showing f question))
                    (true (tuatara.frontend.fake:fake-frame-showing f "1 of them is hidden by the filter."))))
      (let ((list (tuatara.buffer:find-buffer "*Trash*")))
        (when list (tuatara.buffer:kill-buffer list))))
    (false (probe-file (here dir "a.txt")))
    (false (probe-file (here dir "b.txt")))))

(defun filter-line (editor)
  "The line saying how the current list is narrowed by search filters, or NIL."
  (find-if (lambda (line) (search "iltered by" line)) (rimu-lines editor)))

(define-test (rimu-operations narrowed-by-filters)
  ;; C-x / s narrows a directory's list to the entries whose lines match, as in every list;
  ;; filters stack, and C-x / r takes them away
  (with-operations-tree (dir)
    (multiple-value-bind (f editor) (ops-session dir "C-x / s t x t RET")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (true (find-if (lambda (l) (search "a.txt" l)) lines))
        (true (find-if (lambda (l) (search "b.txt" l)) lines))
        (false (find-if (lambda (l) (search "sub" l)) lines))
        (false (find-if (lambda (l) (search "link" l)) lines))
        (true (search "Filtered by txt: 2 of 4 entries" (filter-line editor)))
        ;; the directory's name stays above the entries
        (true (find-if (lambda (l) (search (string-right-trim "/" (namestring dir)) l)) lines))))
    (multiple-value-bind (f editor) (ops-session dir "C-x / s t x t RET C-x / s a RET")
      (declare (ignore f))
      (true (search "Filtered by txt, a: 1 of 4 entries" (filter-line editor)))
      (false (find-if (lambda (l) (search "b.txt" l)) (rimu-lines editor))))
    (multiple-value-bind (f editor) (ops-session dir "C-x / s t x t RET C-x / s a RET C-x / r")
      (true (tuatara.frontend.fake:fake-frame-showing f "2 filters taken away"))
      (false (filter-line editor))
      (true (find-if (lambda (l) (search "link" l)) (rimu-lines editor))))
    ;; each line still acts on the entry it shows
    (multiple-value-bind (f editor) (ops-session dir "C-x / s b RET g f b . t x t RET")
      (declare (ignore f))
      (let ((list (session-buffer editor)))
        (is string= "b.txt"
            (tuatara.io:listed-name (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-point list))))
        (is equal (list (tuatara.io:native (here dir "b.txt"))) (tuatara.defaults::rimu-chosen-paths list))))
    ;; read again, or laid out anew, the list is narrowed again
    (dolist (keys '("g r" "I" "s" "H"))
      (multiple-value-bind (f editor) (ops-session dir (format nil "C-x / s t x t RET ~a" keys))
        (declare (ignore f))
        (true (search "Filtered by txt: " (filter-line editor)) "~a" keys)
        (false (find-if (lambda (l) (search "sub" l)) (rimu-lines editor)))))))

(define-test (rimu-operations filters-by-column)
  ;; with the details shown, C-x / f asks for a column, the name among them, and tries that cell
  ;; alone: ^b finds b.txt by its name, which the whole line, starting with its mark and
  ;; details, never begins with; with the names alone there is no column to ask for
  (with-operations-tree (dir)
    (multiple-value-bind (f editor) (ops-session dir (list "I" (laid-out-again) "C-x / f n a m e RET ^ b RET"))
      (let ((lines (rimu-lines editor)) (list (session-buffer editor)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Filter by the column:"))
        (true (find-if (lambda (l) (search "b.txt" l)) lines))
        (false (find-if (lambda (l) (search "a.txt" l)) lines))
        (false (find-if (lambda (l) (search "sub" l)) lines))
        (is equal '("inode" "permissions" "links" "owner" "group" "size" "time" "name")
            (mapcar #'first (tuatara.defaults::list-table-columns list)))))
    (multiple-value-bind (f editor) (ops-session dir "")
      (declare (ignore f))
      (false (tuatara.defaults::list-table-columns (session-buffer editor))))))

(define-test (rimu-operations list-read-again-meanwhile)
  ;; a mark given while the list is read again still shows once that is over, and a list filtered by a column keeps
  ;; the entries the filter leaves when it is read again
  (with-operations-tree (dir)
    (flet ((read-again (&optional (then (constantly nil)))
             (lambda ()
               (let ((list (tuatara.command:current-buffer)))
                 (tuatara.defaults::rimu-update list :reread t :wait nil)
                 (funcall then list))))
           (mark (list)
             (tuatara.defaults::rimu-set-mark
              list (tuatara.buffer:buffer-line-number list (tuatara.buffer:buffer-point list)) #\>)))
      (let ((editor (nth-value 1 (ops-session dir (list "g f a . t x t RET" (laid-out-again) (read-again #'mark)
                                                        (laid-out-again) (laid-out-again) (laid-out-again))))))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) (rimu-lines editor))))
      (let ((lines (rimu-lines (nth-value 1 (ops-session dir (list "I" (laid-out-again)
                                                                   "C-x / f n a m e RET ^ b RET"
                                                                   (read-again) (laid-out-again) (laid-out-again)))))))
        (true (find-if (lambda (l) (search "b.txt" l)) lines))
        (false (find-if (lambda (l) (search "a.txt" l)) lines))))))

(define-test (rimu-operations marks-under-filters)
  ;; marks stay on the entries a filter hides, and the operations take them, their questions
  ;; saying how many the filter hides; a file marked in another directory is not one of them
  (with-operations-tree (dir)
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET m m C-x / s b RET")
      (declare (ignore f))
      (let ((list (session-buffer editor)))
        (false (find-if (lambda (l) (search "a.txt" l)) (rimu-lines editor)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) (rimu-lines editor)))
        (is equal (list (tuatara.io:native (here dir "a.txt")) (tuatara.io:native (here dir "b.txt")))
            (tuatara.defaults::rimu-chosen-paths list))))
    (let ((f (ops-session dir "g f a . t x t RET m m C-x / s b RET D" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Move 2 files to the trash?"))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 of them is hidden by the filter.")))
    (let ((f (ops-session dir "g f a . t x t RET m m C-x / s b RET C" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Copy 2 files to:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 of them is hidden by the filter.")))
    (true (probe-file (here dir "a.txt")))
    ;; marked while narrowed, the mark is still there once the filter is taken away; t turns only
    ;; the entries shown about
    (multiple-value-bind (f editor) (ops-session dir "C-x / s b RET g f b . t x t RET m C-x / r")
      (declare (ignore f))
      (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "b.txt" l))) (rimu-lines editor))))
    (multiple-value-bind (f editor) (ops-session dir "C-x / s t x t RET t C-x / r")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) lines))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "  " l) (search "sub" l))) lines))))
    ;; one marked in another directory is not hidden by this list's filter
    (let ((f (ops-session dir "g f a . t x t RET m g f s u b RET RET g f c . t x t RET m C-x / s z z RET C" :width 400)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Copy 2 files to:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 of them is hidden by the filter.")))))

(define-test (rimu-operations touch-says-what-the-filter-hides)
  ;; the prompt of the touch command shows, beside it, how many marked files the filter hides
  (with-operations-tree (dir)
    (let ((f (ops-session dir "g f a . t x t RET m m C-x / s b RET a" :width 200)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Touch:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 of them is hidden by the filter.")))))

(define-test (rimu-operations filters-and-directories)
  ;; going into a directory lists it whole, the filters dropped; going up too
  (with-operations-tree (dir)
    (multiple-value-bind (f editor) (ops-session dir "C-x / s s u b RET g f s u b RET RET")
      (declare (ignore f))
      (let ((list (session-buffer editor)))
        (false (tuatara:search-filters list))
        (false (filter-line editor))
        (true (find-if (lambda (l) (search "c.txt" l)) (rimu-lines editor)))))
    (multiple-value-bind (f editor) (ops-session dir "g f s u b RET RET C-x / s z z RET h")
      (declare (ignore f))
      (false (filter-line editor))
      (true (find-if (lambda (l) (search "a.txt" l)) (rimu-lines editor))))
    ;; a file made on disk while the list is narrowed shows when it matches, the filter kept
    (multiple-value-bind (f editor seen)
        (disk-change-session dir (lambda ()
                                   (alexandria:write-string-into-file "x" (here dir "made.dat"))
                                   (alexandria:write-string-into-file "x" (here dir "made.txt")))
                             "made.txt" :before "C-x / s t x t RET")
      (declare (ignore f))
      (true seen)
      (let ((text (tuatara.buffer:buffer-string (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
        (false (search "made.dat" text))
        (true (search "Filtered by txt: 3 of" text))))))

(define-test (rimu-operations filters-beside-the-preview)
  ;; the preview shows the entry on the line of the narrowed list
  (with-operations-tree (dir)
    (rimu-forget)
    (let ((tuatara-user:*rimu-preview* t) (tuatara-user:*rimu-preview-delay* 0))
      (let ((f (run-keys (list (format nil "C-x d C-a C-k ~a C-j C-x / s b . t x t RET" (rimu-typed (namestring dir)))
                               :tick :tick)
                         :width 120 :height 20)))
        (true (tuatara.frontend.fake:fake-frame-showing f "beta"))
        (false (tuatara.frontend.fake:fake-frame-showing f "alpha"))))
    (rimu-forget)))

(define-test (rimu-operations filters-in-a-safe-list)
  ;; a directory opened safely is narrowed as any list is, and still changes nothing
  (with-operations-tree (dir)
    (rimu-forget)
    (multiple-value-bind (f editor)
        (run-keys (format nil "M-x f i n d - f i l e - s a f e l y RET C-a C-k ~a C-j C-x / s a . t x t RET D"
                          (rimu-typed (namestring dir)))
                  :width 120 :height 20)
      (true (tuatara.io:safe-visit-p (session-buffer editor)))
      (true (search "Filtered by a.txt: 1 of 4 entries" (filter-line editor)))
      (false (find-if (lambda (l) (search "b.txt" l)) (rimu-lines editor)))
      (true (tuatara.frontend.fake:fake-frame-showing f "changes files, and"))
      (true (probe-file (here dir "a.txt"))))
    (rimu-forget)))

(define-test (rimu-operations mark-keys-mirrored-under-c-c)
  ;; C-c m marks like m, and the master mark is on g m and C-c *, so that no C-c key hides the mirror of m
  (with-operations-tree (dir)
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET C-c m")
      (declare (ignore f))
      (true (find-if (lambda (l) (and (uiop:string-prefix-p "> " l) (search "a.txt" l))) (rimu-lines editor)))
      (false (find-if (lambda (l) (uiop:string-prefix-p "M " l)) (rimu-lines editor))))
    (dolist (keys '("g m" "C-c *"))
      (multiple-value-bind (f editor) (ops-session dir (format nil "g f a . t x t RET ~a" keys))
        (declare (ignore f))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "M " l) (search "a.txt" l))) (rimu-lines editor))
              "~a" keys)))))

(define-test (rimu-operations differences-from-a-master)
  ;; = compares the entries marked with a master, all in one buffer, the master the old; with C-u as without one
  (with-operations-tree (dir)
    (alexandria:write-string-into-file "alpha" (here dir "same.txt"))
    (flet ((text (name)
             (let ((buffer (tuatara.buffer:find-buffer name)))
               (when buffer
                 (loop repeat 200 while (search "Comparing " (tuatara.buffer:buffer-string buffer)) do (sleep 0.02))
                 (prog1 (tuatara.buffer:buffer-string buffer) (tuatara.buffer:kill-buffer buffer)))))
           (keys (then) (format nil "g f b . t x t RET C-c * g f a . t x t RET ~a" then)))
      ;; the one on the line
      (ops-session dir (keys "="))
      (let ((text (text "*Diff: b.txt and a.txt*")))
        (true (search "+alpha" text) "~a" text))
      ;; two marked
      (ops-session dir (keys "m g f s a m e . t x t RET m ="))
      (let ((text (text "*Diff: b.txt and 2 others*")))
        (true (search "/a.txt" text) "~a" text)
        (true (search "/same.txt" text))
        (is = 2 (loop for at = (search "+alpha" text) then (search "+alpha" text :start2 (1+ at)) while at count t)))
      ;; C-u: the two marked with each other, the master left out
      (ops-session dir (keys "m g f s a m e . t x t RET m C-u ="))
      (true (search "No differences:" (text "*Diff: a.txt and same.txt*")))
      ;; two masters: none compared
      (multiple-value-bind (f editor) (ops-session dir (keys "C-c * g f s a m e . t x t RET ="))
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "2 masters are marked: leave one"))))
    ;; one the same and one that cannot be compared are said beside the others
    (let ((text (tuatara.text:rope-string
                 (tuatara.defaults::differences-with-each
                  (namestring (here dir "a.txt"))
                  (list (namestring (here dir "same.txt")) (namestring (here dir "gone.txt"))
                        (namestring (here dir "b.txt")))))))
      (true (search "No differences:" text) "~a" text)
      (true (search "gone.txt could not be compared: " text) "~a" text)
      (true (search "-alpha" text) "~a" text))))

(define-test (rimu-operations masters-marked-apart)
  ;; g m marks a master (M) and goes on; the masters marked anywhere and the files marked here
  ;; come apart, a master never among those compared with it
  (with-operations-tree (dir)
    (multiple-value-bind (f editor) (ops-session dir "g f a . t x t RET g m g f b . t x t RET m")
      (declare (ignore f))
      (let ((buffer (session-buffer editor)))
        (true (find-if (lambda (l) (and (uiop:string-prefix-p "M " l) (search "a.txt" l))) (rimu-lines editor)))
        (multiple-value-bind (masters chosen) (tuatara.defaults::rimu-paths-marked-apart #\M
                                                                                         :files-only t
                                                                                         :buffer buffer)
          (is equal (list (tuatara.io:native (here dir "a.txt"))) masters)
          (is equal (list (tuatara.io:native (here dir "b.txt"))) chosen)))))
  (true (tuatara.defaults::fraction-p 1))
  (true (tuatara.defaults::fraction-p 0.8))
  (false (tuatara.defaults::fraction-p 0))
  (false (tuatara.defaults::fraction-p 1.5))
  (false (tuatara.defaults::fraction-p "0.5")))

(define-test (rimu-operations formatted-file-asked-alike)
  ;; A in a list asks what new-file-formatted asks but the subdirectory, and makes the same text
  (with-operations-tree (dir)
    (let ((tuatara-user:*formatted-file-prompts* '(:title :subdirectory :file-type))
          (tuatara-user:*formatted-file-type* :org)
          (tuatara-user:*formatted-file-directory* (namestring dir)))
      (let ((f (ops-session dir "A K e a SPC w a l k RET RET" :width 200)))
        (declare (ignore f))
        (let ((made (find-if (lambda (p) (search "--kea-walk" (file-namestring p))) (uiop:directory-files dir))))
          (true made)
          (when made
            (let ((text (alexandria:read-file-into-string made)))
              (true (uiop:string-prefix-p "#+title: Kea walk" text))
              (is string= text
                  (tuatara.defaults::formatted-file-start-text
                   (tuatara.defaults::formatted-file-type-for ".org") "Kea walk" '()
                   (subseq (file-namestring made) 0 15)
                   (tuatara.defaults::identifier-time (subseq (file-namestring made) 0 15))
                   ""))))))))
  (true (search "SKIP" (documentation 'tuatara.defaults::ask-formatted-file-answers 'function))))

(define-test (rimu-operations names-there-left-out-in-one-pass)
  ;; copying many files into a directory that holds every one of their names already, and leaving
  ;; those alone: the time the job takes to sort them out grows with their number alone, four times
  ;; the files at most about four times the time
  (let ((me sb-thread:*current-thread*))
    (flet ((mine (value)
             ;; on this thread alone, so that the rest of the editor looks at the disk as ever
             (lambda (f &rest arguments) (if (eq sb-thread:*current-thread* me) value (apply f arguments))))
           (seconds-each (count)
             (let ((pairs (loop for i below count
                                collect (cons (format nil "/nowhere/from/~d" i) (format nil "/nowhere/to/~d" i))))
                   (start (thread-cpu-time)))
               (tuatara.defaults::rimu-place-sorted-out pairs)
               (/ (- (thread-cpu-time) start) internal-time-units-per-second count))))
      (let ((faked '((tuatara.defaults::rimu-itself-p nil) (tuatara.io:path-stamp :there)
                     (tuatara.io:path-kind :regular) (tuatara.defaults::yes-or-no-p* nil))))
        (loop for (name value) in faked do (sb-int:encapsulate name 'names-there (mine value)))
        (unwind-protect
             (progn
               (seconds-each 2000)
               (let ((small (seconds-each 4000)) (large (seconds-each 16000)))
                 (true (< large (* 2.5 (max small 1/1000000))) "each file: ~,2e s of 4000, ~,2e s of 16000"
                       small large)))
          (loop for (name) in faked do (sb-int:unencapsulate name 'names-there)))))))

(define-test (rimu-operations made-from-untrusted-stays-untrusted)
  ;; what is unpacked, copied or moved out of an untrusted directory into one of your own stays untrusted, and so
  ;; does a project made of it, whose git, language servers and builds then run nothing until trusted; a copy of a
  ;; trusted file stays trusted
  (with-operations-tree (dir)
    (let* ((downloads (ensure-directories-exist (here dir "downloads/")))
           (tuatara-user:*untrusted-directories* (list (namestring downloads))))
      (flet ((work (verb from to)
               (if (eq verb :archive-of-two)
                   (tuatara.defaults::write-archive (mapcar #'namestring from) (namestring to))
                   (tuatara.defaults::rimu-work verb (cons (namestring from) (namestring to)) (list nil))))
             (untrusted (path) (tuatara.defaults::untrusted-path-p (namestring path)))
             (trusted-project (path) (tuatara.defaults::project-trusted-p (namestring path))))
        (ensure-directories-exist (here downloads "repo/.git/"))
        (alexandria:write-string-into-file (format nil "[filter \"x\"]~%  clean = touch ran~%")
                                           (here downloads "repo/.git/config"))
        (alexandria:write-string-into-file (format nil "* filter=x~%") (here downloads "repo/.gitattributes"))
        (is string= "" (bsdtar-make (here downloads "repo.zip") "zip" "-C" (namestring downloads) "repo"))
        (is string= "" (bsdtar-make (here downloads "loose.zip") "zip" "-C" (namestring (here downloads "repo/"))
                                    ".gitattributes" ".git"))
        ;; a repository unpacked whole into a directory of your own
        (work :extract (here downloads "repo.zip") (ensure-directories-exist (here dir "work/")))
        (true (untrusted (here dir "work/repo/.gitattributes")))
        (true (untrusted (here dir "work/repo/.git/config")))
        (false (trusted-project (here dir "work/repo/")))
        ;; unpacked piece by piece into a directory there already: what was there stays trusted, the project not
        (ensure-directories-exist (here dir "mine/"))
        (alexandria:write-string-into-file "own" (here dir "mine/own.txt"))
        (work :extract (here downloads "loose.zip") (here dir "mine/"))
        (false (untrusted (here dir "mine/own.txt")))
        (true (untrusted (here dir "mine/.gitattributes")))
        (false (trusted-project (here dir "mine/")))
        ;; unpacked into a directory made for it
        (work :extract (here downloads "loose.zip") (here dir "made/"))
        (false (trusted-project (here dir "made/")))
        ;; copied and moved out of it
        (work :copy (here downloads "repo") (here dir "copied"))
        (true (untrusted (here dir "copied/.gitattributes")))
        (false (trusted-project (here dir "copied/")))
        (alexandria:write-string-into-file "words" (here downloads "note.txt"))
        (work :move (here downloads "note.txt") (here dir "note.txt"))
        (true (untrusted (here dir "note.txt")))
        ;; packed with something of your own, and unpacked again
        (work :archive-of-two (list (here dir "sub/c.txt") (here dir "copied/.gitattributes")) (here dir "both.zip"))
        (true (untrusted (here dir "both.zip")))
        (work :extract (here dir "both.zip") (here dir "again/"))
        (true (untrusted (here dir "again/")))
        ;; a copy of what is trusted stays trusted
        (ensure-directories-exist (here dir "plain/"))
        (work :copy (here dir "sub") (here dir "plain/sub"))
        (false (untrusted (here dir "plain/sub/c.txt")))
        (true (trusted-project (here dir "plain/sub/")))))))

(define-modal-test (rimu-operations names-as-text-renamed-in-the-background)
  ;; the files renamed as their names were edited are renamed off the editor's thread
  (with-operations-tree (dir)
    (let* ((editor-thread nil)
           (thread (thread-of-call 'tuatara.defaults::rimu-rename-in-two-steps
                                   (lambda ()
                                     (setf editor-thread sb-thread:*current-thread*)
                                     (ops-session dir "g f a . t x t RET C-x C-q i C-a C-k a 3 . t x t C-g C-c C-c")))))
      (true thread)
      (true (and thread (not (eq thread editor-thread))))
      (true (probe-file (here dir "a3.txt")))
      (rename-file (here dir "a3.txt") (here dir "a.txt")))))

(define-modal-test (rimu-operations names-as-text-stopped)
  ;; a rename of names edited as text asked to stop as it begins renames nothing and shows the names again; asked in
  ;; its second step it renames them all, and the list and the buffers follow
  (flet ((stopped-at (dir count)
           ;; the session, the job asked to stop at its rename COUNT
           (let ((rename (fdefinition 'tuatara.io:rename-path)) (calls 0))
             (sb-int:encapsulate 'tuatara.defaults::rimu-rename-in-two-steps 'stopping
                                 (lambda (function directory changes)
                                   (with-functions-replaced
                                       ((tuatara.io:rename-path
                                         (lambda (&rest arguments)
                                           (when (= (incf calls) count)
                                             (setf (car (tuatara.runtime:current-job-cancel)) t))
                                           (apply rename arguments))))
                                     (funcall function directory changes))))
             (unwind-protect
                  (ops-session dir
                               (list "g f a . t x t RET C-x C-q i C-a C-k a 3 . t x t C-g j i C-a C-k b 3 . t x t C-g"
                                     "C-c C-c"
                                     (lambda ()
                                       (tuatara.runtime:wait-until
                                        (lambda () (notany (lambda (job)
                                                             (and (tuatara.defaults::rimu-names-job-p job)
                                                                  (tuatara.runtime:job-running-p job)))
                                                           tuatara.runtime:*jobs*))
                                        10))
                                     :tick)
                               :width 160)
               (sb-int:unencapsulate 'tuatara.defaults::rimu-rename-in-two-steps 'stopping)
               (dolist (buffer (copy-list tuatara.buffer:*buffers*))
                 (when (uiop:string-prefix-p "*Rename: " (tuatara.buffer:buffer-name buffer))
                   (tuatara.buffer:kill-buffer buffer)))))))
    (with-operations-tree (dir)
      (let ((f (stopped-at dir 1)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing renamed: stopped"))
        (true (probe-file (here dir "a.txt")))
        (true (probe-file (here dir "b.txt")))
        (false (probe-file (here dir "a3.txt")))))
    (with-operations-tree (dir)
      (let ((buffer (tuatara.io:visit-file (namestring (here dir "b.txt")))))
        (unwind-protect
             (let ((f (stopped-at dir 3)))
               (true (tuatara.frontend.fake:fake-frame-showing f "Renamed 2"))
               (true (tuatara.frontend.fake:fake-frame-showing f "b3.txt"))
               (true (probe-file (here dir "a3.txt")))
               (true (probe-file (here dir "b3.txt")))
               (is string= "b3.txt" (tuatara.io:native-file-name (tuatara.buffer:buffer-file buffer))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rimu-operations rename-in-two-steps-says-what-it-leaves)
  ;; what goes wrong in the second step, memory running out too, ends one file's rename and not the others'; one that
  ;; cannot be put back either is said with both its names
  (flet ((renamed (dir condition)
           (let ((rename (fdefinition 'tuatara.io:rename-path)) (calls 0))
             (with-functions-replaced ((tuatara.io:rename-path
                                        (lambda (&rest arguments)
                                          (when (= 3 (incf calls))
                                            (put-file (here dir "a.txt") "another's")
                                            (error condition))
                                          (apply rename arguments))))
               (multiple-value-list (handler-case (tuatara.defaults::rimu-rename-in-two-steps
                                                   (tuatara.io:native dir) '(("a.txt" . "1.txt") ("b.txt" . "2.txt")))
                                      (storage-condition () :unwound)))))))
    (dolist (condition '(sb-kernel::heap-exhausted-error program-error))
      (with-operations-tree (dir)
        (destructuring-bind (done &optional failed why) (renamed dir condition)
          (false why)
          (is equal (list (cons (namestring (here dir "b.txt")) (namestring (here dir "2.txt")))) done)
          (is = 1 (length failed))
          (true (search "a.txt is left as .tuatara-rename-" (first failed)) "~s" failed)
          (is string= "another's" (file-text (here dir "a.txt")))
          (true (probe-file (here dir "2.txt")))
          (is = 1 (count-if (lambda (name) (uiop:string-prefix-p ".tuatara-rename-" name))
                            (tuatara.io:directory-names (tuatara.io:native dir)))))))))

(define-test (rimu-operations rename-in-two-steps-failing-once-done)
  ;; memory running out once the system has renamed a file is no rename that failed: the file is where it was to be
  (dolist (at '(1 3))
    (with-operations-tree (dir)
      (let ((rename (fdefinition 'tuatara.io:rename-path)) (calls 0))
        (with-functions-replaced ((tuatara.io:rename-path
                                   (lambda (&rest arguments)
                                     (apply rename arguments)
                                     (when (= at (incf calls)) (error 'sb-kernel::heap-exhausted-error)))))
          (multiple-value-bind (done failed why)
              (tuatara.defaults::rimu-rename-in-two-steps (tuatara.io:native dir)
                                                          '(("a.txt" . "1.txt") ("b.txt" . "2.txt")))
            (is = 2 (length done))
            (is equal '() failed)
            (false why)
            (true (probe-file (here dir "1.txt")))
            (true (probe-file (here dir "2.txt")))))))))

(define-test (rimu-operations link-to-a-closed-place-said-as-it-is)
  ;; a link here leading into a directory closed to you is not said to lead nowhere, in a list of a directory and of
  ;; files found
  (with-test-directory (dir)
    (let ((there (tuatara.io:native dir)))
      (put-file (ensure-directories-exist (here dir "closed/x")) "x")
      (sb-posix:symlink "closed/x" (concatenate 'string there "shut"))
      (sb-posix:symlink "missing" (concatenate 'string there "lost"))
      (sb-posix:chmod (concatenate 'string there "closed") 0)
      (unwind-protect
           (flet ((why (entry) (string-downcase (tuatara.defaults::rimu-unopenable-reason entry))))
             (let ((entries (tuatara.io:list-directory there)))
               (flet ((entry (name) (find name entries :key #'tuatara.io:listed-name :test #'string=)))
                 (is equal "where shut leads could not be examined (permission denied): closed/x" (why (entry "shut")))
                 (is equal "lost leads nowhere: missing" (why (entry "lost")))))
             (is equal "where shut leads could not be examined (permission denied)"
                 (why (tuatara.defaults::rimu-found-entry there "shut")))
             (true (uiop:string-prefix-p "lost leads nowhere" (why (tuatara.defaults::rimu-found-entry there "lost")))))
        (sb-posix:chmod (concatenate 'string there "closed") #o700)))))

(defun trash-note (name &key (age 7200))
  "Write in your trash the .trashinfo of NAME, written AGE seconds ago, with
no file NAME there. Returns the file's name and the .trashinfo's."
  (let* ((trash (tuatara.io:home-trash))
         (info (format nil "~ainfo/~a.trashinfo" trash name)) (path (format nil "~afiles/~a" trash name))
         (then (- (get-universal-time) tuatara.dates:+unix-epoch+ age)))
    (ensure-directories-exist info)
    (put-file info (format nil "[Trash Info]~%Path=/x/~a~%DeletionDate=2026-01-01T00:00:00~%" name))
    (sb-posix:utimes info then then)
    (values path info)))

(defun trash-operated (verb pair info)
  "Do VERB to PAIR, a thing in the trash whose .trashinfo is INFO, and take it
in. Returns the operation and what was said."
  (with-messages-said (said)
    (let ((operation (tuatara.defaults::rimu-start-operation verb (list pair) nil :along (constantly info))))
      (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p operation))) 20)
      (tuatara.runtime:job-take-in operation)
      (values operation (said)))))

(define-test (rimu-operations trash-info-whose-file-is-gone)
  ;; a thing in the trash whose file is gone has its .trashinfo deleted, and is not said to be deleted itself; put
  ;; back, it is said to be gone
  (with-operations-tree (dir)
    (multiple-value-bind (path info) (trash-note "lost.txt")
      (ensure-directories-exist path)
      (let ((restored (trash-operated :restore (cons path (namestring (here dir "lost.txt"))) info)))
        (true (search "it is no longer in the trash" (first (tuatara.defaults::rimu-operation-failed restored))))
        (true (probe-file info)))
      (multiple-value-bind (operation said) (trash-operated :delete (list path) info)
        (is equal '() (tuatara.defaults::rimu-operation-failed operation))
        (true (search "Deleted for good 0 files; 1 gone already" said) "~a" said)
        (false (probe-file info))))))

(define-test (rimu-operations trash-note-dated-later-than-now)
  ;; a note dated years ahead, written while a clock was wrong, is judged by when it last changed, so it can go
  (let ((settles tuatara.defaults::*trash-note-settles*))
    (with-operations-tree (dir)
      (multiple-value-bind (path info) (trash-note "ahead.txt" :age (- (* 10 365 86400)))
        (ensure-directories-exist path)
        (true (search "still be on its way" (nth-value 1 (trash-operated :delete (list path) info))))
        (true (probe-file info))
        (unwind-protect
             (progn (setf tuatara.defaults::*trash-note-settles* 0)
                    (sleep 1/10)
                    (true (search "1 gone already" (nth-value 1 (trash-operated :delete (list path) info))))
                    (false (probe-file info)))
          (setf tuatara.defaults::*trash-note-settles* settles))))))

(define-test (rimu-operations trash-info-kept-while-its-file-may-be-somewhere)
  ;; a .trashinfo stays, and nothing is said to be deleted, when its file is only out of reach (files/ a link to a drive
  ;; not mounted, the mount point there or not), when it was written a moment ago, its file perhaps still on its way,
  ;; and when the whole trash went with its drive
  (flet ((kept (path info words)
           (multiple-value-bind (operation said) (trash-operated :delete (list path) info)
             (is = 1 (length (tuatara.defaults::rimu-operation-failed operation)))
             (is equal '() (tuatara.defaults::rimu-operation-done-pairs operation))
             (true (search words said) "~a" said)
             (true (search "eleted for good 0 files" said) "~a" said)
             (false (search "gone already" said)))))
    (with-operations-tree (dir)
      (let ((drive (concatenate 'string (tuatara.io:native dir) "drive")))
        (multiple-value-bind (path info) (trash-note "far.txt")
          (sb-posix:symlink drive (concatenate 'string (tuatara.io:home-trash) "files"))
          (kept path info "may be on a drive not mounted")
          (sb-posix:mkdir drive #o700)
          (kept path info "may be on a drive not mounted")
          (true (probe-file info)))))
    (with-operations-tree (dir)
      (multiple-value-bind (path info) (trash-note "young.txt" :age 5)
        (ensure-directories-exist path)
        (kept path info "still be on its way")
        (true (probe-file info))))
    (with-operations-tree (dir)
      (let ((away (concatenate 'string (tuatara.io:native dir) "pulled-out/")))
        (kept (concatenate 'string away "files/x") (concatenate 'string away "info/x.trashinfo") "not done")))))

(define-test (rimu-operations trash-left-alone-is-said)
  ;; emptying the trash when what is shown is in a drive's trash that may not be used says so, not that it is empty,
  ;; and beside others the question says how many are left
  (let ((details '()) (deleted nil)
        (list (tuatara.buffer:make-buffer "*trash test*"))
        (sound (tuatara.defaults::make-trashed "/x/" "a" nil "/a" "" nil))
        (other (tuatara.defaults::make-trashed "/y/" "b" "/y/" "/b" "" nil)))
    (setf (tuatara.buffer:buffer-local list 'tuatara.defaults::trash-read-at) 1)
    (unwind-protect
         (with-functions-replaced ((tuatara.command:current-buffer (lambda (&rest rest) (declare (ignore rest)) list))
                                   (tuatara.io:drive-trash-sound-p (constantly nil))
                                   (tuatara.command:yes-or-no-p* (lambda (prompt &key ((:details words))
                                                                                 &allow-other-keys)
                                                                   (declare (ignore prompt))
                                                                   (push words details) t))
                                   (tuatara.defaults::trash-delete-things (lambda (things list)
                                                                            (declare (ignore list))
                                                                            (setf deleted things))))
           (setf (tuatara.buffer:buffer-local list 'tuatara.defaults::trash-things) (list other))
           (true (uiop:string-prefix-p "Not deleted: the trash on that drive has links in it"
                                       (handler-case (tuatara.defaults::rimu-trash-empty)
                                         (tuatara.runtime:refusal (refusal) (princ-to-string refusal)))))
           (is equal '() deleted)
           (setf (tuatara.buffer:buffer-local list 'tuatara.defaults::trash-things) (list sound other))
           (tuatara.defaults::rimu-trash-empty)
           (is equal (list sound) deleted)
           (true (search "1 thing left as it is: the trash on that drive" (first (last details)))))
      (tuatara.buffer:kill-buffer list))))

(define-test (rimu-operations keywords-taken-off-only-when-confirmed)
  ;; no keywords given for files renamed with other keywords asks before it takes theirs off; no renames none
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "20260101T101010--old__a_b.txt" dir) "x")))
          (asked 0))
      (with-functions-replaced ((tuatara.defaults::rename-formatted-targets (lambda () (list file)))
                                (tuatara.defaults::read-keywords (lambda (&rest arguments)
                                                                   (declare (ignore arguments))
                                                                   nil))
                                (tuatara.command:y-or-n-p* (lambda (&rest arguments)
                                                             (declare (ignore arguments))
                                                             (incf asked) nil)))
        (tuatara.defaults::rename-formatted-keywords))
      (is = 1 asked)
      (true (probe-file file)))))

(define-test (rimu-operations stopped-without-waiting)
  ;; stopping an operation asks it to stop and returns at once, though its work is in the middle of one file
  (let* ((job (tuatara.defaults::make-rimu-operation :copy (list (cons "/nonexistent/a" "/nonexistent/b")) nil nil))
         (release (list nil)))
    (tuatara.runtime:start-job-thread job (lambda (job)
                                            (declare (ignore job))
                                            (loop repeat 100 until (car release) do (sleep 0.05))))
    (let ((start (monotonic-seconds)))
      (tuatara.runtime:job-stop job)
      (true (< (- (monotonic-seconds) start) 1/2)))
    (setf (car release) t)
    (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 5)
    (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))))

(define-test (rimu-operations put-back-in-the-background)
  ;; things are put back from the trash off the editor's thread
  (with-operations-tree (dir)
    (ops-session dir "g f b . t x t RET D y")
    (let* ((editor-thread nil)
           (thread (thread-of-call 'tuatara.io:move-path
                                   (lambda ()
                                     (setf editor-thread sb-thread:*current-thread*)
                                     (ops-session dir "g t R y" :width 300)))))
      (true thread)
      (true (and thread (not (eq thread editor-thread))))
      (is string= "beta" (alexandria:read-file-into-string (here dir "b.txt"))))))

(define-test (rimu-operations evidence-looked-at-in-the-background)
  ;; whether an operation would write in an evidence directory is found on the job's thread, not the editor's
  (let ((job nil))
    (let ((thread (thread-of-call 'tuatara.defaults::evidence-writing-refused
                                  (lambda ()
                                    (setf job (tuatara.defaults::rimu-start-operation
                                               :copy (list (cons "/nonexistent/a" "/nonexistent/b")) nil))))))
      (true thread)
      (false (eq thread sb-thread:*current-thread*)))
    (when job
      (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 5)
      (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*)))))

(define-test (rimu-operations unpacking-failure-and-cleanup-failure)
  ;; an archive that does not unpack, and a cleanup step that fails too: the error said is the unpacking's, the
  ;; other goes to the debug report
  (with-operations-tree (dir)
    (tuatara.defaults::write-archive (list (namestring (here dir "a.txt")) (namestring (here dir "b.txt")))
                                     (namestring (here dir "whole.tar")))
    (let ((octets (alexandria:read-file-into-byte-vector (here dir "whole.tar"))))
      (with-open-file (out (here dir "cut.tar") :direction :output :element-type '(unsigned-byte 8))
        (write-sequence octets out :end 700)))
    (drain-debug-reports)
    (setf tuatara-user:*debug-mode* t)
    (tuatara.runtime:set-debug t)
    (sb-int:encapsulate 'tuatara.io:delete-tree 'cleanup-fails
                        (lambda (function path &rest keys)
                          (if (search ".unpacking." path)
                              (error "the cleanup could not delete ~a" path)
                              (apply function path keys))))
    (unwind-protect
         (let ((said (extract-failure (here dir "cut.tar") (here dir "out/"))))
           (true said)
           (false (search "the cleanup could not" (or said "")) "~a" said)
           (true (some (lambda (report) (search "the cleanup could not delete" (fourth report)))
                       (sb-concurrency:list-queue-contents tuatara.runtime:*debug-reports*))))
      (sb-int:unencapsulate 'tuatara.io:delete-tree 'cleanup-fails)
      (drain-debug-reports))))

(define-test (rimu-operations another-machine-refused-for-make-and-archive)
  ;; a name typed for another machine is never made or written as a local path; the ssh run meanwhile, on a thread
  ;; of its own, is a stand-in that refuses, so nothing reads the developer's own ~/.ssh
  (with-operations-tree (dir)
    (let ((old tuatara.defaults::*ssh-program*))
      (setf tuatara.defaults::*ssh-program*
            (put-program (here dir "ssh") (format nil "#!/bin/sh~%echo 'ssh: nowhere is not known' >&2~%exit 255~%")))
      (unwind-protect
           (with-real-home-unreached
             (let ((f (ops-session dir (format nil "+ C-a C-k ~a C-j" (rimu-typed "/ssh:nowhere:/made/")))))
               (true (tuatara.frontend.fake:fake-frame-showing f "does not make directories on another machine")))
             (let ((f (ops-session dir (format nil "g f a . t x t RET c C-a C-k ~a C-j"
                                               (rimu-typed "/ssh:nowhere:/a.tar.gz"))
                                   :width 300)))
               (true (tuatara.frontend.fake:fake-frame-showing f "does not archive files on another machine"))))
        (tuatara.defaults::close-remote-links)
        (setf tuatara.defaults::*ssh-program* old)))))

(defmacro with-lettered-files ((directory) &body body)
  "Run BODY with DIRECTORY a new directory holding the files a to f and the empty
directory aside, in one with a trash of its own (WITH-OPERATIONS-TREE), and time
enough on a busy computer for what a play of recorded keys waits for."
  (let ((above (gensym "ABOVE")))
    `(with-operations-tree (,above)
       (let ((,directory (ensure-directories-exist (merge-pathnames "in/" ,above)))
             (tuatara.defaults::*save-wait* 10))
         (ensure-directories-exist (merge-pathnames "aside/" ,directory))
         (dolist (name '("a" "b" "c" "d" "e" "f"))
           (put-file (merge-pathnames name ,directory) name))
         ,@body))))

(defun work-taken-in ()
  "A step of OPS-SESSION's keys that waits for rimu's operations and has the
lists of what they changed shown, as the ticks of the editor do between keys."
  (lambda ()
    (true (tuatara.runtime:wait-until
           (lambda ()
             (tuatara.runtime:take-in-jobs)
             (tuatara.defaults::rimu-tick tuatara.command:*editor*)
             (not (or tuatara.runtime:*jobs* tuatara.defaults::*rimu-waiting*)))
           10))))

(defun name-at (buffer &optional (point (tuatara.buffer:buffer-point buffer)))
  "The name of the entry the line of POINT in the list BUFFER shows, or NIL."
  (let ((entry (tuatara.defaults::list-entry-at buffer point)))
    (and entry (tuatara.io:listed-name entry))))

(defun keys-played (keys)
  "The steps of OPS-SESSION's keys that play KEYS as recorded; a list (KEYS COUNT)
plays them as often."
  (destructuring-bind (keys &optional count) (if (listp keys) keys (list keys))
    (list (lambda () (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-here keys))
          (format nil "~@[C-u ~d ~]M-x ~a RET" count (rimu-typed "test-recorded-here")))))

(define-test (rimu-operations point-on-the-entry-that-took-the-place)
  ;; an entry gone leaves point on the next below that stays, or the nearest above at the end; one still there keeps it
  (loop for (keys name) in '(("g f c RET D y" "d") ("g f a RET D y" "b") ("g f f RET D y" "e")
                             ("g f b RET m m k D y" "d") ("g f a RET m m g f d RET D y" "d")
                             ("g f e RET m m k D y" "d") ("g f c RET M C-a C-k ~a C-j" "d"))
        do (dolist (played '(nil t))
             ;; a play stops where nothing is left below
             (unless (and played (member name '("e") :test #'string=))
               (with-lettered-files (dir)
                 (let* ((keys (format nil keys (rimu-typed (namestring (merge-pathnames "aside/" dir)))))
                        (editor (nth-value 1 (ops-session dir (append (if played (keys-played keys) (list keys))
                                                                      (list (work-taken-in)))
                                                          :width 200))))
                   (is equal name (name-at (session-buffer editor)) "~a, ~:[typed~;played~]: ~a" keys played
                       (session-message editor))))))))

(define-test (rimu-operations other-windows-on-the-entry-that-took-the-place)
  ;; each other window showing the list, and one that shows it again when it comes back to it
  (with-lettered-files (dir)
    (let* ((editor (nth-value 1 (ops-session dir (list "g f c RET C-x 2 C-x o g f e RET D y" (work-taken-in)
                                                       "C-x o D y" (work-taken-in))
                                             :width 200)))
           (list (session-buffer editor)))
      (is equal '("d" "f")
          (sort (mapcar (lambda (window) (name-at list (tuatara.display:window-point window)))
                        (tuatara.command:editor-windows editor))
                #'string<))))
  (with-lettered-files (dir)
    (let* ((list nil)
           (editor (nth-value 1 (ops-session
                                dir (list "g f c RET"
                                          (lambda ()
                                            ;; gone while the window shows another buffer
                                            (setf list (tuatara.command:current-buffer))
                                            (tuatara.command:show-buffer (tuatara.buffer:find-buffer "*scratch*"))
                                            (progn
                                              (tuatara.defaults::rimu-start-operation
                                               :delete (list (list (tuatara.io:native (merge-pathnames "c" dir)))) list)))
                                          (work-taken-in)
                                          (lambda () (tuatara.command:show-buffer list)))
                                :width 200))))
      (is equal "d" (name-at (session-buffer editor))))))

(define-test (rimu-operations recorded-keys-wait-for-the-work)
  ;; each D deletes the file it was recorded on and never another: the next key waits for the work and the list
  (loop for (keys left message)
          in '(("D y D y" ("a" "d" "e" "f")) ("D y j D y" ("a" "c" "e" "f")) (("D y" 3) ("a" "e" "f"))
               ("M C-a C-k ~a C-j D y" ("a" "d" "e" "f"))
               ("C-x C-q i C-e x C-g C-c C-c D y" ("a" "c" "d" "e" "f"))
               ("K D y" ("a" "b" "d" "e" "f"))
               ;; a name the list does not show, once renamed
               ("R C-a C-k . b C-j D y" (".b" "a" "c" "d" "e" "f") "hidden")
               (("D y" 9) ("a") "No file is left below"))
        do (with-lettered-files (dir)
             (let* ((aside (rimu-typed (namestring (merge-pathnames "aside/" dir))))
                    (keys (if (listp keys) keys (format nil keys aside)))
                    (editor (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played keys)
                                                                  (list (work-taken-in)))
                                                      :width 200)))
                    (said (session-message editor)))
               (is equal left (rimu-names-in dir) "~a: ~a" keys said)
               (is eq (and message t) (and (search "topped" said) t) "~a: ~a" keys said)
               (when message (true (search message said) "~a" said))))))

(defun call-with-operation-held (function)
  "Call FUNCTION with a function that lets the operations of rimu begin; until it
is called each waits, or is stopped."
  (let ((free nil))
    (sb-int:encapsulate 'tuatara.defaults::rimu-operate 'held
                        (lambda (inner operation &rest arguments)
                          (loop until free do (sleep 0.01))
                          (apply inner operation arguments)))
    (unwind-protect (funcall function (lambda () (setf free t)))
      (setf free t)
      (sb-int:unencapsulate 'tuatara.defaults::rimu-operate 'held))))

(define-test (rimu-operations typed-keys-never-wait-for-the-work)
  ;; by hand the next key is taken while the work goes on; recorded so, that is said
  (dolist (recording '(nil t))
    (with-lettered-files (dir)
      (call-with-operation-held
       (lambda (release)
         (let ((at nil) (said nil))
           (ops-session dir (list "g f b RET" (if recording "C-x (" "") "D y"
                                  (lambda () (setf said (session-message tuatara.command:*editor*))) "j"
                                  (lambda () (setf at (name-at (tuatara.command:current-buffer))))
                                  (if recording "C-x )" "") release (work-taken-in))
                        :width 200)
           (is equal "c" at)
           (is eq recording (and (search "Keys recorded now act on the list as it is" said) t) "~a" said)))))))

(define-test (rimu-operations quit-stops-a-play-waiting-for-the-work)
  ;; C-g ends the waiting and the play; the work it had begun goes on, and nothing after it is done
  (with-lettered-files (dir)
    (call-with-operation-held
     (lambda (release)
       (let ((said nil))
         (ops-session dir (append (list (lambda ()
                                          (setf (tuatara.frontend.fake:fake-pending
                                                 (tuatara.command:editor-frontend tuatara.command:*editor*))
                                                #'pending-while-playing))
                                        "g f b RET")
                                  (keys-played "D y j D y")
                                  (list "C-g" (lambda ()
                                                (setf said (session-message tuatara.command:*editor*))
                                                (funcall release))
                                        (work-taken-in)))
                      :width 200)
         (is equal '("a" "c" "d" "e" "f") (rimu-names-in dir) "~a" said)
         (true (search "Quit after 0 of 1 plays" said) "~a" said))))))

(define-test (rimu-operations recorded-keys-stop-where-the-work-asks-or-fails)
  ;; what the work asks is not answered by the recorded keys, and a play goes no further than work not done
  (with-lettered-files (dir)
    (let* ((sub (merge-pathnames "aside/" dir))
           (there (put-file (merge-pathnames "b" sub) "other"))
           (mark (messages-mark)) (said nil))
      (ops-session dir (append (list "g f b RET")
                               (keys-played (format nil "M C-a C-k ~a C-j y D y" (rimu-typed (namestring sub))))
                               (list (lambda ()
                                       ;; the question is put once the play is over
                                       (tuatara.runtime:wait-until
                                        (lambda () (or tuatara.command::*actions-from-threads*
                                                       (tuatara.command:editor-minibuffer-active
                                                        tuatara.command:*editor*)))
                                        10))
                                     "n o RET" (work-taken-in)))
                   :width 200)
      (setf said (messages-since mark))
      (true (search "A question waits for your answer" said) "~a" said)
      (is equal '("a" "b" "c" "d" "e" "f") (rimu-names-in dir) "~a" said)
      (is string= "other" (alexandria:read-file-into-string there))))
  (with-lettered-files (dir)
    (let ((said nil))
      (ops-session dir (append (list "g f b RET" (lambda () (sb-posix:chmod (namestring dir) #o500)))
                               (keys-played "D y j D y")
                               (list (lambda ()
                                       (setf said (session-message tuatara.command:*editor*))
                                       (sb-posix:chmod (namestring dir) #o700))))
                   :width 200)
      (true (search "topped" said) "~a" said)
      (is equal '("a" "b" "c" "d" "e" "f") (rimu-names-in dir)))))

(define-test (rimu-operations first-read-shown-though-asked-again)
  ;; asked for again while it is read for the first time, a directory is shown as soon as that read is over, and then
  ;; read again: asking again and again never keeps a long one from being seen
  (with-lettered-files (dir)
    (let ((free nil) (tuatara.defaults::*rimu-read-wait* 0) (shown '()))
      (sb-int:encapsulate 'tuatara.defaults::rimu-read 'held
                          (lambda (inner &rest arguments)
                            (loop repeat 1000 until free do (sleep 0.01))
                            (apply inner arguments)))
      (unwind-protect
           (ops-session
            dir (list (lambda ()
                        (let* ((list (tuatara.command:current-buffer)) (job (tuatara.defaults::rimu-list-job list)))
                          (flet ((listed () (and (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-listing) t)))
                            (push (listed) shown)
                            (tuatara.defaults::rimu-update list :reread t :wait nil)
                            (setf free t)
                            (sb-thread:join-thread (tuatara.defaults::rimu-job-thread job) :timeout 10 :default nil)
                            (tuatara.defaults::rimu-take-in-read)
                            (push (listed) shown)))))
            :width 200)
        (setf free t)
        (sb-int:unencapsulate 'tuatara.defaults::rimu-read 'held))
      (is equal '(t nil) shown))))

(define-test (rimu-operations one-read-for-each-renaming)
  ;; R in a play reads the directory once, as a long one takes time to read, and so does a new file
  (loop for (keys reads left) in '((("R C-e x C-j j" 3) 3 ("a" "bx" "cx" "dx" "e" "f")) ("a n e w C-j" 1 nil))
        do (with-lettered-files (dir)
             (let ((read 0))
               (ops-session
                dir (append (list "g f b RET"
                                  (lambda ()
                                    (sb-int:encapsulate 'tuatara.defaults::rimu-read 'counted
                                                        (lambda (inner &rest arguments)
                                                          (incf read)
                                                          (apply inner arguments)))))
                            (keys-played keys)
                            (list (lambda () (sb-int:unencapsulate 'tuatara.defaults::rimu-read 'counted))))
                :width 200)
               (is = reads read "~a" keys)
               (when left (is equal left (rimu-names-in dir)))))))

(define-test (rimu-operations recorded-keys-wait-for-the-list-laid-out)
  ;; a list shown another way, here with the dotfiles, is waited for however long laying it out takes: the next key
  ;; acts on what it then shows
  (with-lettered-files (dir)
    (put-file (merge-pathnames ".z" dir) "z")
    (sb-int:encapsulate 'tuatara.defaults::rimu-lay-out 'slow
                        (lambda (inner &rest arguments)
                          (when (plusp tuatara.command::*keys-plays-within*) (sleep 0.5))
                          (apply inner arguments)))
    (unwind-protect
         (let ((editor (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played "H g f . z RET D y k D y")
                                                             (list (work-taken-in)))
                                                 :width 200))))
           (false (probe-file (merge-pathnames ".z" dir)) "~a" (session-message editor)))
      (sb-int:unencapsulate 'tuatara.defaults::rimu-lay-out 'slow))))

(define-test (rimu-operations waiting-play-stops-at-a-question)
  ;; whatever a play waits for, a question from work in the background ends the waiting, refused, as nobody could
  ;; answer it meanwhile
  (let ((questions tuatara.defaults::**questions-from-work**) (ready nil))
    (sb-ext:atomic-incf (car questions))
    (unwind-protect
         (fail (tuatara.defaults::wait-in-play (lambda () ready) "Reading" #'sleep) 'tuatara.runtime:refusal)
      (sb-ext:atomic-decf (car questions)))
    (false (tuatara.defaults::question-from-work-p))))

(define-test (rimu-operations list-read-as-it-is-waited-for)
  ;; the job of a list, there when asked whether it still reads, may be over a moment later
  (let ((asked 0))
    (sb-int:encapsulate 'tuatara.defaults::rimu-list-reading 'over
                        (lambda (inner &rest arguments)
                          (declare (ignore inner arguments))
                          (when (= 1 (incf asked)) (tuatara.defaults::make-rimu-job 0 "/" nil nil))))
    (unwind-protect (ops-session (user-homedir-pathname) (list (lambda ()
                                                                 (setf asked 0)
                                                                 (tuatara.defaults::rimu-await-lists))))
      (sb-int:unencapsulate 'tuatara.defaults::rimu-list-reading 'over))
    (true (>= asked 3) "~a" asked)))

(define-test (rimu-operations recorded-keys-wait-for-wiping)
  ;; g w is waited for as D is: the next key acts on the file below
  (with-lettered-files (dir)
    (let ((editor (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played "g w y e s RET D y")
                                                        (list (work-taken-in)))
                                            :width 200))))
      (is equal '("a" "d" "e" "f") (rimu-names-in dir) "~a" (session-message editor)))))

(define-test (rimu-operations recorded-keys-stop-where-the-file-is-gone)
  ;; the file the cursor was on goes by another program: a play stops when the list is read again, and deletes nothing
  ;; in its place
  (loop with playing = nil
        for keys in '("g r D y" "g r j D y")
        do (with-lettered-files (dir)
             (setf playing nil)
             (sb-int:encapsulate 'tuatara.defaults::rimu-read 'gone
                                 (lambda (inner &rest arguments)
                                   (when playing
                                     (uiop:delete-file-if-exists (merge-pathnames "b" dir)))
                                   (apply inner arguments)))
             (unwind-protect
                  (let ((said (session-message
                               (nth-value 1 (ops-session dir (append (list "g f b RET" (lambda () (setf playing t)))
                                                                     (keys-played keys))
                                                         :width 200)))))
                    (is equal '("a" "c" "d" "e" "f") (rimu-names-in dir) "~a: ~a" keys said)
                    (true (search "topped" said) "~a: ~a" keys said))
               (sb-int:unencapsulate 'tuatara.defaults::rimu-read 'gone)))))

(define-test (rimu-operations recorded-keys-stop-where-a-signed-file-is-gone)
  ;; : s, its file taken away by another program before the list is read again
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (progn
        (gpg-test-key)
        (with-lettered-files (dir)
          (let ((tuatara-user:*gpg-passphrase-from* :agent))
            (sb-int:encapsulate 'tuatara.defaults::rimu-read 'gone
                                (lambda (inner &rest arguments)
                                  (when (probe-file (merge-pathnames "b.sig" dir))
                                    (uiop:delete-file-if-exists (merge-pathnames "b" dir)))
                                  (apply inner arguments)))
            (unwind-protect
                 (let ((said (session-message
                              (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played ": s RET D y"))
                                                        :width 200)))))
                   (is equal '("a" "b.sig" "c" "d" "e" "f") (rimu-names-in dir) "~a" said)
                   (true (search "topped" said) "~a" said))
              (sb-int:unencapsulate 'tuatara.defaults::rimu-read 'gone)))))))

(define-test (rimu-operations recorded-keys-after-encrypting-and-wiping)
  ;; : e and yes to wiping: once the file is wiped the next key acts on what took its place; a file not wiped, as it was
  ;; written to while it was encrypted or the passphrase asked again was another, stops the play
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (progn
        (gpg-test-key)
        (loop for (keys changed left)
                in '((": e C-n C-n RET RET y e s RET D y" nil ("a" "c" "d" "e" "f"))
                     (": e C-n C-n RET RET y e s RET D y" t ("a" "b" "b.gpg" "c" "d" "e" "f"))
                     (": e C-n RET RET p w RET p w RET y e s RET n o RET D y" nil
                      ("a" "b" "b.gpg" "c" "d" "e" "f")))
              do (with-lettered-files (dir)
                   (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
                     (sb-int:encapsulate 'tuatara.defaults::wipe-original 'changed
                                         (lambda (inner path target encryption read &rest more)
                                           (apply inner path target encryption (and (not changed) read) more)))
                     (unwind-protect
                          (let ((said (session-message
                                       (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played keys)
                                                                             (list (work-taken-in)))
                                                                 :width 200)))))
                            (is equal left (remove "b.gpg~" (rimu-names-in dir) :test #'string=) "~a: ~a" keys said))
                       (sb-int:unencapsulate 'tuatara.defaults::wipe-original 'changed))))))))

(define-test (rimu-operations cursor-where-a-file-was-encrypted-and-wiped)
  ;; by hand, whether the list is read between the encrypting and the wiping or only after both: the cursor is on the
  ;; file encrypted, where it took the place of the one gone
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (progn
        (gpg-test-key)
        (loop for (slow seconds) in '((tuatara.defaults::rimu-read 0.3) (tuatara.io:wipe-file 1))
              do (with-lettered-files (dir)
                   (rimu-forget)
                   (let ((tuatara-user:*gpg-passphrase-from* :minibuffer) (tuatara-user:*rimu-preview* nil)
                         (tuatara.defaults::*modal-editing* nil) (at nil) (began nil))
                     (sb-int:encapsulate slow 'slow
                                         (lambda (inner &rest arguments)
                                           (when began (sleep seconds))
                                           (apply inner arguments)))
                     (unwind-protect
                          (auto-save-session
                           (list (format nil "C-x d C-a C-k ~a C-j g f b RET : e" (rimu-typed (namestring dir)))
                                 (list :until (lambda ()
                                                (notany #'tuatara.defaults::gpg-job-p tuatara.runtime:*jobs*)))
                                 "C-n C-n RET RET" (list :wait 0.3) (lambda () (setf began t)) "y e s RET"
                                 (list :until (lambda () (not (probe-file (merge-pathnames "b" dir)))))
                                 (work-taken-in)
                                 (lambda ()
                                   (setf at (tuatara.defaults::rimu-file-at-point
                                             (session-buffer tuatara.command:*editor*)))))
                           :width 200)
                       (sb-int:unencapsulate slow 'slow))
                     (is equal "b.gpg" (and at (file-namestring at)) "~a" slow)))))))

(define-test (rimu-operations cursor-on-what-took-a-files-place)
  ;; a file gone while others came: the first of those that would stand after it, before the next one that stayed; none
  ;; when they stand before it, and by time a new one stands at the top
  (loop for (come sort at) in '((("bb") :name "bb") (("ab") :name "c") (("ab" "bb" "bc") :name "bb") (("bb") :time "c"))
        do (with-lettered-files (dir)
             (loop for name in '("f" "e" "d" "c" "b" "a") for i from 0
                   do (sb-posix:utime (merge-pathnames name dir) (+ 1000000 i) (+ 1000000 i)))
             (let ((there nil))
               (ops-session dir (list (if (eq sort :time) "s g f b RET" "g f b RET")
                                      (lambda ()
                                        (delete-file (merge-pathnames "b" dir))
                                        (dolist (name come) (put-file (merge-pathnames name dir) name)))
                                      "g r" (work-taken-in)
                                      (lambda ()
                                        (setf there (tuatara.defaults::rimu-file-at-point
                                                     (session-buffer tuatara.command:*editor*)))))
                            :width 200)
               (is equal at (and there (file-namestring there)) "~a ~a" come sort)))))

;; the cursor's line hidden together with many below it, as by a search filter: it goes to the nearest above still
;; shown, in time that grows with the entries, not with the hidden ones times those shown
(define-test (rimu-operations cursor-where-many-lines-are-hidden)
  (let ((buffer (tuatara.buffer:make-buffer "*hidden lines*")))
    (flet ((entries (letter count)
             (coerce (loop for i below count
                           for name = (format nil "~a~6,'0d" letter i)
                           collect (tuatara.io:make-listed name (tuatara.text:string-octets name) nil nil nil nil nil))
                     'simple-vector)))
      (unwind-protect
           (flet ((work (count)
                    (let* ((shown (entries "a" count))
                           (before (concatenate 'simple-vector shown (entries "b" count))))
                      (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-entries) shown
                            (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-first-line) 0)
                      (lambda () (tuatara.defaults::rimu-line-after buffer count before 0 nil)))))
             (is = 999 (funcall (work 1000)))
             (multiple-value-bind (in-step-p seconds) (time-in-step-p #'work 2000)
               (true in-step-p "~a" seconds)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rimu-operations recorded-keys-say-that-the-list-changed)
  ;; another program puts a file in the place of the one deleted: the play stops, and says where the cursor is
  (with-lettered-files (dir)
    (let ((playing nil))
      (sb-int:encapsulate 'tuatara.defaults::rimu-operate 'come
                          (lambda (inner &rest arguments)
                            (when playing (put-file (merge-pathnames "ba" dir) "new"))
                            (apply inner arguments)))
      (unwind-protect
           (let ((said (session-message
                        (nth-value 1 (ops-session dir (append (list "g f b RET" (lambda () (setf playing t)))
                                                              (keys-played "D y D y"))
                                                  :width 200)))))
             (is equal '("a" "ba" "c" "d" "e" "f") (rimu-names-in dir) "~a" said)
             (true (search "The cursor is on ba, not on c: the list changed meanwhile" said) "~a" said))
        (sb-int:unencapsulate 'tuatara.defaults::rimu-operate 'come)))))

(define-test (rimu-operations recorded-keys-wait-for-no-other-list)
  ;; the list of another directory, slow to be read, holds no play up; another list of the same directory does
  (with-lettered-files (dir)
    (let ((free nil) (aside (namestring (merge-pathnames "aside/" dir))) (began nil))
      (sb-int:encapsulate 'tuatara.defaults::rimu-read 'held
                          (lambda (inner directory &rest arguments)
                            (when (and began (equal (tuatara.io:native directory) aside))
                              (loop repeat 1000 until free do (sleep 0.01)))
                            (apply inner directory arguments)))
      (unwind-protect
           (let ((start nil) (took nil))
             (ops-session dir (append (list (format nil "g p ~a C-j" (rimu-typed aside))
                                            (format nil "C-u M-x r i m u RET C-a C-k ~a C-j g f b RET"
                                                    (rimu-typed (namestring dir)))
                                            (lambda ()
                                              (setf began t start (get-internal-real-time))
                                              (let ((other (tuatara.defaults::rimu-make-list aside :name "*other*")))
                                                (tuatara.defaults::rimu-update other :reread t :wait nil))))
                                      (keys-played "D y D y")
                                      (list (lambda ()
                                              (setf took (tuatara.runtime:seconds-since start) free t))))
                          :width 200)
             (is equal '("a" "d" "e" "f") (rimu-names-in dir))
             (true (< took 5) "~a" took))
        (setf free t)
        (sb-int:unencapsulate 'tuatara.defaults::rimu-read 'held))
      ;; below a directory worked on, though another file beside it was too
      (is equal '(t nil t t)
          (let* ((here (namestring dir))
                 (lists (mapcar (lambda (directory) (tuatara.defaults::rimu-make-list directory :name "*list*"))
                                (list here "/usr/" aside (concatenate 'string aside "below/"))))
                 (touched (tuatara.defaults::rimu-lists-touched
                           (list aside (concatenate 'string aside "x") (concatenate 'string here "a")))))
            (mapcar (lambda (list) (and (member list touched) t)) lists))))))

(define-test (rimu-operations recorded-keys-stop-in-the-trash)
  ;; what the list of the trash says of finding nothing to do stops the play before the next key
  (loop for (keys words) in '(("X" "The trash is empty") ("D" "No thing on this line")
                             ("x" "No things marked for deletion")
                              ("RET" "No thing on this line"))
        do (with-lettered-files (dir)
             (let ((said (session-message
                          (nth-value 1 (ops-session dir (append (list "g t" (work-taken-in))
                                                                (keys-played (list keys 5)))
                                                    :width 200)))))
               (true (search "topped" said) "~a: ~a" keys said)
               (true (search words said) "~a: ~a" keys said)))))

(define-test (rimu-operations recorded-keys-wait-for-gpg-in-rimu)
  ;; : s in a play is waited for, and the list then shows what it made: j goes to the signature, and D deletes that, as
  ;; when the keys were recorded, never the file that was below; work of gpg that fails stops the play
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (progn
        (gpg-test-key)
        (with-lettered-files (dir)
          ;; the test key has no passphrase: gpg-agent has nothing to ask
          (let* ((tuatara-user:*gpg-passphrase-from* :agent)
                 (editor (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played ": s RET j D y")
                                                              (list (work-taken-in)))
                                                  :width 200))))
            (is equal '("a" "b" "c" "d" "e" "f") (rimu-names-in dir) "~a" (session-message editor))
            (false (search "topped" (session-message editor)) "~a" (session-message editor))
            (true (probe-file (merge-pathnames "data/Trash/files/b.sig"
                                               (uiop:pathname-parent-directory-pathname dir))))))
        (with-lettered-files (dir)
          (let ((said (session-message
                       (nth-value 1 (ops-session dir (append (list "g f b RET") (keys-played ": d RET y e s RET D y")
                                                             (list (work-taken-in)))
                                                 :width 200)))))
            (true (search "topped" said) "~a" said)
            (is equal '("a" "b" "c" "d" "e" "f") (rimu-names-in dir)))))))
