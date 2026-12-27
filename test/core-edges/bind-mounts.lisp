;;;; test/core-edges/bind-mounts.lisp --- Directories shown in two places, deleted and written, in a process of its own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run by test/core-edges.lisp with sbcl --script in a mount namespace of
;;;; its own (unshare --mount): CASE OUT DIRECTORY, CASE not used. Directories
;;;; of DIRECTORY are mounted a second time in others with mount --bind, which
;;;; the drive's device number does not tell. Written to OUT is a property list:
;;;; for each thing tried, a list of the kind of error it ended in, NIL when it
;;;; ended well, and of whether the files it might have reached are as they were.

(load (merge-pathnames "../../tools/quicklisp.lisp" *load-truename*))
(push (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*)) asdf:*central-registry*)
(ql:quickload :tuatara/defaults :silent t)
(load (merge-pathnames "../../tools/fence.lisp" *load-truename*))
(tuatara.fence:fence-person-data nil)

(defvar *top* (fourth sb-ext:*posix-argv*)
  "The directory all of it is made in, ending in /.")

(defun place (name)
  "The path of NAME in *TOP*."
  (concatenate 'string *top* name))

(defun make-file (name)
  "Make the file NAME in *TOP*, with the directories it is in."
  (ensure-directories-exist (place name))
  (with-open-file (out (place name) :direction :output :if-exists :supersede) (write-string "as found" out)))

(defun as-found-p (&rest names)
  "True when each file of NAMES in *TOP* holds what MAKE-FILE put in it."
  (every (lambda (name)
           (equal "as found" (ignore-errors (uiop:read-file-string (place name)))))
         names))

(defun show-at (from to)
  "Mount the directory FROM of *TOP* at the directory TO too."
  (ensure-directories-exist (concatenate 'string (place to) "/"))
  (uiop:run-program (list "mount" "--bind" (place from) (place to))))

(defun tried (function &rest names)
  "Make the files NAMES anew, then call FUNCTION: a list of the kind of error it
ended in, or NIL, and of whether those files are as they were."
  (mapc #'make-file names)
  (list (handler-case (progn (funcall function) nil)
          (tuatara.io:writing-refused () :refused)
          (tuatara.io:file-system-error () :failed))
        (apply #'as-found-p names)))

(make-file "source/deep/a.txt")
(make-file "tree/own.txt")
(show-at "source" "tree/shown")
(make-file "case/evidence/sub/b.txt")
(make-file "work/own.txt")
(show-at "case/evidence" "work/shown")
(make-file "part/own.txt")
(show-at "case/evidence/sub" "part/shown")
(make-file "above/own.txt")
(show-at "case" "above/shown")
(make-file "other/c.txt")
(show-at "other" "twice")
(show-at "case/evidence" "twice")

(make-file "images/case1/d.txt")
(make-file "images/own.txt")
(show-at "images/case1" "display/evidence")
(make-file "under/e.txt")
(show-at "under" "over/b")
(make-file "cases/b/evidence/f.txt")
(show-at "cases" "over")
(make-file "late/source/g.txt")
(make-file "late/tree/sub/own.txt")
(make-file "moved/own.txt")
(show-at "source" "moved/shown")
(ensure-directories-exist (place "away/"))
(uiop:run-program (list "mount" "-t" "tmpfs" "none" (place "away")))

(make-file "read/x/evidence/sub/i.txt")
(make-file "read/x/j.txt")
(show-at "read/x" "seen/x")
(show-at "read/x/evidence/sub" "seen/sub")

(make-file "file/own.txt")
(make-file "file/shown.txt")
(uiop:run-program (list "mount" "--bind" (place "source/deep/a.txt") (place "file/shown.txt")))
(make-file "swap/tree/sub/own.txt")
(make-file "swap/other/h.txt")

(defun delete-changed-late (tree change)
  "Delete the directory TREE of *TOP*, CHANGE called just as sub/ in it is opened."
  (sb-int:encapsulate 'tuatara.io::open-directory-entry 'late
                      (lambda (function dirfd name path)
                        (when (uiop:string-suffix-p path "/tree/sub") (funcall change))
                        (funcall function dirfd name path)))
  (unwind-protect (tuatara.io:delete-tree (place tree))
    (sb-int:unencapsulate 'tuatara.io::open-directory-entry 'late)))

(defun swap-directories ()
  "Put swap/other of *TOP* where swap/tree/sub was."
  (rename-file (place "swap/tree/sub/") (place "swap/before/"))
  (rename-file (place "swap/other/") (place "swap/tree/sub/")))

(defun written-at (name)
  "Write the file NAME of *TOP* anew."
  (lambda () (tuatara.io:write-text-file (tuatara.text:string->rope "changed") (place name))))

(let ((results
        (append
         (list :shown-in-tree (tried (lambda () (tuatara.io:delete-tree (place "tree"))) "source/deep/a.txt")
               :shown-itself (tried (lambda () (tuatara.io:delete-tree (place "tree/shown"))) "source/deep/a.txt")
               :mounted-late (tried (lambda ()
                                      (delete-changed-late "late/tree"
                                                           (lambda () (show-at "late/source" "late/tree/sub"))))
                                    "late/source/g.txt")
               :put-there-late (list (first (tried (lambda () (delete-changed-late "swap/tree" #'swap-directories))))
                                     (as-found-p "swap/tree/sub/h.txt"))
               :file-moved-to-another-drive
               (append (tried (lambda () (tuatara.io:move-path (place "file") (place "away/file")))
                              "source/deep/a.txt" "file/own.txt")
                       (list (and (probe-file (place "away/file/")) t)))
               :moved-to-another-drive
               (append (tried (lambda () (tuatara.io:move-path (place "moved") (place "away/moved")))
                              "source/deep/a.txt" "moved/own.txt")
                       (list (and (probe-file (place "away/moved/")) t))))
         (progn
           (setf tuatara-user:*evidence-directories* (list (place "case/evidence/") (place "display/evidence/")
                                                          (place "cases/b/evidence/")))
           ;; the write first, as a delete that goes wrong takes the directory it writes in
           (list :last-of-two-mounts
                 (tried (lambda ()
                          (tuatara.io:write-text-file (tuatara.text:string->rope "changed") (place "twice/sub/b.txt")))
                        "case/evidence/sub/b.txt")
                 :hidden-by-a-later-mount
                 (tried (lambda ()
                          (tuatara.io:write-text-file (tuatara.text:string->rope "changed")
                                                      (place "over/b/evidence/f.txt")))
                        "cases/b/evidence/f.txt")
                 :source-of-evidence-in-tree
                 (tried (lambda () (tuatara.io:delete-tree (place "images")))
                        "images/case1/d.txt" "images/own.txt")
                 :evidence-in-tree
                 (tried (lambda () (tuatara.io:delete-tree (place "work"))) "case/evidence/sub/b.txt" "work/own.txt")
                 :part-of-evidence-in-tree
                 (tried (lambda () (tuatara.io:delete-tree (place "part"))) "case/evidence/sub/b.txt" "part/own.txt")
                 :above-evidence-in-tree
                 (tried (lambda () (tuatara.io:delete-tree (place "above"))) "case/evidence/sub/b.txt" "above/own.txt")))
         (progn
           (setf tuatara-user:*evidence-directories* (list (list :name "evidence" :within (place "read/"))))
           (list :pattern-in-tree
                 (tried (lambda () (tuatara.io:delete-tree (place "seen"))) "read/x/evidence/sub/i.txt")
                 :marked-by-a-pattern (tried (written-at "seen/x/evidence/sub/i.txt") "read/x/evidence/sub/i.txt")
                 :inside-what-a-pattern-marks (tried (written-at "seen/sub/i.txt") "read/x/evidence/sub/i.txt")
                 :no-evidence-beside-it (list (first (tried (written-at "seen/x/j.txt") "read/x/j.txt")) t))))))
  (with-open-file (out (third sb-ext:*posix-argv*) :direction :output)
    (with-standard-io-syntax (print results out))))
