;;;; test/kept-places.lisp --- Places nothing is written in, asked of one look at the disk.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test kept-places
  :description "Marked directories told for each operation: links, mounts, second names, trees and far drives.")

(defun kept-by (path &rest keys)
  "What keeps PATH from being written, a keyword (PLACE-MARK-KIND), or NIL."
  (let ((mark (apply #'tuatara.defaults::place-mark-of path keys)))
    (and mark (tuatara.defaults::place-mark-kind mark))))

(defun tree-kept-by (directory)
  "What keeps DIRECTORY from being deleted as a whole, a keyword, or NIL."
  (let ((mark (tuatara.defaults::tree-mark-of directory)))
    (and mark (tuatara.defaults::place-mark-kind mark))))

(defun refused-before-p (path)
  "True when nothing may be written at PATH by the check the editor writes by."
  (and (tuatara.io:writing-refusal path) t))

(define-test (kept-places without-a-setting-nothing-is-asked)
  (with-invented-places (place '() "a/x")
    (sb-int:encapsulate 'tuatara.defaults::take-places-look 'none
                        (lambda (function kept) (declare (ignore function kept)) (error "Looked at the disk.")))
    (unwind-protect (progn (false (kept-by (place "a/x"))) (false (tree-kept-by (place "a/"))))
      (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'none))))

(define-test (kept-places paths-and-stars-read-alone)
  ;; a plain path, * and other capitals, with the check used so far beside it; ? and a class too
  (with-invented-places (place (list (place "plain/") (place "cases/*/Evidence/") (place "years/20[0-9]?/"))
                         "plain/a" "cases/1/evidence/sub/a" "cases/1/work/a" "years/2026/a" "years/old/a" "other/a")
    (dolist (name '("plain/a" "plain/new" "plain" "cases/1/evidence/sub/a" "cases/1/evidence" "cases/2/evidence/new"
                    "years/2026/a"))
      (is eq :marked (kept-by (place name)) "~a" name)
      (true (refused-before-p (place name)) "~a before" name))
    (dolist (name '("cases/1/work/a" "cases/1/new" "cases" "years/old/a" "other/a" "plainer"))
      (is eq nil (kept-by (place name)) "~a" name)
      (false (refused-before-p (place name)) "~a before" name))))

(define-test (kept-places links-followed-without-the-package)
  ;; written by its own path, what a link an entry matches leads to is kept; a link on the way and one at the end
  (with-invented-places (place (list (place "cases/*/evidence/"))
                         "cases/" "drive/x/evidence/a" "drive/y/evidence/a" "drive/y/other" "far/z/b" "cases/3/"
                         ("cases/1" "drive/x") ("cases/3/evidence" "far/z"))
    (is eq :marked (kept-by (place "drive/x/evidence/a")))
    ;; one not there yet, named through the link
    (is eq :marked (kept-by (place "drive/x/EVIDENCE/new")))
    (is eq :marked (kept-by (place "far/z/b")))
    (is eq nil (kept-by (place "drive/y/evidence/a")))
    ;; a link made now is known at the next question
    (sb-posix:symlink (place "drive/y") (place "cases/2"))
    (is eq :marked (kept-by (place "drive/y/evidence/a")))
    (is eq nil (kept-by (place "drive/y/other")))))

(define-test (kept-places marked-once-stays-marked)
  ;; the link deleted, or pointed elsewhere, or the directory renamed by another program; until the setting changes
  (with-invented-places (place (list (place "cases/*/evidence/"))
                         "cases/" "drive/x/evidence/a" "drive/y/evidence/a" "drive/z/evidence/a"
                         ("cases/1" "drive/x") ("cases/2" "drive/y") ("cases/3" "drive/z"))
    (is eq :marked (kept-by (place "drive/x/evidence/a")))
    (sb-posix:unlink (place "cases/1"))
    (sb-posix:unlink (place "cases/2"))
    (sb-posix:symlink (place "drive/z") (place "cases/2"))
    (rename-file (place "drive/z/evidence/") (place "drive/z/renamed/"))
    (dolist (name '("drive/x/evidence/a" "drive/y/evidence/a" "drive/z/renamed/a"))
      (is eq :marked (kept-by (place name)) "~a" name))
    (setf tuatara-user:*evidence-directories* (list (place "elsewhere/")))
    (is eq nil (kept-by (place "drive/x/evidence/a")))))

(define-test (kept-places number-used-again-is-not-the-directory-gone)
  ;; the inode of a marked directory deleted by another program, given to a new directory
  (with-invented-places (place (list (place "ev/")) "ev/")
    (is eq :marked (kept-by (place "ev/x")))
    ;; past a tick of the clock directories are born by
    (sleep 1/20)
    (put-file (ensure-directories-exist (place "later/a")) "x")
    (let* ((kept (tuatara.defaults::kept-places-now)) (inodes (tuatara.defaults::kept-places-inodes kept))
           (mark (first (alexandria:hash-table-values inodes)))
           (stamp (tuatara.io:path-stamp (place "later/"))))
      (setf (gethash (tuatara.defaults::stamp-key stamp) inodes) mark)
      (if (tuatara.defaults::place-mark-birth mark)
          (is eq nil (kept-by (place "later/a")))
          (skip "no birth times on this drive" (true t))))))

(define-test (kept-places link-out-of-evidence-marks-nothing)
  ;; what a link inside evidence leads to is no evidence, nor is the link read; written through the link it is refused
  (with-invented-places (place (list (place "ev/") (place "ev/*/deep/"))
                         "ev/" "out/deep/a" ("ev/link" "out"))
    (let ((before (progn (sb-ext:run-program "touch" (list "-h" "-a" "-d" "2001-01-01" (place "ev/link")) :search t)
                         (tuatara.io::statx-fields tuatara.io::+at-fdcwd+ (place "ev/link")
                                                   tuatara.io::+at-symlink-nofollow+))))
      (is eq nil (kept-by (place "out/deep/a")))
      (is eq :marked (kept-by (place "ev/link/deep/a")))
      (is eq :marked (kept-by (place "ev/link") :follow nil))
      (is eq nil (tree-kept-by (place "out/")))
      ;; read, its time of access would be of today
      (is equalp before (tuatara.io::statx-fields tuatara.io::+at-fdcwd+ (place "ev/link")
                                                  tuatara.io::+at-symlink-nofollow+)))))

(define-test (kept-places taken-away-by-the-directory-held-open)
  ;; what is done to an entry of an open directory is done to a link there, not to where it leads; and names written
  ;; past a link are asked of as written too
  (with-invented-places (place (list (place "ev/") (place "cases/*/evidence/"))
                         "ev/a" "work/" "cases/" "real/x/" ("work/link" "ev/a") ("cases/1" "real/x"))
    (let ((fd (sb-posix:open (place "work/") sb-posix:o-rdonly)))
      (unwind-protect (progn (is eq nil (kept-by (place "work/link") :dirfd fd))
                             (is eq nil (kept-by (place "work/link") :follow nil))
                             (is eq :marked (kept-by (place "work/link"))))
        (sb-posix:close fd)))
    (is eq :marked (kept-by (place "cases/1/evidence/new")))
    (is eq :marked (kept-by (place "real/x/evidence/new")) "not made yet, by its own path")))

(define-test (kept-places told-by-the-directory-held-open)
  ;; the directory swapped for another after it was opened: where the descriptor is decides
  (with-invented-places (place (list (place "ev/")) "ev/sub/a" "work/a")
    (flet ((held (name) (sb-posix:open (place name) sb-posix:o-rdonly)))
      (let ((ev (held "ev/sub/")) (work (held "work/")))
        (unwind-protect
             (progn (is eq :marked (kept-by (place "work/a") :dirfd ev))
                    (is eq nil (kept-by (place "work/a") :dirfd work))
                    (rename-file (place "work/") (place "before/"))
                    (sb-posix:symlink (place "ev/sub") (place "work"))
                    ;; by the name it is in evidence now, and that alone refuses
                    (is eq :marked (kept-by (place "work/a") :dirfd work))
                    (is eq :marked (kept-by (place "work/a"))))
          (sb-posix:close ev) (sb-posix:close work))))))

(define-test (kept-places second-names)
  ;; every change through another name of a file in evidence, that name wherever it is; the check used so far let
  ;; a save there make a file of its own
  (with-invented-places (place (list (place "cases/*/evidence/")) "cases/1/evidence/sub/a" "work/own" "tree/deep/own")
    (sb-posix:link (place "cases/1/evidence/sub/a") (place "work/second"))
    (sb-posix:link (place "work/own") (place "work/twice"))
    (is eq :second-name (kept-by (place "work/second")))
    (is eq :second-name (kept-by (place "work/second") :follow nil))
    (is eq nil (kept-by (place "work/twice")))
    (is eq nil (tree-kept-by (place "tree/")))
    (sb-posix:link (place "cases/1/evidence/sub/a") (place "tree/deep/second"))
    (is eq :second-name (tree-kept-by (place "tree/")))
    ;; by an open file
    (let ((fd (sb-posix:open (place "work/second") sb-posix:o-rdonly)))
      (unwind-protect (is eq :second-name (kept-by (place "work/second") :fd fd))
        (sb-posix:close fd)))
    ;; not all gone through: refused, and only what has several names
    (let ((tuatara.defaults::*kept-names-directories* 1))
      (is eq :second-name (kept-by (place "work/twice")))
      (is eq nil (kept-by (place "tree/deep/own"))))))

(define-test (kept-places trees)
  ;; a tree with a marked directory in it, by its own path or as what a link leads to, now or once
  (with-invented-places (place (list (place "cases/*/evidence/"))
                         "cases/1/evidence/a" "cases/" "data/t/ev/evidence/a" "data/free/a" "data/u/v/evidence/a"
                         ("cases/2" "data/t/ev") ("cases/3" "data/u/v"))
    (dolist (name '("cases/" "cases/1/" "cases/1/evidence/" "data/" "data/t/"))
      (is eq :marked (tree-kept-by (place name)) "~a" name))
    (is eq nil (tree-kept-by (place "data/free/")))
    (is eq nil (tuatara.defaults::tree-refusal (place "data/free/")))
    ;; the directory found in it is named, not the tree
    (true (search "data/t/ev/evidence/ is an evidence directory" (tuatara.defaults::tree-refusal (place "data/t/"))))
    (sb-posix:unlink (place "cases/3"))
    (rename-file (place "data/u/v/evidence/") (place "data/u/v/other/"))
    (is eq :marked (tree-kept-by (place "data/u/")))
    ;; a tree too large to go through
    (let ((tuatara.defaults::*kept-tree-directories* 0))
      (is eq :failed (tree-kept-by (place "data/free/")))
      (true (search "*kept-tree-directories*" (tuatara.defaults::tree-refusal (place "data/free/")))))))

(define-test (kept-places setting-changed-while-a-tree-is-gone-through)
  ;; what the setting says once the look is over is asked
  (with-invented-places (place (list (place "elsewhere/")) "tree/a/b/x")
    (let ((changed nil))
      (sb-int:encapsulate 'tuatara.defaults::walk-directory 'change
                          (lambda (function &rest arguments)
                            (unless changed
                              (setf changed t
                                    tuatara-user:*evidence-directories* (list (place "tree/a/b/"))))
                            (apply function arguments)))
      (unwind-protect (is eq :marked (tree-kept-by (place "tree/")))
        (sb-int:unencapsulate 'tuatara.defaults::walk-directory 'change))
      (true changed))))

(define-test (kept-places what-cannot-be-looked-at-is-refused)
  ;; no more files to open, no table of the mounts, a directory that cannot be listed
  (with-invented-places (place (list (place "cases/*/evidence/")) "cases/1/evidence/a" "work/a" "cases/2/work/a")
    (sb-int:encapsulate 'tuatara.io:directory-names 'none-left
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (values nil "Too many open files" sb-posix:emfile)))
    (unwind-protect (is eq :failed (kept-by (place "work/a")))
      (sb-int:unencapsulate 'tuatara.io:directory-names 'none-left))
    (let ((before tuatara.defaults::*mounts-info-file*))
      (setf tuatara.defaults::*mounts-info-file* (place "none"))
      (unwind-protect (is eq :failed (kept-by (place "work/a")))
        (setf tuatara.defaults::*mounts-info-file* before)))
    (is eq nil (kept-by (place "work/a")))
    (unless (zerop (sb-posix:geteuid))
      (sb-posix:chmod (place "cases/2") #o300)
      (unwind-protect
           (progn (is eq :unlisted (kept-by (place "cases/2/work/a")) "in it")
                  (is eq :marked (kept-by (place "cases/1/evidence/a")) "beside it, in evidence")
                  (is eq nil (kept-by (place "work/a")) "elsewhere")
                  (is eq :unlisted (tree-kept-by (place "cases/2/"))))
        (sb-posix:chmod (place "cases/2") #o700)))))

(define-test (kept-places entry-nothing-can-read)
  ;; everything but Tuatara's own is held, in words that say to mend it
  (with-invented-places (place '() "work/a")
    (let ((own (concatenate 'string (first (tuatara.io:standard-own-directories)) "kept-test/x")))
      (dolist (entry (list "relative/" 7))
        (setf tuatara-user:*evidence-directories* (list entry))
        (is eq :unread (kept-by (place "work/a")) "~s" entry)
        (true (search "mended" (tuatara.defaults::place-refusal (place "work/a"))))
        (is eq nil (kept-by own) "~s" entry)))))

(define-test (kept-places patterns-marked)
  ;; below the front, where the front really is too, and what a link the pattern matches leads to once met; the front
  ;; itself, reached by a link, is not marked
  (with-invented-places (place '() "real/1/seized/a" "real/1/work/a" "real/2/" "drive/a" "plain/a" "far/x/work/a"
                               ("cases" "real") ("real/2/seized" "drive") ("way" "far"))
    (setf tuatara-user:*evidence-directories* (list (list :name "seized" :within (place "cases/")) (place "plain/")
                                                    (list :name "seized" :within (place "way/x/"))))
    (is eq :marked (kept-by (place "cases/1/seized/a")))
    (is eq :marked (kept-by (place "real/1/seized/a")) "where the front really is")
    (is eq nil (kept-by (place "real/1/work/a")))
    (is eq :marked (kept-by (place "plain/a")))
    (is eq nil (kept-by (place "drive/a")) "a link not met yet")
    (is eq :marked (kept-by (place "cases/2/seized/a")))
    (is eq :marked (kept-by (place "drive/a")) "met")
    (is eq :marked (tree-kept-by (place "real/1/")))
    (is eq nil (kept-by (place "way/x/work/a")))
    (is eq nil (kept-by (place "far/x/work/a")))))

(define-test (kept-places own-places-by-where-they-really-are)
  ;; a state directory that leads elsewhere, or that a setting names, is no exemption
  (with-invented-places (place '() "elsewhere/" "work/")
    (setf tuatara-user:*evidence-directories* (list 7))
    (let ((state (concatenate 'string (first (tuatara.io:standard-own-directories)) "kept-link")))
      (ensure-directories-exist (first (tuatara.io:standard-own-directories)))
      (sb-posix:symlink (place "elsewhere") state)
      (unwind-protect (is eq :unread (kept-by (concatenate 'string state "/x")))
        (sb-posix:unlink state)))
    (let ((tuatara-user:*state-directory* (place "work/")))
      (is eq :unread (kept-by (place "work/x"))))))

(define-test (kept-places far-drive-that-does-not-answer)
  ;; with nobody to ask a write elsewhere is refused, naming the entry, and the drive is never looked at;
  ;; the copy of changes not saved and Tuatara's own files are written; what only shows it shows it writable
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/" "back/a" "work/a"
                                                                ("far/2" "back"))
    (with-far-drive ((place "far/") nil looked)
      (is eq :unknown (kept-by (place "work/a")))
      (true (search "far/*/evidence/" (tuatara.defaults::place-refusal (place "work/a"))))
      (is eq nil (kept-by (place "work/a") :wait :known))
      (is eq nil (kept-by (place "work/a") :wait nil))
      (is eq nil (kept-by (concatenate 'string (first (tuatara.io:standard-own-directories)) "kept-test/x")))
      (is eq :unknown (kept-by (place "work/a")) "asked again, still not known")
      (is equal '() (car looked)))))

(define-test (kept-places far-drive-asked-of-once)
  ;; a yes holds for the entry and the session, also for a write with nobody to ask; a no refuses that one write
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/" "work/a" "work/b")
    (with-far-drive ((place "far/") nil looked)
      (let ((asked 0) (answer nil))
        (flet ((question (function &rest arguments)
                 (declare (ignore function arguments))
                 (incf asked)
                 answer))
          (sb-int:encapsulate 'tuatara.defaults::question-possible-p 'here
                              (lambda (function) (declare (ignore function)) t))
          (sb-int:encapsulate 'tuatara.defaults::written-by-silent-drive-p 'answer #'question)
          (unwind-protect
               (progn (is eq :unknown (kept-by (place "work/a")))
                      (is eq :unknown (kept-by (place "work/a")))
                      (is eql 2 asked)
                      (setf answer t)
                      (is eq nil (kept-by (place "work/a")))
                      (is eq nil (kept-by (place "work/b")))
                      (is eql 3 asked))
            (sb-int:unencapsulate 'tuatara.defaults::written-by-silent-drive-p 'answer)
            (sb-int:unencapsulate 'tuatara.defaults::question-possible-p 'here)))
        (is eq nil (kept-by (place "work/b")) "nobody to ask, answered before")
        (is equal '() (car looked))))))

(define-test (kept-places asked-before-a-job-is-given-writing)
  ;; a save and a deletion, their writing done by a job: the question comes on the editor's thread before the job
  ;; begins; a no starts none, and after a yes the job asks nothing; with no far drive mounted no look is taken for it
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/" "work/a" "work/b")
    (let ((editor sb-thread:*current-thread*) (asked '()) (answer nil))
      (with-functions-replaced ((tuatara.defaults::question-possible-p
                                 (lambda () (eq editor sb-thread:*current-thread*)))
                                (tuatara.defaults::written-by-silent-drive-p
                                 (lambda (entry drive written)
                                   (declare (ignore entry drive))
                                   (push (list (eq editor sb-thread:*current-thread*) written) asked)
                                   answer)))
        (with-far-drive ((place "far/") nil looked)
          (let ((buffer (tuatara.io:visit-file (place "work/a"))))
            (unwind-protect
                 (progn
                   (tuatara.buffer:buffer-insert buffer 0 "more ")
                   (fail (tuatara.io:start-save buffer) 'tuatara.io:writing-refused)
                   (false (tuatara.io:save-of buffer))
                   (fail (tuatara.defaults::rimu-start-operation :delete (list (list (place "work/b"))) buffer)
                         'tuatara.io:writing-refused)
                   (true (probe-file (place "work/b")))
                   (is equal (list (list t (place "work/b")) (list t (place "work/a"))) asked)
                   (setf answer t)
                   (tuatara.io:await-save (tuatara.io:start-save buffer))
                   (is string= "more as found" (file-text (place "work/a")))
                   (is eql 3 (length asked))
                   (true (every #'first asked)))
              (tuatara.buffer:kill-buffer buffer))))
        (setf answer nil asked '())
        (with-functions-replaced ((tuatara.defaults::take-places-look
                                   (lambda (kept) (declare (ignore kept)) (error "Looked."))))
          (false (tuatara.io:host-ask-before-writing tuatara.runtime:*host* (place "work/a"))))))))

(define-test (kept-places held-place-told-before-a-link-is-read)
  ;; what a pattern marks, or while an entry cannot be read: refused by its name, no link on the way read
  (with-invented-places (place '() "cases/x/real/a" ("cases/x/link" "cases/x/real"))
    (dolist (entry (list (list :name "x" :within (place "cases/")) (place "cases/**/x/") 7))
      (setf tuatara-user:*evidence-directories* (list entry))
      (put-link-access-time-back (place "cases/x/link"))
      (true (tuatara.defaults::place-refusal (place "cases/x/link/a")) "~s" entry)
      (is = 946684800 (link-access-time (place "cases/x/link")) "~s" entry))))

(define-test (kept-places far-drive-that-answers)
  ;; it is followed: a link there back to this machine is told, and nothing is asked
  (with-invented-places (place (list (place "far/*/evidence/"))
                         "far/1/evidence/a" "back/evidence/a" "work/a" ("far/2" "back"))
    (with-far-drive ((place "far/") t looked)
      (is eq :marked (kept-by (place "back/evidence/a")))
      (is eq nil (kept-by (place "work/a")))
      (is eq :marked (kept-by (place "far/1/evidence/a"))))))

(defun change-by (path)
  "Write CHANGED in the file at PATH as a save does: :WRITTEN, or :REFUSED."
  (handler-case (progn (tuatara.io:write-text-file (tuatara.text:string->rope "CHANGED") path) :written)
    (tuatara.io:writing-refused () :refused)))

(define-test (kept-places each-drive-of-an-entry-followed)
  ;; one drive of an entry that answers does not stand for the other, which may lead here
  (with-invented-places (place (list (place "mnt/*/case/*/")) "mnt/a/case/1/x" "mnt/b/case/1/x" "back/f" "work/f"
                                                              ("mnt/a/case/2" "back"))
    (with-far-drives ((list (list (place "mnt/a/")) (list (place "mnt/b/")))
                      (lambda (path) (not (tuatara.io:path-within-p path (place "mnt/a/")))))
      (is eq :unknown (kept-by (place "work/f")))
      (is eq :refused (change-by (place "back/f")))
      (is string= "as found" (file-text (place "back/f"))))))

(define-test (kept-places drive-cut-off-is-not-followed)
  ;; a drive giving errors was not seen, nor is another one mounted at its place: what is there is told once it is
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/x" "back/evidence/f" "work/f"
                                                                ("far/2" "back"))
    (dolist (under '("far/" "far/2"))
      (setf tuatara-user:*evidence-directories* (list (place "far/*/evidence/")))
      (let ((cut-off t))
        (with-far-drives ((list (list (place "far/"))) (constantly t)
                          :fails (lambda (path) (and cut-off (tuatara.io:path-within-p path (place under)))))
          (is eq :unknown (kept-by (place "work/f")) "~a" under)
          (is eq :unknown (kept-by (place "back/evidence/f")) "~a" under)
          (setf cut-off nil (tuatara.defaults::kept-places-silent (tuatara.defaults::kept-places-now)) '())
          (is eq :refused (change-by (place "back/evidence/f")) "~a" under)
          (is eq nil (kept-by (place "work/f")) "~a" under))))
    (setf tuatara-user:*evidence-directories* (list (place "far/*/evidence/")))
    (sb-posix:unlink (place "far/2"))
    (with-far-drives ((list (list (place "far/") "0:900")) (constantly t)) (is eq nil (kept-by (place "work/f"))))
    (sb-posix:symlink (place "back") (place "far/2"))
    (with-far-drives ((list (list (place "far/") "0:955")) (constantly t))
      (is eq :refused (change-by (place "back/evidence/f"))))))

(define-test (kept-places yes-holds-while-the-drive-is-silent)
  ;; asked for each drive of an entry; once one answers again it is followed, though written by before
  (with-invented-places (place (list (place "mnt/*/case/*/")) "mnt/a/case/1/x" "mnt/b/case/1/x" "back/f" "work/f"
                                                              ("mnt/a/case/2" "back"))
    (let ((asked '()) (answers nil))
      (with-functions-replaced ((tuatara.defaults::question-possible-p (constantly t))
                                (tuatara.defaults::written-by-silent-drive-p
                                 (lambda (entry drive written) (declare (ignore entry written)) (push drive asked) t)))
        (with-far-drives ((list (list (place "mnt/a/")) (list (place "mnt/b/")))
                          (lambda (path) (declare (ignore path)) answers))
          (is eq nil (kept-by (place "work/f")))
          (is eq nil (kept-by (place "work/f")))
          (is eql 2 (length asked))
          (setf answers t (tuatara.defaults::kept-places-silent (tuatara.defaults::kept-places-now)) '())
          (is eq :refused (change-by (place "back/f"))))))))

(define-test (kept-places drive-followed-once-asks-nothing-when-silent)
  ;; what an entry marks was seen while its drive answered: silent after that, it stays marked, and nothing is asked
  ;; for a write elsewhere
  (with-invented-places (place (list (place "mnt/*/case/*/")) "mnt/a/case/1/x" "work/f" "back/f"
                                                              ("mnt/a/case/2" "back"))
    (let ((asked 0) (answers t))
      (with-functions-replaced ((tuatara.defaults::question-possible-p (constantly t))
                                (tuatara.defaults::written-by-silent-drive-p
                                 (lambda (&rest arguments) (declare (ignore arguments)) (incf asked) nil)))
        (with-far-drive ((place "mnt/a/") answers looked)
          (is eq nil (kept-by (place "work/f")))
          (setf answers nil)
          (is eq nil (kept-by (place "work/f")))
          (is eq :marked (kept-by (place "back/f")))
          (is eql 0 asked))))))

(define-test (kept-places second-name-of-a-directory-renamed-elsewhere)
  ;; the directory a mark was given is no longer at its path: which files have a name in it cannot be told
  (with-invented-places (place (list (place "cases/*/evidence/")) "cases/1/" "data/x/f" "work/one" "work/"
                                                                 ("cases/1/evidence" "data/x"))
    (sb-posix:link (place "data/x/f") (place "work/second"))
    (is eq :second-name (kept-by (place "work/second")))
    (sb-posix:unlink (place "cases/1/evidence"))
    (rename-file (place "data/x/") (place "data/y/"))
    (is eq :marked (kept-by (place "data/y/f")))
    (is eq :refused (change-by (place "work/second")))
    (is string= "as found" (file-text (place "data/y/f")))
    (is eq :written (change-by (place "work/one")))))

(defun entry-marks-p (entry path)
  "True when ENTRY of *EVIDENCE-DIRECTORIES*, a pattern, marks the directory PATH."
  (and (tuatara.defaults::pattern-marks-p (tuatara.defaults::read-kept-entry entry) path) t))

(define-test (kept-places globs-marked)
  (loop for (glob path marked) in '(("/cases/**/evidence" "/cases/evidence" t)
                                    ("/cases/**/evidence" "/cases/a/b/evidence" t)
                                    ("/cases/**/evidence" "/cases/a/Evidence" t) ("/cases/**/evidence" "/cases/a" nil)
                                    ("/cases/**/evidence" "/cases/a/evidence/sub" nil)
                                    ("/cases/**/evidence" "/other/evidence" nil) ("/c/**/x[12]/e" "/c/y/x2/e" t)
                                    ;; a name that holds what is special in a glob
                                    ("/c/**/[2024] ?/e" "/c/y/[2024] ?/e" t) ("/c/[a] */**/e" "/c/[a] b/x/e" t)
                                    ("/c/[a] */**/e" "/c/b/x/e" nil))
        do (is eq marked (entry-marks-p glob path) "~a of ~a" glob path)))

(define-test (kept-places names-marked)
  (loop for (entry path marked) in '(((:name "evidence") "/a/evidence" t) ((:name "evidence") "/a/EVIDENCE" t)
                                     ((:name "evidence") "/a/evidence2" nil)
                                     ((:name "evidence" :within "/cases") "/cases/1/evidence" t)
                                     ((:name "evidence" :within "/cases") "/Cases/1/evidence" t)
                                     ((:name "evidence" :within "/cases") "/cases2/evidence" nil))
        do (is eq marked (entry-marks-p entry path) "~s of ~a" entry path)))

(define-test (kept-places expressions-marked)
  (loop for (entry path marked)
          in `(((:regex "[0-9]{4}-[0-9]+") "/cases/2026-1" t) ((:regex "[0-9]{4}-[0-9]+") "/cases/x2026-1" nil)
               ((:regex "a|b") "/x/b" t) ((:regex "a|b") "/x/ab" nil)
               ((:regex "[0-9]+" :within "/cases" :then "evidence") "/cases/12/evidence" t)
               ((:regex "[0-9]+" :within "/cases" :then "evidence") "/cases/12" nil)
               ((:regex "[0-9]+" :within "/cases" :then "in/evidence/") "/cases/12/in/Evidence" t)
               ((:regex "[0-9]+" :within "/cases" :then "evidence") "/other/12/evidence" nil)
               ((:regex "[0-9]+" :then "evidence") "/evidence" nil)
               ;; . matches no line end, and a name may hold one
               ((:regex "case.*") ,(format nil "/x/case~%1") t) ((:regex "case.*") ,(format nil "/x/ca~%se1") nil))
        do (is eq marked (entry-marks-p entry path) "~s of ~a" entry path)))

(define-test (kept-places entries-refused)
  ;; what cannot be read is refused, so that nothing is written until it is mended
  (dolist (entry '((:name "") (:name "a/b") (:name 3) (:name "a" :regex "b") (:name "a" :then "b") (:regex "(")
                   (:regex "a)(?:b") (:regex 3) (:regex "a" :then "") (:regex "a" :then "/b") (:regex "a" :then "../b")
                   (:name "a" :within "relative") (:within "/cases") (:name) (:name "a" :wihtin "/cases")
                   (:name ".") (:name "..") (:name "evid*") (:name "evid?") (:regex "") (:regex "cases/.*/evidence")
                   (:regex "a" :then "evid*") (:name "other" :name "evidence") (:regex "([a-z]+-?)+[0-9]") (:date 2026)
                   "/a/../evidence/" "~/cases/**/../x/" (:name "a" :within "/cases/../x")))
    (fail (tuatara.defaults::read-kept-entry entry) 'tuatara:refusal "~s" entry)))

(define-test (kept-places nothing-written-in-what-a-pattern-names)
  ;; through the setting, where links lead too
  (dolist (entry-of (list (lambda (cases) (concatenate 'string cases "**/evidence/"))
                          (lambda (cases) (list :name "evidence" :within cases))
                          (lambda (cases) (list :regex "case-[0-9]+" :within cases :then "evidence"))))
    (with-invented-places (place '() "cases/case-1/evidence/a" "cases/case-1/notes" "drive/evidence/f" "work/a"
                                     ("cases/case-2" "drive"))
      (setf tuatara-user:*evidence-directories* (list (funcall entry-of (place "cases/"))))
      (is eq :refused (change-by (place "cases/case-1/evidence/a")))
      (is eq :written (change-by (place "cases/case-1/notes")))
      (is eq :written (change-by (place "work/a")))
      ;; a link is told of once a path goes by it, and what it led to stays evidence
      (is eq :refused (change-by (place "cases/case-2/evidence/f")))
      (is eq :refused (change-by (place "drive/evidence/f")))
      (sb-posix:link (place "cases/case-1/evidence/a") (place "work/second"))
      (is eq :refused (change-by (place "work/second")))
      (is string= "as found" (file-text (place "cases/case-1/evidence/a")))
      (is string= "as found" (file-text (place "drive/evidence/f"))))))

(define-test (kept-places question-looks-through-no-directories)
  ;; with an entry of ** over thousands of directories a question costs what it does with a plain entry: the
  ;; middle of nine of each, as other programs share the machine
  (with-invented-places (place '() "cases/")
    (dotimes (a 70) (dotimes (b 70) (ensure-directories-exist (place (format nil "cases/a~d/b~d/" a b)))))
    (flet ((time-with (entry)
             (setf tuatara-user:*evidence-directories* (list (place entry)))
             (nth 4 (sort (loop repeat 9
                                collect (let ((start (get-internal-real-time)))
                                          (false (tuatara:writing-refusal (place "elsewhere.txt")))
                                          (- (get-internal-real-time) start)))
                          #'<))))
      (let ((plain (time-with "ev/")))
        (true (< (time-with "cases/**/evidence/") (+ (* 2 plain) (* 5/1000 internal-time-units-per-second))))))))

(define-test (kept-places chain-of-links)
  ;; a path going by a link out of the tree to a directory with a link further: the evidence at the end is refused
  ;; where it really is, the rest of where they lead is not
  (with-invented-places (place '() "cases/x/" "out/a/" "out/real/evidence/f"
                                   ("cases/x/l" "out/a") ("out/a/hop" "out/real"))
    (setf tuatara-user:*evidence-directories* (list (list :name "evidence" :within (place "cases/"))))
    (is eq :refused (change-by (place "cases/x/l/hop/evidence/f")))
    (is eq :refused (change-by (place "out/real/evidence/f")))
    (is eq :written (change-by (place "out/real/free")))))

(defun second-name-told-p (place from)
  "Test that the file FROM, by PLACE, given the second name work/second, is not written by it."
  (sb-posix:link (funcall place from) (funcall place "work/second"))
  (is eq :refused (change-by (funcall place "work/second")) "~a" from)
  (is string= "as found" (file-text (sb-ext:parse-native-namestring (funcall place from)))))

(define-test (kept-places second-name-while-a-directory-is-not-listed)
  ;; which directories an entry matches cannot be told: a file of several names is not written, one of one name is
  (unless (zerop (sb-posix:geteuid))
    (with-invented-places (place (list (place "cases/*/evidence/")) "cases/1/evidence/a" "work/free")
      (sb-posix:chmod (place "cases") #o300)
      (unwind-protect (progn (second-name-told-p #'place "cases/1/evidence/a")
                             (is eq :written (change-by (place "work/free"))))
        (sb-posix:chmod (place "cases") #o700)))))

(define-test (kept-places second-names-of-directories-named-alike)
  ;; two directories whose names differ in capitals, or in how an accent is written: both are gone through
  (let ((composed (string (code-char #xE9))) (apart (format nil "e~c" (code-char #x301))))
    (loop for (one other) in (list '("Smith" "smith") '("smith" "Smith") (list composed apart) (list apart composed))
          do (with-invented-places (place '() "work/")
               (dolist (name (list one other))
                 (let ((file (place (format nil "cases/~a/evidence/a" name))))
                   (tuatara.io:ensure-directories file)
                   (put-file file "as found")))
               (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/")))
               (second-name-told-p #'place (format nil "cases/~a/evidence/a" one))))))

(define-test (kept-places names-holding-what-is-special-in-a-glob)
  ;; [ and ? stand for themselves too, in a path, in one with * or ** and after :within; and as in a glob as before
  (with-invented-places (place '() "work/")
    (dolist (name '("cases/[2024] Smith/evidence/a" "cases/2 Smith/evidence/a" "cases/other/evidence/a"))
      (tuatara.io:ensure-directories (place name))
      (put-file (sb-ext:parse-native-namestring (place name)) "as found"))
    (dolist (entry (list (place "cases/[2024] Smith/evidence/") (place "cases/[2024] */evidence/")
                         (place "cases/[2024] Smith/**/evidence/")
                         (list :name "evidence" :within (place "cases/[2024] Smith/"))))
      (setf tuatara-user:*evidence-directories* (list entry))
      (second-name-told-p #'place "cases/[2024] Smith/evidence/a")
      (sb-posix:unlink (place "work/second"))
      (is eq :marked (kept-by (place "cases/[2024] Smith/evidence/a")) "~s" entry)
      (is eq (if (stringp entry) :marked nil) (kept-by (place "cases/2 Smith/evidence/a")) "~s" entry)
      (is eq nil (kept-by (place "cases/other/evidence/a")) "~s" entry))))

(define-test (kept-places link-into-a-directory-not-listed)
  ;; a link from elsewhere into a directory whose names cannot be read: what is there may be evidence, and is held as
  ;; it is by its own path; beside the link, and where another link leads, is written
  (unless (zerop (sb-posix:geteuid))
    (with-invented-places (place (list (place "cases/*/evidence/")) "cases/1/other/a" "work/a" "free/a"
                                                                    ("work/in" "cases/1/other") ("work/out" "free"))
      (sb-posix:chmod (place "cases") #o300)
      (unwind-protect
           (progn (is eq :unlisted (kept-by (place "cases/1/other/a")))
                  (is eq :unlisted (kept-by (place "work/in/a")))
                  (is eq nil (kept-by (place "work/a")))
                  (is eq nil (kept-by (place "work/out/a"))))
        (sb-posix:chmod (place "cases") #o700)))))

(define-test (kept-places name-with-a-backslash)
  ;; as an archive packed on Windows leaves them: the directory of just that name, and links to a file in it
  (with-invented-places (place '() "work/" "cases/C:Users/evidence/a")
    (let ((file (place "cases/C:\\Users/evidence/a")))
      (tuatara.io:ensure-directories file)
      (put-file (sb-ext:parse-native-namestring file) "as found")
      (dolist (entry (list (place "cases/C:\\Users/evidence/") (place "cases/C:\\Users/*/")
                           (place "cases/C:\\Users/**/evidence/")
                           (list :name "evidence" :within (place "cases/C:\\Users/"))))
        (setf tuatara-user:*evidence-directories* (list entry))
        (is eq :marked (kept-by file) "~s" entry)
        (second-name-told-p #'place "cases/C:\\Users/evidence/a")
        (sb-posix:unlink (place "work/second"))))))

(define-test (kept-places expression-that-takes-too-long)
  ;; one that takes minutes over a long name it nearly matches: given up soon, the place held as one that cannot be
  ;; told and the reason said, on another machine too; other names are told as usual, self-check still says a line for
  ;; each entry
  (loop for (regex near match) in (list (list ".*-.*-.*-.*-.*x" #\- "a-b-c-d-x")
                                        (list (format nil "~{~a~}b" (loop repeat 40 collect "a?")) #\a "aab")
                                        (list (format nil "~{~a~}b" (loop repeat 40 collect "(a|aa)")) #\a
                                              (format nil "~ab" (make-string 40 :initial-element #\a))))
        do (with-invented-places (place '() "work/x" "ev/a")
             (setf tuatara-user:*evidence-directories* (list (list :regex regex :then "evidence") (place "ev/")))
             (let ((long (format nil "~a/evidence/a" (make-string 250 :initial-element near)))
                   (start (get-internal-real-time)))
               (is eq :failed (kept-by (place long)) "~a" regex)
               (is eq :failed (kept-by (place long)) "~a" regex)
               (is eq :failed (tuatara.defaults::place-mark-kind
                               (tuatara.defaults::evidence-mark (concatenate 'string "/ssh:kiwi:/x/" long))))
               (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)) "~a" regex)
               (true (search "takes too long" (tuatara.defaults::place-refusal (place long))))
               (is eq :marked (kept-by (place (format nil "~a/evidence/a" match))) "~a" regex)
               (is eq nil (kept-by (place "work/x")) "~a" regex)
               (with-functions-replaced ((tuatara.defaults::entry-directories-found
                                          (lambda (look entry)
                                            (declare (ignore look))
                                            (if (consp (tuatara.defaults::kept-entry-given entry))
                                                (error "takes too long")
                                                (values '() t)))))
                 (let ((lines (tuatara.defaults::evidence-self-check-lines)))
                   (is = 3 (length lines))
                   (true (search "cannot be told: takes too long" (second lines))))))))
  (true t))

(define-test (kept-places init-file-of-your-own-exempts-itself-alone)
  ;; an init file named as Tuatara is started, in a directory of yours: it is written while an entry cannot be read,
  ;; nothing else there is
  (with-invented-places (place (list 7) "init.lisp" "cases/1/evidence/a" "beside")
    (let ((tuatara.defaults::*config-file* (sb-ext:parse-native-namestring (place "init.lisp"))))
      (is eq nil (kept-by (place "init.lisp")))
      (is eq nil (kept-by (place ".init.lisp.tuatara-new")))
      (is eq :unread (kept-by (place "beside")))
      (is eq :unread (kept-by (place "cases/1/evidence/a"))))))

(define-test (kept-places led-back-past-a-link)
  ;; work/l/../ev/a is beside where the link leads: asked of there, by its text too, and no second name is made
  (with-invented-places (place (list (place "b/ev/")) "b/c/" "b/ev/a" "b/ev/..a" "b/ev/..d/a" "b/free/a" "a/x"
                                                               ("a/link" "b/c"))
    (is eq :marked (kept-by (place "a/link/../ev/a")))
    (is eq nil (kept-by (place "a/link/../free/a")))
    (fail (tuatara.io:make-hard-link (place "a/link/../ev/a") (place "a/second")) 'tuatara.io:writing-refused)
    (is = 1 (tuatara.io:stamp-nlink (tuatara.io:path-stamp (place "b/ev/a"))))
    ;; names that begin with .. are names
    (dolist (name '("..a" "..d/a"))
      (is eq :marked (kept-by (place (format nil "a/link/../ev/~a" name))) "~a" name)
      (fail (tuatara.io:make-hard-link (place (format nil "a/link/../ev/~a" name)) (place "a/second"))
          'tuatara.io:writing-refused "~a" name))))

(define-test (kept-places setting-emptied-while-it-is-asked)
  ;; another thread takes the setting away between one step and the next: an answer still, no error
  (with-invented-places (place (list (place "ev/")) "work/a")
    (let ((given tuatara-user:*evidence-directories*) (stop nil) (failed '()))
      (let ((threads (loop repeat 4 collect (sb-thread:make-thread
                                             (lambda ()
                                               (loop until stop
                                                     do (handler-case (tuatara.defaults::kept-places-now)
                                                          (error (e) (push e failed)))))))))
        (loop with end = (+ (get-internal-real-time) (* 2 internal-time-units-per-second))
              while (< (get-internal-real-time) end)
              do (setf tuatara-user:*evidence-directories* '()) (setf tuatara-user:*evidence-directories* given))
        (setf stop t)
        (mapc #'sb-thread:join-thread threads))
      (is equal '() failed))))

(define-test (kept-places second-names-on-far-drives)
  ;; one drive mounted at two places, evidence below the first; and one operation writing here, then there
  (with-invented-places (place (list (place "m1/ev/")) "m1/ev/f" "m1/ev/g" "m1/share/x" "m2/" "here/a"
                                                     "back/f" "far/1/" ("far/1/ev" "back"))
    (sb-posix:link (place "m1/ev/f") (place "m2/second"))
    (with-far-drives ((list (list (place "m1/") "0:900") (list (place "m2/") "0:900" "/share")) (constantly t))
      (is eq :refused (change-by (place "m2/second"))))
    ;; a link on a drive followed for this very write leads to the directory of the other name
    (setf tuatara-user:*evidence-directories* (list (place "far/*/ev/")))
    (sb-posix:link (place "back/f") (place "here/second"))
    (with-far-drives ((list (list (place "far/"))) (constantly t))
      (is eq :refused (change-by (place "here/second"))))
    (is string= "as found" (file-text (place "back/f")))
    (setf tuatara-user:*evidence-directories* (list (place "m1/ev/")))
    (sb-posix:link (place "here/a") (place "here/b"))
    (sb-posix:link (place "m1/ev/g") (place "m1/share/g"))
    (with-far-drives ((list (list (place "m1/"))) (constantly t))
      (tuatara.io:with-places-looked-at-once ()
        (is eq :written (change-by (place "here/a")))
        (is eq :refused (change-by (place "m1/share/g")))))
    (is string= "as found" (file-text (place "m1/ev/f")))
    (is string= "as found" (file-text (place "m1/ev/g")))))

(define-test (kept-places names-after-evidence-are-not-of-it)
  ;; a directory of evidence gone through before the names after it in the one it is in, whose files have other names
  (with-invented-places (place '() "cases/1/evidence/x" "cases/1/notes" "cases/1/a")
    (sb-posix:link (place "cases/1/notes") (place "cases/1/z"))
    (sb-posix:link (place "cases/1/a") (place "cases/1/b"))
    (sb-posix:link (place "cases/1/evidence/x") (place "cases/1/y"))
    (setf tuatara-user:*evidence-directories* (list (list :name "evidence" :within (place "cases/"))))
    (is eq nil (kept-by (place "cases/1/notes")))
    (is eq nil (kept-by (place "cases/1/a")))
    (is eq :second-name (kept-by (place "cases/1/y")))))

(define-test (kept-places second-names-looked-for-off-the-editor-s-thread)
  ;; the keys are read while evidence is gone through; what only shows whether a file may be written does not do it
  (with-invented-places (place (list (place "ev/")) "ev/a" "work/f")
    (sb-posix:link (place "work/f") (place "work/g"))
    (let ((on-its-thread '()) (shown nil))
      (sb-int:encapsulate 'tuatara.defaults::marked-names 'seen
                          (lambda (function &rest arguments)
                            (push (tuatara.command:on-editor-thread-p) on-its-thread)
                            (apply function arguments)))
      (unwind-protect
           (progn (auto-save-session
                   (list (list :until (lambda ()
                                        (setf shown (and (tuatara.io:writable-p (place "work/f") :wait nil)
                                                         (null on-its-thread)))
                                        (tuatara.io:write-text-file (tuatara.text:string->rope "CHANGED")
                                                                    (place "work/f"))
                                        t))))
                  (true shown)
                  (is string= "CHANGED" (file-text (place "work/f")))
                  (is equal '(nil) (remove-duplicates on-its-thread)))
        (sb-int:unencapsulate 'tuatara.defaults::marked-names 'seen)))))

(define-test (kept-places link-in-the-configuration-to-a-held-place)
  ;; the configuration directory is written while an entry is not read, but not what a link in it leads to
  (with-invented-places (place '() "cases/1/evidence/f")
    (let* ((directory (tuatara.defaults::config-path ""))
           (link (concatenate 'string directory "kept-places-link")))
      (setf tuatara-user:*evidence-directories* (list 7))
      (ensure-directories-exist link)
      (sb-posix:symlink (place "cases/1/evidence") link)
      (unwind-protect
           (progn (is eq :unread (kept-by (concatenate 'string link "/f")))
                  (fail (tuatara.io:replace-file (concatenate 'string link "/f") "CHANGED") 'tuatara.io:writing-refused)
                  (is string= "as found" (file-text (place "cases/1/evidence/f")))
                  (is eq nil (kept-by (concatenate 'string directory "init.lisp"))))
        (sb-posix:unlink link)))))

(define-test (kept-places save-by-a-link-in-evidence-refused)
  ;; a link in evidence leading out of it: a save there is refused before the link is read, whose access time stays;
  ;; one elsewhere is followed as before
  (with-invented-places (place (list (place "ev/")) "ev/x" "out/f" "out/g" ("ev/l" "out/f") ("work-link" "ev/l")
                                                    ("free-link" "out/g"))
    (dolist (link '("ev/l" "work-link"))
      (flet ((refused (what function)
               (put-link-access-time-back (place "ev/l"))
               (fail (funcall function (place link)) 'tuatara.io:writing-refused "~a by ~a" what link)
               (is = 946684800 (link-access-time (place "ev/l")) "~a by ~a" what link)))
        (refused "a save" (lambda (path) (tuatara.io:write-text-file (tuatara.text:string->rope "CHANGED") path)))
        (refused "a whole file" (lambda (path) (tuatara.io:replace-file path "CHANGED" :follow-links t)))
        (refused "a buffer's save"
                 (lambda (path)
                   (let ((buffer (tuatara.buffer:make-buffer "mine" :text "my text")))
                     (unwind-protect (tuatara.io:save-buffer-file buffer :path path :force t)
                       (tuatara.buffer:kill-buffer buffer)))))
        (refused "a code file" (lambda (path)
                                 (let ((file (tuatara.defaults::check-code-file
                                              (tuatara.defaults::make-code-file :path path :text "CHANGED"))))
                                   (when (eq :cannot (tuatara.defaults::code-file-state file))
                                     (error 'tuatara.io:writing-refused :operation "write" :path path
                                                                        :reason "said")))))))
    (is string= "as found" (file-text (place "out/f")))
    (is eq :written (change-by (place "free-link")))
    (is string= "CHANGED" (file-text (place "out/g")))))

(define-test (kept-places directories-made-where-the-system-goes)
  ;; link/.. is above where the link leads, not above the link
  (with-invented-places (place '() "st/ev/x" "st/deep/y" "work/" ("work/l" "st/deep"))
    (setf tuatara-user:*evidence-directories* (list (place "st/ev/")))
    (fail (tuatara.io:ensure-directories (place "work/l/../ev/new/sub/")) 'tuatara.io:writing-refused)
    (fail (tuatara.io:ensure-private-directory (place "work/l/../ev/new/sub/")) 'tuatara.io:writing-refused)
    (false (probe-file (place "st/ev/new/")))
    (tuatara.io:ensure-directories (place "work/l/../free/[a]/file"))
    (true (tuatara.io:path-stamp (place "st/free/[a]")))
    (false (tuatara.io:path-stamp (place "st/free/[a]/file")))
    (fail (tuatara.io:ensure-directories (place "st/deep/y/")) 'tuatara.io:file-system-error)))

(define-test (kept-places tree-holding-a-link-an-entry-matches)
  ;; moved or deleted with the directory it is in, the link would no longer mark what it leads to at the next start
  (with-invented-places (place (list (place "cases/*/evidence/")) "cases/1/n" "cases/2/n" "data/f" "old/"
                                                                 ("cases/1/evidence" "data") ("cases/2/other" "data"))
    (is eq :marked (tree-kept-by (place "cases/1/")))
    (fail (tuatara.io:move-path (place "cases/1") (place "old/1")) 'tuatara.io:writing-refused)
    (is eq nil (tree-kept-by (place "cases/2/")))))

(define-test (kept-places link-brought-in-by-the-operation-itself)
  ;; a directory moved in, and a link made, are seen by the next step of the same operation
  (with-invented-places (place (list (place "cases/*/evidence/")) "cases/3/" "new/x" "data/f" "other/f"
                                                                 ("new/evidence" "data"))
    (tuatara.io:with-places-looked-at-once ()
      (is eq nil (kept-by (place "data/f")))
      (tuatara.io:move-path (place "new") (place "cases/new"))
      (is eq :refused (change-by (place "data/f")))
      (is eq nil (kept-by (place "other/f")))
      (ignore-errors (tuatara.io:make-symbolic-link (place "other") (place "cases/3/evidence")))
      (is eq (and (tuatara.io:path-stamp (place "cases/3/evidence") :follow nil) :marked)
          (kept-by (place "other/f"))))))

(define-test (kept-places places-told-to-packages)
  ;; the directory and its entry; a second name, or what is not known yet, is no yes, and why is said
  (with-invented-places (place (list (place "ev/") (place "far/*/evidence/"))
                         "ev/sub/a" "work/a" "far/1/" ("l" "ev/sub"))
    (is equal (list (place "ev/") (place "ev/") nil) (multiple-value-list (tuatara:evidence-place (place "ev/sub/a"))))
    (true (tuatara:evidence-place (place "l")))
    (false (tuatara:evidence-place (place "l") :follow nil))
    (is equal '(nil) (multiple-value-list (tuatara:evidence-place (place "work/a"))))
    (sb-posix:link (place "ev/sub/a") (place "work/second"))
    (true (search "another name" (third (multiple-value-list (tuatara:evidence-place (place "work/second"))))))
    (with-functions-replaced ((tuatara.defaults::question-possible-p (constantly t))
                              (tuatara.defaults::written-by-silent-drive-p
                               (lambda (&rest arguments) (declare (ignore arguments)) (error "Asked."))))
      (with-far-drive ((place "far/") nil looked)
        (true (search "does not answer" (third (multiple-value-list (tuatara:evidence-place (place "work/a"))))))
        (is equal '() (car looked))))))

(define-test (kept-places question-only-in-a-command)
  ;; a timer's work on the editor's thread asks nothing
  (with-functions-replaced ((tuatara.defaults::someone-to-ask-p (constantly t))
                            (tuatara.command:on-editor-thread-p (constantly t)))
    (let ((tuatara.io:*own-directories-held-back* nil))
      (let ((tuatara.command:*command-running* t)) (true (tuatara.defaults::question-possible-p)))
      (let ((tuatara.command:*command-running* nil)) (false (tuatara.defaults::question-possible-p))))))

(define-test (kept-places far-drive-written-on-is-looked-at)
  ;; what is written on the drive itself is told by looking there, answering or not
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/a" "far/1/work/a")
    (with-far-drive ((place "far/") nil looked)
      (is eq :marked (kept-by (place "far/1/evidence/a")))
      (is eq nil (kept-by (place "far/1/work/a"))))))

(define-test (kept-places one-look-for-an-operation)
  ;; the steps of one operation share a look, taken anew when the setting changes; outside one each has its own
  (with-invented-places (place (list (place "ev/")) "ev/a" "work/a" "other/a")
    (let ((taken 0))
      (sb-int:encapsulate 'tuatara.defaults::take-places-look 'count
                          (lambda (function kept) (incf taken) (funcall function kept)))
      (unwind-protect
           (progn (tuatara.io:with-places-looked-at-once ()
                    (dotimes (i 5) (kept-by (place "work/a")))
                    (is eql 1 taken)
                    (setf tuatara-user:*evidence-directories* (list (place "other/")))
                    (is eq :marked (kept-by (place "other/a")))
                    (is eql 2 taken))
                  (kept-by (place "work/a")) (kept-by (place "work/a"))
                  (is eql 4 taken))
        (sb-int:unencapsulate 'tuatara.defaults::take-places-look 'count)))))

(define-test (kept-places states-told-apart)
  ;; looked at now, stopped, too large, not listed, a silent drive and an entry nobody can read: words of its own
  ;; for each, none calling the place an evidence directory
  (with-invented-places (place (list (place "ev/")) "ev/a" "tree/1/a" "tree/2/a" "shut/in/a" "far/1/evidence/")
    (let ((told '()))
      (flet ((note (state words wanted)
               (true (search wanted words) "~a: ~a" state words)
               (false (search "is an evidence directory" words) "~a: ~a" state words)
               (push (cons state words) told)))
        (with-functions-replaced ((tuatara.command:on-editor-thread-p (constantly t))
                                  (tuatara.defaults::tree-refusal (lambda (directory)
                                                                    (declare (ignore directory))
                                                                    (sleep 1/2)
                                                                    nil)))
          (note :looking (tuatara.defaults::directory-holds-evidence-p (place "tree") :anew t) "is being looked through"))
        (let ((tuatara.defaults::*kept-tree-directories* 2))
          (note :too-large (tuatara.defaults::tree-refusal (place "tree")) "more than 2 directories"))
        (let ((tuatara.runtime::*work-cancel* (list t)))
          (note :stopped (tuatara.defaults::tree-refusal (place "tree")) "it was stopped"))
        (sb-posix:chmod (place "shut/in") #o000)
        (unwind-protect (note :not-listed (tuatara.defaults::tree-refusal (place "shut")) "cannot be listed")
          (sb-posix:chmod (place "shut/in") #o700))
        (setf tuatara-user:*evidence-directories* (list (place "far/*/evidence/")))
        (with-far-drive ((place "far/") nil looked)
          (note :silent (tuatara.defaults::place-refusal (place "tree/new")) "does not answer"))
        (setf tuatara-user:*evidence-directories* (list 7))
        (note :unreadable (tuatara.defaults::place-refusal (place "tree/new")) "cannot be read")
        (is = 6 (length (remove-duplicates (mapcar #'cdr told) :test #'string=)))))))

(define-test (kept-places what-was-done-is-what-is-said)
  ;; two files deleted together, the directory of the second made evidence once the first is gone: the first is said to
  ;; be deleted, the second not, with why, and it is there
  (with-invented-places (place (list (place "ev/")) "ev/a" "one/a" "two/b")
    (let ((said '()) (worked 0))
      (sb-int:encapsulate 'tuatara.defaults::rimu-work-on-pair 'changing
                          (lambda (function &rest arguments)
                            (when (eql 2 (incf worked))
                              (setf tuatara-user:*evidence-directories* (list (place "ev/") (place "tw*/"))))
                            (apply function arguments)))
      (sb-int:encapsulate 'tuatara.command::log-message 'noted
                          (lambda (function text) (push text said) (funcall function text)))
      (unwind-protect
           (progn
             (auto-save-session
              (list (list :until (lambda ()
                                   (tuatara.defaults::rimu-start-operation
                                    :delete (list (list (place "one/a")) (list (place "two/b")))
                                    (tuatara.defaults::rimu-show-directory (place "")))
                                   t))
                    (list :until (lambda () (find-if (lambda (text) (search "eleted" text)) said)) 20)))
             (false (probe-file (place "one/a")))
             (true (probe-file (place "two/b")))
             (let ((words (find-if (lambda (text) (search "eleted" text)) said)))
               (true (search "1 file" words) "~a" words)
               (true (search "is an evidence directory" words) "~a" words)
               (false (search "2 files deleted" words) "~a" words)))
        (sb-int:unencapsulate 'tuatara.command::log-message 'noted)
        (sb-int:unencapsulate 'tuatara.defaults::rimu-work-on-pair 'changing)))))

(define-test (kept-places copies-made-evidence-while-deletions-wait)
  ;; two deletions of one auto-saved copy on their way when an entry with a * comes to name its directory: the copy
  ;; stays as it is, a newer text is not written over it, and none is counted as kept
  (with-invented-places (place (list (place "ev/")) "ev/a")
    (let ((looks (sb-thread:make-semaphore)))
      (with-changed-buffer (b (sb-ext:parse-native-namestring (place "")))
        (is = 1 (tuatara.defaults::auto-save-every-change))
        (sb-int:encapsulate 'tuatara.io:writing-refusal 'waiting
                            (lambda (function &rest arguments)
                              (when (equal (sb-thread:thread-name sb-thread:*current-thread*)
                                           "tuatara auto-saved copies")
                                (sb-thread:wait-on-semaphore looks :timeout 20))
                              (apply function arguments)))
        (unwind-protect
             (progn
               (tuatara.defaults::delete-auto-save b)
               (tuatara.defaults::delete-auto-save b)
               (sleep 1/5)
               (setf tuatara-user:*evidence-directories* (list (place "ev/") (place "cop*/")))
               (sb-thread:signal-semaphore looks 1000)
               (true (copies-gone-p))
               (is string= "changed text" (auto-saved-text b))
               (tuatara.buffer:buffer-insert b 0 "newer ")
               (is equal '(0 ()) (multiple-value-list (tuatara.defaults::auto-save-every-change :seconds 10)))
               (is string= "changed text" (auto-saved-text b))
               (false (tuatara.defaults::text-copied-p b)))
          (sb-int:unencapsulate 'tuatara.io:writing-refusal 'waiting)
          (setf tuatara-user:*evidence-directories* '()))))))

(define-test (kept-places directory-of-the-copies)
  ;; not there yet, a drive that may lead to evidence silent: the directory is made and the first copy written; in a
  ;; directory an entry with a * names, neither is
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/a" "kept/x")
    (with-changed-buffer (b (sb-ext:parse-native-namestring (place "")))
      (with-far-drive ((place "far/") nil looked)
        (let ((tuatara-user:*auto-save-directory* (place "a/b/copies/")))
          (is = 1 (taking-less-than 5 (tuatara.defaults::auto-save-every-change :seconds 4)))
          (is string= "changed text" (auto-saved-text b))
          (is eql #o700 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp (place "a/b/copies"))))))
        (is equal '() (car looked)))
      (setf tuatara-user:*evidence-directories* (list (place "ke*/")))
      (let ((tuatara-user:*auto-save-directory* (place "kept/copies/")))
        (tuatara.buffer:buffer-insert b 0 "again ")
        (is equal '(0 ()) (multiple-value-list (tuatara.defaults::auto-save-every-change :seconds 10)))
        (false (tuatara.io:path-stamp (place "kept/copies") :follow nil :failure nil))))))

(define-test (kept-places question-of-a-silent-drive-on-the-screen)
  ;; saving in a session while the drive of an entry is silent: the question names the file, n and C-g write nothing, y
  ;; writes, and the next save asks nothing
  (with-invented-places (place (list (place "far/*/evidence/")) "far/1/evidence/a" "work/a.txt")
    (with-far-drive ((place "far/") nil looked)
      (let ((tuatara.defaults::*modal-editing* nil) (tuatara-user:*auto-save* nil) (texts '()) (questions '()))
        (flet ((noted () (list :until (lambda () (push (file-text (place "work/a.txt")) texts) t)))
               (asked () (list :until (lambda ()
                                        (let ((shown (tuatara.command:editor-message tuatara.command:*editor*)))
                                          (when (and tuatara.command::*key-question* (stringp shown))
                                            (push shown questions)
                                            t)))
                               20))
               (saved () (list :until (lambda () (search "x1" (file-text (place "work/a.txt")))) 20)))
          (let ((f (auto-save-session
                    (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (place "work/a.txt")))
                          "x 1 C-x C-s" (asked) "n" (list :wait 0.3) (noted)
                          "C-x C-s" (asked) "C-g" (list :wait 0.3) (noted)
                          "C-x C-s" (asked) "y" (saved) (noted)
                          "z C-x C-s" (list :until (lambda () (search "x1z" (file-text (place "work/a.txt")))) 20)
                          (noted))
                    :width 160 :height 30 :pending nil)))
            (true (tuatara.frontend.fake:fake-frame-showing f "with a drive of evidence not answering?"))
            (true (tuatara.frontend.fake:fake-frame-showing f "does not ask again for this entry and drive"))
            (is equal '("as found" "as found" "x1as found" "x1zas found") (reverse texts))
            (is = 3 (length questions))
            (true (every (lambda (question) (search "a.txt" question)) questions) "~s" questions)
            (is equal '() (car looked)))
          (kill-buffers-visiting (place "work/")))))))

(define-test (kept-places another-account-s-home-directory-refused)
  ;; ~NAME is not read as a directory called so in the one at hand: the entry protects all until it is mended
  (with-invented-places (place (list "~nobody/cases/") "work/a")
    (is eq :unread (kept-by (place "work/a")))
    (true (search "is not a path from the root or from ~/" (tuatara.defaults::place-refusal (place "work/a"))))
    (dolist (within '("~nobody/cases" "/ssh:host:/cases" "cases" ""))
      (setf tuatara-user:*evidence-directories* (list (list :name "evidence" :within within)))
      (is eq :unread (kept-by (place "work/a")) "~s" within))))
