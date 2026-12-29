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

(defun case-numbers (count)
  "A pattern of COUNT case numbers one beside another, K10000-24 and on."
  (format nil "(?:~{K~d-24~^|~})" (loop for i from 10000 repeat count collect i)))

(define-test (kept-places long-expressions-marked)
  ;; the setting is your own: a :regex in it may be as long as one that is typed
  (dolist (count '(300 3000))
    (let ((entry (list :regex (case-numbers count) :within "/cases" :then "evidence")))
      (is eq t (entry-marks-p entry (format nil "/cases/k~d-24/evidence" (+ 9999 count))) "~d" count)
      (is eq nil (entry-marks-p entry (format nil "/cases/K~d-24/evidence" (+ 10000 count))) "~d" count))))

(define-test (kept-places unread-entry-told-briefly)
  ;; which entry cannot be read, and why, in words that can be read whatever its length
  (with-invented-places (place '() "work/x")
    (setf tuatara-user:*evidence-directories*
          (list (place "ev/") (list :regex (concatenate 'string (case-numbers 3000) "(") :within (place "work/"))
                (list :regex (concatenate 'string (case-numbers 3000) "([a-z]+)+") :within (place "work/"))))
    (let ((said (cons (tuatara.defaults::place-refusal (place "work/x")) (tuatara.defaults::evidence-problems-words))))
      (is = 3 (length said))
      (dolist (words said)
        (true (search "(:regex \"(?:K10000-24|K10001-24|" words) "~a" words)
        (true (search (format nil ":within ~s)" (place "work/")) words) "~a" words)
        (true (< (length words) 1000) "~d characters" (length words)))
      (true (search "cannot be used: a repeat of a part that itself repeats, which can take for ever"
                    (third said))
            "~a" (third said)))))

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
  ;; told and the reason said, on another machine too; other names are told as usual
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
               (is eq nil (kept-by (place "work/x")) "~a" regex))))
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
                     (unwind-protect (save-buffer-file buffer :path path :force t)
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

(define-test (kept-places evidence-reached-by-a-parent-of-a-link)
  ;; k/.. is the directory above where k leads, a case's evidence that a pattern knows only by the link the case is:
  ;; the first thing asked after the setting is made, and nothing there is written, by any operation, nor a link read
  (with-invented-places (place '() "drive/1/evidence/a" "drive/1/evidence/sub/b" "cases/3/x" "far/x" "mine"
                               ("cases/1" "drive/1")
                               ("k" "cases/1/evidence/sub") ("drive/1/evidence/way" "drive/1/evidence/sub")
                               ("j" "drive/1/evidence/way"))
    (put-link-access-time-back (place "drive/1/evidence/way"))
    (dolist (entry (list (place "cases/*/evidence/") (place "cases/**/evidence/")
                         (list :name "evidence" :within (place "cases/"))
                         (list :regex "[0-9]" :within (place "cases/") :then "evidence")))
      (loop for (what function) in (list (list "save" (lambda () (when (eq :refused (change-by (place "k/../a")))
                                                                   (error 'tuatara.io:writing-refused))))
                                         (list "delete" (lambda () (tuatara.io:delete-tree (place "k/../a"))))
                                         (list "make" (lambda () (tuatara.io:make-directory (place "k/../new"))))
                                         (list "rename"
                                               (lambda () (tuatara.io:rename-path (place "k/../a") (place "z"))))
                                         (list "move in"
                                               (lambda () (tuatara.io:move-path (place "mine") (place "k/../z"))))
                                         (list "replace"
                                               (lambda () (tuatara.io:replace-file (place "k/../a") "CHANGED"))))
            do (setf tuatara-user:*evidence-directories* (list (copy-seq entry)))
               (fail (funcall function) 'tuatara.io:writing-refused "~s: ~a" entry what))
      (setf tuatara-user:*evidence-directories* (list (copy-seq entry)))
      (is string= "as found" (file-text (place "drive/1/evidence/a")))
      (is equal '("a" "sub" "way") (sort (tuatara.io:directory-names (place "drive/1/evidence/")) #'string<)))
    (setf tuatara-user:*evidence-directories* (list (place "drive/1/evidence/")))
    (is eq :marked (kept-by (place "j/../../../../far/x")))
    (is = 946684800 (link-access-time (place "drive/1/evidence/way")))
    ;; out of evidence by .. alone, no link gone by, is where it leads
    (is eq nil (kept-by (place "drive/1/evidence/../../../far/x")))))

(defmacro with-mounts-told ((place &rest mounts) &body body)
  "Run BODY as if the drives of MOUNTS were mounted, each (DEVICE ROOT NAME): its
directory ROOT, a path on it, seen at PLACE of NAME; all else is on one other drive. The
forms of MOUNTS are evaluated."
  (alexandria:with-gensyms (before table)
    `(let ((,before tuatara.defaults::*mounts-info-file*)
           (,table (funcall #',place (format nil "mounts-~36r" (random (expt 36 8))))))
       (put-file ,table (format nil "1 0 0:900 / / rw - tmpfs x rw~%~:{2 1 ~a ~a ~a rw - tmpfs x rw~%~}"
                                (loop for (device root name)
                                        in (list ,@(loop for mount in mounts collect `(list ,@mount)))
                                      collect (list device root (string-right-trim "/" (funcall #',place name))))))
       (setf tuatara.defaults::*mounts-info-file* ,table)
       (unwind-protect (progn ,@body)
         (setf tuatara.defaults::*mounts-info-file* ,before)))))

(define-test (kept-places deep-places-of-a-drive-mounted-twice)
  ;; what is evidence is so by the drive's other place too, however deep it is, deeper than any mount, and with nothing
  ;; made there yet: by an entry's path, by a pattern, and by where the drive's second place begins
  (let ((deep (format nil "~{~a~^/~}" (loop for i below 24 collect (format nil "d~d" i)))))
    (with-invented-places (place '() "drive/1/x" "again/" "work/x")
      (with-mounts-told (place ("0:901" "/" "drive") ("0:901" "/" "again"))
        (setf tuatara-user:*evidence-directories* (list (place (format nil "drive/~a/" deep))))
        (is eq :marked (kept-by (place (format nil "again/~a" deep))))
        (is eq :marked (kept-by (place (format nil "again/~a/x" deep))))
        (is eq nil (kept-by (place (format nil "again/~a" (subseq deep 0 (position #\/ deep :from-end t))))))
        (ensure-directories-exist (place (format nil "drive/~a/" deep)))
        (setf tuatara-user:*evidence-directories* (list (place (format nil "drive/~a/" deep))))
        (is eq :marked (kept-by (place (format nil "again/~a/x" deep))))
        ;; no evidence directory there when the disk was looked at
        (setf tuatara-user:*evidence-directories* (list (place "drive/*/evidence/")))
        (is eq :marked (kept-by (place "again/1/evidence/x")))
        (is eq :marked (kept-by (place "again/2/evidence")))
        (is eq nil (kept-by (place "again/2/other"))))
      ;; a directory deep in the drive mounted by itself: by the name it has there
      (with-mounts-told (place ("0:901" "/" "drive") ("0:901" (format nil "/~a" deep) "again"))
        (setf tuatara-user:*evidence-directories* (list (list :name "ev" :within (place "again/"))))
        (is eq :marked (kept-by (place (format nil "drive/~a/ev/x" deep))))
        (is eq nil (kept-by (place (format nil "drive/~a/other" deep)))))
      ;; what a pattern marks by a link's name alone
      (ensure-directories-exist (place (format nil "drive/~a/evidence/" deep)))
      (ensure-directories-exist (place "cases/"))
      (sb-posix:symlink (place (format nil "drive/~a" deep)) (place "cases/1"))
      (with-mounts-told (place ("0:901" "/" "drive") ("0:901" "/" "again"))
        (setf tuatara-user:*evidence-directories* (list (list :name "evidence" :within (place "cases/"))))
        (is eq :marked (kept-by (place "cases/1/evidence/x")))
        (is eq :marked (kept-by (place (format nil "again/~a/evidence/x" deep))))))))

(define-test (kept-places last-look-told-by-no-more-than-stands)
  ;; what a look kept from before does not know: another drive's place, a directory marked since, where a link leads
  ;; now, and a file's name made since in a directory of evidence that the entries do not go through
  (with-looks-taken-again ()
    (flet ((kept-p () (and (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now)) t)))
      (with-invented-places (place (list (place "drive/ev/")) "drive/ev/a" "again/" "work/x")
        (sleep 0.1)
        (with-mounts-told (place ("0:901" "/" "drive"))
          (is eq nil (kept-by (place "again/ev/a")))
          (true (kept-p)))
        (with-mounts-told (place ("0:901" "/" "drive") ("0:901" "/" "again"))
          (is eq :marked (kept-by (place "again/ev/a")))))
      (with-invented-places (place (list (list :name "evidence" :within (place "cases/"))) "drive/1/evidence/a" "again/"
                                   "work/x" "cases/2/x" ("cases/1" "drive/1"))
        (sleep 0.1)
        (with-mounts-told (place ("0:901" "/" "drive") ("0:901" "/" "again"))
          (is eq nil (kept-by (place "again/1/evidence/a")) "not met by its name yet")
          (true (kept-p))
          (is eq :marked (kept-by (place "cases/1/evidence/a")))
          (is eq :marked (kept-by (place "again/1/evidence/a")))))
      (with-invented-places (place (list (list :name "evidence" :within (place "cases/"))) "far/a" "other/a" "cases/1/"
                                   ("cases/1/evidence" "far"))
        (sleep 0.1)
        (is eq :marked (kept-by (place "cases/1/evidence/a")))
        (is eq :marked (kept-by (place "cases/1/evidence/a")))
        (true (kept-p))
        (is eq nil (kept-by (place "other/a")))
        (sb-posix:unlink (place "cases/1/evidence"))
        (sb-posix:symlink (place "other") (place "cases/1/evidence"))
        (is eq :marked (kept-by (place "cases/1/evidence/a")))
        (is eq :marked (kept-by (place "other/a"))))
      (with-invented-places (place (list (place "ev/")) "ev/sub/a" "work/x")
        (sb-posix:link (place "work/x") (place "work/y"))
        (sleep 0.1)
        (is eq nil (kept-by (place "work/x")))
        (true (kept-p))
        (sb-posix:link (place "work/x") (place "ev/sub/z"))
        (is eq :second-name (kept-by (place "work/x")))))))

(define-test (kept-places told-by-what-is-open-whatever-its-name)
  ;; a file open, and a directory open that the system gives no name of evidence for, as in another mount namespace
  (with-invented-places (place (list (place "ev/")) "ev/a" "work/a")
    (let ((file (sb-posix:open (place "ev/a") sb-posix:o-rdonly)) (ev (sb-posix:open (place "ev/") sb-posix:o-rdonly)))
      (unwind-protect
           (progn (is eq :marked (kept-by (place "work/a") :fd file))
                  (with-functions-replaced ((tuatara.io:fd-real-path (constantly "/elsewhere")))
                    (is eq :marked (kept-by (place "work/a") :dirfd ev))
                    (is eq :marked (kept-by (place "work/a") :fd ev))))
        (sb-posix:close file)
        (sb-posix:close ev)))))

(define-test (kept-places stamp-stands-while-nothing-changed)
  ;; the same file there, changed or not; another in its place; one come, gone, or not to be told of
  (with-invented-places (place '() "d/a" "e/a" "shut/a")
    (flet ((stands (name stamp &rest keys) (apply #'tuatara.io:stamp-stands-p (place name) stamp keys))
           (stamp (name) (tuatara.io:path-stamp (place name) :follow nil)))
      (let ((d (stamp "d")) (shut (stamp "shut/a")))
        (true (stands "d" d :change t))
        (sleep 0.05)
        (put-file (place "d/b") "new")
        (true (stands "d" d))
        (false (stands "d" d :change t))
        (false (stands "e" d))
        (false (stands "none" d))
        (true (stands "none" nil))
        (false (stands "d" nil))
        (sb-posix:symlink (place "d") (place "link"))
        (false (stands "link" d) "a link is not followed")
        (unless (zerop (sb-posix:geteuid))
          (sb-posix:chmod (place "shut") #o000)
          (unwind-protect (progn (false (stands "shut/a" shut)) (false (stands "shut/a" nil)))
            (sb-posix:chmod (place "shut") #o700)))))))

(define-test (kept-places no-link-on-the-way-to-a-write-read)
  ;; a write by a link in evidence, on the way and not at the end: refused before the system goes by the link
  (with-invented-places (place (list (place "ev/")) "ev/a" "far/x" "mine" ("ev/out" "far"))
    (loop for (what function) in (list (list "save" (lambda (path) (tuatara.io:write-text-file
                                                                    (tuatara.text:string->rope "CHANGED") path)))
                                       (list "replace" (lambda (path) (tuatara.io:replace-file path "CHANGED")))
                                       (list "replace, links followed"
                                             (lambda (path) (tuatara.io:replace-file path "CHANGED" :follow-links t)))
                                       (list "new file" (lambda (path) (tuatara.io:write-new-file path "CHANGED")))
                                       (list "directory" #'tuatara.io:make-directory)
                                       (list "link" (lambda (path) (tuatara.io:make-symbolic-link "x" path)))
                                       (list "move in" (lambda (path) (tuatara.io:move-path (place "mine") path))))
          do (dolist (path '("ev/out/x" "ev/out/new"))
               (put-link-access-time-back (place "ev/out"))
               (fail (funcall function (place path)) 'tuatara.io:writing-refused "~a ~a" what path)
               (is = 946684800 (link-access-time (place "ev/out")) "~a ~a" what path)))
    (is equal '("x") (tuatara.io:directory-names (place "far/")))
    ;; the directory of evidence renamed since it was known: by its number
    (is eq :marked (kept-by (place "ev/a")))
    (sb-posix:rename (place "ev") (place "moved"))
    (put-link-access-time-back (place "moved/out"))
    (is eq :refused (change-by (place "moved/out/x")))
    (is = 946684800 (link-access-time (place "moved/out")))
    (is string= "as found" (file-text (place "far/x")))))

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

;;; Links where a directory was, and the init file

(defmacro with-init-file ((path) &body body)
  "Run BODY with the file at PATH, a native name, for the init file."
  (alexandria:with-gensyms (before)
    `(let ((,before tuatara.defaults::*config-file*))
       (unwind-protect (progn (setf tuatara.defaults::*config-file* (sb-ext:parse-native-namestring ,path))
                              ,@body)
         (setf tuatara.defaults::*config-file* ,before)))))

(defun opened-as (path)
  "How the file at PATH opens: the kind of reason it opens safely for, :USUAL without
one, or :REFUSED."
  (handler-case (let ((buffer (tuatara.defaults::visit-path path :show #'identity)))
                  (prog1 (or (tuatara.io:safe-visit-kind buffer) :usual) (tuatara.buffer:kill-buffer buffer)))
    (tuatara:refusal () :refused)))

(defun look-kept-p ()
  "True when the last look at the evidence directories may be taken again."
  (and (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now)) t))

(define-test (kept-places link-put-where-a-marked-directory-was)
  ;; an entry leads by a link to far/cur, which is then a link to store itself, and was not there, or was a directory
  ;; now renamed: it lies in no evidence, so it is followed, and store is evidence from then on
  (dolist (entry '("case/" "cases/*/evidence/"))
    (dolist (there-first '(nil t))
      (with-invented-places (place '() "far/x" "work/x" "store/f" "cases/1/x" "cases/2/x"
                                       ("case" "far/cur") ("cases/1/evidence" "far/cur"))
        (when there-first (ensure-directories-exist (place "far/cur/")))
        (setf tuatara-user:*evidence-directories* (list (place entry)))
        (is eq nil (kept-by (place "work/x")))
        (is eq nil (kept-by (place "store/f")))
        (when there-first (sb-posix:rename (place "far/cur") (place "far/old")))
        (sb-posix:symlink (place "store") (place "far/cur"))
        (is eq :evidence (opened-as (place "store/f")) "~a ~a" entry there-first)
        (is eq :refused (change-by (place "store/f")) "~a ~a" entry there-first)
        (is string= "as found" (file-text (place "store/f")))
        (is eq :marked (kept-by (place "far/cur/f")))
        (when there-first (is eq :marked (kept-by (place "far/old/f"))))
        (is eq nil (kept-by (place "far/x")))))))

(define-test (kept-places led-out-of-evidence-by-parent-names)
  ;; a link that goes into evidence and out of it again by a .. reads no link there: where it leads is evidence too
  (with-invented-places (place '() "ev/sub/a" "store/f" "work/x" ("case" "ev/sub/../../store") ("ev/l" "store")
                                   ("read" "ev/l"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/") (place "case/")))
    (is eq :marked (kept-by (place "store/f")))
    (is eq nil (kept-by (place "work/x")))
    ;; by a link that lies in it, the way ends there
    (put-link-access-time-back (place "ev/l"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/") (place "read/")))
    (is eq nil (kept-by (place "store/f")))
    (is = 946684800 (link-access-time (place "ev/l")))))

(define-test (kept-places init-file-that-is-a-link-with-a-second-name-in-evidence)
  ;; cp -al of a home directory gives the link a second name in evidence: the init file opens and is saved by it, and
  ;; nothing in evidence changes; where the file itself has a name there it is not written, and what to do is said
  (with-invented-places (place '() "dots/init.lisp" "ev/f" ("dots/mine.lisp" "dots/init.lisp") ("dots/o" "ev/f"))
    (sb-posix:link (place "dots/mine.lisp") (place "ev/copy"))
    (sb-posix:link (place "dots/o") (place "ev/o-copy"))
    (with-init-file ((place "dots/mine.lisp"))
      (dolist (entries (list (list (place "ev/")) (list (place "ev/") "bad")))
        (setf tuatara-user:*evidence-directories* entries)
        (is eq :usual (opened-as (place "dots/mine.lisp")) "~s" entries)
        (is eq :written (change-by (place "dots/mine.lisp")) "~s" entries)
        (finish (tuatara.io:replace-file (place "dots/mine.lisp") "again" :follow-links t))
        (is string= "again" (file-text (place "dots/init.lisp")))
        (is eq :symlink (tuatara.io:path-kind (place "dots/mine.lisp") :follow nil))
        (is string= (place "dots/init.lisp") (tuatara.io:symlink-target (place "ev/copy")))
        ;; another link beside it is not read all the same
        (is eq :refused (opened-as (place "dots/o")) "~s" entries))
      (is string= "as found" (file-text (place "ev/f")))
      (setf tuatara-user:*evidence-directories* (list (place "ev/")))
      (sb-posix:link (place "dots/init.lisp") (place "ev/init"))
      (is eq :second-name (opened-as (place "dots/mine.lisp")))
      (is eq :refused (change-by (place "dots/mine.lisp")))
      (true (search "change a copy of it instead" (tuatara.io:writing-refusal (place "dots/mine.lisp"))))
      (is string= "again" (file-text (place "ev/init"))))))

(define-test (kept-places entry-by-a-link-that-ends-in-dots)
  ;; a link to a directory by a .. or . at its end marks the directory it leads to, known by its own path too
  (dolist (target '("../store/sub/.." "../store/." "../store/sub/up" "../store/sub/../"))
    (with-invented-places (place (list (place "case/ev/")) "store/f" "store/sub/f" "case/x" "beside")
      (sb-posix:symlink ".." (place "store/sub/up"))
      (sb-posix:symlink target (place "case/ev"))
      (dolist (path '("store/f" "store/new" "store/sub/f" "case/ev/f"))
        (is eq :marked (kept-by (place path)) "~a by ~a" path target)
        (is eq :refused (change-by (place path)) "~a by ~a" path target))
      (is string= "as found" (file-text (place "store/f")))
      (is eq nil (kept-by (place "beside")))
      (is eq nil (kept-by (place "case/x"))))))

(define-test (kept-places way-ends-where-the-system-says)
  ;; the last place a way is told by is where the system itself comes to
  (with-invented-places (place '() "a/b/c/f" "d/f")
    (loop for (link . to) in '(("a/b/up" . "..") ("a/here" . ".") ("d/back" . "../a/b/..") ("d/root" . "/")
                               ("d/far" . "../a/b/c") ("a/twice" . "b/up/.."))
          do (sb-posix:symlink to (place link)))
    (dolist (path '("a/b/up" "a/here" "d/back" "d/root" "d/far" "a/twice" "a/b/.." "a/b/c/../.." "d/back/b/c/."
                    "d/far/.." "a/b/up/b/up/here" "d/root/." "a/../d" "a/b/c"))
      (let ((last nil))
        (tuatara.defaults::map-path-places (place path) (lambda (reached stamp) (setf last (cons reached stamp)) nil)
                                           :follow t)
        (is string= (string-right-trim "/" (tuatara.io:real-path (place path))) (string-right-trim "/" (car last))
            "~a" path)
        (true (tuatara.io:same-stamped-file-p (cdr last) (tuatara.io:path-stamp (place path))) "~a" path)))))

(define-test (kept-places init-file-of-a-short-name-exempts-itself-alone)
  ;; i.lisp, a link to i: of the files beside it only what a save makes for them is written, each name matched whole
  (with-invented-places (place '("bad") "i" "mail.txt" ("i.lisp" "i"))
    (with-init-file ((place "i.lisp"))
      (dolist (target (list (place "i") (place "i.lisp")))
        (dolist (path (list target (tuatara.io::new-text-path target) (tuatara.io::journal-path target)
                            (tuatara.io::backup-path target)))
          (is eq nil (kept-by path) "~a" path)))
      (dolist (name '("mail.txt" "ii" "xi.lisp" "i.lisp~" "i.lisp.bak" ".i.lisp" ".i.tuatara" ".i.tuatara-new2"
                      "x.i.tuatara-journal" ".tuatara-backup-i" ".tuatara-backup-i-" ".tuatara-backup-i-a.b"
                      ".tuatara-backup-i-ABCDEFGHIJKLMN" ".tuatara-backup-mail.txt-ABC" ".tuatara-backup-i-A-B"))
        (is eq :unread (kept-by (place name)) "~a" name))
      (is eq :refused (change-by (place "mail.txt")))
      (is eq :written (change-by (place "i.lisp")))))
  ;; a name too long to be whole in a backup's
  (let ((long (format nil "~a.lisp" (make-string 240 :initial-element #\i))))
    (with-invented-places (place '("bad"))
      (with-init-file ((place long))
        (is eq nil (kept-by (tuatara.io::backup-path (place long))))))))

(define-test (kept-places init-file-saved-whatever-links-name-it)
  ;; with an entry that cannot be read, the init file is saved by a link that leads on by a .. and by a link to its
  ;; directory; a file elsewhere of the same name, or by the same links, is not
  (with-invented-places (place '() "dots/init.lisp" "dots/tuatara/x" "dots/other" "conf/x" "else/init.lisp"
                                   ("to" "dots") ("on" "to") ("up" "dots/tuatara"))
    (sb-posix:symlink "tuatara/../init.lisp" (place "dots/mine.lisp"))
    (sb-posix:symlink "../dots/init.lisp" (place "conf/init.lisp"))
    (dolist (named '("dots/init.lisp" "dots/mine.lisp" "conf/init.lisp" "to/mine.lisp" "on/mine.lisp"
                     "up/../mine.lisp" "up/../init.lisp" "to/tuatara/../mine.lisp"))
      (with-init-file ((place named))
        (setf tuatara-user:*evidence-directories* (list "bad"))
        (is eq :usual (opened-as (place named)) "~a" named)
        (is eq :written (change-by (place named)) "~a" named)
        (dolist (other '("else/init.lisp" "dots/other" "to/other" "up/../other"))
          (is eq :refused (change-by (place other)) "~a, the init file ~a" other named))))
    (is string= "as found" (file-text (place "dots/other")))
    ;; a link to a directory that is not on the way to it is not read to tell so
    (sb-posix:symlink "dots" (place "aside"))
    (put-link-access-time-back (place "aside"))
    (with-init-file ((place "dots/init.lisp"))
      (setf tuatara-user:*evidence-directories* (list "bad"))
      (is eq :refused (change-by (place "aside/init.lisp")))
      (is = 946684800 (link-access-time (place "aside"))))))

(define-test (kept-places init-file-saved-whatever-the-cache-directory)
  ;; with an entry that cannot be read, an init file in a directory of yours is saved in place, its backup beside it:
  ;; a cache directory of your choosing may be written in no more than any other
  (dolist (chosen '(nil t))
    (with-invented-places (place '() "conf/init.lisp" "conf/other" "cache/")
      (let ((before tuatara-user:*cache-directory*) (backups '()))
        (unwind-protect
             (with-init-file ((place "conf/init.lisp"))
               (when chosen (setf tuatara-user:*cache-directory* (place "cache/")))
               (setf tuatara-user:*evidence-directories* (list "bad"))
               (sb-int:encapsulate 'tuatara.io::backup-path 'seen
                                   (lambda (function target) (first (push (funcall function target) backups))))
               (unwind-protect
                    (let ((buffer (tuatara.defaults::visit-path (place "conf/init.lisp") :show #'identity)))
                      (tuatara.buffer:buffer-insert buffer 0 "mended ")
                      (finish (save-buffer-file buffer))
                      (tuatara.buffer:kill-buffer buffer))
                 (sb-int:unencapsulate 'tuatara.io::backup-path 'seen))
               (is string= "mended as found" (file-text (place "conf/init.lisp")))
               (is equal (list (place "conf/")) (mapcar #'tuatara.io:parent-path backups))
               (is equal '("init.lisp" "other") (sort (tuatara.io:directory-names (place "conf/")) #'string<))
               (is equal '() (tuatara.io:directory-names (place "cache/")))
               (is eq :refused (change-by (place "conf/other"))))
          (setf tuatara-user:*cache-directory* before))))))

(define-test (kept-places way-to-the-init-file-told-without-reading-evidence)
  ;; an init file reached by a link in evidence: that link is not read to tell what is on the way to it, not when it is
  ;; known as marked, nor by the name the way has without its ..; one with a .. after a link is found as the system
  ;; finds it, and opens while an entry cannot be read
  (with-invented-places (place '() "dots/init.lisp" "dots/sub/x" "work/x" "ev/f" "far/x" ("ev/l" "dots/init.lisp")
                                   ("via.lisp" "ev/l") ("up" "dots/sub") ("dots/rel.lisp" "dots/init.lisp")
                                   ("ev/away" "far") ("w" "work"))
    (with-init-file ((place "via.lisp"))
      (dolist (entries (list (list (place "ev/")) (list (place "ev/") "bad")
                             (list (list :name "ev" :within (place "")))))
        (put-link-access-time-back (place "ev/l"))
        (setf tuatara-user:*evidence-directories* entries)
        (is eq :refused (opened-as (place "via.lisp")) "~s" entries)
        (is eq :refused (opened-as (place "ev/l")) "~s" entries)
        (kept-by (place "work/x"))
        (tuatara.defaults::evidence-reason (place "dots/init.lisp"))
        (is = 946684800 (link-access-time (place "ev/l")) "~s" entries)))
    (with-init-file ((place "up/../rel.lisp"))
      (setf tuatara-user:*evidence-directories* (list "bad"))
      (is eq :usual (opened-as (place "up/../rel.lisp")))
      (is eq :refused (opened-as (place "w/x"))))))

;;; Every way of writing

(define-test (kept-places every-way-of-writing-asks)
  ;; what makes, opens for writing or changes a file by its path, by itself: refused in evidence, by its path and by a
  ;; link that leads there, which is left as it was, and done elsewhere
  (with-invented-places (place '() "ev/d/f" "work/d/f" ("work/by" "ev/d"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (flet ((state () (list (sort (tuatara.io:directory-names (place "ev/d/")) #'string<)
                           (tuatara.io:stamp-ctime (tuatara.io:path-stamp (place "ev/d/")))
                           (tuatara.io:stamp-ctime (tuatara.io:path-stamp (place "ev/d/f"))))))
      (let ((before (state)))
        (loop for (what name function)
                in (list (list "lock" "x.lock" (lambda (path) (sb-posix:close (tuatara.io:open-lock-file path))))
                         (list "state lock" "x"
                               (lambda (path) (or (tuatara.io:call-with-state-lock path (constantly t))
                                                  (error 'tuatara.io:writing-refused :operation "lock" :path path
                                                                                     :reason "it gave NIL"))))
                         (list "socket" "s" (lambda (path) (sb-posix:close (tuatara.io:listen-at path))))
                         (list "pipe" "p" (lambda (path)
                                            (tuatara.io:close-named-pipe (tuatara.io:open-named-pipe path) path)))
                         (list "mode" "f" (lambda (path) (tuatara.io:set-path-mode path #o600)))
                         (list "attribute" "f" (lambda (path) (tuatara.io:set-path-xattr path "user.tuatara.test" "y")))
                         (list "opened" "f" (lambda (path) (sb-posix:close (tuatara.io:open-for-writing path)))))
              do (dolist (directory '("ev/d/" "work/by/"))
                   (fail (funcall function (place (concatenate 'string directory name))) 'tuatara.io:writing-refused
                         "~a ~a" what directory))
                 (finish (funcall function (place (concatenate 'string "work/d/" name))) "~a" what))
        (is equal before (state))))))

(define-test (kept-places permissions-not-changed-are-told)
  ;; a link, whose own are never changed nor what it leads to, and nothing at all there
  (with-invented-places (place '() "work/f" ("work/l" "work/f"))
    (let ((mode (tuatara.io:stamp-mode (tuatara.io:path-stamp (place "work/f")))))
      (fail (tuatara.io:set-path-mode (place "work/l") #o600) 'tuatara.io:file-system-error)
      (fail (tuatara.io:set-path-mode (place "work/none") #o600) 'tuatara.io:file-system-error)
      (is = mode (tuatara.io:stamp-mode (tuatara.io:path-stamp (place "work/f"))))
      (true (tuatara.io:set-path-mode (place "work/f") #o600))
      (is = #o600 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp (place "work/f"))))))))

(define-test (kept-places way-to-the-configuration-by-a-link-in-evidence-not-read)
  ;; via leads to ev/d, a link in evidence on to the configuration: ev/d is not read to tell what is on the way there
  (with-invented-places (place '() "dots/init.lisp" "ev/f" "work/x" ("ev/d" "dots") ("via" "ev/d") ("work/l" "work/x"))
    (sb-posix:link (place "work/l") (place "work/m"))
    (with-init-file ((place "via/init.lisp"))
      (dolist (entries (list (list (place "ev/")) (list (place "ev/") "bad")))
        (setf tuatara-user:*evidence-directories* entries)
        (put-link-access-time-back (place "ev/d"))
        (dolist (path '("work/x" "work/l" "dots/init.lisp" "via/init.lisp"))
          (change-by (place path))
          (opened-as (place path))
          (is = 946684800 (link-access-time (place "ev/d")) "~a, ~s" path entries))))))

(define-test (kept-places backup-not-made-in-a-cache-that-leads-into-evidence)
  ;; a file in a directory nothing can be made in has its backup in the cache; with that a link into evidence, the
  ;; save is refused before anything is made there, and the file is as it was
  (with-invented-places (place '() "ev/cache/x" "shut/f" ("cache" "ev/cache"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (sb-int:encapsulate 'tuatara.io:cache-directory 'led
                        (lambda (function &rest arguments) (declare (ignore function arguments)) (place "cache/")))
    (sb-posix:chmod (place "shut/") #o500)
    (unwind-protect
         (progn (fail (tuatara.io::backup-path (place "shut/f")) 'tuatara.io:writing-refused)
                (is eq :refused (change-by (place "shut/f")))
                (is string= "as found" (file-text (place "shut/f")))
                (is equal '("x") (tuatara.io:directory-names (place "ev/cache/")))
                ;; without the entry it goes there
                (setf tuatara-user:*evidence-directories* '())
                (is string= (place "cache/") (tuatara.io:parent-path (tuatara.io::backup-path (place "shut/f")))))
      (sb-posix:chmod (place "shut/") #o700)
      (sb-int:unencapsulate 'tuatara.io:cache-directory 'led))))

(define-test (kept-places cache-that-leads-into-evidence-not-locked)
  ;; ~/.cache/tuatara a link into evidence: no directory of it is taken up, and no lock file is left there
  (with-invented-places (place '() "ev/cache/sub/x" ("cache" "ev/cache"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (false (tuatara.defaults::use-cache-directory (place "cache/sub/") :test))
    (is equal '("x") (tuatara.io:directory-names (place "ev/cache/sub/")))))

(define-test (kept-places other-names-gone-through-by-the-write-alone)
  ;; the look before a path is gone by asks of the links on it; the other names of the file are asked of by the write
  (with-invented-places (place '() "ev/f" "work/a" ("work/l" "work/a"))
    (sb-posix:link (place "work/a") (place "work/b"))
    (setf tuatara-user:*evidence-directories* (list (place "ev/")))
    (let ((count 0) (seconds tuatara.defaults::*places-look-seconds*))
      (sb-int:encapsulate 'tuatara.defaults::marked-names 'counted
                          (lambda (function &rest arguments) (incf count) (apply function arguments)))
      (unwind-protect
           (flet ((times (function) (setf count 0) (funcall function) count))
             ;; each question a look of its own
             (setf tuatara.defaults::*places-look-seconds* 0)
             (is = 0 (times (lambda () (kept-by (place "work/a") :wait :way))))
             (is = 1 (times (lambda () (kept-by (place "work/a") :wait :known))))
             (is = 1 (times (lambda () (tuatara.io:replace-file (place "work/a") "C" :follow-links t))))
             (sb-posix:unlink (place "work/a"))
             (sb-posix:link (place "work/b") (place "work/a"))
             (is = 1 (times (lambda () (tuatara.io:touch-path (place "work/a")))))
             ;; one of a link on the way still counts
             (sb-posix:link (place "work/l") (place "ev/l"))
             (is eq :second-name (kept-by (place "work/l") :wait :way)))
        (setf tuatara.defaults::*places-look-seconds* seconds)
        (sb-int:unencapsulate 'tuatara.defaults::marked-names 'counted)))))

;;; What a look is kept by

(define-test (kept-places dead-link-among-the-cases-keeps-the-look)
  ;; a case on a drive not plugged in: the look is taken again all the same, until something is there
  (with-looks-taken-again ()
    (with-invented-places (place '() "cases/1/evidence/a" "store/evidence/f" "work/x" "gone/x" ("cases/2" "gone/cur"))
      (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/") (place "cases/*/*/more/")))
      (sleep 0.1)
      (is eq nil (kept-by (place "store/evidence/f")))
      (true (look-kept-p))
      (let ((last (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now))))
        (is eq nil (kept-by (place "work/x")))
        (is eq last (tuatara.defaults::kept-places-last-look (tuatara.defaults::kept-places-now)) "taken again"))
      (sb-posix:symlink (place "store") (place "gone/cur"))
      (is eq :marked (kept-by (place "store/evidence/f"))))))

(define-test (kept-places look-not-kept-with-a-directory-not-listed)
  ;; each by itself keeps a look from being taken again: a directory held as it cannot be listed, a listing that failed,
  ;; and one whose directory went as it was listed
  (with-looks-taken-again ()
    (with-invented-places (place '() "cases/1/evidence/a" "work/x")
      (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/")))
      (let* ((kept (tuatara.defaults::kept-places-now)) (later (+ (tuatara.io:now-nanoseconds) 3600000000000)))
        (flet ((kept-after (function)
                 (let ((tuatara.defaults::*places-examined* (make-hash-table :test 'equal))
                       (look (tuatara.defaults::make-places-look kept 0)))
                   (funcall function look)
                   (tuatara.defaults::keep-look look later)
                   (look-kept-p)))
               (failing (errno) (lambda (directory &rest arguments)
                                  (declare (ignore directory arguments))
                                  (values nil "no" errno))))
          (true (kept-after (constantly nil)))
          (false (kept-after (lambda (look)
                               (push (tuatara.defaults::make-place-mark :unlisted (place "cases") "e" "no")
                                     (tuatara.defaults::places-look-unlisted look)))))
          (loop for (path errno keeps) in (list (list "cases" sb-posix:eacces nil) (list "cases" sb-posix:enoent nil)
                                                (list "none" sb-posix:eio nil) (list "none" sb-posix:enoent t))
                do (is eq keeps
                       (kept-after (lambda (look)
                                     (declare (ignore look))
                                     (with-functions-replaced ((tuatara.io:directory-names (failing errno)))
                                       (tuatara.defaults::stamp-noted (place path) :same)
                                       (tuatara.defaults::names-noted (place path)))))
                       "~a ~d" path errno)))))))

(define-test (kept-places look-told-by-when-it-was-begun)
  ;; what changed while a look was taken may have been missed by it: such a one is not taken again, however long it took
  (with-invented-places (place '() "cases/1/evidence/a" "work/x")
    (setf tuatara-user:*evidence-directories* (list (place "cases/*/evidence/")))
    (let* ((kept (tuatara.defaults::kept-places-now)) (began nil) (given nil) (start (tuatara.io:now-nanoseconds)))
      (sb-int:encapsulate 'tuatara.defaults::look-at-places 'timed
                          (lambda (function &rest arguments)
                            (setf began (tuatara.io:now-nanoseconds))
                            (apply function arguments)))
      (sb-int:encapsulate 'tuatara.defaults::keep-look 'timed
                          (lambda (function look time) (setf given time) (funcall function look time)))
      (unwind-protect (tuatara.defaults::take-places-look kept)
        (sb-int:unencapsulate 'tuatara.defaults::look-at-places 'timed)
        (sb-int:unencapsulate 'tuatara.defaults::keep-look 'timed))
      (true (<= start given began)))))

(define-test (kept-places link-noted-for-any-change)
  ;; a link replaced may be given the number of the one gone: any change of it counts, and of what else is examined
  ;; only that it is the same thing
  (with-invented-places (place '() "store/f" "work/x" ("case" "way") ("way" "store"))
    (setf tuatara-user:*evidence-directories* (list (place "case/")))
    (let ((tuatara.defaults::*places-examined* (make-hash-table :test 'equal)))
      (tuatara.defaults::look-at-places (tuatara.defaults::kept-places-now))
      (flet ((use (name) (second (gethash (place name) tuatara.defaults::*places-examined*))))
        (is eq :change (use "way"))
        (is eq :change (use "case"))
        (is eq :same (use "store"))))))

(define-test (kept-places same-number-another-kind-does-not-stand)
  ;; the number of a file gone given to a directory: another thing
  (with-invented-places (place '() "a" "d/")
    (let ((stamp (tuatara.io:path-stamp (place "a"))) (other (tuatara.io:path-stamp (place "d/"))))
      (true (tuatara.io:stamp-stands-p (place "a") stamp))
      (with-functions-replaced ((tuatara.io:path-stamp (lambda (path &rest arguments)
                                                         (declare (ignore path arguments))
                                                         (tuatara.io::make-stamp
                                                          (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp) 0 0
                                                          1 (tuatara.io:stamp-mode other) 0 0))))
        (false (tuatara.io:stamp-stands-p (place "a") stamp))))))

(define-test (kept-places link-of-several-names-followed-where-it-cannot-be-told)
  ;; whether a link has a name in evidence cannot be told, as an entry may match anywhere: an ordinary link of several
  ;; names is followed as before
  (with-invented-places (place '() "work/x" ("work/l" "work/x"))
    (sb-posix:link (place "work/l") (place "work/m"))
    (setf tuatara-user:*evidence-directories* (list (list :name "evidence")))
    (is eq :usual (opened-as (place "work/l")))
    (is eq nil (tuatara.defaults::link-in-evidence (place "work/m")))))

(define-test (kept-places root-has-no-last-name)
  ;; an expression that matches an empty name marks no root: / is mounted at a second place as well
  (is equal '(nil nil) (multiple-value-list (tuatara.defaults::last-names "/" 1)))
  (is equal '(("a") "") (multiple-value-list (tuatara.defaults::last-names "/a" 1)))
  (with-invented-places (place (list (list :regex "[0-9]*")) "drive/x/f" "work/f" "work/12/f")
    (with-mounts-told (place ("0:900" "/" "drive"))
      (is eq nil (kept-by (place "work/f")))
      (is eq nil (kept-by (place "drive/x/f")))
      (is eq :marked (kept-by (place "work/12/f"))))))

(define-test (kept-places self-check-names-a-link-it-does-not-read)
  ;; an entry whose way goes by a link in evidence: where that leads is not marked, and self-check says why, as each
  ;; entry is told with the reason
  (with-invented-places (place '() "ev/f" "drive/ev2/f" "cases/1/evidence/f" "typo/x" ("ev/l" "drive")
                                   ("cases/2" "ev/l"))
    (put-link-access-time-back (place "ev/l"))
    (setf tuatara-user:*evidence-directories*
          (list (place "ev/") (place "ev/l/") (place "cases/*/evidence/") (place "none/")))
    (let ((words (format nil "its way goes by the link ~a, which is in evidence and is not read: name where it leads ~
                              by its own path"
                         (tuatara.defaults::abbreviated-path (place "ev/l")))))
      (is equal (list "Evidence directories: 4 entries (*evidence-directories*)"
                      (format nil "  ~s: ~a" (place "ev/l/") words)
                      (format nil "  ~s: ~a" (place "cases/*/evidence/") words))
          (tuatara.defaults::evidence-self-check-lines))
      (is equal (list nil words words nil)
          (loop for entry in (tuatara:evidence-entries) collect (getf entry :why))))
    (is eq nil (kept-by (place "drive/ev2/f")))
    (is = 946684800 (link-access-time (place "ev/l")))))
