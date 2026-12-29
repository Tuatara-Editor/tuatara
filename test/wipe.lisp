;;;; test/wipe.lisp --- Files wiped: overwritten, then deleted; offered once a file is encrypted.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test wipe
  :description "A file wiped is overwritten, emptied and deleted, a link, a directory and a file with
other names refused, a stop leaving it there. M-x wipe-file asks first, saying what it cannot promise.
Encrypting a file offers to wipe it, at once with keys, with a passphrase only once it, asked again,
opens what was made; gpg-lock makes gpg-agent forget its passphrases.")

(defun wiping-p ()
  "True while a file is being wiped or gpg works."
  (some (lambda (job) (or (tuatara.defaults::wipe-job-p job) (tuatara.defaults::gpg-job-p job))) tuatara.runtime:*jobs*))

(define-test (wipe the-file)
  (with-test-directory (dir)
    (let ((plain (namestring (merge-pathnames "secret.txt" dir)))
          (other (namestring (merge-pathnames "other-name.txt" dir)))
          (link (namestring (merge-pathnames "link.txt" dir))))
      (alexandria:write-string-into-file (make-string 200000 :initial-element #\k) plain)
      ;; a stop leaves it there
      (is eq :stopped (tuatara.io:wipe-file plain :cancel (list t)))
      (true (probe-file plain))
      ;; links and other names refused, the file untouched
      (sb-posix:symlink plain link)
      (fail (tuatara.io:wipe-file link) tuatara.io:file-system-error)
      (sb-posix:link plain other)
      (fail (tuatara.io:wipe-file plain) tuatara.io:file-system-error)
      (sb-posix:unlink other)
      (fail (tuatara.io:wipe-file (namestring dir)) tuatara.io:file-system-error)
      (fail (tuatara.io:wipe-file (namestring (merge-pathnames "none.txt" dir))) tuatara.io:file-system-error)
      ;; wiped: gone, nothing hidden left behind, progress told
      (let ((done 0))
        (true (tuatara.io:wipe-file plain :passes 2 :progress (lambda (n) (setf done n))))
        (is = 400000 done))
      (false (probe-file plain))
      (sb-posix:unlink link)
      (false (uiop:directory-files dir))
      (false (uiop:subdirectories dir)))))

(define-test (wipe old-octets-gone-through-a-held-descriptor)
  ;; the file held open sees its old octets gone after each pass, *WIPE-PASSES* of them, each writing others, and
  ;; nothing left in it at the end
  (dolist (passes '(1 3))
    (with-test-directory (dir)
      (let* ((path (namestring (put-file (merge-pathnames "secret.txt" dir)
                                         (make-string 150001 :initial-element #\k))))
             (held (sb-posix:open path sb-posix:o-rdonly))
             (seen '()))
        (flet ((held-octets ()
                 (let ((octets (make-array 150001 :element-type '(unsigned-byte 8))))
                   (values octets (tuatara.io:read-fd-at held octets 0)))))
          (sb-int:encapsulate 'tuatara.io:wipe-file 'looked-into
                              (lambda (function file &rest keys &key progress &allow-other-keys)
                                (apply function file
                                       :progress (lambda (done)
                                                   (when (zerop (mod done 150001)) (push (held-octets) seen))
                                                   (funcall progress done))
                                       keys)))
          (unwind-protect
               (let ((job (let ((tuatara-user:*wipe-passes* passes)) (tuatara.defaults::start-wiping (list path)))))
                 (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
                 (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
                 (is eq :done (tuatara.runtime:job-status job))
                 (is = passes (length seen))
                 ;; about 1 octet in 256 is a k by chance
                 (dolist (octets seen)
                   (true (loop for start from 0 below 150000 by 1000
                               always (< (count 107 octets :start start :end (+ start 1000)) 50)))
                   (false (= 107 (aref octets 150000) (aref octets 149999) (aref octets 149998))))
                 (is = passes (length (remove-duplicates seen :test #'equalp)))
                 (is = 0 (nth-value 1 (held-octets)))
                 (is equal '() (directory-names dir)))
            (sb-int:unencapsulate 'tuatara.io:wipe-file 'looked-into)
            (sb-posix:close held)))))))

(defun append-to-file (path text)
  "Add TEXT at the end of the file at PATH, as another program writing its log does."
  (with-open-file (out path :direction :output :if-exists :append) (write-string text out)))

(define-test (wipe added-to-or-cut-short-meanwhile)
  ;; what another program adds while a file is wiped is overwritten before the file is gone; one that goes on being
  ;; added to, or that is cut short before all of it is overwritten, is not said to be wiped and stays there
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "secret.txt" dir))) (size (* 7 30000)) (last nil))
      (labels ((wiped (passes change)
                 ;; what WIPE-FILE did or said, CHANGE called with how many pieces were written after each, LAST what
                 ;; the file held when the last was
                 (put-file path (format nil "~v@{~a~:*~}" 30000 "secret "))
                 (let ((pieces 0))
                   (handler-case (tuatara.io:wipe-file path :passes passes
                                                            :progress (lambda (done)
                                                                        (declare (ignore done))
                                                                        (setf last (alexandria:read-file-into-byte-vector
                                                                                    path))
                                                                        (funcall change (incf pieces))))
                     (tuatara.io:file-system-error (e) (princ-to-string e)))))
               (add () (append-to-file path "added words"))
               (cut (to) (sb-posix:truncate path to)))
        ;; added to for the first pieces
        (loop for (passes pieces) in '((1 1) (2 1) (1 5) (3 14))
              do (is eq t (wiped passes (lambda (n) (when (<= n pieces) (add)))) "~d ~d" passes pieces)
                 (false (probe-file path))
                 (is = (+ size (* 11 pieces)) (length last) "~d ~d" passes pieces)
                 (false (search (octets-of "added words") last) "~d ~d" passes pieces))
        ;; added to without end
        (true (search "goes on adding to it" (princ-to-string (wiped 1 (lambda (n) (declare (ignore n)) (add))))))
        (true (probe-file path))
        ;; cut short in the first pass, to nothing and to a part; and what was added cut off again in the second
        (dolist (to '(0 70000))
          (true (search "cut it short" (princ-to-string (wiped 2 (lambda (n) (when (= n 1) (cut to)))))) "~d" to)
          (true (probe-file path)))
        (true (search "cut it short" (princ-to-string (wiped 2 (lambda (n) (case n (4 (add)) (5 (cut size))))))))
        (true (probe-file path))
        ;; cut short once all of it is overwritten: nothing left to be read
        (is eq t (wiped 2 (lambda (n) (when (= n 6) (cut 70000)))))
        ;; and then added to again: that is overwritten too
        (is eq t (wiped 2 (lambda (n) (case n (5 (cut 100)) (6 (add))))))
        (false (search (octets-of "added words") last))
        ;; a person is told that it is not wiped
        (put-file path "secret")
        (with-messages-said (said)
          (sb-int:encapsulate 'tuatara.io:wipe-file 'added-to
                              (lambda (function file &rest keys)
                                (apply function file :progress (lambda (done) (declare (ignore done)) (add)) keys)))
          (unwind-protect
               (auto-save-session (list (list :until (lambda () (tuatara.defaults::start-wiping (list path)) t))
                                        (list :until (lambda () (not (wiping-p))) 20)))
            (sb-int:unencapsulate 'tuatara.io:wipe-file 'added-to))
          (true (search "Could not wipe: " (said)) "~a" (said))
          (true (search "goes on adding to it" (said)) "~a" (said))
          (false (search "Wiped" (said)) "~a" (said)))
        (true (probe-file path))))))

(define-test (wipe links-and-changes-meanwhile)
  ;; what a link leads to and a file with a second name keep their text; a file put in the place of the one being
  ;; wiped is kept, and that is said; a second name given meanwhile leads to nothing of the text
  (with-test-directory (dir)
    (flet ((at (name) (namestring (merge-pathnames name dir))))
      (put-file (at "kept.txt") "kept words")
      (sb-posix:symlink (at "kept.txt") (at "link.txt"))
      (fail (tuatara.io:wipe-file (at "link.txt")) tuatara.io:file-system-error)
      (is string= "kept words" (file-text (at "kept.txt")))
      (sb-posix:unlink (at "link.txt"))
      (sb-posix:link (at "kept.txt") (at "second.txt"))
      (fail (tuatara.io:wipe-file (at "kept.txt")) tuatara.io:file-system-error)
      (fail (tuatara.io:wipe-file (at "second.txt")) tuatara.io:file-system-error)
      (is string= "kept words" (file-text (at "second.txt")))
      (sb-posix:unlink (at "second.txt"))
      (put-file (at "secret.txt") "secret words")
      (true (search "its name was given to another file meanwhile"
                    (handler-case (progn (tuatara.io:wipe-file (at "secret.txt")
                                                               :progress (lambda (done)
                                                                           (declare (ignore done))
                                                                           (sb-posix:rename (at "kept.txt")
                                                                                            (at "secret.txt"))))
                                         "")
                      (tuatara.io:file-system-error (e) (princ-to-string e)))))
      (is string= "kept words" (file-text (at "secret.txt")))
      (is equal '("secret.txt") (directory-names dir))
      (tuatara.io:wipe-file (at "secret.txt") :progress (lambda (done)
                                                          (declare (ignore done))
                                                          (sb-posix:link (at "secret.txt") (at "second.txt"))))
      (is string= "" (file-text (at "second.txt")))
      (is equal '("second.txt") (directory-names dir)))))

(define-test (wipe the-command)
  (with-test-directory (dir)
    (let ((plain (namestring (merge-pathnames "notes.txt" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "notes to wipe" plain)
      ;; no: kept
      (multiple-value-bind (f editor)
          (auto-save-session (list (format nil "M-x w i p e - f i l e RET C-a C-k ~a C-j" (rimu-typed plain))
                                   (list :wait 0.2) "n RET"))
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Wipe notes.txt for good? (y or n, then RET)"))
        (true (tuatara.frontend.fake:fake-frame-showing
               f (format nil "Wiping cannot promise all is gone: ~a." (tuatara.defaults::wipe-caveat (list plain))))))
      (true (probe-file plain))
      ;; yes: gone
      (multiple-value-bind (f editor)
          (auto-save-session (list (format nil "M-x w i p e - f i l e RET C-a C-k ~a C-j" (rimu-typed plain)) "y RET"
                                   (list :until (lambda () (not (wiping-p))))))
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Wiped: notes.txt")))
      (false (probe-file plain)))))

(define-test (wipe auto-saved-changes-too)
  ;; the auto-saved copy of a file's changes holds its text: it is wiped with the file, its kept name too, and
  ;; the question says so
  (with-test-directory (dir)
    (with-test-directory (copies)
      (let* ((tuatara-user:*auto-save-directory* (namestring copies))
             (long (namestring (merge-pathnames (format nil "~a.txt" (make-string 240 :initial-element #\n)) dir)))
             (copy (tuatara.defaults::auto-save-path long))
             (path (concatenate 'string copy ".path"))
             (wiped '()))
        (put-file long "secret")
        (false (tuatara.defaults::wipe-copies-words (list long)))
        (tuatara.io:ensure-private-directory (tuatara.defaults::auto-save-directory))
        (put-file copy "secret changed")
        (put-file path long)
        (true (search "Auto-saved changes" (tuatara.defaults::wipe-copies-words (list long))))
        (sb-int:encapsulate 'tuatara.io:wipe-file 'noted
                            (lambda (function file &rest arguments)
                              (push file wiped)
                              (apply function file arguments)))
        (unwind-protect
             (auto-save-session (list (list :until (lambda () (tuatara.defaults::start-wiping (list long)) t))
                                      (list :until (lambda () (not (wiping-p))) 20)))
          (sb-int:unencapsulate 'tuatara.io:wipe-file 'noted))
        (is equal (list long copy path) (reverse wiped))
        (dolist (file (list long copy path)) (false (probe-file file)))))))

(define-test (wipe open-changes-said-to-be-copied-again)
  ;; a file open with changes not saved: they are auto-saved again once it is wiped, which the question and the
  ;; words after it say
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let ((path (tuatara.io:native (tuatara.buffer:buffer-file b))) (name (tuatara.buffer:buffer-name b)))
        (let ((words (tuatara.defaults::wipe-copies-words (list path))))
          (true (search (format nil "auto-saved again after: ~a" name) words) "~a" words))
        (with-messages-said (said)
          (auto-save-session (list (list :until (lambda () (tuatara.defaults::start-wiping (list path)) t))
                                   (list :until (lambda () (not (wiping-p))) 20)))
          (false (probe-file path))
          (true (search (format nil "The changes not saved of ~a are auto-saved again" name) (said))))))))

(define-test (wipe many-asked-in-short)
  ;; ten files marked in a list: the question names how many, the names and the caveat are beside it
  (with-test-directory (dir)
    (dotimes (i 10)
      (alexandria:write-string-into-file "x" (merge-pathnames (format nil "file-~d.txt" i) dir)))
    (let ((f (rimu-session dir "t g w n RET" :width 120 :height 40)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Wipe 10 files for good? (y or n, then RET)"))
      (true (tuatara.frontend.fake:fake-frame-showing f "file-7.txt"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Wiping cannot promise all is gone"))
      (false (tuatara.frontend.fake:fake-frame-showing f "for good? (an SSD"))
      (dotimes (i 10)
        (true (probe-file (merge-pathnames (format nil "file-~d.txt" i) dir)))))
    (rimu-forget)))

(define-test (wipe names-asked-about-written-out)
  ;; a newline or a character turning the text's direction in a name is written out in the question's details,
  ;; so that the list of names is what it seems
  (let ((asked nil))
    (sb-int:encapsulate 'tuatara.defaults::wipe-question 'noted
                        (lambda (function question caveat &optional details)
                          (declare (ignore function caveat))
                          (setf asked (format nil "~a~%~a" question details))
                          nil))
    (unwind-protect
         (progn
           ;; one alone, named in the question itself
           (tuatara.defaults::confirm-wipe (list (format nil "/nowhere/a~%b.txt")))
           (true (search "Wipe a^Jb.txt for good?" asked) "~a" asked)
           (tuatara.defaults::confirm-wipe (list "/nowhere/plain.txt" (format nil "/nowhere/a~%b.txt")
                                                 (format nil "/nowhere/c~ctxt.exe" (code-char #x202e)))))
      (sb-int:unencapsulate 'tuatara.defaults::wipe-question 'noted))
    (true (search "plain.txt" asked))
    (true (search (format nil "/a^Jb.txt~%") asked))
    (true (search "/c<202E>txt.exe" asked))
    (false (search (format nil "a~%b") asked))
    (false (find (code-char #x202e) asked))))

(define-test (wipe wiping-in-rimu)
  ;; g w on a file of a list: asked, then wiped
  (with-rimu-tree (dir)
    (let ((file (namestring (merge-pathnames "text.txt" dir))))
      (true (probe-file file))
      (let ((f (rimu-session dir (format nil "g f ~a RET g w y RET" (rimu-typed "text.txt")) :width 120)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Wipe text.txt for good?")))
      (loop repeat 100 while (probe-file file) do (sleep 0.05))
      (false (probe-file file))
      (rimu-forget))))

(define-test (wipe after-encrypting)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (gpg-test-key)
          (flet ((encrypting (path keys)
                   (auto-save-session (append (list (format nil
                                                            "M-x g p g - e n c r y p t - f i l e RET C-a C-k ~a C-j"
                                                            (rimu-typed path))
                                                    ;; the question once the keys are listed
                                                    (list :until (lambda ()
                                                                   (notany #'tuatara.defaults::gpg-job-p
                                                                           tuatara.runtime:*jobs*))))
                                              keys
                                              (list (list :until (lambda () (not (wiping-p)))) (list :wait 0.3)
                                                    (list :until (lambda () (not (wiping-p)))))))))
            ;; to a key: wiped once said, no passphrase asked
            (let ((plain (namestring (merge-pathnames "keyed.txt" dir))))
              (alexandria:write-string-into-file "keyed words" plain)
              (let ((f (encrypting plain (list "C-n C-n RET RET" (list :until (lambda () (not (wiping-p)))) "y RET"))))
                (true (tuatara.frontend.fake:fake-frame-showing f "Wiped: keyed.txt")))
              (false (probe-file plain))
              (is string= "keyed words" (gpg-test-plain (concatenate 'string plain ".gpg"))))
            ;; with a passphrase: a wrong one asked again keeps the file
            (let ((plain (namestring (merge-pathnames "pass.txt" dir))))
              (alexandria:write-string-into-file "pass words" plain)
              (let ((f (encrypting plain
                                   (list "C-n RET RET" "p w RET p w RET" (list :until (lambda () (not (wiping-p))))
                                         "y RET" "w r o n g RET"))))
                (true (tuatara.frontend.fake:fake-frame-showing f "pass.txt is not wiped: the passphrase given does not open pass.txt.gpg")))
              (true (probe-file plain))
              (is string= "pass words" (gpg-test-plain (concatenate 'string plain ".gpg") :passphrase "pw"))
              ;; the right one: wiped
              (sb-posix:unlink (concatenate 'string plain ".gpg"))
              (let ((f (encrypting plain
                                   (list "C-n RET RET" "p w RET p w RET" (list :until (lambda () (not (wiping-p))))
                                         "y RET" "p w RET"))))
                (true (tuatara.frontend.fake:fake-frame-showing
                       f "The passphrase again, to check it opens what is made"))
                (true (tuatara.frontend.fake:fake-frame-showing f "Wiped: pass.txt")))
              (false (probe-file plain)))
            ;; the list of keys gone once used, nothing left waiting in it
            (false (tuatara.buffer:find-buffer "*Encryption keys*")))))))

(define-test (wipe gpg-lock)
  (if (null (tuatara.defaults::gpgconf-path))
      (skip "gpgconf is not installed here" (true nil))
      (multiple-value-bind (f editor)
          (auto-save-session (list "M-x g p g - l o c k RET"
                                   (list :until (lambda () (notany #'tuatara.defaults::gpg-job-p
                                                                   tuatara.runtime:*jobs*)))))
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "gpg-agent has forgotten the passphrases it kept")))))

(define-test (wipe original-changed-since-it-was-encrypted)
  ;; the original is wiped only while it is the very file gpg read: one written to since keeps what was added,
  ;; and one gpg did not read whole is left alone
  (with-test-directory (dir)
    (let* ((plain (namestring (put-file (merge-pathnames "notes.txt" dir) "first words")))
           (read (tuatara.io:path-stamp plain)))
      (flet ((wipe (read)
               (tuatara.defaults::wipe-original plain (concatenate 'string plain ".gpg") '(:keys ("k")) read)
               (tuatara.runtime:wait-until (lambda () (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))
                                           10)))
        (wipe nil)
        (is string= "first words" (file-text plain))
        (put-file plain "first words and more")
        (wipe read)
        (is string= "first words and more" (file-text plain))
        (wipe (tuatara.io:path-stamp plain))
        (false (probe-file plain))))))

(define-test (wipe checked-text-not-left-in-memory)
  ;; the text an original is compared with is overwritten though the file cannot be examined
  (with-test-directory (dir)
    (let ((text (octets-of "secret words")))
      (let ((job (tuatara.defaults::start-wiping (list (namestring (merge-pathnames "gone.txt" dir))) :same-as text)))
        (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10)
        (true (every #'zerop text))))))

(define-test (wipe file-put-in-its-place-after-the-check)
  ;; a file put in the place of the one compared, once compared: it is not wiped
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "gone.txt" dir)))
           (other (namestring (merge-pathnames "other.txt" dir)))
           (swapped nil))
      (put-file path "secret words")
      (put-file other "another file")
      (sb-int:encapsulate 'tuatara.io:path-size 'swap
                          (lambda (function file &rest keys)
                            (when (and (not swapped) (string= file path))
                              (setf swapped t)
                              (rename-file other path))
                            (apply function file keys)))
      (unwind-protect
           (let ((job (tuatara.defaults::start-wiping (list path) :same-as (octets-of "secret words"))))
             (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10)
             (true swapped)
             (is string= "another file" (file-text path)))
        (sb-int:unencapsulate 'tuatara.io:path-size 'swap)))))

(define-test (wipe another-file-given-the-name-as-it-is-renamed)
  ;; a file another program puts there between the last look and the renaming has its own name again; when that is taken
  ;; too by then, where it is now is said
  (dolist (taken '(nil t))
    (with-test-directory (dir)
      (let* ((path (namestring (merge-pathnames "secret.txt" dir))) (calls 0)
             (rename (fdefinition 'tuatara.io::rename-without-replacing)))
        (put-file path "secret words")
        (put-file (merge-pathnames "other.txt" dir) "another file")
        (let ((said (with-functions-replaced
                        ((tuatara.io::rename-without-replacing
                          (lambda (&rest arguments)
                            (case (incf calls)
                              (1 (sb-posix:rename (namestring (merge-pathnames "other.txt" dir)) path))
                              (2 (when taken (put-file path "a third"))))
                            (apply rename arguments))))
                      (handler-case (progn (tuatara.io:wipe-file path) "")
                        (tuatara.io:file-system-error (e) (princ-to-string e))))))
          (true (search "given to another file meanwhile" said) "~a" said)
          (if taken
              (let ((hidden (find-if (lambda (name) (search name said)) (remove "secret.txt" (directory-names dir)
                                                                                :test #'string=))))
                (is = 2 (length (directory-names dir)))
                (is string= "a third" (file-text path))
                (is string= "another file" (file-text (merge-pathnames hidden dir))))
              (progn (is equal '("secret.txt") (directory-names dir))
                     (is string= "another file" (file-text path)))))))))
