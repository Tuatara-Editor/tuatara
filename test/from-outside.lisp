;;;; test/from-outside.lisp --- What is remembered as come from outside, by several operations at once.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test from-outside)

(defun outside-pairs (root from to names)
  "Pairs for an operation on NAMES in the directory FROM to TO, both below ROOT; no new names when TO is NIL."
  (loop for name in names
        collect (cons (format nil "~a~a/~a" root from name) (and to (format nil "~a~a/~a" root to name)))))

(defun run-on-pairs (verb pairs &key cancel replace)
  "Do VERB to PAIRS as rimu does, on this thread; the operation."
  (let ((operation (tuatara.defaults::make-rimu-operation verb pairs nil nil nil)))
    (when cancel (setf (tuatara.defaults::rimu-operation-cancel operation) cancel))
    (tuatara.defaults::rimu-operate operation pairs :replace replace)
    operation))

(defmacro with-outside-tree ((root at) &body body)
  "Run BODY with ROOT a new directory, dl/ in it the only directory of untrusted files, a trash and a list of files from
outside of its own, and AT a function giving the path of a name below ROOT."
  `(with-fresh-state
     (with-operations-tree (tree)
       (let* ((,root (tuatara.io:native tree))
              (tuatara-user:*untrusted-directories* (list (concatenate 'string ,root "dl/"))))
         (flet ((,at (name) (concatenate 'string ,root name)))
           (declare (ignorable #',at))
           (dolist (name '("dl/x" "out/x" "in/x")) (ensure-directories-exist (,at name)))
           ,@body)))))

(defun untrusted-p (path)
  "T or NIL, as the file at PATH is untrusted."
  (and (tuatara.defaults::untrusted-path-p path) t))

(defun in-the-list (root)
  "The places below ROOT in the file of what is remembered as from outside, once it is written, sorted."
  (tuatara.defaults::finish-state-list tuatara.defaults::*from-outside*)
  (let ((real (concatenate 'string (tuatara.io:real-path (string-right-trim "/" root)) "/")))
    (sort (loop for place in (kept-from-outside-on-disk)
                when (uiop:string-prefix-p real place) collect (subseq place (length real)))
          #'string<)))

(defun call-with-another-session (function)
  "Call FUNCTION with a list of files from outside of its own, as another session has it: the same file, nothing known
of what this one does with it."
  (let ((list (another-session tuatara.defaults::*from-outside*)))
    (sb-ext:atomic-push list (symbol-value 'tuatara.defaults::*state-lists*))
    (unwind-protect (let ((tuatara.defaults::*from-outside* list)
                          (tuatara.defaults::*outside-table* '(()))
                          (tuatara.defaults::*outside-directories* '(()))
                          (tuatara.defaults::*outside-places-unsettled* (list '())))
                      (funcall function))
      (tuatara.defaults::finish-state-list list)
      (sb-ext:atomic-update (symbol-value 'tuatara.defaults::*state-lists*) (lambda (lists) (remove list lists))))))

(define-test (from-outside stopped-and-begun-again)
  ;; a copy of six files stopped in the second, the same copy of the last four begun and done before the first ends, in
  ;; this session or another: what the second made stays untrusted, and what neither made leaves the list
  (dolist (session (list #'funcall #'call-with-another-session))
    (with-outside-tree (root at)
      (let* ((names '("f0" "f1" "f2" "f3" "f4" "f5")) (pairs (outside-pairs root "dl" "out" names))
             (cancel (list nil)) (second nil))
        (dolist (name names) (put-file (at (concatenate 'string "dl/" name)) "text"))
        (with-no-marks
          (sb-int:encapsulate 'tuatara.io:copy-path-tree 'meanwhile
                              (lambda (function from &rest arguments)
                                (when (and (null second) (search "/f1" from))
                                  (setf second t (car cancel) t)
                                  (sb-thread:join-thread
                                   (sb-thread:make-thread
                                    (let ((directories tuatara-user:*untrusted-directories*))
                                      (lambda ()
                                        (let ((tuatara-user:*untrusted-directories* directories))
                                          (funcall session (lambda () (run-on-pairs :copy (cddr pairs))))))))))
                                (apply function from arguments)))
          (unwind-protect (run-on-pairs :copy pairs :cancel cancel)
            (sb-int:unencapsulate 'tuatara.io:copy-path-tree 'meanwhile)))
        (is equal '("f0" "f2" "f3" "f4" "f5" "x") (sort (cons "x" (directory-names (at "out/"))) #'string<))
        (dolist (name '("f0" "f2" "f3" "f4" "f5"))
          (true (untrusted-p (at (concatenate 'string "out/" name))) name))
        (is equal '("out/f0" "out/f2" "out/f3" "out/f4" "out/f5") (in-the-list root))))))

(define-test (from-outside taken-out-once-nobody-uses-the-list)
  ;; what an operation did not make stays in the list while another uses it, and leaves it with the next that ends
  (with-outside-tree (root at)
    (dolist (name '("a" "b" "c")) (put-file (at (concatenate 'string "dl/" name)) "text"))
    (put-file (at "out/a") "mine")
    (let ((use (tuatara.defaults::open-outside-lock "use" :shared t)))
      (with-no-marks (run-on-pairs :copy (outside-pairs root "dl" "out" '("a" "b"))))
      (is equal '("out/a" "out/b") (in-the-list root))
      (sb-posix:close use))
    (with-no-marks (run-on-pairs :copy (outside-pairs root "dl" "out" '("c"))))
    (is equal '("out/b" "out/c") (sort (union (in-the-list root) '()) #'string<))
    ;; the file of your own there all the time is yours
    (false (untrusted-p (at "out/a")))
    ;; with nothing left over, nothing is looked for
    (is equal '() (car tuatara.defaults::*outside-places-unsettled*))))

(define-test (from-outside stays-in-doubt)
  ;; a copy stopped: the entry of what it did not make stays when the directory is another than it was, as with a drive
  ;; pulled out, and when a file came there from elsewhere meanwhile
  (dolist (case '(:drive :file))
    (with-outside-tree (root at)
      (dolist (name '("a" "b" "c")) (put-file (at (concatenate 'string "dl/" name)) "text"))
      (let ((cancel (list nil)))
        (with-no-marks
          (sb-int:encapsulate 'tuatara.io:copy-path-tree 'meanwhile
                              (lambda (function from &rest arguments)
                                (when (search "/b" from)
                                  (setf (car cancel) t)
                                  (cond ((eq case :file) (put-file (at "out/c") "another's"))
                                        (t (sb-posix:rename (at "out") (at "drive"))
                                           (ensure-directories-exist (at "out/")))))
                                (apply function from arguments)))
          (unwind-protect (run-on-pairs :copy (outside-pairs root "dl" "out" '("a" "b" "c")) :cancel cancel)
            (sb-int:unencapsulate 'tuatara.io:copy-path-tree 'meanwhile))))
      (is equal (if (eq case :drive) '("out/a" "out/b" "out/c") '("out/a" "out/c")) (in-the-list root)))))

(define-test (from-outside waits-for-what-another-has-put)
  ;; a place another operation of this session has put in the list, not on the disk yet, is waited for all the same
  (with-outside-tree (root at)
    (put-file (at "dl/a") "text")
    (with-no-marks
      (let ((start-state-writer (constantly nil)))
        (with-functions-replaced ((tuatara.defaults::start-state-writer start-state-writer))
          (tuatara.defaults::state-list-put
           tuatara.defaults::*from-outside*
           (list (concatenate 'string (tuatara.defaults::place-kept-from-outside (at "out/a")) "/")))))
      (is equal '() (call-looking-at-names (lambda () (run-on-pairs :copy (outside-pairs root "dl" "out" '("a")))))))))

(define-test (from-outside replaced-files-are-your-own)
  ;; files of your own replaced by some from outside are in the trash as your own, where marks are kept and where not,
  ;; a link among them too, and are so once put back; what a link leads to is never written on
  (dolist (marks '(t nil))
    (with-outside-tree (root at)
      (let ((names '("link" "f1" "f2" "d")))
        (dolist (name '("f1" "f2" "d/k"))
          (put-file (ensure-directories-exist (at (concatenate 'string "dl/" name))) "from outside")
          (put-file (ensure-directories-exist (at (concatenate 'string "out/" name))) "mine"))
        (put-file (at "in/led-to") "mine")
        (sb-posix:symlink "nowhere" (at "dl/link"))
        (sb-posix:symlink "../in/led-to" (at "out/link"))
        ;; one within a directory from outside, remembered by itself
        (tuatara.defaults::remember-from-outside (list (tuatara.defaults::place-kept-from-outside (at "dl/d/k"))))
        (flet ((work () (run-on-pairs :copy (outside-pairs root "dl" "out" names) :replace t)))
          (is equal '() (tuatara.defaults::rimu-operation-failed (if marks (work) (with-no-marks (work))))))
        (let ((trash (at "data/Trash/files/")))
          (is equal '("d" "f1" "f2" "link") (sort (copy-list (directory-names trash)) #'string<))
          (dolist (name '("f1" "f2" "link" "d" "d/k"))
            (let ((path (concatenate 'string trash name)))
              (false (untrusted-p path) "~a in the trash, ~:[no ~;~]marks" name marks)
              (false (tuatara.io:path-xattr-p path tuatara.defaults::*origin-mark*) "~a" name))
            (true (untrusted-p (at (concatenate 'string "out/" name))) "~a, ~:[no ~;~]marks" name marks))
          (false (tuatara.io:path-xattr-p (at "in/led-to") tuatara.defaults::*origin-mark*))
          (false (untrusted-p (at "in/led-to")))
          (flet ((work () (run-on-pairs :restore (loop for name in names
                                                       collect (cons (concatenate 'string trash name)
                                                                     (at (concatenate 'string "in/" name)))))))
            (if marks (work) (with-no-marks (work))))
          (dolist (name '("f1" "f2" "link" "d" "d/k"))
            (false (untrusted-p (at (concatenate 'string "in/" name))) "~a put back" name)))))))

(define-test (from-outside many-to-the-trash-by-one-write)
  ;; files from outside put in the trash together are remembered there by one write, under the names they get, and one
  ;; of your own is not given a name of which something is remembered
  (with-outside-tree (root at)
    (dolist (name '("a" "b" "c")) (put-file (at (concatenate 'string "dl/" name)) "text"))
    (put-file (at "in/a") "mine")
    (with-no-marks
      (run-on-pairs :trash (outside-pairs root "in" nil '("a")))
      (multiple-value-bind (bare names writes)
          (call-looking-at-names (lambda () (run-on-pairs :trash (outside-pairs root "dl" nil '("a" "b" "c")))))
        (is equal '() bare)
        (is = 3 names)
        (is = 1 writes))
      (is equal '("data/Trash/files/a.2" "data/Trash/files/b" "data/Trash/files/c") (in-the-list root))
      ;; emptied, and one of your own called b
      (run-on-pairs :delete (loop for name in '("a" "a.2" "b" "c")
                                  append (list (list (at (format nil "data/Trash/files/~a" name)))
                                               (list (at (format nil "data/Trash/info/~a.trashinfo" name))))))
      (put-file (at "in/b") "mine")
      (run-on-pairs :trash (outside-pairs root "in" nil '("b"))))
    (is equal '("b.2") (directory-names (at "data/Trash/files/")))
    (false (untrusted-p (at "data/Trash/files/b.2")))))

(define-test (from-outside something-put-there-meanwhile)
  ;; a file of your own, or the directory holding it, replaced by one from outside while the file is copied: what is
  ;; made of it is untrusted, where marks are kept, there on the directory alone, and where not
  (dolist (marks '(t nil))
    (dolist (case '(("a" . "a") ("d" . "d/k")))
      (destructuring-bind (replaced . copied) case
        (with-outside-tree (root at)
          (dolist (place '("in/" "dl/"))
            (put-file (ensure-directories-exist (at (concatenate 'string place copied)))
                      (if (string= place "in/") "mine" "from outside")))
          (flet ((work ()
                   (let ((once nil))
                     (sb-int:encapsulate 'tuatara.io:copy-path-tree 'meanwhile
                                         (lambda (function from &rest arguments)
                                           (unless (shiftf once t)
                                             (let ((tuatara.defaults::*outside-names* nil))
                                               (run-on-pairs :copy (outside-pairs root "dl" "in" (list replaced))
                                                             :replace t)))
                                           (apply function from arguments)))
                     (unwind-protect
                          (run-on-pairs :copy (list (cons (at (concatenate 'string "in/" copied)) (at "out/new"))))
                       (sb-int:unencapsulate 'tuatara.io:copy-path-tree 'meanwhile)))))
            (if marks (work) (with-no-marks (work))))
          (is string= "from outside" (file-text (at "out/new")))
          (true (untrusted-p (at "out/new")) "~a, ~:[no ~;~]marks" copied marks))))))

(define-test (from-outside something-put-there-while-names-are-swapped)
  ;; a file from outside put in the place of the last of several renamed in two steps, once the first has gone, or in a
  ;; directory among them: it is untrusted under its new name, and yours is not
  (with-outside-tree (root at)
    (dolist (name '("in/a" "in/b" "in/d/k")) (put-file (ensure-directories-exist (at name)) "mine"))
    (put-file (at "dl/b") "from outside")
    (with-no-marks
      (let ((once nil))
        (sb-int:encapsulate 'tuatara.io:rename-path 'meanwhile
                            (lambda (function &rest arguments)
                              (multiple-value-prog1 (apply function arguments)
                                (unless (shiftf once t)
                                  (sb-thread:join-thread
                                   (sb-thread:make-thread
                                    (lambda ()
                                      (dolist (name '("in/b" "in/d/k"))
                                        (delete-file (at name))
                                        (tuatara.defaults::remember-from-outside
                                         (list (tuatara.defaults::place-kept-from-outside (at name))))
                                        (put-file (at name) "from outside")))))))))
        (unwind-protect (tuatara.defaults::rimu-rename-in-two-steps (at "in/") '(("a" . "b") ("b" . "c") ("d" . "e")))
          (sb-int:unencapsulate 'tuatara.io:rename-path 'meanwhile))))
    (is string= "from outside" (file-text (at "in/c")))
    (true (untrusted-p (at "in/c")))
    (is string= "from outside" (file-text (at "in/e/k")))
    (true (untrusted-p (at "in/e/k")))))

(defun names-held-p (&rest paths)
  "True when one of PATHS, or something in it, is being given its name now, in this session or another."
  (let ((lock (tuatara.defaults::open-outside-lock
               "names" :places (tuatara.defaults::name-lock-places
                                (mapcar #'tuatara.defaults::place-kept-from-outside paths))
                       :wait 0)))
    (if lock (progn (sb-posix:close lock) nil) t)))

(defmacro with-names-held ((&rest paths) &body body)
  "Run BODY while another holds the names PATHS, as one stopped in the midst of a rename does."
  (let ((lock (gensym "LOCK")))
    `(let ((,lock (tuatara.defaults::open-outside-lock
                   "names" :places (tuatara.defaults::name-lock-places
                                    (mapcar #'tuatara.defaults::place-kept-from-outside (list ,@paths))))))
       (unwind-protect (progn ,@body) (sb-posix:close ,lock)))))

(define-test (from-outside names-are-held-one-by-one)
  ;; one stopped, or on a drive that does not answer, is in the way of its own name, what is in it and the directories
  ;; it is in, and of nothing beside it
  (with-outside-tree (root at)
    (dolist (name '("in/d/k/f" "in/e/f")) (put-file (ensure-directories-exist (at name)) "mine"))
    (with-names-held ((at "in/d/k"))
      (is equal '(t t t t nil nil nil nil)
          (mapcar (lambda (name) (names-held-p (at name)))
                  '("in/d/k" "in/d/k/f" "in/d" "in" "in/d/kk" "in/d/j" "in/e" "out"))))
    (false (names-held-p (at "in/d/k")))))

(define-test (from-outside own-files-moved-while-a-drive-hangs)
  ;; a move stuck in its rename: files of your own moved elsewhere meanwhile, in one operation and on the editor's
  ;; thread, wait for nothing and stay yours
  (with-outside-tree (root at)
    (dolist (name '("in/stuck" "in/a" "in/b" "in/c")) (put-file (at name) "mine"))
    (let ((gate (sb-thread:make-semaphore)) (stuck (sb-thread:make-semaphore))
          (directories tuatara-user:*untrusted-directories*) (began 0))
      (sb-int:encapsulate 'tuatara.io::rename-checked 'hangs
                          (lambda (function from &rest arguments)
                            (when (search "/stuck" from)
                              (sb-thread:signal-semaphore stuck)
                              (sb-thread:wait-on-semaphore gate :timeout 60))
                            (apply function from arguments)))
      (let ((thread (sb-thread:make-thread
                     (lambda ()
                       (let ((tuatara-user:*untrusted-directories* directories))
                         (run-on-pairs :move (outside-pairs root "in" "out" '("stuck"))))))))
        (unwind-protect
             (progn
               (true (sb-thread:wait-on-semaphore stuck :timeout 30))
               (setf began (get-internal-real-time))
               (run-on-pairs :move (outside-pairs root "in" "out" '("a" "b")))
               (with-functions-replaced ((tuatara.runtime:host-waits-briefly-p (constantly t)))
                 (tuatara.defaults::rename-path-following (at "in/c") (at "out/c") :tell nil))
               (true (< (- (get-internal-real-time) began) (* 5 internal-time-units-per-second))))
          (sb-thread:signal-semaphore gate)
          (sb-thread:join-thread thread :default nil)
          (sb-int:unencapsulate 'tuatara.io::rename-checked 'hangs))))
    (dolist (name '("a" "b" "c" "stuck")) (false (untrusted-p (at (concatenate 'string "out/" name))) name))
    (is equal '() (in-the-list root))))

(define-test (from-outside names-another-holds-for-long)
  ;; the very names held by another: waited for once in an operation, and never on the editor's thread. The files are
  ;; untrusted until they are there and looked at, for the very moment after their rename too; then yours are yours, and
  ;; one replaced by one from outside just before its rename stays untrusted
  (with-outside-tree (root at)
    (dolist (editor '(nil t))
      (let ((names '("a" "b" "c")) (waits '()) (seen '()))
        (dolist (name names) (put-file (at (concatenate 'string "in/" name)) "mine"))
        (sb-int:encapsulate 'tuatara.runtime:lock-fd-places 'waits
                            (lambda (function fd places &key wait)
                              (push wait waits)
                              (funcall function fd places :wait 0)))
        (sb-int:encapsulate
         'tuatara.io::rename-checked 'looked-at
         (lambda (function from to &rest arguments)
           (when (string= from (at "in/b"))
             (delete-file (at "in/b"))
             (let ((tuatara.defaults::*outside-names* nil))
               (tuatara.defaults::remember-from-outside
                (list (tuatara.defaults::place-kept-from-outside (at "in/b")))))
             (put-file (at "in/b") "from outside"))
           (multiple-value-prog1 (apply function from to arguments)
             (push (let ((tuatara.defaults::*outside-names* nil)) (untrusted-p to)) seen))))
        (unwind-protect
             (flet ((work () (run-on-pairs :move (outside-pairs root "in" "out" names))))
               (with-no-marks
                 (with-names-held ((at "in/a") (at "in/b") (at "in/c"))
                   (setf waits '())
                   (if editor
                       (with-functions-replaced ((tuatara.runtime:host-waits-briefly-p (constantly t))) (work))
                       (work)))))
          (sb-int:unencapsulate 'tuatara.io::rename-checked 'looked-at)
          (sb-int:unencapsulate 'tuatara.runtime:lock-fd-places 'waits))
        (is equal (if editor '(0 0 0) '(12 0 0)) (reverse waits))
        (is equal '(t t t) seen)
        (is equal '(nil t nil)
            (mapcar (lambda (name) (untrusted-p (at (concatenate 'string "out/" name)))) names))
        (is equal '("in/b" "out/b") (in-the-list root))
        (dolist (name names) (delete-file (at (concatenate 'string "out/" name))))
        (tuatara.defaults::state-list-drop tuatara.defaults::*from-outside*
                                           (copy-list (tuatara.defaults::state-list-entries
                                                       tuatara.defaults::*from-outside*)))))))

(define-test (from-outside own-files-moved-while-the-list-is-looked-through)
  ;; one stuck while it takes entries out has the list to itself: files of your own are moved without waiting for it,
  ;; and those from outside wait for it once in an operation, and are untrusted
  (with-outside-tree (root at)
    (let ((names '("a" "b" "c")) (waits '()))
      (dolist (name names)
        (put-file (at (concatenate 'string "in/" name)) "mine")
        (put-file (at (concatenate 'string "dl/x" name)) "from outside"))
      (flet ((waits-of (verb from names)
               (setf waits '())
               (run-on-pairs verb (outside-pairs root from "out" names))
               (remove 0 waits))
             (untrusted-of (names)
               (mapcar (lambda (name) (untrusted-p (at (concatenate 'string "out/" name)))) names)))
        (let ((lock (tuatara.defaults::open-outside-lock "use")) (others '("xa" "xb" "xc")))
          (sb-int:encapsulate 'tuatara.io:open-lock-file 'waits
                              (lambda (function path &rest arguments &key (wait 0) &allow-other-keys)
                                (cond ((search ".use.lock" path)
                                       (push wait waits)
                                       (apply function path :wait 0 arguments))
                                      (t (apply function path arguments)))))
          (unwind-protect
               (with-no-marks
                 (is equal '() (waits-of :move "in" names))
                 (is equal '(nil nil nil) (untrusted-of names))
                 (is equal '(12) (waits-of :copy "dl" others))
                 (is equal '(t t t) (untrusted-of others)))
            (sb-int:unencapsulate 'tuatara.io:open-lock-file 'waits)
            (sb-posix:close lock)))))))

(define-test (from-outside own-files-in-the-place-of-some-from-outside)
  ;; files of your own put over some from outside, by a copy or a move, are yours, and those they replaced are untrusted
  ;; in the trash; one from outside among them is not yours, nor one whose name another file has taken since
  (dolist (verb '(:copy :move))
    (with-outside-tree (root at)
      (let ((names '("a" "b" "c" "d")))
        (dolist (name '("a" "b" "d")) (put-file (at (concatenate 'string "in/" name)) "mine"))
        (dolist (name names) (put-file (at (concatenate 'string "dl/" name)) "from outside"))
        (with-no-marks
          (run-on-pairs :copy (outside-pairs root "dl" "out" names))
          (run-on-pairs :copy (outside-pairs root "dl" "in" '("c")))
          (sb-int:encapsulate 'tuatara.defaults::end-outside-names 'meanwhile
                              (lambda (function names)
                                (delete-file (at "out/d"))
                                (put-file (at "out/d") "another's")
                                (funcall function names)))
          (unwind-protect (run-on-pairs verb (outside-pairs root "in" "out" names) :replace t)
            (sb-int:unencapsulate 'tuatara.defaults::end-outside-names 'meanwhile)))
        (is equal '(nil nil t t) (mapcar (lambda (name) (untrusted-p (at (concatenate 'string "out/" name)))) names))
        (dolist (name names)
          (let ((path (at (concatenate 'string "data/Trash/files/" name))))
            (is string= "from outside" (file-text path))
            (true (untrusted-p path) name)))))))

(define-test (from-outside anothers-file-at-the-name-of-your-own)
  ;; a file of your own copied or moved to where one from outside was: another operation puts one from outside there
  ;; first, and yours does not come, or puts one over yours at once: what stands there is not taken for yours. Nor when
  ;; the two are as long, or a drive tells no two files apart
  (loop for (verb first alike) in '((:copy t nil) (:copy nil nil) (:move t nil) (:move nil nil) (:copy t t)) do
    (with-outside-tree (root at)
      (dolist (name '("dl/a" "dl/k/a")) (put-file (ensure-directories-exist (at name)) "from outside"))
      (put-file (at "in/a") "mine, always")
      (with-no-marks
        (run-on-pairs :copy (outside-pairs root "dl" "out" '("a")))
        (when alike
          (sb-int:encapsulate 'tuatara.io:same-content-p 'alike
                              (lambda (function a b) (declare (ignore function)) (and a b t))))
        (let ((function (if (eq verb :move) 'tuatara.io:move-path 'tuatara.io:copy-path-tree)) (once nil))
          (sb-int:encapsulate
           function 'another
           (lambda (function from to &rest arguments)
             (cond ((shiftf once t) (apply function from to arguments))
                   (first (call-with-another-session
                           (lambda ()
                             (let ((tuatara.defaults::*outside-names* nil))
                               (run-on-pairs :copy (outside-pairs root "dl/k" "out" '("a"))))))
                          (apply function from to arguments))
                   (t (multiple-value-prog1 (apply function from to arguments)
                        (delete-file to)
                        (put-file to "from outside"))))))
          (unwind-protect
               (let ((failed (tuatara.defaults::rimu-operation-failed
                              (run-on-pairs verb (outside-pairs root "in" "out" '("a")) :replace t))))
                 (is eq first (and failed t)))
            (sb-int:unencapsulate function 'another)
            (sb-int:unencapsulate 'tuatara.io:same-content-p 'alike))))
      (is string= "from outside" (file-text (at "out/a")))
      (true (untrusted-p (at "out/a")) "~a, the other ~:[after~;before~]" verb first)
      (is equal t (and (member "out/a" (in-the-list root) :test #'string=) t)))))

(define-test (from-outside renamed-while-entries-are-taken-out)
  ;; on the editor's thread a file from outside is not given a name while another session has the list to itself, for
  ;; the entry counted on may be just going: it is said, nothing is renamed, and a try later does it. What is made
  ;; together with it is looked through all the same
  (with-outside-tree (root at)
    (dolist (name '("dl/a" "dl/b" "in/k/f")) (put-file (ensure-directories-exist (at name)) "from outside"))
    (with-no-marks
      (tuatara.defaults::remember-from-outside
       (mapcar (lambda (name) (tuatara.defaults::place-kept-from-outside (at name))) '("in/k/f" "out/a")))
      (with-functions-replaced ((tuatara.runtime:host-waits-briefly-p (constantly t)))
        (let ((lock (tuatara.defaults::open-outside-lock "use")) (began (get-internal-real-time)))
          (true lock)
          (true (search "try again"
                        (handler-case (tuatara.defaults::rename-path-following (at "dl/a") (at "out/a") :tell nil)
                          (tuatara.io:file-system-error (e) (princ-to-string e)))))
          (true (< (- (get-internal-real-time) began) (* 2 internal-time-units-per-second)))
          (false (probe-file (at "out/a")))
          (is string= "from outside" (file-text (at "dl/a")))
          (sb-int:encapsulate 'tuatara.io:move-path 'let-go
                              (lambda (function from &rest arguments)
                                (when (and lock (search "/in/k" from)) (sb-posix:close (shiftf lock nil)))
                                (apply function from arguments)))
          (unwind-protect
               (let ((failed (tuatara.defaults::rimu-operation-failed
                              (run-on-pairs :move (list (cons (at "dl/b") (at "out/b"))
                                                        (cons (at "in/k") (at "out/k")))))))
                 (is = 1 (length failed)))
            (sb-int:unencapsulate 'tuatara.io:move-path 'let-go)
            (when lock (sb-posix:close lock))))
        (false (probe-file (at "out/b")))
        (true (untrusted-p (at "out/k/f")))
        (tuatara.defaults::rename-path-following (at "dl/a") (at "out/a") :tell nil)
        (true (untrusted-p (at "out/a")))))))

(define-test (from-outside made-while-entries-are-taken-out)
  ;; a job that could not have the list, and whose file comes to a name as its entry goes: the one taking entries out
  ;; looks at the name again and puts it back; and the job itself, done after that look, remembers it again
  (with-outside-tree (root at)
    (put-file (at "dl/a") "from outside")
    (put-file (at "in/a") "mine")
    (let ((place (tuatara.defaults::place-kept-from-outside (at "out/a"))))
      (dolist (there '(nil t))
        (when there (put-file (at "out/a") "mine"))
        (let ((noted (tuatara.defaults::noted-outside-place place nil)))
          (tuatara.defaults::remember-from-outside (list place))
          (sb-int:encapsulate 'tuatara.defaults::state-list-drop 'meanwhile
                              (lambda (function &rest arguments)
                                (when there (delete-file (at "out/a")))
                                (put-file (at "out/a") "from outside")
                                (apply function arguments)))
          (unwind-protect (tuatara.defaults::settle-outside-places (list noted))
            (sb-int:unencapsulate 'tuatara.defaults::state-list-drop 'meanwhile))
          (true (untrusted-p (at "out/a")))
          (is equal '("out/a") (in-the-list root))
          (delete-file (at "out/a"))))
      (let ((lock (tuatara.defaults::open-outside-lock "use")))
        (sb-int:encapsulate 'tuatara.io:open-lock-file 'at-once
                            (lambda (function path &rest arguments)
                              (apply function path :wait 0 arguments)))
        (sb-int:encapsulate 'tuatara.io::rename-checked 'dropped
                            (lambda (function from to &rest arguments)
                              (tuatara.defaults::state-list-drop tuatara.defaults::*from-outside*
                                                                 (list (tuatara.io:slash-ended place)))
                              (tuatara.defaults::finish-state-list tuatara.defaults::*from-outside*)
                              (apply function from to arguments)))
        (unwind-protect (with-no-marks (run-on-pairs :copy (outside-pairs root "dl" "out" '("a"))))
          (sb-int:unencapsulate 'tuatara.io::rename-checked 'dropped)
          (sb-int:unencapsulate 'tuatara.io:open-lock-file 'at-once)
          (sb-posix:close lock)))
      (is string= "from outside" (file-text (at "out/a")))
      (true (untrusted-p (at "out/a")))
      (is equal '("out/a") (in-the-list root)))))

(define-test (from-outside lock-files-that-cannot-be-opened)
  ;; a directory in the place of a lock file: *Messages* says so, once, and files from outside are untrusted
  (with-outside-tree (root at)
    (dolist (name '("dl/a" "dl/b")) (put-file (at name) "from outside"))
    (dolist (kind '("use" "names"))
      (let ((lock (format nil "~a.~a.lock"
                          (tuatara.defaults::state-list-path tuatara.defaults::*from-outside*) kind)))
        (ignore-errors (delete-file lock))
        (ensure-directories-exist (concatenate 'string lock "/"))))
    (let ((tuatara.defaults::*outside-lock-said* nil))
      (with-messages-said (said)
        (with-no-marks (run-on-pairs :copy (outside-pairs root "dl" "out" '("a" "b"))))
        (let ((at (search "may stay untrusted until it can be opened" (said))))
          (true at)
          (false (and at (search "may stay untrusted until it can be opened" (said) :start2 (1+ at)))))))
    (dolist (name '("out/a" "out/b")) (true (untrusted-p (at name)) name))))

(define-test (from-outside put-back-between-two-renames)
  ;; a rename in two steps that puts a file from outside back under its old name does not take it for one of your own,
  ;; though another of the files was to have that name; nor is what stands for a directory taken out
  (with-outside-tree (root at)
    (put-file (at "dl/a") "from outside")
    (put-file (ensure-directories-exist (at "in/own/f")) "mine")
    (put-file (ensure-directories-exist (at "dl/k/f")) "from outside")
    (with-no-marks
      (run-on-pairs :copy (outside-pairs root "dl" "in" '("a" "k")))
      (tuatara.defaults::rimu-rename-in-two-steps (at "in/") '(("a" . "b") ("gone" . "a")))
      (is string= "from outside" (file-text (at "in/a")))
      (true (untrusted-p (at "in/a")))
      (run-on-pairs :move (list (cons (at "in/own") (at "in/k"))) :replace t)
      (is string= "mine" (file-text (at "in/k/f")))
      (true (untrusted-p (at "in/k/f"))))))

(define-test (from-outside from-outside-only-while-it-was-copied)
  ;; a file of your own replaced by one from outside as it is copied, and by one of your own again before the copy has
  ;; its name: the copy holds what came from outside, and is untrusted, though the file copied is yours
  (loop for (use names) in '((t t) (nil t) (nil nil)) do
    (with-outside-tree (root at)
      (put-file (at "dl/a") "from outside")
      (dolist (name '("in/a" "in/k/a")) (put-file (ensure-directories-exist (at name)) "mine"))
      (flet ((meanwhile (from)
               (let ((tuatara.defaults::*outside-names* nil))
                 (run-on-pairs :copy (list (cons (at from) (at "in/a"))) :replace t))))
        (with-no-marks
          (let ((once nil))
            (sb-int:encapsulate 'tuatara.io:copy-path-tree 'meanwhile
                                (lambda (function from to &rest arguments &key naming &allow-other-keys)
                                  (cond ((shiftf once t) (apply function from to arguments))
                                        (t (unless use
                                             (let ((names tuatara.defaults::*outside-names*))
                                               (setf (tuatara.defaults::outside-names-whole names) nil)
                                               (sb-posix:close
                                                (shiftf (tuatara.defaults::outside-names-use names) nil))))
                                           (meanwhile "dl/a")
                                           (apply function from to :naming (lambda (now name)
                                                                             (meanwhile "in/k/a")
                                                                             (funcall naming now name))
                                                                  arguments)))))
            (sb-int:encapsulate 'tuatara.runtime:lock-fd-places 'at-once
                                (lambda (function fd places &key wait)
                                  (declare (ignore wait))
                                  (funcall function fd places :wait 0)))
            (unwind-protect (flet ((copy () (run-on-pairs :copy (outside-pairs root "in" "out" '("a")))))
                              (if names (copy) (with-names-held ((at "out/a")) (copy))))
              (sb-int:unencapsulate 'tuatara.runtime:lock-fd-places 'at-once)
              (sb-int:unencapsulate 'tuatara.io:copy-path-tree 'meanwhile)))))
      (is string= "mine" (file-text (at "in/a")))
      (is string= "from outside" (file-text (at "out/a")))
      (true (untrusted-p (at "out/a")) "~:[without~;with~] the list held in use, ~:[without~;with~] the names"
            use names))))

(define-test (from-outside foreseen-in-the-trash)
  ;; what files replace is foreseen in the trash, and two of one name under a name each: one write remembers all
  (with-outside-tree (root at)
    (dolist (name '("a" "b" "k/a" "k/b" "l/a"))
      (put-file (ensure-directories-exist (at (concatenate 'string "dl/" name))) "from outside"))
    (flet ((writes (function) (nth-value 2 (call-looking-at-names function))))
      (with-no-marks
        (run-on-pairs :copy (outside-pairs root "dl" "out" '("a" "b")))
        (is = 1 (writes (lambda () (run-on-pairs :copy (loop for name in '("a" "b")
                                                             collect (cons (at (concatenate 'string "dl/k/" name))
                                                                           (at (concatenate 'string "out/" name))))
                                                 :replace t))))
        (is = 1 (writes (lambda () (run-on-pairs :trash (outside-pairs root "dl" nil '("a" "k/a" "l/a")))))))
      (dolist (name (remove "l" (directory-names (at "data/Trash/files/")) :test #'string=))
        (true (untrusted-p (at (concatenate 'string "data/Trash/files/" name))) name)))))

(define-test (from-outside many-of-one-name-to-the-trash)
  ;; each is tried from where the one before ended, and the list is not gone through for each
  (with-outside-tree (root at)
    (let ((names (loop for i below 60 collect (format nil "~d/same" i))) (names-made 0) (entries 0))
      (dolist (name names) (put-file (ensure-directories-exist (at (concatenate 'string "dl/" name))) "from outside"))
      (tuatara.defaults::remember-from-outside
       (loop for i below 100 collect (tuatara.defaults::place-kept-from-outside (at (format nil "in/~d" i)))))
      (sb-int:encapsulate 'tuatara.io::trash-name 'counted
                          (lambda (function &rest arguments) (incf names-made) (apply function arguments)))
      (unwind-protect (loop with planned = (make-hash-table :test 'equal) with tries = (make-hash-table :test 'equal)
                            for name in names
                            for to = (tuatara.defaults::planned-trash-name (at (concatenate 'string "dl/" name))
                                                                           planned tries)
                            do (setf (gethash to planned) t)
                            finally (is = 60 (hash-table-count planned)))
        (sb-int:unencapsulate 'tuatara.io::trash-name 'counted))
      (true (< names-made 400) "~d names made" names-made)
      (sb-int:encapsulate 'alexandria:starts-with-subseq 'counted
                          (lambda (function &rest arguments) (incf entries) (apply function arguments)))
      (unwind-protect (with-no-marks (run-on-pairs :trash (outside-pairs root "dl" nil names)))
        (sb-int:unencapsulate 'alexandria:starts-with-subseq 'counted))
      (is = 60 (length (directory-names (at "data/Trash/files/"))))
      (true (< entries 600) "~d entries gone through" entries)
      (dolist (name (directory-names (at "data/Trash/files/")))
        (true (untrusted-p (at (concatenate 'string "data/Trash/files/" name))) name)))))

(define-test (from-outside something-put-there-as-it-is-moved)
  ;; a file of your own, or a directory holding one, replaced by one from outside between the look at it and the rename
  ;; that takes it to the trash or elsewhere: it is untrusted there, whether its name was one of those to be replaced,
  ;; and so in the list already, or not. From the last look to the rename no other can put one there
  (dolist (verb '(:trash :move))
    (dolist (known '(nil t))
      (with-outside-tree (root at)
        (put-file (at "dl/a") "from outside")
        (put-file (ensure-directories-exist (at "dl/d/k")) "from outside")
        (put-file (at "in/a") "mine")
        (put-file (ensure-directories-exist (at "in/d/k")) "mine")
        (let ((pairs (outside-pairs root "in" (and (eq verb :move) "out") '("a" "d"))) (coming '("in/a" "in/d/k"))
              (held '()))
          (with-no-marks
            (sb-int:encapsulate
             'tuatara.defaults::open-outside-lock 'just-before
             (lambda (function kind &rest arguments)
               (when (and (string= kind "names") coming)
                 (let ((file (pop coming)))
                   (delete-file (at file))
                   (let ((tuatara.defaults::*outside-names* nil))
                     (tuatara.defaults::remember-from-outside
                      (list (tuatara.defaults::place-kept-from-outside (at file)))))
                   (put-file (at file) "from outside")))
               (apply function kind arguments)))
            (sb-int:encapsulate
             'tuatara.io::rename-checked 'as-it-is-renamed
             (lambda (function from to &rest arguments)
               (push (names-held-p from to) held)
               (apply function from to arguments)))
            (unwind-protect
                 (tuatara.defaults::call-with-outside-names
                  (append pairs (and known (outside-pairs root "dl" "in" '("a" "d" "d/k"))))
                  (lambda ()
                    (when known
                      ;; as when the first of those to be replaced is seen to
                      (tuatara.defaults::remember-from-outside
                       (loop for name in '("in/a" "in/d/k")
                             collect (tuatara.defaults::place-kept-from-outside (at name)))))
                    (loop for (from . to) in pairs
                          do (if to
                                 (tuatara.defaults::call-keeping-untrusted
                                  from to (lambda (naming)
                                            (funcall naming from to)
                                            (tuatara.io::rename-checked from to)))
                                 (tuatara.defaults::trash-path-untrusted from)))))
              (sb-int:unencapsulate 'tuatara.io::rename-checked 'as-it-is-renamed)
              (sb-int:unencapsulate 'tuatara.defaults::open-outside-lock 'just-before)))
          (is equal '(t t) held)
          (dolist (name '("a" "d/k"))
            (let ((to (at (concatenate 'string (if (eq verb :move) "out/" "data/Trash/files/") name))))
              (is string= "from outside" (file-text to))
              (true (untrusted-p to) "~a ~a, in the list before: ~a" verb name known))))))))

(define-test (from-outside one-line-when-the-list-has-to-wait)
  ;; the list held by another session for longer than it is waited for: no file has a name that is not in it on the
  ;; disk, the ones after the first neither, and *Messages* says the list is still to be written, once
  (with-outside-tree (root at)
    (dolist (name '("a" "b" "c")) (put-file (at (concatenate 'string "dl/" name)) "text"))
    (let* ((file (tuatara.defaults::state-list-path tuatara.defaults::*from-outside*))
           (lock (tuatara.io:open-lock-file (concatenate 'string file ".lock"))))
      (with-messages-said (said)
        (with-no-marks
          (with-functions-replaced ((tuatara.runtime:host-waits-briefly-p (constantly t)))
            (is = 3 (length (tuatara.defaults::rimu-operation-failed
                             (run-on-pairs :copy (outside-pairs root "dl" "out" '("a" "b" "c"))))))))
        (dolist (name '("out/a" "out/b" "out/c")) (false (probe-file (at name)) name))
        ;; what was still not written as the operation ended is left there for another try
        (is = 3 (length (car tuatara.defaults::*outside-places-unsettled*)))
        (true (search "from-outside is still to be written" (said)))
        (is = 1 (loop with text = (said) for at = (search "still to be written" text)
                        then (search "still to be written" text :start2 (1+ at))
                      while at count t)))
      (is equal '() (kept-from-outside-on-disk))
      (sb-posix:close lock))
    (with-no-marks (run-on-pairs :copy (outside-pairs root "dl" "out" '("a" "b" "c"))))
    (is equal '("out/a" "out/b" "out/c") (in-the-list root))))

(define-test (from-outside tried-again-while-the-list-is-slow)
  ;; a rename refused because the list takes longer to write than is waited for is done when tried again, once it is
  ;; written: its entry was left there. One left for a name that got nothing goes with the next operation that ends
  (with-outside-tree (root at)
    (dolist (name '("a" "b" "c")) (put-file (at (concatenate 'string "dl/" name)) "text"))
    (flet ((rename (name)
             (handler-case (with-functions-replaced ((tuatara.runtime:host-waits-briefly-p (constantly t)))
                             (tuatara.defaults::rename-path-following
                              (at (concatenate 'string "dl/" name)) (at (concatenate 'string "out/" name)) :tell nil)
                             :done)
               (tuatara.io:file-system-error (e) (princ-to-string e)))))
      (with-no-marks
        (sb-int:encapsulate 'tuatara.defaults::write-state-file 'slow
                            (lambda (function &rest arguments) (sleep 0.3) (apply function arguments)))
        (unwind-protect
             (let ((first (rename "a")))
               (true (search (format nil "the name ~a: the list" (at "out/a")) first) "~a" first)
               (false (probe-file (at "out/a")))
               (is eq :done (loop repeat 8 for said = (rename "a") until (eq said :done) finally (return said)))
               (isnt eq :done (rename "b")))
          (sb-int:unencapsulate 'tuatara.defaults::write-state-file 'slow))
        (is equal '("out/a" "out/b") (in-the-list root))
        (is eq :done (rename "c"))
        (is equal '("out/a" "out/c") (in-the-list root))
        (true (untrusted-p (at "out/a")))))))

(define-test (from-outside waited-for-the-list-once)
  ;; a job whose list another session holds waits for it once, not for each file nor at its end, and *Messages* says so
  ;; once; what is made already is remembered without an error
  (with-outside-tree (root at)
    (let ((waits '()) (names '("a" "b" "c" "d")))
      (dolist (name names) (put-file (at (concatenate 'string "dl/" name)) "text"))
      (sb-int:encapsulate 'tuatara.defaults::finish-state-list 'late
                          (lambda (function list &key (within 10))
                            (declare (ignore function list))
                            (push within waits)
                            (values nil :late)))
      (unwind-protect
           (with-no-marks
             (is = 4 (length (tuatara.defaults::rimu-operation-failed
                              (run-on-pairs :copy (outside-pairs root "dl" "out" names)))))
             (is equal '(10 0 0 0) (reverse waits))
             (tuatara.defaults::call-with-outside-names
              '() (lambda ()
                    (finish (tuatara.defaults::remember-from-outside
                             (list (tuatara.defaults::place-kept-from-outside (at "in/a"))) :made t)))))
        (sb-int:unencapsulate 'tuatara.defaults::finish-state-list 'late)))))

(define-test (from-outside taken-out-but-not-written)
  ;; an entry whose taking out is not on the disk in time is put back before another session may count on it, and goes
  ;; with the next operation that ends
  (with-outside-tree (root at)
    (let* ((place (tuatara.defaults::place-kept-from-outside (at "out/a")))
           (noted (tuatara.defaults::noted-outside-place place nil)))
      (tuatara.defaults::remember-from-outside (list place))
      (with-functions-replaced ((tuatara.defaults::finish-state-list (constantly nil)))
        (tuatara.defaults::settle-outside-places (list noted)))
      (is equal '("out/a") (in-the-list root))
      (is equal (list noted) (car tuatara.defaults::*outside-places-unsettled*))
      (tuatara.defaults::settle-outside-places '())
      (is equal '() (in-the-list root)))))

(define-test (from-outside formatted-names-by-one-write)
  ;; many files from outside given formatted names are remembered by one write, before the first has its name; given up
  ;; at a question, those answered for are renamed
  (with-outside-tree (root at)
    (let ((paths (loop for name in '("a.txt" "b.txt" "c.txt" "d.txt" "e.txt")
                       collect (put-file (at (concatenate 'string "in/" name)) name))))
      (tuatara.defaults::remember-from-outside
       (mapcar (lambda (path) (tuatara.defaults::place-kept-from-outside (tuatara.io:native path))) paths))
      (with-no-marks
        (multiple-value-bind (bare names writes)
            (call-looking-at-names
             (lambda () (catch 'given-up
                          (tuatara.defaults::rename-paths-formatted
                           (mapcar #'tuatara.io:native paths)
                           (lambda (path) (if (search "e.txt" path) (throw 'given-up nil) (values "same" nil)))))))
          (is equal '() bare)
          (is = 4 names)
          (is = 1 writes)))
      (let ((names (directory-names (at "in/"))))
        (is = 4 (count-if (lambda (name) (search "--same" name)) names))
        (dolist (name names) (true (untrusted-p (at (concatenate 'string "in/" name))) name))))))

(define-test (from-outside looked-for-before-packing-and-after)
  ;; a file marked while it is packed, and one from outside taken away meanwhile: the archive is untrusted either way. A
  ;; job stopped does not look on, and what a packing cut short leaves is untrusted
  (with-outside-tree (root at)
    (let ((seen nil))
      (flet ((pack (name change)
               (sb-int:encapsulate
                'tuatara.defaults::run-archive-program 'meanwhile
                (lambda (function &rest arguments)
                  (multiple-value-prog1 (apply function arguments)
                    (funcall change)
                    (let ((passing (find ".part" (directory-names root) :test #'search)))
                      (setf seen (untrusted-p (at (format nil "~a/~a" passing name))))))))
               (unwind-protect (tuatara.defaults::write-archive (list (at "own")) (at name))
                 (sb-int:unencapsulate 'tuatara.defaults::run-archive-program 'meanwhile))))
        (put-file (ensure-directories-exist (at "own/k/f")) "text")
        (put-file (at "own/k/g") "text")
        (pack "none.tar.gz" (lambda ()))
        (false (untrusted-p (at "none.tar.gz")))
        (true seen)
        (pack "marked.tar.gz" (lambda () (tuatara.defaults::mark-from-outside (at "own/k/f") "/elsewhere/f")))
        (true (untrusted-p (at "marked.tar.gz")))
        (pack "gone.tar.gz" (lambda () (delete-file (at "own/k/f"))))
        (true (untrusted-p (at "gone.tar.gz")))
        (fail (tuatara.defaults::untrusted-within (list (at "own")) (list t)))
        (let ((cancel (list nil)))
          (sb-int:encapsulate 'tuatara.defaults::run-archive-program 'stopped
                              (lambda (function &rest arguments)
                                (declare (ignore function arguments))
                                (error "never begun")))
          (setf (car cancel) t)
          (unwind-protect
               (is equal "stopped" (handler-case (tuatara.defaults::write-archive (list (at "own")) (at "no.tar.gz")
                                                                                  :cancel cancel)
                                     (error (e) (princ-to-string e))))
            (sb-int:unencapsulate 'tuatara.defaults::run-archive-program 'stopped)))
        (is equal '() (remove-if-not (lambda (name) (search ".part" name)) (directory-names root)))))))

(define-test (from-outside left-by-what-was-cut-short)
  ;; what a copy, a renaming in two steps, a packing or an unpacking leaves under its hidden name when it is killed is
  ;; untrusted, and what is within it; a file of your own with a name like them is not
  (with-outside-tree (root at)
    (dolist (name (list (tuatara.io:native-file-name (tuatara.io:scratch-name root "copy"))
                        (tuatara.io:native-file-name (tuatara.io:scratch-name root "rename"))
                        (tuatara.io:part-name "x.tar.gz" 12)
                        (tuatara.io:part-name "x.tar.gz" (tuatara.io:random-name))))
      (put-file (ensure-directories-exist (at (format nil "in/~a/k/f" name))) "text")
      (true (untrusted-p (at (format nil "in/~a/k/f" name))) name))
    (dolist (name '(".notes.part" "x.12.part" ".x.old.part" ".tuatara-notes" ".x.12.part2"))
      (put-file (at (format nil "in/~a" name)) "text")
      (false (untrusted-p (at (format nil "in/~a" name))) name))))

(defun random-operation (root)
  "Do one operation drawn at random on the names n0 to n4 and k in the directories dl, in and out of ROOT, stopped after
a random number of them, or not at all."
  (flet ((pick (&rest choices) (nth (random (length choices)) choices)))
    (let ((verb (pick :copy :copy :move :hardlink :trash :two-steps))
          (from (pick "dl" "dl" "in" "out")) (to (pick "in" "out")) (after (random 8)) (cancel (list nil)))
      (case verb
        ;; what is in dl stays there, to be taken again
        (:move (when (string= from "dl") (setf verb :copy)))
        (:trash (when (string= from "dl") (setf from "in"))))
      (ignore-errors
       (if (eq verb :two-steps)
           (tuatara.defaults::rimu-rename-in-two-steps
            (format nil "~a~a/" root to) '(("n0" . "n1") ("n1" . "n0") ("n2" . "n3")))
           (let* ((names (remove-if (lambda (name) (declare (ignore name)) (zerop (random 3)))
                                    '("n0" "n1" "n2" "n3" "n4" "k")))
                  (pairs (outside-pairs root from (if (eq verb :trash) nil to) names))
                  (operation (tuatara.defaults::make-rimu-operation verb pairs nil nil nil)))
             (setf (tuatara.defaults::rimu-operation-cancel operation) cancel
                   (tuatara.defaults::rimu-operation-wake operation)
                   (lambda () (when (minusp (decf after)) (setf (car cancel) t))))
             (tuatara.defaults::rimu-operate operation pairs :replace (zerop (random 2)))))))))

(define-test (from-outside operations-against-each-other)
  ;; operations drawn at random on the same names, several at once in two sessions, stopped at random and begun again:
  ;; whatever came of them, no file from outside stands somewhere trusted, by this session or another
  (dolist (seed '(1 2 3 4 5 6))
    (with-outside-tree (root at)
      (let ((mounts tuatara.defaults::*mounts-file*) (directories tuatara-user:*untrusted-directories*))
        (dolist (place '("dl" "in" "out"))
          (dolist (name '("n0" "n1" "n2" "n3" "n4" "k/n5"))
            (put-file (ensure-directories-exist (at (format nil "~a/~a" place name)))
                      (if (string= place "dl") "OUTSIDE" "mine"))))
        (flet ((worker (number)
                 (lambda ()
                   (let ((*random-state* (sb-ext:seed-random-state (+ (* 100 seed) number)))
                         (tuatara.defaults::*mounts-file* mounts)
                         (tuatara-user:*untrusted-directories* directories))
                     (funcall (if (evenp number) #'funcall #'call-with-another-session)
                              (lambda () (dotimes (n 25) (random-operation root))))))))
          (with-no-marks
            (mapc (lambda (thread) (sb-thread:join-thread thread :default nil))
                  (loop for number below 4 collect (sb-thread:make-thread (worker number))))))
        (let ((outside (loop for (name . text) in (texts-under root)
                             when (string= text "OUTSIDE") collect (at name))))
          (true (> (length outside) 6))
          (is equal '() (remove-if #'untrusted-p outside) "seed ~d" seed)
          (is equal '() (call-with-another-session (lambda () (remove-if #'untrusted-p outside))) "seed ~d" seed))))))

(define-test (from-outside copy-kept-safe-is-untrusted)
  ;; C-x C-w of a file opened safely: the copy that stays safe, by an answer, with nothing asked or as the file's own
  ;; octets, is from outside as the file is, marked or remembered where no mark can be kept; one made an ordinary file,
  ;; or written once the safe visit was ended, is your own
  (dolist (marks '(t nil))
    (with-outside-tree (root at)
      (labels ((written (name copy answer &optional (text (format nil "as it was~%")))
                 (put-file (at name) text)
                 (run-keys (safe-copy-keys (at name) (at copy) answer) :width 400 :height 20)
                 (kill-buffers-visiting root)
                 (true (probe-file (at copy)) "~a written" copy)
                 (untrusted-p (at copy)))
               (all ()
                 (is eq t (written "in/kept.txt" "out/safe.txt" "y"))
                 (is string= (file-text (at "in/kept.txt")) (file-text (at "out/safe.txt")))
                 (is eq nil (written "in/kept.txt" "out/own.txt" "n"))
                 (is eq t (written "in/kept.bin" "out/copy.bin" ""
                                  (format nil "MZ~c~cmacro" (code-char 0) (code-char 0)))
                     "octets")
                 ;; nothing asked: kept safe
                 (let ((buffer (tuatara.io:visit-file (at "in/kept.txt") :safe t)))
                   (true (tuatara.defaults::save-buffer-with-care buffer :path (at "out/quiet.txt") :quiet t))
                   (true (tuatara.runtime:wait-until (lambda () (probe-file (at "out/quiet.txt"))) 10))
                   (kill-buffers-visiting root)
                   (is eq t (untrusted-p (at "out/quiet.txt")) "quiet"))
                 ;; over a file of two names, which is written in place
                 (put-file (at "out/one") "mine")
                 (sb-posix:link (at "out/one") (at "out/two"))
                 (is eq t (written "in/kept.txt" "out/one" "y e s RET y") "in place")
                 (is string= (format nil "as it was~%") (file-text (at "out/two")))
                 ;; stopped, the file that stands there is as it was, and yours
                 (put-file (at "out/mine") "mine")
                 (with-functions-replaced ((tuatara.io::write-text-file (constantly :stopped)))
                   (is eq nil (written "in/kept.txt" "out/mine" "y e s RET y") "stopped"))
                 (is string= "mine" (file-text (at "out/mine")))
                 ;; trust asked for first
                 (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET M-x e n d - s a f e - v i s i t RET y e s RET ~
                                        C-x C-w C-a C-k ~a RET"
                                   (key-string (at "in/kept.txt")) (key-string (at "out/trusted.txt")))
                           :width 400 :height 20)
                 (kill-buffers-visiting root)
                 (true (probe-file (at "out/trusted.txt")))
                 (is eq nil (untrusted-p (at "out/trusted.txt")) "after end-safe-visit")))
        (if marks (all) (with-no-marks (all)))))))

(define-test (from-outside what-gpg-makes)
  ;; what gpg encrypts, decrypts, clear-signs or signs whole of a file from outside is from outside too, marked or
  ;; remembered where no mark can be kept, the original wiped or not; a detached signature is not, nor anything made of
  ;; a file of your own, also in the place of a file from outside
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (dolist (marks '(t nil))
        (with-outside-tree (root at)
          (let* ((tuatara-user:*gpg-passphrase-from* :agent) (encryption (list :keys (list (gpg-test-key)))))
            (labels ((encrypted (path &key then)
                       (gpg-file-work-done
                        (tuatara.defaults::encrypt-file-to path encryption :passphrase nil :then then))
                       (concatenate 'string path ".gpg"))
                     (decrypted (path target)
                       (gpg-file-work-done (tuatara.defaults::decrypt-file-to path target))
                       target)
                     (signed (path kind)
                       (let ((made (tuatara.defaults::signature-name path kind)))
                         (when (probe-file made) (delete-file made))
                         (gpg-file-work-done (tuatara.defaults::sign-file-as path kind nil))
                         (true (probe-file made) "~a" made)
                         (untrusted-p made)))
                     (made (name outside)
                       (let ((path (at name)))
                         (put-file path (format nil "words~%"))
                         (when outside (tuatara.defaults::mark-from-outside path "/elsewhere/letter"))
                         (let* ((encrypted (encrypted path))
                                (again (decrypted encrypted (concatenate 'string path ".again")))
                                (answers (list (untrusted-p encrypted) (untrusted-p again))))
                           (is string= (format nil "words~%") (file-text again))
                           (append answers (mapcar (lambda (kind) (signed path kind))
                                                   tuatara.defaults::*signature-kinds*)))))
                     (all ()
                       (is equal '(t t nil t t) (made "out/theirs.txt" t))
                       (is equal '(nil nil nil nil nil) (made "out/mine.txt" nil))
                       ;; opened, it is not decrypted
                       (run-keys (format nil "C-x C-f C-a C-k ~a RET" (key-string (encrypted (at "out/theirs.txt"))))
                                 :width 400 :height 20)
                       (let ((buffer (tuatara.buffer:find-buffer "theirs.txt.gpg")))
                         (true (tuatara.io:safe-visit-p buffer))
                         (false (search "words" (tuatara.text:rope-string (tuatara.buffer:buffer-text buffer)))))
                       (kill-buffers-visiting root)
                       ;; the original wiped
                       (let* ((path (at "out/theirs.txt")) (target (concatenate 'string path ".gpg")))
                         (encrypted path :then (lambda (read)
                                                 (tuatara.defaults::wipe-original path target encryption read)))
                         (true (tuatara.runtime:wait-until (lambda ()
                                                             (tuatara.runtime:take-in-jobs (constantly t))
                                                             (null (probe-file path)))
                                                           30))
                         (is eq t (untrusted-p target) "wiped"))
                       ;; over one from outside
                       (put-file (at "out/own.txt") "own")
                       (let ((target (at "out/place.txt")))
                         (is eq t (untrusted-p (decrypted (at "out/theirs.txt.gpg") target)))
                         (is eq nil (untrusted-p (decrypted (encrypted (at "out/own.txt")) target)) "your own over it")
                         (is string= "own" (file-text target)))
                       ;; put in the place of your own once the work has begun
                       (let ((path (at "out/swapped.txt")))
                         (put-file path "own")
                         (sb-int:encapsulate 'tuatara.defaults::gpg-run-expecting 'swapped
                                             (lambda (function &rest arguments)
                                               (delete-file path)
                                               (put-file path "theirs")
                                               (tuatara.defaults::mark-from-outside path "/elsewhere/letter")
                                               (apply function arguments)))
                         (is eq t (untrusted-p (unwind-protect (encrypted path)
                                                 (sb-int:unencapsulate 'tuatara.defaults::gpg-run-expecting
                                                                       'swapped)))
                             "put there meanwhile"))))
              (if marks (all) (with-no-marks (all)))))))))

(define-test (from-outside what-gpg-read)
  ;; what gpg makes is judged by the file it read, whatever is put at that name meanwhile: where the text is another's
  ;; it is from outside, also when a file of your own has the name by the end or none has; and a detached signature
  ;; written over a file from outside is your own
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (dolist (marks '(t nil))
        (with-outside-tree (root at)
          (let* ((tuatara-user:*gpg-passphrase-from* :agent) (key (gpg-test-key))
                 (theirs (format nil "theirs ~%")) (own (format nil "own ~%")))
            (labels ((put (path text outside)
                       (when (probe-file path) (delete-file path))
                       (put-file path text)
                       (when outside (tuatara.defaults::mark-from-outside path "/elsewhere/letter")))
                     (call-with (function before after thunk)
                       "Call THUNK with BEFORE called before each call of FUNCTION, and AFTER after it."
                       (sb-int:encapsulate function 'meanwhile
                                           (lambda (function &rest arguments)
                                             (funcall before)
                                             (multiple-value-prog1 (apply function arguments) (funcall after))))
                       (unwind-protect (funcall thunk) (sb-int:unencapsulate function 'meanwhile)))
                     (clear-signed (path after)
                       (let ((kind (second tuatara.defaults::*signature-kinds*)))
                         (call-with 'tuatara.defaults::file-without-line-end-blanks (constantly nil) after
                                    (lambda ()
                                      (gpg-file-work-done
                                       (tuatara.defaults::sign-file-as path kind nil :without-blanks t))))
                         (let ((made (tuatara.defaults::signature-name path kind)))
                           (true (search "theirs" (file-text made)))
                           (untrusted-p made))))
                     (honest-p (path before after)
                       "True when what gpg encrypts of the file at PATH holds your own text or is untrusted."
                       (call-with 'tuatara.defaults::gpg-run-expecting before after
                                  (lambda ()
                                    (gpg-file-work-done
                                     (tuatara.defaults::encrypt-file-to path (list :keys (list key)) :passphrase nil))))
                       (let ((made (concatenate 'string path ".gpg")))
                         (or (untrusted-p made) (string= own (gpg-test-plain made)))))
                     (all ()
                       (let ((path (at "out/letter.txt")))
                         (put path theirs t)
                         (is eq t (clear-signed path (lambda () (put path own nil))) "replaced once read"))
                       (let ((path (at "out/moved.txt")))
                         (put path theirs t)
                         (is eq t (clear-signed path (lambda () (delete-file path))) "deleted once read"))
                       (let ((path (at "out/first.txt")))
                         (put path theirs t)
                         (true (honest-p path (lambda () (put path own nil)) (constantly nil)) "yours put there"))
                       (let ((link (at "out/link.txt")) (target (at "out/target.txt")))
                         (put target own nil)
                         (sb-posix:symlink target link)
                         (true (honest-p link (lambda () (put target theirs t)) (constantly nil)) "through a link"))
                       (let ((link (at "out/link-2.txt")) (target (at "out/target-2.txt")))
                         (put target own nil)
                         (sb-posix:symlink target link)
                         (true (honest-p link
                                         (lambda ()
                                           (with-open-file (out target :direction :output :if-exists :overwrite)
                                             (write-string theirs out))
                                           (tuatara.defaults::mark-from-outside target "/elsewhere/letter"))
                                         (constantly nil))
                               "written over in place"))
                       (let ((path (at "out/back.txt")) (aside (at "out/aside.txt")))
                         (put path own nil)
                         (true (honest-p path
                                         (lambda () (sb-posix:rename path aside) (put path theirs t))
                                         (lambda () (sb-posix:rename aside path)))
                               "yours put back"))
                       (let ((path (at "out/gone.txt")))
                         (put path own nil)
                         (true (honest-p path (lambda () (put path theirs t)) (lambda () (delete-file path)))
                               "deleted"))
                       ;; a detached signature
                       (dolist (outside '(nil t))
                         (let* ((path (at (if outside "out/a.txt" "out/b.txt")))
                                (kind (first tuatara.defaults::*signature-kinds*))
                                (made (tuatara.defaults::signature-name path kind)))
                           (put path own outside)
                           (put made theirs t)
                           (is eq t (untrusted-p made))
                           (gpg-file-work-done (tuatara.defaults::sign-file-as path kind nil))
                           (is eq nil (untrusted-p made) "a detached signature over one from outside")))
                       ;; a read that fails names the file as you know it
                       (let ((path (at "out/failing.txt")))
                         (put path own nil)
                         (with-functions-replaced ((tuatara.defaults::file-source
                                                    (lambda (fd path)
                                                      (declare (ignore fd))
                                                      (error 'tuatara.io:file-system-error
                                                             :operation "read" :path path :reason "it failed"))))
                           (is equal path
                               (handler-case (tuatara.defaults::gpg-run-to-file
                                              (at "out/failing.gpg") (constantly t) t
                                              (tuatara.defaults::gpg-encrypt-arguments (list :keys (list key)))
                                              :origin path :input-path path :asker :agent)
                                 (tuatara.io:file-system-error (e) (tuatara.io:file-system-error-path e))))))))
              (if marks (all) (with-no-marks (all)))))))))

(defun given-names-bare (function said-p)
  "Call FUNCTION, which gives files their names by a rename. The names given while SAID-P, a function of what is renamed
and its new name, did not say that what has it comes from outside, and as a second value how many were given."
  (let ((bare '()) (names 0))
    (sb-int:encapsulate 'tuatara.io::rename-checked 'looking-first
                        (lambda (rename from to &rest arguments)
                          (unless (search "/state/" to)
                            (incf names)
                            (unless (funcall said-p from to) (push to bare)))
                          (apply rename from to arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'tuatara.io::rename-checked 'looking-first))
    (values bare names)))

(define-test (from-outside checked-copy-kept-untrusted)
  ;; a checked copy to be kept untrusted, of evidence: marked, or in the list on the disk where no mark can be
  ;; kept, before it has its name; what it holds, its mode and its time are the original's, which is not written on. A
  ;; browser's mark goes with it as it is. Not asked for, the copy is your own
  (with-outside-tree (root at)
    (let ((names '("a" "browser" "read-only")) (page "https://example.org/a"))
      (dolist (name names)
        (let ((path (at (concatenate 'string "ev/" name))))
          (put-file (ensure-directories-exist path) "as found")
          (when (string= name "browser") (tuatara.io:set-path-xattr path tuatara.defaults::*origin-mark* page))
          (sb-posix:utimes path 1000000000 1000000000)
          (when (string= name "read-only") (sb-posix:chmod path #o444))))
      (with-evidence-directories ((list (at "ev/")))
        (flet ((copy-all (into said-p)
                 (dolist (name names)
                   (let* ((from (at (concatenate 'string "ev/" name))) (to (at (concatenate 'string into name)))
                          (before (tuatara.io:path-stamp from)) (sums '()))
                     (multiple-value-bind (bare given)
                         (given-names-bare (lambda ()
                                             (tuatara.defaults::copy-files-untrusted
                                              (list (cons from to)) (lambda (&rest told) (setf sums told))
                                              :check (lambda (path real)
                                                       (declare (ignore path))
                                                       (tuatara.io:native-file-name real))))
                                           said-p)
                       (is equal '() bare)
                       (is = 1 given))
                     (is equal (list from to 8 (tuatara.defaults::file-sha256 from) name) sums)
                     (is string= "as found" (file-text to))
                     (true (untrusted-p to) "~a" to)
                     (let ((made (tuatara.io:path-stamp to)))
                       (is = (tuatara.io:stamp-mode before) (tuatara.io:stamp-mode made))
                       (is = (tuatara.io:stamp-mtime before) (tuatara.io:stamp-mtime made)))
                     (true (tuatara.io:same-state-p before (tuatara.io:path-stamp from)))))
                 (is equal names (directory-names (at into)))))
          (ensure-directories-exist (at "out/marks/"))
          (copy-all "out/marks/" (lambda (from to)
                                   (declare (ignore to))
                                   (tuatara.io:path-xattr-p from tuatara.defaults::*origin-mark*)))
          (is equal '() (in-the-list root))
          (is string= page (tuatara.io:path-xattr-value (at "out/marks/browser") tuatara.defaults::*origin-mark*))
          (is string= (tuatara.defaults::path-uri (at "ev/read-only"))
              (tuatara.io:path-xattr-value (at "out/marks/read-only") tuatara.defaults::*origin-mark*))
          (ensure-directories-exist (at "out/none/"))
          (with-no-marks
            (copy-all "out/none/" (lambda (from to)
                                    (or (tuatara.io:path-xattr-p from tuatara.defaults::*origin-mark*)
                                        (member (tuatara.defaults::place-kept-from-outside to)
                                                (kept-from-outside-on-disk) :test #'string=)))))
          (is equal '("out/none/a" "out/none/read-only") (in-the-list root)))
        (tuatara.defaults::copy-file-checked (at "ev/a") (at "out/own"))
        (is eq nil (untrusted-p (at "out/own")))))))

(define-test (from-outside checked-copy-given-up)
  ;; stopped, failed on a full drive, found not to be true, or its name taken before or meanwhile: nothing has the name
  ;; but what had it, nothing is left beside it and nothing in the list, but for the name another's file took just then
  (with-outside-tree (root at)
    (put-file (at "in/a") "as found")
    (ensure-directories-exist (at "to/"))
    (flet ((nothing-left (names)
             (is equal names (directory-names (at "to/")))
             (is equal '() (in-the-list root)))
           (copy (&rest arguments)
             (apply #'tuatara.defaults::make-checked-copy (at "in/a") (at "to/a") arguments)))
      (dolist (untrusted '(nil t))
        (dolist (marks '(t nil))
          (flet ((all ()
                   (is eq nil (copy :outside untrusted :cancel (list t)))
                   (nothing-left '())
                   (let ((cancel (list nil)))
                     (sb-int:encapsulate 'tuatara.io:copy-open-file-to 'stopping
                                         (lambda (function &rest arguments)
                                           (prog1 (apply function arguments) (setf (car cancel) t))))
                     (unwind-protect (is eq nil (copy :outside untrusted :cancel cancel))
                       (sb-int:unencapsulate 'tuatara.io:copy-open-file-to 'stopping)))
                   (nothing-left '())
                   (sb-int:encapsulate 'tuatara.io::copy-open-contents 'full
                                       (lambda (function &rest arguments)
                                         (apply function arguments)
                                         (tuatara.io::fail "write" "a" sb-posix:enospc)))
                   (unwind-protect (fail (copy :outside untrusted) 'tuatara.io:file-system-error)
                     (sb-int:unencapsulate 'tuatara.io::copy-open-contents 'full))
                   (nothing-left '())
                   (fail (copy :outside untrusted :sum "0000") 'tuatara.runtime:refusal)
                   (nothing-left '())
                   ;; another's file put there as the copy is about to have the name, then there from the start
                   (sb-int:encapsulate 'tuatara.io::rename-checked 'taken
                                       (lambda (function from to &rest arguments)
                                         (when (string= to (at "to/a")) (put-file to "mine"))
                                         (apply function from to arguments)))
                   (unwind-protect (fail (copy :outside untrusted) 'tuatara.io:file-system-error)
                     (sb-int:unencapsulate 'tuatara.io::rename-checked 'taken))
                   (is equal '("a") (directory-names (at "to/")))
                   (is string= "mine" (file-text (at "to/a")))
                   ;; whose that one is cannot be told where the list alone would say it
                   (is eq (and untrusted (not marks)) (untrusted-p (at "to/a")))
                   (is equal (and untrusted (not marks) '("to/a")) (in-the-list root))
                   (put-file (at "to/b") "mine")
                   (fail (tuatara.defaults::make-checked-copy (at "in/a") (at "to/b") :outside untrusted)
                         'tuatara.io:file-system-error)
                   (is equal '("a" "b") (directory-names (at "to/")))
                   (is string= "mine" (file-text (at "to/b")))
                   (is eq nil (untrusted-p (at "to/b")))
                   (dolist (name '("to/a" "to/b")) (delete-file (at name)))))
            (if marks (all) (with-no-marks (all)))))))))

(define-test (from-outside checked-copies-by-one-write)
  ;; many copied one after another where no mark is kept: all are in the list on the disk before the first has its name
  (with-outside-tree (root at)
    (let ((pairs (outside-pairs root "dl" "out" (loop for n below 20 collect (format nil "f~d" n)))) (told '()))
      (loop for (from . nil) in pairs do (put-file from "as found"))
      (with-no-marks
        (multiple-value-bind (bare names writes)
            (call-looking-at-names
             (lambda ()
               (tuatara.defaults::copy-files-untrusted pairs (lambda (from to &rest facts)
                                                               (declare (ignore facts))
                                                               (push (cons from to) told)))))
          (is equal '() bare)
          (is = 20 names)
          (is = 1 writes)))
      (is equal pairs (reverse told))
      (loop for (nil . to) in pairs do (is eq t (untrusted-p to) "~a" to)))))

(defun disk-work (function)
  "Call FUNCTION, which copies files, with a function it calls to note a thing said. What was done and said on this
thread, in order: :FLUSH, a file put on the disk; :RENAME, one given its name; :SYNC, a file system put there."
  (let ((done '()) (here sb-thread:*current-thread*))
    (flet ((noting (what)
             (lambda (original &rest arguments)
               (when (and (eq here sb-thread:*current-thread*)
                          (notany (lambda (argument) (and (stringp argument) (search "/state/" argument))) arguments))
                 (push what done))
               (apply original arguments))))
      (sb-int:encapsulate 'tuatara.io:flush-fd 'noting (noting :flush))
      (sb-int:encapsulate 'tuatara.io::rename-checked 'noting (noting :rename))
      (sb-int:encapsulate 'tuatara.io::sync-file-system 'noting (noting :sync))
      (unwind-protect (funcall function (lambda (said) (push said done)))
        (dolist (name '(tuatara.io:flush-fd tuatara.io::rename-checked tuatara.io::sync-file-system))
          (sb-int:unencapsulate name 'noting))))
    (reverse done)))

(define-test (from-outside checked-copies-on-the-disk)
  ;; one checked copy is on the disk before it has its name; many are put there by one call before any is told of, those
  ;; made before a stop or an error too; when that fails none is told of, and it is said
  (with-outside-tree (root at)
    (dolist (name '("a" "b" "c")) (put-file (at (concatenate 'string "dl/" name)) name))
    (is equal '(:flush :rename)
        (disk-work (lambda (say)
                     (declare (ignore say))
                     (tuatara.defaults::copy-file-checked (at "dl/a") (at "out/one")))))
    (flet ((copy (into say &rest arguments)
             (ensure-directories-exist (at (concatenate 'string into "/")))
             (apply #'tuatara.defaults::copy-files-untrusted (outside-pairs root "dl" into '("a" "b" "c"))
                    (lambda (from &rest facts)
                      (declare (ignore facts))
                      (funcall say (tuatara.io:native-file-name from)))
                    arguments)))
      (is equal '(:rename :rename :rename :sync "a" "b" "c") (disk-work (lambda (say) (copy "whole" say))))
      (let ((cancel (list nil)))
        (is equal '(:rename :rename :sync "a" "b")
            (disk-work (lambda (say)
                         (copy "stopped" say :cancel cancel
                                             :check (lambda (from real)
                                                      (declare (ignore real))
                                                      ;; asked to stop once the second is copied
                                                      (when (search "/b" from)
                                                        (sb-int:encapsulate
                                                         'tuatara.io:call-making-copy 'stopping
                                                         (lambda (function &rest arguments)
                                                           (sb-int:unencapsulate 'tuatara.io:call-making-copy 'stopping)
                                                           (prog1 (apply function arguments)
                                                             (setf (car cancel) t)))))))))))
      (is equal '(:rename :sync "a")
          (disk-work (lambda (say)
                       (fail (copy "failed" say :check (lambda (from real)
                                                         (declare (ignore real))
                                                         (when (search "/b" from) (error "no more"))))))))
      (is equal '("a") (directory-names (at "failed/")))
      (let ((said '()))
        (with-functions-replaced ((tuatara.io::sync-file-system
                                  (lambda (path) (tuatara.io::fail "put on the disk" path sb-posix:enospc))))
          (true (search "whether all of it is on the disk is not known"
                        (handler-case (progn (copy "unknown" (lambda (name) (push name said))) "")
                          (tuatara.runtime:refusal (e) (princ-to-string e))))))
        (is equal '() said)))))

(define-test (from-outside checked-copy-changed-as-it-is-named)
  ;; what stands at the name is what was summed: another file put in the copy's place as it is renamed, or the copy
  ;; written on, is refused, left there and untrusted; one of the same contents, as a drive that numbers files anew
  ;; shows its own, is not
  (with-outside-tree (root at)
    (put-file (at "in/a") "as found")
    (dolist (outside '(nil t))
      (loop for (how refused) in '((:replaced t) (:written-on t) (:numbered-anew nil))
            for to = (at (format nil "out/~(~a~)-~a" how outside))
            do (sb-int:encapsulate 'tuatara.io::rename-checked 'changing
                                   (lambda (function from name &rest arguments)
                                     (when (string= name to)
                                       (sleep 1/50)
                                       (unless (eq how :written-on) (delete-file from))
                                       (put-file from (if refused "another" "as found")))
                                     (apply function from name arguments)))
               (unwind-protect
                    (flet ((copy () (tuatara.defaults::make-checked-copy (at "in/a") to :outside outside)))
                      (if refused
                          (fail (copy) 'tuatara.runtime:refusal)
                          (is string= (tuatara.defaults::file-sha256 (at "in/a")) (copy))))
                 (sb-int:unencapsulate 'tuatara.io::rename-checked 'changing))
               (is string= (if refused "another" "as found") (file-text to))
               (when refused (is eq outside (untrusted-p to) "~a" to))))))

(define-test (from-outside anothers-evidence-keeps-its-access-time)
  ;; a file of another account, whose access time cannot be kept, is not read for an untrusted copy, but where its drive
  ;; keeps no access times
  (if (or (zerop (sb-posix:getuid)) (= (sb-posix:getuid) (tuatara.io:stamp-uid (tuatara.io:path-stamp "/etc/passwd"))))
      (skip "every file here is this account's" (true nil))
      (with-outside-tree (root at)
        (flet ((copy () (tuatara.defaults::copy-files-untrusted (list (cons "/etc/passwd" (at "out/p"))) #'list)))
          (with-functions-replaced ((tuatara.io::times-kept-p (constantly nil)))
            (true (search "would change its access time"
                          (handler-case (progn (copy) "") (tuatara.io:file-system-error (e) (princ-to-string e)))))
            (is equal '() (directory-names (at "out/"))))
          (with-functions-replaced ((tuatara.io::times-kept-p (constantly t)))
            (copy)
            (is string= (file-text "/etc/passwd") (file-text (at "out/p"))))))))

(define-test (from-outside stopped-copy-of-a-read-only-directory)
  ;; a tree copied and stopped once a directory in it that may not be written in is whole: nothing hidden is left
  (with-outside-tree (root at)
    (dolist (name '("in/tree/a/f" "in/tree/b/f")) (put-file (ensure-directories-exist (at name)) "text"))
    (sb-posix:chmod (at "in/tree/a") #o555)
    (let ((cancel (list nil)) (copied 0))
      (unwind-protect
           (false (tuatara.io:copy-path-tree (at "in/tree") (at "out/tree") :cancel cancel
                                             :progress (lambda (octets)
                                                         (when (plusp (incf copied octets)) (setf (car cancel) t)))))
        (sb-posix:chmod (at "in/tree/a") #o755))
      (is = 4 copied))
    (is equal '() (directory-names (at "out/")))))

(define-test (from-outside checked-copies-looked-at-again)
  ;; copies deleted, changed or replaced while the later ones are made are not told of as copied: each is left out with
  ;; why, what stands there untrusted, and the end says so. The rest are told of
  (with-outside-tree (root at)
    (let ((names '("a" "b" "c" "d" "e")) (told '()) (left '()) (said nil))
      (dolist (name names) (put-file (at (concatenate 'string "dl/" name)) "as found"))
      (handler-case
          (tuatara.defaults::copy-files-untrusted
           (outside-pairs root "dl" "out" names)
           (lambda (from &rest facts) (declare (ignore facts)) (push (tuatara.io:native-file-name from) told))
           :check (lambda (from real)
                    (declare (ignore real))
                    (when (search "/e" (subseq from (length root)))
                      (sleep 1/50)
                      (delete-file (at "out/a"))
                      (put-file (at "out/b") "changed")
                      (delete-file (at "out/c"))
                      (put-file (at "out/c") "another's")))
           :left-out (lambda (from to why)
                       (declare (ignore to))
                       (push (list (tuatara.io:native-file-name from) why) left)))
        (tuatara.runtime:refusal (e) (setf said (princ-to-string e))))
      (is equal '("d" "e") (reverse told))
      (is equal '(("a" "it is gone since it was copied") ("b" "it was changed since it was copied")
                  ("c" "it was changed since it was copied"))
          (reverse left))
      (is string= (format nil "the copy at ~a is not vouched for: it is gone since it was copied; nor are 2 more"
                          (at "out/a"))
          said)
      (is string= "another's" (file-text (at "out/c")))
      (dolist (name '("out/b" "out/c" "out/d")) (is eq t (untrusted-p (at name)) name))
      ;; nothing given to call, one file: an error all the same
      (fail (tuatara.defaults::copy-files-untrusted
             (outside-pairs root "dl" "in" '("a" "b")) #'list
             :check (lambda (from real)
                      (declare (ignore real))
                      (when (search "dl/b" from) (delete-file (at "in/a")))))
            'tuatara.runtime:refusal))))

(define-test (from-outside checked-copy-second-sum-stops)
  ;; a copy that must be summed again as it has its name: a stop ends that sum, and no CHECK is as none given
  (with-outside-tree (root at)
    (put-file (at "in/a") "as found")
    (let ((cancel (list nil)) (sums 0))
      (sb-int:encapsulate 'tuatara.io::rename-checked 'numbering-anew
                          (lambda (function from to &rest arguments)
                            (when (string= to (at "out/a"))
                              (sleep 1/50)
                              (delete-file from)
                              (put-file from "as found")
                              (setf (car cancel) t))
                            (apply function from to arguments)))
      (sb-int:encapsulate 'tuatara.defaults::file-sha256 'counting
                          (lambda (function path &rest arguments)
                            (is eq cancel (getf arguments :cancel))
                            (incf sums)
                            (apply function path arguments)))
      (unwind-protect
           (is eq nil (tuatara.defaults::copy-file-checked (at "in/a") (at "out/a") :cancel cancel :check nil))
        (sb-int:unencapsulate 'tuatara.io::rename-checked 'numbering-anew)
        (sb-int:unencapsulate 'tuatara.defaults::file-sha256 'counting))
      (is = 1 sums))
    (let ((told '()))
      (tuatara.defaults::copy-files-untrusted (list (cons (at "in/a") (at "out/b")))
                                              (lambda (&rest facts) (push facts told)) :check nil :left-out nil)
      (is = 1 (length told))
      (is eq nil (fifth (first told))))))
