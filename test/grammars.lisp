;;;; test/grammars.lisp --- Which grammars read text: the common ones, those turned on, the question.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test grammars-on
  :description "Only the grammars on read text: the common ones and those turned on. A file in a
language whose grammar is off asks once whether to turn it on, the answer kept between sessions;
text in such a language inside another file is left plain; a file opened safely asks nothing.")

(defmacro with-grammar-answers-forgotten ((&rest names) &body body)
  "Run BODY with no answer kept for the grammars of the languages NAMES (strings),
none given up in this session, and *GRAMMARS-ON* as it is by default; the same
afterwards."
  `(flet ((forget ()
            (tuatara.defaults::state-list-drop tuatara.defaults::*grammar-answers* (list ,@names))
            (setf tuatara.defaults::*grammar-answers-read* nil
                  tuatara.defaults::*grammars-not-now* '())))
     (forget)
     ;; the grammars loaded first, as a session started earlier would have them
     (tuatara.syntax:kept-helper :rules)
     (dolist (grammar '("awk" "markdown" "markdown_inline" "python")) (tuatara.syntax:find-grammar grammar))
     (let ((tuatara-user:*grammars-on* '(:common))
           (*grammar-questions-wanted* t))
       (unwind-protect (progn ,@body)
         (forget)))))

(defun row-faces (f row)
  "The faces of the spans of ROW in the last frame of the fake frontend F, each once."
  (remove-duplicates (alexandria:flatten (mapcar #'third (aref (tuatara.frontend.fake:fake-spans f) row)))))

(defparameter *awk-in-markdown* (format nil "# Notes~%~%```awk~%BEGIN { print \"x\" }~%```~%")
  "A Markdown file holding a code block in AWK, whose grammar is not a common one.")

(define-test (grammars-on sum-kept-is-a-sum)
  ;; a line of the list of sums whose sum is none, 64 characters or not, is no entry
  (flet ((entry (sum) (tuatara.defaults::parse-user-grammar-sum (format nil "mylang~c~a" #\Tab sum))))
    (let ((sum (tuatara.defaults::octets-sha256 (tuatara.text:string-octets "x"))))
      (is equal (cons "mylang" sum) (entry sum)))
    (false (entry (make-string 64 :initial-element #\z)))
    (false (entry "abc"))))

(define-test (grammars-on text-inside-left-plain-when-off)
  ;; the AWK in a Markdown code block is coloured by AWK's grammar only once it is on
  (with-grammar-answers-forgotten ("awk")
    (let ((off (row-faces (colour-session "" *awk-in-markdown* "md") 3)))
      (true (member :markup.raw.block off) "the code block is coloured as Markdown's")
      (false (member :namespace off) "AWK's BEGIN not coloured while its grammar is off"))
    (let ((tuatara-user:*grammars-on* '(:common awk)))
      (true (member :namespace (row-faces (colour-session "" *awk-in-markdown* "md") 3))
            "AWK's BEGIN coloured once its grammar is on"))))

(define-test (grammars-on file-asks-and-yes-turns-on)
  ;; a file in AWK asks; y turns the grammar on, the file is coloured, and the
  ;; answer is kept: the next file in AWK asks nothing
  (with-grammar-answers-forgotten ("awk")
    (with-file-session ((f editor) "y" (format nil "BEGIN { print 1 }~%") "awk")
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the AWK grammar"))
      (true (member :keyword (row-faces f 0)) "the file is coloured once its grammar is on"))
    (is eq :on (gethash "awk" (tuatara.defaults::grammar-answers :again t)))
    (with-file-session ((f editor) "" (format nil "BEGIN { print 1 }~%") "awk")
      (false (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the AWK grammar") "asked once only")
      (true (member :keyword (row-faces f 0))))))

(define-test (grammars-on file-asks-and-no-says-how-later)
  ;; n keeps the grammar off, says how to turn it on later, and is kept: the
  ;; next file asks nothing; turn-on-grammar turns it on after all
  (with-grammar-answers-forgotten ("awk")
    (with-file-session ((f editor) "n" (format nil "BEGIN { print 1 }~%") "awk")
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the AWK grammar"))
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "The AWK grammar stays off: M-x turn-on-grammar turns it on"))
      (false (member :keyword (row-faces f 0)) "not coloured while its grammar is off"))
    (with-file-session ((f editor) (format nil "M-x ~a RET RET" (key-string "turn-on-grammar"))
                        (format nil "BEGIN { print 1 }~%") "awk")
      (false (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the AWK grammar") "asked once only")
      (true (tuatara.frontend.fake:fake-frame-showing f "The AWK grammar is on"))
      (true (member :keyword (row-faces f 0)) "coloured once turned on by the command"))))

(define-test (grammars-on common-grammar-asks-nothing)
  ;; a file in a common language is parsed as it opens, without a question
  (with-grammar-answers-forgotten ()
    (with-file-session ((f editor) "" (format nil "def f(x):~%    return x~%") "py")
      (false (tuatara.frontend.fake:fake-frame-showing f "grammar?"))
      (true (row-faces f 0)))))

(define-test (grammars-on safe-visit-asks-nothing)
  ;; a file opened safely is never parsed, and asks nothing
  (with-grammar-answers-forgotten ("awk")
    (with-test-directory (directory)
      (let ((path (merge-pathnames "evidence.awk" directory)))
        (with-open-file (o path :direction :output) (format o "BEGIN { print 1 }~%"))
        (let ((tuatara-user:*untrusted-directories* (list (namestring directory))))
          (multiple-value-bind (f editor) (run-keys "" :file path :width 60)
            (unwind-protect
                 (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                   (true (tuatara.io:safe-visit-p buffer))
                   (false (tuatara.frontend.fake:fake-frame-showing f "grammar?"))
                   (false (tuatara.syntax:buffer-syntax buffer)))
              (tuatara.buffer:kill-buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))))))))

(define-test (grammars-on nothing-done-after-commands-unless-asking)
  ;; nothing is looked at after each command while no question is pending,
  ;; nor once the question is answered
  (with-grammar-answers-forgotten ("awk")
    (multiple-value-bind (f editor) (run-keys "a b c" :text "abc")
      (declare (ignore f))
      (false (member 'tuatara.defaults::ask-about-shown-grammar
                     (tuatara.command:editor-post-command-functions editor))))
    (with-file-session ((f editor) "n a b" (format nil "BEGIN { print 1 }~%") "awk")
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the AWK grammar"))
      (false (member 'tuatara.defaults::ask-about-shown-grammar
                     (tuatara.command:editor-post-command-functions editor))))))

(defun typed-ahead-session (ahead after text extension)
  "Run on a file with EXTENSION holding TEXT the keys AHEAD, typed ahead
(waiting in the frontend as the work before them goes on), then the keys
AFTER, pressed once that work is done (each as QUEUE-TEST-KEYS takes them);
return the fake frontend."
  (with-test-directory (directory)
    (let ((path (merge-pathnames (format nil "sample.~a" extension) directory))
          (f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 8))
          (waiting t))
      (with-open-file (o path :direction :output) (write-string text o))
      (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (and waiting (tuatara.frontend.fake::fake-events f))))
      (queue-test-keys f (append ahead (list (lambda () (setf waiting nil))) after))
      (let ((editor (tuatara.command:run-editor f :files (list path) :setup #'tuatara.defaults:install-defaults)))
        (tuatara.buffer:kill-buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
      f)))

(define-test (grammars-on keys-typed-ahead-never-answer)
  ;; keys typed before the question shows never answer it, a wake-up among
  ;; them or not: one pressed after does, one key alone; with none, it is
  ;; "not now", nothing kept
  (with-grammar-answers-forgotten ("awk")
    (let ((f (typed-ahead-session (list "y" :tick "y") (list "n") (format nil "BEGIN { print 1 }~%") "awk")))
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "The AWK grammar stays off"))
      (is eq :off (gethash "awk" (tuatara.defaults::grammar-answers :again t)) "the n pressed after")))
  (with-grammar-answers-forgotten ("awk")
    (let ((f (typed-ahead-session (list "y") '() (format nil "BEGIN { print 1 }~%") "awk")))
      (true (message-says f "asked again when Tuatara starts again"))
      (false (gethash "awk" (tuatara.defaults::grammar-answers :again t)) "nothing kept")
      (true (member "awk" tuatara.defaults::*grammars-not-now* :test #'string=) "not now"))))

(define-test (grammars-on other-key-asks-again)
  ;; a key other than y or n says which keys answer and asks again; C-g alone is
  ;; "not now" for this session, nothing kept
  (with-grammar-answers-forgotten ("awk")
    (with-file-session ((f editor) "x C-g" (format nil "BEGIN { print 1 }~%") "awk")
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Answer y or n. Turn on the AWK grammar?"))
      (true (message-says f "asked again when Tuatara starts again")))
    (false (gethash "awk" (tuatara.defaults::grammar-answers :again t)))
    (true (member "awk" tuatara.defaults::*grammars-not-now* :test #'string=))))

(define-test (grammars-on answers-read-again-only-when-changed)
  ;; looking at the answers again, as each command does while a question is
  ;; pending, makes nothing new while no answer has changed
  (with-grammar-answers-forgotten ("awk")
    ;; the answers forgotten written first, as a session's are long since
    (tuatara.defaults::finish-state-writes)
    (let ((table (tuatara.defaults::grammar-answers :again t))
          (on (tuatara.defaults::grammars-on-table)))
      (is eq table (tuatara.defaults::grammar-answers :again t))
      (is eq on (tuatara.defaults::grammars-on-table)))))

(tuatara.modes:define-major-mode user-grammar-test-mode tuatara.defaults::prog-mode
  "Files read with a grammar the tests add as yours."
  :lighter "TestJSON" :extensions ("testjson"))

(defun add-test-grammar (directory)
  "Compile JSON's grammar as testjson.so into DIRECTORY, the directory of grammars
you add, with JSON's colouring rules beside it; true when it could."
  (let ((src (asdf:system-relative-pathname :tuatara "build/grammar-sources/json/src/")))
    (ensure-directories-exist (merge-pathnames "rules/" directory))
    (uiop:copy-file (asdf:system-relative-pathname :tuatara "syntax/rules/json.scm")
                    (merge-pathnames "rules/testjson.scm" directory))
    (zerop (nth-value 2
                      (uiop:run-program (list "cc"
                                              "-O1"
                                              "-shared"
                                              "-fPIC"
                                              "-std=c11"
                                              "-Dtree_sitter_json=tree_sitter_testjson"
                                              (format nil "-I~a" (uiop:native-namestring src))
                                              (uiop:native-namestring (merge-pathnames "parser.c" src))
                                              "-o" (uiop:native-namestring (merge-pathnames "testjson.so" directory)))
                                        :ignore-error-status t :error-output nil)))))

(defmacro with-test-grammar-added ((directory) &body body)
  "Run BODY with DIRECTORY the directory of grammars you add, holding testjson.so
(ADD-TEST-GRAMMAR), the language USER-GRAMMAR-TEST defined for it, and nothing
kept of it nor of any answer about it; all taken away afterwards."
  `(let ((,directory (tuatara.syntax:user-grammar-directory)))
     (flet ((forget-it ()
              (tuatara.defaults::state-list-drop tuatara.defaults::*user-grammar-sums* (list "testjson"))
              (setf tuatara.defaults::*user-grammar-records* nil)
              (clrhash tuatara.defaults::*user-grammar-verdicts*)
              (let ((store (tuatara.syntax:user-grammar-store)))
                (when store
                  (uiop:delete-directory-tree store :validate t :if-does-not-exist :ignore)))
              (clrhash tuatara.syntax::**grammars**)))
       (unwind-protect
            (progn
              (true (add-test-grammar ,directory) "compiled")
              (forget-it)
              (tuatara.syntax:stop-helpers)
              (tuatara.defaults::define-language user-grammar-test
                "JSON read by a grammar the tests add as yours."
                :grammar "testjson" :modes (user-grammar-test-mode))
              (with-grammar-answers-forgotten ("user-grammar-test")
                (let ((tuatara.defaults::*grammars-on-table* nil))
                  ,@body)))
         (setf tuatara.defaults::*languages* (remove 'user-grammar-test tuatara.defaults::*languages*
                                                     :key #'tuatara.defaults::language-name))
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)
         (forget-it)
         (tuatara.syntax:stop-helpers)))))

(defun test-language-on-p ()
  "True when the grammar of the language the tests add as yours is on."
  (tuatara.defaults::grammar-on-p (tuatara.defaults::find-language 'user-grammar-test)))

(defun new-session-for-grammars ()
  "Forget what was found of the grammars you added and the grammars loaded, as
a new session would."
  (clrhash tuatara.defaults::*user-grammar-verdicts*)
  (setf tuatara.defaults::*grammars-on-table* nil)
  (clrhash tuatara.syntax::**grammars**))

(define-test (grammars-on grammar-you-add)
  ;; a grammar you add: off until you turn it on, never one of the common
  ;; ones; turned on, a copy of it is kept and loaded, and it colours; its file
  ;; changed, it is refused in the next session until turned on again
  (with-test-grammar-added (directory)
    (let ((tuatara.defaults::*common-grammar-languages* '(user-grammar-test json)))
      (false (test-language-on-p) "not one of the common ones")
      (false (tuatara.syntax:find-grammar "testjson") "not loaded while off")
      (with-file-session ((f editor) "y" (format nil "{\"a\": 1}~%") "testjson")
        (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the TestJSON grammar"))
        (true (row-faces f 0) "coloured once on"))
      (true (probe-file (merge-pathnames "testjson.so" (tuatara.syntax:user-grammar-store))) "a copy kept")
      (true (test-language-on-p))
      ;; changed, the same size, its times put back: still found changed
      (let ((path (uiop:native-namestring (merge-pathnames "testjson.so" directory))))
        (let ((octets (alexandria:read-file-into-byte-vector path))
              (stat (sb-posix:stat path)))
          (setf (aref octets (1- (length octets))) (logxor 1 (aref octets (1- (length octets)))))
          (alexandria:write-byte-vector-into-file octets path :if-exists :overwrite)
          (sb-posix:utimes path (sb-posix:stat-atime stat) (sb-posix:stat-mtime stat))))
      (new-session-for-grammars)
      (false (tuatara.syntax:find-grammar "testjson") "refused once changed")
      (false (test-language-on-p) "off once found changed")
      (tuatara.defaults::note-grammar-answer (tuatara.defaults::find-language 'user-grammar-test) t)
      (new-session-for-grammars)
      (true (tuatara.syntax:find-grammar "testjson") "on again once turned on")
      (true (test-language-on-p)))))

(define-test (grammars-on old-yes-is-no-trust)
  ;; a yes given while a name was one of Tuatara's own grammars trusts nothing
  ;; added later under that name: it is asked about again
  (with-test-grammar-added (directory)
    (tuatara.defaults::state-list-put tuatara.defaults::*grammar-answers* (list (cons "user-grammar-test" t)))
    (setf tuatara.defaults::*grammar-answers-read* nil)
    (new-session-for-grammars)
    (false (test-language-on-p) "not on")
    (false (tuatara.syntax:find-grammar "testjson") "not loaded")
    (with-file-session ((f editor) "n" (format nil "{\"a\": 1}~%") "testjson")
      (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Turn on the TestJSON grammar") "asked again"))))

(define-test (grammars-on named-grammar-kept-when-loaded)
  ;; a grammar you added that *grammars-on* names is kept as it is the first
  ;; time it is loaded, and loaded from that copy
  (with-test-grammar-added (directory)
    (let ((tuatara-user:*grammars-on* '(:common user-grammar-test)))
      (true (test-language-on-p))
      (true (tuatara.syntax:find-grammar "testjson"))
      (true (gethash "testjson" (tuatara.defaults::user-grammar-records)) "kept"))))

(define-test (grammars-on linked-grammar-never-loaded)
  ;; a link in the directory of grammars you add, to a file elsewhere, is no
  ;; grammar of yours to load, nor one of Tuatara's: never loaded, never kept
  (with-test-grammar-added (directory)
    (let ((elsewhere (merge-pathnames "elsewhere.so" *test-home-directory*)))
      (unwind-protect
           (progn
             (rename-file (merge-pathnames "testjson.so" directory) elsewhere)
             (sb-posix:symlink (uiop:native-namestring elsewhere)
                               (uiop:native-namestring (merge-pathnames "testjson.so" directory)))
             (new-session-for-grammars)
             (true (tuatara.syntax:user-grammar-p "testjson") "taken as yours")
             (false (tuatara.syntax:user-grammar-file "testjson") "no plain file")
             (tuatara.defaults::note-grammar-answer (tuatara.defaults::find-language 'user-grammar-test) t)
             (false (tuatara.syntax:find-grammar "testjson") "not loaded")
             (false (gethash "testjson" (tuatara.defaults::user-grammar-records)) "nothing kept"))
        (ignore-errors (delete-file elsewhere))))))

(define-test (grammars-on own-grammar-never-passed-over)
  ;; when one of Tuatara's grammars cannot be loaded, the program running
  ;; grammars takes no file of the same name from a directory after it
  (with-test-directory (directory)
    (let* ((own (merge-pathnames "own/" directory))
           (later (merge-pathnames "later/" directory)))
      (ensure-directories-exist own)
      (true (add-test-grammar later) "compiled")
      (write-test-file own "testjson.so" "not a library")
      (let ((tuatara.syntax:*grammar-directories*
              (list (namestring own) (namestring later)
                    (namestring (asdf:system-relative-pathname :tuatara "build/grammars/")))))
        (clrhash tuatara.syntax::**grammars**)
        (unwind-protect (false (loop repeat 3 thereis (tuatara.syntax:find-grammar "testjson") do (sleep 0.2)))
          (tuatara.syntax:stop-helpers)
          (clrhash tuatara.syntax::**grammars**))))))

(define-test (grammars-on own-languages-not-replaced)
  ;; an init file or a package adds languages; one of Tuatara's own is not
  ;; replaced, and that is said
  (let ((before (tuatara.defaults::find-language 'python)))
    (unwind-protect
         (progn
           (false (eval '(tuatara.defaults::define-language tuatara-user::python "Python read as Nix." :grammar "nix")))
           (is eq before (tuatara.defaults::find-language 'python))
           (is string= "python" (tuatara.defaults::language-grammar (tuatara.defaults::find-language 'python))))
      (unless (eq before (tuatara.defaults::find-language 'python))
        (setf tuatara.defaults::*languages* (cons before (remove (tuatara.defaults::find-language 'python)
                                                                 tuatara.defaults::*languages*)))))))

(define-test (grammars-on rules-held-to-their-size)
  ;; rules over *rules-largest*, as a file or with what they take in, are
  ;; not used, and that is said
  (with-test-directory (directory)
    (let ((tuatara.defaults::*rules-largest* 1000))
      (write-test-file directory "big.scm" (make-string 2000 :initial-element #\;))
      (write-test-file directory "a.scm" (format nil "; inherits: b,b,b,b~%(x) @y~%"))
      (write-test-file directory "b.scm" (format nil "; inherits: c,c,c,c~%~a~%" (make-string 90 :initial-element #\;)))
      (write-test-file directory "c.scm" (make-string 90 :initial-element #\;))
      (false (tuatara.defaults::read-query directory "big"))
      (false (tuatara.defaults::read-query directory "a") "grown past it by what it takes in")
      (true (tuatara.defaults::read-query directory "c")))))

(define-test (grammars-on rules-threads-kept-once)
  ;; a thread compiling rules that ends at once is not left kept: asked
  ;; again, a new one runs
  (let ((table (make-hash-table :test 'equal :synchronized t)) (runs 0))
    (sb-thread:join-thread (tuatara.defaults::thread-once table :k (lambda () (incf runs))))
    (loop repeat 100 while (gethash :k table) do (sleep 0.01))
    (false (gethash :k table) "taken out as it ended")
    (sb-thread:join-thread (tuatara.defaults::thread-once table :k (lambda () (incf runs))))
    (is = 2 runs)
    ;; a dead thread left in the table counts as none
    (setf (gethash :k table) (sb-thread:make-thread (lambda ())))
    (sb-thread:join-thread (gethash :k table))
    (sb-thread:join-thread (tuatara.defaults::thread-once table :k (lambda () (incf runs))))
    (is = 3 runs)))

(define-test (grammars-on grammar-store-yours-alone)
  ;; the directory copies of grammars you added are kept in: one that others may
  ;; read is made yours alone; a link in its place is not used, and a copy is
  ;; then not kept, said
  (let* ((directory (merge-pathnames "grammar-store/" (tuatara.io:state-directory)))
         (name (string-right-trim "/" (uiop:native-namestring directory)))
         (elsewhere (merge-pathnames "elsewhere-store/" (tuatara.io:cache-directory))))
    (unwind-protect
         (progn
           (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
           (sb-posix:mkdir name #o755)
           (sb-posix:chmod name #o755)
           (true (tuatara.syntax:user-grammar-store))
           (is = #o700 (logand #o777 (sb-posix:stat-mode (sb-posix:stat name))) "made yours alone")
           (sb-posix:rmdir name)
           (ensure-directories-exist elsewhere)
           (sb-posix:symlink (string-right-trim "/" (uiop:native-namestring elsewhere)) name)
           (false (tuatara.syntax:user-grammar-store) "a link is not used")
           (true (search "a link" (tuatara.syntax:store-refused-why)))
           (false (member nil (tuatara.syntax:grammar-directories)))
           (false (tuatara.defaults::stored-grammar-path "testjson")))
      (ignore-errors (sb-posix:unlink name))
      (uiop:delete-directory-tree elsewhere :validate t :if-does-not-exist :ignore)
      (tuatara.syntax:user-grammar-store :make t))))

(define-test (grammars-on grammars-listed-without-making-the-store)
  ;; naming or looking for grammars makes no directory, from any thread: a session
  ;; started bare leaves its state directory as it found it, and a parse still
  ;; running as it is deleted writes nothing into it
  (let* ((directory (merge-pathnames "grammar-store/" (tuatara.io:state-directory)))
         (name (string-right-trim "/" (uiop:native-namestring directory))))
    (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
    (unwind-protect
         (progn
           (tuatara.defaults::user-grammar-names)
           (false (probe-file directory) "listing the grammars you added")
           (sb-thread:join-thread
            (sb-thread:make-thread
             (lambda ()
               (tuatara.syntax:grammar-directories)
               (tuatara.syntax:user-grammar-p "nosuchgrammar")
               (tuatara.syntax:find-grammar "nosuchgrammar")
               (tuatara.defaults::stored-grammar-path "nosuchgrammar"))))
           (false (probe-file directory) "looking for a grammar")
           (false (tuatara.syntax:user-grammar-store))
           (true (tuatara.syntax:user-grammar-store :make t)))
      (ignore-errors (sb-posix:rmdir name)))))

(define-test (grammars-on grammar-directories-found-once)
  ;; the directories of grammars are looked for once, not again each time a shared helper is asked for while
  ;; drawing; a setting changed, or the store made, is seen at once
  (tuatara.syntax:user-grammar-store :make t)
  (tuatara.syntax:grammar-directories)
  (let ((looks 0))
    (sb-int:encapsulate 'tuatara.syntax:user-grammar-store 'counted
                        (lambda (function &rest arguments) (incf looks) (apply function arguments)))
    (unwind-protect
         (progn
           (let ((first (tuatara.syntax:grammar-directories)))
             (dotimes (i 3) (tuatara.syntax:grammar-directories))
             (is = 0 looks "no looks at the file system once found")
             (is eq first (tuatara.syntax:grammar-directories)))
           (let ((tuatara.syntax:*grammar-directories* (list #p"/nonexistent/kea-grammars/")))
             (is equal #p"/nonexistent/kea-grammars/" (first (tuatara.syntax:grammar-directories))))
           (true (plusp looks) "looked for again once the setting changed"))
      (sb-int:unencapsulate 'tuatara.syntax:user-grammar-store 'counted))))

(define-test (grammars-on helper-program-never-from-the-store)
  ;; a program of the parsing helper's name in the store of grammars turned on is not run
  (let* ((store (tuatara.syntax:user-grammar-store :make t))
         (planted (merge-pathnames tuatara.syntax::*helper-program* store)))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file "" planted :if-exists :supersede)
           (false (tuatara.syntax:syntax-helper-program (list store)))
           ;; nor when the store is reached by another name: a doubled slash, a link to it, a link to the program
           (with-test-directory (dir)
             (let ((linked (format nil "~astore-link" (namestring dir)))
                   (program-link (merge-pathnames tuatara.syntax::*helper-program* dir)))
               (sb-posix:symlink (string-right-trim "/" (namestring store)) linked)
               (sb-posix:symlink (namestring planted) (namestring program-link))
               (false (tuatara.syntax:syntax-helper-program (list (format nil "~a/" (namestring store)))))
               (false (tuatara.syntax:syntax-helper-program (list (format nil "~a/" linked))))
               (false (tuatara.syntax:syntax-helper-program (list dir))))))
      (ignore-errors (delete-file planted)))))

(define-test (grammars-on grammar-added-after-the-table)
  ;; a grammar you add after the table of grammars on was made is taken for yours once it is to be loaded, so that
  ;; whether it is on and whether it may load agree
  (with-test-grammar-added (directory)
    (let* ((path (uiop:native-namestring (merge-pathnames "testjson.so" directory)))
           (aside (concatenate 'string path ".aside"))
           (tuatara-user:*grammars-on* '("testjson")))
      (sb-posix:rename path aside)
      (is eq t (gethash "testjson" (tuatara.defaults::grammars-on-table)) "taken for one of Tuatara's own")
      (sb-posix:rename aside path)
      (tuatara.defaults::user-grammar-allowed-p "testjson")
      (is eq :named (gethash "testjson" (tuatara.defaults::grammars-on-table))))))

(define-test (grammars-on looked-for-without-making-directories)
  ;; looking for a grammar as a file is opened makes no directory, where nothing may be written as anywhere
  (with-test-directory (dir)
    (let ((state (merge-pathnames "state/" dir)))
      (with-environment-variable ("XDG_STATE_HOME" (string-right-trim "/" (namestring state)))
        (let ((tuatara-user:*state-directory* nil))
          (is eq nil (tuatara.syntax:user-grammar-store))
          (false (probe-file state) "made")
          (true (tuatara.syntax:user-grammar-store :make t)))))))
