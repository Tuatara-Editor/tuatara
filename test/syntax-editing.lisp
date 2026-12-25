;;;; test/syntax-editing.lisp --- Tree-sitter: slow parses, language modes, commenting, indenting and selecting.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

;; how the parse of a big file stops when it takes too long
(define-test (syntax slow-parses)
  ;; a parse that takes longer than it may is given up: the buffer shows no
  ;; syntax colours, is not parsed again (which would take as long), and the
  ;; editor says so
  (let ((text (with-output-to-string (o)
                (dotimes (i 20000) (format o "fn f~d() {{ let x = ~d; }}~%" i i)))))
    (let* ((grammar (tuatara.syntax:find-grammar "rust"))
           (parser (tuatara.syntax:make-parser grammar (tuatara.syntax:kept-helper :shared))))
      (unwind-protect
           (multiple-value-bind (tree why)
               (tuatara.syntax:parse-rope parser (tuatara.text:string->rope text) :limit 0.0001)
             (false tree)
             (is eq :slow why))
        (tuatara.syntax:delete-parser parser)))
    (let* ((buffer (tuatara.buffer:make-buffer "*slow*" :text text))
           (said nil)
           (tuatara.syntax:*syntax-time-limit* 0.0001)
           (tuatara.syntax:*syntax-time-per-megabyte* 0)
           (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-say-syntax-slow
                                                        (lambda (syntax) (setf said syntax)))))
      (unwind-protect
           (progn
             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
             (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
               (let ((tuatara.syntax:*syntax-wait* 10)) (tuatara.syntax:syntax-ready-tree syntax))
               (is eq :slow (tuatara.syntax:syntax-broken syntax))
               (is eq syntax said)
               (false (tuatara.syntax:syntax-tree syntax))
               (false (tuatara.syntax:syntax-job syntax))))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax runaway-parses)
  ;; a parse is given up once it takes more memory than it may, as a grammar
  ;; gone wrong would take without end, and all it took is given back; the
  ;; buffer shows no syntax colours and the editor says so
  (let ((numbers (format nil "[~{~d~^,~}]~%" (loop repeat 100000 collect (random 10))))
        (held (lambda () (held-in-helper (tuatara.syntax:kept-helper :shared)))))
    (let* ((parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar "json")
                                               (tuatara.syntax:kept-helper :shared)))
           (before (funcall held)))
      (unwind-protect
           (multiple-value-bind (tree why)
               (tuatara.syntax:parse-rope parser (tuatara.text:string->rope numbers) :budget (* 1024 1024))
             (false tree)
             (is eq :memory why))
        (tuatara.syntax:delete-parser parser))
      (true (held-falls-to (tuatara.syntax:kept-helper :shared) (+ before (* 1024 1024)))))
    ;; within the budget its length and tokens call for, it is parsed
    (let ((parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar "json")
                                              (tuatara.syntax:kept-helper :shared))))
      (unwind-protect
           (let ((tree (tuatara.syntax:parse-rope parser (tuatara.text:string->rope numbers)
                                                  :budget (tuatara.syntax:parse-memory-limit (length numbers)))))
             (true tree)
             (when tree (tuatara.syntax:free-tree tree)))
        (tuatara.syntax:delete-parser parser)))
    (let* ((buffer (tuatara.buffer:make-buffer "*runaway*" :text numbers))
           (said nil)
           (tuatara.syntax:*syntax-memory-limit* (* 1024 1024))
           (tuatara.syntax:*syntax-memory-per-octet* 0)
           (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-say-syntax-slow
                                                        (lambda (syntax) (setf said syntax)))))
      (unwind-protect
           (progn
             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::json-mode)
             (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
               (let ((tuatara.syntax:*syntax-wait* 10)) (tuatara.syntax:syntax-ready-tree syntax))
               (is eq :memory (tuatara.syntax:syntax-broken syntax))
               (is eq syntax said)
               (false (tuatara.syntax:syntax-tree syntax))))
        (tuatara.buffer:kill-buffer buffer))))
  ;; grammars that built without end, patched: Beancount's on a balance line
  ;; ending in # before a lone * at the end (syntax/patches/beancount.patch),
  ;; Tera's on a lone { at the end, as while typing {{ (tera.patch): parsed at once
  (loop for (grammar text) in (list (list "beancount" (format nil "2014-01-01 balance Assets:Cash 0.0 #~%*~%"))
                                    (list "tera" "{")
                                    (list "tera" (format nil "{% for x in y %}~%  {{ x }}~%{% endfor %}{")))
        do (let ((parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar grammar)
                                                     (tuatara.syntax:kept-helper :shared)))
                 (start (get-internal-real-time)))
             (unwind-protect
                  (let ((tree (tuatara.syntax:parse-rope parser (tuatara.text:string->rope text)
                                                         :limit 5 :budget (* 64 1024 1024))))
                    (true tree "~a" grammar)
                    ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                    (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)) "~a" grammar)
                    (when tree (tuatara.syntax:free-tree tree)))
               (tuatara.syntax:delete-parser parser)))))

;; a grammar slow on a large text is not run again after every key
(define-test (syntax slow-update-waits-for-a-pause)
  ;; once a parse after an edit took long (a log of megabytes), the next edit is
  ;; not parsed at once: the parse waits until typing pauses for twice that long,
  ;; and starts then (REFRESH-SYNTAX); quick parses after edits start at once
  (let ((buffer (tuatara.buffer:make-buffer "*pause*" :text (format nil "fn main() {~%    let x = 1;~%}~%")))
        (tuatara.syntax:*syntax-wait* 10))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
           (let ((syntax (tuatara.syntax:buffer-syntax buffer))
                 (second internal-time-units-per-second))
             (tuatara.syntax:syntax-ready-tree syntax)
             ;; quick: the edit's parse starts at once
             (setf (tuatara.syntax::syntax-last-update syntax) (floor second 100))
             (tuatara.buffer:buffer-insert buffer 0 "// a")
             (true (tuatara.syntax:syntax-job syntax) "a quick grammar parses at once")
             (tuatara.syntax:syntax-ready-tree syntax)
             (loop repeat 1000 while (tuatara.syntax:syntax-job syntax)
                   do (sleep 0.01) (tuatara.syntax:catch-up syntax))
             ;; slow, 0.4 s the last time: the edit waits, its tree told of it
             (setf (tuatara.syntax::syntax-last-update syntax) (floor (* 4 second) 10))
             (tuatara.buffer:buffer-insert buffer 0 "// b")
             (false (tuatara.syntax:syntax-job syntax) "a slow grammar waits for a pause")
             (false (tuatara.syntax:syntax-current syntax))
             (let ((wait (tuatara.syntax:refresh-syntax syntax)))
               (true (and wait (< 0.6 wait 0.81)) "about 0.8 s to wait, not ~a" wait))
             ;; typing paused long enough: parsed now
             (setf (tuatara.syntax::syntax-edited syntax) (- (get-internal-real-time) second))
             (false (tuatara.syntax:refresh-syntax syntax))
             (true (tuatara.syntax:syntax-job syntax) "parsed once typing paused")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax parsed-afresh-when-left-alone)
  ;; a tree brought up to date by parses after edits is parsed afresh, in the
  ;; background, once the text is left alone; an edit stops that parse, and one
  ;; given up leaves the tree and its colours as they were
  (flet ((settle (syntax)
           ;; until the parse under way, a parse afresh too, is taken in
           (loop repeat 1000 while (tuatara.syntax:syntax-job syntax)
                 do (sleep 0.01) (tuatara.syntax:catch-up syntax))))
    (let ((buffer (tuatara.buffer:make-buffer "*afresh*" :text (format nil "fn main() {~%    let x = 1;~%}~%")))
          (tuatara.syntax:*syntax-wait* 10))
      (unwind-protect
           (progn
             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
             (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
               (tuatara.syntax:syntax-ready-tree syntax)
               ;; parsed from nothing: nothing to put right
               (false (tuatara.syntax:syntax-patched syntax))
               (false (tuatara.syntax:refresh-syntax syntax))
               (tuatara.buffer:buffer-insert buffer 0 (format nil "// hi~%"))
               (tuatara.syntax:syntax-ready-tree syntax)
               (true (tuatara.syntax:syntax-patched syntax))
               ;; not left alone long enough yet: how long until it is
               (let ((tuatara.syntax:*syntax-refresh-delay* 60))
                 (let ((wait (tuatara.syntax:refresh-syntax syntax)))
                   (true (and wait (< 50 wait 60.01)))))
               (let ((tuatara.syntax:*syntax-refresh-delay* nil))
                 (false (tuatara.syntax:refresh-syntax syntax)))
               ;; left alone long enough: parsed afresh, redisplay not waiting for it
               ;; (the ten times its parse from nothing took left out, as the
               ;; machine may be slow)
               (let ((tuatara.syntax:*syntax-refresh-delay* 0))
                 (setf (tuatara.syntax::syntax-fresh-cost syntax) 0)
                 (false (tuatara.syntax:refresh-syntax syntax))
                 (true (tuatara.syntax::parse-job-refresh (tuatara.syntax:syntax-job syntax))))
               (settle syntax)
               (false (tuatara.syntax:syntax-patched syntax))
               (true (tuatara.syntax:syntax-current syntax))
               (true (tuatara.syntax:syntax-tree syntax))))
        (tuatara.buffer:kill-buffer buffer)))
    ;; an edit stops a parse afresh under way: the parse after the edit follows
    (let* ((text (with-output-to-string (o)
                   (dotimes (i 20000) (format o "fn f~d() {{ let x = ~d; }}~%" i i))))
           (buffer (tuatara.buffer:make-buffer "*afresh*" :text text))
           (tuatara.syntax:*syntax-wait* 60))
      (unwind-protect
           (progn
             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
             (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
               (tuatara.syntax:syntax-ready-tree syntax)
               (tuatara.buffer:buffer-insert buffer 0 (format nil "// a~%"))
               (tuatara.syntax:syntax-ready-tree syntax)
               (let ((tuatara.syntax:*syntax-refresh-delay* 0))
                 ;; a text is left alone ten times as long as its parse from nothing took
                 (let ((wait (tuatara.syntax:refresh-syntax syntax)))
                   (true (and wait
                              (< (* 9 (/ (tuatara.syntax::syntax-fresh-cost syntax) internal-time-units-per-second))
                                 wait))))
                 (setf (tuatara.syntax::syntax-fresh-cost syntax) 0)
                 (tuatara.syntax:refresh-syntax syntax))
               (let ((job (tuatara.syntax:syntax-job syntax)))
                 (true (and job (tuatara.syntax::parse-job-refresh job)))
                 (tuatara.buffer:buffer-insert buffer 0 (format nil "// b~%"))
                 (true (tuatara.syntax::parse-job-obsolete job)))
               (settle syntax)
               (tuatara.syntax:syntax-ready-tree syntax)
               (true (tuatara.syntax:syntax-current syntax))
               (false (tuatara.syntax:syntax-no-refresh syntax))
               (false (tuatara.syntax:syntax-broken syntax))
               ;; a parse afresh given up: the tree kept, not tried again
               (let ((tuatara.syntax:*syntax-refresh-delay* 0)
                     (tuatara.syntax:*syntax-time-limit* 0.0001)
                     (tuatara.syntax:*syntax-time-per-megabyte* 0))
                 (setf (tuatara.syntax::syntax-fresh-cost syntax) 0)
                 (tuatara.syntax:refresh-syntax syntax))
               (settle syntax)
               (true (tuatara.syntax:syntax-no-refresh syntax))
               (false (tuatara.syntax:syntax-broken syntax))
               (true (tuatara.syntax:syntax-tree syntax))
               (let ((tuatara.syntax:*syntax-refresh-delay* 0))
                 (false (tuatara.syntax:refresh-syntax syntax))
                 (false (tuatara.syntax:syntax-job syntax)))))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax large-text-parsed-afresh-holding-one-tree)
  ;; a text larger than *syntax-refresh-keeps-tree* lets go of its tree before
  ;; it is parsed afresh, so that two trees of it are never held at once
  (let ((buffer (tuatara.buffer:make-buffer "*afresh*" :text (format nil "fn main() {~%    let x = 1;~%}~%")))
        (tuatara.syntax:*syntax-wait* 10)
        (tuatara.syntax:*syntax-refresh-keeps-tree* 16))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
           (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
             (tuatara.syntax:syntax-ready-tree syntax)
             (tuatara.buffer:buffer-insert buffer 0 (format nil "// hi~%"))
             (tuatara.syntax:syntax-ready-tree syntax)
             (true (tuatara.syntax:syntax-patched syntax))
             (let ((tuatara.syntax:*syntax-refresh-delay* 0))
               (setf (tuatara.syntax::syntax-fresh-cost syntax) 0)
               (false (tuatara.syntax:refresh-syntax syntax)))
             (false (tuatara.syntax:syntax-tree syntax))
             (true (tuatara.syntax:syntax-job syntax))
             (tuatara.syntax:syntax-ready-tree syntax)
             (true (tuatara.syntax:syntax-tree syntax))
             (true (tuatara.syntax:syntax-current syntax))
             (false (tuatara.syntax:syntax-patched syntax))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax large-text-refresh-stopped-by-an-edit)
  ;; the parse afresh of a text that let go of its tree is stopped by an edit,
  ;; as any parse afresh is; given up as slow, it leaves the text coloured from
  ;; slices, not without colours, and the text is parsed after the next edit
  (flet ((patched (syntax buffer what)
           (tuatara.buffer:buffer-insert buffer 0 what)
           (tuatara.syntax:syntax-ready-tree syntax)
           (true (tuatara.syntax:syntax-patched syntax)))
         (refresh (syntax)
           (let ((tuatara.syntax:*syntax-refresh-delay* 0))
             (setf (tuatara.syntax::syntax-fresh-cost syntax) 0)
             (tuatara.syntax:refresh-syntax syntax)))
         (settle (syntax)
           (loop repeat 1000 while (tuatara.syntax:syntax-job syntax)
                 do (sleep 0.01) (tuatara.syntax:catch-up syntax))))
    (let* ((text (with-output-to-string (o)
                   (dotimes (i 20000) (format o "fn f~d() {{ let x = ~d; }}~%" i i))))
           (buffer (tuatara.buffer:make-buffer "*afresh*" :text text))
           (tuatara.syntax:*syntax-wait* 60)
           (tuatara.syntax:*syntax-refresh-keeps-tree* 16))
      (unwind-protect
           (progn
             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
             (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
               (tuatara.syntax:syntax-ready-tree syntax)
               (patched syntax buffer (format nil "// a~%"))
               (refresh syntax)
               (false (tuatara.syntax:syntax-tree syntax))
               (let ((job (tuatara.syntax:syntax-job syntax)))
                 (true job)
                 (tuatara.buffer:buffer-insert buffer 0 (format nil "// b~%"))
                 (true (tuatara.syntax::parse-job-obsolete job) "an edit stops the parse afresh"))
               (settle syntax)
               (tuatara.syntax:syntax-ready-tree syntax)
               (true (tuatara.syntax:syntax-current syntax))
               ;; given up as slow: no tree, yet not given up on
               (patched syntax buffer (format nil "// c~%"))
               (let ((tuatara.syntax:*syntax-time-limit* 0.0001)
                     (tuatara.syntax:*syntax-time-per-megabyte* 0))
                 (refresh syntax)
                 (settle syntax))
               (false (tuatara.syntax:syntax-broken syntax))
               (false (tuatara.syntax:syntax-tree syntax))
               (true (tuatara.syntax:syntax-no-refresh syntax))
               (false (refresh syntax))
               (false (tuatara.syntax:syntax-job syntax))
               (tuatara.buffer:buffer-insert buffer 0 (format nil "// d~%"))
               (true (tuatara.syntax:syntax-ready-tree syntax) "parsed after the next edit")))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax colours-before-the-whole-parse)
  ;; a text too large to parse whole: the lines shown are coloured from a parse
  ;; of them and the text near them, as a parse of the whole text colours them
  (let* ((text (with-output-to-string (s)
                 (dotimes (i 400) (format s "fn f~d(p: u8) -> u8 {~%    g(p, \"line ~d\") // note~%}~%" i i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-slice*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0)))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-size-limit* 1000)
                (tuatara.syntax::*syntax-slice-reach* 200)
                (syntax (tuatara.syntax:attach-syntax buffer grammar))
                (start (search "fn f200(" text))
                (end (search "fn f203(" text)))
           (true (tuatara.syntax:syntax-too-big syntax))
           (false (tuatara.syntax:syntax-ready-tree syntax))
           (let ((shown (first (tuatara.syntax:syntax-highlights syntax query faces (list (cons start end))))))
             (true shown)
             (is equal (multiple-value-bind (tree rope parser) (parse-string "rust" text)
                         (unwind-protect (tuatara.syntax:rich-highlights query tree rope start end faces)
                           (release-parse tree parser)))
                 shown)))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax limits)
  ;; a text over the size limit is not parsed until it shrinks
  (let ((buffer (tuatara.buffer:make-buffer "*syntax-limit*" :text (make-string 300 :initial-element #\x))))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-size-limit* 200)
                (syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "rust"))))
           (true (tuatara.syntax:syntax-too-big syntax))
           (false (tuatara.syntax:syntax-ready-tree syntax))
           (tuatara.buffer:buffer-delete buffer 0 250)
           (let ((tuatara.syntax:*syntax-wait* 30))
             (true (tuatara.syntax:syntax-ready-tree syntax)))
           (false (tuatara.syntax:syntax-too-big syntax)))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer)))
  ;; a file visited safely gets no mode by itself, and is never given to a
  ;; parser, even in the mode of its language
  (let* ((directory (uiop:ensure-directory-pathname (merge-pathnames (format nil "tuatara-syntax-~a/" (random 1000000))
                                                                      (uiop:temporary-directory))))
         (path (merge-pathnames "evidence.rs" directory)))
    (ensure-directories-exist path)
    (unwind-protect
         (progn
           (with-open-file (o path :direction :output) (write-string "fn main() {}" o))
           (let ((buffer (tuatara.io:visit-file path :safe t)))
             (unwind-protect
                  (progn
                    (true (tuatara.io:safe-visit-p buffer))
                    (is eq 'tuatara.modes:fundamental-mode (type-of (tuatara.modes:buffer-major-mode buffer)))
                    (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
                    (false (tuatara.syntax:buffer-syntax buffer)))
               (tuatara.buffer:kill-buffer buffer))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(define-test (syntax language-modes)
  (is eq 'tuatara.defaults::rust-mode (tuatara.modes:mode-for-file #p"/src/main.rs"))
  (is eq 'tuatara.defaults::bash-mode (tuatara.modes:mode-for-file #p"/bin/run.sh"))
  (is eq 'tuatara.defaults::bash-mode (tuatara.modes:mode-for-file #p"/home/me/.bashrc"))
  (is eq 'tuatara.defaults::bash-mode (tuatara.modes:mode-for-file #p"/pkg/PKGBUILD"))
  (is eq 'tuatara.defaults::bash-mode (tuatara.modes:mode-for-file #p"/usr/share/bash-completion/completions/git"))
  (is eq 'tuatara.defaults::bash-mode (tuatara.modes:mode-for-file #p"/bin/script" "#!/usr/bin/env bash"))
  (is eq 'tuatara.defaults::bash-mode (tuatara.modes:mode-for-file #p"/bin/script" "#!/bin/sh -e"))
  (is eq 'tuatara.defaults::lisp-mode (tuatara.modes:mode-for-file #p"/src/x.lisp"))
  (dolist (name '("/src/Containerfile" "/src/Dockerfile" "/src/containerfile" "/src/Containerfile.dev"
                  "/src/Dockerfile.rust" "/src/app.dockerfile" "/src/app.containerfile"))
    (is eq 'tuatara.defaults::containerfile-mode (tuatara.modes:mode-for-file (pathname name)) name))
  ;; entering a language's mode parses the buffer; leaving it stops
  (let ((buffer (tuatara.buffer:make-buffer "*syntax-mode*" :text "fn main() {}")))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
           (true (tuatara.syntax:buffer-syntax buffer))
           (is string= "rust"
               (tuatara.syntax:grammar-name (tuatara.syntax:syntax-grammar (tuatara.syntax:buffer-syntax buffer))))
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::text-mode)
           (false (tuatara.syntax:buffer-syntax buffer)))
      (tuatara.buffer:kill-buffer buffer))))

(defun colour-session (keys text extension &key (width 60))
  "Run KEYS on a file with EXTENSION holding TEXT; return the fake frontend."
  (let* ((directory (uiop:ensure-directory-pathname (merge-pathnames (format nil "tuatara-syntax-~a/" (random 1000000))
                                                                      (uiop:temporary-directory))))
         (path (merge-pathnames (format nil "sample.~a" extension) directory)))
    (ensure-directories-exist path)
    (with-open-file (o path :direction :output) (write-string text o))
    (unwind-protect
         (multiple-value-bind (f editor) (run-keys keys :file path :width width)
           (tuatara.buffer:kill-buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
           f)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-file-session (((f editor) keys text extension) &body body)
  "Run KEYS on a file with EXTENSION holding TEXT, and BODY with F and EDITOR
bound to the fake frontend and the editor; the file and its buffer go afterwards."
  (let ((directory (gensym "DIRECTORY")) (path (gensym "PATH")))
    `(let* ((,directory (uiop:ensure-directory-pathname
                         (merge-pathnames (format nil "tuatara-syntax-~a/" (random 1000000)) (uiop:temporary-directory))))
            (,path (merge-pathnames (format nil "sample.~a" ,extension) ,directory)))
       (ensure-directories-exist ,path)
       (with-open-file (o ,path :direction :output) (write-string ,text o))
       (unwind-protect
            (multiple-value-bind (,f ,editor) (run-keys ,keys :file ,path :width 60)
              (declare (ignorable ,f))
              (unwind-protect (progn ,@body)
                (tuatara.buffer:kill-buffer (tuatara.display:window-buffer (tuatara.command:editor-window ,editor)))))
         (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore)))))

(defun session-region-text (editor)
  "The text of the active region of EDITOR's current buffer, or NIL when none is active."
  (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
    (when (tuatara.buffer:buffer-mark-active-p b)
      (multiple-value-bind (start end) (tuatara.buffer:buffer-region b)
        (tuatara.buffer:buffer-string b :start start :end end)))))

(define-test (syntax rules-compiled-in-the-background)
  ;; the rules of a language are compiled in the background the first time they
  ;; are needed: the text shows at once, its colours when they are compiled
  (let ((language (tuatara.defaults::find-language 'verilog)))
    (setf (tuatara.defaults::language-query language) nil
          (tuatara.defaults::language-injection-query language) nil
          (tuatara.defaults::language-locals-query language) nil)
    (let ((tuatara.defaults::*rules-wait* 0)
          (tuatara-user:*grammars-on* '(:common verilog)))
      (with-file-session ((f editor) "" (format nil "module m(input a, output b);~%  assign b = a;~%endmodule~%") "v")
        (let ((thread (gethash language tuatara.defaults::*warming*)))
          (when thread
            (is equal '() (aref (tuatara.frontend.fake:fake-spans f) 0))
            (sb-thread:join-thread thread :default nil)))
        (true (tuatara.defaults::rules-ready-p language))
        (let ((tuatara.command:*editor* editor)) (tuatara.command:redisplay editor))
        (true (plusp (length (aref (tuatara.frontend.fake:fake-spans f) 0))))))))

(define-test (syntax long-lines-coloured-where-shown)
  ;; a line scrolled sideways is coloured only where it shows: the rest of a
  ;; line of megabytes (a minified script) is not looked at
  (let* ((text (format nil "~{~a~}~%" (loop for i below 2000 collect (format nil "function f~d(a){return a+~d};" i i))))
         (rows (tuatara.display:layout (tuatara.text:string->rope text) 0 80 3 :hscroll 30000)))
    (destructuring-bind ((start . end)) (tuatara.display:shown-ranges rows)
      (true (<= 29000 start 30000))
      (true (<= (- end start) 200))))
  (let ((text (format nil "~{~a~}~%" (loop for i below 3000 collect (format nil "function f~d(a){return a+~d};" i i)))))
    (with-file-session ((f editor) "<end>" text "js")
      ;; the end of the line, coloured
      (true (find :keyword (aref (tuatara.frontend.fake:fake-spans f) 0)
                  :key (lambda (s) (let ((face (third s))) (if (listp face) (first face) face))))))))

(define-modal-test (syntax marking-expressions)
  ;; m I and m A select inside and around the brackets around point, the
  ;; grammar leaving out the bracket in the string; again at once, one pair out
  (let ((text "(a (b \"x ) y\" c) d)"))
    (with-file-session ((f editor) "C-u 1 4 l m I" text "lisp")
      (is string= "b \"x ) y\" c" (session-region-text editor))
      (is = 4 (session-point editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Marked inner expression")))
    (with-file-session ((f editor) "C-u 1 4 l m I m I" text "lisp")
      (is string= "a (b \"x ) y\" c) d" (session-region-text editor)))
    (with-file-session ((f editor) "C-u 1 4 l m A" text "lisp")
      (is string= "(b \"x ) y\" c)" (session-region-text editor)))
    (with-file-session ((f editor) "C-u 1 4 l C-u 2 m A" text "lisp")
      (is string= text (session-region-text editor)))
    (with-file-session ((f editor) "C-u 2 m A" text "lisp")
      (false (session-region-text editor)))
    ;; on a bracket: that bracket's pair
    (with-file-session ((f editor) "C-u 3 l m A" text "lisp")
      (is string= "(b \"x ) y\" c)" (session-region-text editor)))
    (with-file-session ((f editor) "C-u 1 5 l m A" text "lisp")
      (is string= "(b \"x ) y\" c)" (session-region-text editor)))
    ;; no pair further out, and an empty pair inside
    (with-file-session ((f editor) "C-u 1 4 l m A m A m A" text "lisp")
      (true (tuatara.frontend.fake:fake-frame-showing f "Not inside a balanced expression")))
    (with-file-session ((f editor) "l m I" "()" "lisp")
      (true (tuatara.frontend.fake:fake-frame-showing f "Empty expression"))
      (false (session-region-text editor)))
    ;; with no grammar every bracket counts, the one in the string too
    (with-file-session ((f editor) "C-u 1 4 l m I" text "txt")
      (is string= "a (b \"x ) y\" c" (session-region-text editor)))))

(define-modal-test (syntax commenting-lines)
  ;; C comments or uncomments whole lines: the marker at the smallest
  ;; indentation, blank lines left alone, one undo
  (flet ((after (keys text extension)
           (let (result)
             (with-file-session ((f editor) keys text extension)
               (setf result (session-text editor)))
             result)))
    (is string= (format nil ";; (foo)~%;;   (bar)~%") (after "V j C" (format nil "(foo)~%  (bar)~%") "lisp"))
    (is string= (format nil "(foo)~%  (bar)~%") (after "V j C" (format nil ";; (foo)~%;;   (bar)~%") "lisp"))
    (is string=
        (format nil "  ;; (foo)~%~%  ;;   (bar)~%")
        (after "V j j C" (format nil "  (foo)~%~%    (bar)~%") "lisp"))
    ;; lines not all commented are commented once more
    (is string= (format nil ";; ;; a~%;; (b)~%") (after "V j C" (format nil ";; a~%(b)~%") "lisp"))
    (is string= (format nil "header~%") (after "C" (format nil ";;;; header~%") "lisp"))
    ;; the current line only, without a selection
    (is string= (format nil "  // let x = 1;~%  foo();~%") (after "C" (format nil "  let x = 1;~%  foo();~%") "rs"))
    (is string= (format nil "x~%") (after "C" (format nil "//x~%") "rs"))
    (is string= (format nil "# echo a~%#   echo b~%") (after "V j C" (format nil "echo a~%  echo b~%") "sh"))
    ;; undone in one step
    (is string= (format nil "(foo)~%  (bar)~%") (after "V j C u" (format nil "(foo)~%  (bar)~%") "lisp"))
    ;; a buffer with no comments says so and changes nothing
    (with-file-session ((f editor) "C" "plain" "txt")
      (is string= "plain" (session-text editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "No comment syntax is defined")))
    ;; lines without text are said to be so, not to have no comment syntax
    (with-file-session ((f editor) "C" (format nil "~%") "lisp")
      (is string= (format nil "~%") (session-text editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "No line with text to comment")))))

(define-modal-test (syntax indenting-leaves-text-alone)
  ;; indenting lines leaves the blanks of lines inside a comment or a string
  ;; begun on a line before, and of a line a string runs up to: they are text
  (flet ((indented (text mode)
           (let ((buffer (tuatara.buffer:make-buffer "*indent-text*" :text text)))
             (unwind-protect
                  (progn
                    (tuatara.modes:set-major-mode buffer mode)
                    (let ((tuatara.syntax:*syntax-wait* 10))
                      (tuatara.syntax:syntax-ready-tree (tuatara.syntax:buffer-syntax buffer))
                      (tuatara.defaults::indent-lines buffer 0 (tuatara.buffer:buffer-size buffer)))
                    (tuatara.buffer:buffer-string buffer))
               (tuatara.buffer:kill-buffer buffer)))))
    (let ((python (format nil "def f():~%    \"\"\"Doc.~%       kept as it is~%    \"\"\"~%    x = '''~%  raw~%'''~%    return x~%")))
      (is string= python (indented python 'tuatara.defaults::python-mode)))
    (let ((java (format nil "/**~% * Doc.~% *   kept~% */~%class A {~%  int x;~%}~%")))
      (is string= java (indented java 'tuatara.defaults::java-mode)))
    ;; C-M-\ (indent-region) does it to the selection, and without one says so
    (let (result)
      (with-file-session ((f editor) "V j C-M-\\" (format nil "class A {~%int x;~%}~%") "java")
        (setf result (session-text editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Indented 1 line")))
      (is string= (format nil "class A {~%  int x;~%}~%") result))
    (with-file-session ((f editor) "C-M-\\" (format nil "class A {~%int x;~%}~%") "java")
      (true (tuatara.frontend.fake:fake-frame-showing f "No selection: indent-region was not run")))
    ;; the lines around them are indented still
    (is string= (format nil "class A {~%  /*~%   * x~%   */~%  int y;~%}~%")
        (indented (format nil "class A {~%/*~%   * x~%   */~%int y;~%}~%") 'tuatara.defaults::java-mode))))

(define-modal-test (syntax commenting-with-ends)
  ;; a language whose comments have an end (HTML, CSS) comments each line
  ;; between them, and uncomments it again
  (flet ((after (keys text extension)
           (let (result)
             (with-file-session ((f editor) keys text extension)
               (setf result (session-text editor)))
             result)))
    (is string= (format nil "<!-- <p>a</p> -->~%") (after "C" (format nil "<p>a</p>~%") "html"))
    (is string= (format nil "<p>a</p>~%") (after "C" (format nil "<!-- <p>a</p> -->~%") "html"))
    (is string= (format nil "  /* a { } */~%  /* b { } */~%") (after "V j C" (format nil "  a { }~%  b { }~%") "css"))
    ;; a blank line is left alone, the others line up
    (is string= (format nil "/* a { } */~%~%/*   b { } */~%") (after "V j j C" (format nil "a { }~%~%  b { }~%") "css"))))

(define-modal-test (syntax comment-syntax-in-definitions)
  ;; each language's comments as its mode's definition gives them, or the definition of the mode it is made from
  (loop for (mode line block)
          in '((tuatara.defaults::lisp-mode (";" ";;") (nil)) (tuatara.defaults::lisp-interaction-mode (";" ";;") (nil))
               (tuatara.defaults::lisp-repl-mode (";" ";;") (nil)) (tuatara.defaults::emacs-lisp-mode (";" ";;") (nil))
               (tuatara.defaults::scheme-mode (";" ";;") (nil)) (tuatara.defaults::wat-mode (";;" ";;") (nil))
               (tuatara.defaults::rust-mode ("//" "//") (nil)) (tuatara.defaults::c-mode ("//" "//") (nil))
               (tuatara.defaults::js-mode ("//" "//") (nil)) (tuatara.defaults::bash-mode ("#" "#") (nil))
               (tuatara.defaults::containerfile-mode ("#" "#") (nil)) (tuatara.defaults::python-mode ("#" "#") (nil))
               (tuatara.defaults::org-mode ("#" "#") (nil)) (tuatara.defaults::git-commit-mode ("#" "#") (nil))
               (tuatara.defaults::yaml-mode ("#" "#") (nil)) (tuatara.defaults::docker-compose-mode ("#" "#") (nil))
               (tuatara.defaults::sql-mode ("--" "--") (nil)) (tuatara.defaults::haskell-mode ("--" "--") (nil))
               (tuatara.defaults::erlang-mode ("%%" "%%") (nil)) (tuatara.defaults::latex-mode ("%" "%") (nil))
               (tuatara.defaults::fortran-mode ("!" "!") (nil)) (tuatara.defaults::vimrc-mode ("\"" "\"") (nil))
               (tuatara.defaults::forth-mode ("\\" "\\") (nil)) (tuatara.defaults::tla-mode ("\\*" "\\*") (nil))
               (tuatara.defaults::basic-mode ("REM" "REM") (nil))
               (tuatara.defaults::jj-description-mode ("JJ:" "JJ:") (nil))
               (tuatara.defaults::html-mode (nil) ("<!--" "-->")) (tuatara.defaults::css-mode (nil) ("/*" "*/"))
               (tuatara.defaults::ocaml-mode (nil) ("(*" "*)")) (tuatara.defaults::jinja2-mode (nil) ("{#" "#}"))
               (tuatara.defaults::uxntal-mode (nil) ("(" ")")) (tuatara.defaults::vento-mode (nil) ("{{#" "#}}"))
               (tuatara.defaults::text-mode (nil) (nil)) (tuatara.defaults::json-mode (nil) (nil))
               (tuatara.modes:fundamental-mode (nil) (nil)))
        do (let ((instance (make-instance mode)))
             (is equal line (multiple-value-list (tuatara.modes:mode-comment-syntax instance)) "~(~a~)" mode)
             (is equal block (multiple-value-list (tuatara.modes:mode-block-comment-syntax instance)) "~(~a~)" mode)))
  ;; C comments a line of a language among those made from Helix's as its definition says
  (flet ((after (keys text extension)
           (let (result)
             (with-file-session ((f editor) keys text extension)
               (setf result (session-text editor)))
             result)))
    (is string= (format nil "-- select 1;~%") (after "C" (format nil "select 1;~%") "sql"))
    (is string= (format nil "%% f() -> ok.~%") (after "C" (format nil "f() -> ok.~%") "erl"))
    ;; a language whose grammar is off would ask first, taking C as the answer
    (let ((tuatara-user:*grammars-on* '(:common jinja)))
      (is string= (format nil "{# a #}~%") (after "C" (format nil "a~%") "j2")))))

(define-modal-test (syntax indenting-lisp)
  ;; > indents Lisp: indent-before.lisp, indented whole, gives indent-after.lisp
  (let ((tuatara.syntax:*syntax-wait* 10))
    (flet ((after (keys text)
             (let (result)
               (with-file-session ((f editor) keys text "lisp")
                 (setf result (session-text editor)))
               result))
           (body (text)
             ;; without the two lines of heading, which differ
             (subseq text (1+ (position #\Newline text :start (1+ (position #\Newline text)))))))
      (is string= (body (uiop:read-file-string (syntax-sample "indent-after.lisp")))
          (body (after "% >" (uiop:read-file-string (syntax-sample "indent-before.lisp")))))
      ;; one line is indented as TAB indents it; in a region a line lines up
      ;; with the one before it at its depth, as with indent-region
      (is string= (format nil "(~% foo bar~%     baz)~%") (after "j j >" (format nil "(~% foo bar~%baz)~%")))
      (is string= (format nil "(~% foo bar~% baz)~%") (after "% >" (format nil "(~% foo bar~%baz)~%")))
      ;; the lines a selection touches
      (is string= (format nil "(when x~%  (foo)~%  (bar))~%") (after "j V j >" (format nil "(when x~%(foo)~%(bar))~%")))
      ;; a bracket at the start of a line in a docstring starts no form
      (is string= (format nil "(defun f ()~%  \"A list:~%(1 2)~%\"~%  (list 1~%        2))~%")
          (after "j j j j j >" (format nil "(defun f ()~%  \"A list:~%(1 2)~%\"~%  (list 1~%2))~%")))
      ;; a line inside a string stays as it is
      (is string=
          (format nil "(defun f ()~%  \"A list:~%(1 2)\")~%")
          (after "j j >" (format nil "(defun f ()~%  \"A list:~%(1 2)\")~%")))
      ;; text the grammar cannot read is indented all the same
      (is string= (format nil "(defun f ()~%  (let ((2^n 4))~%    (print 2^n)))~%")
          (after "j j >" (format nil "(defun f ()~%  (let ((2^n 4))~%(print 2^n)))~%")))
      ;; undone in one step
      (is string= (format nil "(when x~%(foo)~%(bar))~%") (after "% > u" (format nil "(when x~%(foo)~%(bar))~%")))))
  ;; a buffer whose mode has no rules for indenting says so
  (with-file-session ((f editor) ">" "plain" "txt")
    (is string= "plain" (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "No indentation rules for"))))

(define-modal-test (syntax indenting-new-lines)
  ;; RET, o and O put the new line at its column as the language's mode
  ;; indents it, point where its text begins
  (let ((tuatara.syntax:*syntax-wait* 30) (tuatara.defaults::*rules-wait* 30))
    (flet ((after (keys text extension)
             (let (result)
               (with-file-session ((f editor) keys text extension)
                 (setf result (session-text editor)))
               result)))
      (is string= (format nil "(defun f ()~%  (g)~%") (after "A RET ( g ) C-g" (format nil "(defun f ()~%") "lisp"))
      ;; a line begun and left blank loses its blanks
      (is string= (format nil "(defun f ()~%~%") (after "A RET C-g" (format nil "(defun f ()~%") "lisp"))
      (is string= (format nil "(defun f ()~%~%  x~%") (after "A RET RET x C-g" (format nil "(defun f ()~%") "lisp"))
      ;; one u undoes RET and the indenting with it
      (is string= (format nil "(defun f ()~%") (after "A RET C-g u" (format nil "(defun f ()~%") "lisp"))
      (is string= (format nil "(let ((a 1))~%  a)~%") (after "A RET a ) C-g" (format nil "(let ((a 1))~%") "lisp"))
      ;; a package's settings after :config two columns in, as Emacs's use-package
      (is string=
          (format nil "(load-package \"showing\"~%  :config)~%")
          (after "A RET : c o n f i g ) C-g" (format nil "(load-package \"showing\"~%") "lisp"))
      (is string= (format nil "fn main() {~%    x~%}~%") (after "o x C-g" (format nil "fn main() {~%}~%") "rs"))
      (is string= (format nil "fn main() {~%    x~%}~%") (after "j O x C-g" (format nil "fn main() {~%}~%") "rs"))
      (is string=
          (format nil "if true; then~%  echo a~%fi~%")
          (after "o e c h o SPC a C-g" (format nil "if true; then~%fi~%") "sh"))
      ;; O leaves the line it pushes down as it was
      (is string=
          (format nil "fn main() {~%    x~%        }~%")
          (after "j O x C-g" (format nil "fn main() {~%        }~%") "rs"))
      ;; a buffer with no rules for indenting: column 0, as before
      (is string= (format nil "  words~%more~%") (after "A RET m o r e C-g" (format nil "  words~%") "txt"))
      ;; a Python block goes on after its last line (@extend), but not after its return
      (is string=
          (format nil "def f(x):~%    y = x~%    z~%")
          (after "j A RET z C-g" (format nil "def f(x):~%    y = x~%") "py"))
      (is string=
          (format nil "def f(x):~%    return x~%z~%")
          (after "j A RET z C-g" (format nil "def f(x):~%    return x~%") "py"))
      (is string=
          (format nil "def f(x):~%    y = x~%    z~%")
          (after "j o z C-g" (format nil "def f(x):~%    y = x~%") "py"))
      ;; nested: the innermost block reaches on
      (is string= (format nil "def f(x):~%    if x:~%        y = 1~%        z~%")
          (after "j j A RET z C-g" (format nil "def f(x):~%    if x:~%        y = 1~%") "py"))
      ;; a Go block's closing brace is not passed by it: spaces, or a tab where Go is set to have tabs
      (is string= (format nil "func f() {~%    x~%}~%") (after "o x C-g" (format nil "func f() {~%}~%") "go"))
      (with-mode-tabs ((go :tabs t))
        (is string= (format nil "func f() {~%~cx~%}~%" #\Tab) (after "o x C-g" (format nil "func f() {~%}~%") "go"))))
    ;; turned off in the init file: column 0
    (let ((tuatara.defaults::*indent-new-lines* nil))
      (let (result)
        (with-file-session ((f editor) "o x C-g" (format nil "fn main() {~%}~%") "rs")
          (setf result (session-text editor)))
        (is string= (format nil "fn main() {~%x~%}~%") result)))))

(define-modal-test (syntax new-line-in-a-block-not-closed-yet)
  ;; RET after a shell block's opening line puts the new line inside the block
  ;; before its closing word is typed, as it does once the block is closed
  (let ((tuatara.syntax:*syntax-wait* 30) (tuatara.defaults::*rules-wait* 30))
    (flet ((column (text)
             (let (result)
               (with-file-session ((f editor) "M-> A RET x C-g" text "sh")
                 (setf result (session-text editor)))
               (let ((line (find "x" (uiop:split-string result :separator '(#\Newline))
                                 :test #'string= :key (lambda (line) (string-left-trim " " line)) :from-end t)))
                 (and line (position #\x line))))))
      (loop for (text expected)
              in '(("if [ -n \"$1\" ]; then" 2) ("if true; then~%  echo a" 2) ("if a; then~%  x~%else" 2)
                   ("if a; then~%  x~%elif b; then" 2) ("if a; then~%  if b; then" 4)
                   ("for a in b; do" 2) ("while true; do" 2) ("until a; do" 2) ("select a in b c; do" 2)
                   ("f() {" 2) ("function f {" 2) ("f() {~%  echo a" 2) ("{" 2)
                   ("case $1 in" 2) ("case $1 in~%  a)" 4) ("case $1 in~%  a) echo;;" 2)
                   ("case $1 in~%  a)~%    echo" 4) ("case $1 in~%  a)~%    echo~%    ;;" 2)
                   ;; as yet a blank line ends a block not closed, and an unclosed function
                   ;; reads as one piece of text the grammar cannot place: Emacs gives 2 and 6
                   ("if a; then~%" 0) ("f() {~%  case $1 in~%    a)" 4)
                   ;; closed, the line after is outside
                   ("if true; then~%  echo~%fi" 0) ("for a in b; do~%  x~%done" 0)
                   ("case x in~%  a) echo;;~%esac" 0) ("case x in~%  a)~%esac" 0))
            do (is = expected (column (format nil text)) "after ~s" text)))))

(define-test (syntax indenting-lisp-quickly)
  ;; a form of 100,000 lines is indented in one pass, and one line at its end
  ;; without reading more than that form
  (let* ((text (with-output-to-string (out)
                 (format out "(defparameter *table*~%'(")
                 (dotimes (i 100000) (format out "(~d \"row ~d\" :key ~d)~%" i i (* 7 i)))
                 (format out "))~%")))
         (buffer (tuatara.buffer:make-buffer "*indent*" :text text)))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::lisp-mode)
           (let ((tuatara.syntax:*syntax-wait* 60))
             (tuatara.syntax:syntax-ready-tree (tuatara.syntax:buffer-syntax buffer)))
           (let ((start (thread-cpu-time)))
             (is = 100001 (tuatara.defaults::indent-lines buffer 0 (tuatara.buffer:buffer-size buffer)))
             (true (< (- (thread-cpu-time) start) (* 2 internal-time-units-per-second))))
           (is string= "    (99999 \"row 99999\" :key 699993)"
               (let ((line (tuatara.buffer:buffer-goto-line buffer 100000)))
                 (tuatara.buffer:buffer-string buffer :start line :end (tuatara.buffer:buffer-line-end buffer line))))
           (let ((line (tuatara.buffer:buffer-goto-line buffer 100000))
                 (start (thread-cpu-time)))
             (tuatara.buffer:buffer-edit buffer (vector (tuatara.text:make-edit line (+ line 3))))
             (is = 1 (tuatara.defaults::indent-lines buffer line line))
             (true (< (- (thread-cpu-time) start) (* 1/2 internal-time-units-per-second)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax indenting-a-long-line-quickly)
  ;; the line after a line break typed into JSON of one long line is indented
  ;; by the nodes around its start, without reading the rest of that line
  (flet ((indented (records)
           (let ((buffer (tuatara.buffer:make-buffer
                          "*indent*" :text (format nil "{\"records\":[~%~{{\"id\":~d,\"tags\":[\"a\",\"b\"]}~^,~}]}"
                                                   (loop for i below records collect i)))))
             (unwind-protect
                  (progn
                    (tuatara.modes:set-major-mode buffer 'tuatara.defaults::json-mode)
                    (let ((tuatara.syntax:*syntax-wait* 60))
                      (tuatara.syntax:syntax-ready-tree (tuatara.syntax:buffer-syntax buffer)))
                    (let* ((line (tuatara.buffer:buffer-goto-line buffer 1))
                           (before (bytes-consed)))
                      (tuatara.defaults::indent-lines buffer line line)
                      (let ((made (- (bytes-consed) before)))
                        (values (tuatara.defaults::line-indent-column (tuatara.buffer:buffer-text buffer) 1) made))))
               (tuatara.buffer:kill-buffer buffer)))))
    (let ((short (indented 3)))
      (multiple-value-bind (column made) (indented 50000)
        (is = short column)
        (true (< made (* 64 1024)))))))

(define-modal-test (syntax indenting-by-the-tree)
  ;; Rust and shell scripts are indented by their languages' rules: the samples,
  ;; every line indented as expected, stay as they are, and come back from the
  ;; left margin, but for lines inside strings, which keep their blanks
  (flet ((indented (text mode)
           (let ((buffer (tuatara.buffer:make-buffer "*indent*" :text text)))
             (unwind-protect
                  (progn
                    (tuatara.modes:set-major-mode buffer mode)
                    (let ((tuatara.syntax:*syntax-wait* 10))
                      (tuatara.syntax:syntax-ready-tree (tuatara.syntax:buffer-syntax buffer))
                      (tuatara.defaults::indent-lines buffer 0 (tuatara.buffer:buffer-size buffer)))
                    (tuatara.buffer:buffer-string buffer))
               (tuatara.buffer:kill-buffer buffer))))
         (flat (text)
           (format nil "~{~a~^~%~}" (mapcar (lambda (line) (string-left-trim " " line))
                                            (uiop:split-string text :separator '(#\Newline))))))
    (let ((rust (uiop:read-file-string (syntax-sample "indentation/rust.rs")))
          (shell (uiop:read-file-string (syntax-sample "indentation/bash.sh"))))
      (is string= rust (indented rust 'tuatara.defaults::rust-mode))
      (is string= shell (indented shell 'tuatara.defaults::bash-mode))
      (is string= (cl-ppcre:regex-replace-all "(?m)^ +(indented (in string\";|raw\"#;))$" rust "\\1")
          (indented (flat rust) 'tuatara.defaults::rust-mode))
      (is string= shell (indented (flat shell) 'tuatara.defaults::bash-mode)))
    ;; C, whose sample is indented two columns a level; four is the level here
    (let ((c (uiop:read-file-string (syntax-sample "indentation/c.c")))
          (language (language-named 'c)))
      (let ((level (tuatara.defaults::language-indent language)))
        (unwind-protect
             (progn
               (tuatara-user:set-indentation 'c 2)
               (is string= c (indented c 'tuatara.defaults::c-mode))
               (is string= c (indented (flat c) 'tuatara.defaults::c-mode)))
          (setf (tuatara.defaults::language-indent language) level)))
      (is = 4 (tuatara.defaults::language-indent language))))
  ;; > in a Rust or shell buffer, on one line or the lines a selection touches
  (flet ((after (keys text extension)
           (let (result)
             (with-file-session ((f editor) keys text extension)
               (setf result (session-text editor)))
             result)))
    (is string=
        (format nil "fn f() {~%    let x = 1;~%}~%")
        (after "j >" (format nil "fn f() {~%let x = 1;~%}~%") "rs"))
    (is string=
        (format nil "if true; then~%  echo a~%fi~%")
        (after "j V j >" (format nil "if true; then~%echo a~%  fi~%") "sh"))
    (is string=
        (format nil "if true; then~%echo a~%  fi~%")
        (after "j V j > u" (format nil "if true; then~%echo a~%  fi~%") "sh"))))

;; > in a note's source block indents its lines as the same lines are indented
;; in a file of the block's language, the block's own indentation kept as the
;; column they begin from; the note's own lines, and a block in a language no
;; mode edits, stay as they are
(define-modal-test (syntax indenting-source-blocks)
  (let ((tuatara.syntax:*syntax-wait* 10) (tuatara.defaults::*rules-wait* 30))
    (flet ((after (keys text extension)
             (let (result)
               (with-file-session ((f editor) keys text extension)
                 (setf result (session-text editor)))
               result))
           (note (language code base)
             ;; CODE in a block of LANGUAGE, each of its lines and the block's set in by BASE
             (format nil "  Words~%~a#+begin_src ~a~%~{~@[~a~]~a~%~}~a#+end_src~%After~%"
                     base language
                     (loop for line in (uiop:split-string (string-right-trim '(#\Newline) code)
                                                          :separator '(#\Newline))
                           collect (and (plusp (length line)) base) collect line)
                     base)))
      ;; the grammars loaded first: a file opened while its grammar loads, in
      ;; the background, is not parsed yet, and > says so and leaves it
      (dolist (language '("bash" "lisp" "python"))
        (true (tuatara.syntax:find-grammar
               (tuatara.defaults::language-grammar (tuatara.defaults::org-src-language language)))
              "the ~a grammar is loaded" language))
      (loop for (language extension code)
              in `(("bash" "sh" ,(format nil "f() {~%if true; then~%echo a~%  fi~%}~%"))
                   ("lisp" "lisp" ,(format nil "(defun f (x)~%(when x~%(print x)~%      x))~%"))
                   ("python" "py" ,(format nil "def f(x):~%  if x:~%    return 1~%  return 2~%")))
            for indented = (after "% >" code extension)
            do (false (string= code indented) "~a is indented in a file" language)
               (dolist (base '("" "  "))
                 (is string= (note language indented base) (after "% >" (note language code base) "org")
                     "a ~a block set in by ~d" language (length base))))
      ;; a selection reaching past the block's first or last line
      (is string= (format nil "  Words~%#+begin_src sh~%if true; then~%  echo a~%  fi~%#+end_src~%")
          (after "V j j j >" (format nil "  Words~%#+begin_src sh~%if true; then~%echo a~%  fi~%#+end_src~%") "org"))
      (is string= (format nil "#+begin_src sh~%if true; then~%  echo a~%fi~%  #+end_src~%  After~%")
          (after "j j V j j j >" (format nil "#+begin_src sh~%if true; then~%echo a~%  fi~%  #+end_src~%  After~%")
                 "org"))
      ;; a block in a language no mode edits, and one with none named
      (dolist (head '("#+begin_src no-such-language" "#+begin_src"))
        (let ((text (format nil "~a~%if true; then~%echo a~%  fi~%#+end_src~%" head)))
          (is string= text (after "% >" text "org") "~a" head))))))

;; a new line in a note's source block goes to its column in the block's
;; language; while the program parsing the code is starting it stays where it
;; is, with nothing said
(define-modal-test (syntax typing-a-line-in-a-source-block)
  (let ((tuatara.syntax:*syntax-wait* 10) (tuatara.defaults::*rules-wait* 30))
    (flet ((after (keys text)
             (let (result)
               (with-file-session ((f editor) keys text "org")
                 (setf result (session-text editor)))
               result))
           (note (base &rest lines)
             ;; LINES in a block, it and each of them set in by BASE
             (format nil "~{~a~%~}" (mapcar (lambda (line) (concatenate 'string base line))
                                           `("#+begin_src sh" ,@lines "#+end_src")))))
      (dolist (base '("" "  "))
        (is string= (note base "if true; then" "  x" "  echo a" "fi")
            (after "j A RET x C-g" (note base "if true; then" "  echo a" "fi"))
            "a block set in by ~d" (length base)))
      (flet ((said ()
               (let ((messages (tuatara.buffer:find-buffer "*Messages*")))
                 (if messages
                     (length (cl-ppcre:all-matches "No syntax tree" (tuatara.buffer:buffer-string messages)))
                     0))))
        (let ((before (said)))
          (sb-int:encapsulate 'tuatara.syntax:buffer-helper-soon 'starting
                              (lambda (function buffer) (declare (ignore function buffer)) nil))
          (unwind-protect
               (is string= (note "" "if true; then" "x" "  echo a" "fi")
                   (after "j A RET x C-g" (note "" "if true; then" "  echo a" "fi")))
            (sb-int:unencapsulate 'tuatara.syntax:buffer-helper-soon 'starting))
          (is = before (said) "said while the parsing program was starting"))))))

;; > right after typing in a large part of a note, whose parse is behind its
;; text, waits for the parse and indents the block's lines
(define-modal-test (syntax indenting-a-source-block-just-typed-in)
  (let ((tuatara.syntax:*syntax-wait* 10) (tuatara.defaults::*rules-wait* 30)
        (tuatara.defaults::*org-parse-at-once* 0) (tuatara.defaults::*org-parse-wait* 0))
    (with-file-session ((f editor) "j j A z C-g >" (format nil "#+begin_src sh~%if true; then~%echo a~%fi~%#+end_src~%")
                        "org")
      (is string= (format nil "#+begin_src sh~%if true; then~%  echo az~%fi~%#+end_src~%") (session-text editor)))))

;; in a block longer than the lines read to indent, the lines read begin
;; with a definition of the block's own: > in a function after one with a
;; docstring longer than the reach reads from the function's first line, not
;; from within the docstring, whose end would then begin a string (the reach
;; made small, so that the block is too)
(define-modal-test (syntax indenting-far-into-a-long-source-block)
  (let* ((tuatara.syntax:*syntax-wait* 10) (tuatara.defaults::*rules-wait* 30)
         (tuatara.defaults::*org-parse-wait* 10) (tuatara.syntax:*injection-reach* 4096)
         (lines (ceiling (* 3/2 tuatara.syntax:*injection-reach*) 13))
         (text (with-output-to-string (s)
                 (format s "#+begin_src python~%  def first():~%      \"\"\"~%")
                 (dotimes (i lines) (format s "      Words.~%"))
                 (format s "      \"\"\"~%      return 1~%~%  def second(x):~%      if x:~%        y = x~%")
                 (format s "      return 2~%#+end_src~%"))))
    (true (> (length text) (* 3/2 tuatara.syntax:*injection-reach*)))
    (with-file-session ((f editor) (format nil "M-g g ~{~a ~}RET >" (coerce (princ-to-string (+ lines 9)) 'list))
                        text "org")
      (is string= (cl-ppcre:regex-replace (format nil "~%        y = x~%") text (format nil "~%          y = x~%"))
          (session-text editor)))))

;; a line begun in the middle of a source block of a megabyte reads only the
;; code around it to find its column: the garbage made for it is that of a
;; short block, well under a key's budget (it copied and parsed 128 KB before)
(define-test (syntax indenting-in-a-long-source-block-makes-little-garbage)
  (let ((tuatara.syntax:*syntax-wait* 10) (tuatara.defaults::*rules-wait* 30))
    (flet ((made (functions)
             ;; octets made for each indenting of a line in the middle of a block of FUNCTIONS functions
             (let ((text (with-output-to-string (s)
                           (format s "* Code~%#+begin_src python~%")
                           ;; the middle function is indented by two columns, not four
                           (dotimes (i functions)
                             (format s (if (= i (floor functions 2))
                                           "def f~d(x):~%  if x:~%    y = x~%    return y~%  return 0~%~%"
                                           "def f~d(x):~%    if x:~%        y = x~%        return y~%    return 0~%~%")
                                     i))
                           (format s "#+end_src~%")))
                   (line (+ 5 (* 6 (floor functions 2)))))
               (with-file-session ((f editor) (format nil "M-g g ~{~a ~}RET" (coerce (princ-to-string line) 'list))
                                   text "org")
                 (let* ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
                        (p (tuatara.buffer:buffer-point b))
                        (tuatara.defaults::*typed-line* t))
                   (loop repeat 500
                         until (let ((views (tuatara.defaults::org-views b p p)))
                                 (and views (every #'tuatara.defaults::org-view-current views)))
                         do (sleep 0.02))
                   (is equal (list (cons (tuatara.buffer:buffer-line-start b p) 8))
                       (tuatara.defaults::mode-line-indents b p p t)
                       "the line of ~d functions goes to its column" functions)
                   (loop repeat 3
                         minimize (progn (sb-ext:gc :full t)
                                         (let ((before (bytes-consed)))
                                           (dotimes (i 10) (tuatara.defaults::mode-line-indents b p p t))
                                           (/ (- (bytes-consed) before) 10)))))))))
      (let ((short (made 100)) (long (made 15000)))
        (true (< long (* 32 1024)) "~:d octets in a block of a megabyte, ~:d in a short one" long short)
        (true (< long (+ short 4096)) "~:d octets in a block of a megabyte, ~:d in a short one" long short)))))

(define-modal-test (syntax selecting-by-the-tree)
  ;; m f / m F, m t / m T, m r / m R and m c / m C select the function, type,
  ;; parameter or comment around point, inside or all of it; M-o grows the
  ;; selection to the syntax around it, M-i goes back, M-n and M-p step to the
  ;; piece beside it
  (flet ((region (keys text extension)
           (let (result)
             (with-file-session ((f editor) keys text extension)
               (setf result (session-region-text editor)))
             result))
         (to (line column)
           ;; keys that put point on LINE (from 0) at COLUMN
           (format nil "~{~a~^ ~}" (append (make-list line :initial-element "j")
                                           (make-list column :initial-element "l")))))
    (let ((rust (format nil "fn main() {~%    let x = foo(a, (b, c), d);~%    // one~%    // two~%}~%struct P { x: i32 }~%")))
      (is string= (format nil "{~%    let x = foo(a, (b, c), d);~%    // one~%    // two~%}")
          (region (format nil "~a m f" (to 1 20)) rust "rs"))
      (is string=
          (subseq rust 0 (search "struct" rust))
          (format nil "~a~%" (region (format nil "~a m F" (to 1 20)) rust "rs")))
      (is string= "(b, c)" (region (format nil "~a m r" (to 1 20)) rust "rs"))
      (is string= "(b, c)," (region (format nil "~a m R" (to 1 20)) rust "rs"))
      (is string= "a," (region (format nil "~a m R" (to 1 16)) rust "rs"))
      (is string= "{ x: i32 }" (region (format nil "~a m t" (to 5 12)) rust "rs"))
      (is string= "struct P { x: i32 }" (region (format nil "~a m T" (to 5 12)) rust "rs"))
      (is string= "// two" (region (format nil "~a m c" (to 3 6)) rust "rs"))
      (is string= (format nil "// one~%    // two") (region (format nil "~a m C" (to 3 6)) rust "rs"))
      ;; pressed again at once, the next function out: from a closure's body to the fn's
      (let ((nested (format nil "fn f() {~%    let g = |x| {~%        x + 1~%    };~%}~%")))
        (is string= (format nil "{~%        x + 1~%    }") (region (format nil "~a m f" (to 2 8)) nested "rs"))
        (is string= (subseq nested (search "{" nested) (1+ (search "}" nested :from-end t)))
            (region (format nil "~a m f m f" (to 2 8)) nested "rs")))
      ;; growing, shrinking and stepping
      (is string= "(b, c)" (region (format nil "~a M-o" (to 1 20)) rust "rs"))
      (is string= "(a, (b, c), d)" (region (format nil "~a M-o M-o" (to 1 20)) rust "rs"))
      (is string= "foo(a, (b, c), d)" (region (format nil "~a M-o M-o M-o" (to 1 20)) rust "rs"))
      (is string= "foo" (region (format nil "~a M-o" (to 1 12)) rust "rs"))
      (is string= "(b, c)" (region (format nil "~a M-o M-o M-o M-i M-i" (to 1 20)) rust "rs"))
      (false (region (format nil "~a M-o M-i" (to 1 20)) rust "rs"))
      (is string= "d" (region (format nil "~a M-o M-n" (to 1 20)) rust "rs"))
      (is string= "a" (region (format nil "~a M-o M-p" (to 1 20)) rust "rs"))
      (is string= "(a, (b, c), d)" (region (format nil "~a M-o M-o M-o M-i" (to 1 20)) rust "rs"))
      ;; a selection not grown by M-o shrinks to the first piece inside it
      (is string= "x: i32" (region (format nil "~a m t M-i" (to 5 12)) rust "rs")))
    ;; shell scripts and Lisp
    (is string=
        (format nil "{~%  echo \"hi\" there~%}")
        (region "j l l m f" (format nil "greet() {~%  echo \"hi\" there~%}~%") "sh"))
    (is string= "there"
        (region "j l l l l l l l l l l l l m r" (format nil "greet() {~%  echo \"hi\" there~%}~%") "sh"))
    (let ((lisp (format nil "(defun area (shape)~%  \"The area.\"~%  (* (width shape) 2))~%(defstruct point x y)~%")))
      (is string= (format nil "\"The area.\"~%  (* (width shape) 2)") (region "j j l l l l l l m f" lisp "lisp"))
      (is string= (subseq lisp 0 (search (format nil "~%(defstruct") lisp)) (region "j j l l l l l l m F" lisp "lisp"))
      (is string= "shape" (region "l l l l l l l l l l l l l m r" lisp "lisp"))
      (is string= "x y" (region "j j j l l l l l l l l l l l l l l l l l m t" lisp "lisp"))
      (is string= "width" (region "j j l l l l l l l M-o" lisp "lisp"))
      (is string= "(width shape)" (region "j j l l l l l l l M-o M-o" lisp "lisp"))))
  ;; with nothing around point, or no tree, it says so
  (with-file-session ((f editor) "m f" (format nil "struct P { x: i32 }~%") "rs")
    (false (session-region-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "No function around point")))
  (with-file-session ((f editor) "M-o" "plain" "txt")
    (true (tuatara.frontend.fake:fake-frame-showing f "No syntax tree to select by"))))

(define-modal-test (syntax function-selected-from-its-first-line)
  ;; point on a function's first line, at its first column or on its name, is
  ;; in that function: m f selects its body, m F all of it
  (flet ((region (keys text extension)
           (let (result)
             (with-file-session ((f editor) keys text extension)
               (setf result (session-region-text editor)))
             result)))
    (let ((shell (format nil "sum_up() {~%  echo $(( $1 + $2 ))~%}~%")))
      (is string= (format nil "{~%  echo $(( $1 + $2 ))~%}") (region "g g m f" shell "sh"))
      (is string= (format nil "{~%  echo $(( $1 + $2 ))~%}") (region "g g l l m f" shell "sh"))
      (is string= (format nil "sum_up() {~%  echo $(( $1 + $2 ))~%}") (region "g g m F" shell "sh")))
    (is string= (format nil "{~%    x();~%}") (region "g g m f" (format nil "fn main() {~%    x();~%}~%") "rs"))
    ;; a closure's first line inside a function: the closure's body, not the function's
    (is string= (format nil "{~%        x + 1~%    }")
        (region "j l l l l l l l l l l l l m f"
                (format nil "fn f() {~%    let g = |x| {~%        x + 1~%    };~%}~%") "rs"))
    (is string= "(* 2 x)" (region "g g m f" (format nil "(defun twice (x)~%  (* 2 x))~%") "lisp"))
    ;; an Ada procedure's first line is its heading, a whole function of its own with no body: the body is
    ;; that of the procedure the heading begins
    (let* ((tuatara-user:*grammars-on* '(:common ada))
           (parsed (lambda ()
                     (loop with buffer = (tuatara.command:current-buffer)
                           repeat 600
                           for language = (tuatara.buffer:buffer-local buffer :syntax-pending)
                           until (or (null language) (tuatara.syntax:buffer-syntax buffer))
                           do (tuatara.defaults::start-parsing buffer language) (sleep 0.05))))
           (selected (region (list parsed "g g m f") (format nil "procedure P is~%begin~%   null;~%end P;~%") "adb")))
      (is equal "null;" selected))))

(define-modal-test (syntax selecting-tests-entries-elements)
  ;; m y / m Y a test, m e / m E an entry, m x / m X an element, inside or all
  ;; of it: from the grammar and its rules alone, nothing else installed
  (let ((tuatara.syntax:*syntax-wait* 30) (tuatara.defaults::*rules-wait* 30))
    (flet ((region (keys text extension)
             (let (result)
               (with-file-session ((f editor) keys text extension)
                 (setf result (session-region-text editor)))
               result))
           (to (line column)
             (format nil "~{~a~^ ~}" (append (make-list line :initial-element "j")
                                             (make-list column :initial-element "l")))))
      (let ((rust (format nil "#[test]~%fn a() {~%    x();~%}~%~%fn b() {}~%~%#[test]~%#[should_panic]~%// why~%fn c() {}~%")))
        (is string= (format nil "{~%    x();~%}") (region (format nil "~a m y" (to 2 4)) rust "rs"))
        (is string= (format nil "fn a() {~%    x();~%}") (region (format nil "~a m Y" (to 2 4)) rust "rs"))
        ;; a function after a test is not one; one after more attributes and a comment is
        (false (region (format nil "~a m Y" (to 5 4)) rust "rs"))
        (is string= "fn c() {}" (region (format nil "~a m Y" (to 10 4)) rust "rs")))
      (is string= "assert f() == 2"
          (region (format nil "~a m y" (to 1 6)) (format nil "def test_f():~%    assert f() == 2~%") "py"))
      (let ((json (format nil "{\"a\": 1, \"b\": [2, 3]}~%")))
        (is string= "1" (region (format nil "~a m e" (to 0 6)) json "json"))
        (is string= "\"a\": 1" (region (format nil "~a m E" (to 0 6)) json "json"))
        (is string= "3" (region (format nil "~a m E" (to 0 18)) json "json"))
        (is string= "\"b\": [2, 3]" (region (format nil "~a m E m E" (to 0 18)) json "json")))
      (is string= "name: app" (region (format nil "~a m E" (to 0 7)) (format nil "name: app~%ports:~%  - 80~%") "yaml"))
      (let ((html (format nil "<ul><li>one</li><li>two</li></ul>~%")))
        (is string= "two" (region (format nil "~a m x" (to 0 20)) html "html"))
        (is string= "<li>two</li>" (region (format nil "~a m X" (to 0 20)) html "html"))
        (is string= "<ul><li>one</li><li>two</li></ul>" (region (format nil "~a m X m X" (to 0 20)) html "html"))))
    (with-file-session ((f editor) "j m y" (format nil "fn main() {~%    x();~%}~%") "rs")
      (false (session-region-text editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "No test around point")))))

(define-test (syntax selecting-quickly)
  ;; selecting a function or a test reads the text near point, not the
  ;; whole file
  (let* ((text (with-output-to-string (out)
                 (dotimes (i 20000)
                   (format out "#[test]~%fn f~d(a: i32, b: i32) -> i32 {~%    // sum~%    a + b~%}~%~%" i))))
         (buffer (tuatara.buffer:make-buffer "*select*" :text text)))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::rust-mode)
           (let ((tuatara.syntax:*syntax-wait* 60))
             (tuatara.syntax:syntax-ready-tree (tuatara.syntax:buffer-syntax buffer)))
           (let* ((language (tuatara.defaults::find-language 'rust))
                  (query (tuatara.defaults::language-compiled-query language :text-objects))
                  (rope (tuatara.buffer:buffer-text buffer))
                  (point (tuatara.buffer:buffer-goto-line buffer 119995))
                  (start (thread-cpu-time))
                  (ranges (tuatara.defaults::text-object-ranges
                           query (tuatara.syntax:syntax-tree (tuatara.syntax:buffer-syntax buffer)) rope
                           "function.around"
                           (- point 65536)
                           (min (tuatara.text:rope-octet-length rope) (+ point 65536)))))
             (true (< (- (thread-cpu-time) start) (* 1/5 internal-time-units-per-second)))
             (is string= (format nil "fn f19999(a: i32, b: i32) -> i32 {~%    // sum~%    a + b~%}")
                 (let ((r (tuatara.defaults::smallest-around ranges point point nil)))
                   (and r (tuatara.buffer:buffer-string buffer :start (car r) :end (cdr r)))))
             ;; so does a test, its rule anchored to the attribute before it
             (let* ((start (thread-cpu-time))
                    (tests (tuatara.defaults::text-object-ranges
                            query (tuatara.syntax:syntax-tree (tuatara.syntax:buffer-syntax buffer)) rope
                            "test.around" (- point 65536) (min (tuatara.text:rope-octet-length rope) (+ point 65536)))))
               (true (< (- (thread-cpu-time) start) (* 1/5 internal-time-units-per-second)))
               (true (tuatara.defaults::smallest-around tests point point nil)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax kept-slice-asks-for-no-helper)
  ;; colours of lines kept from before are given again without looking for the helper
  (let* ((text (with-output-to-string (s) (dotimes (i 400) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-kept-slice*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0))
         (asked 0))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-size-limit* 1000)
                (syntax (tuatara.syntax:attach-syntax buffer grammar))
                (parts (list (cons (search "fn f200(" text) (search "fn f203(" text)))))
           (true (tuatara.syntax:syntax-highlights syntax query faces parts))
           (sb-int:encapsulate 'tuatara.syntax:buffer-helper-soon 'counted
                               (lambda (function &rest arguments)
                                 (incf asked)
                                 (apply function arguments)))
           (unwind-protect
                (dotimes (i 3) (true (tuatara.syntax:syntax-highlights syntax query faces parts)))
             (sb-int:unencapsulate 'tuatara.syntax:buffer-helper-soon 'counted))
           (is = 0 asked))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax slow-slice-waits-for-a-pause)
  ;; in a text coloured from slices slow to parse, an edit does not have the lines shown parsed again: their
  ;; colours move with the text until typing pauses, then the lines are parsed, the screen drawn again then
  (let* ((text (with-output-to-string (s) (dotimes (i 400) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-slow-slice-pause*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0))
         (asked 0))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-size-limit* 1000)
                (tuatara.syntax::*syntax-slow-slice* 0)
                (syntax (tuatara.syntax:attach-syntax buffer grammar))
                (start (search "fn f200(" text))
                (end (search "fn f203(" text))
                (before (copy-tree (first (tuatara.syntax:syntax-highlights syntax query faces
                                                                            (list (cons start end)))))))
           (true before)
           (false (tuatara.syntax:refresh-syntax syntax) "nothing to wait for before an edit")
           (sb-int:encapsulate 'tuatara.syntax:buffer-helper-soon 'counted
                               (lambda (function &rest arguments)
                                 (incf asked)
                                 (apply function arguments)))
           (unwind-protect
                (progn
                  ;; typed where the lines shown begin: their colours moved by two, no parse
                  (tuatara.buffer:buffer-insert buffer start "  ")
                  (is equal (mapcar (lambda (range) (list* (+ 2 (first range)) (+ 2 (second range)) (cddr range)))
                                    before)
                      (first (tuatara.syntax:syntax-highlights syntax query faces (list (cons start (+ end 2))))))
                  (tuatara.buffer:buffer-insert buffer (+ start 2) "x")
                  (true (find (+ start 3) (first (tuatara.syntax:syntax-highlights syntax query faces
                                                                                   (list (cons start (+ end 3)))))
                              :key #'first)
                        "fn moved again by the next key, past the x")
                  (is = 0 asked "no slice parsed while typing")
                  (let ((wait (tuatara.syntax:refresh-syntax syntax)))
                    (true (and wait (< 0 wait 0.26)) "the screen drawn again once typing pauses, not ~a" wait))
                  ;; typing paused: the lines are parsed, as they now are
                  (setf (tuatara.syntax::syntax-edited syntax) (- (get-internal-real-time)
                                                                  internal-time-units-per-second))
                  (false (tuatara.syntax:refresh-syntax syntax))
                  (let ((after (first (tuatara.syntax:syntax-highlights syntax query faces
                                                                        (list (cons start (+ end 3)))))))
                    (is = 1 asked "parsed once typing paused")
                    (false (find (+ start 3) after :key #'first) "xfn read as one word now")))
             (sb-int:unencapsulate 'tuatara.syntax:buffer-helper-soon 'counted)))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax slow-slice-colours-of-deleted-text-dropped)
  ;; colours moved with the text while typing in a text coloured from slices slow to parse drop those of
  ;; text deleted meanwhile, and the others move to where their text went
  (let* ((text (with-output-to-string (s) (dotimes (i 400) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-slow-slice-delete*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0)))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-size-limit* 1000)
                (tuatara.syntax::*syntax-slow-slice* 0)
                (syntax (tuatara.syntax:attach-syntax buffer grammar))
                (start (search "fn f200(" text))
                (end (search "fn f203(" text))
                (name (+ start 3))
                (before (copy-tree (first (tuatara.syntax:syntax-highlights syntax query faces
                                                                            (list (cons start end)))))))
           (true (find name before :key #'first) "the name f200 coloured")
           (flet ((moved (position) (cond ((< position name) position)
                                          ((>= position (+ name 4)) (- position 4))
                                          (t name))))
             (tuatara.buffer:buffer-delete buffer name (+ name 4))
             (let ((after (first (tuatara.syntax:syntax-highlights syntax query faces
                                                                   (list (cons start (- end 4)))))))
               (is equal (remove-if (lambda (range) (>= (first range) (second range)))
                                    (mapcar (lambda (range)
                                              (list* (moved (first range)) (moved (second range)) (cddr range)))
                                            before))
                   after)
               (true (< (length after) (length before)) "the name's colour dropped"))))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

;; Python blocks of a note as LONG-SOURCE-BLOCK-KEEPS-ITS-GRAMMARS and
;; TWO-LONG-SOURCE-BLOCKS-COLOURED have them

(defun docstring-block (octets)
  "A Python block of a note of about OCTETS octets, nearly all of them a
docstring of a word on each line, between a function first and a function second."
  (with-output-to-string (s)
    (format s "#+begin_src python~%  def first():~%      \"\"\"~%")
    (dotimes (i (floor octets 13)) (format s "      Words.~%"))
    (format s "      \"\"\"~%      return 1~%~%  def second(x):~%      if x:~%        y = x~%")
    (format s "      return 2~%#+end_src~%")))

(defun code-block (name octets)
  "A Python block of a note of about OCTETS octets: a function NAME of as many
lines of code as that takes, returning NAME's length."
  (with-output-to-string (s)
    (format s "#+begin_src python~%  def ~a():~%" name)
    (dotimes (i (floor octets 17)) (format s "      x = x + ~d~%" (mod i 10)))
    (format s "      return ~d~%#+end_src~%" (length name))))

(defun line-of (text part)
  "The number of the line of TEXT, from 0, that first holds PART."
  (count #\Newline text :end (search part text)))

(defun note-coloured-after-a-change (text line rows)
  "Open a note holding TEXT, change line LINE (from 0) at its end, and once its code is
coloured for the text as it then is, in a frame drawn after (or a grammar
turned off), check that no grammar is off for it and that each of ROWS, each
\(SHOWN . WORD), has the first row of the screen showing SHOWN show WORD in a
language's colour."
  (let ((tuatara.syntax:*syntax-wait* 10) (tuatara.defaults::*rules-wait* 30)
        ;; the buffer's version and the frames drawn when its code was first
        ;; coloured for good for it, nothing of it left to the background
        (coloured nil))
    (true (tuatara.syntax:find-grammar "python"))
    (sb-int:encapsulate 'tuatara.defaults::org-src-cached-highlights 'seen
                        (lambda (function buffer &rest arguments)
                          (multiple-value-bind (ranges whole) (apply function buffer arguments)
                            (when (and whole tuatara.command:*editor*
                                       (not (eql (car coloured) (tuatara.buffer:buffer-version buffer))))
                              (setf coloured (cons (tuatara.buffer:buffer-version buffer)
                                                   (tuatara.frontend.fake:fake-frames
                                                    (tuatara.command::frame-frontend
                                                     (tuatara.command::editor-frame tuatara.command:*editor*))))))
                            (values ranges whole))))
    (unwind-protect
         (flet ((shown ()
                  (tuatara.display:window-buffer (tuatara.command:editor-window tuatara.command:*editor*)))
                (settled (f)
                  ;; a grammar turned off, or the code coloured for the text as it is and drawn after
                  (let ((buffer (tuatara.display:window-buffer
                                 (tuatara.command:editor-window tuatara.command:*editor*))))
                    (or (tuatara.syntax::faulted-names buffer)
                        (and coloured (eql (car coloured) (tuatara.buffer:buffer-version buffer))
                             (> (tuatara.frontend.fake:fake-frames f) (cdr coloured)))))))
           (with-file-session ((f editor)
                               (list (lambda ()
                                       (let ((buffer (shown)))
                                         (setf (tuatara.buffer:buffer-point buffer)
                                               (tuatara.buffer:buffer-goto-line buffer line))))
                                     "A x C-g" (session-awaited #'settled))
                               text "org")
             (false (tuatara.syntax::faulted-names (tuatara.display:window-buffer
                                                    (tuatara.command:editor-window editor))))
             (loop for (part . word) in rows
                   for row = (loop for row from 0 below (length (tuatara.frontend.fake:fake-screen f))
                                   when (search part (tuatara.frontend.fake:fake-screen-line f row))
                                     return row)
                   do (true row "~s shown" part)
                      (when row
                        (true (org-row-coloured-p f row word) "~s coloured in ~s" word part)))))
      (sb-int:unencapsulate 'tuatara.defaults::org-src-cached-highlights 'seen))))

;; a note holding a Python block of 150 KB or 1 MB, most of it a docstring,
;; shown at its top and seven eighths in: the code read around what is shown
;; (INJECTION-WINDOW) begins or ends inside the docstring, where its lines
;; are read as one name after another, a.b.c, each holding the next,
;; thousands deep; their matches are no fault of the program parsing it:
;; every grammar stays on for the note, and its code is coloured again after
;; a change, in a frame drawn once it is (it was all turned off)
(define-test (syntax long-source-block-keeps-its-grammars)
  (dolist (kilobytes '(150 1024))
    (let ((text (docstring-block (* kilobytes 1024))))
      (true (> (length text) (* kilobytes 1024)))
      (note-coloured-after-a-change text (line-of text "      \"\"\"") '(("def first" . "def")))
      ;; far in, the code read begins inside the docstring
      (note-coloured-after-a-change text (floor (* 7 (count #\Newline text)) 8) '(("Words.x" . "Words"))))))

;; two long blocks of a note, the end of the one shown above the start of the
;; other: both coloured
(define-test (syntax two-long-source-blocks-coloured)
  (let ((text (concatenate 'string (code-block "one" (* 100 1024)) (code-block "three" (* 100 1024)))))
    (note-coloured-after-a-change text (1+ (line-of text "  def three"))
                                  '(("return 3" . "return") ("def three" . "def")))))

;; ten blocks of a note in view, each one line of a name 5,000 deep: their
;; colours are worked out in the background and shown in the end, and no
;; frame drawn meanwhile spends more than a moment on them on the editor's
;; thread, waiting and matching together (it spent seconds on each block)
(define-test (syntax deep-blocks-coloured-within-a-frame)
  (let* ((tuatara.defaults::*rules-wait* 30)
         (text (with-output-to-string (s)
                 (dotimes (i 10)
                   (format s "#+begin_src python~%  x = a")
                   (dotimes (j 5000) (write-string ".a" s))
                   (format s "~%#+end_src~%"))))
         (here sb-thread:*current-thread*)
         ;; the seconds the code's colours took on this thread, the editor's, for each frame drawn
         (spent (make-hash-table)))
    (true (tuatara.syntax:find-grammar "python"))
    (true (tuatara.defaults::rules-at-hand (tuatara.defaults::org-src-language "python") :wait 60))
    (sb-int:encapsulate 'tuatara.defaults::org-src-cached-highlights 'timed
                        (lambda (function &rest arguments)
                          (let ((began (monotonic-seconds)))
                            (multiple-value-prog1 (apply function arguments)
                              (when (and (eq sb-thread:*current-thread* here) tuatara.command:*editor*)
                                (incf (gethash (tuatara.frontend.fake:fake-frames
                                                (tuatara.command::frame-frontend
                                                 (tuatara.command::editor-frame tuatara.command:*editor*)))
                                               spent 0)
                                      (- (monotonic-seconds) began)))))))
    (flet ((coloured-p (f row)
             ;; a language's colour over the block's on ROW
             (find-if (lambda (span) (and (listp (second span)) (member :org-block (second span))
                                          (not (eq (first (second span)) :org-block))))
                      (org-row-faces f row))))
      (unwind-protect
           (with-test-directory (directory)
             (let ((path (merge-pathnames "deep.org" directory)))
               (with-open-file (o path :direction :output) (write-string text o))
               (let ((f (run-keys (list (session-awaited (lambda (f) (and (coloured-p f 1) (coloured-p f 28)))
                                                         :seconds 60))
                                  :file path :width 80 :height 40)))
                 (true (coloured-p f 1) "the first block coloured")
                 (true (coloured-p f 28) "the last block coloured"))))
        (sb-int:unencapsulate 'tuatara.defaults::org-src-cached-highlights 'timed))
      (let ((most (loop for seconds being the hash-values of spent maximize seconds)))
        (true (plusp (hash-table-count spent)) "colours asked")
        ;; at most the moment waited for parses and the quick matches, with room to spare
        (true (< most 0.5) "~,3f s in one frame" most)))))

;; Commands whose matches of the code were given up on the editor's thread,
;; run again once they are found in the background (HOST-MATCHES-LATER)

(defparameter *deep-rust-depth* 900
  "How deep the field chain of DEEP-RUST-TEXT is in the tests: deep enough
for its matches to take longer than the editor's thread gives them, within
the matches the helper follows at once.")

(defun deep-rust-text (&optional (depth *deep-rust-depth*))
  "Rust text of a function, its lines not indented, one of them a field
chain DEPTH deep."
  (with-output-to-string (s)
    (format s "fn f() {~%let x = a")
    (dotimes (i depth) (write-string ".a" s))
    (format s ";~%if x {~%return;~%}~%}~%")))

(defun session-on-deep-rust (actions &key (depth *deep-rust-depth*) (text (deep-rust-text depth)) (type "rs"))
  "Run ACTIONS, a list of keys and functions as RUN-KEYS takes them, in a
session on a file of TYPE holding TEXT, a Rust file of DEEP-RUST-TEXT unless
given, once its syntax tree is made, the editor's thread given 1 ms for
matches; the buffer's text, as it was at the end."
  (let ((path (records-file text :type type))
        (buffer nil))
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001)
               (tuatara.defaults::*rules-wait* 30))
           (run-keys (list* (lambda ()
                              (setf buffer (tuatara.command:current-buffer))
                              (loop repeat 600
                                    for language = (tuatara.buffer:buffer-local buffer :syntax-pending)
                                    until (or (null language) (tuatara.syntax:buffer-syntax buffer))
                                    do (tuatara.defaults::start-parsing buffer language) (sleep 0.05))
                              (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
                                (if syntax
                                    (parse-done syntax)
                                    (true (tuatara.syntax:buffer-helper buffer))))
                              (true (tuatara.defaults::language-compiled-query (language-named 'rust) :indent)))
                            actions)
                     :file path :width 100 :height 10)
           (tuatara.buffer:buffer-string buffer))
      (kill-records buffer path))))

(defun command-run (command)
  "A test session action running COMMAND as its keys would."
  (lambda () (tuatara.command:run-command tuatara.command:*editor* command)))

(defun line-indents (text)
  "The blanks each line of TEXT begins with, counted, all of a blank line's."
  (loop for line in (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))
        collect (or (position #\Space line :test-not #'char=) (length line))))

(define-test (syntax indent-done-in-the-background)
  ;; indenting deep code whose matches take longer than the editor's thread
  ;; gives them: worked out in the background and applied once found, one
  ;; step to undo
  (let ((found 0) (undone nil))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'counted
                        (lambda (function &rest arguments) (incf found) (apply function arguments)))
    (unwind-protect
         (let ((text (session-on-deep-rust
                      (list (command-run 'tuatara.defaults::mark-whole-buffer)
                            (command-run 'tuatara.defaults::indent-region)
                            (session-awaited
                             (lambda (f)
                               (declare (ignore f))
                               (= 4 (second (line-indents (tuatara.buffer:buffer-string
                                                           (tuatara.command:current-buffer))))))
                             :then (list (lambda ()
                                           (setf undone (tuatara.buffer:buffer-string
                                                         (tuatara.command:current-buffer))))
                                         (command-run 'tuatara.defaults::undo)
                                         (lambda ()
                                           (setf undone (list undone (tuatara.buffer:buffer-string
                                                                      (tuatara.command:current-buffer)))))))))))
           (declare (ignore text))
           (true (plusp found) "matches found in the background")
           (is equal '(0 4 4 8 4 0) (line-indents (first undone)) "indented")
           (is equal (deep-rust-text) (second undone) "one step undone"))
      (sb-int:unencapsulate 'tuatara.syntax:matches-found 'counted))))

(define-test (syntax indent-refused-when-nested-too-deep)
  ;; code nested deeper than the matches the helper follows at once: indenting
  ;; it is refused in words that say so, the text left as it was
  (with-messages-said (said)
    (let ((text (session-on-deep-rust
                 (list (command-run 'tuatara.defaults::mark-whole-buffer)
                       (command-run 'tuatara.defaults::indent-region)
                       (session-awaited (lambda (f)
                                          (declare (ignore f))
                                          (search "to read: nothing was done" (said)))))
                 :depth 3000)))
      (true (search "The code here is nested too deep to read: nothing was done" (said)) "~a" (said))
      (is equal (deep-rust-text 3000) text))))

;; Code nested deeper than the nodes read around a line at once (deep blocks,
;; deep brackets): refused at once, never indented to a column cut short

(defun deep-rust-blocks (depth)
  "Rust text of a function holding DEPTH blocks, each inside the one before,
its lines not indented."
  (with-output-to-string (s)
    (format s "fn main() {~%")
    (dotimes (i depth) (format s "if a {~%"))
    (format s "x();~%")
    (dotimes (i depth) (format s "}~%"))
    (format s "}~%")))

(defun deep-rust-brackets (depth)
  "Rust text of a function holding an array DEPTH arrays deep, a bracket to a
line, its lines not indented."
  (with-output-to-string (s)
    (format s "fn main() {~%let v = ")
    (dotimes (i depth) (format s "[~%"))
    (format s "1~%")
    (dotimes (i depth) (format s "]~%"))
    (format s ";~%}~%")))

(defun indent-region-on-deep (text)
  "Indent the whole of TEXT, Rust, in a session as M-x indent-region does,
once its jobs are done: what was said, the text at the end, and the most
seconds the editor's thread spent in one go indenting, as three values."
  (let ((most 0))
    (sb-int:encapsulate 'tuatara.defaults::indent-lines 'timed
                        (lambda (function &rest arguments)
                          (let ((start (get-internal-real-time)))
                            (unwind-protect (apply function arguments)
                              (setf most (max most (tuatara.runtime:seconds-since start)))))))
    (unwind-protect
         (with-messages-said (said)
           (let ((out (session-on-deep-rust
                       (list (command-run 'tuatara.defaults::mark-whole-buffer)
                             (command-run 'tuatara.defaults::indent-region)
                             (session-awaited (lambda (f)
                                                (declare (ignore f))
                                                (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer))))
                                              :seconds 120))
                       :text text)))
             (values (said) out most)))
      (sb-int:unencapsulate 'tuatara.defaults::indent-lines 'timed))))

(define-test (syntax deep-blocks-refused-at-once)
  ;; 3000 blocks one inside another: refused in words that say why, the
  ;; text as it was, the editor's thread not held up
  (let ((text (deep-rust-blocks 3000)))
    (multiple-value-bind (said out most) (indent-region-on-deep text)
      (true (search "The code here is nested too deep to read: nothing was done" said) "~a" said)
      (is equal text out)
      (true (< most 2) "~,2f s on the editor's thread" most))))

(define-test (syntax deep-brackets-refused-at-once)
  ;; 5000 arrays one inside another, a bracket to a line: the same
  (let ((text (deep-rust-brackets 5000)))
    (multiple-value-bind (said out most) (indent-region-on-deep text)
      (true (search "The code here is nested too deep to read: nothing was done" said) "~a" said)
      (is equal text out)
      (true (< most 2) "~,2f s on the editor's thread" most))))

(define-test (syntax deep-brackets-indented-in-full)
  ;; 300 arrays one inside another, within what is read at once: each line
  ;; one level deeper than the one before, quickly (a guard against refusing
  ;; too soon; the code before the limit was read passed it too)
  (multiple-value-bind (said out most) (indent-region-on-deep (deep-rust-brackets 300))
    (declare (ignore said))
    (let ((indents (line-indents out)))
      (is = (* 4 301) (nth 301 indents) "the innermost line")
      (true (loop for i from 2 to 301 always (= (nth i indents) (+ 4 (nth (1- i) indents)))) "~a" indents)
      (true (< most 2) "~,2f s on the editor's thread" most))))

(define-test (syntax deep-brackets-at-the-limit-indented)
  ;; 1019 arrays one inside another: the innermost line has as many nodes
  ;; around it as are read at once, the root the last of them, and is
  ;; indented, not refused
  (multiple-value-bind (said out) (indent-region-on-deep (deep-rust-brackets 1019))
    (false (search "nested too deep" said) "~a" said)
    (is = (* 4 1020) (nth 1020 (line-indents out)))))

;; Many lines indented in the background: the editor's thread not held

(defun many-rust-functions (count)
  "Rust text of COUNT small functions, their lines not indented."
  (with-output-to-string (s)
    (dotimes (i count)
      (format s "fn f~d(x: i32) -> i32 {~%if x > 0 {~%return x;~%}~%x + 1~%}~%~%" i))))

(define-test (syntax many-lines-indented-in-the-background)
  ;; a whole file of 7000 lines: worked out in the background, the editor's
  ;; thread free meanwhile; each line as a quick indent puts it, one undo
  (let* ((text (many-rust-functions 1000))
         (undone nil)
         (jobs '()))
    (sb-int:encapsulate 'tuatara.defaults::work-later 'named
                        (lambda (function buffer words &rest more)
                          (push words jobs)
                          (apply function buffer words more)))
    (multiple-value-bind (said out most)
        (unwind-protect (let ((tuatara.defaults::*indent-later-lines* 1000))
                          (indent-region-on-deep text))
          (sb-int:unencapsulate 'tuatara.defaults::work-later 'named))
      (is equal '("indenting the lines") jobs)
      (true (search "Indented 4000 lines" said) "~a" said)
      (is equal '(0 4 8 4 4 0) (subseq (line-indents out) 0 6))
      (true (< most 0.2) "~,2f s on the editor's thread" most))
    (session-on-deep-rust
     (list (command-run 'tuatara.defaults::mark-whole-buffer)
           (command-run 'tuatara.defaults::indent-region)
           (session-awaited (lambda (f)
                              (declare (ignore f))
                              (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer))))
                            :then (list (command-run 'tuatara.defaults::undo)
                                        (lambda ()
                                          (setf undone (tuatara.buffer:buffer-string
                                                        (tuatara.command:current-buffer)))))))
     :text text)
    (is equal text undone "one step undone")))

(define-test (syntax many-lines-left-when-edited-meanwhile)
  ;; the text changed while the lines are worked out: nothing indented
  (sb-int:encapsulate 'tuatara.defaults::mode-indent-lines 'slow
                      (lambda (function &rest arguments) (sleep 0.5) (apply function arguments)))
  (unwind-protect
       (with-messages-said (said)
         (let ((out (session-on-deep-rust
                     (list (command-run 'tuatara.defaults::mark-whole-buffer)
                           (command-run 'tuatara.defaults::indent-region)
                           (lambda () (tuatara.buffer:buffer-insert (tuatara.command:current-buffer) 0 "// "))
                           (session-awaited (lambda (f)
                                              (declare (ignore f))
                                              (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer))))))
                     :text (many-rust-functions 300))))
           (true (search "the text changed meanwhile" (said)) "~a" (said))
           (is equal (concatenate 'string "// " (many-rust-functions 300)) out)))
    (sb-int:unencapsulate 'tuatara.defaults::mode-indent-lines 'slow)))

(define-test (syntax many-lines-indented-at-once-while-keys-play)
  ;; while recorded keys play, many lines are indented at once: the next
  ;; key played, an edit, does not drop them
  (with-messages-said (said)
    (let ((out (session-on-deep-rust
                (list (command-run 'tuatara.defaults::mark-whole-buffer)
                      (lambda ()
                        (sb-int:encapsulate 'tuatara.command::keys-playing-p 'playing (constantly t))
                        ;; the editor's usual time for the matches, not the sessions' short one
                        (unwind-protect (let ((tuatara.syntax::*quick-matches-time* 10))
                                          (tuatara.command:run-command tuatara.command:*editor*
                                                                       'tuatara.defaults::indent-region))
                          (sb-int:unencapsulate 'tuatara.command::keys-playing-p 'playing)))
                      (lambda () (tuatara.buffer:buffer-insert (tuatara.command:current-buffer) 0 "// "))
                      (session-awaited (lambda (f)
                                         (declare (ignore f))
                                         (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer))))))
                :text (many-rust-functions 300))))
      (true (search "Indented 1200 lines" (said)) "~a" (said))
      (is equal '(0 4 8 4 4 0) (subseq (line-indents out) 0 6)))))

(define-test (syntax many-lines-asked-again-indented-once)
  ;; indenting asked again before the first is worked out: done after it,
  ;; neither said to be not done
  (sb-int:encapsulate 'tuatara.defaults::mode-indent-lines 'slow
                      (lambda (function &rest arguments) (sleep 0.3) (apply function arguments)))
  (unwind-protect
       (with-messages-said (said)
         (let ((out (session-on-deep-rust
                     (list (command-run 'tuatara.defaults::mark-whole-buffer)
                           (command-run 'tuatara.defaults::indent-region)
                           (command-run 'tuatara.defaults::mark-whole-buffer)
                           (command-run 'tuatara.defaults::indent-region)
                           (session-awaited (lambda (f)
                                              (declare (ignore f))
                                              (and (search "Indented" (said))
                                                   (null (tuatara.runtime:jobs-of
                                                          (tuatara.command:current-buffer)))))))
                     :text (many-rust-functions 300))))
           (false (search "not done" (said)) "~a" (said))
           (is equal '(0 4 8 4 4 0) (subseq (line-indents out) 0 6))))
    (sb-int:unencapsulate 'tuatara.defaults::mode-indent-lines 'slow)))

(tuatara.command:define-command test-edit-elsewhere-then-indent ()
  "Put a line in the buffer *test elsewhere*, then indent the whole of the
current buffer: for the tests, a command that edits another buffer before
its matches of the code are given up."
  (let ((other (or (tuatara.buffer:find-buffer "*test elsewhere*")
                   (tuatara.buffer:make-buffer "*test elsewhere*" :text ""))))
    (tuatara.buffer:buffer-insert other 0 (format nil "a line~%"))
    (let ((buffer (tuatara.command:current-buffer)))
      (tuatara.defaults::indent-lines buffer 0 (tuatara.buffer:buffer-size buffer)))))

(define-test (syntax command-chosen-by-name-not-run-again-after-editing-elsewhere)
  ;; a command chosen by name that edits another buffer and then has its
  ;; matches given up is refused: neither it nor M-x is run again
  (let ((here sb-thread:*current-thread*) (words '()) (other nil) (refused nil))
    (sb-int:encapsulate 'tuatara.syntax:map-query-matches 'given-up-here
                        (lambda (function each query tree rope start end &rest keys)
                          (if (and (eq sb-thread:*current-thread* here) (not (getf keys :partial))
                                   (not (nth-value 1 (tuatara.syntax:found-matches query tree rope start end))))
                              (tuatara.syntax::give-up-matches query tree rope start end nil t)
                              (apply function each query tree rope start end keys))))
    (sb-int:encapsulate 'tuatara.defaults::matches-later 'named
                        (lambda (function condition said &rest more)
                          (push said words)
                          (apply function condition said more)))
    (unwind-protect
         (let ((text (session-on-deep-rust
                      (list (lambda ()
                              ;; as M-x runs the command chosen, without typing in the minibuffer
                              (let ((buffer (tuatara.command:current-buffer)))
                                (handler-case (tuatara.command::run-command-body
                                               'tuatara.defaults::execute-extended-command
                                               (lambda ()
                                                 (tuatara.command::call-command 'test-edit-elsewhere-then-indent))
                                               buffer)
                                  (tuatara.syntax:matches-given-up () (setf refused t)))))
                            (session-awaited (lambda (f)
                                               (declare (ignore f))
                                               (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer)))))
                            (lambda ()
                              (setf other (tuatara.buffer:buffer-string
                                           (tuatara.buffer:find-buffer "*test elsewhere*"))))))))
           (is equal '() words)
           (true refused)
           (is equal (deep-rust-text) text)
           (is equal (format nil "a line~%") other))
      (let ((other (tuatara.buffer:find-buffer "*test elsewhere*")))
        (when other (tuatara.buffer:kill-buffer other)))
      (sb-int:unencapsulate 'tuatara.defaults::matches-later 'named)
      (sb-int:unencapsulate 'tuatara.syntax:map-query-matches 'given-up-here))))

(define-test (syntax indent-chosen-by-name-run-again-by-its-name)
  ;; M-x indent-region whose matches are found in the background: the
  ;; background work names indent-region, which is run again, not M-x
  (let ((here sb-thread:*current-thread*) (words '()))
    (sb-int:encapsulate 'tuatara.syntax:map-query-matches 'given-up-here
                        (lambda (function each query tree rope start end &rest keys)
                          (if (and (eq sb-thread:*current-thread* here) (not (getf keys :partial))
                                   (not (nth-value 1 (tuatara.syntax:found-matches query tree rope start end))))
                              (tuatara.syntax::give-up-matches query tree rope start end nil t)
                              (apply function each query tree rope start end keys))))
    (sb-int:encapsulate 'tuatara.defaults::matches-later 'named
                        (lambda (function condition said &rest more)
                          (push said words)
                          (apply function condition said more)))
    (unwind-protect
         (let ((text (session-on-deep-rust
                      (list (command-run 'tuatara.defaults::mark-whole-buffer)
                            "M-x i n d e n t - r e g i o n RET"
                            (session-awaited (lambda (f)
                                               (declare (ignore f))
                                               (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer)))))))))
           (is equal '("reading the code for indent-region") words)
           (is equal '(0 4 4 8 4 0) (line-indents text)))
      (sb-int:unencapsulate 'tuatara.defaults::matches-later 'named)
      (sb-int:unencapsulate 'tuatara.syntax:map-query-matches 'given-up-here))))

(define-test (syntax indent-later-dropped-when-edited)
  ;; the text changed while its indenting is worked out in the background:
  ;; the result is dropped, nothing indented
  (let ((found 0))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'slow
                        (lambda (function &rest arguments) (incf found) (sleep 0.5) (apply function arguments)))
    (unwind-protect
         (let ((text (session-on-deep-rust
                      (list (command-run 'tuatara.defaults::mark-whole-buffer)
                            (command-run 'tuatara.defaults::indent-region)
                            (lambda () (tuatara.buffer:buffer-insert (tuatara.command:current-buffer) 0 "// "))
                            (session-awaited (lambda (f)
                                               (declare (ignore f))
                                               (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer)
                                                                              :running t))))))))
           (true (plusp found) "worked out in the background")
           (is equal (concatenate 'string "// " (deep-rust-text)) text))
      (sb-int:unencapsulate 'tuatara.syntax:matches-found 'slow))))

(define-test (syntax describe-char-done-in-the-background)
  ;; describing a character in deep code, its rules' matches given up on the
  ;; editor's thread: described once they are found in the background
  (let ((found 0))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'counted
                        (lambda (function &rest arguments) (incf found) (apply function arguments)))
    (unwind-protect
         (session-on-deep-rust
          ;; inside the field chain
          (list (lambda () (setf (tuatara.buffer:buffer-point (tuatara.command:current-buffer)) 120))
                (command-run 'tuatara.defaults::describe-char)
                (session-awaited (lambda (f)
                                   (declare (ignore f))
                                   (find-if (lambda (buffer) (search "Help" (tuatara.buffer:buffer-name buffer)))
                                            (tuatara.command:buffer-list))))
                (lambda ()
                  (true (plusp found) "matches found in the background"))))
      (sb-int:unencapsulate 'tuatara.syntax:matches-found 'counted))))

(define-test (syntax block-indent-done-in-the-background)
  ;; indenting the deep Rust code of an Org note's source block, its matches
  ;; given up on the editor's thread: worked out in the background on the
  ;; block's own text and applied once found
  (let ((found 0))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'counted
                        (lambda (function &rest arguments) (incf found) (apply function arguments)))
    (unwind-protect
         (let ((text (session-on-deep-rust
                      (list (command-run 'tuatara.defaults::mark-whole-buffer)
                            (command-run 'tuatara.defaults::indent-region)
                            (session-awaited (lambda (f)
                                               (declare (ignore f))
                                               (= 4 (third (line-indents (tuatara.buffer:buffer-string
                                                                          (tuatara.command:current-buffer))))))))
                      :text (format nil "#+begin_src rust~%~a#+end_src~%" (deep-rust-text))
                      :type "org")))
           (true (plusp found) "matches found in the background")
           (is equal '(0 0 4 4 8 4 0 0) (line-indents text) "indented"))
      (sb-int:unencapsulate 'tuatara.syntax:matches-found 'counted))))

(define-test (syntax new-line-indented-from-the-background)
  ;; RET where the matches of the code are not found in the editor's moment
  ;; (each asked on its thread given up the first time, as the short time
  ;; does in deep code): the new line is made at once, with the line before's
  ;; indentation, and indented as the code wants once its matches are found
  ;; in the background; one undo takes back both
  (let* ((original (format nil "fn f() {~%    if x {~%    }~%}~%"))
         ;; the end of the line of the condition
         (at (search (format nil "~%    }") original))
         (here sb-thread:*current-thread*)
         (found 0)
         (first-indent nil)
         (undone nil))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'counted
                        (lambda (function &rest arguments) (incf found) (sleep 0.2) (apply function arguments)))
    (sb-int:encapsulate 'tuatara.syntax:map-query-matches 'given-up-here
                        (lambda (function each query tree rope start end &rest keys)
                          (if (and (eq sb-thread:*current-thread* here) (not (getf keys :partial))
                                   (not (nth-value 1 (tuatara.syntax:found-matches query tree rope start end))))
                              (tuatara.syntax::give-up-matches query tree rope start end nil t)
                              (apply function each query tree rope start end keys))))
    (flet ((indents () (line-indents (tuatara.buffer:buffer-string (tuatara.command:current-buffer)))))
      (unwind-protect
           (session-on-deep-rust
            (list (lambda () (setf (tuatara.buffer:buffer-point (tuatara.command:current-buffer)) at))
                  (command-run 'tuatara.defaults::newline)
                  (lambda () (setf first-indent (third (indents))))
                  (session-awaited (lambda (f) (declare (ignore f)) (= 8 (third (indents))))
                                   :then (list (command-run 'tuatara.defaults::undo)
                                               (lambda ()
                                                 (setf undone (tuatara.buffer:buffer-string
                                                               (tuatara.command:current-buffer)))))))
            :text original)
        (sb-int:unencapsulate 'tuatara.syntax:map-query-matches 'given-up-here)
        (sb-int:unencapsulate 'tuatara.syntax:matches-found 'counted))
      (true (plusp found) "matches found in the background")
      (is eql 4 first-indent "the line before's indentation at once")
      (is equal original undone "one undo"))))



(defun call-giving-up-once (nth function)
  "Call FUNCTION with the NTH request for matches on this thread, not for
colours, given up as the editor's short time gives them up, once."
  (let ((here sb-thread:*current-thread*) (asked 0))
    (sb-int:encapsulate 'tuatara.syntax:map-query-matches 'given-up-once
                        (lambda (original each query tree rope start end &rest keys)
                          (if (and (eq sb-thread:*current-thread* here) (not (getf keys :partial))
                                   (= nth (incf asked)))
                              (tuatara.syntax::give-up-matches query tree rope start end nil t)
                              (apply original each query tree rope start end keys))))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'tuatara.syntax:map-query-matches 'given-up-once))))

(defun lists-moved-later (selecting)
  "Point and mark, and whether the region is active, after C-u 3 C-M-n from the
start of a Lisp line of five lists, the region from there active with
SELECTING, the matches of its second step given up once."
  (let ((seen nil))
    (call-giving-up-once
     2 (lambda ()
         (session-on-deep-rust
          (list (lambda ()
                  (let ((buffer (tuatara.command:current-buffer)))
                    (setf (tuatara.buffer:buffer-point buffer) 0)
                    (when selecting
                      (setf (tuatara.buffer:buffer-mark buffer) 0
                            (tuatara.buffer:buffer-mark-active-p buffer) t))))
                (lambda ()
                  (tuatara.command:set-prefix tuatara.command:*editor* 3 t)
                  (tuatara.command:run-command tuatara.command:*editor* 'tuatara.defaults::forward-list))
                (session-awaited (lambda (f)
                                   (declare (ignore f))
                                   (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer) :running t)))
                                 :then (list (lambda ()
                                               (let ((buffer (tuatara.command:current-buffer)))
                                                 (setf seen (list (tuatara.buffer:buffer-point buffer)
                                                                  (tuatara.buffer:buffer-mark buffer)
                                                                  (tuatara.buffer:buffer-mark-active-p buffer))))))))
          :text (format nil "(a) (b) (c) (d) (e)~%") :type "lisp")))
    seen))

(define-test (syntax count-run-again-from-where-it-began)
  ;; C-u 3 C-M-n whose second step's matches are given up: run again from
  ;; where it began, ending three lists on, not four
  (is equal '(11 nil nil) (lists-moved-later nil)))

(define-test (syntax selection-extended-once)
  ;; the same with the region active: the selection is extended over three
  ;; lists from where it began, once
  (is equal '(11 0 t) (lists-moved-later t)))

(define-test (syntax recorded-keys-refuse-at-once)
  ;; while recorded keys play, a command whose matches are given up is
  ;; refused at once, nothing put off for later
  (let ((jobs :unseen) (said nil))
    (let ((text (session-on-deep-rust
                 (list (command-run 'tuatara.defaults::mark-whole-buffer)
                       (lambda ()
                         (let ((editor tuatara.command:*editor*))
                           ;; as though keys played
                           (sb-int:encapsulate 'tuatara.command::keys-playing-p 'playing (constantly t))
                           (unwind-protect (tuatara.command:run-command editor 'tuatara.defaults::indent-region)
                             (sb-int:unencapsulate 'tuatara.command::keys-playing-p 'playing))
                           (setf jobs (tuatara.runtime:jobs-of (tuatara.command:current-buffer) :running t)
                                 said (tuatara.command:editor-message editor))))))))
      (is eq nil jobs)
      (true (search "too long" (princ-to-string said)) "~s" said)
      (is equal (deep-rust-text) text))))

(define-test (syntax matches-job-taken-in-between-commands)
  ;; indenting put off for the background, ended while another command takes
  ;; in jobs of its own (TAKE-IN-SOON): taken in only once that command is
  ;; done, not inside it
  (let ((inside nil))
    (let ((text (session-on-deep-rust
                 (list (command-run 'tuatara.defaults::mark-whole-buffer)
                       (command-run 'tuatara.defaults::indent-region)
                       (lambda ()
                         (let ((buffer (tuatara.command:current-buffer)))
                           (tuatara.command::run-command-body
                            'a-test-command
                            (lambda ()
                              (loop repeat 1000
                                    while (find-if #'tuatara.runtime:job-running-p
                                                   (tuatara.runtime:jobs-of buffer))
                                    do (sleep 0.01))
                              (tuatara.defaults::take-in-soon
                               (tuatara.defaults::work-later buffer "a test's own work" (lambda () 1) #'identity)
                               5)
                              (setf inside (tuatara.buffer:buffer-string buffer)))
                            buffer)))
                       (session-awaited (lambda (f)
                                          (declare (ignore f))
                                          (= 4 (second (line-indents (tuatara.buffer:buffer-string
                                                                      (tuatara.command:current-buffer)))))))))))
      (is equal (deep-rust-text) inside "not indented inside the other command")
      (is equal '(0 4 4 8 4 0) (line-indents text)))))

(define-test (syntax new-lines-hold-no-tree-copies)
  ;; ten new lines while the indenting of the first is worked out in the
  ;; background: each copy of the tree made for them is let go
  (let ((here sb-thread:*current-thread*) (copies '()) (freed '()))
    (sb-int:encapsulate 'tuatara.syntax:copy-tree-pointer 'counted
                        (lambda (function tree)
                          (let ((copy (funcall function tree)))
                            (when (and copy (eq sb-thread:*current-thread* here)) (push copy copies))
                            copy)))
    (sb-int:encapsulate 'tuatara.syntax:free-tree 'counted
                        (lambda (function tree) (push tree freed) (funcall function tree)))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'slow
                        (lambda (function &rest arguments) (sleep 0.5) (apply function arguments)))
    (sb-int:encapsulate 'tuatara.syntax:map-query-matches 'given-up-here
                        (lambda (function each query tree rope start end &rest keys)
                          (if (and (eq sb-thread:*current-thread* here) (not (getf keys :partial))
                                   (not (nth-value 1 (tuatara.syntax:found-matches query tree rope start end))))
                              (tuatara.syntax::give-up-matches query tree rope start end nil t)
                              (apply function each query tree rope start end keys))))
    (unwind-protect
         (session-on-deep-rust
          (append (list (lambda () (setf (tuatara.buffer:buffer-point (tuatara.command:current-buffer)) 8)))
                  (loop repeat 10 collect (command-run 'tuatara.defaults::newline))
                  (list (session-awaited (lambda (f)
                                           (declare (ignore f))
                                           (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer)))))))
          :text (format nil "fn f() {~%}~%"))
      (sb-int:unencapsulate 'tuatara.syntax:map-query-matches 'given-up-here)
      (sb-int:unencapsulate 'tuatara.syntax:matches-found 'slow)
      (sb-int:unencapsulate 'tuatara.syntax:free-tree 'counted)
      (sb-int:unencapsulate 'tuatara.syntax:copy-tree-pointer 'counted))
    (true copies "copies made")
    (true (every (lambda (copy) (member copy freed)) copies) "every copy let go")))

(define-test (syntax one-job-for-a-command-given-again)
  ;; indenting given up twice while a long command runs, its first job ended
  ;; and waiting for that command to end: one job only
  (let ((started 0))
    (sb-int:encapsulate 'tuatara.syntax:matches-found 'counted
                        (lambda (function &rest arguments) (incf started) (apply function arguments)))
    (unwind-protect
         (session-on-deep-rust
          (list (command-run 'tuatara.defaults::mark-whole-buffer)
                (lambda ()
                  (let ((buffer (tuatara.command:current-buffer)))
                    ;; a long command: inside it, indenting given up twice, the first job ended meanwhile
                    (tuatara.command::run-command-body
                     'a-long-command
                     (lambda ()
                       (tuatara.command:run-command tuatara.command:*editor* 'tuatara.defaults::indent-region)
                       (loop repeat 1000
                             while (find-if #'tuatara.runtime:job-running-p (tuatara.runtime:jobs-of buffer))
                             do (sleep 0.01))
                       (tuatara.command:run-command tuatara.command:*editor* 'tuatara.defaults::indent-region))
                     buffer)))
                (session-awaited (lambda (f)
                                   (declare (ignore f))
                                   (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer)))))))
      (sb-int:unencapsulate 'tuatara.syntax:matches-found 'counted))
    (is = 1 started "jobs started")))

(define-test (syntax lines-asked-for-meanwhile-indented-to-the-last)
  ;; lines to indent asked for while others are indented in the background: the last of them too
  (let* ((half (format nil "fn a() {~%~{~a~%~}}~%" (loop repeat 6 collect "x();")))
         (tuatara.defaults::*indent-later-lines* 3) (asked '()) (indented nil))
    (flet ((settled (f)
             (declare (ignore f))
             (let ((buffer (tuatara.command:current-buffer)))
               (and (null (tuatara.runtime:jobs-of buffer))
                    (null (tuatara.buffer:buffer-local buffer 'tuatara.defaults::indent-later))))))
      (session-on-deep-rust
       (list (lambda ()
               (let ((buffer (tuatara.command:current-buffer)) (size (length half)))
                 (push (tuatara.defaults::indent-lines buffer 0 size :later t) asked)
                 ;; the second function's lines but its closing bracket
                 (push (tuatara.defaults::indent-lines buffer size (- (* 2 size) 3) :later t) asked)))
             (session-awaited #'settled
                              :then (list (lambda ()
                                            (setf indented (tuatara.buffer:buffer-string
                                                            (tuatara.command:current-buffer)))))))
       :text (concatenate 'string half half)))
    (is equal '(:later :later) asked)
    (is equal '(0 4 4 4 4 4 4 0 0 4 4 4 4 4 4 0) (subseq (line-indents indented) 0 16))))
