;;;; test/syntax-colours.lisp --- Tree-sitter: other languages, local names and colours on screen.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test (syntax text-in-other-languages)
  ;; the commands after RUN in a Containerfile are coloured as shell, and the
  ;; body of a Rust macro as Rust, over the colours around them
  (let* ((f (colour-session ""
                            (format nil "FROM fedora:44~%RUN dnf install -y gcc && echo \"$HOME\"~%") "containerfile"))
         (spans (aref (tuatara.frontend.fake:fake-spans f) 1)))
    (is equal '(0 3 :keyword) (first spans))
    (true (member '(4 7 :function) spans :test #'equal))
    (true (member '(23 25 :operator) spans :test #'equal))
    (true (member '(26 30 :function) spans :test #'equal)))
  (let* ((f (colour-session "" (format nil "fn f() { m!(if a { b } else { c }); }~%") "rs"))
         (spans (aref (tuatara.frontend.fake:fake-spans f) 0)))
    (flet ((top (start end)
             ;; the face painted last over the text, where colours lie over others
             (let ((face (third (find-if (lambda (s) (and (= (first s) start) (= (second s) end))) spans))))
               (if (listp face) (first face) face))))
      (is eq :keyword (top 12 14))
      (is eq :keyword (top 23 27))))
  ;; a comment with no marks in it (TODO, FIXME) keeps its colour alone
  (let ((f (colour-session "" (format nil "// a comment~%fn f() {}~%") "rs")))
    (is equal '((0 12 :comment)) (aref (tuatara.frontend.fake:fake-spans f) 0)))
  ;; a #! line names the language where no name is given: a Markdown code
  ;; block, a justfile's recipe
  (let ((spans (aref (tuatara.frontend.fake:fake-spans
                      (colour-session "" (format nil "```~%#!/bin/bash~%echo $HOME~%```~%") "md"))
                     2)))
    (true (find :function spans :key (lambda (s) (let ((f (third s))) (if (listp f) (first f) f))))))
  (let ((spans (let ((tuatara-user:*grammars-on* '(:common just)))
                 (aref (tuatara.frontend.fake:fake-spans
                        (colour-session "" (format nil "run:~%    #!/usr/bin/env python3~%    def f(): pass~%") "just"))
                       2))))
    (true (find :keyword spans :key (lambda (s) (let ((f (third s))) (if (listp f) (first f) f))))))
  ;; names of languages this editor does not colour are passed over: the
  ;; block has Markdown's colour alone
  (let ((f (colour-session "" (format nil "```nosuchlang~%x + 1~%```~%") "md")))
    (is equal '((0 5 :markup.raw.block)) (aref (tuatara.frontend.fake:fake-spans f) 1)))
  ;; a file name given in the text (Nix's writeText) is taken literally: a [ or * in it is only a character
  (true (tuatara.defaults::language-for-injection '(:filename "x.py")))
  (is eq (tuatara.defaults::language-for-injection '(:filename "x.py"))
      (tuatara.defaults::language-for-injection '(:filename "[x] *?.py"))))

(define-test (syntax long-text-in-other-languages)
  ;; a long text in another language (a code block of megabytes) is parsed
  ;; only near the lines being coloured, which are coloured all the same
  (let* ((text (with-output-to-string (o)
                 (format o "```python~%")
                 (dotimes (i 100000) (format o "def f~d(x):~%    return x~%" i))
                 (format o "```~%")))
         (markdown (tuatara.defaults::find-language 'markdown))
         (injections (list (tuatara.defaults::language-compiled-query markdown :injection)
                           (tuatara.defaults::injection-resolver :rich 3))))
    (multiple-value-bind (tree rope parser) (parse-string "markdown" text)
      (unwind-protect
           (let* ((middle (tuatara.text:rope-line-start rope (floor (length text) 2)))
                  (ranges (let ((tuatara.syntax:*helper* :shared))
                            (tuatara.syntax::injected-highlights injections tree rope middle (+ middle 60)))))
             ;; def as a keyword, the function's name as a function, in the middle
             (true (find-if (lambda (r) (and (<= middle (first r)) (eq (third r) :keyword))) ranges))
             (true (find-if (lambda (r) (and (<= middle (first r)) (eq (third r) :function))) ranges))
             ;; the text parsed is what lies near: the block's lines, cut near the window
             (destructuring-bind ((name spans)) (tuatara.syntax::injection-layers
                                                 (first injections) tree rope middle (+ middle 60)
                                                 (- middle 1000) (+ middle 1000))
               (is string= "python" name)
               (true (every (lambda (span) (and (<= (- middle 1000) (car span)) (<= (cdr span) (+ middle 1000)))) spans))))
        (release-parse tree parser)))))

(define-test (syntax local-names)
  ;; a parameter is coloured as a parameter wherever its function uses it;
  ;; other names keep their colours
  (let* ((f (colour-session "" (format nil "fn f(count: i32) -> i32 { let x = count + 1; x }~%") "rs"))
         (spans (aref (tuatara.frontend.fake:fake-spans f) 0)))
    (flet ((top (start end)
             (let ((face (third (find-if (lambda (s) (and (= (first s) start) (= (second s) end))) spans))))
               (if (listp face) (first face) face))))
      (is eq :variable.parameter (top 5 10))
      (is eq :variable.parameter (top 34 39))
      (is eq :variable (top 30 31))
      (is eq :variable (top 45 46))))
  ;; a name is its definition's in the innermost scope that has it: count in g
  ;; is g's own, not f's parameter
  (let* ((f (colour-session "" (format nil "fn f(count: i32) {} fn g() { let count = 1; count; }~%") "rs"))
         (spans (aref (tuatara.frontend.fake:fake-spans f) 0)))
    (flet ((top (start end)
             (let ((face (third (find-if (lambda (s) (and (= (first s) start) (= (second s) end))) spans))))
               (if (listp face) (first face) face))))
      (is eq :variable.parameter (top 5 10))
      (is eq :variable (top 44 49)))))

(define-test (syntax local-names-in-embedded-text)
  ;; in a Rust block of a Markdown file the parameter is coloured as one where
  ;; the function uses it, as in a Rust file
  (let* ((f (colour-session "" (format nil "```rust~%fn f(count: i32) -> i32 { count + 1 }~%```~%") "md"))
         (spans (aref (tuatara.frontend.fake:fake-spans f) 1)))
    (flet ((top (start end)
             (let ((face (third (find-if (lambda (s) (and (= (first s) start) (= (second s) end))) spans))))
               (if (listp face) (first face) face))))
      (is eq :variable.parameter (top 5 10))
      (is eq :variable.parameter (top 26 31)))))

(define-test (syntax local-name-places-fit)
  ;; a definition or a name used anywhere in a text parsed whole, with the largest number, is a fixnum event
  (true (typep (logior (ash (1- (ash 1 tuatara.syntax::+range-key-bits+)) (1+ tuatara.syntax::+local-event-place+))
                       (1- (ash 2 tuatara.syntax::+local-event-place+)))
               'fixnum)))

(define-test (syntax local-names-in-rules)
  ;; #is-not? local: a pattern for a builtin passes over a name that is local
  ;; where it is used; and a scope whose rules say local.scope-inherits false
  ;; (a Ruby method) sees no name defined outside it
  (is equal '(:local nil nil t) (tuatara.syntax::parse-predicate '("is-not?" "local")))
  (flet ((setup (language text)
           (let* ((language (tuatara.defaults::find-language language))
                  (grammar (tuatara.syntax:find-grammar (tuatara.defaults::language-grammar language)))
                  (rope (tuatara.text:string->rope text))
                  (parser (tuatara.syntax:make-parser grammar (tuatara.syntax:kept-helper :shared))))
             (values (tuatara.syntax:parse-rope parser rope) rope language parser)))
         (resolved-starts (table)
           (sort (loop for key being the hash-keys of table collect (ash key -31)) #'<)))
    (let ((text (format nil "console.log(1);~%function f(console) { return console; }~%")))
      (multiple-value-bind (tree rope language parser) (setup 'javascript text)
        (unwind-protect
             (multiple-value-bind (ranges resolved)
                 (tuatara.syntax::local-highlights (tuatara.defaults::language-compiled-query language :locals) tree rope 0 0 (length text)
                                                   (constantly nil))
               (declare (ignore ranges))
               (let* ((used (search "return console" text))
                      (at (+ used 7))
                      (query (tuatara.defaults::language-compiled-query language :colouring))
                      (faces (map 'vector (lambda (name) (intern (string-upcase name) :keyword)) (tuatara.syntax:query-captures query))))
                 (is equal (list at) (resolved-starts resolved))
                 (flet ((face-at (start local)
                          (let ((tuatara.syntax::*local-references* local))
                            (third (find start (tuatara.syntax::rich-highlights query tree rope 0 (length text) faces)
                                         :key #'first)))))
                   (is eq :variable.builtin (face-at 0 resolved))
                   (is eq :variable.builtin (face-at at nil))
                   (is eq :variable (face-at at resolved)))))
          (tuatara.syntax:free-tree tree)
          (tuatara.syntax:delete-parser parser))))
    (let ((text (format nil "proc { |a|~%  def m~%    a~%  end~%  a~%}~%")))
      (multiple-value-bind (tree rope language parser) (setup 'ruby text)
        (unwind-protect
             (multiple-value-bind (ranges resolved)
                 (tuatara.syntax::local-highlights (tuatara.defaults::language-compiled-query language :locals) tree rope 0 0 (length text)
                                                   (constantly nil))
               (declare (ignore ranges))
               ;; the a after the method is the block's parameter; the one in it is not
               (is equal (list (search (format nil "a~%}") text)) (resolved-starts resolved)))
          (tuatara.syntax:free-tree tree)
          (tuatara.syntax:delete-parser parser))))
    ;; every local name used gets its colour, not only the last found
    (let ((text (format nil "function f(a, b) { return a + b; }~%")))
      (multiple-value-bind (tree rope language parser) (setup 'javascript text)
        (unwind-protect
             (let ((ranges (tuatara.syntax::local-highlights (tuatara.defaults::language-compiled-query language :locals) tree rope 0 0 (length text)
                                                             (constantly :variable))))
               (is equal (list (search "a + b" text) (+ 4 (search "a + b" text)))
                   (remove-if (lambda (start) (< start (search "return" text))) (mapcar #'first ranges))))
          (tuatara.syntax:free-tree tree)
          (tuatara.syntax:delete-parser parser))))))

(define-modal-test (syntax colours-on-screen)
  (let ((f (colour-session "" (format nil "fn main() {~%    let x = 1; // one~%}~%") "rs")))
    (is equal '((0 2 :keyword) (3 7 :function) (7 9 :punctuation.bracket) (10 11 :punctuation.bracket))
        (aref (tuatara.frontend.fake:fake-spans f) 0))
    (is equal
        '((4 7 :keyword)
          (8 9 :variable)
          (10 11 :operator)
          (12 13 :constant.numeric)
          (13 14 :punctuation)
          (15 21 :comment))
        (aref (tuatara.frontend.fake:fake-spans f) 1)))
  ;; typed text is coloured in the frame that shows it
  (let ((f (colour-session "i p u b SPC C-g" (format nil "fn main() {}~%") "rs")))
    (is string= "pub fn main() {}" (tuatara.frontend.fake:fake-screen-line f 0))
    (is equal '(0 3 :keyword) (first (aref (tuatara.frontend.fake:fake-spans f) 0))))
  ;; the sparse style, chosen for the language, colours less
  (unwind-protect
       (progn
         (tuatara-user:set-colouring 'rust :sparse)
         (let ((f (colour-session "" (format nil "fn main() {~%    let x = 1; // one~%}~%") "rs")))
           (is equal '((0 2 :keyword) (3 7 :function)) (aref (tuatara.frontend.fake:fake-spans f) 0))
           (is equal '((4 7 :keyword) (12 13 :constant.numeric) (15 21 :comment))
               (aref (tuatara.frontend.fake:fake-spans f) 1)))
         (tuatara-user:set-colouring 'rust :sparse :level 1)
         (let ((f (colour-session "" (format nil "fn main() {~%    let x = 1; // one~%}~%") "rs")))
           (is equal '() (aref (tuatara.frontend.fake:fake-spans f) 0))
           (is equal '((15 21 :comment)) (aref (tuatara.frontend.fake:fake-spans f) 1)))
         (tuatara-user:set-colouring 'rust :sparse :level 4)
         (let ((f (colour-session "" (format nil "fn main() {~%}~%") "rs")))
           (is equal '((0 2 :keyword) (3 7 :function) (7 9 :punctuation.bracket) (10 11 :punctuation.bracket))
               (aref (tuatara.frontend.fake:fake-spans f) 0))))
    (tuatara-user:set-colouring 'rust :rich :level 3))
  ;; M-x rotate-colouring goes from rich to sparse to none and round again
  (unwind-protect
       (let ((text (format nil "fn main() {~%    let x = 1; // one~%}~%")))
         (let ((f (colour-session "M-x r o t a t e - c o l o u r i n g RET" text "rs")))
           (true (tuatara.frontend.fake:fake-frame-showing f "Rust colouring: sparse"))
           (is equal '((0 2 :keyword) (3 7 :function)) (aref (tuatara.frontend.fake:fake-spans f) 0)))
         (let ((f (colour-session "M-x r o t a t e - c o l o u r i n g RET" text "rs")))
           (true (tuatara.frontend.fake:fake-frame-showing f "Rust colouring: none"))
           (is equal '() (aref (tuatara.frontend.fake:fake-spans f) 0)))
         (let ((f (colour-session "M-x r o t a t e - c o l o u r i n g RET" text "rs")))
           (true (tuatara.frontend.fake:fake-frame-showing f "Rust colouring: rich"))
           (is equal '((0 2 :keyword) (3 7 :function) (7 9 :punctuation.bracket) (10 11 :punctuation.bracket))
               (aref (tuatara.frontend.fake:fake-spans f) 0)))
         (let ((f (colour-session "M-x r o t a t e - c o l o u r i n g RET" "plain" "txt")))
           (true (tuatara.frontend.fake:fake-frame-showing f "is not in the mode of a language"))))
    (tuatara-user:set-colouring 'rust :rich))
  (fail (tuatara-user:set-colouring 'cobol :rich))
  (fail (tuatara-user:set-colouring 'rust :loud))
  (fail (tuatara-user:set-colouring 'lisp :sparse :level 5)))

(define-test (syntax colouring-by-mode)
  ;; a style for every buffer (t), one for the modes made from a mode
  ;; (prog-mode) and a language's own: the language's first, then the nearest
  ;; mode's, then every buffer's
  (let ((rust (tuatara.defaults::find-language 'rust))
        (bash (tuatara.defaults::find-language 'bash))
        (csv (make-instance 'tuatara.defaults::csv-mode)))
    (flet ((colouring (language) (multiple-value-list (tuatara.defaults::language-colouring language)))
           (unset ()
             (setf tuatara.defaults::*colouring-rules* '()
                   tuatara.defaults::*csv-colouring* nil
                   (tuatara.defaults::language-style rust) nil (tuatara.defaults::language-level rust) nil
                   (tuatara.defaults::language-style bash) nil (tuatara.defaults::language-level bash) nil)))
      (unwind-protect
           (progn
             (unset)
             (is equal '(:rich 3) (colouring bash))
             (tuatara-user:set-colouring t :none)
             (is equal '(:none 3) (colouring bash))
             (is eq :none (tuatara.defaults::csv-colouring csv))
             ;; text in no mode of its own, as Markdown's inline text, goes by every buffer's
             (is equal '(:none 3) (colouring (tuatara.defaults::find-language 'markdown-inline)))
             (tuatara-user:set-colouring 'prog-mode :sparse :level 1)
             (is equal '(:sparse 1) (colouring bash))
             (is eq :none (tuatara.defaults::csv-colouring csv))
             (tuatara-user:set-colouring 'rust :rich)
             (is equal '(:rich 3) (colouring rust))
             ;; on the screen: Rust rich, a shell script sparse at level 1
             (let ((f (colour-session "" (format nil "fn main() {}~%") "rs")))
               (is equal '(0 2 :keyword) (first (aref (tuatara.frontend.fake:fake-spans f) 0))))
             (let ((f (colour-session "" (format nil "echo hi # note~%") "sh")))
               (is equal '((8 14 :comment)) (aref (tuatara.frontend.fake:fake-spans f) 0)))
             ;; rotate-colouring goes on from what the buffer shows, as the language's own
             (let ((f (colour-session "M-x r o t a t e - c o l o u r i n g RET" (format nil "echo hi~%") "sh")))
               (true (tuatara.frontend.fake:fake-frame-showing f "Bash colouring: none")))
             (is eq :none (tuatara.defaults::language-style bash))
             ;; a mode no language is coloured in is refused
             (fail (tuatara-user:set-colouring 'special-mode :sparse))
             (fail (tuatara-user:set-colouring 'calendar-mode :sparse))
             ;; Org, coloured by rules of its own, takes a style as a language does
             (is eq :sparse (tuatara-user:set-colouring 'org-mode :sparse))
             (is equal
                 '(:sparse 3)
                 (multiple-value-list (tuatara.defaults::colouring-rule (make-instance 'tuatara.defaults::org-mode)))))
        (unset)))))

(define-modal-test (syntax c-language)
  ;; .c and .h files are C
  (is eq 'tuatara.defaults::c-mode (tuatara.modes:mode-for-file #p"/src/main.c"))
  (is eq 'tuatara.defaults::c-mode (tuatara.modes:mode-for-file #p"/src/main.h"))
  ;; coloured by the rules for C
  (let* ((f (colour-session "" (format nil "int main(void) {~%    return 0; // done~%}~%") "c"))
         (first-row (aref (tuatara.frontend.fake:fake-spans f) 0))
         (second-row (aref (tuatara.frontend.fake:fake-spans f) 1)))
    (flet ((face-at (spans start end)
             (let ((face (third (find-if (lambda (s) (and (= (first s) start) (= (second s) end))) spans))))
               (if (listp face) (first face) face))))
      (true (search "TYPE" (symbol-name (face-at first-row 0 3))))
      (is eq :function (face-at first-row 4 8))
      (true (search "KEYWORD" (symbol-name (face-at second-row 4 10))))
      (is eq :comment (face-at second-row 14 21))))
  ;; a parameter is coloured as one wherever the function uses it
  (let* ((f (colour-session "" (format nil "int f(int count) { return count + 1; }~%") "c"))
         (spans (aref (tuatara.frontend.fake:fake-spans f) 0)))
    (flet ((face-at (start end)
             (let ((face (third (find-if (lambda (s) (and (= (first s) start) (= (second s) end))) spans))))
               (if (listp face) (first face) face))))
      (is eq :variable.parameter (face-at 10 15))
      (is eq :variable.parameter (face-at 26 31))))
  ;; a function, a parameter and a type selected, and commented with //
  (flet ((region (keys text)
           (let (result)
             (with-file-session ((f editor) keys text "c")
               (setf result (session-region-text editor)))
             result))
         (after (keys text)
           (let (result)
             (with-file-session ((f editor) keys text "c")
               (setf result (session-text editor)))
             result)))
    (let ((c (format nil "int add(int a, int b) {~%    return a + b;~%}~%struct p { int x; };~%")))
      (is string= (format nil "{~%    return a + b;~%}") (region "j m f" c))
      (is string= "int b" (region "l l l l l l l l l l l l l l l l m r" c))
      (is string= "{ int x; }" (region "j j j l l l l l l l l l l m t" c))
      (is string= "struct p { int x; }" (region "j j j l l l l l l l l l l m T" c)))
    (is string= (format nil "// x = 1;~%") (after "C" (format nil "x = 1;~%")))
    ;; > indents four columns a level
    (is string= (format nil "int f() {~%    return 1;~%}~%") (after "j >" (format nil "int f() {~%return 1;~%}~%")))))

(define-test (syntax colours-far-into-a-large-text)
  ;; lines beyond the first 2 and 4 GiB of a text are coloured where they stand
  (let* ((filler (tuatara.text:string->rope
                  (with-output-to-string (s) (loop repeat (* 16 1024) do (format s "// ~60,,,'-a~%" "")))))
         (code (format nil "fn f(p: u8) -> u8 {~%    g(p, \"line\")~%}~%"))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0)))
    (dolist (copies (list (ceiling (* 5/2 (expt 2 30)) (tuatara.text:rope-octet-length filler))
                          (ceiling (* 9/2 (expt 2 30)) (tuatara.text:rope-octet-length filler))))
      (let* ((rope (apply #'tuatara.text:splice-rope (tuatara.text:make-rope) 0 0
                          (append (make-list copies :initial-element filler)
                                  (list (tuatara.text:string->rope code) filler))))
             (at (* copies (tuatara.text:rope-octet-length filler)))
             (buffer (tuatara.buffer:make-buffer "*syntax-far*" :text rope)))
        (unwind-protect
             (let* ((syntax (tuatara.syntax:attach-syntax buffer grammar))
                    (shown (first (tuatara.syntax:syntax-highlights syntax query faces
                                                                    (list (cons at (+ at (length code)))))))
                    (string (+ at (search "\"line\"" code))))
               (true (tuatara.syntax:syntax-too-big syntax))
               (true (find-if (lambda (range) (and (= string (first range)) (= (+ string 6) (second range)))) shown)
                     "the string at ~d is coloured" string)
               (true (every (lambda (range) (<= at (first range) (second range) (+ at (length code)))) shown)))
          (tuatara.syntax:detach-syntax buffer)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (syntax grammar-names-name-files-there)
  ;; a grammar's name never leads out of the grammar directories
  (let ((looked '()))
    (sb-int:encapsulate 'tuatara.syntax::find-grammar-file 'noting-looks
                        (lambda (function name) (push name looked) (funcall function name)))
    (unwind-protect
         (progn
           (false (tuatara.syntax:find-grammar "../grammars/rust"))
           (false (tuatara.syntax:find-grammar "/tmp/x"))
           (false (tuatara.syntax:find-grammar "Rust"))
           (false (find-if (lambda (name) (find #\/ name)) looked))
           (true (tuatara.syntax:find-grammar "rust"))
           (true (tuatara.syntax:find-grammar "c-sharp")))
      (sb-int:unencapsulate 'tuatara.syntax::find-grammar-file 'noting-looks))))

(define-test (syntax predicates-copy-no-long-text)
  ;; #any-of? on a long node and #eq? with a text make no copy of either
  (let* ((test-any (tuatara.syntax::parse-predicate (list "any-of?" 0 "fn" "let")))
         (test-eq (tuatara.syntax::parse-predicate (list "eq?" 0 "fn"))))
    (flet ((consed (test length)
             (let* ((rope (tuatara.text:string->rope (make-string length :initial-element #\a)))
                    (captures (make-array 4 :element-type 'fixnum :initial-contents (list 0 0 length 0))))
               (nth-value 2 (tuatara.bench::measuring
                              (loop repeat 100 do (tuatara.syntax::text-test-passes-p
                                                   (first test) 0 (third test) nil rope captures 1)))))))
      (true (< (consed test-any (* 1024 1024)) 4096) "#any-of? on a megabyte")
      (true (< (consed test-any (* 64 1024)) 4096) "#any-of? on 64 KB")
      (true (< (consed test-eq 2) 1024) "#eq? on two octets"))))

(define-test (syntax predicates-tested-without-copies)
  ;; the tests of a rule on its nodes' text read short text on the stack: matching the
  ;; rules of colour over a file makes next to nothing for each match
  (let* ((test-match (tuatara.syntax::parse-predicate (list "match?" 0 "^[A-Z]")))
         (test-any (tuatara.syntax::parse-predicate (list "any-of?" 0 "fn" "Kea")))
         (test-eq (tuatara.syntax::parse-predicate (list "eq?" 0 1)))
         (rope (tuatara.text:string->rope "Kea kea é Kea"))
         (captures (make-array 8 :element-type 'fixnum :initial-contents (list 0 0 3 0 1 11 14 0))))
    (flet ((passes (test) (tuatara.syntax::text-test-passes-p (first test) 0 (third test) nil rope captures 2)))
      (true (passes test-match))
      (true (passes test-any))
      (true (passes test-eq))
      (setf (aref captures 5) 4 (aref captures 6) 7)
      (false (passes test-eq))
      (is = 0 (nth-value 2 (tuatara.bench::measuring
                             (loop repeat 100 do (passes test-match) (passes test-any) (passes test-eq)))))))
  (let ((language (tuatara.defaults::find-language 'rust)))
    (when (and language (tuatara.defaults::language-compiled-query language :colouring))
      (let* ((query (tuatara.defaults::language-compiled-query language :colouring))
             (text (with-output-to-string (o)
                     (dotimes (i 300)
                       (format o "pub fn kea_~d(x: &str) -> Result<String, Error> {~%    if x == \"kea\" { return Ok(None); }~%    self.call(true, 'c')?~%}~%" i))))
             (rope (tuatara.text:string->rope text))
             (parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar (tuatara.defaults::language-grammar language))
                                                 (tuatara.syntax:kept-helper :shared)))
             (tree (tuatara.syntax:parse-rope parser rope))
             (matches 0))
        (unwind-protect
             (flet ((run () (tuatara.syntax:map-query-matches (lambda (p c n) (declare (ignore p c n)) (incf matches))
                                                              query tree rope 0 (length text))))
               (run)
               (let ((consed (loop repeat 3 minimize (nth-value 2 (tuatara.bench::measuring (run))))))
                 (true (< consed (* 16 1024)) "~:d matches consed ~:d octets" (floor matches 4) consed)))
          (release-parse tree parser))))))

(define-test (syntax colouring-garbage-flat-with-rows)
  ;; typing in a coloured buffer: the garbage of its colours, worked out
  ;; afresh after each key, does not grow with the rows the window shows
  (let ((text (with-output-to-string (s)
                (dotimes (i 300)
                  (format s "(defun f~d (x &key (y ~d))~%  \"Doc ~d.\" (list :k x y 'f~d #\\a \"s~d\" (+ 1 2)))~%"
                          i i i i i)))))
    (multiple-value-bind (low low-worked) (typing-garbage-per-key text "lisp" 20 *colouring-functions*)
      (multiple-value-bind (high high-worked) (typing-garbage-per-key text "lisp" 60 *colouring-functions*)
        ;; the colours were worked out again for each key that changed the text
        (true (>= low-worked 16) "~d colourings" low-worked)
        (true (>= high-worked 16) "~d colourings" high-worked)
        (true (< (/ (- high low) 40) 64) "~,1f octets a key at 20 rows, ~,1f at 60: ~,1f more for each row"
              low high (/ (- high low) 40))))))

(define-test (syntax comments-coloured-again-only-when-changed)
  ;; typing on one line of a Lisp text with a comment on every line: the
  ;; comments, read as text in another language, are not parsed and coloured
  ;; again while their text is the same, so a taller window colours no more
  ;; for each key, and makes far less garbage for each row
  (let ((text (with-output-to-string (s)
                (dotimes (i 300)
                  (format s "(defun f~d (x) (list x 'a)) ; note ~d: TODO look again~%" i i)))))
    (multiple-value-bind (low low-worked) (typing-garbage-per-key text "lisp" 20 *colouring-functions*)
      (multiple-value-bind (high high-worked) (typing-garbage-per-key text "lisp" 60 *colouring-functions*)
        (true (>= low-worked 16) "~d colourings" low-worked)
        (is = low-worked high-worked "~d colourings at 20 rows, ~d at 60" low-worked high-worked)
        (true (< (/ (- high low) 40) 1024) "~,1f octets a key at 20 rows, ~,1f at 60: ~,1f more for each row"
              low high (/ (- high low) 40))))))

(define-test (syntax local-names-garbage-flat-with-rows)
  ;; typing in Rust: the local names shown are told apart by their octets in
  ;; room used again, so a taller window makes no more garbage for each key
  (let ((text (with-output-to-string (s)
                (dotimes (i 300) (format s "fn f~d(p: u8, q: u8) -> u8 { let a = p + q; g(a, p) }~%" i)))))
    (multiple-value-bind (low low-worked) (typing-garbage-per-key text "rs" 20 '(tuatara.syntax::local-highlights))
      (multiple-value-bind (high high-worked) (typing-garbage-per-key text "rs" 60 '(tuatara.syntax::local-highlights))
        (true (>= low-worked 16) "~d colourings" low-worked)
        (true (>= high-worked 16) "~d colourings" high-worked)
        (true (< (/ (- high low) 40) 64) "~,1f octets a key at 20 rows, ~,1f at 60: ~,1f more for each row"
              low high (/ (- high low) 40))))))

(define-test (syntax edits-told-in-one-request)
  ;; the edits of one change reach the tree, and the copy a parse begins
  ;; from is made, in one request to the helper however many places change
  (let* ((text (with-output-to-string (s) (dotimes (i 40) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-edits*" :text text))
         (requests 0))
    (unwind-protect
         (let ((syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "rust"))))
           (parse-done syntax)
           (flet ((requests-for (places)
                    (parse-done syntax)
                    (setf requests 0)
                    ;; this thread's, not those of the parse it starts
                    (let ((here sb-thread:*current-thread*))
                      (sb-int:encapsulate 'tuatara.syntax::call-send 'counting
                                          (lambda (function &rest arguments)
                                            (when (eq sb-thread:*current-thread* here) (incf requests))
                                            (apply function arguments))))
                    (unwind-protect
                         (tuatara.buffer:buffer-edit
                          buffer (coerce (loop for i below places
                                               for at = (search (format nil "f~d(" i)
                                                                (tuatara.buffer:buffer-string buffer))
                                               collect (tuatara.text:make-edit at at (sb-ext:string-to-octets "x")))
                                         'vector))
                      (sb-int:unencapsulate 'tuatara.syntax::call-send 'counting))
                    requests))
             (let ((one (requests-for 1)) (twenty (requests-for 20)))
               (is = 1 one "~d requests for an edit in one place" one)
               (is = one twenty "~d requests for one place, ~d for twenty" one twenty)
               ;; the tree followed the edits
               (parse-done syntax)
               (is equal (tuatara.buffer:buffer-string buffer)
                   (tuatara.text:rope-string (tuatara.syntax:syntax-rope syntax)))
               (false (tree-holds-error-p (tuatara.syntax:syntax-tree syntax))))))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax colours-worked-out-once-for-a-slow-parse)
  ;; a key whose parse is not done in time to be shown shows the colours of
  ;; before moved with the text; they are worked out once, as the parse is done
  (let ((path (records-file (with-output-to-string (s)
                              (dotimes (i 200) (format s "(defun f~d (x) (list x \"s\" 'a))~%" i)))
                            :type "lisp"))
        (buffer nil) (counting nil) (worked-out 0) (keys 0))
    (flet ((parsed ()
             ;; the parse of the key done, and the window drawn after it
             (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
               (loop repeat 500
                     for job = (tuatara.syntax:syntax-job syntax)
                     while (and job (not (tuatara.syntax::job-finished-p syntax job)))
                     do (sleep 0.01)))))
      (sb-int:encapsulate 'tuatara.syntax::run-parse-job 'slow
                          (lambda (function syntax job) (sleep 0.1) (funcall function syntax job)))
      (sb-int:encapsulate 'tuatara.syntax:rich-highlights 'counting
                          (lambda (function &rest arguments)
                            (when counting (incf worked-out))
                            (apply function arguments)))
      (unwind-protect
           (let ((tuatara.syntax:*syntax-wait* 0.01) (tuatara.defaults::*rules-wait* 30))
             (run-keys (list* (lambda ()
                                (setf buffer (tuatara.command:current-buffer))
                                (loop repeat 600
                                      for language = (tuatara.buffer:buffer-local buffer :syntax-pending)
                                      until (or (null language) (tuatara.syntax:buffer-syntax buffer))
                                      do (tuatara.defaults::start-parsing buffer language) (sleep 0.05))
                                (parsed))
                              :tick "C-v i" (lambda () (parsed) (setf counting t))
                              (loop for key in '("a" "b" "c" "DEL" "DEL" "DEL")
                                    append (list key (lambda () (incf keys) (parsed)) :tick)))
                       :file path :width 100 :height 20))
        (sb-int:unencapsulate 'tuatara.syntax::run-parse-job 'slow)
        (sb-int:unencapsulate 'tuatara.syntax:rich-highlights 'counting)
        (kill-records buffer path)))
    (is = 6 keys)
    (true (<= keys worked-out (1+ keys)) "colours worked out ~d times for ~d keys" worked-out keys)))

(define-test (syntax parts-coloured-from-one-tree)
  ;; a window showing two parts of a text (a fold between them): a parse
  ;; that comes in while the first part's colours are worked out does not
  ;; take their room for the second's, so both are painted as they are
  (let ((path (records-file (with-output-to-string (s)
                              (dotimes (i 120) (format s "(defun f~d (x) (list x \"s~d\" 'a))~%" i i)))
                            :type "lisp"))
        (buffer nil) (gate nil) (ready nil) (painted nil) (settled nil) (before 0))
    (flet ((wait-for (test) (loop repeat 1000 until (funcall test) do (sleep 0.01)))
           ;; the faces of the text rows of the frame N frames ago, not the mode line's
           (frame (n) (let ((history (tuatara.frontend.fake:fake-face-history
                                      (tuatara.command:editor-frontend tuatara.command:*editor*))))
                        (subseq (coerce (car (nth n history)) 'list) 0 16))))
      (sb-int:encapsulate 'tuatara.syntax::run-parse-job 'gated
                          (lambda (function syntax job)
                            (when gate (loop repeat 1000 until ready do (sleep 0.01)))
                            (funcall function syntax job)))
      (sb-int:encapsulate 'tuatara.syntax:rich-highlights 'gated
                          (lambda (function &rest arguments)
                            (multiple-value-prog1 (apply function arguments)
                              ;; the parse comes in after the first part's colours
                              (when (and gate (not ready))
                                (setf ready t)
                                (let ((syntax (tuatara.syntax:buffer-syntax buffer)))
                                  (wait-for (lambda ()
                                              (let ((job (tuatara.syntax:syntax-job syntax)))
                                                (or (null job) (tuatara.syntax::job-finished-p syntax job))))))))))
      (unwind-protect
           (let ((tuatara.syntax:*syntax-wait* 0) (tuatara.defaults::*rules-wait* 30))
             (run-keys
                       (list (lambda ()
                               (setf buffer (tuatara.command:current-buffer))
                               (loop repeat 600
                                     for language = (tuatara.buffer:buffer-local buffer :syntax-pending)
                                     until (or (null language) (tuatara.syntax:buffer-syntax buffer))
                                     do (tuatara.defaults::start-parsing buffer language) (sleep 0.05))
                               (parse-done (tuatara.syntax:buffer-syntax buffer))
                               (let ((text (tuatara.buffer:buffer-string buffer)))
                                 (tuatara.display:fold-region buffer
                                                              (search "(defun f4 " text)
                                                              (search "(defun f9 " text))))
                             :tick
                             (lambda ()
                               ;; an edit past what is shown, its parse held back
                               (setf gate t
                                     before (length (tuatara.frontend.fake:fake-face-history
                                                     (tuatara.command:editor-frontend tuatara.command:*editor*))))
                               (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) " ")
                               ;; none kept to move: as when many windows have taken their room
                               (setf (tuatara.syntax::syntax-cache (tuatara.syntax:buffer-syntax buffer)) nil))
                             :tick
                             ;; the first frame drawn after the edit
                             (lambda ()
                               (setf painted (frame (- (length (tuatara.frontend.fake:fake-face-history
                                                                (tuatara.command:editor-frontend tuatara.command:*editor*)))
                                                       before 1))))
                             (lambda () (setf gate nil ready t))
                             :tick
                             (lambda () (setf settled (frame 0))))
                       :file path :width 100 :height 20))
        (sb-int:unencapsulate 'tuatara.syntax::run-parse-job 'gated)
        (sb-int:unencapsulate 'tuatara.syntax:rich-highlights 'gated)
        (kill-records buffer path)))
    (true painted)
    (is equal settled painted)))

(defun colours-as-the-editor (buffer syntax name &optional parts)
  "The colours of BUFFER's text in PARTS, by default the whole of it, its
SYNTAX's, by the rules of the language NAME in the rich style, worked out as
the editor's thread does in one frame (on a thread that must not wait); true
as a second value while work on them, a parse included, is under way in the
background."
  (let* ((language (language-named name))
         (query (tuatara.defaults::language-compiled-query language :colouring))
         (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
    (multiple-value-bind (injections locals)
        (tuatara.defaults::language-highlighting language :rich 3
                                                 (tuatara.defaults::language-compiled-query language :injection)
                                                 (tuatara.defaults::language-compiled-query language :locals))
      (values (tuatara.syntax:with-quick-budget
                (tuatara.syntax:syntax-highlights syntax query (tuatara.defaults::query-faces query :rich 3)
                                                  (or parts
                                                      (list (cons 0 (tuatara.text:rope-octet-length
                                                                     (tuatara.buffer:buffer-text buffer)))))
                                                  injections locals))
              (let ((kept (tuatara.buffer:buffer-local buffer :injections-kept)))
                ;; a parse the colouring itself started and did not wait out leaves the old tree's colours
                (or (and (tuatara.syntax::syntax-job syntax) t)
                    (and kept (tuatara.syntax::injections-kept-job kept) t)))))))

(defun buffer-parsed-as (text name)
  "A buffer holding TEXT, parsed whole by the grammar of the language NAME,
and its syntax, as two values."
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*as-the-editor*") :text text))
         (syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar
                                                       (tuatara.defaults::language-grammar (language-named name))))))
    (parse-done syntax)
    (values buffer syntax)))

(define-test (syntax main-colours-once-after-texts-parsed-later)
  ;; the comments of a Lisp text, read as text in another language, parsed
  ;; in the background and taken in within the moment waited for: only they
  ;; are coloured again, the text's own colours worked out once
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "(defun f (x) x) ; note one~%(defun g (y) y) ; note two~%") 'lisp)
    (let ((query (tuatara.defaults::language-compiled-query (language-named 'lisp) :colouring))
          (main 0))
      (sb-int:encapsulate 'tuatara.syntax:rich-highlights 'counted
                          (lambda (function &rest arguments)
                            (when (eq query (first arguments)) (incf main))
                            (apply function arguments)))
      (unwind-protect
           (let ((tuatara.syntax:*syntax-wait* 30))
             (multiple-value-bind (colours later) (colours-as-the-editor buffer syntax 'lisp)
               (true colours)
               (false later "the comments parsed in the moment waited"))
             (is = 1 main "the text's own colours worked out ~d times" main))
        (sb-int:unencapsulate 'tuatara.syntax:rich-highlights 'counted)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax deeper-texts-parsed-in-the-background)
  ;; Rust in a doc comment's code block, two deep in texts in other
  ;; languages: no text at any depth is parsed on the editor's thread, and
  ;; all are parsed in the background in the end
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "/// Adds.~%///~%/// ```~%/// let total = add(1, 2);~%/// ```~%~
                                     fn add(a: u8, b: u8) -> u8 { a + b }~%")
                        'rust)
    (let ((here sb-thread:*current-thread*)
          (parsed-here 0))
      (sb-int:encapsulate 'tuatara.syntax::parse-texts 'counted
                          (lambda (function rope parses &rest more)
                            (when (and (eq sb-thread:*current-thread* here)
                                       (some (lambda (parse) (null (tuatara.syntax::text-parse-tree parse))) parses))
                              (incf parsed-here))
                            (apply function rope parses more)))
      (unwind-protect
           (let ((deadline (tuatara.runtime:deadline-in 30)))
             (loop while (and (nth-value 1 (colours-as-the-editor buffer syntax 'rust))
                              (not (tuatara.runtime:deadline-passed-p deadline)))
                   do (sleep 0.02))
             ;; once more for the deeper text found once the first was parsed
             (loop while (and (nth-value 1 (colours-as-the-editor buffer syntax 'rust))
                              (not (tuatara.runtime:deadline-passed-p deadline)))
                   do (sleep 0.02))
             (is = 0 parsed-here "texts parsed on the editor's thread")
             (let ((table (tuatara.syntax::injections-kept-table
                           (tuatara.buffer:buffer-local buffer :injections-kept))))
               (true (>= (loop for value being the hash-values of table count (tuatara.syntax:tree-p value)) 2)
                     "the doc comment and the Rust in it parsed")))
        (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'counted)
        (tuatara.buffer:kill-buffer buffer)))))

(defun deep-python-text (depth)
  "Python text whose third line is a name DEPTH deep, a.a.a ..., in a function."
  (with-output-to-string (s)
    (format s "def f(x):~%    if x:~%        y = a")
    (dotimes (i depth) (write-string ".a" s))
    (format s "~%        return y~%    return 0~%")))

(define-test (syntax indent-refused-when-matches-given-up)
  ;; indenting code whose rules' matches are not all found in the time the
  ;; editor's thread gives them is refused, with nothing changed: no line set
  ;; to column 0 for want of the matches
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 30000) 'python)
    (unwind-protect
         (let* ((tuatara.syntax::*quick-matches-time* 0.001)
                (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p
                                                             (this-thread-only)))
                (rope (tuatara.buffer:buffer-text buffer))
                (changes (handler-case (tuatara.defaults::tree-indent-lines
                                        rope syntax (language-named 'python) 0 (tuatara.text:rope-octet-length rope))
                           (tuatara.syntax:matches-given-up () :refused))))
           (is eq :refused changes))
      (tuatara.buffer:kill-buffer buffer))))

;; the work in the background on a file's own colours held until let go
(defvar *own-colours-held* nil
  "While a list (THREAD BUFFER), the work on a file's own colours on threads
other than THREAD waits, while BUFFER, when given, still has what is kept
for its colours; for the tests of a result dropped.")

(defvar *own-colours-elsewhere* '()
  "The texts whose own colours were worked out away from the thread of
WITH-OWN-COLOURS-HELD, one for each time, while it runs.")

(defvar *own-colours-starts* '()
  "Where the own colours worked out away from the thread of
WITH-OWN-COLOURS-HELD start, one for each time, while it runs.")

(defvar *own-colours-thread* nil
  "The thread running WITH-OWN-COLOURS-HELD, or NIL.")

(defun own-colours-held (function &rest arguments)
  "OWN-COLOURS with FUNCTION, held as *OWN-COLOURS-HELD* says, ten seconds at
most, and its text noted in *OWN-COLOURS-ELSEWHERE* when away from the
thread of WITH-OWN-COLOURS-HELD."
  (let ((thread *own-colours-thread*))
    (when (and thread (not (eq thread sb-thread:*current-thread*)))
      (push (second arguments) *own-colours-elsewhere*)
      (push (nth 7 arguments) *own-colours-starts*)))
  (loop for (thread buffer) = *own-colours-held*
        while (and thread (not (eq thread sb-thread:*current-thread*))
                   (or (null buffer) (tuatara.buffer:buffer-local buffer :injections-kept)))
        repeat 1000
        do (sleep 0.01))
  (apply function arguments))

(defmacro with-own-colours-held ((buffer) &body body)
  "Run BODY with the work in the background on a file's own colours held
\(OWN-COLOURS-HELD) while *OWN-COLOURS-HELD* says, set here to hold it while
BUFFER, when true, has what is kept for its colours; let go after."
  `(progn
     (sb-int:encapsulate 'tuatara.syntax::own-colours 'held #'own-colours-held)
     (setf *own-colours-elsewhere* '() *own-colours-starts* '()
           ;; the global values, seen by the work in the background
           *own-colours-thread* sb-thread:*current-thread*
           *own-colours-held* (list sb-thread:*current-thread* ,buffer))
     (unwind-protect (progn ,@body)
       (setf *own-colours-held* nil *own-colours-thread* nil)
       (sb-int:unencapsulate 'tuatara.syntax::own-colours 'held))))

(defun own-colours-job (buffer)
  "The work on BUFFER's own colours under way in the background, or NIL."
  (let* ((kept (tuatara.buffer:buffer-local buffer :injections-kept))
         (job (and kept (tuatara.syntax::injections-kept-job kept))))
    (and job
         (find-if (lambda (item) (eq :own (first (tuatara.syntax::layer-work-key (first item)))))
                  (tuatara.syntax::injected-parse-items job))
         job)))

(defun colours-until-final (function)
  "Call FUNCTION, giving the colours and whether work on them is under way in
the background, until it is no longer, sixty seconds at most: its last
colours."
  (let ((deadline (tuatara.runtime:deadline-in 60)))
    (loop for (colours pending) = (multiple-value-list (funcall function))
          while (and pending (not (tuatara.runtime:deadline-passed-p deadline)))
          do (sleep 0.02)
          finally (return colours))))

(defun background-done (buffer)
  "Wait until no work on BUFFER's colours is under way in the background or
waits to be, sixty seconds at most."
  (let ((kept (tuatara.buffer:buffer-local buffer :injections-kept))
        (deadline (tuatara.runtime:deadline-in 60)))
    (loop for job = (and kept (tuatara.syntax::injections-kept-job kept))
          while (and job (not (tuatara.syntax::injected-parse-finished job))
                     (not (tuatara.runtime:deadline-passed-p deadline)))
          do (sleep 0.05))))

(defun matches-asked (function)
  "Call FUNCTION, counting the requests for matches sent on this thread and the
seconds waited for them: FUNCTION's value, the count and the seconds."
  (let ((here sb-thread:*current-thread*) (requests 0) (waited 0))
    (sb-int:encapsulate 'tuatara.syntax::call-send 'counted
                        (lambda (function call &rest arguments)
                          (let ((op (sb-sys:sap-ref-32 (tuatara.syntax::call-out call) 8))
                                (began (monotonic-seconds)))
                            (multiple-value-prog1 (apply function call arguments)
                              (when (and (eq sb-thread:*current-thread* here)
                                         (member op (list tuatara.syntax::+op-matches+
                                                          tuatara.syntax::+op-matches-many+)))
                                (incf requests)
                                (incf waited (- (monotonic-seconds) began)))))))
    (unwind-protect (values (funcall function) requests waited)
      (sb-int:unencapsulate 'tuatara.syntax::call-send 'counted))))

(defun deep-rows-text (count depth &optional (width 0))
  "Python text of COUNT lines, each a name DEPTH deep, a.a.a ..., given to x,
then as many statements y = 1 as make the line at least WIDTH characters
long."
  (with-output-to-string (s)
    (dotimes (i count)
      (let ((line (with-output-to-string (l)
                    (write-string "x = a" l)
                    (dotimes (j depth) (write-string ".a" l)))))
        (write-string line s)
        (loop repeat (ceiling (max 0 (- width (length line))) 7) do (write-string "; y = 1" s))
        (terpri s)))))

(defun row-parts (buffer)
  "The first 80 octets of each line of BUFFER, an ASCII text, as parts."
  (let ((text (tuatara.buffer:buffer-string buffer)))
    (loop for at = 0 then (1+ (position #\Newline text :start at))
          while (< at (length text))
          collect (cons at (+ at 80)))))

(defun deep-functions-text (count depth)
  "Python text of COUNT functions, each returning a name DEPTH deep."
  (with-output-to-string (s)
    (dotimes (i count)
      (format s "def f~d():~%    return a" i)
      (dotimes (j depth) (write-string ".a" s))
      (terpri s))))

(defun coloured-at-p (colours at)
  "True when one of COLOURS, the lists of the parts, begins at octet AT."
  (some (lambda (part) (find at part :key #'first)) colours))

(define-test (syntax own-deep-colours-from-the-background)
  ;; a file's own code nested deep, its matches missing the editor's short
  ;; time: its colours are worked out in the background once, shown, and kept
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 3000) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001))
           (multiple-value-bind (colours jobs)
               (colouring-jobs-counted
                (lambda () (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'python)))))
             (is = 1 jobs "colouring jobs")
             (true (coloured-at-p colours (search "return y" (tuatara.buffer:buffer-string buffer)))
                   "the code coloured")
             (multiple-value-bind (again jobs-again)
                 (colouring-jobs-counted
                  (lambda () (multiple-value-list (colours-as-the-editor buffer syntax 'python))))
               (false (second again) "final")
               (is = 0 jobs-again "work asked again"))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax ordinary-file-coloured-at-once)
  ;; ordinary code on the editor's thread: coloured whole in its first frame,
  ;; as off it, with no work in the background
  (let ((text (with-output-to-string (s)
                (dotimes (i 100)
                  (format s "def f~d(x, y):~%    total = x + y * ~d  # sum~%    return total~%" i i)))))
    (multiple-value-bind (buffer syntax) (buffer-parsed-as text 'python)
      (multiple-value-bind (other other-syntax) (buffer-parsed-as text 'python)
        (unwind-protect
             (let* ((language (language-named 'python))
                    (query (tuatara.defaults::language-compiled-query language :colouring))
                    (whole (list (cons 0 (length text))))
                    (full (multiple-value-bind (injections locals)
                              (tuatara.defaults::language-highlighting
                               language :rich 3 (tuatara.defaults::language-compiled-query language :injection)
                               (tuatara.defaults::language-compiled-query language :locals))
                            (tuatara.syntax:syntax-highlights other-syntax query
                                                              (tuatara.defaults::query-faces query :rich 3)
                                                              whole injections locals))))
               (multiple-value-bind (colours jobs)
                   (colouring-jobs-counted
                  (lambda () (multiple-value-list (colours-as-the-editor buffer syntax 'python))))
                 (is = 0 jobs "colouring jobs")
                 (false (second colours) "final")
                 (true full)
                 (is equal full (first colours))))
          (tuatara.buffer:kill-buffer buffer)
          (tuatara.buffer:kill-buffer other))))))

(define-test (syntax own-hostile-colours-wait-short)
  ;; a frame of eight parts, each a line of a file's own code holding a name
  ;; 5,000 deep, whose matches take far longer than the editor's short time:
  ;; the editor's thread asks for them once in the frame, the rest worked out
  ;; in the background
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-rows-text 8 5000) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.03))
           (multiple-value-bind (colours requests waited)
               (matches-asked (lambda () (colours-as-the-editor buffer syntax 'python (row-parts buffer))))
             (declare (ignore colours))
             (is = 1 requests "requests for matches")
             (true (< waited 1) "~,3f s waiting for matches" waited))
           (background-done buffer))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax own-budget-holds-failed-stretches)
  ;; the work in the background failing for every stretch: once it has failed
  ;; too often, a frame asks for the own matches once in all, not once a
  ;; part, and no more work is started for them
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-rows-text 8 5000) 'python)
    (let ((here sb-thread:*current-thread*))
      (sb-int:encapsulate 'tuatara.syntax::own-colours 'failing
                          (lambda (function &rest arguments)
                            (unless (eq sb-thread:*current-thread* here)
                              (error "a failure made by the test"))
                            (apply function arguments)))
      (unwind-protect
           (let ((tuatara.syntax::*quick-matches-time* 0.03)
                 (parts (row-parts buffer)))
             (dotimes (i 4)
               (colours-as-the-editor buffer syntax 'python parts)
               (background-done buffer)
               (sleep 0.05))
             (multiple-value-bind (result jobs)
                 (colouring-jobs-counted
                  (lambda ()
                    (multiple-value-list
                     (matches-asked (lambda () (colours-as-the-editor buffer syntax 'python parts))))))
               (is = 1 (second result) "requests for matches")
               (is = 0 jobs "colouring jobs")))
        (sb-int:unencapsulate 'tuatara.syntax::own-colours 'failing)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax own-stretches-in-view-final)
  ;; twelve rows of deep code in view, each in a stretch of its own: once
  ;; their colours are worked out in the background, frames show them all
  ;; and start no more work
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (deep-rows-text 12 3000 (+ 1024 tuatara.syntax::*later-colours-stretch*)) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001)
               (parts (row-parts buffer)))
           (true (= 12 (length parts)))
           (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'python parts)))
           (multiple-value-bind (frames jobs)
               (colouring-jobs-counted
                (lambda ()
                  (loop repeat 3
                        collect (multiple-value-list (colours-as-the-editor buffer syntax 'python parts))
                        do (sleep 0.05))))
             (is = 0 jobs "colouring jobs once final")
             (false (some #'second frames) "final")
             (is = 12 (length (first (first frames))) "rows coloured")
             (false (tuatara.syntax::injections-kept-next (tuatara.buffer:buffer-local buffer :injections-kept))
                    "work waiting")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax long-part-coloured-stretch-by-stretch)
  ;; a part of 300 KB of a file's own deep code, its matches missing the
  ;; editor's short time: it is coloured to its end, stretch by stretch, and
  ;; once final no more work is started
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-functions-text 50 3000) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001)
               (last (search "def f49" (tuatara.buffer:buffer-string buffer))))
           (true (> last (* 4 4 tuatara.syntax::*later-colours-stretch*)))
           (true (coloured-at-p (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'python))) last)
                 "the last function coloured")
           (multiple-value-bind (again jobs)
               (colouring-jobs-counted
                  (lambda () (multiple-value-list (colours-as-the-editor buffer syntax 'python))))
             (false (second again) "final")
             (is = 0 jobs "colouring jobs once final")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax long-block-coloured-stretch-by-stretch)
  ;; the same for a Python block of a Markdown file longer than a stretch:
  ;; its text in another language is coloured to its end
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "# Notes~%~%```python~%~a```~%" (deep-functions-text 24 3000)) 'markdown)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001)
               (last (search "def f23" (tuatara.buffer:buffer-string buffer))))
           (true (> last (* 4 tuatara.syntax::*later-colours-stretch*)))
           (true (coloured-at-p (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'markdown))) last)
                 "the last function coloured"))
      (tuatara.buffer:kill-buffer buffer))))

(defun across-stretches-part (text)
  "A part of TEXT shorter than a stretch of four *LATER-COLOURS-STRETCH* that
crosses a multiple of it, ending just past a function's \"def\" that the
stretch of its start does not hold: the part and where that \"def\" is."
  (let ((piece (* 4 tuatara.syntax::*later-colours-stretch*))
        (unit tuatara.syntax::*later-colours-stretch*))
    (loop for at = (search "def" text :start2 piece) then (search "def" text :start2 (1+ at))
          while at
          do (let ((start (+ (- at piece) 60)))
               (when (<= (+ (* unit (floor start unit)) piece) at)
                 (return (values (cons start (+ at 50)) at)))))))

(define-test (syntax own-part-across-stretches-coloured)
  ;; a part of a file's own deep code shorter than a stretch but crossing the
  ;; end of the one its start lies in: it is coloured past that end too
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-functions-text 24 3000) 'python)
    (unwind-protect
         (multiple-value-bind (part at) (across-stretches-part (tuatara.buffer:buffer-string buffer))
           (true part)
           (let ((tuatara.syntax::*quick-matches-time* 0.001))
             (true (coloured-at-p (colours-until-final
                                   (lambda () (colours-as-the-editor buffer syntax 'python (list part))))
                                  at)
                   "the function past the stretch coloured")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax block-part-across-stretches-coloured)
  ;; the same for a Python block of a Markdown file
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "# Notes~%~%```python~%~a```~%" (deep-functions-text 24 3000)) 'markdown)
    (unwind-protect
         (multiple-value-bind (part at) (across-stretches-part (tuatara.buffer:buffer-string buffer))
           (true part)
           (let ((tuatara.syntax::*quick-matches-time* 0.001))
             (true (coloured-at-p (colours-until-final
                                   (lambda () (colours-as-the-editor buffer syntax 'markdown (list part))))
                                  at)
                   "the function past the stretch coloured")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax later-work-capped-newest-first)
  ;; work gathered for the background while other work runs: the newest few
  ;; are kept, the newest first
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*capped*") :text "x"))
         (kept (tuatara.syntax::make-injections-kept buffer))
         (rope (tuatara.buffer:buffer-text buffer)))
    (unwind-protect
         (progn
           (setf (tuatara.syntax::injections-kept-generation kept) 1)
           (dotimes (i 40)
             (tuatara.syntax::ask-later kept nil rope
                                        (list (tuatara.syntax::make-layer-work :key (list :own i))
                                              #'identity i (1+ i))))
           (let ((items (tuatara.syntax::injected-parse-items (tuatara.syntax::injections-kept-next kept))))
             (is = tuatara.syntax::*later-items-most* (length items))
             (is = 39 (third (first items)) "the newest first")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax stale-work-stops-between-stretches)
  ;; the text edited while stretches of its own colours are worked out in
  ;; one job: the job stops after the stretch under way
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (deep-rows-text 4 3000 (+ 1024 tuatara.syntax::*later-colours-stretch*)) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001)
               (parts (row-parts buffer))
               (old (tuatara.syntax::syntax-rope syntax)))
           (with-own-colours-held (nil)
             ;; the first stretch in a job of its own, the other three waiting for it
             (colours-as-the-editor buffer syntax 'python parts)
             (setf *own-colours-held* nil)
             (background-done buffer)
             (setf *own-colours-held* (list sb-thread:*current-thread*))
             ;; the rest started together, held at the first
             (let ((before (count old *own-colours-elsewhere*))
                   (deadline (tuatara.runtime:deadline-in 10)))
               (colours-as-the-editor buffer syntax 'python parts)
               (loop while (and (= before (count old *own-colours-elsewhere*))
                                (not (tuatara.runtime:deadline-passed-p deadline)))
                     do (sleep 0.01)))
             (let ((job (own-colours-job buffer))
                   (under-way (count old *own-colours-elsewhere*)))
               (true job "the colours worked out in the background")
               (true (>= (count-if #'rest (tuatara.syntax::injected-parse-items job)) 2) "stretches in the job")
               (tuatara.buffer:buffer-insert buffer 0 (format nil "# changed~%"))
               (parse-done syntax)
               (colours-as-the-editor buffer syntax 'python (list (first parts)))
               (setf *own-colours-held* nil)
               (background-done buffer)
               (is = under-way (count old *own-colours-elsewhere*) "stretches of the text as it was worked on"))))
      (background-done buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax locals-found-in-the-background)
  ;; where local names begin is asked once on the editor's thread for a part
  ;; whose matches miss its time; the work in the background finds it itself
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 3000) 'python)
    (let ((here sb-thread:*current-thread*) (asked 0))
      (sb-int:encapsulate 'tuatara.syntax::call-send 'ancestry
                          (lambda (function call &rest arguments)
                            (when (and (eq sb-thread:*current-thread* here)
                                       (= (sb-sys:sap-ref-32 (tuatara.syntax::call-out call) 8)
                                          tuatara.syntax::+op-ancestry+))
                              (incf asked))
                            (apply function call arguments)))
      (unwind-protect
           (let ((tuatara.syntax::*quick-matches-time* 0.001))
             (colours-as-the-editor buffer syntax 'python)
             (true (own-colours-job buffer) "the colours worked out in the background")
             (is = 1 asked "ancestry asked on the editor's thread")
             (background-done buffer))
        (sb-int:unencapsulate 'tuatara.syntax::call-send 'ancestry)
        (tuatara.buffer:kill-buffer buffer)))))

(defun slice-as-the-editor (buffer syntax start end)
  "The colours of BUFFER's text from octet START below END, its SYNTAX's, by
Python's rules, from a slice of it worked out as the editor's thread does;
true as a second value while work on them is under way in the background."
  (let* ((language (language-named 'python))
         (query (tuatara.defaults::language-compiled-query language :colouring))
         (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
    (values (tuatara.syntax::slice-highlights syntax query (tuatara.defaults::query-faces query :rich 3) start end
                                              (tuatara.defaults::language-highlighting
                                               language :rich 3
                                               (tuatara.defaults::language-compiled-query language :injection)
                                               nil))
            (let ((kept (tuatara.buffer:buffer-local buffer :injections-kept)))
              (and kept (tuatara.syntax::injections-kept-job kept) t)))))

(define-test (syntax slice-parts-asked-when-budget-spent)
  ;; slices of eight lines of deep code in one frame: once the first spends
  ;; the frame's own time, the others are asked for in the background too,
  ;; each slice parsed once, there, not left plain
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-rows-text 8 5000) 'python)
    (let ((grammar (tuatara.syntax:syntax-grammar syntax)) (here sb-thread:*current-thread*) (parsed-here 0))
      (sb-int:encapsulate 'tuatara.syntax::parse-ranges 'counted
                          (lambda (function parsed &rest arguments)
                            (when (and (eq parsed grammar) (eq sb-thread:*current-thread* here)) (incf parsed-here))
                            (apply function parsed arguments)))
      (unwind-protect
           (let ((tuatara.syntax::*quick-matches-time* 0.03)
                 (kept nil))
             (with-own-colours-held (nil)
               (tuatara.syntax:with-quick-budget
                 (dolist (part (row-parts buffer))
                   (slice-as-the-editor buffer syntax (car part) (cdr part))))
               (setf kept (tuatara.buffer:buffer-local buffer :injections-kept))
               (is = 8 (count-if (lambda (part)
                                   (tuatara.syntax::own-pending-p kept (tuatara.syntax::injections-kept-own-key kept)
                                                                  (car part) (cdr part)))
                                 (row-parts buffer))
                   "slices asked for in the background")
               (is = 1 parsed-here "slices parsed on the editor's thread"))
             (background-done buffer))
        (sb-int:unencapsulate 'tuatara.syntax::parse-ranges 'counted)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax scrolled-away-work-skipped)
  ;; rows scrolled out of view while the work on their own colours waits:
  ;; it is skipped, and the rows in view are worked on instead
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (deep-rows-text 8 3000 (+ 1024 tuatara.syntax::*later-colours-stretch*)) 'python)
    (unwind-protect
         (let* ((tuatara.syntax::*quick-matches-time* 0.001)
                (parts (row-parts buffer))
                (unit tuatara.syntax::*later-colours-stretch*)
                (away (loop for (start) in (subseq parts 1 4) collect (* unit (floor start unit)))))
           (with-own-colours-held (nil)
             ;; the first row worked on, held; the next three wait
             (colours-as-the-editor buffer syntax 'python (subseq parts 0 4))
             ;; scrolled to the last four, three frames
             (loop repeat 3 do (colours-as-the-editor buffer syntax 'python (subseq parts 4)))
             (setf *own-colours-held* nil)
             (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'python (subseq parts 4))))
             (is = 0 (count-if (lambda (start) (member start away)) *own-colours-starts*)
                 "rows scrolled away worked on")
             (true (>= (count-if-not (lambda (start) (member start away)) *own-colours-starts*) 4)
                   "rows in view worked on")))
      (background-done buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax frame-number-moves-with-frames)
  ;; colours asked outside a frame drawn, as describe-char asks them, take
  ;; the number of the latest frame: only drawing one gives a new number
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 30) 'python)
    (unwind-protect
         (let ((before (car tuatara.syntax::**own-frames**)))
           (slice-as-the-editor buffer syntax 0 40)
           (is = before (car tuatara.syntax::**own-frames**) "without a frame")
           (colours-as-the-editor buffer syntax 'python)
           (is = (1+ before) (car tuatara.syntax::**own-frames**) "with one"))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax own-colours-before-failures)
  ;; a failure counted for a short stretch does not hide colours kept for a
  ;; wider one holding the same part
  (let ((kept (tuatara.syntax::make-injections-kept nil))
        (colours (tuatara.syntax::make-kept-layer nil nil nil 1 nil nil nil (list (list 120 130 :keyword)))))
    (setf (tuatara.syntax::injections-kept-own kept)
          (list (list 100 200 1 0 0) (list 0 16384 colours 0 1)))
    (is eq colours (third (tuatara.syntax::own-entry kept 120 150 nil)))))

(defun host-showing (&rest ranges)
  "A host whose windows show the octets RANGES, a list of (START . END), of any buffer."
  (make-answering-host 'tuatara.syntax:host-shown-ranges (lambda (buffer) (declare (ignore buffer)) ranges)))

(define-test (syntax own-colours-shown-kept-past-the-most)
  ;; past the most colours kept, those of the last two frames drawn and those in a window stay, the rest go
  (let ((kept (tuatara.syntax::make-injections-kept nil))
        (tuatara.syntax::*own-colours-most* 2)
        (tuatara.runtime:*host* (host-showing '(250 . 260))))
    (flet ((keep (from frame)
             (let ((tuatara.syntax::*own-frame* (list nil frame)))
               (tuatara.syntax::keep-own kept from (+ from 100)
                                         (tuatara.syntax::make-kept-layer nil nil nil 1 nil nil nil
                                                                          (list (list from (1+ from) :keyword))))))
           (starts () (sort (mapcar #'first (tuatara.syntax::injections-kept-own kept)) #'<)))
      (loop for from in '(100 200 300 400) for frame from 1 do (keep from frame))
      (is equal '(200 300 400) (starts))
      (is = 3 (tuatara.syntax::injections-kept-own-size kept))
      (keep 500 10)
      (is equal '(200 500) (starts) "one shown and the latest"))))

(define-test (syntax own-colours-of-all-buffers-held-down)
  ;; past the most kept for all buffers together, the buffer drawn longest ago loses its own, one in a window never,
  ;; nor the one being worked on
  (let* ((tuatara.buffer:*buffers* '())
         (buffers (loop for name in '("own-a" "own-b" "own-c" "own-d") collect (tuatara.buffer:make-buffer name)))
         (tuatara.syntax::*own-colours-most-together* 3)
         (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-buffer-shown-p
                                                      (lambda (buffer) (eq buffer (first buffers))))))
    (flet ((keep (buffer frame)
             (let ((tuatara.syntax::*own-frame* (list nil frame)))
               (tuatara.syntax::keep-own (tuatara.syntax::buffer-injections buffer) 0 100
                                         (tuatara.syntax::make-kept-layer nil nil nil 1 nil nil nil
                                                                          (list (list 0 1 :keyword))))))
           (sizes () (loop for buffer in buffers
                           collect (tuatara.syntax::injections-kept-own-size
                                    (tuatara.syntax::buffer-injections buffer)))))
      (unwind-protect
           (progn
             (loop for buffer in buffers for frame in '(1 3 2 4) do (keep buffer frame))
             (is equal '(1 1 0 1) (sizes))
             (keep (third buffers) 5)
             (is equal '(1 0 1 1) (sizes)))
        (mapc #'tuatara.buffer:kill-buffer buffers)))))

(define-test (syntax placed-colours-shown-kept-past-the-most)
  ;; of the stretches of one text in another language, the latest few stay and those a window shows
  (let ((placed (make-hash-table :test 'equal))
        (tuatara.runtime:*host* (host-showing '(150 . 160))))
    (loop for from from 100 by 100 repeat (+ 3 tuatara.syntax::*placed-kept*)
          do (tuatara.syntax::keep-placed placed :key from (+ from 100) :colours nil))
    (is equal (append (loop for i from (+ 2 tuatara.syntax::*placed-kept*) downto 3 collect (* 100 (1+ i))) '(100))
        (mapcar #'first (gethash :key placed)))))

(define-test (syntax work-on-what-is-shown-still-wanted)
  ;; work asked for in a frame drawn long ago is done while a window shows its octets, and skipped when none does
  (let ((item (list (tuatara.syntax::make-layer-work :wanted (- (tuatara.syntax::current-own-frame) 5))
                    :colours 100 200)))
    (true (tuatara.syntax::item-wanted-p item '((190 . 300))))
    (false (tuatara.syntax::item-wanted-p item '((200 . 300))))
    (false (tuatara.syntax::item-wanted-p item '()))))

(define-test (syntax honest-row-among-hostile-coloured)
  ;; an honest row between rows of deep code, the frame's own time spent on
  ;; the first: it is coloured in the end, as they are
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (let ((deep (deep-rows-text 1 3000 (+ 1024 tuatara.syntax::*later-colours-stretch*))))
                          (with-output-to-string (s)
                            (write-string deep s)
                            (format s "def honest(x):~%    return x + 1~%")
                            (loop repeat 1700 do (format s "# padding~%"))
                            (write-string deep s)))
                        'python)
    (unwind-protect
         (let* ((tuatara.syntax::*quick-matches-time* 0.001)
                (text (tuatara.buffer:buffer-string buffer))
                (honest (search "def honest" text))
                (parts (list (cons 0 80) (cons honest (+ honest 40))
                             (let ((last (search "x = a" text :from-end t))) (cons last (+ last 80))))))
           (true (coloured-at-p (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'python parts)))
                                honest)
                 "the honest row coloured"))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax slice-deep-colours-from-the-background)
  ;; a slice of a file's own code nested deep, as a file too large to parse
  ;; whole is coloured, its matches missing the editor's short time: its
  ;; colours are worked out in the background from the slice parsed once
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 3000) 'python)
    (let ((grammar (tuatara.syntax:syntax-grammar syntax)) (parses 0))
      (sb-int:encapsulate 'tuatara.syntax::parse-ranges 'counted
                          (lambda (function parsed &rest arguments)
                            (when (eq parsed grammar) (incf parses))
                            (apply function parsed arguments)))
      (unwind-protect
           (let ((tuatara.syntax::*quick-matches-time* 0.001)
                 (end (tuatara.text:rope-octet-length (tuatara.buffer:buffer-text buffer))))
             (multiple-value-bind (colours jobs)
                 (colouring-jobs-counted
                  (lambda () (colours-until-final (lambda () (slice-as-the-editor buffer syntax 0 end)))))
               (is = 1 jobs "colouring jobs")
               (is = 1 parses "slices parsed")
               (true (coloured-at-p (list colours) (search "return y" (tuatara.buffer:buffer-string buffer)))
                     "the code coloured")))
        (sb-int:unencapsulate 'tuatara.syntax::parse-ranges 'counted)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax slice-hostile-colours-wait-short)
  ;; slices of eight lines of a file's own code, each a name 5,000 deep, in
  ;; one frame: the editor's thread asks for their matches once in all
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-rows-text 8 5000) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.03))
           (multiple-value-bind (colours requests waited)
               (matches-asked (lambda ()
                                (tuatara.syntax:with-quick-budget
                                  (dolist (part (row-parts buffer))
                                    (slice-as-the-editor buffer syntax (car part) (cdr part))))))
             (declare (ignore colours))
             (is = 1 requests "requests for matches")
             (true (< waited 1) "~,3f s waiting for matches" waited))
           (background-done buffer))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax own-colours-dropped-after-edit)
  ;; the text edited while its own colours are worked out in the background:
  ;; what that work found is not kept for the text as it is now, and the copy
  ;; of the tree it was given is let go
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 3000) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001))
           (with-own-colours-held (nil)
             (colours-as-the-editor buffer syntax 'python)
             (let ((job (own-colours-job buffer))
                   (kept (tuatara.buffer:buffer-local buffer :injections-kept)))
               (true job "the colours worked out in the background")
               (tuatara.buffer:buffer-insert buffer 0 (format nil "# changed~%"))
               (parse-done syntax)
               (setf *own-colours-held* nil)
               (let ((deadline (tuatara.runtime:deadline-in 30)))
                 (loop until (or (null job) (tuatara.syntax::injected-parse-finished job)
                                 (tuatara.runtime:deadline-passed-p deadline))
                       do (sleep 0.01)))
               (false (tuatara.syntax::take-in-injected-parse kept (tuatara.syntax:syntax-generation syntax))
                      "the work kept for the text changed")
               (false (tuatara.syntax::injections-kept-own kept) "colours kept")
               (true (every (lambda (item) (or (null (fifth item)) (tuatara.syntax::tree-released (fifth item))))
                            (tuatara.syntax::injected-parse-items job))
                     "copies of the tree let go"))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax own-colours-dropped-when-killed)
  ;; the buffer killed while its own colours are worked out in the
  ;; background: the work ends and nothing of it is kept or woken for
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (deep-python-text 3000) 'python)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001))
           (with-own-colours-held (buffer)
             (colours-as-the-editor buffer syntax 'python)
             (let ((job (own-colours-job buffer))
                   (kept (tuatara.buffer:buffer-local buffer :injections-kept)))
               (true job "the colours worked out in the background")
               (when job
                 (tuatara.buffer:kill-buffer buffer)
                 (let ((thread (tuatara.syntax::injected-parse-thread job)))
                   (true (tuatara.runtime:join-within thread) "the work ended"))
                 (false (tuatara.syntax::injections-kept-job kept) "work held")
                 (false (tuatara.buffer:buffer-local buffer :injections-kept) "kept for the buffer")
                 (false (tuatara.syntax::injections-kept-own kept) "colours kept")))))
      (when (tuatara.buffer:live-buffer-p buffer)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax trees-in-use-kept-while-colouring)
  ;; the trees of texts in other languages are not let go while the colours of
  ;; a text are worked out, however few are kept: Rust in a doc comment's code
  ;; block, parsed as the comment is coloured
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "/// Adds.~%///~%/// ```~%/// let total = add(1, 2);~%/// ```~%~
                                     fn add(a: u8, b: u8) -> u8 { a + b }~%")
                        'rust)
    (let ((inside 0) (freed-inside 0))
      (sb-int:encapsulate 'tuatara.syntax::layers-highlights 'inside
                          (lambda (function &rest arguments)
                            (incf inside)
                            (unwind-protect (apply function arguments) (decf inside))))
      (sb-int:encapsulate 'tuatara.syntax:free-tree 'counted
                          (lambda (function tree)
                            (when (plusp inside) (incf freed-inside))
                            (funcall function tree)))
      (unwind-protect
           (let ((tuatara.syntax:*syntax-wait* 30)
                 (tuatara.syntax::*injected-trees-kept* 0))
             (true (colours-as-the-editor buffer syntax 'rust))
             (is = 0 freed-inside "trees let go while in use"))
        (sb-int:unencapsulate 'tuatara.syntax::layers-highlights 'inside)
        (sb-int:unencapsulate 'tuatara.syntax:free-tree 'counted)
        (tuatara.buffer:kill-buffer buffer)))))

(defun colouring-jobs-counted (function)
  "Call FUNCTION, and count the work started in the background that works out
colours of texts in other languages: FUNCTION's value and the count."
  (let ((jobs 0))
    (sb-int:encapsulate 'tuatara.syntax::start-injected-parse 'counted
                        (lambda (start kept job)
                          (let ((colours (some #'rest (tuatara.syntax::injected-parse-items job)))
                                (started (funcall start kept job)))
                            (when (and started colours) (incf jobs))
                            started)))
    (unwind-protect (values (funcall function) jobs)
      (sb-int:unencapsulate 'tuatara.syntax::start-injected-parse 'counted))))

(define-test (syntax short-deep-block-coloured-once)
  ;; a Markdown file whose Python block, short and wholly in view, holds a
  ;; name 5,000 deep: its colours are worked out in the background once,
  ;; found again, and shown; the work is not asked again and again
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (with-output-to-string (s)
                          (format s "# Notes~%~%```python~%def f(x):~%    y = a")
                          (dotimes (i 5000) (write-string ".a" s))
                          (format s "~%    return y~%```~%~%The end.~%"))
                        'markdown)
    (unwind-protect
         (let ((tuatara.syntax::*quick-matches-time* 0.001))
           (multiple-value-bind (colours jobs)
               (colouring-jobs-counted
                (lambda ()
                  (let ((deadline (tuatara.runtime:deadline-in 30)))
                    (loop for (colours pending) = (multiple-value-list (colours-as-the-editor buffer syntax 'markdown))
                          while (and pending (not (tuatara.runtime:deadline-passed-p deadline)))
                          do (sleep 0.02)
                          finally (return colours)))))
             (is = 1 jobs "colouring jobs")
             ;; the deep line's colours, from the background
             (let ((line (search "y = a" (tuatara.buffer:buffer-string buffer))))
               (true (find-if (lambda (range) (<= line (first range) (+ line 10))) (first colours))
                     "the deep line coloured"))
             (multiple-value-bind (again pending) (colours-as-the-editor buffer syntax 'markdown)
               (declare (ignore again))
               (false pending "final"))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax colours-stretch-bounded)
  ;; the stretch of a text whose colours are worked out in the background is
  ;; at most four times *LATER-COLOURS-STRETCH* long, however long the part
  (let ((size tuatara.syntax::*later-colours-stretch*))
    (multiple-value-bind (from to) (tuatara.syntax::colours-stretch (list (cons 0 (* 100 size))) 100 (* 50 size))
      (is = 0 from)
      (is = (* 4 size) to))))

(define-test (syntax released-tree-never-copied)
  ;; a tree let go is not copied, its number perhaps another tree's by then;
  ;; work gathered on trees let go is let go with them
  (multiple-value-bind (tree rope parser) (parse-string "python" (format nil "x = 1~%"))
    (declare (ignore rope))
    (true tree)
    (tuatara.syntax:free-tree tree)
    (false (tuatara.syntax:copy-tree-pointer tree))
    (release-parse tree parser))
  (let ((kept (tuatara.syntax::make-injections-kept nil)))
    (setf (tuatara.syntax::injections-kept-next kept) (tuatara.syntax::make-injected-parse 0 nil nil nil))
    (tuatara.syntax::forget-injected-trees kept)
    (false (tuatara.syntax::injections-kept-next kept))))

(define-test (syntax indent-refused-without-an-answer)
  ;; the program parsing not answering at all: indenting is refused and
  ;; nothing changes, as when the matches are given up
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "def f(x):~%    if x:~%        return 1~%") 'python)
    (unwind-protect
         (let ((rope (tuatara.buffer:buffer-text buffer)))
           ;; the rules compiled while the program answers
           (true (tuatara.defaults::language-compiled-query (language-named 'python) :indent))
           (sb-int:encapsulate 'tuatara.syntax::take-call 'none (constantly nil))
           (unwind-protect
                (is eq :refused (handler-case (tuatara.defaults::tree-indent-lines
                                               rope syntax (language-named 'python) 0
                                               (tuatara.text:rope-octet-length rope))
                                  (tuatara.syntax:matches-given-up () :refused)))
             (sb-int:unencapsulate 'tuatara.syntax::take-call 'none)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax quick-time-held-for-a-frame)
  ;; sixty parts of one frame, each a row of a long line of a Python block in
  ;; a Markdown file, each line a name 2,000 deep: their matches on the
  ;; editor's thread share one short time, not one each, and the nodes
  ;; holding the block are asked for once, not for each part
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (with-output-to-string (s)
                          (format s "```python~%")
                          (dotimes (i 60)
                            (write-string "x = a" s)
                            (dotimes (j 2000) (write-string ".a" s))
                            (terpri s))
                          (format s "```~%"))
                        'markdown)
    (let* ((language (language-named 'markdown))
           (query (tuatara.defaults::language-compiled-query language :colouring))
           (text (tuatara.buffer:buffer-string buffer))
           (parts (loop for at = (1+ (position #\Newline text)) then (1+ (position #\Newline text :start at))
                        while (< at (- (length text) 4))
                        collect (cons at (+ at 80))))
           (here sb-thread:*current-thread*)
           (spent 0) (most 0))
      (true (= 60 (length parts)))
      (sb-int:encapsulate 'tuatara.syntax::call-send 'timed
                          (lambda (function call &rest arguments)
                            (let ((op (sb-sys:sap-ref-32 (tuatara.syntax::call-out call) 8))
                                  (began (monotonic-seconds)))
                              (multiple-value-prog1 (apply function call arguments)
                                (when (and (eq sb-thread:*current-thread* here)
                                           (member op (list tuatara.syntax::+op-matches+
                                                            tuatara.syntax::+op-parse-ranges+
                                                            tuatara.syntax::+op-children-many+)))
                                  (incf spent (- (monotonic-seconds) began)))))))
      (unwind-protect
           (multiple-value-bind (injections locals)
               (tuatara.defaults::language-highlighting language :rich 3
                                                        (tuatara.defaults::language-compiled-query language :injection)
                                                        (tuatara.defaults::language-compiled-query language :locals))
             (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p
                                                                (this-thread-only)))
                   (tuatara.syntax::*quick-matches-time* 0.03))
               ;; frames drawn while the blocks are parsed and coloured in the background
               (loop repeat 10
                     do (setf spent 0)
                        (tuatara.syntax:with-quick-budget
                          (tuatara.syntax:syntax-highlights syntax query (tuatara.defaults::query-faces query :rich 3)
                                                            parts injections locals))
                        (setf most (max most spent))
                        (sleep 0.05)))
             (true (< most 0.3) "~,3f s of matches in one frame" most))
        (sb-int:unencapsulate 'tuatara.syntax::call-send 'timed)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax no-thread-no-work-held)
  ;; work in the background for which no thread can be had: nothing is held
  ;; as under way, so that later work starts, and it is said in the debug log
  (let ((kept (tuatara.syntax::make-injections-kept (tuatara.buffer:make-buffer
                                                      (tuatara.buffer:unique-buffer-name "*no-thread*") :text "x")))
        (job (tuatara.syntax::make-injected-parse 0 nil (tuatara.text:make-rope "") nil))
        (said 0)
        (debug tuatara.runtime::*debug-on*))
    (setf (tuatara.syntax::injected-parse-items job)
          (list (list (tuatara.syntax::make-layer-work :key (list "python" '((0 . 0)))))))
    (setf tuatara.runtime::*debug-on* t)
    (sb-int:encapsulate 'tuatara.runtime::queue-debug-report 'counted
                        (lambda (function topic &rest arguments)
                          (declare (ignore function arguments))
                          (when (eq topic :job) (incf said))))
    (unwind-protect
         (with-functions-replaced ((tuatara.runtime:make-guarded-thread
                                    (lambda (&rest arguments)
                                      (declare (ignore arguments))
                                      (error "no thread to be had, made by the test"))))
           (false (tuatara.syntax::start-injected-parse kept job))
           (false (tuatara.syntax::injections-kept-job kept))
           (is = 1 said))
      (sb-int:unencapsulate 'tuatara.runtime::queue-debug-report 'counted)
      (setf tuatara.runtime::*debug-on* debug)
      (tuatara.buffer:kill-buffer (tuatara.syntax::injections-kept-buffer kept)))))

(define-test (syntax slice-texts-parsed-in-the-background)
  ;; the comments of a slice of a Lisp text, coloured on the editor's thread
  ;; as a text too large to parse whole is: read as text in another language,
  ;; they are parsed in the background, never on the editor's thread
  (multiple-value-bind (buffer syntax)
      (buffer-parsed-as (format nil "~{(defun f~d (x) x) ; note ~:*~d~%~}" (loop for i below 20 collect i)) 'lisp)
    (let* ((language (language-named 'lisp))
           (query (tuatara.defaults::language-compiled-query language :colouring))
           (grammar (tuatara.syntax:syntax-grammar syntax))
           (here sb-thread:*current-thread*)
           (here-parsed 0) (elsewhere-parsed 0))
      (sb-int:encapsulate 'tuatara.syntax::parse-texts 'counted
                          (lambda (function rope parses &rest more)
                            (when (some (lambda (parse)
                                          (and (null (tuatara.syntax::text-parse-tree parse))
                                               (not (eq grammar (tuatara.syntax::text-parse-grammar parse)))))
                                        parses)
                              (if (eq sb-thread:*current-thread* here) (incf here-parsed) (incf elsewhere-parsed)))
                            (apply function rope parses more)))
      (unwind-protect
           (multiple-value-bind (injections locals)
               (tuatara.defaults::language-highlighting language :rich 3
                                                        (tuatara.defaults::language-compiled-query language :injection)
                                                        (tuatara.defaults::language-compiled-query language :locals))
             (declare (ignore locals))
             (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p
                                                                (this-thread-only))))
               (loop repeat 20
                     do (tuatara.syntax::slice-highlights syntax query (tuatara.defaults::query-faces query :rich 3)
                                                          0 200 injections)
                        (sleep 0.05)))
             (is = 0 here-parsed "texts parsed on the editor's thread")
             (true (plusp elsewhere-parsed) "texts parsed in the background"))
        (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'counted)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (syntax inner-text-not-parsed-coloured-later)
  ;; Rust code in a doc comment's code block, its parse given up once (too
  ;; slow): the doc comment's colours are not kept without it, so that the
  ;; code is coloured at the next edit
  (let ((path (records-file (format nil "/// Adds.~%///~%/// ```~%/// let total = add(1, 2);~%/// ```~%fn add(a: u8, b: u8) -> u8 { a + b }~%")
                            :type "rs"))
        (buffer nil) (failing t))
    (sb-int:encapsulate 'tuatara.syntax::parse-texts 'slow
                        (lambda (function rope parses then &rest more)
                          ;; the parse of Rust inside the comment, given up the first time it is
                          ;; parsed, in the background or not
                          (if (and failing (some (lambda (parse)
                                                   (and (null (tuatara.syntax::text-parse-tree parse))
                                                        (string= "rust" (tuatara.syntax:grammar-name
                                                                         (tuatara.syntax::text-parse-grammar parse)))))
                                                 parses))
                              (progn (setf failing nil)
                                     (funcall then (mapcar (lambda (parse) (declare (ignore parse)) (list nil :slow)) parses)))
                              (apply function rope parses then more))))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-wait* 30) (tuatara.defaults::*rules-wait* 30)
                (f (run-keys (list (lambda ()
                                     (setf buffer (tuatara.command:current-buffer))
                                     (loop repeat 600
                                           for language = (tuatara.buffer:buffer-local buffer :syntax-pending)
                                           until (or (null language) (tuatara.syntax:buffer-syntax buffer))
                                           do (tuatara.defaults::start-parsing buffer language) (sleep 0.05))
                                     (parse-done (tuatara.syntax:buffer-syntax buffer)))
                                   :tick "M->" "i x DEL C-g" :tick)
                             :file path :width 100 :height 10)))
           ;; the code's own colours on its row of the last frame
           (let* ((row (loop for r below 8
                             when (search "let total" (tuatara.frontend.fake:fake-screen-line f r)) return r))
                  (spans (and row (aref (car (first (tuatara.frontend.fake:fake-face-history f))) row))))
             (true row)
             (true (find-if (lambda (span) (let ((face (third span)))
                                             (member :keyword (if (listp face) face (list face)))))
                            spans)
                   "~s" spans)))
      (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'slow)
      (kill-records buffer path))))

(define-test (syntax edits-refused-parse-afresh)
  ;; a helper that refuses to be told of an edit (one older than the editor)
  ;; leaves no tree at the old places: the text is parsed afresh
  (let* ((text (with-output-to-string (s) (dotimes (i 40) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-refused*" :text text))
         (refusing nil) (left nil))
    (sb-int:encapsulate 'tuatara.syntax::call-send 'refusing
                        (lambda (function call &rest arguments)
                          (if (and refusing (= (sb-sys:sap-ref-32 (tuatara.syntax::call-out call) 8)
                                               tuatara.syntax::+op-edits+))
                              (setf (tuatara.syntax::call-status call) 1)
                              (apply function call arguments))))
    (unwind-protect
         (let ((syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "rust"))))
           (parse-done syntax)
           (setf refusing t)
           (tuatara.buffer:buffer-insert buffer 0 "fn first() {}")
           (setf left (tuatara.syntax:syntax-tree syntax) refusing nil)
           (false left "the tree of the text before the edit is kept")
           (parse-done syntax)
           (true (tuatara.syntax:syntax-tree syntax))
           (false (tree-holds-error-p (tuatara.syntax:syntax-tree syntax))))
      (sb-int:unencapsulate 'tuatara.syntax::call-send 'refusing)
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax kept-layers-held-to-column-and-depth)
  ;; the colours of a text in another language are given again only for the
  ;; same octets starting at the same column of a line (a grammar may read
  ;; columns: a heredoc's end) and as deep in texts in other languages
  (let* ((rope (tuatara.text:string->rope (format nil "x = 1~%    x = 1~%x = 1~%")))
         (first-line (list (cons 0 5))) (indented (list (cons 10 15))) (third-line (list (cons 16 21)))
         (tuatara.syntax::*injected-colours* (make-hash-table)))
    (tuatara.syntax::keep-layer "python" :query :faces 1 rope first-line 0 22 '((0 1 :variable)))
    (true (tuatara.syntax::kept-layer "python" :query :faces 1 rope third-line 0 22))
    (false (tuatara.syntax::kept-layer "python" :query :faces 1 rope indented 0 22))
    (false (tuatara.syntax::kept-layer "python" :query :faces 2 rope third-line 0 22))))

(define-test (syntax edits-logged-in-their-room)
  ;; the latest edits are kept, for colours to move with the text, in room of
  ;; their own: logging one makes no garbage, and only the latest are given
  (let* ((buffer (tuatara.buffer:make-buffer "*syntax-log*" :text "fn f() {}"))
         (syntax (tuatara.syntax::%make-syntax buffer (tuatara.syntax:find-grammar "rust") nil))
         (batch :batch))
    (dotimes (i 20)
      (incf (tuatara.syntax:syntax-generation syntax))
      (tuatara.syntax::log-edit syntax batch))
    (is = 0 (nth-value 2 (tuatara.bench::measuring
                           (dotimes (i 100)
                             (incf (tuatara.syntax:syntax-generation syntax))
                             (tuatara.syntax::log-edit syntax batch)))))
    (let ((now (tuatara.syntax:syntax-generation syntax)))
      (is = 3 (length (tuatara.syntax::edits-since syntax (- now 3))))
      (false (tuatara.syntax::edits-since syntax (- now (1+ tuatara.syntax::*edits-logged*)))))
    (tuatara.buffer:kill-buffer buffer)))

(define-test (syntax tree-copy-let-go-when-the-parse-is-not-asked)
  ;; the copy of a tree made for a parse along with an edit is let go when
  ;; asking for the parse fails before the parse has it
  (let* ((text (with-output-to-string (s) (dotimes (i 20) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-copy*" :text text))
         (made nil) (let-go '()))
    (unwind-protect
         (let ((syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "rust"))))
           (parse-done syntax)
           (sb-int:encapsulate 'tuatara.syntax:edit-tree 'watching
                               (lambda (function &rest arguments)
                                 (multiple-value-bind (copy told) (apply function arguments)
                                   (setf made copy)
                                   (values copy told))))
           (sb-int:encapsulate 'tuatara.syntax:free-tree 'watching
                               (lambda (function tree) (push tree let-go) (funcall function tree)))
           (sb-int:encapsulate 'tuatara.syntax::parse-time-limit 'failing
                               (lambda (function &rest arguments)
                                 (declare (ignore function arguments))
                                 (error "Asking for the parse failed.")))
           (unwind-protect
                (handler-case (tuatara.buffer:buffer-insert buffer 0 " ") (simple-error () nil))
             (sb-int:unencapsulate 'tuatara.syntax::parse-time-limit 'failing)
             (sb-int:unencapsulate 'tuatara.syntax:free-tree 'watching)
             (sb-int:unencapsulate 'tuatara.syntax:edit-tree 'watching))
           (true made)
           (true (member made let-go)))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax tree-copy-let-go-once)
  ;; the copy of a tree made with an edit, let go and then stopped there (an
  ;; error, or C-g), is let go once: its number, perhaps given to another tree
  ;; since, is not let go again
  (let* ((text (with-output-to-string (s) (dotimes (i 20) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-once*" :text text))
         (made nil) (stopping t) (requests '()))
    (unwind-protect
         (let ((syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "rust"))))
           (parse-done syntax)
           (sb-int:encapsulate 'tuatara.syntax:edit-tree 'watching
                               (lambda (function &rest arguments)
                                 (multiple-value-bind (copy told) (apply function arguments)
                                   (setf made copy)
                                   (values copy told))))
           ;; stopped just after the copy is let go
           (sb-int:encapsulate 'tuatara.syntax:free-tree 'stopping
                               (lambda (function tree)
                                 (funcall function tree)
                                 (when (and stopping (eq tree made))
                                   (setf stopping nil)
                                   (error "Stopped."))))
           (sb-int:encapsulate 'tuatara.syntax::call-send 'counting
                               (lambda (function call &rest arguments)
                                 (when (= (sb-sys:sap-ref-32 (tuatara.syntax::call-out call) 8)
                                          tuatara.syntax::+op-tree-delete+)
                                   (push (sb-sys:sap-ref-32 (tuatara.syntax::call-out call) 12) requests))
                                 (apply function call arguments)))
           (unwind-protect
                ;; too large to parse now: the copy is let go at once
                (let ((tuatara.syntax:*syntax-size-limit* 10))
                  (handler-case (tuatara.buffer:buffer-insert buffer 0 " ") (simple-error () nil)))
             (sb-int:unencapsulate 'tuatara.syntax::call-send 'counting)
             (sb-int:unencapsulate 'tuatara.syntax:free-tree 'stopping)
             (sb-int:unencapsulate 'tuatara.syntax:edit-tree 'watching))
           (true made)
           (is = 1 (count (tuatara.syntax::tree-number made) requests) "requests to let go of ~s" requests))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax colours-kept-for-several-ranges)
  ;; two parts of a buffer shown at once keep their colours, each worked out once
  (let* ((text (with-output-to-string (s) (dotimes (i 40) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-kept*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0)))
    (unwind-protect
         (let* ((syntax (tuatara.syntax:attach-syntax buffer grammar))
                (tuatara.syntax:*syntax-wait* 30)
                (top (first (tuatara.syntax:syntax-highlights syntax query faces (list (cons 0 100)))))
                (bottom (first (tuatara.syntax:syntax-highlights syntax query faces (list (cons 300 400))))))
           (true top)
           (true bottom)
           (is eq top (first (tuatara.syntax:syntax-highlights syntax query faces (list (cons 0 100)))))
           (is eq bottom (first (tuatara.syntax:syntax-highlights syntax query faces (list (cons 300 400))))))
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax colours-of-parts-not-joined)
  ;; the colours of two parts shown at once, and of two ways of colouring, are given as their
  ;; own lists, so drawing a frame copies none of them: no more garbage for more colours
  (let* ((text (with-output-to-string (s) (dotimes (i 300) (format s "fn f~d() {}~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-unjoined*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0)))
    (flet ((consed (function)
             (funcall function)
             (loop repeat 3
                   minimize (let ((before (bytes-consed)))
                              (funcall function)
                              (- (bytes-consed) before)))))
      (unwind-protect
           (let ((syntax (tuatara.syntax:attach-syntax buffer grammar))
                 (tuatara.syntax:*syntax-wait* 30))
             (flet ((parts-consed (lines)
                      (let ((parts (list (cons 0 (search (format nil "fn f~d(" lines) text))
                                         (cons (search "fn f290(" text) (search "fn f292(" text)))))
                        (is = 2 (length (tuatara.syntax:syntax-highlights syntax query faces parts)))
                        (consed (lambda () (tuatara.syntax:syntax-highlights syntax query faces parts))))))
               (let ((few (parts-consed 10)) (many (parts-consed 200)))
                 (true (< (- many few) 512) "~d octets for 10 lines, ~d for 200" few many))))
        (tuatara.syntax:detach-syntax buffer)
        (tuatara.buffer:kill-buffer buffer))
      (flet ((syntax-consed (n)
               (let* ((ranges (loop for i below n collect (list i (1+ i) :keyword)))
                      (tuatara.command:*syntax-highlight-functions*
                        (list (lambda (editor window rows) (declare (ignore editor window rows)) (list ranges))
                              (lambda (editor window rows) (declare (ignore editor window rows)) (list ranges)))))
                 (is = 2 (length (tuatara.command:window-syntax nil nil #())))
                 (consed (lambda () (tuatara.command:window-syntax nil nil #()))))))
        (let ((few (syntax-consed 10)) (many (syntax-consed 1000)))
          (true (< (- many few) 512) "~d octets for 10 ranges, ~d for 1,000" few many))))))

(define-test (syntax slow-lines-of-a-large-text-parsed-once)
  ;; a text too large to parse whole whose lines parse too slowly is not parsed again on every scroll
  (let* ((text (with-output-to-string (s) (dotimes (i 400) (format s "fn f~d(p: u8) -> u8 { g(p) }~%" i))))
         (buffer (tuatara.buffer:make-buffer "*syntax-slow-slice*" :text text))
         (grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar (tuatara.defaults::language-rules (language-named 'rust))))
         (faces (tuatara.defaults::query-faces query :rich 0))
         (parses 0))
    (sb-int:encapsulate 'tuatara.syntax::parse-ranges 'counting
                        (lambda (function &rest arguments) (incf parses) (apply function arguments)))
    (unwind-protect
         (let* ((tuatara.syntax:*syntax-size-limit* 1000)
                (tuatara.syntax::*injection-time-limit* 1d-9)
                (syntax (tuatara.syntax:attach-syntax buffer grammar)))
           (true (tuatara.syntax:syntax-too-big syntax))
           (false (tuatara.syntax:syntax-highlights syntax query faces (list (cons 0 100))))
           (is eq :slow (tuatara.syntax:syntax-broken syntax))
           (false (tuatara.syntax:syntax-highlights syntax query faces (list (cons 3000 3100))))
           (is = 1 parses))
      (sb-int:unencapsulate 'tuatara.syntax::parse-ranges 'counting)
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax defaults-name-only-exported-syntax)
  ;; the limits, child ranges, group counts and bracket reach the defaults use are
  ;; exported, and no file of the defaults reaches into tuatara.syntax with two colons
  (dolist (name '("PATTERN-GROUP-COUNT" "+BRACKET-REACH+" "NODE-CHILD-RANGES" "PARSE-MEMORY-LIMIT" "PARSE-TIME-LIMIT"))
    (is eq :external (nth-value 1 (find-symbol name :tuatara.syntax)) name))
  (true (< 100 (length (source-files "lisp"))))
  (dolist (file (source-files "lisp"))
    (false (search "tuatara.syntax::" (uiop:read-file-string file)) "~a" (enough-namestring file))))

(define-test (syntax no-sandbox-said-as-it-is)
  ;; the message without a sandbox says that text is not parsed, in words that
  ;; read right for both kinds of text
  (flet ((said (trusted)
           (let ((tuatara.command::*messages-gathered* (list '())))
             (tuatara.defaults::report-no-sandbox-for-grammars trusted))))
    (true (search "Files outside the projects you trust are not coloured or parsed" (said nil)))
    (true (search "No text is coloured or parsed" (said t)))))

(define-test (syntax deeply-nested-text-parsed)
  ;; text nested hundreds of levels deep, a string open across lines in it:
  ;; the scanner keeps the indents it saves within the room the parser gives
  ;; it, and Svelte's scanner follows template strings nested thousands deep
  ;; without a call within a call for each; the text is parsed, not the
  ;; program parsing it ended
  (flet ((deep-yaml (n)
           (with-output-to-string (o)
             (dotimes (i n) (format o "~va:~%" i ""))
             (format o "~vax: 1~%" n "")))
         (deep-python (n)
           (with-output-to-string (o)
             (dotimes (i n) (format o "~vaif x:~%" i ""))
             (format o "~vax = f\"\"\"a~%b~%\"\"\"~%" n ""))))
    (loop for (grammar text) in (list (list "yaml" (deep-yaml 300)) (list "python" (deep-python 600))
                                      (list "mojo" (deep-python 600))
                                      ;; Typst's list items, each inside the one before
                                      (list "typst" (with-output-to-string (o)
                                                      (dotimes (i 400) (format o "~va- item~%" (* 2 i) ""))))
                                      ;; Svelte's template strings, each in a ${...} of the one before
                                      (list "svelte" (with-output-to-string (o)
                                                       (write-string "{" o)
                                                       (dotimes (i 300000) (write-string "`${" o))
                                                       (write-string "x" o)
                                                       (dotimes (i 300000) (write-string "}`" o))
                                                       (format o "}~%"))))
          do (let* ((parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar grammar)
                                                        (tuatara.syntax:kept-helper :shared))))
               (multiple-value-bind (tree why) (tuatara.syntax:parse-rope parser (tuatara.text:string->rope text))
                 (true tree "~a nested deeply is parsed (~s)" grammar why)
                 (when tree (tuatara.syntax:free-tree tree)))
               (ignore-errors (tuatara.syntax:delete-parser parser))))))

(define-test (syntax brace-left-open-parsed-at-once)
  ;; a brace left open in a long run of text: while Svelte's parser recovers
  ;; from the error, its scanner does not read the rest of the text again
  ;; from each place, so the parse takes a moment, not minutes
  (let* ((run (make-string 100000 :initial-element #\M))
         (parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar "svelte")
                                             (tuatara.syntax:kept-helper :shared))))
    (multiple-value-bind (tree why)
        (tuatara.syntax:parse-rope parser (tuatara.text:string->rope (concatenate 'string run "{" run)) :limit 2)
      (true tree "parsed within two seconds (~s)" why)
      (when tree (tuatara.syntax:free-tree tree)))
    (ignore-errors (tuatara.syntax:delete-parser parser))))

(define-test (syntax rules-not-answered-asked-again)
  ;; rules the program compiling them did not answer for (a busy moment) are
  ;; not taken for failed: asked for again after a wait, they compile
  (let* ((language (tuatara.defaults::find-language 'toml))
         (kept (tuatara.defaults::language-query language))
         (tuatara.defaults::*rules-unanswered-wait* 0.2))
    (tuatara.syntax:kept-helper :rules)
    (setf (tuatara.defaults::language-query language) nil)
    (remhash language tuatara.defaults::*rules-unanswered*)
    (unwind-protect
         (progn
           (sb-int:encapsulate 'tuatara.syntax::send-query 'dead
                               (lambda (function call &rest arguments)
                                 (declare (ignore function arguments))
                                 (setf (tuatara.syntax::call-status call) :dead)))
           (unwind-protect
                (false (tuatara.defaults::language-compiled-query language :colouring))
             (sb-int:unencapsulate 'tuatara.syntax::send-query 'dead))
           (false (tuatara.defaults::language-query language) "not kept as failed")
           (false (tuatara.defaults::language-compiled-query language :colouring) "not asked again at once")
           (sleep 0.3)
           (true (tuatara.syntax:query-p (tuatara.defaults::language-compiled-query language :colouring))
                 "compiled when asked again"))
      (remhash language tuatara.defaults::*rules-unanswered*)
      (unless (tuatara.syntax:query-p (tuatara.defaults::language-query language))
        (setf (tuatara.defaults::language-query language) kept)))))

(define-test (syntax large-rules-given-time)
  ;; compiling rules waits longer than other calls, the longer the rules, and
  ;; lateness there is slowness, not a hang
  (let ((asked '())
        (grammar (tuatara.syntax:find-grammar "toml"))
        (source (tuatara.defaults::language-rules (tuatara.defaults::find-language 'toml))))
    (sb-int:encapsulate 'tuatara.syntax::call-send 'seen
                        (lambda (function call &rest keys)
                          (push keys asked)
                          (apply function call keys)))
    (unwind-protect (tuatara.syntax:compile-query grammar source)
      (sb-int:unencapsulate 'tuatara.syntax::call-send 'seen))
    (let ((keys (first asked)))
      (is eq :slow (getf keys :late))
      (true (and (getf keys :seconds) (> (getf keys :seconds) tuatara.syntax:*syntax-helper-wait*))))))

(define-test (syntax slow-rules-never-hold-the-editor)
  ;; a key needing rules not compiled yet (RET indenting) waits no longer
  ;; than *rules-editor-wait*, however slow the compiling, and the rules
  ;; are kept once compiled in the background
  (let* ((language (tuatara.defaults::find-language 'rust))
         (kept (tuatara.defaults::language-indent-query language))
         (tuatara.defaults::*rules-editor-wait* 0.2))
    (tuatara.syntax:kept-helper :rules)
    (setf (tuatara.defaults::language-indent-query language) nil)
    (sb-int:encapsulate 'tuatara.syntax:compile-query 'slow
                        (lambda (function grammar source &rest more)
                          (when (equal (first more) "indentation") (sleep 3))
                          (apply function grammar source more)))
    (unwind-protect
         (let ((began (get-internal-real-time)))
           (with-file-session ((f editor) "C-e i RET" (format nil "fn f() {~%}~%") "rs")
             ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
             (true (< (tuatara.runtime:seconds-since began) 2.5) "~,2f s" (tuatara.runtime:seconds-since began)))
           (true (loop repeat 100 thereis (tuatara.syntax:query-p (tuatara.defaults::language-indent-query language))
                       do (sleep 0.1))
                 "kept once compiled"))
      (sb-int:unencapsulate 'tuatara.syntax:compile-query 'slow)
      (unless (tuatara.syntax:query-p (tuatara.defaults::language-indent-query language))
        (setf (tuatara.defaults::language-indent-query language) kept)))))

(define-test (syntax rules-unanswered-given-up-at-last)
  ;; rules the program compiling them never answers for are given up on
  ;; after *rules-unanswered-most* times, as each time it is ended
  (let* ((language (tuatara.defaults::find-language 'toml))
         (kept (tuatara.defaults::language-query language))
         (tuatara.defaults::*rules-unanswered-wait* 0.01)
         (tuatara.defaults::*rules-unanswered-most* 2)
         (tuatara.defaults::*rules-quiet* t))
    (tuatara.syntax:kept-helper :rules)
    (setf (tuatara.defaults::language-query language) nil)
    (remhash language tuatara.defaults::*rules-unanswered*)
    (sb-int:encapsulate 'tuatara.syntax::send-query 'dead
                        (lambda (function call &rest arguments)
                          (declare (ignore function arguments))
                          (setf (tuatara.syntax::call-status call) :dead)))
    (unwind-protect
         (progn
           (tuatara.defaults::language-compiled-query language :colouring)
           (false (tuatara.defaults::language-query language) "asked again after the first")
           (sleep 0.05)
           (tuatara.defaults::language-compiled-query language :colouring)
           (is eq :failed (tuatara.defaults::language-query language) "given up on after the second"))
      (sb-int:unencapsulate 'tuatara.syntax::send-query 'dead)
      (remhash language tuatara.defaults::*rules-unanswered*)
      (setf (tuatara.defaults::language-query language) kept))))

(define-test (syntax helper-run-where-its-directory-is-shown)
  ;; the program that parses, found in a directory written through a link, is run, shut in, at a
  ;; path within the place that directory is shown: through a link in /tmp, which the sandbox has
  ;; as its own, the path as written; through one elsewhere, the place the link leads to
  (with-test-directory (directory)
    (let* ((real (ensure-directories-exist (merge-pathnames "grammars/" directory)))
           (elsewhere (uiop:native-namestring (merge-pathnames "linked" directory)))
           (in-tmp (format nil "/tmp/tuatara-test-~d-~36r" (sb-posix:getpid) (random (expt 36 8)))))
      (alexandria:write-string-into-file "" (merge-pathnames "tuatara-syntax-helper" real))
      (tuatara.io:make-symbolic-link (string-right-trim "/" (uiop:native-namestring real)) elsewhere)
      (tuatara.io:make-symbolic-link (string-right-trim "/" (uiop:native-namestring real)) in-tmp)
      (unwind-protect
           (dolist (link (list in-tmp elsewhere))
             (let* ((program (tuatara.syntax:syntax-helper-program
                              (list (uiop:ensure-directory-pathname link))))
                    (run (tuatara.syntax::shut-in-helper-program program (list (uiop:ensure-directory-pathname link))))
                    (arguments (tuatara.io::sandbox-arguments run '() nil nil :directories (list link)))
                    (shown (tuatara.io:real-place link)))
               (true (member shown arguments :test #'string=) "~a shown" shown)
               (true (uiop:string-prefix-p (concatenate 'string shown "/") run) "~a run within ~a" run shown)))
        (tuatara.io:remove-file in-tmp)))))

(define-test (syntax helper-given-where-it-was-checked)
  ;; the program that parses, a link in its directory to a file elsewhere, is given as the file the link led to
  ;; when it was checked, so that a link put in its place afterwards is not followed
  (with-test-directory (directory)
    (let* ((grammars (ensure-directories-exist (merge-pathnames "grammars/" directory)))
           (elsewhere (ensure-directories-exist (merge-pathnames "elsewhere/" directory)))
           (real (uiop:native-namestring (merge-pathnames "tuatara-syntax-helper" elsewhere))))
      (alexandria:write-string-into-file "" real)
      (tuatara.io:make-symbolic-link real
                                     (uiop:native-namestring (merge-pathnames "tuatara-syntax-helper" grammars)))
      (let ((program (tuatara.syntax:syntax-helper-program (list grammars))))
        (is string= (tuatara.io:real-path real) (uiop:native-namestring program))
        ;; shut in, it is run where it really is, its directory not among those shown
        (is string= (tuatara.io:real-place real) (tuatara.syntax::shut-in-helper-program program (list grammars)))))))

(define-test (syntax names-hashed-without-garbage)
  ;; a name's hash is the low bits of the rope's hash of its octets, and taking it makes no garbage
  (let* ((rope (tuatara.text:rope-insert (tuatara.text:string->rope (make-string 2000 :initial-element #\a)) 700 "name"))
         (count 10000)
         (sum 0))
    (declare (type fixnum sum))
    (is = (ldb (byte 62 0) (tuatara.text:rope-hash rope 690 710)) (tuatara.syntax::name-hash rope 690 710))
    (let ((before (bytes-consed)))
      (dotimes (i count)
        (setf sum (logxor sum (ldb (byte 62 0) (tuatara.text:rope-hash rope 690 (+ 700 (mod i 300)))))))
      (let ((made (- (bytes-consed) before)))
        (true (< made 4096) "~d octets made for ~d hashes" made count)))))

(define-test (syntax text-in-another-language-parsed-in-the-background)
  ;; a code block whose parse is slow never holds up the rows being coloured on the editor's thread: they
  ;; are shown at once without its colours, and with them once it is parsed
  (let* ((text (format nil "# Title~%~%```python~%def f(x):~%    return x~%```~%"))
         (buffer (tuatara.buffer:make-buffer "*syntax-later*" :text text))
         (markdown (tuatara.defaults::find-language 'markdown))
         (python (tuatara.syntax:find-grammar "python"))
         (first nil) (second nil) (seconds nil))
    (sb-int:encapsulate 'tuatara.syntax::parse-texts 'slow
                        (lambda (function rope parses &rest more)
                          (when (some (lambda (parse) (eq (tuatara.syntax::text-parse-grammar parse) python))
                                      parses)
                            (sleep 1))
                          (apply function rope parses more)))
    (unwind-protect
         (let ((syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "markdown"))))
           (parse-done syntax)
           ;; the rules compiled first, so that only the parse is waited on
           (dolist (name '(markdown markdown-inline python))
             (tuatara.defaults::rules-at-hand (tuatara.defaults::find-language name) :wait 30))
           (let* ((query (tuatara.defaults::language-compiled-query markdown :colouring))
                  (faces (tuatara.defaults::query-faces query :rich 3))
                  (keyword (search "def" text)))
             (flet ((colours ()
                      (let ((injections (let ((tuatara.defaults::*rules-wait* 30))
                                          (list (tuatara.defaults::language-compiled-query markdown :injection)
                                                (tuatara.defaults::injection-resolver :rich 3)))))
                        (loop for part in (tuatara.syntax:syntax-highlights syntax query faces
                                                                            (list (cons 0 (length text))) injections)
                              append (copy-tree part))))
                    (keyword-p (ranges)
                      (find-if (lambda (r) (and (= (first r) keyword) (eq (third r) :keyword))) ranges)))
               (run-keys (list (lambda ()
                                 (let ((tuatara.syntax:*syntax-wait* 0.02)
                                       (start (monotonic-seconds)))
                                   (setf first (keyword-p (colours))
                                         seconds (- (monotonic-seconds) start))
                                   (sleep 2)
                                   (setf second (keyword-p (colours)))))))
               (false first "coloured before it was parsed")
               (true (< seconds 1/2) "the rows waited ~,2f s" seconds)
               (true second "not coloured once parsed"))))
      (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'slow)
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax grammar-directory-with-wild-characters)
  ;; a grammar directory whose name holds [ and * is taken as it is written
  (with-test-directory (directory)
    (let ((grammars (tuatara.io:path-join directory "g[1]*/")))
      (sb-posix:mkdir grammars #o700)
      (with-open-file (out (uiop:parse-native-namestring (tuatara.io:path-join grammars "made-up.so"))
                           :direction :output)
        (write-string "not a grammar" out))
      (let ((tuatara.syntax:*grammar-directories* (list grammars)))
        (true (tuatara.syntax::own-grammar-p "made-up"))
        (false (tuatara.syntax::own-grammar-p "other"))))))

(define-test (syntax later-colours-take-in-only-a-function)
  ;; a colour work's second value is taken in only when it is a function to call on the editor's thread
  (let ((layer (tuatara.syntax::make-layer-work :name "python" :ranges (list (cons 0 3)) :key (list "python" 0)))
        (rope (tuatara.text:make-rope "abc")))
    (flet ((then-of (second)
             (nth-value 1 (tuatara.syntax::later-colours
                           rope (list layer (lambda (rope start end tree)
                                              (declare (ignore rope start end tree))
                                              (values '() second))
                                      0 3 nil)))))
      (false (then-of 42))
      (false (then-of nil))
      (true (functionp (then-of (lambda () nil)))))))

(define-test (syntax injected-text-cut-at-the-first-lines-start)
  ;; a text cut near its beginning is cut at the start of its first line, as of any other
  (let ((one (tuatara.text:make-rope (make-string 20000 :initial-element #\a)))
        (two (tuatara.text:make-rope (format nil "x~%~a" (make-string 20000 :initial-element #\a)))))
    (is = 0 (tuatara.syntax::injection-cut one 100))
    (is = 0 (tuatara.syntax::injection-cut one 4096))
    (is = 5000 (tuatara.syntax::injection-cut one 5000))
    (is = 2 (tuatara.syntax::injection-cut two 102))))

(define-test (syntax combined-texts-gathered-in-step-with-them)
  ;; the matches of a rule that combines its texts are one text, in order, its garbage growing with how many
  (flet ((gathered (n)
           (let ((texts (make-array (* 7 n) :element-type 'fixnum)))
             (dotimes (i n)
               (setf (aref texts (+ 2 (* 7 i))) (* 40 i) (aref texts (+ 3 (* 7 i))) (+ 20 (* 40 i))))
             (let ((found (tuatara.syntax::make-injection-texts nil (vector '(:injection.combined nil))
                                                                (loop repeat n collect (cons "html" 1)) texts n 0)))
               (measuring (tuatara.syntax::injection-texts-layers found nil nil 0))))))
    (is equal (list (list "html" (loop for i below 50 collect (cons (* 40 i) (+ 20 (* 40 i)))))) (gathered 50))
    (gathered 1000)
    (let ((few (nth-value 2 (gathered 1000))) (many (nth-value 2 (gathered 8000))))
      (true (< many (* 12 few)) "~:d octets of garbage for 8000 matches, ~:d for 1000" many few))))

(defun words-and-html (count)
  "Markdown of COUNT paragraphs, each followed by a block of HTML."
  (format nil "~{Words <b>~d</b> here.~%~%<div class=\"a~:*~d\">~%<i>x</i>~%</div>~%~%~}"
          (loop for i below count collect i)))

(defun typing-paused (buffer syntax)
  "Have the colours of BUFFER, SYNTAX its syntax, worked out as when typing has paused."
  (setf (tuatara.syntax::syntax-edited syntax) nil)
  (tuatara.syntax:settle-injections buffer))

(define-test (syntax typing-beside-combined-text-reads-none-of-it)
  ;; words typed in a Markdown text full of HTML: the HTML in sight keeps its colours, moved, and is parsed no more
  ;; at each key; a key in a block of it has what is in sight read, not the 16 KB around; and once typing pauses the
  ;; colours are those of a buffer made with the text as it is
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (words-and-html 1000) 'markdown)
    (let* ((tuatara.syntax:*syntax-wait* 30) (tuatara.syntax::*syntax-slice-pause* 3600)
           (tuatara.syntax::*quick-matches-time* 30)
           (html (tuatara.syntax:find-grammar "html"))
           (from (search "Words <b>500<" (tuatara.buffer:buffer-string buffer))) (read '()))
      (labels ((shown ()
                 (colours-until-final (lambda ()
                                        (colours-as-the-editor buffer syntax 'markdown
                                                               (list (cons from (+ from 2000)))))))
               (coloured (needle face)
                 ;; the first NEEDLE from the part's start on has FACE
                 (let ((at (search needle (tuatara.buffer:buffer-string buffer) :start2 from)))
                   (loop for ranges in (shown)
                         thereis (find-if (lambda (range)
                                            (and (= at (first range)) (= (+ at (length needle)) (second range))
                                                 (eq face (third range))))
                                          ranges))))
               (typed (at text)
                 (setf read '())
                 (loop for char across text for i from at
                       do (tuatara.buffer:buffer-insert buffer i (string char) :group t)
                          (parse-done syntax)
                          (shown))))
        (sb-int:encapsulate 'tuatara.syntax::parse-texts 'counted
                            (lambda (function rope parses &rest more)
                              (dolist (parse parses)
                                (when (and (eq html (tuatara.syntax::text-parse-grammar parse))
                                           (null (tuatara.syntax::text-parse-tree parse)))
                                  (push (tuatara.text:ranges-octets (tuatara.syntax::text-parse-ranges parse)) read)))
                              (apply function rope parses more)))
        (unwind-protect
             (progn
               (typing-paused buffer syntax)
               (shown)
               (true (< 5000 (reduce #'max read :initial-value 0)) "the stretch around read at first: ~a" read)
               (typed (+ from 5) "abcde")
               (false (find-if (lambda (octets) (< 40 octets)) read) "HTML read as words are typed: ~a" read)
               (true (coloured "div" :tag))
               (typed (+ 4 (search "<div" (tuatara.buffer:buffer-string buffer) :start2 from)) "xyz")
               (true (coloured "divxyz" :tag))
               (true (< 40 (reduce #'max read :initial-value 0) 3000) "HTML read as a tag is typed: ~a" read)
               (setf tuatara.syntax::*syntax-slice-pause* 0)
               (typing-paused buffer syntax)
               (multiple-value-bind (fresh fresh-syntax)
                   (buffer-parsed-as (tuatara.buffer:buffer-string buffer) 'markdown)
                 (rotatef buffer fresh) (rotatef syntax fresh-syntax)
                 (let ((wanted (shown)))
                   (rotatef buffer fresh) (rotatef syntax fresh-syntax)
                   (is equal wanted (shown)))
                 (tuatara.buffer:kill-buffer fresh)))
          (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'counted)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (syntax combined-colours-settled-as-typing-pauses)
  ;; the colours moved with a key are asked to be worked out anew a moment after the last one, and not before
  (multiple-value-bind (buffer syntax) (buffer-parsed-as (words-and-html 20) 'markdown)
    (unwind-protect
         (let ((tuatara.syntax::*syntax-slice-pause* 3600))
           (flet ((shown () (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'markdown)))))
             (shown)
             (false (tuatara.syntax:settle-injections buffer) "nothing typed, nothing to wait for")
             (tuatara.buffer:buffer-insert buffer 0 "x")
             (parse-done syntax)
             (shown)
             (let ((kept (tuatara.buffer:buffer-local buffer :injections-kept)))
               (true (< 0 (tuatara.syntax:settle-injections buffer) 3601))
                 (setf tuatara.syntax::*syntax-slice-pause* 0)
               (is equal '(nil t) (multiple-value-list (tuatara.syntax:settle-injections buffer)))
               (false (tuatara.syntax::injections-kept-combined kept)))
             (shown)
             (false (tuatara.syntax:settle-injections buffer))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax combined-colours-drawn-once-typing-pauses)
  ;; in the editor: a moment after the last key the colours moved with it are worked out anew and drawn, no key pressed
  (let ((moved '()) (tuatara.syntax:*syntax-wait* 30) (tuatara.syntax::*quick-matches-time* 30)
        (tuatara.syntax::*syntax-slice-pause* 0))
    (flet ((note ()
             (push (mapcar #'tuatara.syntax::combined-part-moved
                           (tuatara.syntax::injections-kept-combined
                            (tuatara.buffer:buffer-local (tuatara.command:current-buffer) :injections-kept)))
                   moved)))
      (with-file-session ((f editor)
                          (list (lambda ()
                                  (let ((buffer (tuatara.command:current-buffer)))
                                    (loop repeat 600
                                          for language = (tuatara.buffer:buffer-local buffer :syntax-pending)
                                          until (or (null language) (tuatara.syntax:buffer-syntax buffer))
                                          do (tuatara.defaults::start-parsing buffer language) (sleep 0.05))
                                    (parse-done (tuatara.syntax:buffer-syntax buffer))))
                                :tick
                                (lambda () (setf tuatara.syntax::*syntax-slice-pause* 3600))
                                "i x" :tick #'note
                                (lambda () (setf tuatara.syntax::*syntax-slice-pause* 0))
                                :tick :tick #'note)
                          (words-and-html 20) "md")
        (is equal '((nil) (t)) moved)))))

(define-test (syntax part-coloured-as-in-the-whole-text)
  ;; random edits of a Markdown text whose HTML, in blocks and within lines, is one text put together of its pieces:
  ;; parts of it are coloured as they are among the colours of the whole, those of a buffer made with the text as it
  ;; is now, whether its tree is one brought up to date or its lines are coloured from slices
  (let ((*random-state* (sb-ext:seed-random-state 24))
        (pieces (vector (format nil "Words é.~%~%") (format nil "Some <b>bold</b> and <i>more</i> words.~%~%")
                        (format nil "```rust~%fn main() { let x = \"te€xt\"; }~%```~%")
                        (format nil "<b>html</b>~%~%<script>var a = 'x';</script>~%~%")
                        (format nil "```html~%<style>a { color: red }</style>~%```~%")
                        (format nil "# Head *em* `code`~%")
                        (format nil "```~%") (format nil "~%") "`" "\"" "<b>" "x")))
    (labels ((piece (most) (aref pieces (random most)))
             (attached (text)
               (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*parts*") :text text))
                      (syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "markdown"))))
                 (values buffer syntax)))
             (colours (buffer syntax parts within)
               ;; those of PARTS, cut to WITHIN
               (when (tuatara.syntax::syntax-job syntax) (parse-done syntax))
               (typing-paused buffer syntax)
               (remove-duplicates
                      (loop for colours in (colours-until-final
                                            (lambda () (colours-as-the-editor buffer syntax 'markdown parts)))
                            append (loop for (start end face) in colours
                                         append (loop for (from . to) in within
                                                      when (< (max start from) (min end to))
                                                        collect (list (max start from) (min end to) face))))
                      :test #'equal)))
      (dolist (tuatara.syntax:*syntax-size-limit* '(1000000 100))
        (dotimes (round 4)
          (multiple-value-bind (buffer syntax) (attached (format nil "~{~a~}" (loop repeat 40 collect (piece 6))))
            (unwind-protect
                 (dotimes (step 6)
                   (let ((at (random-boundary (tuatara.buffer:buffer-text buffer) *random-state*))
                         (to (random-boundary (tuatara.buffer:buffer-text buffer) *random-state*)))
                     (if (and (zerop (random 3)) (< at to (+ at 40)))
                         (tuatara.buffer:buffer-delete buffer at to)
                         (tuatara.buffer:buffer-insert buffer at (piece (length pieces)))))
                   (let* ((text (tuatara.buffer:buffer-text buffer)) (size (tuatara.buffer:buffer-size buffer))
                          (parts (flet ((place (share) (tuatara.text:rope-char-start text (floor (* share size)))))
                                   (list (cons (place 1/5) (place 1/3)) (cons (place 1/2) (place 3/4))))))
                     (multiple-value-bind (fresh fresh-syntax) (attached (tuatara.text:rope-octets text))
                       (unwind-protect
                            (let ((whole (colours fresh fresh-syntax (list (cons 0 size)) parts))
                                  (part (colours buffer syntax parts parts)))
                              (true whole)
                              (is equal '(() ()) (list (set-difference whole part :test #'equal)
                                                       (set-difference part whole :test #'equal))
                                  "colours of the whole alone, and of the parts alone"))
                         (tuatara.buffer:kill-buffer fresh)))))
              (tuatara.buffer:kill-buffer buffer))))))))

(define-test (syntax slice-coloured-before-its-lines-are-counted)
  ;; a file too large to parse whole is coloured from a slice while its lines
  ;; are still being counted, as it is once they are, the texts in other
  ;; languages in it too
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "big.md" dir)))
           (piece (format nil "Words.~%~%```rust~%fn main() { let x = \"text\"; }~%```~%~%"))
           (part (list (cons (* 200 (length piece)) (* 202 (length piece)))))
           (tuatara.syntax:*syntax-size-limit* 1000))
      (with-open-file (out path :direction :output)
        (dotimes (i 1000) (write-string piece out)))
      (flet ((colours (rope)
               (let* ((buffer (tuatara.buffer:make-buffer "*uncounted*" :text rope))
                      (syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "markdown"))))
                 (unwind-protect
                      (colours-until-final (lambda () (colours-as-the-editor buffer syntax 'markdown part)))
                   (tuatara.buffer:kill-buffer buffer)))))
        (let ((rope (tuatara.text:open-file-rope path)))
          (false (tuatara.text:rope-indexed-p rope))
          (let ((uncounted (first (colours rope)))
                (counted (first (colours (tuatara.text:index-rope rope)))))
            (true (> (length counted) 10))
            (is equal counted uncounted)))))))

(define-test (syntax code-blocks-coloured-gigabytes-into-a-text)
  ;; the code blocks of a Markdown text coloured from a slice look the same
  ;; past two and four gigabytes as at its start: a file of a hole, taken many
  ;; times over, so that neither the disk nor the memory holds it
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "hole" dir)))
           (hole (* 64 1024 1024))
           (piece (format nil "Words.~%~%```rust~%fn main() { let x = \"text\"; }~%```~%~%"))
           (blocks (tuatara.text:string->rope (format nil "~v@{~a~:*~}" 600 piece)))
           (at (* 300 (length piece)))
           (tuatara.syntax:*syntax-size-limit* 1000))
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
        (file-position out (1- hole))
        (write-byte 10 out))
      (let ((filler (tuatara.text:index-rope (tuatara.text:open-file-rope path))))
        (flet ((colours (holes)
                 (let* ((from (+ (* holes hole) at))
                        (rope (apply #'tuatara.text:splice-rope blocks 0 0 (make-list holes :initial-element filler)))
                        (buffer (tuatara.buffer:make-buffer "*gigabytes*" :text rope))
                        (syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "markdown"))))
                   (unwind-protect
                        (loop for (s e face)
                                in (first (colours-until-final
                                           (lambda ()
                                             (colours-as-the-editor buffer syntax 'markdown
                                                                    (list (cons from (+ from (* 2 (length piece)))))))))
                              collect (list (- s from) (- e from) face))
                     (tuatara.buffer:kill-buffer buffer)))))
          (let ((near (colours 0)))
            (true (> (length near) 10))
            (is equal near (colours 33) "past two gigabytes")
            (is equal near (colours 65) "past four gigabytes")))))))
