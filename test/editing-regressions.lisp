;;;; test/editing-regressions.lisp --- Editing, modes and buffers held to what was put right.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test editing-regressions
  :description "Faults put right in editing, the modes and the buffers stay put right: a pair of
escape keys of the wrong length, a negative count to DEL, sorting a read-only buffer, numbers of
many digits, the marks of list items, the Lisp family's hyphens, the gutter switched off and on,
a link followed from a file opened safely, a file of yours copied over a link, the buffer shown
when none is left, a word list where there are no comments, rules still being made ready, and
work done once instead of again on each call.")

(define-test (editing-regressions negative-count-deletes-forward)
  ;; DEL with a negative count deletes after point, as C-d does
  (let ((tuatara.defaults::*modal-editing* nil))
    (multiple-value-bind (f editor) (run-keys "C-u - 2 DEL" :text "abcd")
      (declare (ignore f))
      (is string= "cd" (session-text editor))
      (is = 0 (session-point editor)))))

(define-test (editing-regressions sorting-refused-read-only)
  ;; a read-only buffer is refused before anything is asked or sorted
  (let ((tuatara.defaults::*modal-editing* nil))
    (dolist (command '("s o r t - l i n e s" "s o r t - r e g e x p - f i e l d s"))
      (multiple-value-bind (f editor)
          (run-keys (format nil "C-x C-q C-x h M-x ~a RET" command) :text (format nil "b~%a~%") :width 80)
        (is string= (format nil "b~%a~%") (session-text editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Buffer is read-only") "~a" command)))))

(define-test (editing-regressions long-numbers-read-quickly)
  (flet ((number-of (text)
           (let ((octets (to-octets text)))
             (tuatara.defaults::field-number octets 0 (length octets)))))
    ;; as many digits as a double holds, read as before
    (is = (coerce 123456789012345678901234567890 'double-float) (number-of "123456789012345678901234567890"))
    (is = (coerce 12345678901234567890123/100000000000000000000000 'double-float)
        (number-of "0.12345678901234567890123"))
    (is = 2.5d3 (number-of "2.5e3"))
    (is = -1.5d-3 (number-of "-1.5e-3"))
    (is = most-positive-double-float (number-of (format nil "1~a" (make-string 400 :initial-element #\0))))
    ;; and with no float traps, as on a processor without them
    (is = most-negative-double-float
        (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
          (number-of (format nil "-1~a" (make-string 400 :initial-element #\0)))))
    ;; tens of thousands of digits cost no more than a few
    (measures :time)
    (let* ((long (format nil "0.~a" (make-string 40000 :initial-element #\7)))
           (began (get-internal-run-time)))
      (is = 0.7777777777777778d0 (number-of long))
      (true (< (- (get-internal-run-time) began) (* 1/10 internal-time-units-per-second))))))

(define-test (editing-regressions item-marks-taken-alike)
  ;; the signs that mark an item when filled begin one, and a tab may follow them
  (let ((b (tuatara.buffer:make-buffer "*item marks*" :text "")))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode b 'tuatara.defaults::text-mode)
           (dolist (line (list "- word" "· word" "– word" "• word" "1. word" "a) word" "  * word"
                               (format nil "-~cword" #\Tab)))
             (true (tuatara.defaults::list-item-start-p b line) "~s" line))
           (dolist (line (list "-tword" "* heading" "word - word"))
             (false (tuatara.defaults::list-item-start-p b line) "~s" line)))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions fill-keeps-a-lone-mark-on-its-line)
  ;; a spaced dash in prose never begins a wrapped line, so filling again changes nothing
  (let* ((text (format nil "~{~a ~}bbbb – cc dd ee ff gg hh~%" (loop repeat 13 collect "aaaa")))
         (tuatara.defaults::*modal-editing* nil)
         (tuatara-user:*fill-ask-column* nil))
    (multiple-value-bind (f once) (run-keys "C-u 7 0 M-q" :text text :width 100)
      (declare (ignore f))
      (let ((filled (session-text once)))
        (false (search (format nil "~%– ") filled) "~s" filled)
        (multiple-value-bind (f twice) (run-keys "C-u 7 0 M-q M-q" :text text :width 100)
          (declare (ignore f))
          (is string= filled (session-text twice)))))))

(define-modal-test (editing-regressions insert-escape-keys-of-another-length)
  ;; one character, or none, is no pair: typing goes on as it would without one
  (dolist (keys '("j" ""))
    (let ((tuatara-user:*insert-escape-keys* keys))
      (multiple-value-bind (f editor) (run-keys "i j b" :text "" :width 60 :height 8)
        (declare (ignore f))
        (is string= "jb" (session-text editor) "with ~s" keys)
        (is eq :insert (tuatara.defaults:modal-state (session-buffer editor))))))
  ;; nor does a key typed after the first fail, as the hook of typing it
  (let ((b (tuatara.buffer:make-buffer "*escape keys*" :text ""))
        (tuatara.defaults::*insert-escape-first* (vector nil 0 nil nil 0)))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local b 'tuatara.defaults::modal-state) :insert)
           (dolist (keys '("j" ""))
             (let ((tuatara-user:*insert-escape-keys* keys))
               (setf (svref tuatara.defaults::*insert-escape-first* 0) b)
               (false (tuatara.defaults::insert-escape-key-typed b #\b) "with ~s" keys))))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions insert-escape-keys-of-another-length-refused)
  ;; set by the editor, a value that is no pair is refused, naming the setting, which keeps its value
  (dolist (keys '("j" "" "jkl"))
    (let ((words (handler-case (progn (tuatara.runtime:set-setting 'tuatara-user:*insert-escape-keys* keys) nil)
                   (tuatara.runtime:refusal (e) (princ-to-string e)))))
      (true (search "*insert-escape-keys* is " words) "~s" words)
      (true (search "text of exactly two characters" words) "~s" words)
      (false tuatara-user:*insert-escape-keys*))))

(define-test (editing-regressions lisp-family-alike)
  ;; every mode of the Lisp family joins names with hyphens, as it takes Lisp headings
  (dolist (mode '(tuatara.defaults::lisp-mode tuatara.defaults::racket-mode tuatara.defaults::fennel-mode
                  tuatara.defaults::janet-mode tuatara.defaults::hy-mode tuatara.defaults::clojure-mode))
    (true (tuatara.defaults::mode-hyphen-in-words-p (make-instance mode)) "~a" mode))
  (true (tuatara.defaults::mode-hyphen-in-words-p (make-instance 'tuatara.defaults::css-mode)))
  (false (tuatara.defaults::mode-hyphen-in-words-p (make-instance 'tuatara.defaults::python-mode))))

(define-test (editing-regressions vc-gutter-back-on-for-every-buffer)
  ;; the gutter off and on again marks a buffer shown afterwards, not only the one current then
  (with-test-directory (dir)
    (let ((a (merge-pathnames "a.txt" dir)) (b (merge-pathnames "b.txt" dir)))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file a (format nil "one~%")) (put-file b (format nil "two~%"))
      (git dir "add" "a.txt" "b.txt") (git dir "commit" "-q" "-m" "base")
      (put-file a (format nil "onex~%")) (put-file b (format nil "twox~%"))
      (flet ((tracked (name)
               (lambda ()
                 (let ((buffer (tuatara.buffer:find-buffer name)))
                   (and buffer (tuatara.buffer:buffer-local buffer 'tuatara.defaults::vc-tracked)
                        (null (tuatara.buffer:buffer-local buffer 'tuatara.defaults::vc-refresh)))))))
        (let ((tuatara.defaults::*modal-editing* nil) (back nil))
          (unwind-protect
               (auto-save-session
                (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring a)))
                      (list :until (tracked "a.txt"))
                      (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring b)))
                      (list :until (tracked "b.txt"))
                      "M-x v c - g u t t e r - m o d e RET M-x v c - g u t t e r - m o d e RET"
                      (list :until (tracked "b.txt"))
                      "C-x b a . t x t RET"
                      (list :until (lambda () (setf back (funcall (tracked "a.txt")))) 20)))
            (setf tuatara.defaults::*vc-gutter-enabled* t))
          (true back))))))

(define-test (editing-regressions pattern-question-with-searching)
  ;; the question for a pattern lives with the searching it serves, the number questions with editing
  (flet ((file-of (name)
           (let ((source (first (sb-introspect:find-definition-sources-by-name name :function))))
             (enough-namestring (sb-introspect:definition-source-pathname source)
                                (asdf:system-source-directory :tuatara)))))
    (is string= "lisp/search/questions.lisp" (file-of 'tuatara.defaults::read-pattern))
    (is string= "lisp/editing/questions.lisp" (file-of 'tuatara.defaults::read-whole-number))))

(define-test (editing-regressions blanks-one-set)
  ;; what a blank between words is, written once: the commands of the editor ask the text's own test,
  ;; a form feed a blank as a space is
  (is eq 'tuatara.text:blank-char-p (find-symbol "BLANK-CHAR-P" :tuatara.defaults))
  (true (tuatara.text:blank-char-p #\Page))
  (is string= "x" (string-trim tuatara.text:*blank-characters* (format nil " ~cx~c " #\Page #\Return))))

(define-test (editing-regressions read-only-refused-in-one-way)
  ;; an edit to a read-only buffer and a command that checks first are refused in the same words
  (let ((b (tuatara.buffer:make-buffer "*read-only refusal*" :text "abc")))
    (unwind-protect
         (flet ((said (function)
                  (handler-case (progn (funcall function) nil)
                    (tuatara.runtime:refusal (e) (princ-to-string e)))))
           (setf (tuatara.buffer:buffer-read-only-p b) t)
           (is string= "Buffer is read-only: *read-only refusal*"
               (said (lambda () (tuatara.buffer:buffer-insert b 0 "x"))))
           (is string= (said (lambda () (tuatara.buffer:buffer-insert b 0 "x")))
               (said (lambda () (tuatara.defaults::check-writable b)))))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions vc-gutter-a-setting)
  ;; whether the gutter shows git's marks is a setting of the init file, said with the values it takes
  (is eq :external (nth-value 1 (find-symbol "*VC-GUTTER-ENABLED*" :tuatara-user)))
  (is string= "t, nil" (tuatara.runtime:setting-values-words 'tuatara-user:*vc-gutter-enabled*)))

(define-test (editing-regressions markdown-link-opens-safely-from-a-safe-file)
  ;; a link followed in a Markdown file opened safely opens its target safely too
  (with-test-directory (dir)
    (let ((a (namestring (merge-pathnames "a.md" dir))) (b (namestring (merge-pathnames "b.md" dir)))
          (safe :unseen))
      (put-file a (format nil "[next](b.md)~%")) (put-file b (format nil "# B~%"))
      (auto-save-session
       (list (list :until (lambda ()
                            (let ((buffer (tuatara.defaults::visit-path a :safe t)))
                              (setf (tuatara.buffer:buffer-point buffer) 1)
                              (tuatara.defaults::markdown-follow-link buffer))
                            t))
             (list :until (lambda ()
                            (let ((target (tuatara.buffer:find-buffer "b.md")))
                              (when target
                                (setf safe (tuatara.io:safe-visit-p target))
                                t)))
                   10)))
      (is eq t safe))))

(define-test (editing-regressions markdown-link-to-a-name-with-spaces)
  ;; a link to a file whose name has spaces, written %20 or in <...> as CommonMark has it, opens that file
  (with-test-directory (dir)
    (let ((a (namestring (merge-pathnames "a.md" dir))))
      (put-file a (format nil "[n](My%20Notes.md)~%[b](<a b.md#part>)~%"))
      (put-file (merge-pathnames "My Notes.md" dir) (format nil "# N~%"))
      (put-file (merge-pathnames "a b.md" dir) (format nil "# B~%"))
      (dolist (case '((1 "My Notes.md") (22 "a b.md")))
        (destructuring-bind (point name) case
          (auto-save-session
           (list (list :until (lambda ()
                                (let ((buffer (tuatara.defaults::visit-path a)))
                                  (setf (tuatara.buffer:buffer-point buffer) point)
                                  (tuatara.defaults::markdown-follow-link buffer))
                                t))
                 (list :until (lambda () (tuatara.buffer:find-buffer name)) 10)))
          (true (tuatara.buffer:find-buffer name) "~a" name)))
      (kill-buffers-visiting dir))))

(define-test (editing-regressions own-file-never-written-through-a-link)
  ;; a link where a file of yours would go, even one leading nowhere, is left as it is
  (with-test-directory (dir)
    (let* ((place (namestring dir))
           (path (concatenate 'string place "kept.snippet"))
           (target (concatenate 'string place "nowhere")))
      (sb-posix:symlink target path)
      (auto-save-session
       (list (list :until (lambda ()
                            (tuatara.defaults::copy-own-file (list place) nil "kept.snippet" "text" "snippet")
                            t))))
      (is string= target (sb-posix:readlink path))
      (false (probe-file target)))))

(define-test (editing-regressions startup-buffer-of-your-own)
  ;; a buffer of your own named as the one to start with is made, empty, when none is left
  (let ((tuatara-user:*auto-scratch-buffers* '("*notes*"))
        (tuatara-user:*startup-buffer* "*notes*")
        (made nil))
    (unwind-protect
         (progn
           (setf made (tuatara.command:host-new-buffer tuatara.runtime:*host* nil))
           (true made)
           (is string= "*notes*" (tuatara.buffer:buffer-name made))
           (is = 0 (tuatara.buffer:buffer-size made)))
      (when made (tuatara.buffer:kill-buffer made)))))

(define-test (editing-regressions word-list-refused-calmly)
  ;; where there are no comments to keep a word list in, it is refused, not failed
  (let ((b (tuatara.buffer:make-buffer "*word list*" :text (format nil "a,b~%"))))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode b 'tuatara.defaults::csv-mode)
           (fail (tuatara.defaults::add-local-word b "Vrbltz") 'tuatara.runtime::refusal))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions rules-on-their-way-said)
  ;; a key needing rules still being compiled says so while it waits, no longer than the bound
  (let* ((language (tuatara.defaults::find-language 'rust))
         (kept (tuatara.defaults::language-indent-query language)))
    (tuatara.syntax:kept-helper :rules)
    (setf (tuatara.defaults::language-indent-query language) nil)
    (sb-int:encapsulate 'tuatara.syntax:compile-query 'slow
                        (lambda (function grammar source &rest more)
                          (when (equal (first more) "indentation") (sleep 3))
                          (apply function grammar source more)))
    (unwind-protect
         (with-modal-layer
           ;; the wait is the one of a command's work (WAIT-INTERRUPTIBLY, which C-g ends), bounded
           (let ((tuatara.defaults::*rules-editor-wait* 1)
                 (began (get-internal-real-time)))
             (with-file-session ((f editor) "C-e i RET" (format nil "fn f() {~%}~%") "rs")
               (true (tuatara.frontend.fake:fake-frame-showing f "rules of rust are being made ready"))
               (true (< (tuatara.runtime:seconds-since began) 2.5)))))
      (sb-int:unencapsulate 'tuatara.syntax:compile-query 'slow)
      (loop repeat 100 until (tuatara.syntax:query-p (tuatara.defaults::language-indent-query language))
            do (sleep 0.1))
      (unless (tuatara.syntax:query-p (tuatara.defaults::language-indent-query language))
        (setf (tuatara.defaults::language-indent-query language) kept)))))

(define-test (editing-regressions conflicts-found-by-halves)
  ;; going to the next conflict looks at a few of them, not at every one
  (with-test-directory (dir)
    (let ((text (with-output-to-string (out)
                  (dotimes (i 256) (format out "line ~d~%<<<<<<< a~%x~%=======~%y~%>>>>>>> b~%" i))))
          (calls nil))
      (conflict-session dir text
                        (list (list :until (lambda ()
                                             (setf calls (nth-value 1 (counting-calls
                                                                          (tuatara.defaults::conflict-start-at)
                                                                        (tuatara.defaults::conflict-go 1))))
                                             t))))
      (true (and calls (< calls 20)) "~a calls" calls))))

(define-test (editing-regressions patterns-compiled-once)
  ;; the patterns asked word by word, and on each link followed, are not compiled again each time
  (flet ((garbage (function) (tuatara.bench::least-garbage function :times 100)))
    (true (< (garbage (lambda () (cl-ppcre:scan tuatara.defaults::*laid-out-node-scanner* "paragraph"))) 20000))
    (true (< (garbage (lambda () (tuatara.defaults::markdown-link-at "See [a](b.md) here" 6))) 100000))
    (true (< (garbage (lambda () (cl-ppcre:scan tuatara.defaults::*item-mark-scanner* "  - "))) 100000))))

(define-test (editing-regressions terminal-colours-kept)
  ;; the sixteen colours of a terminal are worked out once until the faces change
  (tuatara.defaults::theme-terminal-colour 1)
  (is = 0 (nth-value 1 (counting-calls (tuatara.display:find-theme)
                         (dotimes (i 100) (tuatara.defaults::theme-terminal-colour (mod i 16)))))))

(define-test (editing-regressions colouring-asked-without-a-mode)
  ;; how a language is coloured, asked with no mode at hand, makes no mode
  (let ((language (tuatara.defaults::find-language 'python)))
    (true (< (tuatara.bench::least-garbage (lambda () (tuatara.defaults::language-colouring language)) :times 1000)
             8000))))

(define-test (editing-regressions line-number-from-the-index)
  ;; the number of a line is read from the text's index, not by counting newlines
  (let ((b (tuatara.buffer:make-buffer "*line numbers*" :text (format nil "a~%b~%c~%d~%"))))
    (unwind-protect
         (progn
           (tuatara.buffer:ensure-indexed b)
           (multiple-value-bind (number calls)
               (counting-calls (tuatara.text:rope-count-newlines) (tuatara:buffer-line-number b 4))
             (is = 2 number)
             (is = 0 calls)))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions top-level-form-found-without-a-copy)
  (let ((b (tuatara.buffer:make-buffer "*forms*" :text (format nil "(a) ;; (no)~%#| (no) |# (b)~%(c)~%"))))
    (unwind-protect
         (progn
           (is = 0 (tuatara.defaults::top-level-form-start b 0))
           (is = (search "(b)" (tuatara.buffer:buffer-string b)) (tuatara.defaults::top-level-form-start b 1))
           (is = (search "(c)" (tuatara.buffer:buffer-string b)) (tuatara.defaults::top-level-form-start b 2))
           (false (tuatara.defaults::top-level-form-start b 3)))
      (tuatara.buffer:kill-buffer b)))
  ;; the first form of a large file is found without reading the rest
  (let ((b (tuatara.buffer:make-buffer "*many forms*"
                                       :text (with-output-to-string (out) (dotimes (i 200000) (write-string "(x) " out))))))
    (unwind-protect
         (true (< (tuatara.bench::least-garbage (lambda () (tuatara.defaults::top-level-form-start b 0)) :times 3)
                  300000))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions latex-preamble-kept-while-typing-below)
  ;; typing in the body leaves the preamble as it was read
  (let ((b (tuatara.buffer:make-buffer "*latex*" :text (format nil "\\documentclass{article}~%\\usepackage{x}~%~
                                                                  \\begin{document}~%Text.~%\\end{document}~%"))))
    (unwind-protect
         (multiple-value-bind (body preamble) (tuatara.defaults::latex-preamble b)
           (tuatara.buffer:buffer-insert b (- (tuatara.buffer:buffer-size b) 15) "More. ")
           (multiple-value-bind (values calls)
               (counting-calls (tuatara.buffer:buffer-string)
                 (multiple-value-list (tuatara.defaults::latex-preamble b)))
             (is equal (list body preamble) values)
             (is = 0 calls))
           ;; a change in the preamble reads it again
           (tuatara.buffer:buffer-insert b 0 (format nil "% note~%"))
           (is equal (list (+ body 7) preamble) (multiple-value-list (tuatara.defaults::latex-preamble b))))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions markdown-anchor-whole-title)
  ;; a link to an anchor no heading has, its label only the start of a heading's title,
  ;; leads nowhere; a title written alike but for case and spaces is the one
  (let ((text (format nil "# Introduction~%~%See [Intro](#nowhere)~%~%## Second part ~%")))
    (false (tuatara.defaults::markdown-heading-named text "Intro"))
    (false (tuatara.defaults::markdown-heading-named text ""))
    (is = 0 (tuatara.defaults::markdown-heading-named text "introduction"))
    (is = (search "## Second" text) (tuatara.defaults::markdown-heading-named text " second part"))))

(define-test (editing-regressions tutor-patterns-compiled-once)
  ;; the tutor's colours for a frame compile no pattern: what a call makes is its ranges
  (with-test-buffer (b "*tutor colours*" :text (format nil "In NORMAL state ---->~%"))
    (let ((size (tuatara.buffer:buffer-size b)))
      (let ((made (tuatara.bench::least-garbage (lambda () (tuatara.defaults::tutor-pattern-highlights b 0 size))
                                                :times 100)))
        (true (< made 200000) "~:d octets in 100 calls" made)))))

;; every data file a source file reads while it is compiled (#.(data-file-text NAME)) is a static file it
;; depends on, so that changing the data file compiles the source file again
(define-test (editing-regressions data-read-when-compiled-rebuilds)
  (let ((scanner (cl-ppcre:create-scanner "#\\.\\(data-file-text \"([^\"]+)\"\\)"))
        (checked 0))
    (labels ((walk (component)
               (typecase component
                 (asdf:parent-component (mapc #'walk (asdf:component-children component)))
                 (asdf:cl-source-file
                  (cl-ppcre:do-register-groups (name)
                      (scanner (uiop:read-file-string (asdf:component-pathname component)))
                    (incf checked)
                    (true (find-if (lambda (dependency)
                                     (let ((found (asdf:find-component (asdf:component-parent component)
                                                                       dependency)))
                                       (and (typep found 'asdf:static-file)
                                            (string= name (file-namestring (asdf:component-pathname found))))))
                                   (asdf:component-sideway-dependencies component))
                          "~a reads ~a when it is compiled but does not depend on it"
                          (asdf:component-name component) name))))))
      (dolist (name (asdf:registered-systems))
        (when (and (uiop:string-prefix-p "tuatara" name) (not (search "test" name)))
          (walk (asdf:find-system name)))))
    (true (plusp checked))))

(define-test (editing-regressions failing-preview-shows-nothing)
  ;; a preview whose showing fails shows nothing, its error never taken for a place
  (with-editor-session (editor)
    (finish (tuatara.defaults::call-with-window-preview
             (lambda (candidate made) (declare (ignore candidate made)) (error "cannot show it"))
             (lambda (preview) (funcall preview "x"))))))

(define-test (editing-regressions previewed-files-not-all-kept-open)
  ;; moving down a list of files keeps open only the one shown
  (with-test-directory (dir)
    (with-editor-session (editor)
      (let ((opened '()) (shown '()))
        (tuatara.defaults::call-with-window-preview
         (lambda (path made)
           (tuatara.defaults::preview-file-buffer path (lambda (b) (push b opened) (funcall made b))))
         (lambda (preview)
           (dotimes (i 4)
             (let ((path (namestring (merge-pathnames (format nil "~d.txt" i) dir))))
               (put-file path (format nil "file ~d~%" i))
               (funcall preview path)
               (push (tuatara.buffer:buffer-string
                      (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
                     shown)
               (is = 1 (count-if #'tuatara.defaults::live-buffer-p opened))))))
        (is equal (loop for i from 3 downto 0 collect (format nil "file ~d~%" i)) shown)
        (is = 4 (length opened))
        (is = 0 (count-if #'tuatara.defaults::live-buffer-p opened))))))

(define-test (editing-regressions full-name-of-commas-alone)
  ;; an account made without a full name (",,," in its entry) gives its login name
  (let ((tuatara-user:*user-full-name* nil))
    (sb-int:encapsulate 'sb-posix:passwd-gecos 'empty (lambda (function entry) (declare (ignore function entry)) ",,,"))
    (unwind-protect
         (is string= (sb-posix:passwd-name (sb-posix:getpwuid (sb-posix:getuid))) (tuatara.defaults::user-full-name))
      (sb-int:unencapsulate 'sb-posix:passwd-gecos 'empty))))

(define-test (editing-regressions unknown-mode-named-shortly)
  ;; a mode's name mistyped is refused with the names nearest to it, not with every mode there is
  (let ((said (handler-case (progn (tuatara.defaults::mode-named :org-mod) nil)
                (error (e) (tuatara.runtime:failure-words e)))))
    (true said)
    (true (< (length said) 200) "~d characters: ~a" (length said) said)
    (true (search "org" said))))

(define-test (editing-regressions pair-without-parentheses)
  ;; M-( with ( taken out of the pairs puts the bracket on both sides, never NIL
  (let ((tuatara-user:*pair-delimiters* '((#\[ . #\]))))
    (is string= "((" (session-text (nth-value 1 (run-keys "M-(" :text ""))))))

(define-test (editing-regressions long-unknown-mode-named-cheaply)
  ;; a file may name a mode of thousands of letters: no mode's name is near one so long, and finding that
  ;; makes next to nothing, where a table of every pair of letters was made for each mode before
  (flet ((made (letters)
           (let ((name (make-symbol (make-string letters :initial-element #\Q)))
                 (before (bytes-consed)))
             (true (handler-case (progn (tuatara.defaults::mode-named name) nil) (error () t)))
             (- (bytes-consed) before))))
    (made 8)
    (let ((short (made 8)) (long (made 3000)))
      (true (< long (+ short (* 256 1024))) "~:d octets for 8 letters, ~:d for 3,000" short long)))
  (is = 2 (tuatara.defaults::edit-distance "python" "pyhtno"))
  (true (> (tuatara.defaults::edit-distance "python" "pyhtnooo" 2) 2))
  (is = 1 (tuatara.defaults::edit-distance "Org" "orgg"))
  (true (tuatara.defaults::name-near-p "pyhton" "python"))
  (false (tuatara.defaults::name-near-p "lisp" "list-")))

(define-test (editing-regressions definition-end-before-a-wide-character)
  ;; a character of several octets after a definition's end is no comment marker, and no error
  (let ((b (tuatara.buffer:make-buffer "*wide after end*" :text (format nil "(defun f ()) λ~%(g)~%"))))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode b 'tuatara.defaults::lisp-mode)
           (false (tuatara.defaults::comment-marker-at-p b 13))
           (is = 13 (tuatara.defaults::end-of-defun-skip b 12)))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions local-word-added-past-a-wide-character)
  ;; in a long text the stretch read for the word list may begin inside a character: the word is added
  (let ((b (tuatara.buffer:make-buffer "*wide words*"
                                       :text (concatenate 'string "x" (make-string 40000 :initial-element #\é) "y"))))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode b 'tuatara.defaults::text-mode)
           (tuatara.defaults::add-local-word b "Aotearoa")
           (true (gethash "Aotearoa" (tuatara.defaults::local-words b)))
           (tuatara.defaults::add-local-word b "Ōtaki")
           (let ((text (tuatara.buffer:buffer-string b)))
             (true (search "LocalWords: Aotearoa Ōtaki" text) "~s" (subseq text (- (length text) 40)))))
      (tuatara.buffer:kill-buffer b))))

(define-test (editing-regressions kill-kept-from-the-clipboard-yanked-first)
  ;; a kill too large for the clipboard is yanked, not what another program copied before it, which
  ;; lies under it on the ring
  (let ((tuatara.defaults::*modal-editing* nil)
        (tuatara-user:*clipboard-size-limit* 8)
        (f (tuatara.frontend.fake:make-fake-frontend :width 40 :height 8)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text (format nil "alpha beta gamma~%rest"))
    (setf (tuatara.frontend.fake:fake-clipboard f) "X")
    (tuatara.frontend.fake:fake-queue-keys f "C-k C-y")
    (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                :buffer (tuatara.buffer:find-buffer "*scratch*"))))
      (is string= (format nil "alpha beta gamma~%rest") (session-text editor))
      (is string= "X" (second (tuatara.command:editor-kill-ring editor))))))

(define-test (editing-regressions killed-buffer-leaves-the-global-mark-ring)
  ;; a buffer killed is taken off the global mark ring at once, its text held there no longer
  (let ((tuatara.defaults::*global-mark-ring* '())
        (b (tuatara.buffer:make-buffer "*marked then killed*" :text "some text")))
    (tuatara.defaults::push-mark :position 2 :quiet t :buffer b)
    (true (assoc b tuatara.defaults::*global-mark-ring*))
    (tuatara.buffer:kill-buffer b)
    (false (assoc b tuatara.defaults::*global-mark-ring*))))

(define-test (editing-regressions font-installed-but-not-to-be-had)
  ;; a family that is installed but cannot be shown as typed is not said to be missing
  (let ((tuatara.defaults::*modal-editing* nil))
    (sb-int:encapsulate 'tuatara.frontend:frontend-fonts 'one (lambda (f &rest args) (declare (ignore f args))
                                                               (list "Monotest")))
    (unwind-protect
         (let ((f (run-keys "M-x s e t - f r a m e - f o n t RET M o n o t e s t RET" :text "")))
           (true (tuatara.frontend.fake:fake-frame-showing f "Font Monotest is not to be had")))
      (sb-int:unencapsulate 'tuatara.frontend:frontend-fonts 'one))))

(define-test (editing-regressions count-words-reads-settings-where-asked)
  ;; the settings in force where count-words is asked are those the count in the background uses
  (let ((tuatara.defaults::*modal-editing* nil)
        (tuatara-user:*sentence-end-double-space* t))
    (let ((f (run-keys "M-x c o u n t - w o r d s RET" :text "One. Two." :width 120)))
      (true (tuatara.frontend.fake:fake-frame-showing f "1 sentence,")))))

(define-test (editing-regressions comment-marker-in-a-string-is-no-comment)
  ;; M-; on a line whose string holds the comment marker begins a comment after the code
  (let ((tuatara.defaults::*modal-editing* nil)
        (text "(message \"see ;here\")"))
    (let ((after (session-text (nth-value 1 (session-in :lisp-mode text "M-;")))))
      (true (uiop:string-prefix-p text after) "~s" after)
      (true (uiop:string-suffix-p after "; ") "~s" after))))

(define-test (editing-regressions paragraph-found-once-to-fill)
  ;; M-q finds the paragraph once, not again to fill it
  (let ((tuatara.defaults::*modal-editing* nil)
        (tuatara-user:*fill-ask-column* nil)
        (found 0))
    (sb-int:encapsulate 'tuatara.defaults::paragraph-to-fill 'counted
                        (lambda (function &rest arguments) (incf found) (apply function arguments)))
    (unwind-protect
         (is string= (format nil "one two~%three~%")
             (session-text (nth-value 1 (run-keys "C-u 9 M-q" :text (format nil "one two three~%")))))
      (sb-int:unencapsulate 'tuatara.defaults::paragraph-to-fill 'counted))
    (is = 1 found)))

(define-test (editing-regressions latex-skipped-read-in-the-last-window-only)
  ;; a \begin cut off by the end of the text is not completed by octets left from the window before
  (let* ((text (concatenate 'string (make-string 100 :initial-element #\x) "in{verbatim}"
                            (make-string 944 :initial-element #\x) "\\beg"))
         (spans (make-array 4 :adjustable t :fill-pointer 0)))
    (let ((tuatara.defaults::*latex-skipped-window* 1024))
      (is = (length text) (tuatara.defaults::latex-read-skipped (tuatara.text:make-rope text) 0 (length text) spans)))
    (is = 0 (fill-pointer spans))))

(define-test (editing-regressions lisp-scan-reads-ahead-into-one-array)
  ;; reading Lisp text four times longer than one read ahead keeps refilling the one array
  (let* ((rope (tuatara.text:make-rope (with-output-to-string (out)
                                         (dotimes (i 40000) (write-string "(a b) " out)))))
         (size (tuatara.text:rope-octet-length rope)))
    (flet ((scan () (tuatara.defaults::advance-scan (tuatara.defaults::make-lisp-scan rope 0 :elements-kept nil)
                                                    size)))
      (scan)
      ;; ten times over, as the count of octets made is only exact to a region of the heap
      (let ((made (let ((before (bytes-consed)))
                    (dotimes (i 10) (scan))
                    (- (bytes-consed) before))))
        (true (< made 1000000) "~d octets made" made)))))
