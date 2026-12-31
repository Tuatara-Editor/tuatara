;;;; test/lsp.lisp --- Language servers and formatters: JSON, which programs serve which language.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test lsp
  :description "JSON read and written as language servers send it, what is not JSON refused with where;
which servers and formatter each language has, from what Helix knows or as chosen in the init file;
what marks a project; self-check saying which are installed.")

(defun buffer-hints (buffer)
  "BUFFER's inlay hints and code lenses, of all its documents, in order of
place, where the text as it is now has them: each (AT TEXT FACE)."
  (stable-sort (loop for (nil . placed) in (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-hints)
                     append (loop for (at nil text face) across (tuatara.lsp::placed-items-now placed buffer)
                                  collect (list at text (or face :inlay-hint))))
               #'< :key #'car))

(define-test (lsp json-read-and-written)
  (let ((value (tuatara.text:json-read "{\"id\": 3, \"result\": {\"items\": [1, -2.5, 1e3, \"a\\u00e9\\n\", true, false, null]}}")))
    (is = 3 (tuatara.text:json-get value "id"))
    (let ((items (tuatara.text:json-get value "result" "items")))
      (is = 7 (length items))
      (is = 1 (aref items 0))
      (is = -2.5d0 (aref items 1))
      (is = 1000d0 (aref items 2))
      (is string= (format nil "aé~%") (aref items 3))
      (is eq t (aref items 4))
      (is eq :false (aref items 5))
      (is eq :null (aref items 6))
      (false (tuatara.text:json-get value "result" "items" 6))
      (false (tuatara.text:json-get value "nothing" "here"))))
  ;; a character beyond the first plane, written as two escapes; one alone stands as U+FFFD
  (is string= (string (code-char #x1F600)) (tuatara.text:json-read "\"\\ud83d\\ude00\""))
  (is string= (string (code-char #xFFFD)) (tuatara.text:json-read "\"\\ud83d\""))
  ;; written and read back the same
  (let* ((object (tuatara.text:json-object "jsonrpc" "2.0" "id" 1 "params" (tuatara.text:json-object "text" (format nil "a \"b\"~%	c~c" (code-char 1))
                                                                                                      "list" #(1 2 3) "flag" :false "none" nil
                                                                                                      "left out" :omit)))
         (text (tuatara.text:json-write object))
         (back (tuatara.text:json-read text)))
    (is string= "2.0" (tuatara.text:json-get back "jsonrpc"))
    (is string= (format nil "a \"b\"~%	c~c" (code-char 1)) (tuatara.text:json-get back "params" "text"))
    (is equalp #(1 2 3) (tuatara.text:json-get back "params" "list"))
    (is eq :false (tuatara.text:json-get back "params" "flag"))
    (is eq :null (gethash "none" (tuatara.text:json-get back "params")))
    (false (nth-value 1 (gethash "left out" (tuatara.text:json-get back "params")))))
  (is string= "[1.5,true,false,null,[]]" (tuatara.text:json-write (list 1.5d0 t :false :null #()))))

(define-test (lsp json-written-safely)
  ;; control characters, line separators and direction controls are written as escapes, so that nothing written
  ;; breaks a line or reads in another order; read back, each string is as it was
  (let* ((odd (coerce (mapcar #'code-char '(#x41 #x0 #x1F #x7F #x85 #x9F #x2028 #x2029 #x202E #x2066 #x200F #x61C
                                            #xE9 #x1F600 #x42))
                      'string))
         (text (tuatara.text:json-write (tuatara.text:json-object "text" odd "list" (vector odd 1 :false)))))
    (true (every (lambda (c) (<= 32 (char-code c) 126)) (remove-if (lambda (c) (member (char-code c) '(#xE9 #x1F600)))
                                                                   text))
          "~s" text)
    (dolist (escape '("\\u0000" "\\u001f" "\\u007f" "\\u0085" "\\u009f" "\\u2028" "\\u2029" "\\u202e" "\\u2066"
                      "\\u200f" "\\u061c"))
      (true (search escape text :test #'char-equal) "~a in ~a" escape text))
    (let ((back (tuatara.text:json-read text)))
      (is string= odd (tuatara.text:json-get back "text"))
      (is string= odd (tuatara.text:json-get back "list" 0))
      (is eq :false (tuatara.text:json-get back "list" 2))))
  ;; an infinity or NaN is no JSON: refused, never written as Lisp
  (fail (tuatara.text:json-write sb-ext:double-float-positive-infinity))
  (fail (tuatara.text:json-write (list 1 (- sb-ext:single-float-positive-infinity))))
  ;; half a surrogate pair is written as U+FFFD, as it is read
  (is string= (format nil "\"a~cb\"" (code-char #xFFFD))
      (tuatara.text:json-write (format nil "a~cb" (code-char #xD800)))))

(define-test (lsp json-strings-cut-out)
  ;; a string with no escape is cut out of the text where it lies, nothing more made for it; one
  ;; with escapes has them written out, the text before and after the first kept
  (flet ((made (count)
           (let ((text (format nil "[~{\"~a\"~^,~}]" (loop for i below count collect (format nil "kea-~6,'0d" i)))))
             (nth-value 2 (measuring (tuatara.text:json-read text))))))
    (let ((each (/ (- (made 20000) (made 5000)) 15000)))
      (true (< each 200) "~:d octets a string" (round each))))
  (is string= (format nil "ab~%c\"dé") (tuatara.text:json-read "\"ab\\nc\\\"d\\u00e9\""))
  (is string= "plain" (tuatara.text:json-get (tuatara.text:json-read "{\"k\": \"plain\"}") "k")))

(define-test (lsp json-refused)
  ;; what another program sends is never trusted: anything not JSON is refused, saying where
  (dolist (text '("" "{" "[1,]" "{\"a\" 1}" "tru" "01x" "\"a" "[1] 2" "{\"a\":1,}" "\"\\x\"" "-" "1." "1e"))
    (fail (tuatara.text:json-read text) tuatara.text:json-error))
  (is = 3
      (handler-case (tuatara.text:json-read "[1, ?]")
        (tuatara.text:json-error (e) (- (tuatara.text:json-error-position e) 1))))
  ;; nesting past the bound refused, not followed down until the stack runs out
  (fail (tuatara.text:json-read (concatenate 'string
                                             (make-string 100000 :initial-element #\[)
                                             (make-string 100000 :initial-element #\])))
      tuatara.text:json-error)
  ;; a number's exponent bounded: neither a hang nor an overflow
  (is = most-positive-double-float (tuatara.text:json-read "1e999999999"))
  (is = 0d0 (tuatara.text:json-read "1e-999999999"))
  (is = most-negative-double-float (tuatara.text:json-read "-1e999999999"))
  ;; a long fraction made up for by a large exponent, and the other way round
  (is = 1d249 (tuatara.text:json-read (format nil "0.~a1e1200" (make-string 950 :initial-element #\0))))
  (is = 1d-251 (tuatara.text:json-read (format nil "1~ae-1201" (make-string 950 :initial-element #\0))))
  ;; the smallest doubles and a nought with a sign read back as written
  (dolist (double (list 1d-310 least-positive-double-float (- least-positive-double-float) -0d0 0d0
                        least-positive-normalized-double-float most-positive-double-float))
    (is eql double (tuatara.text:json-read (tuatara.text:json-write double))))
  (is = 12345678901234567890123 (tuatara.text:json-read "12345678901234567890123")))

(define-test (lsp tools-of-languages)
  ;; from what Helix knows: Rust's server and the files that mark its project
  (let ((rust (tuatara.lsp::language-server-commands 'rust)))
    (is equal '("rust-analyzer") (mapcar (lambda (s) (getf s :name)) rust))
    (is equal '("rust-analyzer") (getf (first rust) :command)))
  (true (member "Cargo.toml" (tuatara.lsp::language-roots 'rust) :test #'string=))
  ;; a language Tuatara names otherwise than Helix: Lisp
  (true (tuatara.lsp::language-tools 'lisp))
  ;; chosen in the init file: by a known server's name, by a program of one's own, or none
  (let ((tuatara-user:*language-servers* '((python "basedpyright" ("my-server" "--stdio")) (markdown)))
        (tuatara-user:*language-formatters* '((python "ruff" "format" "-") (rust))))
    (is equal '(("basedpyright-langserver" "--stdio") ("my-server" "--stdio"))
        (mapcar (lambda (s) (getf s :command)) (tuatara.lsp::language-server-commands 'python)))
    (false (tuatara.lsp::language-server-commands 'markdown))
    (is equal '("ruff" "format" "-") (tuatara.lsp::language-formatter-command 'python))
    (false (tuatara.lsp::language-formatter-command 'rust)))
  ;; the usual formatters of languages whose known tools leave it to their servers
  (is equal "rustfmt" (first (tuatara.lsp::language-formatter-command 'rust)))
  (is equal '("shfmt") (tuatara.lsp::language-formatter-command 'bash))
  (is equal '("clang-format") (tuatara.lsp::language-formatter-command 'c))
  ;; said by self-check: a program not installed marked
  (let ((tuatara-user:*language-servers* '((python ("tuatara-no-such-server" "--stdio")) (rust ("sh"))))
        (tuatara-user:*language-formatters* '((python "tuatara-no-such-formatter"))))
    (multiple-value-bind (formatter servers) (tuatara.lsp:language-tools-words 'python)
      (is string= "tuatara-no-such-formatter" formatter)
      (is string= "tuatara-no-such-server" servers))
    (is string= "sh ✓" (nth-value 1 (tuatara.lsp:language-tools-words 'rust)))))

(define-test (lsp project-found-once)
  ;; the top of a buffer's project is looked for once while it stands in the same directory, not at each visit,
  ;; save or M-x lsp: a root given as a pattern lists every directory up from the file
  (with-test-directory (dir)
    (put-file (merge-pathnames "kea.sln" dir) "")
    (ensure-directories-exist (merge-pathnames "src/" dir))
    (with-test-buffer (buffer "*project once*" :text "")
      (setf (tuatara.command:buffer-given-directory buffer) (tuatara.io:native (merge-pathnames "src/" dir)))
      (multiple-value-bind (found calls)
          (counting-calls (tuatara.lsp::marked-directory)
            (loop repeat 3 collect (tuatara.lsp::format-project-directory buffer 'c-sharp)))
        (is = 1 (length (remove-duplicates found :test #'equal)))
        (is = 1 calls)))))

(define-test (lsp programs-looked-for-once)
  ;; within one visit or M-x lsp, a program not installed is looked for once however often it is asked about
  (multiple-value-bind (found calls)
      (counting-calls (tuatara.io:find-program)
        (tuatara.lsp::with-installed-programs-seen ()
          (loop repeat 3 collect (tuatara.lsp::installed-program '("tuatara-no-such-server" "--stdio")))))
    (is equal '(nil nil nil) found)
    (is = 1 calls)))

(defun stand-in-formatter (dir &key (script "exec sed 's/  */ /g'") (name "fmt.sh"))
  "A formatter for the tests in DIR: a shell script called NAME running SCRIPT on its standard input; its full name."
  (let ((path (namestring (merge-pathnames name dir))))
    (alexandria:write-string-into-file (format nil "#!/bin/sh~%~a~%" script) path :if-exists :supersede)
    (sb-posix:chmod path #o755)
    path))

(defun formatting-done-p ()
  "True when no formatter is at work."
  (notany #'tuatara.lsp::format-job-p tuatara.runtime:*jobs*))

(define-test (lsp format-buffer)
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (with-test-directory (dir)
        (let* ((formatter (stand-in-formatter dir))
               (file (namestring (merge-pathnames "a.py" dir)))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*language-formatters* (list (list 'python formatter))))
          (alexandria:write-string-into-file (format nil "keep = 1~%x  =   2~%keep = 3~%") file)
          ;; laid out by the formatter: only the line that differs replaced, point kept on its text, one undo
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                       "M-> C-p"
                                       "M-x f o r m a t - b u f f e r RET"
                                       (list :until #'formatting-done-p) (list :wait 0.1)))
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "a.py formatted by fmt.sh, 1 place changed"))
            (let ((buffer (tuatara.buffer:find-buffer "a.py")))
              (is string= (format nil "keep = 1~%x = 2~%keep = 3~%") (tuatara.buffer:buffer-string buffer))
              (is = (search "keep = 3" (tuatara.buffer:buffer-string buffer)) (tuatara.buffer:buffer-point buffer))
              (tuatara.buffer:kill-buffer buffer)))
          ;; formatted before each save, when its language is named
          (let ((tuatara-user:*format-on-save* '(python)))
            (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                     "M-> x SPC SPC SPC = SPC SPC 4"
                                     "C-x C-s"
                                     (list :until #'formatting-done-p) (list :wait 0.3)))
            (is string= (format nil "keep = 1~%x = 2~%keep = 3~%x = 4") (alexandria:read-file-into-string file))
            (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer))))
          ;; a formatter that fails changes nothing, and says what it said
          (let ((tuatara-user:*language-formatters* (list (list 'python
                                                                (stand-in-formatter dir
                                                                                    :script "echo bad >&2; exit 3")))))
            (multiple-value-bind (f editor)
                (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                         "M-x f o r m a t - b u f f e r RET"
                                         (list :until #'formatting-done-p) (list :wait 0.1)))
              (declare (ignore editor))
              (true (tuatara.frontend.fake:fake-frame-showing f "fmt.sh could not format a.py: bad"))
              (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer)))))
          ;; a formatter that gives nothing back, or what is not text, changes nothing, said so
          (loop for (script words) in '(("cat >/dev/null" "it gave nothing back")
                                        ("cat >/dev/null; printf '\\377\\376x'" "is not text"))
                do (let ((tuatara-user:*language-formatters* (list (list 'python
                                                                         (stand-in-formatter dir :script script)))))
                     (multiple-value-bind (f editor)
                         (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                                  "M-x f o r m a t - b u f f e r RET"
                                                  (list :until #'formatting-done-p) (list :wait 0.1))
                                            :width 200)
                       (declare (ignore editor))
                       (true (tuatara.frontend.fake:fake-frame-showing f words) "~a" script)
                       (let ((buffer (tuatara.buffer:find-buffer "a.py")))
                         (is string= (alexandria:read-file-into-string file) (tuatara.buffer:buffer-string buffer))
                         (tuatara.buffer:kill-buffer buffer)))))
          ;; opened safely: never given to a formatter
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-u C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                       "M-x f o r m a t - b u f f e r RET"))
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "a.py is opened safely: not formatted"))
            (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer))))))))

(define-test (lsp usual-formatter-installed)
  ;; a language whose usual formatter is installed is laid out by it: shfmt for a shell script
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (with-test-directory (dir)
        (let ((bin (merge-pathnames "bin/" dir))
              (file (namestring (merge-pathnames "a.sh" dir)))
              (path (sb-posix:getenv "PATH"))
              (tuatara.defaults::*modal-editing* nil))
          (ensure-directories-exist bin)
          (stand-in-formatter bin :name "shfmt")
          (alexandria:write-string-into-file (format nil "echo  hi~%") file)
          (unwind-protect
               (progn
                 (sb-posix:setenv "PATH" (format nil "~a:~a" (namestring bin) path) 1)
                 (multiple-value-bind (f editor)
                     (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                              "M-x f o r m a t - b u f f e r RET"
                                              (list :until #'formatting-done-p) (list :wait 0.1)))
                   (declare (ignore editor))
                   (true (tuatara.frontend.fake:fake-frame-showing f "a.sh formatted by shfmt, 1 place changed"))
                   (is string= (format nil "echo hi~%")
                       (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "a.sh")))))
            (sb-posix:setenv "PATH" path 1)
            (let ((buffer (tuatara.buffer:find-buffer "a.sh"))) (when buffer (tuatara.buffer:kill-buffer buffer))))))))

(define-test (lsp format-by-indentation)
  ;; no formatter: the lines indented as the mode indents them
  (let ((tuatara-user:*language-formatters* '((lisp))))
    (multiple-value-bind (f editor)
        (run-keys "M-x l i s p - m o d e RET M-x f o r m a t - b u f f e r RET"
                  :text (format nil "(defun f ()~%1)")
                  :width 120)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "indented by Tuatara"))
      (is string= (format nil "(defun f ()~%  1)")
          (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*scratch*"))))))

(define-test (lsp format-work-off-the-editor-thread)
  ;; the text given to a formatter, and the lines that differ in what it gives back, are worked out
  ;; on the job's thread, not the editor's; a text larger than a formatter is given is refused
  (with-test-directory (dir)
    (let* ((formatter (stand-in-formatter dir))
           (file (namestring (merge-pathnames "a.py" dir)))
           (editor-thread sb-thread:*current-thread*)
           (starting nil)
           (on-editor '())
           (on-job '())
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*format-in-sandbox* nil)
           (tuatara-user:*language-formatters* (list (list 'python formatter))))
      (alexandria:write-string-into-file (format nil "keep = 1~%x  =   2~%keep = 3~%") file)
      (flet ((note (name)
               (lambda (function &rest arguments)
                 (when (or (eq name 'tuatara.defaults::rope-line-hashes) starting)
                   (if (eq sb-thread:*current-thread* editor-thread) (push name on-editor) (push name on-job)))
                 (apply function arguments))))
        (sb-int:encapsulate 'tuatara.defaults::rope-line-hashes 'format-threads
                            (note 'tuatara.defaults::rope-line-hashes))
        (sb-int:encapsulate 'tuatara.text:rope-octets 'format-threads (note 'tuatara.text:rope-octets))
        (sb-int:encapsulate 'tuatara.lsp::start-formatting 'format-threads
                            (lambda (function &rest arguments)
                              (setf starting t)
                              (unwind-protect (apply function arguments) (setf starting nil)))))
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        "M-x f o r m a t - b u f f e r RET"
                                        (list :until #'formatting-done-p) (list :wait 0.1)))
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "a.py formatted by fmt.sh, 1 place changed"))
             (false on-editor)
             (true (member 'tuatara.defaults::rope-line-hashes on-job)))
        (dolist (name '(tuatara.defaults::rope-line-hashes tuatara.text:rope-octets tuatara.lsp::start-formatting))
          (sb-int:unencapsulate name 'format-threads))
        (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer))))
      (let ((tuatara.lsp::*lsp-largest-document* 10))
        (multiple-value-bind (f editor)
            (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                     "M-x f o r m a t - b u f f e r RET")
                               :width 120)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "a.py is larger than a formatter is given"))
          (true (formatting-done-p))
          (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer))))))))

(define-test (lsp saved-once-while-a-server-formats)
  ;; a save asked for while a save's formatting by a language server is awaited waits for it, as it does for a
  ;; formatter's, and starts no second formatting
  (with-test-buffer (buffer "*format waiting*" :text "x")
    (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::formats-asked) 1)
    (tuatara.lsp::put-off-save buffer)
    (is eq :later (tuatara.lsp::format-before-save buffer))
    ;; one that asks for no more than the one waiting is that one
    (is = 1 (length (tuatara.buffer:buffer-local buffer 'tuatara.lsp::waiting-saves)))
    ;; forgotten as the servers end: those waiting for it are told
    (let* ((given-up '())
           (tuatara.defaults::*save-given-up-functions* (list (lambda (buffer) (push buffer given-up)))))
      (tuatara.lsp::forget-waiting-saves)
      (is equal (list buffer) given-up))))

(define-test (lsp format-refused)
  ;; an encrypted file's text is kept from other programs: never a formatter's
  (let ((buffer (tuatara.buffer:make-buffer "secret-format.py")))
    (unwind-protect
         (progn (false (tuatara.lsp::outside-program-refusal buffer))
                (setf (tuatara.buffer:buffer-local buffer :plaintext) t)
                (true (search "encrypted" (tuatara.lsp::outside-program-refusal buffer))))
      (tuatara.buffer:kill-buffer buffer))))

(defun stand-in-server-setting (log)
  "*LANGUAGE-SERVERS* naming the tests' stand-in language server for Python, writing what it is told to LOG."
  (list (list 'python
              (list "python3"
                    (namestring (merge-pathnames "test/stand-in-language-server.py"
                                                 (asdf:system-source-directory :tuatara)))
                    (namestring log)))))

(defun told (log)
  "What the stand-in language server was told, the methods in order."
  (if (probe-file log) (uiop:read-file-lines log) '()))

(define-test (lsp diagnostics-from-a-server)
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "a.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*typing-pause* 0.05))
      (alexandria:write-string-into-file (format nil "x = 1~%y = bad~%") file)
      (unwind-protect
           (progn
             ;; a project in an untrusted directory: its file opened safely, no server started
             (let ((tuatara-user:*untrusted-directories* (list (namestring dir))))
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) (list :wait 0.3))
                                  :width 140)
               (true (tuatara.io:safe-visit-p (tuatara.buffer:find-buffer "a.py")))
               (false (told log))
               (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "a.py")))
             ;; trusted: started as the file opens, what it finds underlined, marked beside the line, counted
             (let ((tuatara-user:*untrusted-directories* '())
                   (seen nil) (text nil))
               (multiple-value-bind (f editor)
                   (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                            (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "a.py")))
                                                                      (and b (tuatara.lsp::buffer-diagnostics b)))))
                                            "M-> m e h"
                                            (list :until (lambda () (= 2 (length (tuatara.lsp::buffer-diagnostics (tuatara.buffer:find-buffer "a.py"))))))
                                            "M-< M-x l s p - n e x t - d i a g n o s t i c RET" (list :wait 0.1)
                                            ;; what was found, kept before the session ends and its servers with it
                                            (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "a.py")))
                                                                      (setf seen (tuatara.lsp::buffer-diagnostics b)
                                                                            text (tuatara.buffer:buffer-string b))))))
                                      :width 140)
                 (declare (ignore editor))
                 (let ((buffer (tuatara.buffer:find-buffer "a.py")))
                   (is equal '(1 2) (mapcar #'tuatara.lsp::diagnostic-severity seen))
                   (is = (search "bad" text) (tuatara.lsp::diagnostic-start (first seen)))
                   ;; said in a box under the cursor
                   (true (tuatara.frontend.fake:fake-frame-showing f "Error (stand-in)"))
                   (true (tuatara.frontend.fake:fake-frame-showing f "bad found"))
                   (true (tuatara.frontend.fake:fake-frame-showing f "✘1 ⚠1"))
                   (true (tuatara.frontend.fake:fake-frame-showing f "E"))
                   (tuatara.buffer:kill-buffer buffer)))
               (true (member "initialize" (told log) :test #'string=))
               (true (member "textDocument/didChange" (told log) :test #'string=))
               (true (member "textDocument/didClose" (told log) :test #'string=))))
           ;; opened safely: never given to a server
           (let ((tuatara-user:*untrusted-directories* '())
                 (before (count "textDocument/didOpen" (told log) :test #'string=)))
             (auto-save-session (list (format nil "C-u C-x C-f C-a C-k ~a RET" (rimu-typed file)) (list :wait 0.3)))
             (let ((buffer (tuatara.buffer:find-buffer "a.py")))
               (false (tuatara.lsp::buffer-servers buffer))
               (tuatara.buffer:kill-buffer buffer))
             (is = before (count "textDocument/didOpen" (told log) :test #'string=) "no new document opened"))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp what-servers-do)
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "b.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*language-formatters* '((python)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (tuatara-user:*lsp-idle-delay* 0.1)
           (seen '()))
      (alexandria:write-string-into-file (format nil "def add(a, b):~%    return a  +  b~%~%total = add(1, 2)~%bad = 0~%") file)
      (flet ((note (key)
               ;; what the buffer and point are now, kept before the session ends
               (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "b.py")))
                                         (push (list key
                                                     (tuatara.buffer:buffer-string b)
                                                     (tuatara.buffer:buffer-point b)) seen)
                                         t))))
             (ready () (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "b.py")))
                                                 (and b (tuatara.lsp::buffer-diagnostics b))))))
             (typed (command) (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string command))))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (auto-save-session
                  (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) (ready)
                        ;; on add in its use: its definition, its uses, what it is
                        "M-< C-n C-n C-n C-f C-f C-f C-f C-f C-f C-f C-f C-f" (list :wait 0.3)
                        (typed "xref-find-definitions")
                        (list :until (lambda ()
                                       (= 4 (tuatara.buffer:buffer-point (tuatara.buffer:find-buffer "b.py")))))
                        (note :definition)
                        "C-x b b . p y RET M-< C-n C-n C-n C-f C-f C-f C-f C-f C-f C-f C-f C-f"
                        (typed "lsp-find-references") (list :wait 0.2) "q"
                        (typed "lsp-describe-thing-at-point") (list :wait 0.2)
                        ;; the call's parameters said as the cursor rests in it
                        "C-f C-f C-f C-f C-f C-f" (list :wait 0.5)
                        ;; out of a call: what the thing is
                        "M-< C-n C-f C-f C-f C-f" (list :wait 0.5)
                        ;; completed from the server's words
                        "M-> t o" (typed "completion-at-point") (list :wait 0.3) (note :completed)
                        ;; renamed everywhere
                        "M-< C-n C-n C-n" (typed "lsp-rename") "C-a C-k s u m RET" (list :wait 0.3) (note :renamed)
                        ;; the files it changed saved, asked once
                        "C-x s" "y" (list :wait 0.3)
                        ;; laid out by the server, there being no formatter
                        (typed "format-buffer") (list :wait 0.5) (note :formatted)
                        ;; the server's fix for what it found
                        "M-< C-s b a d RET"
                        (typed "lsp-code-actions")
                        (list :wait 0.3)
                        "RET"
                        (list :wait 0.3)
                        (note :fixed))
                  :width 150 :height 30)
               (declare (ignore editor))
               (flet ((at (key) (rest (assoc key seen))))
                 (is = 4 (second (at :definition)) "at add in its definition")
                 (true (tuatara.frontend.fake:fake-frame-showing f "add(a, b)  — b"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "return: int"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "add: int"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "A number of the stand-in."))
                 (false (tuatara.frontend.fake:fake-frame-showing f "```"))
                 (true (search (format nil "bad = 0~%total") (first (at :completed))))
                 (true (search "sum = add(1, 2)" (first (at :renamed))))
                 (true (search (format nil "~%sum") (first (at :renamed))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Save the changed file b.py?"))
                 (true (search "return a + b" (first (at :formatted))))
                 (true (search "good = 0" (first (at :fixed))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Renamed in 1 file; not saved"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "b.py formatted by python3"))))
          (tuatara.lsp::lsp-stop-all))))))

(define-test (lsp inlay-hints)
  ;; a server's hints shown faint within the code, never text of the buffer, asked for again after typing
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "c.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (text nil))
      (alexandria:write-string-into-file (format nil "total = 1~%") file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "c.py")))
                                                                  (and b (tuatara.buffer:buffer-local b 'tuatara.lsp::lsp-hints)))))
                                        (list :wait 0.1)
                                        "M-> c o u n t SPC = SPC 2"
                                        (list :until (lambda () (= 2 (length (buffer-hints (tuatara.buffer:find-buffer "c.py"))))))
                                        (list :wait 0.1)
                                        (list :until (lambda () (setf text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "c.py"))))))
                                  :width 100)
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "total: int = 1"))
             (true (tuatara.frontend.fake:fake-frame-showing f "count: int = 2"))
             (is string= (format nil "total = 1~%count = 2") text))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp source-blocks-of-a-note)
  ;; a note's Python blocks seen by a Python server as one document: what it finds and hints at shown in the note
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "n.org" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (text (format nil "#+title: Blocks~%~%#+begin_src python~%  x = bad~%  ,* kept~%#+end_src~%~%Words, bad ones too.~%~%#+begin_src python~%  y = meh~%#+end_src~%"))
           (seen nil) (hints nil) (shadow nil))
      (alexandria:write-string-into-file text file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "n.org")))
                                                                  (and b
                                                                       (= 2
                                                                          (length (tuatara.lsp::buffer-diagnostics b)))
                                                                       (buffer-hints b)))))
                                        (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "n.org")))
                                                                  (setf seen (tuatara.lsp::buffer-diagnostics b)
                                                                        hints (buffer-hints b)
                                                                        shadow (tuatara.lsp::org-blocks-shadow
                                                                                b (tuatara.defaults::find-language 'python)))))))
                                  :width 100 :height 20)
             (declare (ignore editor))
             ;; the code, line for line, its indentation and Org's comma left out
             (is string= (format nil "~%~%~%x = bad~%* kept~%~%~%~%~%~%y = meh~%~%") shadow)
             ;; found in the code only, at its place in the note: not the "bad" of the prose
             (is equal (list (search "bad" text) (search "meh" text)) (mapcar #'tuatara.lsp::diagnostic-start seen))
             (is equal '(1 2) (mapcar #'tuatara.lsp::diagnostic-severity seen))
             ;; a hint after each name given a value, within the note
             (is equal (list (+ 1 (search "x = bad" text)) (+ 1 (search "y = meh" text))) (mapcar #'car hints))
             (true (tuatara.frontend.fake:fake-frame-showing f "x: int = bad")))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp block-changes-sent-as-ranges)
  ;; typing in a note's Python block sends its server what changed in the block's code, not the
  ;; whole document again; what it finds then stands where the note has it
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "r.org" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (text (format nil "* Notes~%~%#+begin_src python~%  x = 1~%#+end_src~%~%Prose.~%~%#+begin_src python~%  y = meh~%#+end_src~%"))
           (seen nil) (now nil))
      (alexandria:write-string-into-file text file)
      (flet ((buffer () (tuatara.buffer:find-buffer "r.org")))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until
                                            (lambda ()
                                              (and (buffer) (= 1 (length (tuatara.lsp::buffer-diagnostics (buffer)))))))
                                      ;; the first block's line: x = 1 made x = 1 + bad
                                      "M-< C-n C-n C-n C-e SPC + SPC b a d"
                                      (list :until
                                            (lambda () (= 2 (length (tuatara.lsp::buffer-diagnostics (buffer))))))
                                      (list :until (lambda () (setf seen (tuatara.lsp::buffer-diagnostics (buffer))
                                                                    now (tuatara.buffer:buffer-string (buffer))))))
                                :width 100 :height 20)
          (tuatara.lsp::lsp-stop-all))
        (is equal (list (search "bad" now) (search "meh" now)) (mapcar #'tuatara.lsp::diagnostic-start seen))
        (true (member "ranges" (told log) :test #'string=))
        (false (member "whole" (told log) :test #'string=))))))

(define-test (lsp context-keys)
  ;; C-c in code: the language server's keys, named; in a list: its own keys too; the terminal's C-c its program's
  (multiple-value-bind (f editor) (run-keys "M-x r u s t - m o d e RET C-c" :width 120 :height 24)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "d definition"))
    (true (tuatara.frontend.fake:fake-frame-showing f "R rename")))
  (let ((buffers (tuatara.defaults::mode-keymap 'tuatara.defaults::buffers-mode)))
    (is eq 'tuatara.defaults::list-mark-entry
        (tuatara.command:lookup-key buffers (tuatara.frontend:parse-key-sequence "C-c m")))
    (is eq 'tuatara.defaults::list-execute
        (tuatara.command:lookup-key buffers (tuatara.frontend:parse-key-sequence "C-c x"))))
  (let ((rimu tuatara.defaults::*rimu-keymap*))
    ;; x is under C-c too, as every letter is
    (is eq 'tuatara.defaults::list-execute
        (tuatara.command:lookup-key rimu (tuatara.frontend:parse-key-sequence "C-c x")))
    (true (tuatara.command:lookup-key rimu (tuatara.frontend:parse-key-sequence "C-c m"))))
  (true (member (tuatara.command:lookup-key (tuatara.defaults::mode-keymap 'tuatara.terminal-emulator:terminal-mode)
                                            (tuatara.frontend:parse-key-sequence "C-c q"))
                '(nil :undefined))))

(define-test (lsp places-follow-the-text)
  ;; typed before what a server marked, and not yet sent: the marks move with the text, none hidden
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "d.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 60)
           (tuatara-user:*lsp-idle-delay* 60)
           (seen nil) (hints nil) (text nil))
      (alexandria:write-string-into-file (format nil "x = 1~%y = bad~%") file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "d.py")))
                                                                  (and b (tuatara.lsp::buffer-diagnostics b)
                                                                       (= 2 (length (buffer-hints b)))))))
                                        "M-< x x x" (list :wait 0.1)
                                        (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "d.py")))
                                                                  (setf seen (tuatara.lsp::buffer-diagnostics b)
                                                                        hints (buffer-hints b)
                                                                        text (tuatara.buffer:buffer-string b))))))
                                  :width 100)
             (declare (ignore editor))
             (is string= (format nil "xxxx = 1~%y = bad~%") text)
             (is = (search "bad" text) (tuatara.lsp::diagnostic-start (first seen)))
             (is equal (list 4 (1+ (search "y =" text))) (mapcar #'car hints))
             (true (tuatara.frontend.fake:fake-frame-showing f "xxxx: int = 1")))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp calls-symbols-and-colours)
  ;; who calls a function, what it calls, a project's names, and the code coloured as the server sees it
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "e.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (tuatara-user:*lsp-semantic-tokens* t)
           (tokens nil) (point nil))
      (alexandria:write-string-into-file (format nil "def add(a, b):~%    return a + b~%~%def twice(x):~%    return add(x, x)~%~%print(twice(2))~%") file)
      (flet ((typed (command) (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string command))))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "e.py")))
                                                                    (and b (tuatara.buffer:buffer-local b 'tuatara.lsp::lsp-tokens)))))
                                          (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "e.py")))
                                                                    (setf tokens (loop for (nil . placed) in (tuatara.buffer:buffer-local b 'tuatara.lsp::lsp-tokens)
                                                                                       append (coerce (tuatara.lsp::placed-items-now placed b) 'list))))))
                                          ;; on add: where it is called from
                                          "M-< C-f C-f C-f C-f" (typed "lsp-incoming-calls") (list :wait 0.3) "q"
                                          ;; on twice: what it calls
                                          "C-x b e . p y RET M-< C-n C-n C-n C-f C-f C-f C-f"
                                          (typed "lsp-outgoing-calls")
                                          (list :wait 0.3)
                                          "q"
                                          ;; a name of the project, gone to
                                          "C-x b e . p y RET"
                                          (typed "lsp-find-symbol")
                                          "a d d RET"
                                          (list :wait 0.2)
                                          "RET"
                                          (list :wait 0.2)
                                          (list :until (lambda () (setf point (tuatara.buffer:buffer-point (tuatara.buffer:find-buffer "e.py"))))))
                                    :width 120 :height 30)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "5: return add(x, x)"))
               (true (tuatara.frontend.fake:fake-frame-showing f "1: def add(a, b):"))
               (is = 4 point "at add's definition")
               (true (member '(4 7 :function) tokens :test #'equal))
               (true (member '(8 9 :variable) tokens :test #'equal)))
          (tuatara.lsp::lsp-stop-all))))))

(define-test (lsp uses-outline-and-progress)
  ;; the name the cursor rests on and its uses lit, the file's names in the outline, the server's work as a job
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "f.py" dir)))
           (text (format nil "def add(a, b):~%    total = a + b~%    return total~%~%print(add(1, 2))~%"))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (tuatara-user:*lsp-idle-delay* 0.1)
           (lit nil) (point nil) (working :unknown))
      (alexandria:write-string-into-file text file)
      (flet ((typed (command) (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string command)))
             (buffer () (tuatara.buffer:find-buffer "f.py")))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (list :until
                                                (lambda ()
                                                  (tuatara.lsp::server-work (tuatara.lsp::buffer-servers (buffer)))))
                                          (list :wait 0.1)
                                          (typed "jobs-manager") (list :wait 0.1) "q"
                                          ;; resting on total: its uses lit
                                          "C-x b f . p y RET M-< C-n C-f C-f C-f C-f C-f"
                                          (list :until
                                                (lambda ()
                                                  (tuatara.buffer:buffer-local (buffer)
                                                                               'tuatara.lsp::lsp-symbol-highlights)))
                                          (list :until (lambda () (setf lit (map 'list (lambda (h) (subseq h 0 2))
                                                                                    (tuatara.lsp::placed-items-now
                                                                                     (tuatara.buffer:buffer-local (buffer) 'tuatara.lsp::lsp-symbol-highlights)
                                                                                     (buffer))))))
                                          ;; the outline: the server's names, total among add's
                                          "M-<" "M-g o" (list :wait 0.2) "t o t a l RET" (list :wait 0.1)
                                          (list :until (lambda () (setf point (tuatara.buffer:buffer-point (buffer)))))
                                          ;; typed: the server's indexing over
                                          "M-> x" (list :until (lambda () (null (tuatara.lsp::server-work (tuatara.lsp::buffer-servers (buffer))))))
                                          (list :until (lambda () (setf working (tuatara.lsp::server-work (tuatara.lsp::buffer-servers (buffer)))) t)))
                                    :width 120 :height 30)
               (declare (ignore editor))
               (true (processing-shown f))
               (true (tuatara.frontend.fake:fake-frame-showing f "Indexing"))
               (is equal (list (list (search "total" text) (+ 5 (search "total" text)))
                               (list (search "total" text :from-end t) (+ 5 (search "total" text :from-end t))))
                   lit)
               (true (tuatara.frontend.fake:fake-frame-showing f "def add(a, b):"))
               (is = (search "total" text) point)
               (false working))
          (tuatara.lsp::lsp-stop-all))))))

(define-test (lsp diagnostics-style)
  ;; the marks of what servers find: wavy as standard, dotted, a line, or a ground of their colour
  (let ((tuatara.display:*user-face-settings* tuatara.display:*user-face-settings*)
        (tuatara.lsp::*diagnostics-style-shown* :wave))
    (unwind-protect
         (progn
           (let ((tuatara-user:*lsp-diagnostics-style* :dotted))
             (tuatara.lsp::show-diagnostics-style)
             (is eq :dotted (tuatara.display:face-attribute :diagnostic-error :underline))
             (is eq :diagnostic-error (tuatara.lsp::diagnostic-face 1)))
           (let ((tuatara-user:*lsp-diagnostics-style* :line))
             (tuatara.lsp::show-diagnostics-style)
             (is eq t (tuatara.display:face-attribute :diagnostic-warning :underline)))
           (let ((tuatara-user:*lsp-diagnostics-style* :background))
             (is eq :diagnostic-error-ground (tuatara.lsp::diagnostic-face 1))
             (is eq :diagnostic-hint-ground (tuatara.lsp::diagnostic-face 4))))
      ;; as standard again: errors wavy, hints dotted
      (let ((tuatara-user:*lsp-diagnostics-style* :wave))
        (tuatara.lsp::show-diagnostics-style)
        (is eq :wave (tuatara.display:face-attribute :diagnostic-error :underline))
        (is eq :dotted (tuatara.display:face-attribute :diagnostic-hint :underline))))))

(define-test (lsp languages-on-and-off)
  ;; servers for every language, for those named alone, or for all but those named
  (let ((python (tuatara.defaults::find-language 'python))
        (rust (tuatara.defaults::find-language 'rust)))
    (let ((tuatara-user:*lsp-languages* t))
      (true (tuatara.lsp::lsp-language-on-p python)))
    (let ((tuatara-user:*lsp-languages* '(rust go)))
      (true (tuatara.lsp::lsp-language-on-p rust))
      (false (tuatara.lsp::lsp-language-on-p python)))
    (let ((tuatara-user:*lsp-languages* '(:not python)))
      (true (tuatara.lsp::lsp-language-on-p rust))
      (false (tuatara.lsp::lsp-language-on-p python))))
  ;; a file of a language left out: never given to a server, M-x lsp says why
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "g.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*lsp-languages* '(:not python)))
      (alexandria:write-string-into-file (format nil "x = bad~%") file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) (list :wait 0.3)
                                        "C-c L" (list :wait 0.1))
                                  :width 120)
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "Language servers are off for python (*lsp-languages*)"))
             (false (told log)))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp implementations-types-imports-and-events)
  ;; C-c I a name's implementations, C-c T its type, C-c o the imports in order, M-x lsp-events what was said
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "h.py" dir)))
           (text (format nil "import sys~%import abc~%~%class Shape:~%    def area(self):~%        return 0~%~%class Square(Shape):~%    def area(self):~%        return 4~%~%s = Square()~%"))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (typed nil) (organised nil) (events nil))
      (alexandria:write-string-into-file text file)
      (flet ((buffer () (tuatara.buffer:find-buffer "h.py")))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (list :until (lambda () (tuatara.lsp::buffer-servers (buffer))))
                                          (list :wait 0.2)
                                          ;; on area: its two implementations, listed
                                          "M-< C-n C-n C-n C-n C-f C-f C-f C-f C-f C-f C-f C-f C-f"
                                          "C-c I"
                                          (list :wait 0.3)
                                          "q"
                                          ;; on s: the type's definition, gone to
                                          "C-x b h . p y RET M->" "C-p C-a" "C-c T" (list :wait 0.3)
                                          (list :until (lambda () (setf typed (tuatara.buffer:buffer-point (buffer)))))
                                          ;; the imports in order
                                          "C-c o" (list :wait 0.3)
                                          (list :until
                                                (lambda () (setf organised (tuatara.buffer:buffer-string (buffer)))))
                                          "M-x l s p - e v e n t s RET" (list :wait 0.2)
                                          (list :until (lambda () (setf events (tuatara.buffer:buffer-string
                                                                                (tuatara.buffer:find-buffer "*Language server events*"))))))
                                    :width 120 :height 30)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "5: def area(self):"))
               (true (tuatara.frontend.fake:fake-frame-showing f "9: def area(self):"))
               (is = (search "Shape:" text) typed)
               (true (uiop:string-prefix-p (format nil "import abc~%import sys~%") organised))
               (true (tuatara.frontend.fake:fake-frame-showing f "→ {\"jsonrpc\":\"2.0\""))
               (true (search "→ {\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\"" events)))
          (tuatara.lsp::lsp-stop-all))))))

(define-test (lsp only-changes-sent)
  ;; typed, deleted and joined lines go to a server that takes them as ranges, never the whole text,
  ;; and what it finds stands where the text has it
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "i.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (seen nil) (text nil))
      (alexandria:write-string-into-file (format nil "x = 1~%y = 2~%z = bad~%") file)
      (flet ((buffer () (tuatara.buffer:find-buffer "i.py")))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until (lambda () (tuatara.lsp::buffer-diagnostics (buffer))))
                                      ;; letters of two octets, a line joined to the one before, a word deleted
                                      "M-< é é SPC"
                                      (list :wait 0.2)
                                      "C-n C-a DEL"
                                      (list :wait 0.2)
                                      "M-> C-p C-e DEL DEL DEL m e h"
                                      (list :wait 0.3)
                                      (list :until (lambda () (let ((d (tuatara.lsp::buffer-diagnostics (buffer))))
                                                                (and d (= 1 (length d)) (= 2 (tuatara.lsp::diagnostic-severity (first d)))))))
                                      (list :until (lambda () (setf seen (tuatara.lsp::buffer-diagnostics (buffer))
                                                                    text (tuatara.buffer:buffer-string (buffer))))))
                                :width 100)
          (tuatara.lsp::lsp-stop-all))
        (is string= (format nil "éé x = 1y = 2~%z = meh~%") text)
        (is = (length (tuatara.text:string-octets (subseq text 0 (search "meh" text))))
            (tuatara.lsp::diagnostic-start (first seen)))
        (true (member "ranges" (told log) :test #'string=))
        (false (member "whole" (told log) :test #'string=))))))

(define-test (lsp changes-reach-a-server-before-another-opens)
  ;; changes not yet sent to one server reach it when a second opens the file, not lost to it
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((first-log (merge-pathnames "first.log" dir))
           (second-log (merge-pathnames "second.log" dir))
           (script (namestring (merge-pathnames "test/stand-in-language-server.py"
                                                (asdf:system-source-directory :tuatara))))
           (file (namestring (merge-pathnames "two.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers*
             (list (list 'python (list "python3" script (namestring first-log))
                         (list "env" "STAND_IN_SLOW_START=1" "python3" script (namestring second-log)))))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 4)
           ;; nothing asked of the server where the cursor rests, which would send the change
           (tuatara-user:*lsp-idle-delay* 30)
           (seen nil))
      (alexandria:write-string-into-file (format nil "x = 1~%") file)
      (flet ((buffer () (tuatara.buffer:find-buffer "two.py")))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until
                                            (lambda ()
                                              (member "textDocument/didOpen" (told first-log) :test #'string=)))
                                      "M-> y SPC = SPC b a d"
                                      (list :until
                                            (lambda ()
                                              (member "textDocument/didOpen" (told second-log) :test #'string=)))
                                      (list :until
                                            (lambda () (= 2 (length (tuatara.lsp::buffer-diagnostics (buffer))))))
                                      (list :until
                                            (lambda () (setf seen (tuatara.lsp::buffer-diagnostics (buffer))) t)))
                                :width 100)
          (tuatara.lsp::lsp-stop-all)
          (when (buffer) (tuatara.buffer:kill-buffer (buffer))))
        (true (member "textDocument/didOpen" (told second-log) :test #'string=))
        (true (member "ranges" (told first-log) :test #'string=))
        (is equal '("bad found" "bad found") (mapcar #'tuatara.lsp::diagnostic-message seen))))))

(define-test (lsp diagnostics-asked-for)
  ;; a server that gives some of what it finds only when asked: asked after each change, kept beside what it sends
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "l.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (kinds nil))
      (alexandria:write-string-into-file (format nil "x = bad~%") file)
      (flet ((buffer () (tuatara.buffer:find-buffer "l.py")))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until (lambda () (tuatara.lsp::buffer-diagnostics (buffer))))
                                      "M-> u g h"
                                      (list :until
                                            (lambda () (= 2 (length (tuatara.lsp::buffer-diagnostics (buffer))))))
                                      (list :until (lambda () (setf kinds (mapcar #'tuatara.lsp::diagnostic-severity
                                                                                  (tuatara.lsp::buffer-diagnostics (buffer)))))))
                                :width 100)
          (tuatara.lsp::lsp-stop-all))
        (is equal '(1 3) kinds)
        (true (member "textDocument/diagnostic" (told log) :test #'string=))))))

(defun found-on-save (buffer)
  "What BUFFER's servers found in it, each (MESSAGE START), in order of place."
  (mapcar (lambda (d) (list (tuatara.lsp::diagnostic-message d) (tuatara.lsp::diagnostic-start d)))
          (tuatara.lsp::buffer-diagnostics buffer)))

(define-test (lsp saved-at-once-checked-in-its-text)
  ;; saved before the change was due to be sent: it is sent before the save is told, so what the
  ;; check of the file saved finds is where the text has it, not a line below
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "saved.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 4)
           (seen nil) (text nil))
      (alexandria:write-string-into-file (format nil "a = 1~%b = oops~%") file)
      (flet ((buffer () (tuatara.buffer:find-buffer "saved.py")))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until
                                            (lambda () (member "textDocument/didOpen" (told log) :test #'string=)))
                                      "M-< n e w SPC = SPC 0 RET C-x C-s"
                                      (list :until
                                            (lambda () (assoc "oops found" (found-on-save (buffer)) :test #'string=)))
                                      (list :until (lambda () (setf seen (found-on-save (buffer))
                                                                    text (tuatara.buffer:buffer-string (buffer))))))
                                :width 100)
          (tuatara.lsp::lsp-stop-all)
          (when (buffer) (tuatara.buffer:kill-buffer (buffer))))
        (is equal (list (list "oops found" (search "oops" text))) seen)
        (let ((told (told log)))
          (true (< (position "textDocument/didChange" told :test #'string=)
                   (position "textDocument/didSave" told :test #'string=))
                "~a" told))))))

(define-test (lsp diagnostics-of-an-older-text-taken)
  ;; what a server found in a text older than the one last sent is taken all the same, put
  ;; where that text had it and moved on: the error of a line deleted and saved goes, though
  ;; more was typed before the check of the save was said
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "older.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.1)
           (first-seen nil) (seen :none))
      (alexandria:write-string-into-file (format nil "a = 1~%b = oops~%") file)
      (flet ((buffer () (tuatara.buffer:find-buffer "older.py"))
             (checks () (count "checked" (told log) :test #'string=)))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until
                                            (lambda () (member "textDocument/didOpen" (told log) :test #'string=)))
                                      "M-> c SPC = SPC 2 C-x C-s"
                                      (list :until (lambda () (setf first-seen (found-on-save (buffer)))))
                                      ;; the line deleted and saved at once, then more typed and sent
                                      "M-< C-n C-a C-k C-k C-x C-s M-> z"
                                      (list :until (lambda () (= 2 (checks))))
                                      (list :wait 0.5)
                                      (list :until (lambda () (setf seen (found-on-save (buffer))) t)))
                                :width 100)
          (tuatara.lsp::lsp-stop-all)
          (when (buffer) (tuatara.buffer:kill-buffer (buffer))))
        (is equal '("oops found") (mapcar #'first first-seen))
        (is equal '() seen)))))

(define-test (lsp format-endings-said)
  ;; a server's formatting that changes nothing says why, each way in its own words: its failure
  ;; in short, no answer in time, nothing to change; and with no server, why it was only indented
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*language-formatters* '((python)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*format-seconds* 1))
      (unwind-protect
           (loop for (name text words) in '(("fails.py"
                                             "x = unformattable"
                                             "python3 could not format fails.py: Failed to spawn rustfmt")
                                            ("slow.py" "x = slowformat" "python3 could not format slow.py: no answer within 1 second (*format-seconds*)")
                                            ("done.py" "x = 1" "done.py formatted by python3: it was laid out already"))
                 for opened from 1
                 do (let ((file (namestring (merge-pathnames name dir))))
                      (alexandria:write-string-into-file (format nil "~a~%" text) file)
                      (let ((f (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                                        (list :until
                                                              (lambda ()
                                                                (= opened
                                                                   (count "textDocument/didOpen"
                                                                          (told log)
                                                                          :test #'string=))))
                                                        "M-x f o r m a t - b u f f e r RET"
                                                        (list :until (lambda () (search words (or (tuatara.command:editor-message tuatara.command::*editor*) ""))))
                                                        (list :wait 0.1))
                                                  :width 160)))
                        (true (tuatara.frontend.fake:fake-frame-showing f words) "~a" name)
                        (is string= (format nil "~a~%" text)
                            (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer name)))
                        (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer name)))))
        (tuatara.lsp::lsp-stop-all))
      ;; no server: indented, and why said
      (let ((tuatara-user:*language-servers* '()))
        (multiple-value-bind (f editor)
            (run-keys "M-x p y t h o n - m o d e RET M-x f o r m a t - b u f f e r RET"
                      :text (format nil "x = 1~%")
                      :width 160)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "no formatter is known for it, and no language server formats it")))))))

(define-test (lsp failure-words-short)
  ;; why a question came to nothing, in one short way: a command line by its program alone,
  ;; other words as they are, the first line only, no answer in time with its setting
  (flet ((words (message) (tuatara.lsp::lsp-error-words (tuatara.text:json-object "message" message))))
    (is string= "Failed to spawn rustfmt"
        (words "Failed to spawn cd \"/x/src\" && RUSTUP_AUTO_INSTALL=\"0\" \"rustfmt\""))
    (is string= "Failed to spawn rustfmt" (words "Failed to spawn \"/usr/bin/rustfmt\" \"--edition\" \"2021\""))
    (is string= "unresolved import \"a/b\"" (words (format nil "unresolved import \"a/b\"~%more")))
    (is string= "it failed" (words ""))
    (is string= "no answer within 2 seconds (*lsp-wait*)" (tuatara.lsp::lsp-error-words :timeout :seconds 2))
    (is string= "no answer within 1 second (*format-seconds*)"
        (tuatara.lsp::lsp-error-words :timeout :seconds 1 :setting 'tuatara-user:*format-seconds*))
    (is string= "a key stopped the wait" (tuatara.lsp::lsp-error-words :stopped))
    (is string= "no answer within 0.5 seconds (*lsp-wait*)" (tuatara.lsp::lsp-error-words :timeout :seconds 1/2))
    (is string= "no answer within 3 seconds (*lsp-wait*)" (tuatara.lsp::lsp-error-words :timeout :seconds 3.0))
    ;; a formatter's error output: its first line that says anything
    (is string= "error: expected item"
        (tuatara.lsp::short-failure-words (format nil "~%error: expected item~% --> a.rs:1:1~%")))))

(define-test (lsp messages-waiting-past-a-second)
  ;; a reader kept waiting longer than its one-second look at whether the server stopped still holds the lock
  ;; when it looks, and goes on once the editor takes something in
  (let ((server (server-taking-changes :utf-16))
        (inbox tuatara.lsp::*lsp-inbox*)
        (most tuatara.lsp::*lsp-most-untaken*))
    (unwind-protect
         (progn
           (setf tuatara.lsp::*lsp-inbox* (sb-concurrency:make-queue)
                 tuatara.lsp::*lsp-most-untaken* 1000)
           (let ((reader (sb-thread:make-thread
                          (lambda ()
                            (handler-case
                                (progn (dotimes (i 2)
                                         (tuatara.lsp::lsp-receive server (tuatara.text:json-object "jsonrpc" "2.0")
                                                                   600))
                                       :done)
                              (error (e) (princ-to-string e)))))))
             (tuatara.runtime:wait-until (lambda () (plusp (sb-concurrency:queue-count tuatara.lsp::*lsp-inbox*))) 5)
             (sleep 2.5)
             (tuatara.lsp::lsp-take-in)
             (is equal :done (sb-thread:join-thread reader :timeout 5 :default nil))
             (tuatara.lsp::lsp-take-in)
             (is = 0 (tuatara.lsp::lsp-server-untaken server))))
      (setf tuatara.lsp::*lsp-inbox* inbox
            tuatara.lsp::*lsp-most-untaken* most))))

(define-test (lsp failure-words-of-a-long-line-short)
  ;; why a server failed, on one line of a megabyte, is said short
  (is = 300 (length (tuatara.lsp::short-failure-words (make-string 1000000 :initial-element #\x)))))

(define-test (lsp messages-taken-in-bounded)
  ;; what a server sends waits in a bounded room until the editor takes it in, a little at a time
  (let ((server (server-taking-changes :utf-16))
        (inbox tuatara.lsp::*lsp-inbox*)
        (most tuatara.lsp::*lsp-most-untaken*))
    (unwind-protect
         (progn
           (setf tuatara.lsp::*lsp-inbox* (sb-concurrency:make-queue)
                 tuatara.lsp::*lsp-most-untaken* 1000)
           (let ((reader (sb-thread:make-thread
                          (lambda ()
                            (dotimes (i 2)
                              (tuatara.lsp::lsp-receive server (tuatara.text:json-object "jsonrpc" "2.0") 600))
                            :done))))
             (tuatara.runtime:wait-until (lambda () (plusp (sb-concurrency:queue-count tuatara.lsp::*lsp-inbox*))) 5)
             (sleep 0.2)
             (is = 1 (sb-concurrency:queue-count tuatara.lsp::*lsp-inbox*) "the second waits")
             (tuatara.lsp::lsp-take-in)
             (is eq :done (sb-thread:join-thread reader :timeout 5 :default nil))
             (is = 1 (sb-concurrency:queue-count tuatara.lsp::*lsp-inbox*))
             (tuatara.lsp::lsp-take-in)))
      (setf tuatara.lsp::*lsp-inbox* inbox
            tuatara.lsp::*lsp-most-untaken* most)))
  (let ((server (server-taking-changes :utf-16))
        (tuatara.lsp::*lsp-inbox* (sb-concurrency:make-queue))
        (tuatara.lsp::*lsp-notification-functions* (make-hash-table :test 'equal)))
    (setf (gethash "tuatara/slow" tuatara.lsp::*lsp-notification-functions*)
          (lambda (server params) (declare (ignore server params)) (sleep 0.002)))
    (dotimes (i 100)
      (tuatara.lsp::lsp-arrive server :message (tuatara.text:json-object "method" "tuatara/slow")))
    (multiple-value-bind (taken left) (tuatara.lsp::lsp-take-in)
      (true (< taken 100) "~d taken at once" taken)
      (true left))
    (loop while (nth-value 1 (tuatara.lsp::lsp-take-in)))
    ;; each message slower than the time taking in may take: one at a time
    (setf (gethash "tuatara/slow" tuatara.lsp::*lsp-notification-functions*)
          (lambda (server params) (declare (ignore server params)) (sleep 0.02)))
    (dotimes (i 4)
      (tuatara.lsp::lsp-arrive server :message (tuatara.text:json-object "method" "tuatara/slow")))
    (is = 1 (tuatara.lsp::lsp-take-in))
    (loop while (nth-value 1 (tuatara.lsp::lsp-take-in)))))

(defun stand-in-server (name status &rest capabilities)
  "A language server named NAME of STATUS offering CAPABILITIES, for tests that need none running."
  (let ((server (tuatara.lsp::make-lsp-server name '("true") "/tmp/" 'python nil nil)))
    (setf (tuatara.lsp::lsp-server-status server) status
          (tuatara.lsp::lsp-server-capabilities server)
          (apply #'tuatara.text:json-object (loop for c in capabilities append (list c t))))
    server))

(define-test (lsp command-given-up-asks-its-changes)
  ;; a command chosen to be run that is never answered is given up in time; a change the server makes after that
  ;; is asked about, as one it makes of itself
  (multiple-value-bind (f editor) (run-keys "")
    (declare (ignore f))
    (let ((tuatara.command:*editor* editor)
          (server (stand-in-server "kea" :ready "executeCommandProvider"))
          (tuatara.lsp::*lsp-deadlines* '()))
      (tuatara.lsp::lsp-do-action server (tuatara.text:json-object "title" "Run the tests" "command" "kea.test"
                                                                   "arguments" #()))
      (true (tuatara.lsp::lsp-acting-p server))
      (is = 1 (length tuatara.lsp::*lsp-deadlines*))
      (setf (first (first tuatara.lsp::*lsp-deadlines*)) (tuatara.runtime:deadline-in -1))
      (tuatara.lsp::lsp-give-up-late)
      (false (tuatara.lsp::lsp-acting-p server)))))

(define-test (lsp change-given-up-is-answered)
  ;; C-g at the question whether a server's change is made is no: the change is not made, that is said, and the
  ;; server, which waits for it, is answered so
  (multiple-value-bind (f editor) (run-keys "")
    (declare (ignore f))
    (let ((tuatara.command:*editor* editor)
          (server (stand-in-server "kea" :ready))
          (answered '()))
      (sb-int:encapsulate 'tuatara.lsp::lsp-apply-workspace-edit 'quit
                          (lambda (function &rest more)
                            (declare (ignore function more))
                            (error 'tuatara.runtime:quit)))
      (unwind-protect
           (let ((tuatara.lsp::*lsp-answer* (lambda (result &optional error)
                                              (declare (ignore error))
                                              (push (tuatara.text:json-get result "applied") answered))))
             (is eq :later (funcall (gethash "workspace/applyEdit" tuatara.lsp::*lsp-request-functions*)
                                    server (tuatara.text:json-object "edit" (tuatara.text:json-object))))
             (funcall (pop (tuatara.command:editor-deferred editor)))
             (is equal '(:false) answered)
             (true (search "kea's change not made" (tuatara.command:editor-message editor))))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-apply-workspace-edit 'quit)))))

(define-test (lsp action-given-up-is-said-not-made)
  ;; C-g at the question about an action's edit: the action is said not made, and its command is not run
  (multiple-value-bind (f editor) (run-keys "")
    (declare (ignore f))
    (let ((tuatara.command:*editor* editor)
          (server (stand-in-server "kea" :ready "executeCommandProvider")))
      (sb-int:encapsulate 'tuatara.lsp::lsp-apply-workspace-edit 'quit
                          (lambda (function &rest more)
                            (declare (ignore function more))
                            (error 'tuatara.runtime:quit)))
      (unwind-protect
           (tuatara.lsp::lsp-do-action server (tuatara.text:json-object
                                               "title" "Import os" "edit" (tuatara.text:json-object)
                                               "command" (tuatara.text:json-object "title" "Import os"
                                                                                   "command" "kea.import")))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-apply-workspace-edit 'quit))
      (false (tuatara.lsp::lsp-acting-p server))
      (true (search "Import os: not made" (tuatara.command:editor-message editor))
            "~a" (tuatara.command:editor-message editor)))))

(define-test (lsp action-left-alone-not-said-done)
  ;; an action whose edit is left alone whole is said not made, and its command is not run
  (multiple-value-bind (f editor) (run-keys "")
    (declare (ignore f))
    (let* ((tuatara.command:*editor* editor)
           (server (stand-in-server "kea" :ready "executeCommandProvider"))
           (tuatara.lsp::*lsp-deadlines* '())
           (range (tuatara.text:json-object "start" (tuatara.text:json-object "line" 0 "character" 0)
                                            "end" (tuatara.text:json-object "line" 0 "character" 0)))
           (edit (tuatara.text:json-object
                  "changes" (tuatara.text:json-object
                             "file:///tmp/tuatara-not-there/x.py"
                             (vector (tuatara.text:json-object "range" range "newText" "import os"))))))
      (tuatara.lsp::lsp-do-action server (tuatara.text:json-object "title" "Import os" "edit" edit
                                                                   "command" (tuatara.text:json-object
                                                                              "title" "Import os"
                                                                              "command" "kea.import")))
      (false (tuatara.lsp::lsp-acting-p server))
      (true (search "not made" (tuatara.command:editor-message editor))
            "~a" (tuatara.command:editor-message editor)))))

(define-test (lsp usual-servers-open-no-port)
  ;; no server is started set to serve a web page on a port of its own, as metals would
  (false (find-if (lambda (server) (search "isHttpEnabled" (or (getf (cddr server) :options) "")))
                  tuatara.lsp::*usual-language-servers*)))

(define-test (lsp usual-tools-fetch-nothing)
  ;; no usual server or formatter is run through a program that fetches what it runs from the network,
  ;; and every server a language names is known
  (let ((fetching '("cs" "pixi" "npx" "uvx" "bunx")))
    (false (find-if (lambda (server) (member (first (second server)) fetching :test #'string=))
                    tuatara.lsp::*usual-language-servers*))
    (false (find-if (lambda (tools) (member (first (getf (rest tools) :formatter)) fetching :test #'string=))
                    tuatara.lsp::*usual-language-tools*))
    (is equal '() (loop for tools in tuatara.lsp::*usual-language-tools*
                        append (remove-if (lambda (name) (assoc name tuatara.lsp::*usual-language-servers*
                                                                :test #'string=))
                                          (getf (rest tools) :servers))))))

(define-test (lsp not-formatting-said-of-each-server)
  ;; why no server laid the code out, said of each: starting, not formatting, or not a part
  (let ((buffer (tuatara.buffer:make-buffer "unformatted.py")))
    (unwind-protect
         (flet ((servers (&rest servers)
                  (let ((doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/unformatted.py")))
                    (setf (tuatara.lsp::lsp-doc-servers doc) servers
                          (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc)))))
           (is string= "no language server formats it" (tuatara.lsp::servers-not-formatting-words buffer))
           (servers (stand-in-server "kea" :ready "documentFormattingProvider"))
           (is string= "kea formats whole files only" (tuatara.lsp::servers-not-formatting-words buffer t))
           (servers (stand-in-server "kea" :ready "hoverProvider") (stand-in-server "tui" :starting))
           (is string= "kea does not format code, tui is still starting"
               (tuatara.lsp::servers-not-formatting-words buffer))
           ;; a note whose source blocks alone are seen
           (setf (tuatara.lsp::lsp-doc-shadow (first (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs)))
                 (constantly ""))
           (is string= "its language servers see only its source blocks"
               (tuatara.lsp::servers-not-formatting-words buffer)))
      (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp texts-kept-until-spoken-of)
  ;; the texts sent are kept, eight at most, until every server has said what it found in a
  ;; newer one, but for that of the last save; none once the document is forgotten
  (let* ((buffer (tuatara.buffer:make-buffer "kept.py"))
         (kea (stand-in-server "kea" :ready)) (tui (stand-in-server "tui" :ready))
         (doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/kept.py")))
    (unwind-protect
         (flet ((kept () (mapcar #'first (tuatara.lsp::lsp-doc-kept doc))))
           (setf (tuatara.lsp::lsp-doc-servers doc) (list kea tui)
                 (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
           (dotimes (i 10)
             (incf (tuatara.lsp::lsp-doc-version doc))
             (tuatara.lsp::note-sent doc))
           (is equal '(10 9 8 7 6 5 4 3) (kept))
           ;; the text of the last save stays for a check of the file saved
           (setf (tuatara.lsp::lsp-doc-saved doc) (find 4 (tuatara.lsp::lsp-doc-kept doc) :key #'first))
           (tuatara.lsp::note-heard doc kea 9)
           (is equal '(10 9 8 7 6 5 4 3) (kept) "one server has not spoken")
           (is eql 9 (cdr (assoc kea (tuatara.lsp::lsp-doc-heard doc))))
           (tuatara.lsp::note-heard doc tui 6)
           (is equal '(10 9 8 7 6 4) (kept))
           (true (tuatara.lsp::doc-as-sent doc 6))
           (false (tuatara.lsp::doc-as-sent doc 5))
           (true (tuatara.lsp::doc-as-sent doc 4))
           ;; that of the last save too once eight newer have been sent
           (dotimes (i 8)
             (incf (tuatara.lsp::lsp-doc-version doc))
             (tuatara.lsp::note-sent doc))
           (is equal '(18 17 16 15 14 13 12 11) (kept))
           (false (tuatara.lsp::lsp-doc-saved doc))
           (tuatara.lsp::lsp-forget-document kea doc)
           (tuatara.lsp::lsp-forget-document tui doc)
           (is equal '() (kept)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp texts-let-go-where-none-will-speak)
  ;; a server that gives what it finds only when asked keeps no texts; one that says it with
  ;; no number has spoken of the text last sent
  (let* ((buffer (tuatara.buffer:make-buffer "unspoken.py"))
         (asked (stand-in-server "kea" :ready "diagnosticProvider"))
         (tells (stand-in-server "tui" :ready))
         (doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/unspoken.py")))
    (unwind-protect
         (flet ((kept () (mapcar #'first (tuatara.lsp::lsp-doc-kept doc)))
                (send (n) (dotimes (i n)
                            (incf (tuatara.lsp::lsp-doc-version doc))
                            (tuatara.lsp::note-sent doc))))
           (setf (tuatara.lsp::lsp-doc-servers doc) (list asked)
                 (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
           (send 5)
           (is equal '(5) (kept) "asked only: none spoken of")
           (setf (tuatara.lsp::lsp-doc-servers doc) (list asked tells))
           (send 3)
           (is equal '(8 7 6 5) (kept) "one that tells has not spoken")
           (tuatara.lsp::note-heard doc tells nil)
           (is eql 8 (cdr (assoc tells (tuatara.lsp::lsp-doc-heard doc))))
           (is equal '(8) (kept)))
      (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp titles-in-a-sentence)
  ;; an action's title inside a sentence: its first letter small, an abbreviation kept
  (is string= "import `HashMap` from std::collections"
      (tuatara.lsp::title-in-a-sentence "Import `HashMap` from std::collections"))
  (is string= "CSS: sort properties" (tuatara.lsp::title-in-a-sentence "CSS: sort properties"))
  (is string= "inline variable" (tuatara.lsp::title-in-a-sentence "inline variable"))
  (is string= "" (tuatara.lsp::title-in-a-sentence "")))

(define-test (lsp completion-documentation-asked-for)
  ;; a server that leaves a completion's documentation until it is chosen: asked then, shown beside the list
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "j.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05))
      (alexandria:write-string-into-file (format nil "alpha = 1~%alpine = 2~%") file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until
                                              (lambda ()
                                                (tuatara.lsp::buffer-servers (tuatara.buffer:find-buffer "j.py"))))
                                        (list :wait 0.2)
                                        "M-> a l"
                                        "M-x c o m p l e t i o n - a t - p o i n t RET"
                                        (list :wait 0.5)
                                        "C-n"
                                        (list :wait 0.5)
                                        "C-g")
                                  :width 120 :height 20)
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "The word `alpha`."))
             (true (tuatara.frontend.fake:fake-frame-showing f "The word `alpine`."))
             (true (member "completionItem/resolve" (told log) :test #'string=)))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp completion-key-in-code)
  ;; C-M-i, and M-TAB as a terminal sends it, completes from the server's words in any language's buffer
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "k.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (texts '()))
      (alexandria:write-string-into-file (format nil "total = 1~%") file)
      (flet ((note ()
               (list :until
                     (lambda () (push (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "k.py")) texts) t))))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (list :until
                                            (lambda ()
                                              (tuatara.lsp::buffer-servers (tuatara.buffer:find-buffer "k.py"))))
                                      (list :wait 0.2)
                                      "M-> t o" "C-M-i" (list :wait 0.3) (note)
                                      "RET t o" "M-TAB" (list :wait 0.3) (note))
                                :width 120 :height 20)
          (tuatara.lsp::lsp-stop-all)))
      (is equal (format nil "total = 1~%total") (second texts))
      (is equal (format nil "total = 1~%total~%total") (first texts)))))

(define-test (lsp servers-told-of-files-on-disk)
  ;; a server that asks is told of its project's files made, changed and deleted by other programs,
  ;; those its patterns match, in directories found in the background; directories a build makes never watched
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (ensure-directories-exist (merge-pathnames "pkg/" dir))
    (ensure-directories-exist (merge-pathnames "target/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "k.py" dir)))
           (root (namestring (truename dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '()))
      (alexandria:write-string-into-file (format nil "x = 1~%") file)
      (alexandria:write-string-into-file (format nil "y = 1~%") (merge-pathnames "pkg/old.py" dir))
      (alexandria:write-string-into-file (format nil "z = 1~%") (merge-pathnames "pkg/gone.py" dir))
      (flet ((told-p (line) (lambda () (member line (told log) :test #'string=))))
        (unwind-protect
             (auto-save-session
              (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                    (list :until (lambda () (let ((tree (gethash root tuatara.lsp::*lsp-watched-trees*)))
                                              (and tree (tuatara.lsp::watched-tree-ready tree)))))
                    (list :wait 0.3)
                    (list :until (lambda ()
                                   (alexandria:write-string-into-file (format nil "w = 2~%")
                                                                      (merge-pathnames "pkg/new.py" dir))
                                   (alexandria:write-string-into-file (format nil "y = 22~%")
                                                                      (merge-pathnames "pkg/old.py" dir)
                                                                      :if-exists :supersede)
                                   (delete-file (merge-pathnames "pkg/gone.py" dir))
                                   (alexandria:write-string-into-file "built" (merge-pathnames "target/made.py" dir))
                                   (alexandria:write-string-into-file "notes" (merge-pathnames "pkg/notes.txt" dir))
                                   t))
                    (list :until (told-p "watched new.py 1"))
                    (list :until (told-p "watched old.py 2"))
                    (list :until (told-p "watched gone.py 3"))
                    (list :wait 0.3)))
          (tuatara.lsp::lsp-stop-all))
        (true (funcall (told-p "watched new.py 1")))
        (true (funcall (told-p "watched old.py 2")))
        (true (funcall (told-p "watched gone.py 3")))
        (false (funcall (told-p "watched made.py 1")) "a build's directory is not watched")
        (false (find-if (lambda (line) (search "notes.txt" line)) (told log))
               "a file the patterns do not match is not told")))))

(define-test (lsp folds-lenses-selections-and-files-not-open)
  ;; C-c z hides a block, C-c Z all of them; code lenses at the lines' ends, C-c k runs one;
  ;; the server's pieces of the code for the selection; what it finds in a file not open listed
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "m.py" dir)))
           (text (format nil "def one():~%    a = 1~%    return a~%~%def two():~%    return one()~%"))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (tuatara-user:*lsp-code-lenses* t)
           (folded nil) (all nil) (ranges nil) (opened nil))
      (alexandria:write-string-into-file text file)
      (alexandria:write-string-into-file (format nil "# a file of the project~%x = 2~%")
                                         (merge-pathnames "elsewhere.py" dir))
      (flet ((buffer () (tuatara.buffer:find-buffer "m.py")))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (auto-save-session
                  (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                        (list :until (lambda () (tuatara.buffer:buffer-local (buffer) 'tuatara.lsp::lsp-lenses)))
                        (list :until
                              (lambda ()
                                (find "  1 calls" (buffer-hints (buffer)) :key #'second :test #'string=)))
                        ;; in one's body: its block hidden under its first line
                        "M-< C-n C-n" "C-c z"
                        (list :until (lambda () (setf folded (copy-list (tuatara.display:buffer-folds (buffer))))))
                        "C-c z" "C-c Z"
                        (list :until (lambda () (setf all (copy-list (tuatara.display:buffer-folds (buffer))))))
                        "C-c Z"
                        ;; on one's line: its lens run
                        "M-< C-c k" (list :wait 0.2)
                        ;; the pieces the server sees around a
                        (list :until
                              (lambda ()
                                (funcall (tuatara.command::later-start
                                          (tuatara.lsp::lsp-selection-ranges (buffer) (search "a = 1" text)))
                                         (lambda (found) (setf ranges found)))
                                t))
                        (list :until (lambda () ranges))
                        ;; what it found in a file not open, listed and gone to
                        "C-c l" (list :wait 0.2) "RET" (list :wait 0.3)
                        (list :until (lambda () (setf opened (let ((b (tuatara.buffer:find-buffer "elsewhere.py")))
                                                               (and b (tuatara.buffer:buffer-point b)))))))
                  :width 250 :height 30)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "def one():  2 calls"))
               (is equal (list (cons (search (format nil "~%    a") text)
                                     (search (format nil "~%~%def two") text))) folded)
               (is = 2 (length all))
               (true (member "ran one" (told log) :test #'string=))
               (is equal (cons (search "a = 1" text) (1+ (search "a = 1" text))) (first ranges))
               (is = 3 (length ranges))
               (true (tuatara.frontend.fake:fake-frame-showing f
                                                               "elsewhere.py:2:5  warning (stand-in): elsewhere found"))
               (is = (+ 4 (length (format nil "# a file of the project~%"))) opened))
          (tuatara.lsp::lsp-stop-all))))))

(define-test (lsp selection-grown-by-ranges)
  ;; with no syntax tree, the selection grows through the pieces a server gives, and shrinks back
  (let ((tuatara.defaults::*modal-editing* nil)
        (tuatara.defaults::*selection-ranges-functions*
          (list (lambda (buffer position) (declare (ignore buffer position)) (list (cons 4 7) (cons 0 11))))))
    (flet ((region (keys)
             ;; text mode: no syntax tree
             (let* ((editor (nth-value 1 (run-keys (format nil "M-x t e x t - m o d e RET C-f C-f C-f C-f C-f ~a" keys)
                                                   :text "abc def ghi" :width 80)))
                    (buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
               (multiple-value-list (tuatara.buffer:buffer-region buffer)))))
      (is equal '(4 7) (region "M-x e x p a n d - s e l e c t i o n RET"))
      (is equal '(0 11) (region "M-x e x p a n d - s e l e c t i o n RET M-x e x p a n d - s e l e c t i o n RET"))
      (is equal '(0 11) (region "C-u 2 M-x e x p a n d - s e l e c t i o n RET"))
      (is equal '(4 7) (region "C-u 2 M-x e x p a n d - s e l e c t i o n RET M-x s h r i n k - s e l e c t i o n RET"))
      (is equal '(4 7) (region "M-x e x p a n d - s e l e c t i o n RET M-x e x p a n d - s e l e c t i o n RET M-x s h r i n k - s e l e c t i o n RET")))))

(define-test (lsp selection-server-failure-left-said)
  ;; a server that could not grow the selection says so, and that is what the echo area keeps
  (let ((tuatara.defaults::*modal-editing* nil)
        (tuatara.defaults::*selection-ranges-functions*
          (list (lambda (buffer position)
                  (declare (ignore buffer position))
                  (tuatara.command:later (lambda (give)
                                           (tuatara-user:message "kea could not grow the selection: no answer")
                                           (funcall give nil)))))))
    (let ((editor (nth-value 1 (run-keys "M-x t e x t - m o d e RET M-x e x p a n d - s e l e c t i o n RET"
                                         :text "abc def ghi" :width 80))))
      (is equal "kea could not grow the selection: no answer" (tuatara.command:editor-message editor)))))

(define-test (lsp code-keys-first-for-point)
  ;; in code, C-c's hints show first the keys for what the cursor is on: a problem, a name
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "n.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '()))
      (alexandria:write-string-into-file (format nil "total = bad~%") file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until
                                              (lambda ()
                                                (tuatara.lsp::buffer-diagnostics (tuatara.buffer:find-buffer "n.py"))))
                                        "M-< C-e C-b C-c" (list :wait 0.2) "C-g" "M-< C-c" (list :wait 0.2) "C-g")
                                  :width 120 :height 24)
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "problem at point"))
             (true (tuatara.frontend.fake:fake-frame-showing f "name at point")))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp snippet-completions)
  ;; a server's completion that is a snippet: put in with its fields, gone through with TAB
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "o.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (text nil))
      (alexandria:write-string-into-file (format nil "x = 1~%") file)
      (unwind-protect
           (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                    (list :until
                                          (lambda () (tuatara.lsp::buffer-servers (tuatara.buffer:find-buffer "o.py"))))
                                    (list :wait 0.2)
                                    "M-> a d d c a l" "M-x c o m p l e t i o n - a t - p o i n t RET" (list :wait 0.3)
                                    "1 TAB 2 TAB"
                                    (list :until
                                          (lambda ()
                                            (setf text
                                                  (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "o.py"))))))
                              :width 100)
        (tuatara.lsp::lsp-stop-all))
      (is string= (format nil "x = 1~%add(1, 2)") text))))

(define-test (lsp completion-imports-put-in)
  ;; a completion's other edits (its import line) go in with it, one step of undo; those its server gives
  ;; only when resolved go in once it answers
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (put-file (merge-pathnames "m.py" dir) (format nil "x = 1~%"))))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '())
           (texts '()))
      (flet ((text () (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "m.py"))))
        (unwind-protect
             (auto-save-session
              (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                    (list :until (lambda () (tuatara.lsp::buffer-servers (tuatara.buffer:find-buffer "m.py"))))
                    (list :wait 0.2)
                    "M-> s q r" "M-x c o m p l e t i o n - a t - p o i n t RET"
                    (list :until (lambda () (search "import sqrt" (text))) 5)
                    (list :until (lambda () (push (text) texts)))
                    "C-x u" (list :until (lambda () (push (text) texts)))
                    "M-> RET f l o o" "M-x c o m p l e t i o n - a t - p o i n t RET"
                    (list :until (lambda () (search "import floor" (text))) 5)
                    (list :until (lambda () (push (text) texts)))))
          (tuatara.lsp::lsp-stop-all)
          (let ((buffer (tuatara.buffer:find-buffer "m.py"))) (when buffer (tuatara.buffer:kill-buffer buffer)))))
      (is equal (list (format nil "from math import floor~%x = 1~%sqr~%floor")
                      (format nil "x = 1~%sqr")
                      (format nil "from math import sqrt~%x = 1~%sqrt"))
          texts "~s" texts))))

(define-test (lsp json-taken-with-care)
  ;; half of a pair alone stands as U+FFFD, what follows it read as itself
  (is string= (format nil "~cA" (code-char #xFFFD)) (tuatara.text:json-read "\"\\ud800A\""))
  (is string= (format nil "~cA" (code-char #xFFFD)) (tuatara.text:json-read "\"\\ud800\\u0041\""))
  (is string= (format nil "~c~c" (code-char #xFFFD) (code-char #x1F600))
      (tuatara.text:json-read "\"\\ud800\\ud83d\\ude00\""))
  ;; a number beginning with 0, or written with other scripts' digits, is no JSON
  (dolist (text (list "01" "-01" "00" (format nil "1~c" (code-char #x0662))))
    (fail (tuatara.text:json-read text) tuatara.text:json-error))
  (is = 0 (tuatara.text:json-read "0"))
  (is = -0.5d0 (tuatara.text:json-read "-0.5"))
  ;; a number too long refused as it is read, not after
  (fail (tuatara.text:json-read (make-string 1000000 :initial-element #\1)) tuatara.text:json-error)
  ;; an end past the text refused as not JSON
  (fail (tuatara.text:json-read "[1]" :end 10) tuatara.text:json-error)
  (is equalp #(1) (tuatara.text:json-read "[1] junk" :end 3)))

(defun fake-server (root &optional (encoding :utf-8))
  "A language server that is not running, for the project at ROOT, counting positions in ENCODING."
  (let ((server (tuatara.lsp::make-lsp-server "fake" '("fake") (namestring root) nil nil nil)))
    (setf (tuatara.lsp::lsp-server-encoding server) encoding)
    server))

;; A server names the files it changes: none of those names may write lines of its own beside the question.
(define-test (lsp names-in-a-change-hide-nothing)
  (let ((details (nth-value 1 (tuatara.lsp::workspace-edit-question
                               (fake-server "/nowhere/") (list (format nil "/nowhere/a~%b~c" (code-char #x202E))) t))))
    (true (search "a^Jb<202E>" details))
    (false (find (code-char #x202E) details))))

;; A file in no project has its own directory for one. Lying in the home directory it is no workspace for a server,
;; which would read and watch all of the home, by whatever name the home is reached.
(define-test (lsp home-is-no-workspace)
  (with-test-home (home)
    (let* ((there (namestring home)) (source (format nil "~asrc/" there))
           (other (namestring (merge-pathnames "../by-another-name" home))))
      (ensure-directories-exist source)
      (sb-posix:symlink (string-right-trim "/" there) other)
      (dolist (root (list there "/" (format nil "~a/" other)))
        (false (tuatara.lsp::lsp-workspace-p root) "~a" root))
      (true (tuatara.lsp::lsp-workspace-p source))
      (true (search "1 outside its project"
                    (nth-value 1 (tuatara.lsp::workspace-edit-question
                                  (fake-server there) (list (format nil "~aa.py" source)) nil))))
      (let ((tuatara.lsp::*lsp-watched-trees* (make-hash-table :test 'equal)))
        (tuatara.lsp::watch-project (fake-server there))
        (is = 0 (hash-table-count tuatara.lsp::*lsp-watched-trees*)))
      (flet ((told (root key) (gethash key (tuatara.lsp::lsp-initialize-params (fake-server root)))))
        (dolist (key '("rootUri" "rootPath" "workspaceFolders"))
          (is eq :null (told there key) "~a" key))
        (is string= source (told source "rootPath"))))))

;; A server given no workspace may take the directory it runs in for one: that is not the home either, and it goes
;; once the server has ended.
(define-test (lsp server-of-no-workspace-runs-elsewhere)
  (with-test-home (home)
    (let* ((there (namestring home)) (out (format nil "~aran-in" there))
           (program (stand-in-formatter home :name "server.sh"
                                             :script (format nil "pwd > '~a.new'~%mv '~a.new' '~a'~%cat > /dev/null"
                                                             out out out)))
           (tuatara.lsp::*lsp-servers* '())
           (server (tuatara.lsp::lsp-start (list :name "stand-in" :command (list program)) there nil)))
      (true (wait-until (lambda () (probe-file out)) 20))
      (let ((ran-in (string-right-trim '(#\Newline) (alexandria:read-file-into-string out))))
        (false (tuatara.io:path-within-p ran-in there) "~a" ran-in)
        (true (probe-file ran-in))
        (tuatara.lsp::lsp-stop server)
        (true (wait-until (lambda () (null (probe-file ran-in))) 20) "deleted with the server")))))

;; What a server of no workspace may change unasked is what is open in it, a note's blocks by the name it was given.
(define-test (lsp blocks-of-a-note-in-the-home-are-the-servers)
  (with-test-home (home)
    (let ((server (fake-server home)) (address (format nil "~anote.org.py" (namestring home))))
      (with-test-buffer (buffer "*note*" :text "")
        (push (tuatara.lsp::make-lsp-doc buffer 'python (tuatara.defaults::path-uri address) #'identity)
              (tuatara.lsp::lsp-server-documents server))
        (true (tuatara.lsp::lsp-server-holds-p server address))
        (false (tuatara.lsp::lsp-server-holds-p server (format nil "~aother.py" (namestring home))))))))

;; What a formatter shut in sees: a project's top wherever it is, as its settings are there; the directory of a file in
;; no project, but not one hidden in the home, by its name or where a link leads.
(define-test (lsp what-a-formatter-sees)
  (with-test-home (home)
    (let ((there (namestring home)))
      (flet ((place (name) (format nil "~a~a" there name)))
        (dolist (name '(".config/app/src/" ".config/plain/" ".ssh/" "private/keys/" ".local/hidden/" "src/"))
          (ensure-directories-exist (place name)))
        (put-file (place ".config/app/Cargo.toml") "")
        (sb-posix:symlink (place "private/keys") (place ".gnupg"))
        (sb-posix:symlink (place ".local/hidden") (place "plain"))
        (flet ((seen (name)
                 (with-test-buffer (buffer "*formatted*" :text "")
                   (setf (tuatara.command:buffer-given-directory buffer) (place name))
                   (multiple-value-bind (directory project)
                       (tuatara.lsp::format-project-directory buffer (tuatara.defaults::find-language 'rust))
                     (and (tuatara.lsp::formatter-shown-p directory project) (subseq directory (length there)))))))
          (is equal ".config/app/" (seen ".config/app/src/"))
          (is equal "src/" (seen "src/"))
          (dolist (name '(".config/plain/" ".ssh/" ".gnupg/" "plain/" ""))
            (is eq nil (seen name) "~a" name))))
      (false (tuatara.lsp::formatter-shown-p there t)))))

(define-test (lsp formatter-says-why-a-project-is-not-shown)
  ;; a project of your settings that holds the directory ~/.ssh leads to is not shown: its file is laid out from its
  ;; text alone, and that is said; any other project is shown, and nothing is said
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (with-test-home (home)
        (let ((there (namestring home)) (said '()))
          (flet ((formatted (project)
                   (let* ((directory (format nil "~a~a/" there project))
                          (kept (put-file (ensure-directories-exist (format nil "~asettings" directory)) "settings"))
                          (formatter (stand-in-formatter (ensure-directories-exist (merge-pathnames "bin/" home))
                                                         :script (format nil "cat '~a' 2>/dev/null || cat" kept))))
                     (multiple-value-bind (output failed unshown)
                         (tuatara.lsp::formatter-output formatter '() (tuatara.text:string-octets "text") directory
                                                        (list nil) :project t)
                       (is eq nil failed)
                       (list (tuatara.text:lenient-string (coerce output 'tuatara.text:octets)) unshown)))))
            (ensure-directories-exist (format nil "~adotfiles/ssh/" there))
            (sb-posix:symlink "dotfiles/ssh" (format nil "~a.ssh" there))
            (is equal '("settings" nil) (formatted "code"))
            (destructuring-bind (output unshown) (formatted "dotfiles")
              (is string= "text" output)
              (true (search "is not shown to it, shut in: your private keys are kept there" unshown) "~a" unshown)
              (with-test-buffer (buffer "init.vim" :text "a")
                (gathering-messages (said)
                  (dolist (why (list unshown nil))
                    (tuatara.lsp::finish-formatting buffer "fmt" (tuatara.buffer:buffer-version buffer) nil
                                                    (constantly 1) :unshown why)))
                (is equal (list (format nil "init.vim formatted by fmt, 1 place changed, without the project's ~
                                             settings: ~a" unshown)
                                "init.vim formatted by fmt, 1 place changed")
                    (reverse said)))))))))

(define-test (lsp formatter-of-a-project-with-keys-sees-its-settings)
  ;; a project that holds your private keys: the file laid out and the settings files above it are shown, each alone,
  ;; nothing else of the project, a link not at all; and nothing is said of settings not used
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (with-test-home (home)
        (let* ((there (namestring home)) (top (format nil "~adotfiles/" there)) (at (format nil "~asrc/deep/" top))
               (file (format nil "~aa.c" at)))
          (flet ((put (name) (put-file (ensure-directories-exist (concatenate 'string top name)) name)))
            (mapc #'put '("src/deep/a.c" "src/deep/b.c" "src/.clang-format" ".editorconfig" "notes" "ssh/id_ed25519"))
            (put-file (concatenate 'string there ".clang-format") "above the project")
            (sb-posix:symlink "dotfiles/ssh" (format nil "~a.ssh" there))
            (sb-posix:symlink "../../ssh/id_ed25519" (concatenate 'string at ".clang-format"))
            (is equal (list file (format nil "~asrc/.clang-format" top) (format nil "~a.editorconfig" top))
                (tuatara.lsp::formatter-files-shown file top))
            (is equal (list (concatenate 'string at ".clang-format"))
                (nth-value 1 (tuatara.lsp::formatter-files-shown file top)))
            (is equal '() (tuatara.lsp::formatter-files-shown (concatenate 'string at "new.c") top))
            (is equal '() (tuatara.lsp::formatter-files-shown nil top))
            (let ((formatter (stand-in-formatter (ensure-directories-exist (merge-pathnames "bin/" home))
                                                 :script "cat >/dev/null; pwd; find . -type f | sort")))
              (multiple-value-bind (output failed unshown links)
                  (tuatara.lsp::formatter-output formatter '() (tuatara.text:string-octets "text") top (list nil)
                                                 :project t :file file)
                (is eq nil failed)
                (is eq nil unshown)
                ;; the link left out is said, the first time alone
                (let ((tuatara.lsp::*formatter-links-told* '()) (said '()))
                  (with-test-buffer (buffer "a.c" :text "a")
                    (gathering-messages (said)
                      (loop repeat 2
                            do (tuatara.lsp::finish-formatting buffer "fmt" (tuatara.buffer:buffer-version buffer) nil
                                                               (constantly 1) :links links)))
                    (is equal (list (format nil "a.c formatted by fmt, 1 place changed; ~a left out: a link is not ~
                                                 followed where your private keys are kept"
                                            (tuatara.command:abbreviated-path
                                             (concatenate 'string at ".clang-format")))
                                    "a.c formatted by fmt, 1 place changed")
                        (reverse said))))
                (is string= (format nil "~a~%./.editorconfig~%./src/.clang-format~%./src/deep/a.c~%"
                                    (string-right-trim "/" top))
                    (tuatara.text:lenient-string (coerce output 'tuatara.text:octets))))))))))

(define-test (lsp formatter-not-shown-keys)
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (with-test-home (home)
        (let* ((directory (format nil "~a.config/app/" (namestring home)))
               (kept (format nil "~akept" directory))
               (formatter (stand-in-formatter (ensure-directories-exist (merge-pathnames "bin/" home))
                                              :script (format nil "cat '~a' 2>/dev/null || cat" kept))))
          (put-file (ensure-directories-exist kept) "what is kept there")
          (flet ((output (&rest keys)
                   (tuatara.text:lenient-string
                    (coerce (apply #'tuatara.lsp::formatter-output formatter '() (tuatara.text:string-octets "text")
                                   directory (list nil) keys)
                            'tuatara.text:octets))))
            (is string= "text" (output))
            (is string= "what is kept there" (output :project t)))))))

;; A message made on the writer thread that fails must not stop what comes after it from being written.
(define-test (lsp a-message-that-cannot-be-made-left-out)
  (let ((server (fake-server "/nowhere/"))
        (process (sb-ext:run-program "cat" '() :search t :input :stream :output :stream :wait nil)))
    (setf (tuatara.lsp::lsp-server-process server) process)
    (unwind-protect
         (progn
           (tuatara.lsp::lsp-start-writing server)
           (tuatara.lsp::lsp-send server (lambda () (error "no text")))
           (tuatara.lsp::lsp-notify server "exit")
           (sb-concurrency:send-message (tuatara.lsp::lsp-server-outbox server) :end)
           (let ((got (sb-sys:with-deadline (:seconds 20)
                        (uiop:slurp-stream-string (sb-ext:process-output process)))))
             (true (search "\"exit\"" got) "~s" got)))
      (sb-ext:process-close process))))

(define-test (lsp a-file-told-of-looked-at-once)
  (with-test-directory (dir)
    (let ((server (fake-server (namestring dir))))
      (multiple-value-bind (found calls)
          (counting-calls (tuatara.io:really-within-p)
            (loop repeat 3 collect (tuatara.lsp::file-in-project-p server (format nil "~aa.py" (namestring dir)))))
        (is equal '(t t t) found)
        (is = 1 calls)))))

(define-test (lsp a-command-not-sent-not-awaited)
  (let ((server (fake-server "/nowhere/")))
    (setf (tuatara.lsp::lsp-server-status server) :stopped)
    (tuatara.lsp::lsp-do-action server (tuatara.text:json-object
                                        "title" "Do it"
                                        "command" (tuatara.text:json-object "title" "Do it" "command" "kea.do")))
    (is equal '() (tuatara.lsp::lsp-server-acting server))))

(define-test (lsp servers-kept-while-trust-pending)
  ;; a project still looked through for evidence directories is not taken as untrusted: its servers keep
  ;; running, and none is started; answered untrusted, they are ended
  (let* ((server (fake-server "/nowhere/")) (ended '()) (answer (list nil :pending))
         (tuatara.lsp::*lsp-servers* (list server)))
    (sb-int:encapsulate 'tuatara.lsp::lsp-end-untrusted 'counted
                        (lambda (function running) (declare (ignore function)) (push running ended)))
    (sb-int:encapsulate 'tuatara.defaults::project-trusted-p 'answered
                        (lambda (function root) (declare (ignore function root)) (values-list answer)))
    (sb-int:encapsulate 'tuatara.lsp::language-server-commands 'fake
                        (lambda (function language) (declare (ignore function language)) (list (list :name "fake"))))
    (unwind-protect
         (progn
           (tuatara.lsp::lsp-trust-changed "/nowhere/")
           (is equal '() (tuatara.lsp::lsp-servers-for nil 'python :root "/nowhere/" :start t))
           (is equal '() ended)
           (setf answer (list nil))
           (tuatara.lsp::lsp-trust-changed "/nowhere/")
           (is equal (list server) ended))
      (sb-int:unencapsulate 'tuatara.lsp::language-server-commands 'fake)
      (sb-int:unencapsulate 'tuatara.defaults::project-trusted-p 'answered)
      (sb-int:unencapsulate 'tuatara.lsp::lsp-end-untrusted 'counted))))

(define-test (lsp server-values-checked)
  ;; values of the wrong kind taken as none, never failing all a server sent
  (let ((value (tuatara.text:json-read "{\"line\": 1.0, \"items\": {\"a\": 1}, \"message\": 42, \"n\": 3}")))
    (false (tuatara.text:json-integer value "line"))
    (is = 3 (tuatara.text:json-integer value "n"))
    (false (tuatara.text:json-text value "message"))
    (is equalp #() (tuatara.text:json-items value "items"))
    (false (tuatara.lsp::position-line-character (tuatara.text:json-read "{\"line\": 1.0, \"character\": 0}"))))
  ;; a signature asked for by a number out of bounds: the nearest
  (is string= "f(a)  — a"
      (tuatara.lsp::lsp-signature-words
       (tuatara.text:json-read "{\"signatures\": [{\"label\": \"f(a)\", \"parameters\": [{\"label\": \"a\"}]}], \"activeSignature\": -1, \"activeParameter\": 0}")))
  ;; edits that say not where they go, or that overlap, are not made at all
  (let* ((server (fake-server "/nowhere/"))
         (rope (tuatara.text:string->rope (format nil "abc~%def~%")))
         (bytes (lambda (range) (tuatara.lsp::lsp-range-bytes server rope range))))
    (flet ((edits (text) (tuatara.lsp::text-edits (tuatara.text:json-read text) bytes)))
      (is = 2 (length (edits "[{\"range\": {\"start\": {\"line\": 1, \"character\": 0}, \"end\": {\"line\": 1, \"character\": 1}}, \"newText\": \"D\"},
                               {\"range\": {\"start\": {\"line\": 0, \"character\": 0}, \"end\": {\"line\": 0, \"character\": 0}}, \"newText\": \"x\"}]")))
      (false (edits "[{\"newText\": \"x\"}]"))
      (false (edits "[{\"range\": {\"start\": {\"line\": null, \"character\": 0}, \"end\": {\"line\": 0, \"character\": 0}}, \"newText\": \"x\"}]"))
      (false (edits "[{\"range\": {\"start\": {\"line\": 0, \"character\": 0}, \"end\": {\"line\": 0, \"character\": 2}}, \"newText\": \"x\"},
                      {\"range\": {\"start\": {\"line\": 0, \"character\": 1}, \"end\": {\"line\": 0, \"character\": 3}}, \"newText\": \"y\"}]")))))

(define-test (lsp positions-at-characters)
  ;; a place a server names is never within a character, nor past its line
  (let ((rope (tuatara.text:string->rope (format nil "aé€~%b~a" (string (code-char #x1F600)))))
        (utf-8 (fake-server "/nowhere/" :utf-8))
        (utf-16 (fake-server "/nowhere/" :utf-16)))
    (flet ((at (server line character)
             (tuatara.lsp::rope-line-byte (tuatara.lsp::lsp-server-encoding server) rope line character)))
      (is = 1 (at utf-8 0 2) "within é: its start")
      (is = 3 (at utf-8 0 4) "within €: its start")
      (is = 6 (at utf-8 0 99) "past the line: its end")
      (is = 7 (at utf-8 99 0) "past the text: the last line")
      (is = 8 (at utf-16 1 2) "within the pair of 😀: its start")
      (is = 12 (at utf-16 1 3)))))

(define-test (lsp addresses-and-places)
  ;; only a file of this machine, from the root, its .. taken as they lead
  (false (tuatara.defaults::uri-path "file://../../etc/passwd"))
  (false (tuatara.defaults::uri-path "file://otherhost/x"))
  (false (tuatara.defaults::uri-path "file:///a%00b"))
  (false (tuatara.defaults::uri-path "https://example.org/a"))
  (is string= "/a/c" (tuatara.defaults::uri-path "file:///a/b/../c"))
  (is string= "/x y" (tuatara.defaults::uri-path "file://localhost/x%20y"))
  (with-test-directory (dir)
    (let* ((root (namestring (ensure-directories-exist (merge-pathnames "proj/" dir))))
           (server (fake-server root))
           (inside (namestring (merge-pathnames "a.py" root)))
           (outside (namestring (merge-pathnames "proj/../escape.py" dir))))
      (alexandria:write-string-into-file (format nil "first~%second~%") inside)
      (alexandria:write-string-into-file (format nil "secret~%") (merge-pathnames "escape.py" dir))
      (sb-posix:symlink (namestring dir) (concatenate 'string root "out"))
      (true (tuatara.io:really-within-p inside root))
      (false (tuatara.io:really-within-p outside root))
      (false (tuatara.io:really-within-p (concatenate 'string root "out/escape.py") root) "a link out of the project")
      ;; what a server finds wrong outside its project is not kept
      (tuatara.lsp::keep-file-diagnostics server (tuatara.defaults::path-uri outside)
                                          (tuatara.text:json-read "[{\"range\": {\"start\": {\"line\": 0, \"character\": 0}, \"end\": {\"line\": 0, \"character\": 1}}, \"message\": \"x\"}]"))
      (false (gethash (namestring (merge-pathnames "escape.py" dir)) tuatara.lsp::*lsp-file-diagnostics*))
      ;; the line beside a place: read from a file of the project only, never one in *untrusted-directories*
      (let ((tuatara.lsp::*location-files* (make-hash-table :test 'equal)))
        (is string= "second" (tuatara.lsp::location-line server inside 1))
        (is string= ""
            (tuatara.lsp::location-line server (tuatara.defaults::uri-path (tuatara.defaults::path-uri outside)) 0)))
      (let ((tuatara-user:*untrusted-directories* (list root)))
        (is string= "" (tuatara.lsp::location-line server inside 1))))))

(define-test (lsp places-read-off-the-editor-thread)
  ;; the places a server names in files not open: those files read for their lines on a thread of
  ;; their own, the places given once they are
  (with-test-directory (dir)
    (let* ((root (namestring (ensure-directories-exist (merge-pathnames "proj/" dir))))
           (server (fake-server root))
           (editor-thread sb-thread:*current-thread*)
           (readers '())
           (found :none)
           (locations (coerce (loop for name in '("a.py" "b.py")
                                    collect (tuatara.text:json-object
                                             "uri" (tuatara.defaults::path-uri (namestring (merge-pathnames name root)))
                                             "range" (tuatara.text:json-object
                                                      "start" (tuatara.text:json-object "line" 1 "character" 0)
                                                      "end" (tuatara.text:json-object "line" 1 "character" 1))))
                              'vector)))
      (dolist (name '("a.py" "b.py"))
        (alexandria:write-string-into-file (format nil "first~%second of ~a~%" name) (merge-pathnames name root)))
      (sb-int:encapsulate 'tuatara.io:file-octets 'places-read
                          (lambda (function &rest arguments)
                            (push sb-thread:*current-thread* readers)
                            (apply function arguments)))
      (unwind-protect
           (progn
             (tuatara.lsp::location-definitions server locations (lambda (definitions) (setf found definitions)))
             (true (tuatara.runtime:wait-until (lambda () (tuatara.lsp::lsp-take-in-background) (listp found)) 10))
             (is equal '("2: second of a.py" "2: second of b.py")
                 (mapcar #'tuatara.defaults::definition-summary found))
             (is = 2 (length readers))
             (true (notany (lambda (thread) (eq thread editor-thread)) readers)))
        (sb-int:unencapsulate 'tuatara.io:file-octets 'places-read)))))

(define-test (lsp refused-not-utf-8)
  ;; octets that are not UTF-8 cannot go in a message: the file is not given to a server
  (with-test-directory (dir)
    (let ((buffer (tuatara.buffer:make-buffer "raw-octets.py" :text (coerce #(120 32 61 32 255 10) 'tuatara.text:octets)
                                                               :file (namestring (merge-pathnames "raw.py" dir)))))
      (unwind-protect (is string= "it is not valid UTF-8" (tuatara.lsp::lsp-refusal buffer))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp server-questions-and-edits)
  ;; a question no function answers is answered with an error; a change the server asks for of
  ;; itself is asked about, and never makes a file, reaches another machine, or goes on unasked
  (with-test-directory (dir)
    (let* ((root (merge-pathnames "proj/" dir))
           (log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "p.py" root)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '()))
      (ensure-directories-exist (merge-pathnames ".git/" root))
      (alexandria:write-string-into-file (format nil "editme = 1~%") file)
      (alexandria:write-string-into-file (format nil "one~%") (merge-pathnames "inside.txt" root))
      (alexandria:write-string-into-file (format nil "two~%") (merge-pathnames "outside.txt" dir))
      (flet ((applied () (remove-if-not (lambda (line) (uiop:string-prefix-p "applied" line)) (told log))))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (list :until
                                                (lambda ()
                                                  (member "answered unknown -32601" (told log) :test #'string=)))
                                          (list :until #'asking-p) "n"
                                          (list :until (lambda () (= 1 (length (applied)))))
                                          "C-x k RET" (list :wait 0.2)
                                          (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (list :until #'asking-p) "y"
                                          (list :until (lambda () (= 2 (length (applied))))))
                                    :width 200)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "Change 3 files for python3? (y or n)"))
               (true (tuatara.frontend.fake:fake-frame-showing
                      f "It asks to change them of itself, 1 outside its project."))
               ;; the files named beside the question, the one outside first
               (true (tuatara.frontend.fake:fake-frame-showing
                      f (format nil "  ~a" (tuatara.command:abbreviated-path (merge-pathnames "outside.txt" dir)))))
               (true (search "missing.txt is not there"
                             (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*")))))
          (tuatara.lsp::lsp-stop-all))
        (true (member "answered unknown -32601" (told log) :test #'string=))
        ;; the project given as the workspace folder at the start, and again when asked
        (true (member "started in proj" (told log) :test #'string=))
        (true (member "answered folders proj" (told log) :test #'string=))
        ;; refused, then made where it could be: never a new file
        (is equal '("applied false" "applied false") (applied))
        (let ((inside (tuatara.buffer:find-buffer "inside.txt"))
              (outside (tuatara.buffer:find-buffer "outside.txt")))
          (true (and inside (string= (format nil "edited one~%") (tuatara.buffer:buffer-string inside))))
          (true (and outside (string= (format nil "edited two~%") (tuatara.buffer:buffer-string outside)))))
        (is string= (format nil "two~%")
            (alexandria:read-file-into-string (merge-pathnames "outside.txt" dir))
            "nothing saved")
        (false (probe-file (merge-pathnames "missing.txt" root)))
        (false (tuatara.buffer:find-buffer "missing.txt"))))))

(define-test (lsp stalling-request-answered-once)
  ;; a question that leaves its server too much unread ends the server; what waited is told once
  (let ((server (stand-in-server "kea" :starting))
        (tuatara.lsp::*lsp-servers* '())
        (tuatara.lsp::*lsp-most-unsent* 0)
        (calls 0))
    (setf (tuatara.lsp::lsp-server-process server) (sb-ext:run-program "true" '() :search t :wait nil))
    (tuatara.lsp::lsp-request server "textDocument/hover" nil
                              (lambda (result error) (declare (ignore result error)) (incf calls)))
    (is eq :stopped (tuatara.lsp::lsp-server-status server))
    (is = 1 calls)))

(define-test (lsp mode-line-state-signs)
  ;; L is there while a ready server serves the buffer, and in the error colour once that server died; T in
  ;; the error colour once a grammar went wrong on the text; neither is there for a buffer nothing serves
  (let* ((buffer (tuatara.buffer:make-buffer "state.py"))
         (kea (stand-in-server "kea" :ready))
         (doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/state.py"))
         (tuatara.lsp::*lsp-servers* (list kea))
         (tuatara.defaults::*language-server-state-functions* (list 'tuatara.lsp::lsp-buffer-state)))
    (unwind-protect
         (flet ((signs () (tuatara.defaults::mode-line-signs nil buffer)))
           (let ((tuatara-user:*processing-indicator* nil) (tuatara-user:*daemon-indicator* nil))
             (false (signs))
             (setf (tuatara.lsp::lsp-doc-servers doc) (list kea)
                   (tuatara.lsp::lsp-server-documents kea) (list doc)
                   (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
             (is equal '(("L" :mode-line-state)) (signs))
             (let ((tuatara-user:*language-server-indicator* nil)) (false (signs)))
             (setf (tuatara.lsp::lsp-server-process kea) (sb-ext:run-program "true" '() :search t :wait nil))
             (tuatara.lsp::lsp-server-ended kea "it ended")
             (is equal '(("L" :mode-line-state-failed)) (signs) "a server that died is no server never there")
             (tuatara.syntax::note-faulted buffer "kea-grammar")
             (is equal '(("L" :mode-line-state-failed) ("T" :mode-line-state-failed)) (signs))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp servers-ending-and-stalling)
  ;; a server that ends mid-question is no longer waited for; one that sends too much is let go
  ;; unread; one that stops reading is ended, the editor never held up
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (largest tuatara.lsp::*lsp-largest-message*)
           (most-unsent tuatara.lsp::*lsp-most-unsent*)
           (took nil) (sending nil) (status nil))
      (flet ((file (name text)
               (let ((path (namestring (merge-pathnames name dir))))
                 (alexandria:write-string-into-file text path)
                 path))
             (buffer (name) (tuatara.buffer:find-buffer name)))
        (unwind-protect
             (progn
               (setf tuatara.lsp::*lsp-largest-message* 100000
                     tuatara.lsp::*lsp-most-unsent* 100000)
               (multiple-value-bind (f editor)
                   (auto-save-session
                    (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (file "huge.py" (format nil "huge = 1~%"))))
                          (list :until (lambda () (tuatara.lsp::buffer-servers (buffer "huge.py"))))
                          (list :wait 0.2)
                          "M-x l s p - d e s c r i b e - t h i n g - a t - p o i n t RET" (list :wait 0.2)
                          (list :until (lambda () (setf status (tuatara.lsp::lsp-server-status
                                                                (first (tuatara.lsp::buffer-servers (buffer "huge.py")))))))
                          (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (file "die.py" (format nil "die = 1~%"))))
                          (list :until (lambda () (tuatara.lsp::buffer-servers (buffer "die.py"))))
                          (list :wait 0.2)
                          (list :until (lambda () (setf took (get-internal-real-time))))
                          "M-x l s p - d e s c r i b e - t h i n g - a t - p o i n t RET"
                          (list :until
                                (lambda ()
                                  ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                                  (setf took (/ (- (get-internal-real-time) took) internal-time-units-per-second))))
                          (list :until (lambda () (tuatara.lsp::lsp-stop-all) t))
                          (format nil
                                  "C-x C-f C-a C-k ~a RET"
                                  (rimu-typed (file "stall.py" (format nil "stall = 1~%"))))
                          (list :until (lambda () (tuatara.lsp::buffer-servers (buffer "stall.py"))))
                          (list :wait 0.3)
                          (list :until (lambda ()
                                         (let ((server (first (tuatara.lsp::buffer-servers (buffer "stall.py"))))
                                               (start (monotonic-seconds)))
                                           (loop repeat 50
                                                 do (tuatara.lsp::lsp-notify server "tuatara/filler"
                                                                                  (tuatara.text:json-object "text" (make-string 10000 :initial-element #\x))))
                                           (setf sending
                                                 (- (monotonic-seconds) start))
                                           (setf status (list status (tuatara.lsp::lsp-server-status server))))))
                          (list :wait 0.1))
                    :width 160)
                 (declare (ignore editor))
                 (true (search "sent a message of"
                               (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "stopped (it stopped reading what it is sent)"))))
          (setf tuatara.lsp::*lsp-largest-message* largest
                tuatara.lsp::*lsp-most-unsent* most-unsent)
          (tuatara.lsp::lsp-stop-all))
        (is equal '(:ready :stopped) status "the server that sent too much still runs; the one that stopped reading ended")
        (true (< took (* 1.5 (machine-slowdown))) "not waited for once it ended")
        (true (< sending (* 0.5 (machine-slowdown))) "the editor never waits for a server to read")))))

(define-test (lsp documents-closed-before-shutdown)
  ;; a server ended with a file open is told it is closed before it is asked to end
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "q.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '()))
      (alexandria:write-string-into-file (format nil "x = 1~%") file)
      (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                               (list :until (lambda () (member "textDocument/didOpen" (told log) :test #'string=)))
                               (list :until (lambda () (tuatara.lsp::lsp-stop-all) t))
                               (list :until (lambda () (member "exit" (told log) :test #'string=)))))
      (let ((told (told log)))
        (true (< (or (position "textDocument/didClose" told :test #'string=) 1000)
                 (or (position "shutdown" told :test #'string=) 0)))))))

(define-test (lsp restart-only-when-trusted)
  ;; M-x lsp-restart in a project not trusted starts no server: its code would run unasked
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "r.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '("/")))
      (alexandria:write-string-into-file (format nil "x = 1~%") file)
      (unwind-protect
           (let ((f (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) (list :wait 0.3)
                                             "M-x l s p - r e s t a r t RET" (list :wait 0.5))
                                       :width 140)))
             (false (told log))
             (true (tuatara.frontend.fake:fake-frame-showing f "No language server started"))
             (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "r.py")))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp look-only-ends-servers)
  ;; a project answered look only: its server is told to exit, and a file of it opened later reaches no server
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (real (tuatara.defaults::real-directory (namestring dir))))
      (flet ((file (name) (rimu-typed (namestring (put-file (merge-pathnames name dir) (format nil "x = 1~%"))))))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (file "a.py"))
                                      (list :until (lambda ()
                                                     (member "textDocument/didOpen" (told log) :test #'string=)))
                                      "M-x t r u s t - p r o j e c t RET l"
                                      (list :until (lambda () (member "exit" (told log) :test #'string=)) 5)
                                      (format nil "C-x C-f C-a C-k ~a RET" (file "b.py"))
                                      (list :wait 0.3)
                                      (list :until (lambda ()
                                                     (false (tuatara.lsp::buffer-servers
                                                             (tuatara.buffer:find-buffer "b.py")))
                                                     t))))
          (tuatara.defaults::state-list-drop tuatara.defaults::*look-only* (list real))
          (tuatara.lsp::lsp-stop-all))
        (true (member "exit" (told log) :test #'string=))
        (is = 1 (count "textDocument/didOpen" (told log) :test #'string=))))))

(define-test (lsp restart-opens-the-project-buffers)
  ;; a server started anew is given every open file of its project, not the current one alone
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '()))
      (flet ((file (name) (rimu-typed (namestring (put-file (merge-pathnames name dir) (format nil "x = 1~%")))))
             (opened (count) (lambda () (= count (count "textDocument/didOpen" (told log) :test #'string=)))))
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (file "a.py")) (list :until (opened 1))
                                      (format nil "C-x C-f C-a C-k ~a RET" (file "b.py")) (list :until (opened 2))
                                      "M-x l s p - r e s t a r t RET" (list :until (opened 4) 5)))
          (dolist (name '("a.py" "b.py"))
            (let ((buffer (tuatara.buffer:find-buffer name))) (when buffer (tuatara.buffer:kill-buffer buffer))))
          (tuatara.lsp::lsp-stop-all))
        (is = 2 (count "initialize" (told log) :test #'string=))
        (is = 4 (count "textDocument/didOpen" (told log) :test #'string=))))))

(define-test (lsp edits-refused-for-changes-not-seen)
  ;; a server's edits of a file open with changes not saved, which that server was never given, are left
  ;; alone: they are of the file as saved
  (with-test-directory (dir)
    (let* ((server (fake-server (namestring dir)))
           (file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "first~%"))))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* '((python)))
           (tuatara-user:*untrusted-directories* '())
           (said nil) (text nil))
      (auto-save-session
       (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
             "n e w SPC"
             (list :until (lambda ()
                            (setf said (tuatara.lsp::lsp-apply-file-edits
                                        server (tuatara.defaults::path-uri file)
                                        (tuatara.text:json-read
                                         "[{\"range\": {\"start\": {\"line\": 0, \"character\": 0},
                                                     \"end\": {\"line\": 0, \"character\": 5}},
                                           \"newText\": \"FIRST\"}]"))
                                  text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "a.py")))
                            t))))
      (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "a.py"))
      (true (and (stringp said) (search "has changes its server has not seen" said)) "~a" said)
      (is string= (format nil "new first~%") text))))

(define-test (lsp stop-ends-what-a-server-started)
  ;; a server that does not end when told is ended with the programs it started
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (pid-file (merge-pathnames "child.pid" dir))
           (stand-in (namestring (merge-pathnames "test/stand-in-language-server.py"
                                                  (asdf:system-source-directory :tuatara))))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers*
             (list (list 'python (list "sh" "-c" (format nil "sleep 300 & echo $! > '~a'; python3 '~a' '~a'; sleep 300"
                                                        (namestring pid-file) stand-in (namestring log))))))
           (tuatara-user:*untrusted-directories* '())
           (file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "x = 1~%"))))
           (child nil))
      (flet ((alive-p (pid)
               (let ((stat (ignore-errors (alexandria:read-file-into-string (format nil "/proc/~d/stat" pid)))))
                 (and stat (not (search ") Z" stat))))))
        (unwind-protect
             (progn
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until (lambda () (member "textDocument/didOpen" (told log)
                                                                        :test #'string=)))
                                        (list :until (lambda () (tuatara.lsp::lsp-stop-all) t))))
               (setf child (parse-integer (alexandria:read-file-into-string pid-file) :junk-allowed t))
               (true (tuatara.runtime:wait-until (lambda () (not (alive-p child))) 8 :interval 1/10)))
          (when (and child (alive-p child)) (ignore-errors (sb-posix:kill child 9)))
          (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer))))))))

(define-test (lsp error-output-read-as-utf-8)
  ;; what a server writes on its error output is read as the UTF-8 it is written in
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (stand-in (namestring (merge-pathnames "test/stand-in-language-server.py"
                                                  (asdf:system-source-directory :tuatara))))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers*
             (list (list 'python (list "sh" "-c" (format nil "printf 'caf\\303\\251 ~
                                                              \\342\\200\\234q\\342\\200\\235\\n' >&2; ~
                                                              exec python3 '~a' '~a'"
                                                        stand-in (namestring log))))))
           (tuatara-user:*untrusted-directories* '())
           (file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "x = 1~%"))))
           (said nil))
      (unwind-protect
           (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                    (list :until (lambda ()
                                                   (let ((server (first (tuatara.lsp::buffer-servers
                                                                         (tuatara.buffer:find-buffer "a.py")))))
                                                     (setf said (and server (tuatara.lsp::lsp-said server))))))))
        (tuatara.lsp::lsp-stop-all)
        (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer))))
      (is equal (list "café “q”") said))))

(define-test (lsp blocks-not-served-asked-once)
  ;; a note's blocks in a project not trusted: no server takes them, and typing does not
  ;; ask again at each pause, only when its blocks change
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((file (namestring (merge-pathnames "u.org" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
           (tuatara-user:*untrusted-directories* '("/"))
           (tuatara-user:*typing-pause* 0.05)
           (calls 0))
      (alexandria:write-string-into-file (format nil "Words.~%~%#+begin_src python~%  x = 1~%#+end_src~%") file)
      (sb-int:encapsulate 'tuatara.lsp::lsp-connect 'count-calls
                          (lambda (f &rest arguments) (incf calls) (apply f arguments)))
      (unwind-protect
           (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) (list :wait 0.3)
                                    (list :until (lambda () (setf calls 0) t))
                                    "a" (list :wait 0.2) "b" (list :wait 0.2) "c" (list :wait 0.2)))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-connect 'count-calls)
        (tuatara.lsp::lsp-stop-all))
      (true (<= calls 1) "asked ~d times" calls))))

(define-test (lsp tick-rests-while-nothing-waits)
  ;; with servers running and nothing to send, the editor is not woken to look again;
  ;; a change waiting is looked at when it is due
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*lsp tick*") :text "x"))
         (tuatara.lsp::*lsp-servers* (list :running))
         (tuatara.lsp::*lsp-changed* '())
         (tuatara-user:*typing-pause* 0.5))
    (unwind-protect
         (progn
           (false (tuatara.lsp::lsp-tick nil))
           (setf tuatara.lsp::*lsp-changed* (list (cons buffer (get-internal-real-time))))
           (let ((due (tuatara.lsp::lsp-tick nil)))
             (true (and (realp due) (< 0.3 due 0.51)) "due in ~a" due)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp tangled-blocks-stay-in-the-project)
  ;; a note's blocks written to a file of its project are seen as that file; to one outside it, as the note
  (with-test-directory (dir)
    (let* ((root (merge-pathnames "proj/" dir))
           (tuatara.defaults::*modal-editing* nil)
           ;; a server not there: the project is trusted, and one there would start
           (tuatara-user:*language-servers* '((python ("tuatara-test-no-such-server"))))
           (uris '()))
      (ensure-directories-exist (merge-pathnames ".git/" root))
      (loop for (name tangle) in '(("in.org" "code.py") ("out.org" "../../escape.py"))
            do (alexandria:write-string-into-file (format nil "#+begin_src python :tangle ~a~%x = 1~%#+end_src~%" tangle)
                                                  (merge-pathnames name root)))
      (auto-save-session (list (format nil
                                       "C-x C-f C-a C-k ~a RET"
                                       (rimu-typed (namestring (merge-pathnames "in.org" root))))
                               (format nil
                                       "C-x C-f C-a C-k ~a RET"
                                       (rimu-typed (namestring (merge-pathnames "out.org" root))))
                               (list :until (lambda ()
                                              (setf uris
                                                    (mapcar (lambda (name) (second (first (tuatara.lsp::lsp-doc-specs
                                                                                           (tuatara.buffer:find-buffer name)))))
                                                            '("in.org" "out.org")))))))
      (true (and (first uris) (uiop:string-suffix-p (first uris) "/proj/code.py")))
      (true (and (second uris) (uiop:string-suffix-p (second uris) "/proj/out.org.py"))))))

(define-test (lsp placed-items-moved-when-wanted)
  ;; what servers said of places: those looked at moved alone, the same as all moved at once;
  ;; the marks beside lines and the hints found by halves, the same as looked for one by one
  (let* ((text (format nil "~{word~d ~}~%" (loop for i below 2000 collect i)))
         (b (tuatara.buffer:make-buffer "placed-items" :text (format nil "~a~a~a" text text text))))
    (unwind-protect
         (flet ((items () (coerce (loop for at from 0 below (- (tuatara.buffer:buffer-size b) 4) by 7
                                        collect (list at (+ at 4) :token))
                                  'simple-vector)))
           (tuatara.buffer::ensure-indexed b)
           (let ((lazy (tuatara.lsp::make-placed (tuatara.buffer:buffer-version b) (items)))
                 (eager (tuatara.lsp::make-placed (tuatara.buffer:buffer-version b) (items))))
             (dotimes (i 5)
               (tuatara.buffer:buffer-insert b (* 997 (1+ i)) "inserted")
               (tuatara.buffer:buffer-delete b (* 1301 (1+ i)) (+ 9 (* 1301 (1+ i))))
               ;; a few looked at in the middle, by halves
               (let ((from (* 1000 (1+ i))))
                 (loop for k from (tuatara.lsp::placed-first lazy b (lambda (item) (> (second item) from)))
                       repeat 20
                       do (tuatara.lsp::placed-item lazy k b))))
             (is equalp (tuatara.lsp::placed-items-now eager b) (tuatara.lsp::placed-items-now lazy b))))
      (tuatara.buffer:kill-buffer b)))
  (let ((b (tuatara.buffer:make-buffer "placed-diagnostics"
                                       :text (format nil "~{line ~d~%~}" (loop for i below 300 collect i)))))
    (unwind-protect
         (progn
           (tuatara.buffer::ensure-indexed b)
           (setf (tuatara.buffer:buffer-local b 'tuatara.lsp::lsp-diagnostics)
                 (list (cons :one (tuatara.lsp::make-placed
                                   (tuatara.buffer:buffer-version b)
                                   (loop for line from 0 below 300 by 3
                                         for at = (tuatara.buffer:buffer-goto-line b line)
                                         collect (tuatara.lsp::make-diagnostic at
                                                                               (+ at 2)
                                                                               (1+ (mod line 4))
                                                                               "wrong"
                                                                               "test")
                                         when (zerop (mod line 9))
                                           collect (tuatara.lsp::make-diagnostic (1+ at) (+ at 3) 1 "worse" "test"))))))
           (let* ((w (tuatara.display:make-window b :width 40 :height 30))
                  (rows (tuatara.display:window-layout-rows w 0 30))
                  (ready (tuatara.lsp::diagnostic-gutter-prepare nil w rows)))
             (loop for line from 0 below 25
                   do (is equal (multiple-value-list (tuatara.lsp::diagnostic-gutter-cell nil w nil line))
                          (multiple-value-list (tuatara.lsp::diagnostic-gutter-cell nil w nil line ready))))
             (is equal '("E" " " " " "·")
                 (loop for line below 4 collect (tuatara.lsp::diagnostic-gutter-cell nil w nil line ready)))
             (is = 2 (length (tuatara.lsp::diagnostics-in b 0 (tuatara.buffer:buffer-goto-line b 1))))))
      (tuatara.buffer:kill-buffer b))))

(define-test (lsp outermost-blocks-in-one-pass)
  ;; the blocks a fold of all hides: those inside no other, found after one sort, not by
  ;; comparing every pair
  (is equal '((0 10) (12 20)) (tuatara.lsp::outermost-ranges '((2 5) (0 10) (12 20) (0 10) (3 4) (12 15) (0 7))))
  (is equal '((0 10) (5 15)) (tuatara.lsp::outermost-ranges '((5 15) (0 10))))
  (flet ((seconds (n)
           (let ((ranges (loop for i below n append (list (list (* 10 i) (+ (* 10 i) 9))
                                                          (list (+ (* 10 i) 1) (+ (* 10 i) 5)))))
                 (start (thread-cpu-time)))
             (tuatara.lsp::outermost-ranges ranges)
             (/ (- (thread-cpu-time) start) internal-time-units-per-second))))
    ;; a few microseconds a block; a millisecond and more when every pair was compared
    (let ((each (/ (- (seconds 8000) (seconds 2000)) 12000)))
      (true (< each 0.00005) "~,2f µs for each more block" (* each 1000000)))))

(define-test (lsp capabilities-claimed-are-asked)
  ;; what the editor tells a server it can do, it does: every request it claims is made
  ;; somewhere in the client, and the kinds of names it takes are those it colours
  (let* ((source (with-output-to-string (out)
                   (dolist (file (directory (merge-pathnames "lisp/lsp/*.lisp"
                                                             (asdf:system-source-directory :tuatara))))
                     (write-string (uiop:read-file-string file) out))))
         (capabilities (tuatara.lsp::lsp-capabilities))
         (text-document (tuatara.text:json-get capabilities "textDocument"))
         ;; a capability named apart from the method that uses it
         (methods '(("synchronization" . "didOpen") ("callHierarchy" . "prepareCallHierarchy")
                    ("semanticTokens" . "semanticTokens/full"))))
    (loop for capability being the hash-keys of text-document
          do (let ((method (or (cdr (assoc capability methods :test #'string=)) capability)))
               (true (search (format nil "\"textDocument/~a\"" method) source) "~a is claimed but never asked for" capability)))
    (false (tuatara.text:json-get text-document "rename" "prepareSupport") "rename is claimed to be prepared")
    (is equalp (map 'vector #'car tuatara.defaults::*lsp-semantic-faces*)
        (tuatara.text:json-get text-document "semanticTokens" "tokenTypes"))))

(define-test (lsp messages-read-with-little-garbage)
  ;; a message of 2 MB (a long hover) read and decoded once: some 19 octets made for each of
  ;; its octets went to decoding it alone, as text that took what was not UTF-8 for a ?
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "message" dir)))
           (body (tuatara.text:string-octets (format nil
                                                     "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"contents\":\"~a\"}}"
                                                     (make-string (* 2 1024 1024) :initial-element #\x)))))
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (tuatara.text:string-octets (format nil "Content-Length: ~d~c~c~c~c" (length body) #\Return #\Newline #\Return #\Newline)) out)
        (write-sequence body out))
      (let ((consed (loop repeat 3
                          minimize (with-open-file (in path :element-type :default :external-format :latin-1)
                                     (let ((before (bytes-consed)))
                                       (is equal (* 2 1024 1024)
                                           (length (tuatara.text:json-get (tuatara.lsp::lsp-read-message in)
                                                                          "result"
                                                                          "contents")))
                                       (- (bytes-consed) before))))))
        (true (< consed (* 16 (length body))) "~,1f octets made for each octet" (/ consed (length body)))))))

;;; What a server makes of the changes sent: the text it has, kept beside the buffer's

(defun lsp-line-start (text line)
  "Where the 0-based LINE of TEXT begins, lines ended by CR LF, LF or CR alone
as a language server ends them; NIL past its last."
  (let ((at 0))
    (loop repeat line
          do (let ((end (position-if (lambda (c) (member c '(#\Return #\Newline))) text :start at)))
               (unless end (return-from lsp-line-start nil))
               (setf at (if (and (char= (char text end) #\Return) (< (1+ end) (length text))
                                 (char= (char text (1+ end)) #\Newline))
                            (+ end 2)
                            (1+ end)))))
    at))

(defun lsp-applied-index (text position encoding)
  "The index into TEXT, a string, of POSITION as a language server reads it,
counting ENCODING's units (:UTF-8 octets or :UTF-16 units) along its line;
NIL when it is not exactly at a character within the line."
  (let ((at (lsp-line-start text (tuatara.text:json-get position "line")))
        (character (tuatara.text:json-get position "character"))
        (units 0))
    (when at
      (loop while (< units character)
            do (when (or (>= at (length text)) (member (char text at) '(#\Return #\Newline)))
                 (return-from lsp-applied-index nil))
               (incf units (if (eq encoding :utf-8)
                               (tuatara.text:char-octet-length (char text at))
                               (if (> (char-code (char text at)) #xFFFF) 2 1)))
               (incf at))
      (and (= units character) at))))

(defun lsp-applied (text changes encoding)
  "TEXT with CHANGES, the contentChanges of a didChange, made one after
another as a language server makes them; NIL when a range is not exactly at
characters of the text it is made in."
  (loop for change across changes
        for range = (tuatara.text:json-get change "range")
        do (if (null range)
               (setf text (tuatara.text:json-get change "text"))
               (let ((start (lsp-applied-index text (tuatara.text:json-get range "start") encoding))
                     (end (lsp-applied-index text (tuatara.text:json-get range "end") encoding)))
                 (unless (and start end (<= start end))
                   (return nil))
                 (setf text
                       (concatenate 'string
                                    (subseq text 0 start)
                                    (tuatara.text:json-get change "text")
                                    (subseq text end))))))
  text)

(defun messages-written (server)
  "The messages written to SERVER, a stand-in with no program, since last
asked: each a JSON object, in order."
  (loop for sent = (sb-concurrency:receive-message-no-hang (tuatara.lsp::lsp-server-outbox server))
        while sent
        collect (tuatara.text:json-read
                 (tuatara.text:octets-string (if (functionp (cdr sent))
                                                 (tuatara.lsp::lsp-message-octets server (funcall (cdr sent)))
                                                 (cdr sent))))))

(defun server-taking-changes (encoding)
  "A ready stand-in language server with no program that takes changes as ranges, counting ENCODING's units."
  (let ((server (tuatara.lsp::make-lsp-server "kea" '("true") "/tmp/" 'python nil nil)))
    (setf (tuatara.lsp::lsp-server-status server) :ready
          (tuatara.lsp::lsp-server-encoding server) encoding
          (tuatara.lsp::lsp-server-capabilities server) (tuatara.text:json-object "textDocumentSync" 2))
    server))

(defun text-lines (text)
  "The lines of TEXT, a string, as a list: each ended by a line feed (a
carriage return before it kept in the line) or by a carriage return no line
feed follows, the last one too when nothing ends it."
  (let ((lines '()) (from 0))
    (dotimes (i (length text))
      (let ((c (char text i)))
        (when (or (char= c #\Newline)
                  (and (char= c #\Return) (not (and (< (1+ i) (length text)) (char= (char text (1+ i)) #\Newline)))))
          (push (subseq text from i) lines)
          (setf from (1+ i)))))
    (push (subseq text from) lines)
    (nreverse lines)))

(defun note-shadow-slowly (text language)
  "What a note's LANGUAGE blocks' document holds, TEXT the note: worked out
line by line from the whole text, an oracle for ORG-BLOCKS-SHADOW."
  (let* ((lines (coerce (text-lines text) 'vector))
         (shown (make-array (length lines) :initial-element ""))
         (open nil))
    (loop for line across lines
          for n from 0
          do (if open
                 (when (cl-ppcre:scan "(?i)^[ \\t]*#\\+end_src\\b" line)
                   (when (eq (tuatara.defaults::org-src-language (first open)) language)
                     (let* ((code (subseq lines (second open) n))
                            (indent (loop for l across code
                                          unless (zerop (length (string-trim '(#\Space #\Tab) l)))
                                            minimize (or (position-if-not (lambda (c)
                                                                            (member c '(#\Space #\Tab))) l) 0))))
                       (loop for l across code
                             for k from (second open)
                             for cut = (min (or indent 0) (length l))
                             for rest = (subseq l cut)
                             do (setf (aref shown k)
                                      (if (cl-ppcre:scan "^,+(\\*|#\\+)" rest) (subseq rest 1) rest)))))
                   (setf open nil))
                 (multiple-value-bind (match groups)
                     (cl-ppcre:scan-to-strings "(?i)^[ \\t]*#\\+begin_src[ \\t]+([^ \\t\\r]+)" line)
                   (when match (setf open (list (aref groups 0) (1+ n)))))))
    (format nil "~{~a~^~%~}" (coerce shown 'list))))

(defparameter *note-pieces*
  (vector "a" "x = 1" " " "  " "é" "😀" "中" (string #\Newline) (string #\Newline) (format nil "~c~c" #\Return #\Newline)
          (format nil "#+begin_src python~%")
          (format nil "  #+BEGIN_SRC python :tangle no~%")
          (format nil "#+end_src~%")
          (format nil "#+begin_src rust~%") (format nil "* Heading~%") ",*" ",#+" "#+end_src" "#+begin_src python")
  "Pieces random notes are built from: code, Org's block lines, headlines, escaping commas and line ends of each kind.")

(defun random-sync-session (encoding text shadow-language)
  "Edit a buffer holding TEXT at random, its changes sent to a stand-in
server counting ENCODING's units now and then, and check after each send that
the server's text, made from what it was sent, is the buffer's (or, with
SHADOW-LANGUAGE, the document of the note's blocks of that language); undo,
redo and a whole text swapped among the edits. Returns how many changes went
as ranges, and how many whole although the text was not swapped whole since
it was sent before (a swap, or a swap undone or done again, is sent whole)."
  (let* ((buffer (tuatara.buffer:make-buffer (format nil "sync-~a" (random 1000000)) :text text))
         (server (server-taking-changes encoding))
         (doc (tuatara.lsp::make-lsp-doc buffer (or shadow-language 'python) "file:///tmp/sync.py"
                                         (and shadow-language
                                              (lambda (b &optional doc stretches)
                                                (tuatara.lsp::org-blocks-shadow b shadow-language doc stretches)))))
         (tuatara.lsp::*lsp-doc-spec-functions* '())
         (model nil) (ranges 0) (whole 0) (sent nil))
    (flet ((expected () (let ((now (tuatara.buffer:buffer-string buffer)))
                          (if shadow-language (note-shadow-slowly now shadow-language) now)))
           (take (messages)
             (dolist (message messages)
               (let ((params (tuatara.text:json-get message "params")))
                 (cond ((equal (tuatara.text:json-get message "method") "textDocument/didOpen")
                        (setf model (tuatara.text:json-get params "textDocument" "text")))
                       ((equal (tuatara.text:json-get message "method") "textDocument/didChange")
                        (let ((changes (tuatara.text:json-get params "contentChanges")))
                          (cond ((every (lambda (c) (tuatara.text:json-get c "range")) changes) (incf ranges))
                                ((not (eq :whole (tuatara.text:version-batches
                                                  sent (tuatara.buffer:buffer-version buffer))))
                                 (incf whole)))
                          (setf model (and model (lsp-applied model changes encoding))))))))))
      (unwind-protect
           (progn
             (setf (tuatara.lsp::lsp-doc-servers doc) (list server)
                   (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
             (tuatara.lsp::lsp-open-document server doc)
             (take (messages-written server))
             (setf sent (tuatara.buffer:buffer-version buffer))
             (is string= (expected) model)
             (dotimes (step 40)
               (let ((now (tuatara.buffer:buffer-string buffer)))
                 (case (random 12)
                   ((0 1) (tuatara.buffer:buffer-undo buffer))
                   (2 (tuatara.buffer:buffer-redo buffer))
                   (3 (when (zerop (random 4))
                        (let ((rope (tuatara.text:string->rope (concatenate 'string now "x")))
                              (size (tuatara.buffer:buffer-size buffer)))
                          (tuatara.buffer:buffer-swap-text buffer rope (lambda (p bias) (declare (ignore bias)) p)
                                                           (lambda (p bias) (declare (ignore bias)) (min p size))))))
                   (t (tuatara.buffer:buffer-edit buffer (random-batch now)))))
               (when (or (zerop (random 3)) (= step 39))
                 (tuatara.lsp::lsp-send-text buffer)
                 (take (messages-written server))
                 (setf sent (tuatara.buffer:buffer-version buffer))
                 (let ((expected (expected)))
                   (unless (string= expected model)
                     (is string= expected model "after step ~a, the server counting ~a" step encoding)
                     (return)))
                 ;; where the note's code lines are, kept as a fresh look at the note finds them
                 (when shadow-language
                   (let ((fresh (nth-value 1 (tuatara.lsp::org-blocks-shadow buffer shadow-language))))
                     (unless (equalp fresh (tuatara.lsp::lsp-doc-skipped doc))
                       (is equalp fresh (tuatara.lsp::lsp-doc-skipped doc) "after step ~a" step)
                       (return)))))))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))
    (values ranges whole)))

(define-test (lsp changes-sent-make-the-text)
  ;; a server counting octets or UTF-16 units, given what changed at each pause, has the buffer's
  ;; text: random edits of letters of up to four octets, CR LF, LF and carriage returns alone,
  ;; undone and done again; sent as ranges, lines ending at a carriage return alone as the
  ;; server ends them; the same sessions each time, so that how many go as ranges is not left to
  ;; chance
  (let ((ranges 0) (whole 0) (*random-state* (sb-ext:seed-random-state 1850)))
    (dotimes (round 40)
      (let ((*alphabet* (if (< round 20) (concatenate 'vector *note-pieces* (list (string #\Return)
                                                                                  (string #\Return))) *note-pieces*)))
        (multiple-value-bind (r w) (random-sync-session (if (evenp round) :utf-16 :utf-8) (random-text 1000) nil)
          (incf ranges r) (incf whole w))))
    (true (> ranges (* 3 whole)) "~a sent as ranges, ~a whole" ranges whole)))

(define-test (lsp block-changes-make-the-document)
  ;; the same for a note's Python blocks: blocks begun, ended, indented and escaped at random, the
  ;; document of their code made by the server from what changed is the one the note has; the
  ;; same sessions each time
  (let ((ranges 0) (whole 0) (*random-state* (sb-ext:seed-random-state 1851))
        (python (tuatara.defaults::org-src-language "python")))
    (dotimes (round 40)
      (let ((*alphabet* (if (< round 20) *note-pieces* (remove #\Return *note-pieces* :test #'find))))
        (multiple-value-bind (r w) (random-sync-session (if (evenp round) :utf-16 :utf-8) (random-text 1000) python)
          (when (>= round 20) (incf ranges r) (incf whole w)))))
    (true (> ranges (* 3 whole)) "~a sent as ranges, ~a whole" ranges whole)))

(defun note-of-blocks (count)
  "An Org note of COUNT headlines, each with prose and a Python block."
  (with-output-to-string (out)
    (dotimes (n count)
      (format out "* Heading ~d~%~%Some prose ~d.~%~%#+begin_src python~%  def f_~d(x):~%      return x + ~d~%#+end_src~%~%" n n n n))))

(define-test (lsp block-changes-cost-little-for-each-block)
  ;; a letter typed in a block of a long note: the pause sends that letter, and what it makes
  ;; grows by little for each block more in the note: some 33 octets, where making the whole
  ;; code again and sending it took some 4,600
  (flet ((pause (count)
           (let* ((text (note-of-blocks count))
                  (buffer (tuatara.buffer:make-buffer (format nil "blocks-~a-~a" count (random 1000000)) :text text))
                  (server (server-taking-changes :utf-16))
                  (python (tuatara.defaults::org-src-language "python"))
                  (doc (tuatara.lsp::make-lsp-doc buffer python "file:///tmp/blocks.org.py"
                                                       (lambda (b &optional doc stretches)
                                                         (tuatara.lsp::org-blocks-shadow b python doc stretches))))
                  (tuatara.lsp::*lsp-doc-spec-functions* '()))
             (unwind-protect
                  (progn
                    (setf (tuatara.lsp::lsp-doc-servers doc) (list server)
                          (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
                    (tuatara.lsp::lsp-open-document server doc)
                    (messages-written server)
                    (loop repeat 3
                          for at = (+ 8 (search "return x" text :start2 (floor (length text) 2))) then (1+ at)
                          do (tuatara.buffer:buffer-insert buffer at "y")
                          minimize (let ((before (bytes-consed)))
                                     (tuatara.lsp::lsp-send-text buffer)
                                     (prog1 (- (bytes-consed) before)
                                       (let ((sent (messages-written server)))
                                         (is equal "y"
                                             (tuatara.text:json-get (aref (tuatara.text:json-get (first sent)
                                                                                                 "params"
                                                                                                 "contentChanges") 0)
                                                                    "text")))))))
               (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
               (tuatara.buffer:kill-buffer buffer)))))
    (let* ((small (pause 2000)) (large (pause 4000))
           (each (/ (- large small) 2000.0)))
      (true (< each 300) "~,1f octets made for each block more" each))))

(define-test (lsp size-of-what-is-sent-bounded)
  ;; *lsp-largest-document* bounds what a server is sent: a long note with a small block is
  ;; served, its blocks larger than it are not, nor a file larger than it
  (with-test-directory (dir)
    (let ((tuatara.lsp::*lsp-largest-document* 4000)
          (tuatara.lsp::*lsp-doc-spec-functions* (list 'tuatara.lsp::org-block-doc-specs))
          (prose (with-output-to-string (out) (loop repeat 150 do (format out "Words of prose, no code at all.~%"))))
          (buffers '()))
      (flet ((visiting (name text mode)
               (let ((buffer (tuatara.buffer:make-buffer name
                                                         :text text
                                                         :file (namestring (merge-pathnames name dir)))))
                 (push buffer buffers)
                 (tuatara.defaults::set-major-mode buffer mode)
                 buffer))
             (languages (buffer) (mapcar (lambda (spec) (tuatara.defaults::language-name (first spec)))
                                         (tuatara.lsp::lsp-doc-specs buffer))))
        (unwind-protect
             (let ((small (visiting "small.org"
                                    (format nil "~a#+begin_src python~%x = 1~%#+end_src~%" prose)
                                    'tuatara.defaults::org-mode))
                   (large (visiting "large.org"
                                    (format nil "#+begin_src python~%~a#+end_src~%" prose)
                                    'tuatara.defaults::org-mode))
                   (file (visiting "large.py" prose 'tuatara.defaults::python-mode)))
               (true (> (tuatara.buffer:buffer-size small) 4000))
               (is equal '(tuatara.defaults::python) (languages small))
               (is equal '() (languages large))
               (is equal '() (languages file))
               (true (search "larger than *lsp-largest-document*" (tuatara.lsp::lsp-unserved-words file '(t)))))
          (mapc #'tuatara.buffer:kill-buffer buffers))))))

(define-test (lsp large-note-blocks-found-unparsed)
  ;; what servers see of a large note is found from the lines that may begin or end a block, the
  ;; note not parsed whole: a block under a COMMENT headline left out, one under a headline with
  ;; the word in its title kept, and seen by the note's name, as no line names :tangle
  (with-test-directory (dir)
    (let* ((tuatara.lsp::*lsp-doc-spec-functions* (list 'tuatara.lsp::org-block-doc-specs))
           (tuatara.lsp::*lsp-largest-document* most-positive-fixnum)
           (tuatara-user:*language-servers* '((python ("tuatara-test-no-such-server"))
                                              (rust ("tuatara-test-no-such-server"))
                                              (bash ("tuatara-test-no-such-server"))))
           (prose (with-output-to-string (out) (loop repeat 400 do (format out "Words of prose, no code at all.~%"))))
           (buffer (tuatara.buffer:make-buffer
                    "large-note.org"
                    :file (namestring (merge-pathnames "large-note.org" dir))
                    :text (format nil "* COMMENT Old~%#+begin_src rust~%fn main() {}~%#+end_src~%~
                                       * Notes on COMMENT words~%~a#+begin_src python~%x = 1~%#+end_src~%~
                                       ** Below~%#+begin_src bash~%echo~%#+end_src~%"
                                  prose))))
      (unwind-protect
           (progn
             (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::org-mode)
             (true (> (tuatara.buffer:buffer-size buffer) tuatara.defaults::*org-parse-at-once*))
             (multiple-value-bind (specs parses)
                 (counting-calls (tuatara.defaults::org-parts-snapshot) (tuatara.lsp::lsp-doc-specs buffer))
               (is equal '(tuatara.defaults::python tuatara.defaults::bash)
                   (mapcar (lambda (spec) (tuatara.defaults::language-name (first spec))) specs))
               (true (every (lambda (spec) (search "large-note.org." (second spec))) specs))
               (is = 0 parses)))
        (tuatara.buffer:kill-buffer buffer)))))

(defun one-doc-session (text &optional shadow-language)
  "A buffer holding TEXT, made for the tests below, with its document open in
a stand-in server with no program, and that server: three values. With
SHADOW-LANGUAGE, the document is that language's blocks of the note."
  (let* ((buffer (tuatara.buffer:make-buffer (format nil "one-~a" (random 1000000)) :text text))
         (server (server-taking-changes :utf-16))
         (doc (tuatara.lsp::make-lsp-doc buffer (or shadow-language 'python) "file:///tmp/one.py"
                                         (and shadow-language
                                              (lambda (b &optional doc stretches)
                                                (tuatara.lsp::org-blocks-shadow b shadow-language doc stretches))))))
    (setf (tuatara.lsp::lsp-doc-servers doc) (list server)
          (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
    (push doc (tuatara.lsp::lsp-server-documents server))
    (tuatara.lsp::lsp-open-document server doc)
    (values buffer doc server)))

(defun server-text (server text)
  "TEXT, what SERVER had, as the messages written to it since make it."
  (dolist (m (messages-written server) text)
    (let ((params (tuatara.text:json-get m "params")))
      (cond ((equal (tuatara.text:json-get m "method") "textDocument/didOpen")
             (setf text (tuatara.text:json-get params "textDocument" "text")))
            ((equal (tuatara.text:json-get m "method") "textDocument/didChange")
             (setf text (lsp-applied text (tuatara.text:json-get params "contentChanges") :utf-16)))))))

(define-test (lsp changes-reach-servers-when-another-attaches)
  ;; a change not yet sent when a second server is given the document at the pause, its entry
  ;; already taken off the waiting changes: the first server is sent it all the same
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '()))
    (multiple-value-bind (buffer doc first) (one-doc-session (format nil "x = 1~%y = 2~%"))
      (unwind-protect
           (let ((second (server-taking-changes :utf-16))
                 (had (server-text first nil)))
             (tuatara.buffer:buffer-insert buffer 0 (format nil "z = 0~%"))
             (tuatara.lsp::lsp-attach second doc)
             (tuatara.lsp::lsp-send-text buffer)
             (is string= (tuatara.buffer:buffer-string buffer) (server-text first had))
             (is string= (tuatara.buffer:buffer-string buffer) (server-text second nil)))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp edits-placed-in-the-text-they-name)
  ;; a server's changes naming the text they were worked out for are placed in it, moved with what was
  ;; sent since; changes of a text no longer kept are left alone
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '())
        (tuatara-user:*untrusted-directories* '()))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "abc~%def~%"))
      (unwind-protect
           (flet ((edit (version)
                    (tuatara.text:json-read
                     (format nil "{\"documentChanges\": [{\"textDocument\": {\"uri\": \"file:///tmp/one.py\",
                                                                         \"version\": ~d},
                                                       \"edits\": [{\"range\": {\"start\": {\"line\": 1,
                                                                                            \"character\": 0},
                                                                                 \"end\": {\"line\": 1,
                                                                                          \"character\": 3}},
                                                                     \"newText\": \"DEF\"}]}]}"
                             version))))
             (let ((first (tuatara.lsp::lsp-doc-version doc)))
               (tuatara.buffer:buffer-insert buffer 4 "XX")
               (tuatara.lsp::lsp-send-text buffer)
               (is eql 1 (tuatara.lsp::lsp-apply-workspace-edit server (edit first)))
               (is string= (format nil "abc~%XXDEF~%") (tuatara.buffer:buffer-string buffer))
               (multiple-value-bind (done said) (tuatara.lsp::lsp-apply-workspace-edit server (edit 99))
                 (is eql 0 done)
                 (true (search "has changed since" (or said "")) "~a" said))
               (is string= (format nil "abc~%XXDEF~%") (tuatara.buffer:buffer-string buffer))))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp hints-off-keeps-lenses)
  ;; inlay hints turned off leave the code lenses shown; a document forgotten by the server whose lenses are
  ;; shown lets them go
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '()))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "abc~%def~%"))
      (unwind-protect
           (flet ((keys () (mapcar #'car (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-hints))))
             (tuatara.lsp::keep-placed buffer 'tuatara.lsp::lsp-hints doc (vector (list 3 3 ": int")))
             (tuatara.lsp::keep-placed buffer 'tuatara.lsp::lsp-hints (cons doc :lenses)
                                       (vector (list 3 3 "  1 use" :code-lens)))
             (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-lenses) (list server))
             (tuatara.lsp::forget-hints buffer)
             (is equal (list (cons doc :lenses)) (keys))
             (tuatara.lsp::lsp-forget-document server doc)
             (false (keys))
             (false (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-lenses)))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp questions-at-rest-taken-back)
  ;; a question asked as the cursor rests is given a time and taken back when asked anew; one a thread gave up
  ;; waiting for is taken back too; the question to end asked of a server stopped leaves nothing waiting
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '())
        (tuatara.lsp::*lsp-deadlines* '())
        (tuatara.lsp::*lsp-inbox* (sb-concurrency:make-queue)))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "abc def~%"))
      (declare (ignore doc))
      (unwind-protect
           (flet ((methods ()
                    (mapcar (lambda (m) (tuatara.text:json-get m "method")) (messages-written server))))
             (setf (tuatara.lsp::lsp-server-capabilities server)
                   (tuatara.text:json-object "textDocumentSync" 2 "hoverProvider" t))
             (methods)
             (tuatara.lsp::lsp-echo-hover buffer 1)
             (tuatara.lsp::lsp-echo-hover buffer 5)
             (is equal '("textDocument/hover" "$/cancelRequest" "textDocument/hover") (methods))
             (true (find server tuatara.lsp::*lsp-deadlines* :key #'second))
             (let ((promise (tuatara.lsp::lsp-promise server "textDocument/documentSymbol" nil)))
               (is eq :timeout (nth-value 1 (tuatara.lsp::lsp-promise-wait promise :seconds 0.05)))
               (tuatara.lsp::lsp-take-in)
               (is equal '("textDocument/documentSymbol" "$/cancelRequest") (methods)))
             (clrhash (tuatara.lsp::lsp-server-waiting server))
             (tuatara.lsp::lsp-stop server)
             (is = 0 (hash-table-count (tuatara.lsp::lsp-server-waiting server))))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp pause-looks-at-no-other-buffer)
  ;; at a pause, a file seen whole is not looked at again for a note's blocks, and a note's key does not grow
  ;; with the files open
  (let ((tuatara.lsp::*lsp-doc-spec-functions* (list 'tuatara.lsp::org-block-doc-specs))
        (asked 0))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "abc~%"))
      (declare (ignore server))
      ;; the document in the buffer's language, as one opened by a server is
      (setf (tuatara.lsp::lsp-doc-language doc) (tuatara.defaults::buffer-language buffer))
      (sb-int:encapsulate 'tuatara.lsp::lsp-refusal 'count (lambda (f b) (incf asked) (funcall f b)))
      (unwind-protect
           (progn (tuatara.buffer:buffer-insert buffer 0 "x")
                  (tuatara.lsp::lsp-send-text buffer)
                  (is = 0 asked))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-refusal 'count)
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer))))
  (with-test-directory (dir)
    (let ((note (tuatara.buffer:make-buffer "key.org" :text (format nil "#+begin_src python~%x = 1~%#+end_src~%")))
          (others '()))
      (setf (tuatara.buffer:buffer-file note) (merge-pathnames "key.org" dir))
      (tuatara.defaults::set-major-mode note 'tuatara.defaults::org-mode)
      (flet ((garbage ()
               (tuatara.lsp::org-block-specs-key note)
               (let ((before (bytes-consed)))
                 ;; the count moves in steps of an allocation region (32 KiB): enough calls that a
                 ;; cost for each file open would be far past one step
                 (loop repeat 1000 do (tuatara.lsp::org-block-specs-key note))
                 (- (bytes-consed) before))))
        (unwind-protect
             (let ((alone (garbage)))
               (dotimes (i 200)
                 (let ((other (tuatara.buffer:make-buffer (format nil "other-~d" i) :text "")))
                   (setf (tuatara.buffer:buffer-file other) (merge-pathnames (format nil "other-~d.txt" i) dir))
                   (push other others)))
               (let ((many (garbage)))
                 (true (< many (+ alone 40000)) "~d octets alone, ~d with 200 files open" alone many)))
          (mapc #'tuatara.buffer:kill-buffer (cons note others)))))))

(define-test (lsp folds-placed-in-the-text-sent)
  ;; a server's blocks are lines of the text it was sent, moved with what was typed while it worked
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '())
        (tuatara.lsp::*lsp-deadlines* '()))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "def f():~%  x~%  y~%z~%"))
      (declare (ignore doc))
      (unwind-protect
           (let ((folds :none))
             (setf (tuatara.lsp::lsp-server-capabilities server)
                   (tuatara.text:json-object "textDocumentSync" 2 "foldingRangeProvider" t))
             (messages-written server)
             (tuatara.lsp::lsp-ask-folding-ranges buffer (lambda (found) (setf folds found)))
             (let ((id (tuatara.text:json-get (first (messages-written server)) "id")))
               (tuatara.buffer:buffer-insert buffer 0 (format nil "new~%"))
               (tuatara.lsp::lsp-take-in-message
                server (tuatara.text:json-object "id" id "result"
                                                 (vector (tuatara.text:json-object "startLine" 0 "endLine" 2)))))
             (let ((text (tuatara.buffer:buffer-string buffer)))
               (is equal (list (list (1+ (search ":" text)) (search (format nil "~%z") text))) folds)))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp uses-shown-found-not-moved)
  ;; while a name's uses are shown, a key typed moves only the use the cursor is in, not all of them
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*uses*")
                                             :text (with-output-to-string (out)
                                                     (dotimes (i 2000) (format out "ab   ")))))
         (moved 0))
    (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-symbol-highlights)
          (tuatara.lsp::make-placed (tuatara.buffer:buffer-version buffer)
                                    (coerce (loop for i below 2000
                                                  collect (list (* 5 i) (+ 2 (* 5 i)) :symbol-highlight))
                                            'simple-vector)))
    (sb-int:encapsulate 'tuatara.lsp::move-placed-item 'count
                        (lambda (f &rest arguments) (incf moved) (apply f arguments)))
    (unwind-protect
         (progn (tuatara.buffer:buffer-insert buffer 5001 "x")
                (true (tuatara.lsp::symbol-highlights-here-p buffer 5001))
                (true (tuatara.lsp::symbol-highlights-here-p buffer 5003))
                (false (tuatara.lsp::symbol-highlights-here-p buffer 5004))
                (true (< moved 50) "~d moved" moved))
      (sb-int:unencapsulate 'tuatara.lsp::move-placed-item 'count)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp colouring-left-to-another-server)
  ;; a language's tools can leave colouring by a server's tokens to another of its servers, as every other
  ;; thing a server shows
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '())
        (tuatara-user:*lsp-semantic-tokens* t))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "abc~%"))
      (sb-int:encapsulate 'tuatara.lsp::language-tools 'except
                          (lambda (f language) (declare (ignore f language)) '(:except (("kea" "semantic-tokens")))))
      (unwind-protect
           (progn
             (setf (tuatara.lsp::lsp-server-capabilities server)
                   (tuatara.text:json-object "textDocumentSync" 2
                                             "semanticTokensProvider" (tuatara.text:json-object "full" t)))
             (messages-written server)
             (tuatara.lsp::lsp-ask-tokens doc)
             (is equal '() (messages-written server)))
        (sb-int:unencapsulate 'tuatara.lsp::language-tools 'except)
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp server-text-painted-without-controls)
  ;; a server's words holding an escape sequence (a compiler quoting a line of a file) reach no terminal as
  ;; one: every row painted goes through DISPLAYABLE, its control characters made question marks
  (let ((words (format nil "expected ~c]52;c;aGk=~c~c[2J" #\Esc #\Bel #\Esc)))
    (false (find-if (lambda (c) (< (char-code c) 32)) (tuatara.display:displayable words)))))

(define-test (lsp documents-grown-too-large-closed)
  ;; a file, and a note's blocks, grown past *lsp-largest-document* as typing goes on: closed at
  ;; the next pause, not sent, whether or not notes' blocks are looked for
  (dolist (functions (list '() (list 'tuatara.lsp::org-block-doc-specs)))
    (let ((tuatara.lsp::*lsp-doc-spec-functions* functions)
          (tuatara.lsp::*lsp-largest-document* 1000)
          (python (tuatara.defaults::org-src-language "python"))
          (paste (make-string 2000 :initial-element #\a)))
      (multiple-value-bind (buffer doc server) (one-doc-session (format nil "x = 1~%"))
        (declare (ignore doc))
        (unwind-protect
             (progn (server-text server nil)
                    (tuatara.buffer:buffer-insert buffer 0 paste)
                    (tuatara.lsp::lsp-send-text buffer)
                    (false (tuatara.lsp::buffer-docs buffer))
                    (false (find "textDocument/didChange" (messages-written server)
                                 :key (lambda (m) (tuatara.text:json-get m "method")) :test #'equal)))
          (tuatara.buffer:kill-buffer buffer)))
      (multiple-value-bind (buffer doc server)
          (one-doc-session (format nil "* Note~%#+begin_src python~%x = 1~%#+end_src~%") python)
        (declare (ignore doc))
        (unwind-protect
             (progn (server-text server nil)
                    (tuatara.buffer:buffer-insert buffer (+ 2
                                                            (search "x =" (tuatara.buffer:buffer-string buffer))) paste)
                    (tuatara.lsp::lsp-send-text buffer)
                    (false (tuatara.lsp::buffer-docs buffer))
                    (false (find "textDocument/didChange" (messages-written server)
                                 :key (lambda (m) (tuatara.text:json-get m "method")) :test #'equal)))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (lsp prose-of-a-note-sends-nothing)
  ;; words typed in the prose of a note around its Python block: the server is told nothing, the
  ;; number of the text kept; typed in the block, it is told
  (let ((tuatara.lsp::*lsp-doc-spec-functions* (list 'tuatara.lsp::org-block-doc-specs))
        (python (tuatara.defaults::org-src-language "python")))
    (multiple-value-bind (buffer doc server)
        (one-doc-session (format nil "* Note~%Some words.~%#+begin_src python~%x = 1~%#+end_src~%") python)
      (unwind-protect
           (let ((version (progn (server-text server nil) (tuatara.lsp::lsp-doc-version doc))))
             (tuatara.buffer:buffer-insert buffer (search "words" (tuatara.buffer:buffer-string buffer)) "more ")
             (tuatara.lsp::lsp-send-text buffer)
             (false (messages-written server))
             (is = version (tuatara.lsp::lsp-doc-version doc))
             (tuatara.buffer:buffer-insert buffer (search "x =" (tuatara.buffer:buffer-string buffer)) "y = 2; ")
             (tuatara.lsp::lsp-send-text buffer)
             (true (find "textDocument/didChange" (messages-written server)
                         :key (lambda (m) (tuatara.text:json-get m "method")) :test #'equal)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp change-within-a-character-sent)
  ;; octets changed within a letter (as a package may, by octet positions): the server is still
  ;; sent the text, and changes go on being sent after it
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '()))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "é = 1~%"))
      (declare (ignore doc))
      (unwind-protect
           (let ((had (server-text server nil)))
             ;; é's second octet made è's
             (tuatara.buffer:buffer-edit buffer
                                         (vector (tuatara.text:make-edit 1 2 (coerce #(#xA8) 'tuatara.text:octets))))
             (tuatara.lsp::lsp-send-text buffer)
             (setf had (server-text server had))
             (is string= (format nil "è = 1~%") had)
             (tuatara.buffer:buffer-insert buffer 0 "a")
             (tuatara.lsp::lsp-send-text buffer)
             (is string= (format nil "aè = 1~%") (server-text server had)))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp whole-text-made-by-the-writer)
  ;; a server taking the whole text is sent it as a closure: the editor's thread builds no string
  ;; of the file and writes no JSON of it, whatever its size
  (let ((text (make-string 200000 :initial-element #\x))
        (server (server-taking-changes :utf-16)))
    (setf (tuatara.lsp::lsp-server-capabilities server) (tuatara.text:json-object "textDocumentSync" 1))
    (multiple-value-bind (buffer doc) (one-doc-session text)
      (declare (ignore doc))
      (messages-written server)
      (let* ((buffer-doc (first (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs)))
             (strings (nth-value 1 (counting-calls (tuatara.text:rope-string)
                                     (setf (tuatara.lsp::lsp-doc-servers buffer-doc) (list server))
                                     (tuatara.buffer:buffer-insert buffer 0 "y")
                                     (tuatara.lsp::lsp-send-doc buffer-doc)))))
        (is = 0 strings))
      (let ((sent (messages-written server)))
        (is = 1 (length sent))
        (is = 200001 (length (tuatara.text:json-get (first sent) "params" "contentChanges" 0 "text")))))))

(defun silent-server-session (capability)
  "A buffer with its document open in a ready stand-in server with no program,
which offers CAPABILITY and never answers: the buffer and the server."
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%"))
    (declare (ignore doc))
    (setf (tuatara.lsp::lsp-server-capabilities server)
          (tuatara.text:json-object "textDocumentSync" 2 capability t))
    (values buffer server)))

(define-test (lsp no-answer-said-not-read-as-nothing-found)
  ;; a server that does not answer in time is said not to have answered; it is not read as
  ;; knowing no places
  (let ((tuatara.lsp::*lsp-wait* 0.05))
    (multiple-value-bind (buffer server) (silent-server-session "definitionProvider")
      (declare (ignore server))
      (with-messages-said (said)
        (let ((found :none))
          (funcall (tuatara.command::later-start
                    (tuatara.lsp::lsp-locations buffer "textDocument/definition" "definitionProvider" "goto-definition"
                                                (lambda () :own)))
                   (lambda (definitions) (setf found definitions)))
          (sleep 0.1)
          (tuatara.lsp::lsp-give-up-late)
          (true (search "no answer within" (said)) "~a" (said))
          (is eq :own found "what the mode finds, not \"none\""))))
    (multiple-value-bind (buffer server) (silent-server-session "foldingRangeProvider")
      (declare (ignore server))
      (with-messages-said (said)
        (let ((start (monotonic-seconds)))
          ;; asked in the background: back at once, not after *lsp-wait*
          (tuatara.lsp::lsp-ask-folding-ranges buffer (lambda (ranges) (declare (ignore ranges)) (error "answered")))
          (true (< (- (monotonic-seconds) start) 0.04)))
        (sleep 0.1)
        (tuatara.lsp::lsp-give-up-late)
        (true (search "no answer within" (said)) "~a" (said))))))

(define-test (lsp formatter-of-a-file-lying-in-tmp)
  ;; a file directly in /tmp is formatted: its directory is not shown to the program, which is
  ;; given the text on its standard input
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "The sandbox is not ready here" (true nil))
      (let ((tuatara.lsp::*format-in-sandbox* t)
            (input (tuatara.text:string-octets (format nil "a  b~%"))))
        (multiple-value-bind (output said)
            (tuatara.lsp::formatter-output "/usr/bin/cat" '() input "/tmp/" (list nil))
          (is equalp (coerce input 'list) (coerce output 'list) "~a" said)))))

(define-test (lsp server-cannot-pass-for-the-reader)
  ;; what the thread reading a server says of it never comes as a message: a server sending the
  ;; words that thread once used is taken as sending nothing it knows
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%"))
    (declare (ignore buffer doc))
    (tuatara.lsp::lsp-take-in-message server (tuatara.text:json-object "tuatara-ended" "it says so"))
    (is eq :ready (tuatara.lsp::lsp-server-status server))))

(define-test (lsp completion-left-as-the-server-sent-it)
  ;; a completion's details asked for once, the completion itself not marked for it
  (let ((server (server-taking-changes :utf-16))
        (item (tuatara.text:json-object "label" "total")))
    (setf (tuatara.lsp::lsp-server-capabilities server)
          (tuatara.text:json-object "completionProvider" (tuatara.text:json-object "resolveProvider" t)))
    (tuatara.lsp::lsp-resolve-completion server item)
    (tuatara.lsp::lsp-resolve-completion server item)
    (is equal '("total") (loop for key being the hash-keys of item collect (gethash key item)))
    (is = 1 (count "completionItem/resolve" (messages-written server)
                   :key (lambda (m) (tuatara.text:json-get m "method")) :test #'equal))))

(define-test (lsp events-kept-counted)
  ;; the last messages kept to about their number, counted as they come, never walked to count them
  (let ((list '()) (count 0))
    (dotimes (i 3000)
      (setf (values list count) (tuatara.lsp::push-capped i list count 10)))
    (is = count (length list))
    (true (<= 10 count 20))
    (is = 2999 (first list))))

(define-test (lsp answer-given-to-the-thread-waiting)
  ;; an answer a thread waits for is given it by the thread reading the server, not left for the
  ;; editor's thread to take in; what no thread waits for goes to the editor's thread
  (let* ((tuatara.lsp::*lsp-inbox* (sb-concurrency:make-queue))
         (server (server-taking-changes :utf-16))
         (promise (tuatara.lsp::lsp-promise server "textDocument/documentSymbol" nil))
         (got nil)
         (waiter (sb-thread:make-thread
                  (lambda () (setf got (multiple-value-list (tuatara.lsp::lsp-promise-wait promise :seconds 5)))))))
    (tuatara.lsp::lsp-receive server (tuatara.text:json-object "jsonrpc" "2.0"
                                                               "id" (tuatara.lsp::lsp-promise-id promise) "result" 5)
                              0)
    (sb-thread:join-thread waiter :timeout 5)
    (is equal '(5 nil) got)
    (true (sb-concurrency:queue-empty-p tuatara.lsp::*lsp-inbox*))
    (tuatara.lsp::lsp-receive server (tuatara.text:json-object "jsonrpc" "2.0" "id" 999 "result" 1) 0)
    (false (sb-concurrency:queue-empty-p tuatara.lsp::*lsp-inbox*))
    (sb-concurrency:dequeue tuatara.lsp::*lsp-inbox*)))

(define-test (lsp calls-and-places-asked-in-the-background)
  ;; the places a thing is used and the calls of a function asked without waiting: back at once,
  ;; a server that does not answer said so once its time is up
  (let ((tuatara.lsp::*lsp-wait* 0.05))
    (dolist (capability '("referencesProvider" "callHierarchyProvider"))
      (multiple-value-bind (buffer server) (silent-server-session capability)
        (declare (ignore server))
        (with-messages-said (said)
          (let ((start (monotonic-seconds)))
            (if (equal capability "referencesProvider")
                (tuatara.lsp::lsp-ask-locations buffer "textDocument/references" capability "goto-reference"
                                                (lambda (found) (declare (ignore found)) (error "answered"))
                                                :position 0)
                (tuatara.lsp::lsp-ask-calls buffer 0 :incoming
                                            (lambda (found name) (declare (ignore found name)) (error "answered"))))
            (true (< (- (monotonic-seconds) start) 0.04)))
          (sleep 0.1)
          (tuatara.lsp::lsp-give-up-late)
          (true (search "no answer within" (said)) "~a" (said)))))))

(define-test (lsp completion-definitions-and-selections-asked-in-the-background)
  ;; completion, definitions and the selection's pieces asked without waiting: a later answer
  ;; back at once, what the mode offers given once the server is given up
  (let ((tuatara.lsp::*lsp-wait* 0.05))
    (dolist (capability '("completionProvider" "definitionProvider" "selectionRangeProvider"))
      (multiple-value-bind (buffer server) (silent-server-session capability)
        (declare (ignore server))
        (with-messages-said (said)
          (let* ((start (monotonic-seconds))
                 (got :none)
                 (asked (cond ((equal capability "completionProvider")
                               (tuatara.lsp::lsp-completion-at-point buffer 0 (lambda () :own)))
                              ((equal capability "definitionProvider")
                               (tuatara.lsp::lsp-locations buffer "textDocument/definition" capability
                                                           "goto-definition" (lambda () :own) :position 0))
                              (t (tuatara.lsp::lsp-selection-ranges buffer 0)))))
            (true (tuatara.command:later-p asked) "~a" capability)
            (funcall (tuatara.command::later-start asked) (lambda (&optional answer &rest more)
                                                            (declare (ignore more))
                                                            (setf got answer)))
            (true (< (- (monotonic-seconds) start) 0.04))
            (is eq :none got "nothing given before the server answers")
            (sleep 0.1)
            (tuatara.lsp::lsp-give-up-late)
            (true (search "no answer within" (said)) "~a" (said))
            (is eq (if (equal capability "selectionRangeProvider") nil :own) got)))))))

(define-test (lsp question-asked-again-answered-once)
  ;; completion or definitions asked twice before the server answers: the first question is no
  ;; longer wanted, so the list does not open twice nor two places get kept
  (let ((tuatara.lsp::*lsp-wait* 30))
    (multiple-value-bind (buffer server) (silent-server-session "definitionProvider")
      (let ((answers '()))
        (dotimes (n 2)
          (let ((i n)
                (asked (tuatara.lsp::lsp-locations buffer "textDocument/definition" "definitionProvider"
                                                   "goto-definition" (lambda () :own) :position 0)))
            (funcall (tuatara.command::later-start asked) (lambda (answer) (push (list i answer) answers)))))
        (is = 1 (hash-table-count (tuatara.lsp::lsp-server-waiting server)) "one question waits")
        (tuatara.lsp::lsp-stop server)
        (is equal '((1 :own)) answers "the newer one only: ~s" answers)))))

(define-test (lsp stopped-server-mode-answer-offered)
  ;; a server stopping while a question to it waits: what the mode finds itself is offered
  (let ((tuatara.lsp::*lsp-wait* 30))
    (multiple-value-bind (buffer server) (silent-server-session "completionProvider")
      (let ((got :none))
        (funcall (tuatara.command::later-start (tuatara.lsp::lsp-completion-at-point buffer 0 (lambda () :own)))
                 (lambda (&optional answer &rest more)
                   (declare (ignore more))
                   (setf got answer)))
        (with-messages-said (said)
          (tuatara.lsp::lsp-stop server)
          (true (search "the server stopped" (said)) "~a" (said)))
        (is eq :own got)))))

(define-test (lsp stopped-server-directories-let-go)
  ;; a server stopped: the directories watched are asked for again, its project's let go
  (let ((server (server-taking-changes :utf-16))
        (before (car tuatara.defaults::*directories-followed-count*)))
    (tuatara.lsp::lsp-stop server)
    (true (/= before (car tuatara.defaults::*directories-followed-count*)))))

(define-test (lsp keys-answered-while-a-server-is-slow)
  ;; a definition asked of a server that answers a second late: the keys typed meanwhile are
  ;; done at once, and the answer still taken once it comes
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "s.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (asked nil) (keys-done nil) (answered nil))
      (alexandria:write-string-into-file (format nil "def slowly():~%    return 1~%~%slowly()~%") file)
      (flet ((buffer () (tuatara.buffer:find-buffer "s.py"))
             (since-asked () (- (monotonic-seconds) asked)))
        (unwind-protect
             (auto-save-session
              (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                    (list :until (lambda () (let ((b (buffer))) (and b (tuatara.lsp::buffer-servers b)))))
                    (list :wait 0.3)
                    "M-> C-p"
                    (list :until (lambda () (setf asked (monotonic-seconds))))
                    "M-x x r e f - f i n d - d e f i n i t i o n s RET C-SPC"
                    (list :until (lambda () (when (tuatara.buffer:buffer-mark-active-p (buffer))
                                              (setf keys-done (since-asked)))))
                    (list :until (lambda () (when (= 4 (tuatara.buffer:buffer-point (buffer)))
                                              (setf answered (since-asked))))))
              :width 120)
          (tuatara.lsp::lsp-stop-all))
        (true (< keys-done (* 0.5 (machine-slowdown))) "keys done while the server works: ~,2f s" keys-done)
        (true (>= answered 0.9) "the answer came a second late: ~,2f s" answered)))))

(define-test (lsp inlay-hints-asked-for-lines-shown)
  ;; hints asked for the lines shown only, never the whole file; one asked anew lets the last go
  (multiple-value-bind (buffer doc server)
      (one-doc-session (format nil "~{~a~%~}" (loop for i below 50 collect (format nil "v~d = ~d" i i))))
    (declare (ignore buffer))
    (setf (tuatara.lsp::lsp-server-capabilities server)
          (tuatara.text:json-object "textDocumentSync" 2 "inlayHintProvider" t))
    (messages-written server)
    (flet ((asked () (remove "textDocument/inlayHint" (messages-written server)
                             :key (lambda (m) (tuatara.text:json-get m "method")) :test-not #'equal)))
      (tuatara.lsp::lsp-ask-hints doc)
      (is equal '() (asked) "no lines shown, none asked")
      (tuatara.lsp::lsp-ask-hints doc '(3 . 8))
      (let ((range (tuatara.text:json-get (first (asked)) "params" "range")))
        (is = 3 (tuatara.text:json-get range "start" "line"))
        (is = 8 (tuatara.text:json-get range "end" "line")))
      (tuatara.lsp::lsp-ask-hints doc '(5 . 9))
      (true (find "$/cancelRequest" (messages-written server)
                  :key (lambda (m) (tuatara.text:json-get m "method")) :test #'equal)
            "the hints asked before are no longer wanted"))))

(define-test (lsp tokens-read-from-the-text-as-sent)
  ;; semantic tokens read against the text as sent, by a function of nothing else, which any thread runs
  (let ((rope (tuatara.text:string->rope (format nil "ab~%cdé f~%"))))
    (is equalp #((3 5 :function) (8 9 :type))
        (tuatara.lsp::decode-tokens #(1 0 2 0 0 0 4 1 1 0) #(:function :type) :utf-16 rope nil nil))
    (is equalp #((3 5 :function) (8 9 :type))
        (tuatara.lsp::decode-tokens #(1 0 2 0 0 0 5 1 1 0) #(:function :type) :utf-8 rope nil nil))))

(define-test (lsp diagnostics-kept-worst-first)
  ;; of more than are kept, the errors stay
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%"))
    (declare (ignore buffer))
    (let* ((tuatara.lsp::*lsp-most-diagnostics* 100)
           (range (tuatara.text:json-object "start" (tuatara.text:json-object "line" 0 "character" 0)
                                            "end" (tuatara.text:json-object "line" 0 "character" 1)))
           (items (coerce (loop for i below 300
                                collect (tuatara.text:json-object "range" range "message" "m"
                                                                  "severity" (if (< i 250) 2 1)))
                          'vector))
           (kept (tuatara.lsp::diagnostic-entries doc server items)))
      (is = 100 (length kept))
      (is = 50 (count 1 kept :key #'tuatara.lsp::diagnostic-severity)))))

(define-test (lsp diagnostics-moved-not-made-again)
  ;; typing moves what was found as it is looked at; the table of it is made again only when
  ;; something new is found
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%beta = 2~%"))
    (tuatara.lsp::keep-diagnostics buffer (cons doc server)
                                   (list (tuatara.lsp::make-diagnostic 8 9 1 "one" "kea")
                                         (tuatara.lsp::make-diagnostic 17 18 2 "two" "kea")))
    (let ((before (tuatara.lsp::diagnostic-table buffer)))
      (tuatara.buffer:buffer-insert buffer 0 "x")
      (is eq before (tuatara.lsp::diagnostic-table buffer))
      (is equal '(9 18) (mapcar #'tuatara.lsp::diagnostic-start (tuatara.lsp::diagnostics-near buffer 0 100)))
      (is equal '("✘1 ⚠1" :error) (tuatara.lsp::diagnostic-mode-line nil buffer)))))

(define-test (lsp diagnostics-near-after-all-moved)
  ;; the whole list moved on (as next-diagnostic does) before a window looks near: what was found is still where
  ;; the text typed before it puts it
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%beta = 2~%"))
    (tuatara.lsp::keep-diagnostics buffer (cons doc server) (list (tuatara.lsp::make-diagnostic 10 14 1 "one" "kea")))
    (tuatara.lsp::diagnostic-table buffer)
    (tuatara.buffer:buffer-insert buffer 0 "twenty characters!! ")
    (is equal '(30) (mapcar #'tuatara.lsp::diagnostic-start (tuatara.lsp::buffer-diagnostics buffer)))
    (is equal '(30) (mapcar #'tuatara.lsp::diagnostic-start (tuatara.lsp::diagnostics-near buffer 32 33)))))

(define-test (lsp diagnostics-listed-a-line-each)
  ;; a diagnostic whose source, or whose file's name, holds a line end is one line of the list
  (let* ((server (tuatara.lsp::make-lsp-server "kea" '("true") "/tmp/" 'python nil nil))
         (item (tuatara.text:json-object "range" (tuatara.text:json-object
                                                  "start" (tuatara.text:json-object "line" 0 "character" 0)
                                                  "end" (tuatara.text:json-object "line" 0 "character" 1))
                                         "message" "m" "severity" 1 "source" (format nil "two~%lines")))
         (piece (first (tuatara.lsp::file-diagnostic-piece (format nil "/tmp/a~%b.py") server item))))
    (is = 1 (count #\Newline piece) "~s" piece)))

(define-test (lsp hints-and-lenses-on-one-line)
  ;; an inlay hint's label and a code lens's title holding line ends and tabs are shown on one line
  (is string= " a b: c " (tuatara.lsp::hint-label (tuatara.text:json-object "label" (format nil "a~%b:~cc" #\Tab)
                                                                            "paddingLeft" t "paddingRight" t)))
  (is string= "x y" (tuatara.lsp::hint-label (tuatara.text:json-object
                                               "label" (vector (tuatara.text:json-object "value" (format nil "x~%"))
                                                               (tuatara.text:json-object "value" "y")))))
  (is string= "Run test" (tuatara.lsp::lens-title (tuatara.text:json-object
                                                    "command" (tuatara.text:json-object
                                                               "title" (format nil "Run~%test"))))))

(define-test (lsp diagnostics-near-past-a-long-one)
  ;; one diagnostic over the whole text does not make those near a window walk all the others; what is found
  ;; near is every one touching, as a look at each finds
  (let ((text (with-output-to-string (out) (dotimes (i 2000) (format out "line ~4,'0d~%" i)))))
    (multiple-value-bind (buffer doc server) (one-doc-session text)
      (let ((all (cons (tuatara.lsp::make-diagnostic 0 (length text) 2 "long" "kea")
                       (loop for i below 2000
                             collect (tuatara.lsp::make-diagnostic (* i 10) (+ (* i 10) (mod (* i 7) 25))
                                                                   1 "e" "kea"))))
            (state (sb-ext:seed-random-state 20)))
        (tuatara.lsp::keep-diagnostics buffer (cons doc server) all)
        (multiple-value-bind (near calls) (counting-calls (tuatara.lsp::placed-item)
                                            (tuatara.lsp::diagnostics-near buffer 19000 19100))
          (is = 13 (length near))
          (true (< calls 200) "~d looked at" calls))
        (dotimes (k 200)
          (let* ((from (random (length text) state))
                 (to (+ from (random 300 state))))
            (is equal (remove-if-not (lambda (d)
                                       (and (<= (tuatara.lsp::diagnostic-start d) to)
                                            (>= (max (tuatara.lsp::diagnostic-end d)
                                                     (1+ (tuatara.lsp::diagnostic-start d)))
                                                from)))
                                     (tuatara.lsp::buffer-diagnostics buffer))
                (tuatara.lsp::diagnostics-near buffer from to)
                "~d to ~d" from to)))))))

(define-test (lsp diagnostics-list-made-once-a-tick)
  ;; what servers find, however often they say it, makes the list again no more than once a tick
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%"))
    (let ((list (tuatara.defaults::buffer-in-mode "*Diagnostics*" 'tuatara.lsp::diagnostics-mode)))
      (unwind-protect
           (is = 0 (nth-value 1 (counting-calls (tuatara.defaults::refill-list)
                                  (dotimes (i 50)
                                    (tuatara.lsp::keep-diagnostics
                                     buffer (cons doc server)
                                     (list (tuatara.lsp::make-diagnostic 0 1 1 "one" "kea")))))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (lsp diagnostics-list-hidden-wants-no-tick)
  ;; a list of diagnostics no window shows wants no tick however much is found; shown, it does
  (let* ((editor (nth-value 1 (run-keys "")))
         (tuatara.command:*editor* editor)
         (tuatara.lsp::*diagnostics-changes* 1)
         (tuatara.lsp::*diagnostics-listed* (cons 0 0))
         (list (tuatara.defaults::buffer-in-mode "*Diagnostics*" 'tuatara.lsp::diagnostics-mode)))
    (unwind-protect
         (progn (false (tuatara.lsp::diagnostics-list-tick editor))
                (tuatara.command:show-buffer list)
                (true (tuatara.lsp::diagnostics-list-tick editor)))
      (tuatara.buffer:kill-buffer list))))

(define-test (lsp stopped-server-file-diagnostics-let-go)
  ;; what a server found in files not open goes with it
  (let ((server (server-taking-changes :utf-16))
        (other (server-taking-changes :utf-16))
        (tuatara.lsp::*lsp-file-diagnostics* (make-hash-table :test 'equal)))
    (setf (gethash "/tmp/a.py" tuatara.lsp::*lsp-file-diagnostics*) (list (cons server #()))
          (gethash "/tmp/b.py" tuatara.lsp::*lsp-file-diagnostics*) (list (cons server #()) (cons other #())))
    (setf (tuatara.lsp::lsp-server-status server) :starting)
    (tuatara.lsp::lsp-stop server)
    (false (gethash "/tmp/a.py" tuatara.lsp::*lsp-file-diagnostics*))
    (is equal (list other) (mapcar #'car (gethash "/tmp/b.py" tuatara.lsp::*lsp-file-diagnostics*)))))

(define-test (lsp watched-files-kept-as-marks)
  ;; a watched directory's files kept as a number each, not a whole stamp
  (with-test-directory (dir)
    (alexandria:write-string-into-file "a" (merge-pathnames "a.py" dir))
    (ensure-directories-exist (merge-pathnames "sub/" dir))
    (let ((held (tuatara.lsp::directory-contents (namestring dir))))
      (true (typep (gethash "a.py" held) 'fixnum))
      (is eq :directory (gethash "sub" held)))))

(define-test (lsp mode-line-warnings-alone)
  ;; warnings alone are counted with no space before them; errors and warnings with one between
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "alpha = 1~%beta = 2~%"))
    (tuatara.lsp::keep-diagnostics buffer (cons doc server) (list (tuatara.lsp::make-diagnostic 8 9 2 "two" "kea")))
    (is equal '("⚠1" :warning) (tuatara.lsp::diagnostic-mode-line nil buffer))
    (tuatara.lsp::keep-diagnostics buffer (cons doc server) (list (tuatara.lsp::make-diagnostic 8 9 1 "one" "kea")))
    (is equal '("✘1" :error) (tuatara.lsp::diagnostic-mode-line nil buffer))))

(define-test (lsp file-diagnostics-kept-worst-first)
  ;; what a server finds in a file not open is kept as for an open one: the worst, so many at most
  (with-test-directory (dir)
    (let* ((root (namestring (ensure-directories-exist (merge-pathnames "proj/" dir))))
           (server (fake-server root))
           (path (namestring (merge-pathnames "a.py" root)))
           (tuatara.lsp::*lsp-most-diagnostics* 100)
           (tuatara.lsp::*lsp-file-diagnostics* (make-hash-table :test 'equal))
           (range (tuatara.text:json-object "start" (tuatara.text:json-object "line" 0 "character" 0)
                                            "end" (tuatara.text:json-object "line" 0 "character" 1)))
           (items (coerce (loop for i below 300
                                collect (tuatara.text:json-object "range" range "message" "m"
                                                                  "severity" (if (< i 250) 2 1)))
                          'vector)))
      (alexandria:write-string-into-file (format nil "first~%") path)
      (tuatara.lsp::keep-file-diagnostics server (tuatara.defaults::path-uri path) items)
      (let ((kept (cdr (first (gethash path tuatara.lsp::*lsp-file-diagnostics*)))))
        (is = 100 (length kept))
        (is = 50 (count 1 kept :key (lambda (d) (tuatara.text:json-integer d "severity"))))))))

(define-test (lsp file-diagnostics-kept-to-a-total)
  ;; what is kept of files not open is held to a total, all files together: a file past it keeps its worst as
  ;; room allows, and one sent again has its own room back
  (with-test-directory (dir)
    (let* ((root (namestring (ensure-directories-exist (merge-pathnames "proj/" dir))))
           (server (fake-server root))
           (tuatara.lsp::*lsp-most-diagnostics* 100)
           (tuatara.lsp::*lsp-most-file-diagnostics* 250)
           (tuatara.lsp::*lsp-file-diagnostics* (make-hash-table :test 'equal))
           (range (tuatara.text:json-object "start" (tuatara.text:json-object "line" 0 "character" 0)
                                            "end" (tuatara.text:json-object "line" 0 "character" 1)))
           (items (coerce (loop for i below 100
                                collect (tuatara.text:json-object "range" range "message" "m"
                                                                  "severity" (if (< i 80) 2 1)))
                          'vector)))
      (flet ((kept (name) (length (cdr (first (gethash (namestring (merge-pathnames name root))
                                                       tuatara.lsp::*lsp-file-diagnostics*)))))
             (send (name)
               (let ((path (namestring (merge-pathnames name root))))
                 (alexandria:write-string-into-file "x" path :if-exists :supersede)
                 (tuatara.lsp::keep-file-diagnostics server (tuatara.defaults::path-uri path) items))))
        (send "a.py") (send "b.py") (send "c.py")
        (is equal '(100 100 50) (mapcar #'kept '("a.py" "b.py" "c.py")))
        (is = 20 (count 1 (cdr (first (gethash (namestring (merge-pathnames "c.py" root))
                                               tuatara.lsp::*lsp-file-diagnostics*)))
                        :key (lambda (d) (tuatara.text:json-integer d "severity"))))
        (send "a.py")
        (is = 100 (kept "a.py"))))))

(define-test (lsp diagnostics-list-made-once-a-second)
  ;; changes coming one after another make the list of diagnostics again once a second, not for each
  (let ((tuatara.lsp::*diagnostics-changes* 0)
        (tuatara.lsp::*diagnostics-listed* (cons 0 0)))
    (incf tuatara.lsp::*diagnostics-changes*)
    (is = 1 (tuatara.lsp::diagnostics-list-key nil))
    (incf tuatara.lsp::*diagnostics-changes*)
    (is = 1 (tuatara.lsp::diagnostics-list-key nil))
    (setf (cdr tuatara.lsp::*diagnostics-listed*) (- (get-internal-real-time) (* 2 internal-time-units-per-second)))
    (is = 2 (tuatara.lsp::diagnostics-list-key nil)))
  (true (search "\\[lsp-diagnostics]" (documentation 'tuatara.lsp::*diagnostics-changes* 'variable)))
  (run-keys "")
  (is eq 'tuatara.defaults::list-visit-other
      (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.lsp::diagnostics-mode)
                                  (tuatara.frontend:parse-key-sequence "o"))))

(define-test (lsp visit-starts-servers-of-trusted-roots-only)
  ;; a note whose two languages have projects of their own: opening it starts the servers of the
  ;; project trusted alone, never those of the other
  (with-test-directory (dir)
    (let* ((trusted (namestring (ensure-directories-exist (merge-pathnames "trusted/" dir))))
           (other (namestring (ensure-directories-exist (merge-pathnames "other/" dir))))
           (buffer (tuatara.buffer:make-buffer "two-projects.org" :text "x"))
           (started '())
           (tuatara-user:*untrusted-directories* (list other))
           (tuatara-user:*language-servers* '((python ("stand-in-python")) (rust ("stand-in-rust")))))
      (flet ((wrap (name function) (sb-int:encapsulate name 'two-projects function)))
        (wrap 'tuatara.command:defer-action (lambda (f action &rest keys) (declare (ignore f keys)) (funcall action)))
        (wrap 'tuatara.lsp::lsp-doc-specs
              (lambda (f b &rest keys) (declare (ignore f b keys))
                (list (list 'python "file:///a.py" nil 1) (list 'rust "file:///a.rs" nil 1))))
        (wrap 'tuatara.lsp::lsp-project-of (lambda (f b language) (declare (ignore f b))
                                             (if (eq language 'python) trusted other)))
        (wrap 'tuatara.lsp::installed-program (lambda (f command) (declare (ignore f)) (first command)))
        (wrap 'tuatara.lsp::lsp-start (lambda (f spec root language) (declare (ignore f spec language))
                                        (push root started) nil)))
      (unwind-protect (tuatara.lsp::lsp-visit buffer)
        (dolist (name '(tuatara.command:defer-action tuatara.lsp::lsp-doc-specs tuatara.lsp::lsp-project-of
                        tuatara.lsp::installed-program tuatara.lsp::lsp-start))
          (sb-int:unencapsulate name 'two-projects))
        (tuatara.buffer:kill-buffer buffer))
      (true (member trusted started :test #'string=))
      (false (member other started :test #'string=)))))

(define-test (lsp visit-finds-the-project-once)
  ;; a file opened has its project looked for once, not once for each step of opening it in its servers
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (buffer (tuatara.buffer:make-buffer "once.py" :text "x"))
           (looked 0)
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*language-servers* '((python ("stand-in-python")))))
      (flet ((wrap (name function) (sb-int:encapsulate name 'once function)))
        (wrap 'tuatara.command:defer-action (lambda (f action &rest keys) (declare (ignore f keys)) (funcall action)))
        (wrap 'tuatara.lsp::lsp-doc-specs
              (lambda (f b &rest keys) (declare (ignore f b keys)) (list (list 'python "file:///once.py" nil 1))))
        (wrap 'tuatara.lsp::lsp-project-of (lambda (f b language) (declare (ignore f b language)) (incf looked) root))
        (wrap 'tuatara.lsp::installed-program (lambda (f command) (declare (ignore f)) (first command)))
        (wrap 'tuatara.lsp::lsp-start (lambda (f spec root language) (declare (ignore f spec root language)) nil)))
      (unwind-protect (tuatara.lsp::lsp-visit buffer)
        (dolist (name '(tuatara.command:defer-action tuatara.lsp::lsp-doc-specs tuatara.lsp::lsp-project-of
                        tuatara.lsp::installed-program tuatara.lsp::lsp-start))
          (sb-int:unencapsulate name 'once))
        (tuatara.buffer:kill-buffer buffer))
      (is = 1 looked))))

(define-test (lsp forget-project-tells-what-shows-trust)
  ;; taking back a project's trust tells what shows it (git's status among them), as trust-project does
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "x = 1~%"))))
           (told '())
           (tuatara.defaults::*trust-changed-functions* (list (lambda (r) (push r told)))))
      (sb-int:encapsulate 'tuatara.lsp::lsp-project-of 'here
                          (lambda (f buffer language) (declare (ignore f buffer language)) root))
      (unwind-protect
           (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                    (lambda () (tuatara.lsp::lsp-forget-project))))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-project-of 'here))
      (is equal (list root) told))))

(define-test (lsp forget-project-forgets-all-its-trust)
  ;; taking back a project's trust forgets every answer of it in one place, look only too, as
  ;; trust-project's n does
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (real (tuatara.defaults::real-directory root))
           (file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "x = 1~%")))))
      (sb-int:encapsulate 'tuatara.lsp::lsp-project-of 'here
                          (lambda (f buffer language) (declare (ignore f buffer language)) root))
      (unwind-protect
           (progn
             (tuatara.defaults::state-list-put tuatara.defaults::*look-only* (list real))
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                      (lambda () (tuatara.lsp::lsp-forget-project))))
             (false (member real (tuatara.defaults::state-list-entries tuatara.defaults::*look-only*)
                            :test #'equal)))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-project-of 'here)
        (tuatara.defaults::state-list-drop tuatara.defaults::*look-only* (list real))))))

(define-test (lsp place-lines-read-without-a-string-a-line)
  ;; the line beside a place a server names is found in the file's text, not by cutting the
  ;; whole file into strings: reading a file of 100,000 lines for one makes little more than the file
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (server (fake-server root))
           (path (namestring (merge-pathnames "big.py" dir)))
           (least most-positive-fixnum))
      (with-open-file (out path :direction :output)
        (dotimes (i 100000) (format out "line~5,'0d~%" i)))
      (dotimes (run 3)
        (let ((tuatara.lsp::*location-files* (make-hash-table :test 'equal))
              (before (bytes-consed)))
          (is string= "line54321" (tuatara.lsp::location-line server path 54321))
          (setf least (min least (- (bytes-consed) before)))))
      ;; the file is a million octets; cut into strings it made over ten million
      (true (< least (* 4 1000000)) "~:d octets made" least))))

(define-test (lsp lenses-resolved-near-the-view-shown-once)
  ;; what code lenses say is asked for those near the lines shown alone, and shown once all of it came
  (multiple-value-bind (buffer doc server)
      (one-doc-session (format nil "~{~a~%~}" (loop for i below 300 collect (format nil "x~d = ~d" i i))))
    (let* ((lenses (loop for line below 300
                         collect (tuatara.text:json-object
                                  "range" (tuatara.text:json-object
                                           "start" (tuatara.text:json-object "line" line "character" 0)
                                           "end" (tuatara.text:json-object "line" line "character" 1)))))
           (asked 0))
      (sb-int:encapsulate 'tuatara.lsp::lsp-request 'answered
                          (lambda (f server method lens then &rest keys)
                            (declare (ignore f server method lens keys))
                            (incf asked)
                            (funcall then (tuatara.text:json-object
                                           "command" (tuatara.text:json-object "title" "1 reference"))
                                     nil)))
      (unwind-protect
           (is = 1 (nth-value 1 (counting-calls (tuatara.lsp::show-lenses)
                                  (tuatara.lsp::resolve-lenses buffer doc server lenses (cons 0 50)))))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-request 'answered))
      (is = 50 asked)
      (is = 50 (count-if #'tuatara.lsp::lens-title lenses)))))

(defun watched-test-tree (root)
  "A tree of the project at ROOT, its directories found now, ready (PROJECT-DIRECTORIES)."
  (let ((tree (tuatara.lsp::make-watched-tree root)))
    (multiple-value-bind (directories stamps read-at) (tuatara.lsp::project-directories root)
      (setf (tuatara.lsp::watched-tree-directories tree) directories
            (tuatara.lsp::watched-tree-stamps tree) stamps
            (tuatara.lsp::watched-tree-read-at tree) read-at
            (tuatara.lsp::watched-tree-ready tree) t))
    tree))

(define-test (lsp watched-directories-know-when-they-were-read)
  ;; each directory of a project has the stamp it was last listed at, a changed one its new one, one gone none
  (with-test-directory (dir)
    (dolist (name '("src/x.rs" "docs/y.md"))
      (put-file (ensure-directories-exist (merge-pathnames name dir)) "x"))
    (sleep 0.2)
    (let* ((root (namestring dir))
           (src (concatenate 'string root "src/"))
           (docs (concatenate 'string root "docs/"))
           (tree (watched-test-tree root))
           (tuatara.lsp::*lsp-watched-trees* (alexandria:plist-hash-table (list root tree) :test 'equal)))
      (flet ((as-read-p (directory)
               (let ((read (tuatara.lsp::lsp-directory-read-at directory)))
                 (and read (tuatara.io:same-state-p read (tuatara.io:path-stamp directory))))))
        (true (every #'as-read-p (list root src docs)))
        (put-file (merge-pathnames "src/z.rs" dir) "z")
        (false (as-read-p src))
        (sleep 0.2)
        (tuatara.lsp::directory-changes tree src)
        (true (as-read-p src))
        (uiop:delete-directory-tree (pathname docs) :validate t)
        (tuatara.lsp::directory-changes tree root)
        (false (tuatara.lsp::lsp-directory-read-at docs))))))

(define-test (lsp watched-tree-made-at-once)
  ;; directories made at once, one in another, are all watched, the files in them told as made
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (tree (watched-test-tree root)))
      (ensure-directories-exist (merge-pathnames "src/a/b/" dir))
      (put-file (merge-pathnames "src/a/b/x.rs" dir) "x")
      (let ((changes (tuatara.lsp::directory-changes tree root)))
        (true (member (list (concatenate 'string root "src/a/b/x.rs") 1) changes :test #'equal)))
      (true (member (concatenate 'string root "src/a/b/") (tuatara.lsp::watched-tree-directories tree)
                    :test #'string=)))))

(define-test (lsp watched-directory-gone-told-once)
  ;; a directory that can no longer be read has each of its files, and those of the directories in it, told
  ;; deleted once
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "src/a/" dir))
    (put-file (merge-pathnames "src/x.rs" dir) "x")
    (put-file (merge-pathnames "src/a/y.rs" dir) "y")
    (let* ((root (namestring dir))
           (src (concatenate 'string root "src/"))
           (tree (watched-test-tree root)))
      ;; as a directory unreadable is listed: no table at all
      (sb-int:encapsulate 'tuatara.lsp::directory-contents 'unread
                          (lambda (function directory)
                            (unless (string= directory src) (funcall function directory))))
      (unwind-protect
           (let ((changes (tuatara.lsp::directory-changes tree src)))
             (is equal (list (list (concatenate 'string src "a/y.rs") 3) (list (concatenate 'string src "x.rs") 3))
                 (sort (copy-list changes) #'string< :key #'first)))
        (sb-int:unencapsulate 'tuatara.lsp::directory-contents 'unread)))))

(define-test (lsp watched-empty-directory-looked-at-again)
  ;; a directory empty when the project was listed is looked at again when it changes
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "empty/" dir))
    (let* ((root (namestring dir))
           (empty (concatenate 'string root "empty/"))
           (server (fake-server root))
           (tree (watched-test-tree root))
           (watchers (list (list* server root
                                  (list (cons "all" (list (cons (tuatara.defaults::glob-alternatives
                                                                 (concatenate 'string root "**"))
                                                                7))))))))
      (put-file (merge-pathnames "empty/y.rs" dir) "y")
      (let ((told (tuatara.lsp::watched-changes (list tree) watchers (list empty))))
        (true (find (tuatara.defaults::path-uri (concatenate 'string empty "y.rs"))
                    (cdr (first told)) :key (lambda (event) (tuatara.text:json-text event "uri")) :test #'equal))))))

(define-test (lsp stop-tells-every-waiting)
  ;; a server stopped tells all that waited for its answers, though one of them fails
  (let ((server (server-taking-changes :utf-16))
        (told 0))
    (setf (gethash 1 (tuatara.lsp::lsp-server-waiting server)) (lambda (result error)
                                                                   (declare (ignore result error))
                                                                   (error "a waiting function failed"))
          (gethash 2 (tuatara.lsp::lsp-server-waiting server)) (lambda (result error)
                                                                   (declare (ignore result error))
                                                                   (incf told))
          (gethash 3 (tuatara.lsp::lsp-server-waiting server)) (lambda (result error)
                                                                   (declare (ignore result error))
                                                                   (incf told)))
    (setf (tuatara.lsp::lsp-server-status server) :starting)
    (tuatara.lsp::lsp-stop server)
    (is = 2 told)))

(define-test (lsp formatter-outside-the-sandbox-keeps-every-octet)
  ;; a formatter run outside the sandbox is given the text's octets as they are and its own taken back
  (let ((tuatara.lsp::*format-in-sandbox* nil)
        (input (concatenate '(vector (unsigned-byte 8)) (tuatara.text:string-octets "a ") #(255 254 10))))
    (multiple-value-bind (output said)
        (tuatara.lsp::formatter-output "/usr/bin/cat" '() input "/tmp/" (list nil))
      (is equalp (coerce input 'list) (coerce output 'list) "~a" said))))

(define-test (lsp formatter-outside-the-sandbox-held-to-trust)
  ;; outside the sandbox a formatter runs the project's settings: a project looked at only is not given to it
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((ran (merge-pathnames "ran" dir))
           (formatter (stand-in-formatter dir :script (format nil "touch '~a'; cat" (namestring ran))))
           (file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "x  =  1~%"))))
           (real (tuatara.defaults::real-directory (namestring dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*format-in-sandbox* nil)
           (tuatara-user:*language-formatters* (list (list 'python formatter))))
      (tuatara.defaults::state-list-put tuatara.defaults::*look-only* (list real))
      (unwind-protect
           (let ((f (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                             "M-x f o r m a t - b u f f e r RET"
                                             (list :until #'formatting-done-p) (list :wait 0.3))
                                       :width 200)))
             (true (tuatara.frontend.fake:fake-frame-showing f "its project is not trusted"))
             (false (probe-file ran)))
        (tuatara.defaults::state-list-drop tuatara.defaults::*look-only* (list real))
        (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (lsp find-symbol-sends-changes-first)
  ;; a project's names are asked for once what was typed last is sent, as every other question is
  (let ((done '())
        (server (server-taking-changes :utf-16)))
    (flet ((wrap (name function) (sb-int:encapsulate name 'in-step function)))
      (wrap 'tuatara.lsp::buffer-servers (lambda (f buffer) (declare (ignore f buffer)) (list server)))
      (wrap 'tuatara.lsp::server-offers-p (lambda (f &rest arguments) (declare (ignore f arguments)) t))
      (wrap 'tuatara.command:read-string (lambda (f &rest arguments) (declare (ignore f arguments)) "one"))
      (wrap 'tuatara.lsp::lsp-in-step (lambda (f buffer) (push :sent done) (funcall f buffer)))
      (wrap 'tuatara.lsp::lsp-request (lambda (f &rest arguments) (declare (ignore f arguments)) (push :asked done))))
    (unwind-protect (auto-save-session (list (lambda () (tuatara.lsp::lsp-find-symbol))))
      (dolist (name '(tuatara.lsp::buffer-servers tuatara.lsp::server-offers-p tuatara.command:read-string
                      tuatara.lsp::lsp-in-step tuatara.lsp::lsp-request))
        (sb-int:unencapsulate name 'in-step)))
    (is equal '(:sent :asked) (reverse done))))

(define-test (lsp place-lines-of-a-long-line-cut-short)
  ;; many places on one line of a megabyte (a minified file) make no whole-line string each
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (server (fake-server root))
           (path (namestring (merge-pathnames "min.js" dir)))
           (least most-positive-fixnum))
      (with-open-file (out path :direction :output)
        (dotimes (i 100000) (write-string "var a=1; " out)))
      (dotimes (run 3)
        (let ((tuatara.lsp::*location-files* (make-hash-table :test 'equal))
              (before (bytes-consed)))
          (dotimes (i 50) (tuatara.lsp::location-line server path 0))
          (setf least (min least (- (bytes-consed) before)))))
      (is = tuatara.lsp::*lsp-location-line-length*
          (length (tuatara.lsp::location-line server path 0)))
      ;; the file is under a megabyte; a whole-line string each would make some 180 megabytes
      (true (< least (* 10 1000000)) "~:d octets made" least))))

(define-test (lsp place-lines-of-a-note-cut-short)
  ;; a place in a note's blocks on a line of a megabyte is shown as a place in a file is, its line cut short
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '())
        (long (make-string 1000000 :initial-element #\a)))
    (multiple-value-bind (buffer doc server)
        (one-doc-session (format nil "#+begin_src python~%x = ~a~%#+end_src~%" long) 'python)
      (declare (ignore doc))
      (unwind-protect
           (let ((definition (tuatara.lsp::lsp-location-definition
                              server (tuatara.text:json-read "{\"uri\": \"file:///tmp/one.py\",
                                                              \"range\": {\"start\": {\"line\": 1, \"character\": 0},
                                                                        \"end\": {\"line\": 1, \"character\": 1}}}"))))
             (true (< (length (tuatara.defaults::definition-summary definition))
                      (+ 10 tuatara.lsp::*lsp-location-line-length*))))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp watched-link-back-up-not-followed)
  ;; a new directory holding a link back up is watched once, the link not gone through again and again
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (tuatara.lsp::*lsp-watched-most* 50)
           (tree (watched-test-tree root)))
      (ensure-directories-exist (merge-pathnames "new/" dir))
      (sb-posix:symlink ".." (concatenate 'string root "new/up"))
      (tuatara.lsp::directory-changes tree root)
      (is equal (list (concatenate 'string root "new/"))
          (remove-if-not (lambda (d) (uiop:string-prefix-p (concatenate 'string root "new/") d))
                         (tuatara.lsp::watched-tree-directories tree))))))

(define-test (lsp lens-resolve-given-up-when-late)
  ;; what a code lens says is asked with the time a server is given to answer, so one
  ;; that never answers is given up on and asked again later
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "x = 1~%"))
    (let ((lenses (list (tuatara.text:json-object
                         "range" (tuatara.text:json-object
                                  "start" (tuatara.text:json-object "line" 0 "character" 0)
                                  "end" (tuatara.text:json-object "line" 0 "character" 1)))))
          (given '()))
      (sb-int:encapsulate 'tuatara.lsp::lsp-request 'kept
                          (lambda (f server method lens then &rest keys)
                            (declare (ignore f server method lens then))
                            (setf given keys)
                            0))
      (unwind-protect (tuatara.lsp::resolve-lenses buffer doc server lenses (cons 0 10))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-request 'kept))
      (is eql tuatara-user:*lsp-wait* (getf given :seconds)))))

(define-test (lsp lens-resolve-asked-again-when-it-failed)
  ;; what a code lens says is asked again when the server failed to answer, a few times at most
  (multiple-value-bind (buffer doc server) (one-doc-session (format nil "x = 1~%"))
    (let ((lenses (list (tuatara.text:json-object
                         "range" (tuatara.text:json-object
                                  "start" (tuatara.text:json-object "line" 0 "character" 0)
                                  "end" (tuatara.text:json-object "line" 0 "character" 1)))))
          (asked 0))
      (sb-int:encapsulate 'tuatara.lsp::lsp-request 'failing
                          (lambda (f server method lens then &rest keys)
                            (declare (ignore f server method lens keys))
                            (incf asked)
                            (funcall then nil :timeout)))
      (unwind-protect
           (dotimes (i 5) (tuatara.lsp::resolve-lenses buffer doc server lenses (cons 0 10)))
        (sb-int:unencapsulate 'tuatara.lsp::lsp-request 'failing))
      (is = tuatara.lsp::*lsp-lens-resolve-tries* asked))))

(define-test (lsp block-language-of-a-crlf-note)
  ;; a note saved with CR LF line ends names its block's language without the CR
  (is string= "python" (tuatara.lsp::org-source-block-edge (format nil "#+begin_src python~c" #\Return) nil))
  (is string= "python" (tuatara.lsp::org-source-block-edge (format nil "#+begin_src python :tangle x~c" #\Return) nil)))

(define-test (lsp hover-of-unclosed-fences-quick)
  ;; the last block of code of a hover is found in time growing with its length, unclosed fences or not
  (is string= (format nil "bar~%")
      (tuatara.lsp::last-fenced-block (format nil "```ts~%foo~%``` and ```~%bar~%``` ``` no newline")))
  (false (tuatara.lsp::last-fenced-block "``` ``` ```"))
  (let ((text (with-output-to-string (out) (dotimes (i 40000) (write-string "``` " out))))
        (start (monotonic-seconds)))
    (false (tuatara.lsp::last-fenced-block text))
    (true (< (- (monotonic-seconds) start) (* 1/2 (machine-slowdown))))))

(define-test (lsp other-servers-findings-kept)
  ;; one server of a document stopping lets go of what it found there, not of what the others found
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "kept.py")))
         (doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/kept.py"))
         (one (stand-in-server "one" :ready))
         (two (stand-in-server "two" :ready)))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-diagnostics)
                 (list (list (cons doc one) :a) (list (list doc one :asked) :b)
                       (list (cons doc two) :c) (list (list doc two :asked) :d)))
           (tuatara.lsp::lsp-forget-diagnostics buffer doc one)
           (is equal '(:c :d) (mapcar #'second (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-diagnostics))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp pulled-result-id-forgotten)
  ;; what a server was last asked for in a document is forgotten with what it found there, so that it is asked
  ;; afresh when the document is opened in it again; the other server's is kept
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "ids.py")))
         (doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/ids.py"))
         (one (stand-in-server "one" :ready))
         (two (stand-in-server "two" :ready))
         (ids (make-hash-table :test 'equal)))
    (unwind-protect
         (progn
           (setf (gethash (list doc one :asked) ids) "1"
                 (gethash (list doc two :asked) ids) "2"
                 (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-diagnostic-ids) ids)
           (tuatara.lsp::lsp-forget-diagnostics buffer doc one)
           (false (gethash (list doc one :asked) ids))
           (is equal "2" (gethash (list doc two :asked) ids)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp answer-taken-as-the-wait-ends)
  ;; an answer the reading thread has taken as the time to wait ends is given, not a time out
  (let* ((server (stand-in-server "taken" :ready))
         (promise (tuatara.lsp::make-lsp-promise server 7)))
    (sb-thread:make-thread (lambda () (sleep 0.2) (tuatara.lsp::keep-promise promise 5 nil)))
    (is equal '(5 nil) (multiple-value-list (tuatara.lsp::lsp-promise-wait promise :seconds 0.05)))))

(define-test (lsp last-line-folded)
  ;; a block ending on the last line of a text with no newline at its end is folded too
  (is equal '((0 2)) (tuatara.lsp::folding-ranges-lines
                      (tuatara.text:json-read (format nil "[{\"startLine\": 0, \"endLine\": 2}, ~
                                                           {\"startLine\": 1, \"endLine\": 3}]"))
                      2 #'identity)))

(define-test (lsp capabilities-false-and-odd)
  ;; a capability JSON false is none, however deep; a sync kind that is no number is none
  (let ((server (stand-in-server "odd" :ready)))
    (setf (tuatara.lsp::lsp-server-capabilities server)
          (tuatara.text:json-read (format nil "{\"semanticTokensProvider\": {\"full\": false, \"range\": true}, ~
                                               \"textDocumentSync\": \"x\"}")))
    (false (tuatara.lsp::server-capability-p server "semanticTokensProvider" "full"))
    (true (tuatara.lsp::server-capability-p server "semanticTokensProvider" "range"))
    (is = 0 (tuatara.lsp::lsp-sync-kind server))
    (setf (tuatara.lsp::lsp-server-capabilities server)
          (tuatara.text:json-read "{\"textDocumentSync\": {\"change\": true}}"))
    (is = 0 (tuatara.lsp::lsp-sync-kind server))
    (setf (tuatara.lsp::lsp-server-capabilities server) (tuatara.text:json-read "{\"textDocumentSync\": 2}"))
    (is = 2 (tuatara.lsp::lsp-sync-kind server))))

(define-test (lsp reversed-range-no-edit)
  ;; a range a server sends starting after its end says not where an edit goes
  (let ((server (fake-server "/nowhere/"))
        (rope (tuatara.text:string->rope (format nil "abc~%def~%"))))
    (false (tuatara.lsp::lsp-range-bytes
            server rope (tuatara.text:json-read (format nil "{\"start\": {\"line\": 1, \"character\": 2}, ~
                                                             \"end\": {\"line\": 0, \"character\": 1}}"))))
    (is equal '(1 6) (multiple-value-list
                      (tuatara.lsp::lsp-range-bytes
                       server rope (tuatara.text:json-read (format nil "{\"start\": {\"line\": 0, \"character\": 1}, ~
                                                                        \"end\": {\"line\": 1, \"character\": 2}}")))))))

(define-test (lsp change-question-names-each-file-once)
  ;; a file named twice in a change is counted and listed once, in the order the server gave
  (let ((server (fake-server "/project/")))
    (multiple-value-bind (prompt details)
        (tuatara.lsp::workspace-edit-question server (list "/project/b.py" "/project/a.py" "/project/b.py") nil)
      (true (search "Change 2 files" prompt))
      (true (< (search "b.py" details) (search "a.py" details))))))

(define-test (lsp watched-file-made-directory)
  ;; a file made a directory is told gone, the directory's files made; the reverse too
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (name (concatenate 'string root "x")))
      (put-file name "file")
      (let ((tree (watched-test-tree root)))
        (delete-file name)
        (ensure-directories-exist (concatenate 'string name "/"))
        (put-file (concatenate 'string name "/y.rs") "y")
        (let ((changes (tuatara.lsp::directory-changes tree root)))
          (true (member (list name 3) changes :test #'equal))
          (true (member (list (concatenate 'string name "/y.rs") 1) changes :test #'equal)))
        (true (member (concatenate 'string name "/") (tuatara.lsp::watched-tree-directories tree) :test #'string=))
        (tuatara.io:delete-tree (concatenate 'string name "/"))
        (put-file name "file again")
        (let ((changes (tuatara.lsp::directory-changes tree root)))
          (true (member (list (concatenate 'string name "/y.rs") 3) changes :test #'equal))
          (true (member (list name 1) changes :test #'equal)))
        (false (member (concatenate 'string name "/") (tuatara.lsp::watched-tree-directories tree)
                       :test #'string=))))))

(define-test (lsp project-walk-keeps-to-the-project)
  ;; a link in the project to a directory elsewhere is not walked, as the later walk of a new directory does not
  (with-test-directory (dir)
    (with-test-directory (elsewhere)
      (ensure-directories-exist (merge-pathnames "inside/" elsewhere))
      (sb-posix:symlink (string-right-trim "/" (namestring elsewhere)) (concatenate 'string (namestring dir) "out"))
      (let ((directories (tuatara.lsp::project-directories (namestring dir))))
        (false (find-if (lambda (d) (search "inside" d)) directories))))))

(define-test (lsp second-save-waits-for-the-formatting)
  ;; a save asked for while a save's formatting goes on waits for it, never writing the text not laid out
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "waits.py"))))
    (unwind-protect
         (progn
           (tuatara.lsp::put-off-save buffer)
           (sb-int:encapsulate 'tuatara.lsp::formatting-p 'going (lambda (function buffer)
                                                                   (declare (ignore function buffer))
                                                                   t))
           (unwind-protect (is eq :later (tuatara.lsp::format-before-save buffer))
             (sb-int:unencapsulate 'tuatara.lsp::formatting-p 'going)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp language-changed-seen)
  ;; a buffer whose language changed is no longer seen right by its servers, its file the same
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "x.h") :file "/tmp/x.h"))
         (doc (tuatara.lsp::make-lsp-doc buffer 'c "file:///tmp/x.h"))
         (language 'c)
         (tuatara.lsp::*lsp-doc-spec-functions* nil))
    (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc)
          (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs-file) (tuatara.buffer:buffer-file buffer))
    (sb-int:encapsulate 'tuatara.defaults::buffer-language 'chosen (lambda (function buffer)
                                                                    (declare (ignore function buffer))
                                                                    language))
    (unwind-protect
         (progn (true (tuatara.lsp::whole-text-current-p buffer))
                (setf language 'cpp)
                (false (tuatara.lsp::whole-text-current-p buffer)))
      (sb-int:unencapsulate 'tuatara.defaults::buffer-language 'chosen)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (lsp workspace-edit-with-both-forms)
  ;; a server that sends the changes by address and by document has them made once, as the documents say
  (let* ((both (tuatara.text:json-read
                "{\"changes\": {\"file:///tmp/one.py\": [{\"range\": {\"start\": {\"line\": 0, \"character\": 0},
                                                           \"end\": {\"line\": 0, \"character\": 1}},
                                                           \"newText\": \"Z\"}]},
                  \"documentChanges\": [{\"textDocument\": {\"uri\": \"file:///tmp/one.py\", \"version\": 3},
                                         \"edits\": []}]}"))
         (changes (tuatara.lsp::workspace-edit-changes both)))
    (is = 1 (length changes))
    (is eql 3 (third (first changes)))
    (is = 0 (length (second (first changes)))))
  ;; with no documents, the changes by address are the changes
  (is = 1 (length (tuatara.lsp::workspace-edit-changes
                   (tuatara.text:json-read "{\"changes\": {\"file:///tmp/one.py\": []}}")))))

(define-test (lsp rename-to-no-new-name-asks-nothing)
  ;; RET on the name as it is, or on nothing, says so and sends no rename to the server
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "r.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (tuatara-user:*lsp-idle-delay* 0.1))
      (alexandria:write-string-into-file (format nil "def add(a, b):~%    return a  +  b~%bad = 0~%") file)
      (unwind-protect
           (let ((f (auto-save-session
                     (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                           (list :until (lambda () (let ((b (tuatara.buffer:find-buffer "r.py")))
                                                     (and b (tuatara.lsp::buffer-diagnostics b)))))
                           "M-< C-f C-f C-f C-f C-f"
                           "M-x l s p - r e n a m e RET" "RET" (list :wait 0.5)
                           "M-x l s p - r e n a m e RET" "C-a C-k RET" (list :wait 0.5))
                     :width 120)))
             (true (tuatara.frontend.fake:fake-frame-showing f "No new name given"))
             (false (member "textDocument/rename" (told log) :test #'string=)))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp failing-work-leaves-the-rest)
  ;; what waits for work in the background failing is noted, and the rest is handed on
  (let* ((handed '())
         (tuatara.lsp::*lsp-background*
           (list (cons (list '(1)) (lambda (made) (declare (ignore made)) (error "it broke")))
                 (cons (list '(2)) (lambda (made) (push made handed))))))
    (tuatara.lsp::lsp-take-in-background)
    (is equal '(2) handed)
    (is equal '() tuatara.lsp::*lsp-background*)))

(define-test (lsp said-kept-none)
  ;; with none of a server's lines kept, reading them goes on
  (is equal '(() 0) (multiple-value-list (tuatara.lsp::push-capped "a" '() 0 0)))
  (is equal '(("b" "a") 2) (multiple-value-list (tuatara.lsp::push-capped "b" '("a") 1 1)))
  (is equal '(("c") 1) (multiple-value-list (tuatara.lsp::push-capped "c" '("b" "a") 2 1))))

(define-test (lsp requests-numbered-one-way)
  ;; every request to a server has a number of its own, the question to end too
  (let ((server (server-taking-changes :utf-8)) (tuatara.lsp::*lsp-servers* '()))
    (tuatara.lsp::lsp-request server "one" nil #'list)
    (tuatara.lsp::lsp-promise server "two" nil)
    (tuatara.lsp::lsp-send-request server "three")
    (is equal '(("one" 1) ("two" 2) ("three" 3))
        (let* ((sent (messages-written server)) (first (tuatara.text:json-get (first sent) "id")))
          (mapcar (lambda (m) (list (tuatara.text:json-get m "method") (- (tuatara.text:json-get m "id") first -1)))
                  sent)))))

(define-test (lsp kept-places-handed-out-as-they-are)
  ;; the tokens a frame paints are those kept, moved with the text, not copies: little more than the 16 octets
  ;; of its place in the list is made for each
  (with-test-buffer (buffer "*tokens*" :text (make-string 4000 :initial-element #\a))
    (let* ((items (coerce (loop for at from 0 below 4000 by 10 collect (list at (+ at 5) :keyword)) 'simple-vector))
           (placed (tuatara.lsp::make-placed (tuatara.buffer:buffer-version buffer) items)))
      (flet ((shown () (tuatara.lsp::placed-between placed buffer 1004 2000)))
        (is = 100 (length (shown)))
        (is eq (svref items 100) (first (shown)))
        (true (< (/ (tuatara.bench::least-garbage #'shown :times 1000) 1000) (* 24 100)))
        (tuatara.buffer:buffer-delete buffer 1010 1015)
        (tuatara.buffer:buffer-insert buffer 0 "bb")
        ;; the one whose text went left out, the others where the text now has them
        (is equal '((1002 1007 :keyword) (1017 1022 :keyword)) (subseq (shown) 0 2))))))

(define-test (lsp state-sign-makes-nothing)
  ;; asked in each frame for each window, how servers serve a buffer makes no garbage
  (let* ((buffer (tuatara.buffer:make-buffer "state.py"))
         (doc (tuatara.lsp::make-lsp-doc buffer nil "file:///tmp/state.py")))
    (setf (tuatara.lsp::lsp-doc-servers doc) (list (stand-in-server "tui" :starting) (stand-in-server "kea" :ready))
          (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc))
    (is eq :ready (tuatara.lsp::lsp-buffer-state buffer))
    (flet ((made (function)
             (let ((before (bytes-consed)))
               (dotimes (i 10000) (funcall function buffer))
               (- (bytes-consed) before))))
      (tuatara.lsp::lsp-buffer-state buffer)
      (let ((docs (made #'tuatara.lsp::buffer-docs)) (state (made #'tuatara.lsp::lsp-buffer-state)))
        (true (< state (+ docs 50000)) "~:d octets made, ~:d by reading the documents" state docs)))
    (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
    (tuatara.buffer:kill-buffer buffer)))

(define-test (lsp code-fences-of-any-language-taken-out)
  (dolist (language '("" "python" "c++" "c#" "objective-c" "rust,ignore"))
    (is equal (format nil "int f();~%~%Text")
        (tuatara.lsp::markup-text (tuatara.text:json-object
                                   "kind" "markdown"
                                   "value" (format nil "```~a~%int f();~%```~%~%Text" language)))
        "~a" language)))

(define-test (lsp fixes-asked-for-with-the-whole-diagnostic)
  ;; a server is sent back what it found as it sent it, code and data with it, where the text now has it, and
  ;; nothing another server found
  (let ((tuatara.lsp::*lsp-doc-spec-functions* '()))
    (multiple-value-bind (buffer doc server) (one-doc-session (format nil "import os~%"))
      (unwind-protect
           (let* ((other (stand-in-server "tui" :ready))
                  (item (tuatara.text:json-read
                         "{\"range\": {\"start\": {\"line\": 0, \"character\": 7},
                                       \"end\": {\"line\": 0, \"character\": 9}},
                           \"severity\": 2, \"message\": \"unused\", \"code\": \"F401\", \"source\": \"Ruff\",
                           \"data\": {\"fix\": [1, 2]}}")))
             (dolist (by (list server other))
               (tuatara.lsp::keep-diagnostics buffer (cons doc by)
                                              (tuatara.lsp::diagnostic-entries doc by (vector item))))
             (tuatara.buffer:buffer-insert buffer 0 (format nil "x = 1~%"))
             (tuatara.lsp::lsp-send-text buffer)
             (let ((sent (tuatara.text:json-get (tuatara.lsp::code-action-params
                                                 doc server 13 13 (tuatara.lsp::buffer-diagnostics buffer))
                                                "context" "diagnostics")))
               (is = 1 (length sent))
               (is equal "F401" (tuatara.text:json-get sent 0 "code"))
               (is equal "Ruff" (tuatara.text:json-get sent 0 "source"))
               (is eql 2 (tuatara.text:json-get sent 0 "data" "fix" 1))
               (is eql 1 (tuatara.text:json-get sent 0 "range" "start" "line"))
               (is eql 0 (tuatara.text:json-get item "range" "start" "line"))))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
        (tuatara.buffer:kill-buffer buffer))))
  (true (tuatara.text:json-true-p (tuatara.text:json-get (tuatara.lsp::lsp-capabilities)
                                                         "textDocument" "publishDiagnostics" "dataSupport"))))

(define-test (lsp list-of-all-found-capped)
  ;; the list of what servers found holds the worst of all the open files too, in their order, and says so
  (let ((buffer (tuatara.buffer:make-buffer "many.py" :text (format nil "~{~a~%~}" (loop for i below 40 collect i))))
        (list (tuatara.buffer:make-buffer "list"))
        (tuatara.lsp::*lsp-most-diagnostics* 10)
        (tuatara.lsp::*lsp-file-diagnostics* (make-hash-table :test 'equal)))
    (let ((tuatara.buffer:*buffers* (list buffer)))
      (tuatara.lsp::keep-diagnostics buffer (cons :doc :server)
                                     (loop for i below 40
                                           collect (tuatara.lsp::make-diagnostic i (1+ i) (if (< i 35) 2 1) "m" "kea")))
      (tuatara.lsp::diagnostics-show list))
    (let ((text (tuatara.buffer:buffer-string list)))
      (true (search "servers: 40, the worst 10 shown" text) "~a" text)
      (is = 11 (count #\Newline text))
      (is = 5 (cl-ppcre:count-matches "error" text)))
    (mapc #'tuatara.buffer:kill-buffer (list buffer list))))

(define-test (lsp partial-completions-asked-for-again)
  ;; a server that says its completions are a part of what it has is asked again as more is typed, the list kept
  ;; open meanwhile though none it holds fits
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let ((file (namestring (merge-pathnames "p.py" dir)))
          (tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*language-servers* (stand-in-server-setting (merge-pathnames "told.log" dir)))
          (tuatara-user:*untrusted-directories* '())
          (tuatara-user:*typing-pause* 0.05))
      (alexandria:write-string-into-file (format nil "# a part only~%bad~%") file)
      (labels ((buffer () (tuatara.buffer:find-buffer "p.py"))
               (listed () (let ((popup (tuatara.command::editor-popup tuatara.command:*editor*)))
                            (and popup (map 'list #'tuatara.command:candidate-string
                                            (tuatara.command::popup-candidates popup))))))
        (unwind-protect
             (progn
               (auto-save-session
                (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                      (list :until (lambda () (and (buffer) (tuatara.lsp::buffer-diagnostics (buffer)))))
                      "M-> n a M-x c o m p l e t i o n - a t - p o i n t RET"
                      (list :until (lambda () (equal '("name_1" "name_2" "name_3") (sort (listed) #'string<))))
                      "m e _ 4" (list :until (lambda () (equal '("name_4") (listed)))) "TAB"
                      (list :until (lambda () (search "name_4" (tuatara.buffer:buffer-string (buffer)))))))
               (true t))
          (tuatara.lsp::lsp-stop-all))))))

(define-test (lsp languages-chosen-by-symbol-or-string)
  ;; a language chosen in a setting may be named by a symbol or a string
  (flet ((on-p (setting language)
           (let ((tuatara-user:*lsp-languages* setting)) (and (tuatara.lsp::lsp-language-on-p language) t))))
    (dolist (rust '(rust "rust" "Rust"))
      (true (on-p (list rust) 'rust))
      (false (on-p (list rust) 'python))
      (false (on-p (list :not rust) 'rust))
      (true (on-p (list :not rust) 'python))))
  (let ((tuatara-user:*language-formatters* '(("python" "black" "-"))))
    (is equal '("black" "-") (tuatara.lsp::language-formatter-command 'python))))

(define-test (lsp rust-formatted-in-its-edition)
  ;; rustfmt is told the edition the nearest Cargo.toml names, its workspace's where it leaves it to that, and
  ;; 2021 where none says
  (with-test-directory (dir)
    (flet ((edition (&optional (at ""))
             (second (tuatara.lsp::formatter-arguments (tuatara.lsp::language-formatter-command 'rust)
                                                       (namestring (merge-pathnames at dir)))))
           (cargo (at text)
             (put-file (ensure-directories-exist (merge-pathnames (concatenate 'string at "Cargo.toml") dir)) text)))
      (is equal "2021" (edition))
      (cargo "" (format nil "[package]~%name = \"kea\"~%edition = \"2024\" # the newest~%[dependencies]~%edition = \"1\"~%"))
      (is equal "2024" (edition))
      (cargo "" (format nil "[workspace]~%members = [\"tui\"]~%[workspace.package]~c~%edition = '2018'~c~%"
                        #\Return #\Return))
      (cargo "tui/" (format nil "[package]~%name = \"tui\"~%edition.workspace = true~%"))
      (is equal "2018" (edition "tui/"))
      (cargo "tui/" (format nil "[package]~%edition = { workspace = true }~%"))
      (is equal "2018" (edition "tui/"))
      (cargo "tui/" (format nil "[package]~%edition = \"2024; rm\"~%"))
      (is equal "2018" (edition "tui/")))))

(define-test (lsp formatter-outside-the-sandbox-stopped)
  ;; a formatter run outside the sandbox ends with the job it runs in
  (with-test-directory (dir)
    (let* ((formatter (stand-in-formatter dir :script "sleep 20"))
           (buffer (tuatara.buffer:make-buffer "slow.py"))
           (job (tuatara.lsp::make-format-job buffer (tuatara.buffer:buffer-version buffer) formatter nil))
           (done nil) (start (get-internal-real-time)))
      (unwind-protect
           (progn
             (tuatara.runtime:start-job-thread
              job (lambda (job)
                    (let ((tuatara-user:*format-in-sandbox* nil))
                      (tuatara.lsp::formatter-output formatter '() (tuatara.text:string-octets "x") (namestring dir)
                                                     (tuatara.runtime:job-cancel job)))
                    (setf done t)))
             (sleep 0.5)
             (tuatara.runtime:job-stop job)
             (loop until (or done (> (tuatara.runtime:seconds-since start) 10)) do (sleep 0.05))
             (true (< (tuatara.runtime:seconds-since start) 5)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (lsp lenses-found-where-the-text-has-them)
  ;; with a line put in above and the server not yet answering anew, a code lens is run from its own line
  (multiple-value-bind (f editor) (run-keys "")
    (declare (ignore f))
    (let ((tuatara.command:*editor* editor) (tuatara.lsp::*lsp-doc-spec-functions* '()) (ran '()))
      (multiple-value-bind (buffer doc server) (one-doc-session (format nil "def a~%def b~%"))
        (unwind-protect
             (flet ((lens (line title)
                      (tuatara.text:json-object
                       "range" (tuatara.text:json-object
                                "start" (tuatara.text:json-object "line" line "character" 0)
                                "end" (tuatara.text:json-object "line" line "character" 3))
                       "command" (tuatara.text:json-object "title" title "command" title)))
                    (run (at)
                      (setf ran '())
                      (let ((tuatara.command:*current-buffer* buffer))
                        (setf (tuatara.buffer:buffer-point buffer) at)
                        (sb-int:encapsulate 'tuatara.lsp::lsp-do-action 'noted
                                            (lambda (f server action)
                                              (declare (ignore f server))
                                              (push (tuatara.text:json-get action "title") ran)))
                        (unwind-protect (tuatara.lsp::lsp-code-lens)
                          (sb-int:unencapsulate 'tuatara.lsp::lsp-do-action 'noted)))
                      ran))
               (tuatara.lsp::show-lenses buffer doc server (list (lens 0 "run a") (lens 1 "run b")))
               (is equal '("run a") (run 0))
               (tuatara.buffer:buffer-insert buffer 0 (format nil "new~%"))
               (tuatara.lsp::lsp-send-text buffer)
               (is equal '() (run 0))
               (is equal '("run a") (run 4))
               (is equal '("run b") (run 10))
               ;; what one with no title says is not asked against the newer text
               (is = 0 (nth-value 1 (counting-calls (tuatara.lsp::resolve-lenses :stub nil)
                                      (tuatara.lsp::resolve-shown-lenses buffer (cons 0 3))))))
          (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
          (tuatara.buffer:kill-buffer buffer))))))

(defun text-edit-json (line character end-line end-character text)
  "A server's TextEdit putting TEXT in the place of LINE and CHARACTER to END-LINE and END-CHARACTER."
  (flet ((at (line character) (tuatara.text:json-object "line" line "character" character)))
    (tuatara.text:json-object "range" (tuatara.text:json-object "start" (at line character)
                                                                "end" (at end-line end-character))
                              "newText" text)))

(defmacro with-one-doc ((buffer doc server &key shadow) text &body body)
  "Run BODY with BUFFER, DOC and SERVER as ONE-DOC-SESSION gives them of TEXT, the document the source blocks of the
language SHADOW when given, in a session of an editor, nothing untrusted; the buffer goes after."
  `(let ((tuatara.lsp::*lsp-doc-spec-functions* '())
         (tuatara-user:*untrusted-directories* '()))
     (with-editor-session (editor)
       (multiple-value-bind (,buffer ,doc ,server) (one-doc-session ,text ,shadow)
         (declare (ignorable ,doc ,server))
         (unwind-protect (progn ,@body)
           (setf (tuatara.buffer:buffer-local ,buffer 'tuatara.lsp::lsp-docs) nil)
           (tuatara.buffer:kill-buffer ,buffer))))))

(define-test (lsp edits-of-a-notes-code-keep-its-blocks)
  ;; what a server puts in an indented block has the block's indentation and Org's commas; what it puts above the
  ;; code goes to the first code after it, never into the prose; what would change the prose is refused
  (let ((python (tuatara.defaults::find-language 'python))
        (note (format nil "#+title: Note~%~%#+begin_src python~%  def f():~%      return 1~%#+end_src~%")))
    (loop for (what edit wanted refused) in
          (list (list "a line before the first" (text-edit-json 3 0 3 0 (format nil "import os~%"))
                      (list "  import os" "  def f():" "      return 1"))
                (list "an import at the top" (text-edit-json 0 0 0 0 (format nil "import os~%"))
                      (list "  import os" "  def f():" "      return 1"))
                (list "an import with no newline" (text-edit-json 1 0 1 0 "import os")
                      (list "  import os" "  def f():" "      return 1"))
                (list "a line past the end" (text-edit-json 6 0 6 0 (format nil "g = f~%"))
                      (list "  def f():" "      return 1" "  g = f"))
                (list "two lines in one's place" (text-edit-json 4 4 4 12 (format nil "x = 2~%~%    return x"))
                      (list "  def f():" "      x = 2" "" "      return x"))
                (list "lines Org would read" (text-edit-json 4 4 4 12 (format nil "return (2~%* 3)~%#+x"))
                      (list "  def f():" "      return (2" "  ,* 3)" "  ,#+x"))
                (list "the last line taken out" (text-edit-json 4 0 5 0 "") (list "  def f():"))
                (list "a name in a line" (text-edit-json 3 4 3 5 "g") (list "  def g():" "      return 1"))
                (list "the prose replaced" (text-edit-json 0 0 3 0 "") (list "  def f():" "      return 1")
                      "outside its code")
                (list "a line ending the block" (text-edit-json 4 4 4 12 (format nil "x~%    #+end_src"))
                      (list "  def f():" "      return 1") "end the source block"))
          do (with-one-doc (buffer doc server :shadow python) note
               (let ((outcome (tuatara.lsp::lsp-apply-file-edits server "file:///tmp/one.py" (vector edit))))
                 (if refused
                     (true (and (stringp outcome) (search refused outcome)) "~a: ~a" what outcome)
                     (is eq t outcome "~a: ~a" what outcome)))
               (is string= (format nil "#+title: Note~%~%#+begin_src python~%~{~a~%~}#+end_src~%" wanted)
                   (tuatara.buffer:buffer-string buffer) "~a" what)))))

(define-test (lsp edits-of-a-notes-code-as-the-server-has-them)
  ;; whatever a server changes in a note's code, the note then shows it the text it made
  (let ((python (tuatara.defaults::find-language 'python)) (*random-state* (sb-ext:seed-random-state 24)))
    (flet ((one-of (&rest things) (elt things (random (length things)))))
      (dotimes (round 150)
        (let* ((indent (make-string (random 4) :initial-element #\Space))
               (code (list* "top = 1" (loop repeat (1+ (random 5))
                                            collect (one-of "x = 1" "    return é" "" "* 2" "#+x" ",* y" "  z"))))
               (note (format nil "Words.~%#+begin_src python~%~{~a~%~}#+end_src~%* Head~%~
                                  #+begin_src bash~%  ls~%#+end_src~%"
                             (mapcar (lambda (line) (tuatara.lsp::org-code-line line indent)) code))))
          (with-one-doc (buffer doc server :shadow python) note
            (let* ((shown (tuatara.text:rope-string (tuatara.lsp::lsp-doc-rope doc)))
                   (edits (loop with line = 3
                                while (< line (+ 2 (length code)))
                                collect (let* ((text (elt code (- line 2)))
                                               (end-line (min (+ line (random 2)) (+ 1 (length code))))
                                               (from (random (1+ (length text))))
                                               (to (if (= line end-line)
                                                       (+ from (random (1+ (- (length text) from))))
                                                       (random (1+ (length (elt code (- end-line 2))))))))
                                          (prog1 (text-edit-json line from end-line to
                                                                 (one-of "" "a" (format nil "b~%") (format nil "~%* c")
                                                                         (format nil "  d~%~%#+e") "* "))
                                            (setf line (+ end-line 1 (random 2)))))))
                   (wanted (lsp-applied shown (map 'vector (lambda (edit)
                                                                   (tuatara.text:json-object
                                                                    "range" (tuatara.text:json-get edit "range")
                                                                    "text" (tuatara.text:json-get edit "newText")))
                                                        (reverse edits))
                                        :utf-16)))
              ;; T, or NIL when what was put in is what was there
              (false (stringp (tuatara.lsp::lsp-apply-file-edits server "file:///tmp/one.py" (coerce edits 'vector))))
              (is string= wanted (values (tuatara.lsp::org-blocks-shadow buffer python))
                  "~s with ~s" note edits)
              (true (search (format nil "#+end_src~%* Head~%#+begin_src bash~%  ls~%")
                            (tuatara.buffer:buffer-string buffer))))))))))

(define-test (lsp edits-leave-what-was-typed-since)
  ;; an edit of a line of a note's code typed over since it was sent is not made; one elsewhere is, moved with it
  (let ((python (tuatara.defaults::find-language 'python))
        (note (format nil "#+begin_src python~%  a = 1~%  b = 2~%#+end_src~%")))
    (with-one-doc (buffer doc server :shadow python) note
      (tuatara.buffer:buffer-insert buffer (search "a = 1" note) "aa")
      (is eq t (tuatara.lsp::lsp-apply-file-edits server "file:///tmp/one.py"
                                                  (vector (text-edit-json 2 0 2 0 (format nil "c = 3~%")))))
      (is string= (format nil "#+begin_src python~%  aaa = 1~%  c = 3~%  b = 2~%#+end_src~%")
          (tuatara.buffer:buffer-string buffer)))
    (with-one-doc (buffer doc server :shadow python) note
      (tuatara.buffer:buffer-insert buffer (+ 2 (search "a = 1" note)) "typed ")
      (true (search "typed over" (tuatara.lsp::lsp-apply-file-edits
                                  server "file:///tmp/one.py"
                                  (vector (text-edit-json 1 0 1 5 (format nil "x~%y"))))))
      (true (search "a typed = 1" (tuatara.buffer:buffer-string buffer))))))

(defun offered (server doc position &rest items)
  "ITEMS, JSON objects of completions, noted as offered by SERVER for DOC as it was sent, at byte POSITION."
  (dolist (item items (first items))
    (setf (gethash item tuatara.lsp::*completion-origins*)
          (list doc server (tuatara.lsp::doc-copy-as-sent doc) position))))

(define-test (lsp completions-import-put-in-after-a-pause)
  ;; the import a completion makes is put in though the text was sent again, and spoken of, since it was offered
  (dolist (capability '("diagnosticProvider" "completionProvider"))
    (with-one-doc (buffer doc server) (format nil "x~%Has~%")
      (setf (gethash capability (tuatara.lsp::lsp-server-capabilities server)) t)
      (let ((item (offered server doc 5 (tuatara.text:json-object
                                         "label" "HashMap"
                                         "additionalTextEdits"
                                         (vector (text-edit-json 0 0 0 0 (format nil "import HashMap~%")))))))
        (tuatara.buffer:buffer-insert buffer 5 "h")
        (tuatara.lsp::lsp-send-text buffer)
        (tuatara.lsp::note-heard doc server nil)
        (true (tuatara.lsp::put-completion-edits buffer item))
        (is string= (format nil "import HashMap~%x~%Hash~%") (tuatara.buffer:buffer-string buffer))))))

(define-test (lsp completions-put-in-their-own-place)
  ;; each completion takes the place its server names, whatever the others offered with it name: from before the
  ;; word, within it, or past the cursor
  (flet ((item (text from to &optional snippet)
           (let ((item (tuatara.text:json-object "label" text "textEdit" (text-edit-json 0 from 0 to text))))
             (when snippet (setf (gethash "insertTextFormat" item) 2))
             item)))
    (dolist (flipped '(nil t))
      (loop for (typed chosen wanted) in '(("" 0 "foo.bar") ("r" 0 "foo.bar") ("" 1 "if foo:") ("" 2 "if foo {}"))
            do (with-one-doc (buffer doc server) (format nil "foo.ba~%")
                 (let* ((items (list (item "bar" 4 6) (item "if foo:" 0 6) (item "if foo {$0}" 0 6 t)))
                        (start (progn (apply #'offered server doc 6 items)
                                      (tuatara.lsp::lsp-completion-start
                                       buffer doc server (if flipped (reverse items) items) 6)))
                        (candidate (tuatara.command:make-candidate
                                    (tuatara.lsp::lsp-completion-item-text (elt items chosen))
                                    :value (elt items chosen))))
                   (is = 4 start)
                   (tuatara.buffer:buffer-insert buffer 6 typed)
                   (tuatara.lsp::lsp-send-text buffer)
                   (let ((after (tuatara.buffer:buffer-replace buffer start (+ 6 (length typed))
                                                               (tuatara.command:candidate-string candidate)))
                         (tuatara.command:*current-buffer* buffer))
                     (tuatara.lsp::lsp-completion-inserted buffer candidate start after))
                   (is string= (format nil "~a~%" wanted) (tuatara.buffer:buffer-string buffer)))))))
  ;; past the cursor, and from within the word
  (loop for (from to position wanted) in '((0 3 2 "bar") (1 2 2 "bbarr"))
        do (with-one-doc (buffer doc server) (format nil "bar~%")
             (let ((item (tuatara.text:json-object "label" "bar" "textEdit" (text-edit-json 0 from 0 to "bar")))
                   (tuatara.command:*current-buffer* buffer))
               (offered server doc position item)
               (tuatara.lsp::lsp-completion-inserted buffer (tuatara.command:make-candidate "bar" :value item) 0
                                                     (tuatara.buffer:buffer-replace buffer 0 position "bar"))
               (is string= (format nil "~a~%" wanted) (tuatara.buffer:buffer-string buffer))))))

(define-test (lsp edits-without-a-version-are-of-the-text-then)
  ;; changes that name no text are made in the one that was sent as they came, not one sent since
  (with-one-doc (buffer doc server) (format nil "one~%two~%")
    (let ((edit (tuatara.text:json-object
                 "changes" (tuatara.text:json-object "file:///tmp/one.py" (vector (text-edit-json 1 0 1 3 "TWO")))))
          (texts (tuatara.lsp::lsp-texts-sent server)))
      (tuatara.buffer:buffer-insert buffer 0 (format nil "new~%"))
      (tuatara.lsp::lsp-send-text buffer)
      (is eql 1 (tuatara.lsp::lsp-apply-workspace-edit server edit :texts texts))
      (is string= (format nil "new~%one~%TWO~%") (tuatara.buffer:buffer-string buffer)))))

(define-test (lsp two-parts-for-one-file-both-made)
  ;; a file not open that a server names twice has both its parts changed
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "z.py" dir) (format nil "one~%two~%"))))
      (with-one-doc (buffer doc server) "x"
        (setf (tuatara.lsp::lsp-server-root server) (namestring dir))
        (flet ((part (line text)
                 (tuatara.text:json-object
                  "textDocument" (tuatara.text:json-object "uri" (tuatara.lsp::path-uri (namestring path))
                                                           "version" :null)
                  "edits" (vector (text-edit-json line 0 line 3 text)))))
          (multiple-value-bind (files left)
              (tuatara.lsp::lsp-apply-workspace-edit server (tuatara.text:json-object
                                                             "documentChanges" (vector (part 0 "ONE") (part 1 "TWO"))))
            (is eql 1 files)
            (false left))
          (let ((visited (tuatara.defaults::buffer-visiting (namestring path))))
            (is string= (format nil "ONE~%TWO~%") (tuatara.buffer:buffer-string visited))
            (tuatara.buffer:buffer-mark-saved visited)
            (tuatara.buffer:kill-buffer visited)))))))

(define-test (lsp too-large-as-another-attaches)
  ;; a document grown too large, found as a second server is given it, is open in neither
  (with-one-doc (buffer doc first) "abc"
    (let ((second (server-taking-changes :utf-16))
          (tuatara.lsp::*lsp-largest-document* 5))
      (tuatara.buffer:buffer-insert buffer 3 "defghijk")
      (tuatara.lsp::lsp-attach second doc)
      (is = 0 (length (tuatara.lsp::buffer-docs buffer)))
      (is = 0 (length (tuatara.lsp::lsp-doc-servers doc)))
      (is = 0 (length (tuatara.lsp::lsp-server-documents first)))
      (is = 0 (length (tuatara.lsp::lsp-server-documents second)))
      (false (messages-written second)))))

(define-test (lsp asked-once-at-many-cursors)
  ;; what asks a question or shows a list is run once, not at each cursor
  (dolist (command '(tuatara.lsp::lsp-rename tuatara.lsp::lsp-code-actions tuatara.lsp::lsp-code-lens
                     tuatara.lsp::lsp-describe-thing-at-point tuatara.lsp::lsp-find-references
                     tuatara.lsp::lsp-incoming-calls tuatara.lsp::lsp-outgoing-calls))
    (true (tuatara.command:once-at-cursors-p command) "~a" command)))

(define-test (lsp lone-returns-end-lines-as-servers-count-them)
  ;; the protocol ends a line at a carriage return alone too, and so do the places given and read
  (let ((server (fake-server "/nowhere/"))
        (rope (tuatara.text:string->rope (format nil "a~cb~c~%c~%d" #\Return #\Return))))
    (is equal '(0 1 2 3) (loop for name in '("a" "b" "c" "d")
                               collect (tuatara.text:json-get
                                        (tuatara.lsp::lsp-position server rope
                                                                   (search name (tuatara.text:rope-string rope)))
                                        "line")))))

(define-test (lsp saved-once-a-format-by-hand-is-over)
  ;; a save asked for while M-x format-buffer is at work writes the text laid out; one it put nothing in, as the
  ;; text was changed meanwhile, is laid out anew first
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (loop for (typed wanted) in '((nil "x = 1") ("M-< y SPC SPC = SPC 2 RET" "y = 2|x = 1"))
            do (with-test-directory (dir)
                 (let* ((file (put-file (merge-pathnames "a.py" dir) (format nil "x   =  1~%")))
                        (tuatara-user:*untrusted-directories* '())
                        (tuatara-user:*format-on-save* '(python))
                        (tuatara-user:*language-servers* '())
                        (tuatara.defaults::*modal-editing* nil)
                        (tuatara-user:*language-formatters*
                          (list (list 'python (stand-in-formatter dir :script "sleep 0.7; exec sed 's/  */ /g'")))))
                   (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                                            "SPC DEL M-x f o r m a t - b u f f e r RET"
                                            (or typed "C-f") "C-x C-s"
                                            (list :until (lambda ()
                                                           (string= wanted
                                                                    (substitute
                                                                     #\| #\Newline
                                                                     (string-right-trim
                                                                      '(#\Newline)
                                                                      (alexandria:read-file-into-string file))))))))
                   (is string= (format nil "~a~%" (substitute #\Newline #\| wanted))
                       (alexandria:read-file-into-string file))
                   (let ((buffer (tuatara.buffer:find-buffer "a.py")))
                     (when buffer
                       (false (tuatara.buffer:buffer-modified-p buffer))
                       (tuatara.buffer:kill-buffer buffer))))))))

(defun text-on-disk (path)
  "The text of the file at PATH, its last newline left out, NIL when it is not there."
  (and (probe-file path) (string-right-trim '(#\Newline) (alexandria:read-file-into-string path))))

(define-test (lsp saves-waiting-for-a-format-all-made)
  ;; however the format ends that saves wait for, begun by hand or by the first of them, each is made: the file, the
  ;; other one it is saved as, and what was to follow each; and the buffer is saved again after
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (loop for (ending script by-hand laid-out)
              in '((:put-in "sleep 0.5; exec sed 's/  */ /g'" t t) (:put-in "sleep 0.5; exec sed 's/  */ /g'" nil t)
                   (:failed "sleep 0.5; exit 3" t nil) (:failed "sleep 0.5; exit 3" nil nil)
                   (:stopped "sleep 0.5; exec sed 's/  */ /g'" nil nil)
                   (:read-only "sleep 0.5; exec sed 's/  */ /g'" t nil)
                   (:read-only "sleep 0.5; exec sed 's/  */ /g'" nil nil)
                   (:signals "sleep 0.5; exec sed 's/  */ /g'" t nil)
                   (:signals "sleep 0.5; exec sed 's/  */ /g'" nil nil))
            do (with-test-directory (dir)
                 (let* ((file (namestring (put-file (merge-pathnames "a.py" dir) (format nil "x = 0~%"))))
                        (other (native-in dir "b.py"))
                        (tuatara-user:*untrusted-directories* '())
                        (tuatara-user:*format-on-save* '(python))
                        (tuatara-user:*language-servers* '())
                        (tuatara.defaults::*modal-editing* nil)
                        (tuatara-user:*language-formatters*
                          (list (list 'python (stand-in-formatter dir :script script))))
                        (wanted (if laid-out "x = 1" "x   =  1"))
                        (followed '()) (buffer nil))
                   (flet ((follow (name) (lambda (b) (declare (ignore b)) (push name followed))))
                     (unwind-protect
                          (auto-save-session
                           (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                 (lambda ()
                                   (setf buffer (tuatara.command:current-buffer))
                                   (tuatara.buffer:buffer-replace buffer 0 5 "x   =  1")
                                   (when (eq ending :signals)
                                     (sb-int:encapsulate 'tuatara.lsp::put-text-by-lines 'fails
                                                         (lambda (function &rest arguments)
                                                           (declare (ignore function arguments))
                                                           (error "no room"))))
                                   (when by-hand (tuatara.lsp::start-formatting buffer))
                                   (true (tuatara.defaults::save-buffer-with-care buffer :then (follow :own)))
                                   (true (tuatara.defaults::save-buffer-with-care buffer :path other
                                                                                         :then (follow :other)))
                                   (is string= "x = 0" (text-on-disk file))
                                   (case ending
                                     (:stopped (tuatara.runtime:job-stop
                                                (tuatara.runtime:running-job buffer 'tuatara.lsp::format-job)))
                                     (:read-only (setf (tuatara.buffer:buffer-read-only-p buffer) t))))
                                 (list :until (lambda () (= 2 (length followed))))
                                 (lambda ()
                                   (is equal '(:own :other) (reverse followed) "~a" ending)
                                   (is string= wanted (text-on-disk file) "~a ~a" ending by-hand)
                                   (is string= wanted (text-on-disk other) "~a ~a" ending by-hand)
                                   (false (tuatara.buffer:buffer-modified-p buffer))
                                   (setf (tuatara.buffer:buffer-read-only-p buffer) nil)
                                   (tuatara.buffer:buffer-insert buffer 0 (format nil "w = 2~%")))
                                 "C-x C-s"
                                 (list :until (lambda () (eql 0 (search "w = 2" (text-on-disk other)))))))
                       (when (eq ending :signals)
                         (sb-int:unencapsulate 'tuatara.lsp::put-text-by-lines 'fails))
                       (when buffer (tuatara.buffer:kill-buffer buffer)))))))))

(define-test (lsp what-follows-waiting-saves-in-their-order)
  ;; the second save held until what was to follow the first has been looked at: it waits for that save, and comes before
  ;; what follows the second, which may kill the buffer
  (with-test-directory (dir)
    (let* ((file (namestring (put-file (merge-pathnames "a.txt" dir) (format nil "kea~%"))))
           (other (native-in dir "b.txt"))
           (tuatara-user:*format-on-save* nil) (tuatara.defaults::*modal-editing* nil) (tuatara.defaults::*save-wait* 0)
           (gate (list nil)) (held (list nil)) (followed '()) (buffer nil))
      (flet ((follow (name)
               (lambda (b)
                 (push (list name (and (tuatara.defaults::live-buffer-p b) t)) followed)
                 (when (eq name :other) (tuatara.buffer:kill-buffer b)))))
        (sb-int:encapsulate 'tuatara.io::write-text-file 'held
                            (lambda (function rope path &rest arguments)
                              (when (uiop:string-suffix-p (tuatara.io:native path) "/b.txt")
                                (setf (car held) t)
                                (wait-until (lambda () (car gate)) 30))
                              (apply function rope path arguments)))
        (unwind-protect
             (auto-save-session
              (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                    (lambda ()
                      (setf buffer (tuatara.command:current-buffer))
                      (tuatara.buffer:buffer-insert buffer 0 "tui ")
                      (loop for (path name) in (list (list nil :own) (list other :other))
                            do (let ((tuatara.lsp::*save-path* path) (tuatara.lsp::*save-then* (follow name)))
                                 (tuatara.lsp::put-off-save buffer)))
                      (tuatara.lsp::make-waiting-saves buffer))
                    ;; the first is taken in, and what came of that has had its turn as a command
                    (list :until (lambda ()
                                   (and (car held)
                                        (null (tuatara.command::editor-deferred tuatara.command:*editor*)))))
                    (lambda ()
                      (is equal '() followed)
                      (setf (car gate) t))
                    (list :until (lambda () (= 2 (length followed))))))
          (setf (car gate) t)
          (sb-int:unencapsulate 'tuatara.io::write-text-file 'held)
          (when (and buffer (tuatara.defaults::live-buffer-p buffer)) (tuatara.buffer:kill-buffer buffer)))
        (is equal '((:own t) (:other t)) (reverse followed))
        (is string= "tui kea" (text-on-disk file))
        (is string= "tui kea" (text-on-disk other))))))

(define-test (lsp saves-waiting-for-a-servers-format-all-made)
  ;; the same where a language server lays the text out, whatever it answers, or the buffer read only by then
  (dolist (ending '(:answered :timeout :read-only))
    (with-test-directory (dir)
      (with-one-doc (buffer doc server) (format nil "x  = 1~%")
        (let ((tuatara.defaults::*before-save-functions* (list 'tuatara.lsp::format-before-save))
              (tuatara-user:*format-on-save* '(python))
              (one (native-in dir "one.py")) (two (native-in dir "two.py"))
              (wanted (if (eq ending :answered) "x = 1" "x  = 1"))
              (waiting '()))
          (setf (gethash "documentFormattingProvider" (tuatara.lsp::lsp-server-capabilities server)) t)
          (sb-int:encapsulate 'tuatara.lsp::buffer-language 'python
                              (lambda (function &rest arguments)
                                (declare (ignore function arguments))
                                (tuatara.defaults::find-language 'python)))
          (sb-int:encapsulate 'tuatara.lsp::installed-program 'none (constantly nil))
          (sb-int:encapsulate 'tuatara.lsp::lsp-request 'kept
                              (lambda (function server method parameters then &key seconds)
                                (declare (ignore function server method parameters seconds))
                                (push then waiting)))
          (unwind-protect
               (progn
                 (true (tuatara.defaults::save-buffer-with-care buffer :path one))
                 (true (tuatara.defaults::save-buffer-with-care buffer :path two))
                 (false (or (text-on-disk one) (text-on-disk two)))
                 (when (eq ending :read-only) (setf (tuatara.buffer:buffer-read-only-p buffer) t))
                 (is = 1 (length waiting))
                 ;; what fails in it is only noted, as when a server answers
                 (ignore-errors
                  (if (eq ending :timeout)
                      (funcall (first waiting) nil :timeout)
                      (funcall (first waiting) (vector (text-edit-json 0 1 0 3 " ")) nil)))
                 (loop repeat 500
                       until (and (text-on-disk one) (text-on-disk two))
                       do (tuatara.runtime:take-in-jobs)
                          (sleep 1/100))
                 (is equal wanted (text-on-disk one) "~a" ending)
                 (is equal wanted (text-on-disk two) "~a" ending))
            (sb-int:unencapsulate 'tuatara.lsp::buffer-language 'python)
            (sb-int:unencapsulate 'tuatara.lsp::installed-program 'none)
            (sb-int:unencapsulate 'tuatara.lsp::lsp-request 'kept)))))))

(defun call-with-a-save-awaiting-its-server (function &key (on-disk "") between)
  "Call FUNCTION with a buffer of one.py, its path and a function: the buffer's text, x  = 1, is to be formatted before
it is saved, and that function gives the server's answer, ANSWER as LSP-REQUEST's THEN takes it, a result and an error.
The save is asked for, and put off, before FUNCTION is called. BETWEEN, a function of the path, is called before that;
ON-DISK is the text of the file first."
  (with-test-directory (dir)
    (with-one-doc (buffer doc server) (format nil "x  = 1~%")
      (let ((tuatara.defaults::*before-save-functions* (list 'tuatara.lsp::format-before-save))
            (tuatara.defaults::*saves-to-come* (list 'tuatara.lsp::format-save-to-come))
            (tuatara-user:*format-on-save* '(python))
            (path (native-in dir "one.py"))
            (waiting nil))
        (setf (gethash "documentFormattingProvider" (tuatara.lsp::lsp-server-capabilities server)) t
              ;; as a file visited has it: under a string the file on disk would not be looked at
              (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path path))
        (put-file path on-disk)
        (setf (tuatara.io::buffer-file-stamp buffer) (tuatara.io:path-stamp path))
        ;; no content has this number: changed, and not saved
        (tuatara.buffer:buffer-mark-saved buffer -1)
        (when between (funcall between path))
        (with-functions-replaced ((tuatara.lsp::buffer-language
                                   (lambda (&rest arguments)
                                     (declare (ignore arguments))
                                     (tuatara.defaults::find-language 'python)))
                                  (tuatara.lsp::installed-program (constantly nil))
                                  (tuatara.lsp::lsp-request
                                   (lambda (server method parameters then &key seconds)
                                     (declare (ignore server method parameters seconds))
                                     (setf waiting then))))
          (true (tuatara.defaults::save-buffer-with-care buffer))
          (true waiting)
          (funcall function buffer path
                   (lambda (&optional result error) (funcall (shiftf waiting nil) result error))))))))
(defun saves-ended (buffer)
  "Wait, at most ten seconds, until no save of BUFFER runs, and take it in."
  (tuatara.runtime:wait-until (lambda ()
                                (tuatara.runtime:take-in-jobs)
                                (null (tuatara.io:save-of buffer)))
                              10))

(define-test (lsp leaving-waits-for-a-save-that-awaits-its-server)
  ;; what leaves the editor waits for the save put off, whether the server answers late, never or with an error; the
  ;; mode line shows the save until then
  (loop for (answer error wanted) in (list (list (vector (text-edit-json 0 1 0 3 " ")) nil "x = 1")
                                           (list nil :timeout "x  = 1")
                                           (list nil (tuatara.text:json-object "message" "no room") "x  = 1"))
        do (call-with-a-save-awaiting-its-server
            (lambda (buffer path answered)
              (let ((ticks 0))
                (true (search "Save waits" (tuatara.defaults::files-mode-line nil buffer)))
                (is string= "" (alexandria:read-file-into-string path))
                (with-functions-replaced ((tuatara.lsp::lsp-tick (lambda (editor)
                                                                   (declare (ignore editor))
                                                                   (when (= 3 (incf ticks))
                                                                     (funcall answered answer error)))))
                  (true (tuatara.defaults::saves-ended-p (list buffer))))
                (is = 3 ticks)
                (is equal wanted (text-on-disk path) "~s" error)
                (false (tuatara.buffer:buffer-modified-p buffer))
                (false (search "Save waits" (or (tuatara.defaults::files-mode-line nil buffer) "")))
                (when error
                  (true (search "could not format" (last-message)) "~a" (last-message))
                  (true (search "Wrote" (last-message)) "~a" (last-message))))))))

(define-test (lsp typing-does-not-keep-a-save-waiting)
  ;; the text changed before the server answers: it is saved as it is then, once, no other answer asked for, and that it
  ;; was not laid out is said with the save
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (tuatara.buffer:buffer-insert buffer 0 (format nil "y  = 2~%"))
     (funcall answered (vector (text-edit-json 0 1 0 3 " ")))
     (true (saves-ended buffer))
     (is string= (format nil "y  = 2~%x  = 1") (text-on-disk path))
     (false (tuatara.lsp::format-awaited-p buffer))
     (true (search "Wrote" (last-message)))
     (true (search "changed while" (last-message)) "~a" (last-message)))))

(define-test (lsp a-save-that-fails-once-its-server-answered-is-told)
  ;; the buffer stays changed, the file is as it was, that and why is said, and nothing waits any more
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (with-functions-replaced ((tuatara.io:start-save (lambda (&rest arguments)
                                                        (declare (ignore arguments))
                                                        (error "No space left on device"))))
       (funcall answered (vector (text-edit-json 0 1 0 3 " "))))
     (is string= (format nil "~a is not saved: No space left on device" (tuatara.buffer:buffer-name buffer))
         (last-message))
     (true (tuatara.buffer:buffer-modified-p buffer))
     (is string= "" (alexandria:read-file-into-string path))
     (false (tuatara.buffer:buffer-local buffer 'tuatara.lsp::waiting-saves))
     (false (tuatara.defaults::save-to-come buffer))
     (true (tuatara.defaults::save-buffer-with-care buffer))
     (true (saves-ended buffer))
     (is string= "x = 1" (text-on-disk path)))))

(define-test (lsp leaving-waits-for-every-save-that-waited)
  ;; three saves of one buffer wait, as its own file and as two others, and are made one after another: whichever of
  ;; them is slow, or all, and whether the first runs already as leaving is asked for or none does, all are on disk
  ;; before the editor goes; when one fails that is told, the editor stays, and the others are made
  (loop for (slow failing) in '((:all nil) ("two.py" nil) ("one.py" nil) ("three.py" nil)
                                ("two.py" "two.py") ("two.py" "three.py") ("one.py" "one.py"))
        do (dolist (running '(t nil))
             (call-with-a-save-awaiting-its-server
              (lambda (buffer path answered)
                (let* ((tuatara.defaults::*save-wait* 1/20)
                       (paths (loop for name in '("one.py" "two.py" "three.py")
                                    collect (concatenate 'string (directory-namestring path) name)))
                       (answer (vector (text-edit-json 0 1 0 3 " ")))
                       (case (list slow failing running)) (said '()))
                  (dolist (path (rest paths)) (tuatara.defaults::save-buffer-with-care buffer :path path))
                  (call-with-writes-met
                   (lambda ()
                     (with-functions-replaced ((tuatara.lsp::lsp-tick (lambda (editor)
                                                                        (declare (ignore editor))
                                                                        (when answer
                                                                          (funcall answered (shiftf answer nil))))))
                       (when running (tuatara.lsp::lsp-tick nil))
                       (with-functions-replaced ((tuatara.defaults::y-or-n-p* (constantly t))
                                                 (tuatara.defaults::yes-or-no-p* (constantly t)))
                         (gathering-messages (said)
                           (let ((left (and (tuatara.defaults::jobs-quit-query)
                                            (tuatara.defaults::save-before-going (list buffer) "exiting"))))
                             (is eq (null failing) (and left t) "~a ~s" case said))))
                       ;; nothing runs on as it goes; what is left after a failure is made as well
                       (unless failing (false (tuatara.io:save-of buffer) "~a" case))
                       (tuatara.runtime:wait-until (lambda ()
                                                     (tuatara.runtime:take-in-jobs)
                                                     (null (tuatara.io:save-of buffer)))
                                                   10)))
                   (lambda (name)
                     (when (or (eq slow :all) (equal name slow)) (sleep 0.3))
                     (when (equal name failing) (error "No space left on device"))))
                  (loop for path in paths
                        unless (equal (file-namestring path) failing)
                          do (is equal "x = 1" (text-on-disk path) "~a ~a ~s" case path said))
                  (when failing
                    (true (find-if (lambda (words) (search "No space left" words)) said) "~a ~s" case said))))))))

(define-test (lsp leaving-waits-for-a-save-as-another-file)
  ;; the buffer has no changes of its own, and so is not asked about: the other file is written all the same
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (let ((other (concatenate 'string (directory-namestring path) "two.py")) (asked '()))
       (tuatara.defaults::save-buffer-with-care buffer :path other)
       (tuatara.buffer:buffer-mark-saved buffer)
       (with-functions-replaced ((tuatara.lsp::lsp-tick (lambda (editor)
                                                          (declare (ignore editor))
                                                          (when answered (funcall (shiftf answered nil)))))
                                 (tuatara.defaults::yes-or-no-p* (lambda (&rest arguments) (push arguments asked) t)))
         (true (tuatara.defaults::save-before-going (list buffer) "exiting")))
       (is equal '() asked)
       (is equal "x  = 1" (text-on-disk other))))))

(define-test (lsp no-waiting-save-is-made-as-the-editor-ends)
  ;; leaving was answered with no: the servers' end, which answers all that waits for them,
  ;; writes nothing and asks nothing, of a file changed on disk either
  (dolist (changed '(nil t))
    (call-with-a-save-awaiting-its-server
     (lambda (buffer path answered)
       (when changed (put-file path "written by another program"))
       (let ((asked '())
             (tuatara.lsp::*lsp-servers* (list (tuatara.lsp::make-lsp-server "late" '("late") path nil nil nil))))
         (with-functions-replaced ((tuatara.lsp::lsp-stop
                                    (lambda (server)
                                      (declare (ignore server))
                                      (funcall answered nil (tuatara.text:json-object "message" "it stopped"))))
                                   (tuatara.defaults::yes-or-no-p* (lambda (&rest arguments) (push arguments asked) t)))
           (tuatara.lsp::lsp-stop-all)
           (true (saves-ended buffer)))
         (is equal '() asked))
       (is string= (if changed "written by another program" "") (alexandria:read-file-into-string path))
       (true (tuatara.buffer:buffer-modified-p buffer))))))

(defun stopped-with-no-one-to-ask (&key closed answered)
  "End an editor with no one to ask, as the system asks a daemon to, or CLOSED, its terminal gone, with ANSWERED after
leaving was answered. What it asked all the same, what its log says, and the seconds
it was given to end in (GUARD-LEAVING), each time it was."
  (let ((asked '()) (given '())
        (tuatara.defaults::*daemon* (not closed)) (tuatara.defaults::*changes-answered-for* answered)
        (tuatara.defaults::*editor-end* (tuatara.defaults::make-editor-end))
        (tuatara.defaults::*waiting-save-functions* (list 'tuatara.lsp::make-waiting-saves)))
    (with-functions-replaced ((tuatara.defaults::stop-daemon (constantly nil))
                              (tuatara.defaults::guard-leaving
                               (lambda (end seconds &rest thread)
                                 (declare (ignore end thread))
                                 (push seconds given)))
                              (tuatara.defaults::yes-or-no-p* (lambda (&rest arguments) (push arguments asked) t)))
      (let ((log (with-output-to-string (*error-output*)
                   (if closed
                       (tuatara.defaults::changes-at-exit nil)
                       (tuatara.defaults::stop-with-no-one-to-ask nil "ended")))))
        (values asked log given)))))

(define-test (lsp an-editor-with-no-one-to-ask-has-a-time-to-end-by)
  ;; asked by the system or its terminal gone, it is given the time it may take before it waits for anything; not so
  ;; when a person answered. The times of its parts fit in it, and all of it in what the system gives
  (dolist (closed '(nil t))
    (is equal (list tuatara.defaults::*leaving-seconds*) (nth-value 2 (stopped-with-no-one-to-ask :closed closed))
        "~a" closed))
  (is equal '() (nth-value 2 (stopped-with-no-one-to-ask :closed t :answered t)))
  (true (<= tuatara.defaults::*leaving-seconds* 40))
  (true (<= (+ tuatara.defaults::*unheard-seconds* tuatara.defaults::*no-one-to-ask-save-seconds*
               tuatara.lsp::*answered-server-end-seconds* 5)
            (* 7/8 tuatara.defaults::*leaving-seconds*))))

(define-test (lsp a-waiting-save-is-made-as-it-stands-with-no-one-to-ask)
  ;; ended from outside while the server is still at work: the text is written as it is, after the copies of the
  ;; changes, nothing asked; a file changed on disk meanwhile is left alone, and its changes are in the copy
  (loop for (changed closed) in '((nil nil) (t nil) (nil t) (t t))
        do (call-with-a-save-awaiting-its-server
            (lambda (buffer path answered)
              (declare (ignore answered))
              (when changed (put-file path "written by another program"))
              (let ((tuatara-user:*auto-save* t))
                (multiple-value-bind (asked log) (stopped-with-no-one-to-ask :closed closed)
                  (is equal '() asked)
                  (unless closed (true (search "1 buffer with changes auto-saved" log) "~a" log))
                  (false (search "lost" log) "~a" log)))
              (is string= (if changed "written by another program" (format nil "x  = 1~%"))
                  (alexandria:read-file-into-string path))
              (is eq changed (and (tuatara.buffer:buffer-modified-p buffer) t)))))
  ;; leaving was answered: what was not saved stays so
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (declare (ignore answered))
     (stopped-with-no-one-to-ask :closed t :answered t)
     (is string= "" (alexandria:read-file-into-string path))
     (true (tuatara.buffer:buffer-modified-p buffer))))
  ;; the copies come first
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (declare (ignore buffer answered))
     (let ((then nil))
       (with-functions-replaced ((tuatara.defaults::auto-save-every-change
                                  (lambda (&rest arguments)
                                    (declare (ignore arguments))
                                    (setf then (alexandria:read-file-into-string path))
                                    (values 0 '()))))
         (stopped-with-no-one-to-ask))
       (is equal "" then)
       (is equal "x  = 1" (text-on-disk path))))))

(define-test (lsp changes-are-settled-before-the-servers-end)
  ;; the exit function that makes the waiting saves is called before those that stop what a save needs
  (let ((tuatara.command:*exit-functions* (list 'tuatara.lsp::lsp-stop-all 'tuatara.defaults::close-remote-links
                                                'tuatara.defaults::changes-at-exit)))
    (tuatara.defaults::install-ending)
    (is equal '(tuatara.defaults::changes-at-exit tuatara.lsp::lsp-stop-all tuatara.defaults::close-remote-links)
        tuatara.command:*exit-functions*))
  (with-editor-session (editor)
    (is eq 'tuatara.defaults::changes-at-exit (first tuatara.command:*exit-functions*))))

(define-test (lsp every-waiting-save-is-made-with-no-one-to-ask)
  ;; the second file of a save under another name, and the first of a buffer that had none, which no copy keeps; also
  ;; when a save has ended and is not taken in yet as the next is looked for
  (dolist (new '(nil t))
    (call-with-a-save-awaiting-its-server
     (lambda (buffer path answered)
       (declare (ignore answered))
       (let ((second (native-in (directory-namestring path) "two.py")) (tuatara-user:*auto-save* nil))
         (when new
           (tuatara.lsp::forget-waiting-saves)
           (setf (tuatara.buffer:buffer-file buffer) nil))
         (true (tuatara.defaults::save-buffer-with-care buffer :path second))
         (false (tuatara.io:path-stamp second))
         (with-functions-replaced ((tuatara.defaults::running-jobs (constantly '())))
           (multiple-value-bind (asked log) (stopped-with-no-one-to-ask)
             (is equal '() asked)
             (false (search "lost" log) "~a" log)))
         (is equal "x  = 1" (text-on-disk second))
         (is equal (if new "" "x  = 1") (text-on-disk path))
         (false (tuatara.buffer:buffer-modified-p buffer)))))))

(define-test (lsp servers-that-do-not-read-end-with-the-editor)
  ;; servers that take no notice of being asked to end are gone as the editor is, all in the time of one
  (let* ((mark (format nil "36.~d" (+ 100000 (random 900000))))
         (servers (loop for name in '("one" "two" "three")
                        for server = (tuatara.lsp::make-lsp-server name (list name) "/" nil nil nil)
                        do (setf (tuatara.lsp::lsp-server-process server)
                                 (tuatara.io:start-program
                                  (list (tuatara.io:find-program "sh") "-c"
                                        (format nil "trap '' TERM; while :; do sleep ~a; done" mark))))
                        collect server))
         (tuatara.lsp::*lsp-servers* servers)
         (start (get-internal-real-time)))
    (sleep 0.3)
    (tuatara.lsp::lsp-stop-all)
    (true (< (tuatara.runtime:seconds-since start) 2))
    (true (gone-within mark 1))
    (is equal '() tuatara.lsp::*lsp-servers*)))

(defun server-that-ends-after (seconds mark &key (answers t))
  "A language server started, a shell script that, with ANSWERS, answers being asked to
shut down, else passes over being told to end, and then takes SECONDS to end, writing
the file MARK, a whole path, last."
  (assert (uiop:string-prefix-p "/" mark))
  (let ((server (tuatara.lsp::make-lsp-server "slow" '("slow") "/" nil nil nil)))
    (setf (tuatara.lsp::lsp-server-process server)
          (tuatara.io:start-program
           (list (tuatara.io:find-program "sh") "-c"
                 ;; each message is its length, an empty line and the text, with no newline after it
                 (format nil "~:[trap '' TERM; ~;r='{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":null}'; read l; ~
                              printf 'Content-Length: %d\\r\\n\\r\\n%s' ${#r} \"$r\"; ~]sleep ~a; echo kept > '~a'"
                         answers seconds mark))
           :input :stream :output :stream :error :stream :external-format :latin-1)
          (tuatara.lsp::lsp-server-status server) :ready)
    (tuatara.lsp::lsp-start-reading server)
    (tuatara.lsp::lsp-start-writing server)
    server))

(define-test (lsp a-server-that-answered-may-end-in-its-time)
  ;; one that answered being asked to shut down has two seconds to write what it keeps; one that did not has half of
  ;; one; a quick one is not waited for longer than it takes; and all are waited for together
  (with-test-directory (dir)
    (flet ((mark (name) (native-in dir name))
           (stopped (&rest servers)
             (let ((tuatara.lsp::*lsp-servers* servers) (start (get-internal-real-time)))
               (sleep 0.1)
               (tuatara.lsp::lsp-stop-all)
               (float (- (tuatara.runtime:seconds-since start) 0.1)))))
      (let ((taken (stopped (server-that-ends-after 1.2 (mark "first")) (server-that-ends-after 1.2 (mark "second")))))
        (true (< 1 taken 1.9) "~a s" taken)
        (true (and (probe-file (mark "first")) (probe-file (mark "second"))) "both wrote what they keep"))
      (let ((taken (stopped (server-that-ends-after 1.2 (mark "deaf") :answers nil))))
        (true (< taken 1) "~a s" taken)
        ;; the same one left alone does write
        (let ((left (server-that-ends-after 0.2 (mark "left") :answers nil)))
          (true (wait-until (lambda () (probe-file (mark "left"))) 5) "written when it has the time")
          (tuatara.io:done-with-program (tuatara.lsp::lsp-server-process left)))
        (sleep 1)
        (false (probe-file (mark "deaf")) "ended before it wrote"))
      (let ((taken (stopped (server-that-ends-after 60 (mark "never")))))
        (true (< 1.7 taken 2.6) "~a s" taken))
      (let ((taken (stopped (server-that-ends-after 0.05 (mark "quick")))))
        (true (< taken 0.4) "~a s" taken)
        (true (probe-file (mark "quick")))))))

(define-test (lsp why-a-waiting-save-is-not-made-is-said-once)
  ;; C-g at a question that comes once the server answered: its words name the file, once
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (put-file path "written by another program")
     (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (lambda (&rest arguments)
                                                                 (declare (ignore arguments))
                                                                 (error 'tuatara.runtime:quit))))
       (funcall answered (vector (text-edit-json 0 1 0 3 " "))))
     (is string= (format nil "~a is not saved" (tuatara.buffer:buffer-name buffer)) (last-message))
     (true (tuatara.buffer:buffer-modified-p buffer)))))

(define-test (lsp a-read-only-buffer-is-said-with-its-save)
  ;; the buffer became read-only while the server was at work: why nothing was put in is said beside the save's words
  (call-with-a-save-awaiting-its-server
   (lambda (buffer path answered)
     (setf (tuatara.buffer:buffer-read-only-p buffer) t)
     (funcall answered (vector (text-edit-json 0 1 0 3 " ")))
     (true (saves-ended buffer))
     (is equal "x  = 1" (text-on-disk path))
     (true (search "Wrote" (last-message)) "~a" (last-message))
     (true (search "became read-only meanwhile" (last-message)) "~a" (last-message)))))

(define-test (lsp a-file-changed-on-disk-is-asked-about-as-the-save-is)
  ;; the question comes when the save is asked for, not once the server has answered and something else is typed; one
  ;; more change on disk after the yes is asked about again
  (dolist (again '(nil t))
    (let ((asked '()))
      (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (lambda (prompt &rest options)
                                                                  (declare (ignore options))
                                                                  (push prompt asked)
                                                                  t)))
        (call-with-a-save-awaiting-its-server
         (lambda (buffer path answered)
           (is = 1 (length asked) "~a" asked)
           (true (search "with this buffer?" (first asked)))
           (when again (put-file path "written once more"))
           (funcall answered (vector (text-edit-json 0 1 0 3 " ")))
           (true (saves-ended buffer))
           (is = (if again 2 1) (length asked) "~a" asked)
           (is string= "x = 1" (text-on-disk path))
           ;; the yes was for that save alone
           (is equal '() (tuatara.buffer:buffer-local buffer 'tuatara.defaults::save-answers))
           (put-file path "and once more")
           (tuatara.buffer:buffer-insert buffer 0 "z")
           (tuatara.lsp::note-formatted buffer)
           (true (tuatara.defaults::save-buffer-with-care buffer))
           (true (saves-ended buffer))
           (is = (if again 3 2) (length asked) "~a" asked))
         :between (lambda (path) (put-file path "written by another program")))))))

(defun call-with-stand-in-file (name text steps function)
  "Call FUNCTION with the frontend, the editor and the log of a session that
opens a file NAME holding TEXT under the stand-in language server, waits until
the server has been told of it, and takes STEPS (AUTO-SAVE-SESSION), which is
a function of the log."
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames name dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05))
      (alexandria:write-string-into-file text file)
      (unwind-protect
           (multiple-value-bind (f editor)
               (auto-save-session (list* (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                         (list :until (lambda () (find "textDocument/didOpen" (told log)
                                                                       :test #'string=)))
                                         (list :wait 0.2)
                                         (funcall steps log))
                                  :width 120)
             (funcall function f editor log))
        (tuatara.lsp::lsp-stop-all)))))

(define-test (lsp format-region-changes-the-selection-alone)
  ;; the server is asked to lay out the lines selected, the selection made forward or backwards, and only they
  ;; change; the change is one to undo
  (let ((text (format nil "中  =  '中  中'~%y  =  2~%z  =  3~%")))
    (loop for (select expected)
            in (list (list "C-n C-SPC C-e" (format nil "中  =  '中  中'~%y = 2~%z  =  3~%"))
                     (list "C-n C-e C-SPC C-a" (format nil "中  =  '中  中'~%y = 2~%z  =  3~%"))
                     (list "C-SPC C-e" (format nil "中 = '中 中'~%y  =  2~%z  =  3~%"))
                     (list "C-n C-n C-SPC M->" (format nil "中  =  '中  中'~%y  =  2~%z = 3~%")))
          do (let ((got nil) (undone nil))
               (call-with-stand-in-file
                "r.py" text
                (lambda (log)
                  (declare (ignore log))
                  (list (format nil "~a M-x f o r m a t - r e g i o n RET" select)
                        (list :until (lambda ()
                                       (string/= text (tuatara.buffer:buffer-string
                                                       (tuatara.buffer:find-buffer "r.py")))))
                        (list :until (lambda () (setf got (tuatara.buffer:buffer-string
                                                           (tuatara.buffer:find-buffer "r.py")))))
                        "C-x u"
                        (list :until (lambda () (setf undone (tuatara.buffer:buffer-string
                                                              (tuatara.buffer:find-buffer "r.py")))))))
                (lambda (f editor log)
                  (declare (ignore f editor))
                  (is = 1 (count "textDocument/rangeFormatting" (told log) :test #'string=) "~a" select)
                  (false (find "textDocument/formatting" (told log) :test #'string=))))
               (is string= expected got "~a" select)
               (is string= text undone "~a" select))))
  ;; with no selection nothing is asked, and with no server the lines selected are indented
  (call-with-stand-in-file
   "n.py" (format nil "y  =  2~%")
   (lambda (log)
     (declare (ignore log))
     (list "M-x f o r m a t - r e g i o n RET" (list :wait 0.2)))
   (lambda (f editor log)
     (declare (ignore editor))
     (true (tuatara.frontend.fake:fake-frame-showing f "No selection: format-region was not run"))
     (false (find "textDocument/rangeFormatting" (told log) :test #'string=))))
  (let ((tuatara-user:*language-servers* '())
        (tuatara.defaults::*modal-editing* nil))
    (multiple-value-bind (f editor)
        (session-in 'tuatara.defaults::lisp-mode (format nil "(a~%b~%c)~%") "C-SPC C-n C-n M-x f o r m a t - r e g i o n RET")
      (declare (ignore f))
      (is string= (format nil "(a~% b~%c)~%") (session-text editor)))))

(define-test (lsp what-is-turned-off-is-cleared-and-not-asked-again)
  ;; inlay hints, code lenses and the server's colours turned off are gone at once, and the text typed
  ;; afterwards is not asked about
  (loop for (name setting command on method shown)
          in (list (list "inlay hints" 'tuatara-user:*lsp-inlay-hints* "lsp-inlay-hints-mode" t
                         "textDocument/inlayHint"
                         (lambda (b) (buffer-hints b)))
                   (list "code lenses" 'tuatara-user:*lsp-code-lenses* "lsp-code-lenses-mode" nil
                         "textDocument/codeLens"
                         (lambda (b) (tuatara.buffer:buffer-local b 'tuatara.lsp::lsp-lenses)))
                   (list "colours" 'tuatara-user:*lsp-semantic-tokens* "lsp-semantic-tokens-mode" nil
                         "textDocument/semanticTokens/full"
                         (lambda (b) (tuatara.buffer:buffer-local b 'tuatara.lsp::lsp-tokens))))
        do (let ((keys (format nil "M-x ~a RET" (key-string command)))
                 (asked nil) (after nil) (changes nil) (cleared :not))
             (progv (list setting) (list on)
               (flet ((buffer () (tuatara.buffer:find-buffer "o.py")))
                 (call-with-stand-in-file
                  "o.py" (format nil "def f():~%    pass~%x = 1~%")
                  (lambda (log)
                    (append
                     (unless on (list keys))
                     (list (list :until (lambda () (funcall shown (buffer))))
                           (list :wait 0.3)
                           keys
                           (list :until (lambda ()
                                          (setf cleared (funcall shown (buffer))
                                                asked (count method (told log) :test #'string=)
                                                changes (count "textDocument/didChange" (told log)
                                                               :test #'string=))
                                          t))
                           "M-> z SPC = SPC 2"
                           (list :until (lambda ()
                                          (< changes (count "textDocument/didChange" (told log) :test #'string=))))
                           (list :wait 0.3))))
                  (lambda (f editor log)
                    (declare (ignore f editor))
                    (setf after (count method (told log) :test #'string=))))))
             (false cleared "~a still shown" name)
             (true (and asked (plusp asked)) "~a never asked for" name)
             (is eql asked after "~a asked for again" name))))

(define-test (lsp shutdown-ends-the-servers-of-the-buffer)
  ;; the server is told to end, the buffer is open in none, and lsp-shutdown says so then
  (let ((left :not) (said '()))
    (flet ((note () (push (tuatara.command:editor-message tuatara.command::*editor*) said)))
      (call-with-stand-in-file
       "s.py" (format nil "x = 1~%")
       (lambda (log)
         (list "M-x l s p - s h u t d o w n RET"
               (list :until (lambda () (find "exit" (told log) :test #'string=)))
               (list :until (lambda ()
                              (setf left (tuatara.lsp::buffer-servers (tuatara.buffer:find-buffer "s.py")))
                              (note)
                              t))
               "M-x l s p - s h u t d o w n RET"
               (list :until (lambda () (note) t))))
       (lambda (f editor log)
         (declare (ignore f editor))
         (is = 1 (count "shutdown" (told log) :test #'string=)))))
    (false left)
    (is equal (list "s.py is open in no language server" "Ended python3") said)))
