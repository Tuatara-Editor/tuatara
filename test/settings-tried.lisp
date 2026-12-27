;;;; test/settings-tried.lisp --- Settings set away from their standard, and what a person then sees.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

;;; Org

(defun org-note-after (keys text)
  "The text of a new Org note holding TEXT once KEYS are typed in it, the note's
directory removed again. The keys are Emacs's: the modal layer is off."
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (put-file file text)
      (session-text (nth-value 1 (run-keys keys :file file :width 100 :height 16))))))

(define-test (org clock-lines-outside-a-drawer)
  ;; *org-clock-into-drawer* nil: the clock's line stands right under the headline, after its planning line, and
  ;; is closed where it stands
  (let ((tuatara-user:*org-clock-into-drawer* nil)
        (tuatara.defaults::*org-clock* nil)
        (tuatara.defaults::*org-now* (encode-universal-time 0 40 14 26 10 2026)))
    (let ((text (org-note-after "C-c C-x I C-c C-x O"
                                (format nil "* Task~%SCHEDULED: <2026-10-27 Tue>~%Body~%"))))
      (is string= (format nil "* Task~%SCHEDULED: <2026-10-27 Tue>~%~
                               CLOCK: [2026-10-26 Mon 14:40]--[2026-10-26 Mon 14:40] =>  0:00~%Body~%")
          text))))

(define-test (org refile-into-the-targets-chosen)
  ;; *org-refile-targets*: the files named, headings as deep as said, and the note itself only when :this-file
  (with-test-directory (dir)
    (let ((note (namestring (merge-pathnames "note.org" dir)))
          (shelf (namestring (merge-pathnames "my shelf.org" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (put-file note (format nil "* Cup~%* Here~%"))
      (put-file shelf (format nil "* Top~%** Deeper~%"))
      (flet ((offered ()
               (mapcar #'tuatara.command:candidate-string
                       (tuatara.defaults::org-refile-candidates (tuatara.io:visit-file note)))))
        (let ((tuatara-user:*org-refile-targets* (list (cons shelf 1))))
          (is equal '("my shelf.org/Top") (offered)))
        (let ((tuatara-user:*org-refile-targets* (list (cons shelf 2) (cons :this-file 1))))
          (is equal '("my shelf.org/Top" "my shelf.org/Top/Deeper" "note.org/Cup" "note.org/Here") (offered)))
        ;; a file named that is not there offers nothing, and stops nothing
        (let ((tuatara-user:*org-refile-targets* (list (cons (concatenate 'string note ".none") 1)
                                                       (cons shelf 1))))
          (is equal '("my shelf.org/Top") (offered))))
      (let ((tuatara-user:*org-refile-targets* (list (cons shelf 1))))
        (run-keys "C-c C-w T o p RET" :file note :width 100 :height 16))
      (is string= (format nil "* Here~%") (file-text note))
      (is string= (format nil "* Top~%** Deeper~%** Cup~%") (file-text shelf)))))

(defun agenda-shown (keys &rest notes)
  "The text of the agenda KEYS show, its one file holding the lines NOTES, on
Wednesday 14 October 2026."
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "plans.org" dir)))
          (tuatara.defaults::*modal-editing* nil)
          (tuatara.defaults::*org-now* (encode-universal-time 0 0 12 14 10 2026)))
      (put-file file (format nil "~{~a~%~}" notes))
      (let ((tuatara-user:*org-agenda-files* (list file)))
        (session-text (nth-value 1 (run-keys keys :width 100 :height 40)))))))

(define-test (org deadline-warned-as-many-days-ahead-as-set)
  ;; *org-deadline-warning-days*: on today, a deadline that near and no farther; the entry's own -Nd wins
  (flet ((listed (days)
           (let* ((tuatara-user:*org-deadline-warning-days* days)
                  (tuatara-user:*org-agenda-span* :day)
                  (text (agenda-shown "C-x a a a"
                                      "* TODO Today" "DEADLINE: <2026-10-14 Wed>"
                                      "* TODO Three" "DEADLINE: <2026-10-17 Sat>"
                                      "* TODO Four" "DEADLINE: <2026-10-18 Sun>"
                                      "* TODO Own" "DEADLINE: <2026-10-30 Fri -20d>")))
             (remove-if-not (lambda (word) (search word text)) '("Today" "Three" "Four" "Own")))))
    (is equal '("Today" "Own") (listed 0))
    (is equal '("Today" "Three" "Own") (listed 3))
    (is equal '("Today" "Three" "Four" "Own") (listed 4))))

(define-test (org agenda-of-the-span-and-weekday-set)
  ;; *org-agenda-span* and *org-agenda-start-on-weekday*: which days C-x a a a shows
  (flet ((shown (span start)
           (let ((tuatara-user:*org-agenda-span* span)
                 (tuatara-user:*org-agenda-start-on-weekday* start))
             (let ((text (apply #'agenda-shown "C-x a a a"
                                (loop for day in '(10 11 12 13 14 15 16 18 19)
                                      collect (format nil "* Day~d <2026-10-~d>" day day)))))
               (loop for day in '(10 11 12 13 14 15 16 18 19)
                     when (search (format nil "Day~d" day) text) collect day)))))
    ;; the week of Monday 12, of Sunday 11 (7 or 0), of Saturday 10, or from today
    (is equal '(12 13 14 15 16 18) (shown :week 1))
    (is equal '(11 12 13 14 15 16) (shown :week 7))
    (is equal '(11 12 13 14 15 16) (shown :week 0))
    (is equal '(10 11 12 13 14 15 16) (shown :week 6))
    (is equal '(14 15 16 18 19) (shown :week nil))
    ;; one day, or a number of days from today
    (is equal '(14) (shown :day 1))
    (is equal '(14 15) (shown 2 1))))

(define-test (org agenda-views-of-your-own)
  ;; *org-agenda-custom-commands*: each key shows the entries of its type and match under its header
  (let ((tuatara-user:*org-agenda-custom-commands*
          '(("w" "Work left" :tags-todo "work" :header "Still at work")
            ("x" "All work" :tags "work")
            ("z" "Waiting" :todo "WAIT"))))
    (flet ((shown (key)
             (let ((text (agenda-shown (format nil "C-x a a ~a" key)
                                       "#+TODO: TODO WAIT | DONE"
                                       "* TODO Open :work:" "* DONE Shut :work:" "* TODO Home :home:"
                                       "* WAIT Parcel")))
               (values (remove-if-not (lambda (word) (search word text)) '("Open" "Shut" "Home" "Parcel")) text))))
      (multiple-value-bind (words text) (shown "w")
        (is equal '("Open") words)
        (true (search "Still at work" text) "~a" text))
      (multiple-value-bind (words text) (shown "x")
        (is equal '("Open" "Shut") words)
        ;; no :header: the description heads the list
        (true (search "All work" text) "~a" text))
      (is equal '("Parcel") (shown "z")))))

;;; Language servers

(defun server-session (keys &key (text (format nil "def add(a, b):~%    return a~%~%total = add(1, 2)~%bad = 0~%"))
                              watching)
  "A session on a Python file holding TEXT in a project of its own, the tests'
stand-in language server serving it, once the server has found its faults:
the KEYS of the list typed in turn (AUTO-SAVE-SESSION's steps), each string
followed by a rest longer than the server waits. WATCHING, a function of the
project's directory, is added as a last step. The frontend, what the server
was told, and the buffer's diagnostics, as three values."
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames ".git/" dir))
    (let* ((log (merge-pathnames "told.log" dir))
           (file (namestring (merge-pathnames "a.py" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*language-servers* (stand-in-server-setting log))
           (tuatara-user:*language-formatters* '((python)))
           (tuatara-user:*untrusted-directories* '())
           (tuatara-user:*typing-pause* 0.05)
           (tuatara-user:*lsp-idle-delay* 0.05)
           (found '()))
      (put-file file text)
      (unwind-protect
           (values (auto-save-session
                    (append (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                  (list :until (lambda ()
                                                 (let ((buffer (tuatara.buffer:find-buffer "a.py")))
                                                   (and buffer (tuatara.lsp::buffer-diagnostics buffer)
                                                        (setf found (tuatara.lsp::buffer-diagnostics buffer)))))))
                            (loop for step in keys
                                  append (if (stringp step) (list step (list :wait 0.4)) (list step)))
                            (and watching (funcall watching dir)))
                    :width 150 :height 30)
                   (told log)
                   found)
        (tuatara.lsp::lsp-stop-all)
        (let ((buffer (tuatara.buffer:find-buffer "a.py"))) (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (lsp switched-off-asks-and-draws-nothing)
  ;; each off switch nil: the server is not asked, and nothing of it is drawn; what it found is still kept
  (let ((keys (list "M-< C-n C-n C-n C-f C-f C-f C-f C-f C-f C-f C-f C-f"
                    "C-f C-f C-f C-f"
                    "M-< C-n C-f C-f C-f C-f"
                    "M-x b u f f e r - o u t l i n e RET" "C-g"
                    "M-> C-p C-a"))
        (asked '("textDocument/hover" "textDocument/signatureHelp" "textDocument/documentHighlight"
                 "textDocument/inlayHint" "textDocument/documentSymbol")))
    ;; as standard, all asked and drawn: what the switches are tried against
    (multiple-value-bind (f told) (server-session keys)
      (is equal asked (remove-if-not (lambda (method) (member method told :test #'string=)) asked))
      (true (tuatara.frontend.fake:fake-frame-showing f "total: int"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Error (stand-in)")))
    (let ((tuatara-user:*lsp-hover-echo* nil)
          (tuatara-user:*lsp-signature-help* nil)
          (tuatara-user:*lsp-highlight-symbol* nil)
          (tuatara-user:*lsp-inlay-hints* nil)
          (tuatara-user:*lsp-outline* nil)
          (tuatara-user:*lsp-diagnostics-display* nil))
      (multiple-value-bind (f told found) (server-session keys)
        (is equal '() (remove-if-not (lambda (method) (member method told :test #'string=)) asked))
        (false (tuatara.frontend.fake:fake-frame-showing f "total: int"))
        (false (tuatara.frontend.fake:fake-frame-showing f "Error (stand-in)"))
        (false (tuatara.frontend.fake:fake-frame-showing f "bad found"))
        (true found)))
    ;; signature help alone off: what the thing is, still asked, the call's parameters not
    (let ((tuatara-user:*lsp-signature-help* nil))
      (multiple-value-bind (f told) (server-session (list "M-< C-n C-f C-f C-f C-f"))
        (declare (ignore f))
        (true (member "textDocument/hover" told :test #'string=))
        (false (member "textDocument/signatureHelp" told :test #'string=))))
    ;; said in the echo area, with no box
    (let ((tuatara-user:*lsp-diagnostics-display* :echo))
      (let ((f (server-session (list "M-> C-p C-a"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "bad found"))
        (false (tuatara.frontend.fake:fake-frame-showing f "Error (stand-in)"))))))

(define-test (lsp files-watched-as-set)
  ;; *lsp-watch-files* nil: a file made by another program is not told of; a directory in *lsp-watch-skipped*
  ;; is not watched, the one beside it is
  (flet ((told-of (&key (watch t) skipped (wait-for "watched kept.py 1"))
           ;; set, not bound: the threads that list the project's directories see only what is set
           (let ((old-watch tuatara-user:*lsp-watch-files*)
                 (old-skipped tuatara-user:*lsp-watch-skipped*))
             (setf tuatara-user:*lsp-watch-files* watch
                   tuatara-user:*lsp-watch-skipped* skipped)
             (unwind-protect
             (nth-value
              1 (server-session
                 '()
                 :watching
                 (lambda (dir)
                   (list (list :wait 0.4)
                         (list :until (lambda ()
                                        (dolist (name '("out/built.py" "kept.py"))
                                          (let ((path (merge-pathnames name dir)))
                                            (unless (probe-file path)
                                              (put-file (ensure-directories-exist path) "x = 1"))))
                                        t))
                         (if wait-for
                             (list :until (lambda ()
                                            (member wait-for (told (merge-pathnames "told.log" dir))
                                                    :test #'string=)))
                             (list :wait 1))
                         (list :wait 0.3)))))
               (setf tuatara-user:*lsp-watch-files* old-watch
                     tuatara-user:*lsp-watch-skipped* old-skipped))))
         (watched (told)
           (sort (remove-duplicates
                  (remove-if-not (lambda (line) (uiop:string-prefix-p "watched " line)) told) :test #'string=)
                 #'string<)))
    (is equal '("watched kept.py 1") (watched (told-of :skipped '("out"))))
    (is equal '() (watched (told-of :watch nil :wait-for nil)))))

;;; Windows, the terminal, the mark

(define-test (windows least-size-as-set)
  ;; *window-min-height* and *window-min-width*: a split leaving a window smaller is refused
  (flet ((windows (keys)
           (multiple-value-bind (f editor) (run-keys keys :width 60 :height 20)
             (values (length (tuatara.command:editor-windows editor)) f))))
    (let ((tuatara-user:*window-min-height* 10))
      (is = 1 (windows "C-x 2")))
    (let ((tuatara-user:*window-min-height* 9))
      (is = 2 (windows "C-x 2")))
    (let ((tuatara-user:*window-min-width* 31))
      (is = 1 (windows "C-x 3")))
    (let ((tuatara-user:*window-min-width* 29))
      (is = 2 (windows "C-x 3")))))

(define-test (windows split-as-the-thresholds-say)
  ;; a list shown in another window: below a window of *split-height-threshold* rows, else beside one of
  ;; *split-width-threshold* columns, else below a lone window all the same
  (flet ((boxes (height width)
           (let ((tuatara-user:*split-height-threshold* height)
                 (tuatara-user:*split-width-threshold* width))
             (mapcar (lambda (box) (subseq box 0 2))
                     (window-boxes (nth-value 1 (run-keys "C-h b" :width 100 :height 30)))))))
    (is equal '((0 0) (50 0)) (boxes 1000 40))
    (is equal '((0 0) (0 15)) (boxes 10 40))
    (is equal '((0 0) (0 15)) (boxes 1000 1000))))

(define-test (terminal paste-keys-as-set)
  ;; *terminal-paste-keys*: the key named pastes, and the standard one is the program's again
  (let ((tuatara-user:*terminal-paste-keys* '("C-y")))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (copied "pasted-text")
                                (list :until (buffer-holding "ready"))
                                "C-y" "RET" (list :until (buffer-holding "pasted-text")))
                          :program '("sh" "-c" "echo ready; stty -echo; cat -v"))
      (declare (ignore f))
      (true (search "pasted-text" (tuatara.buffer:buffer-string (session-buffer editor)))))))

(define-test (terminal side-width-as-set)
  ;; *terminal-width* sizes a terminal opened at the side
  (let ((tuatara-user:*terminal-width* 30))
    (multiple-value-bind (f editor)
        (terminal-session (list (typed-command "terminal-right") (list :until (buffer-holding "$")))
                          :width 120)
      (declare (ignore f))
      (is = 30 (tuatara.display:area-width (first (terminal-windows editor)))))))

(define-test (editing-regressions mark-ring-of-no-length)
  ;; *mark-ring-length* 0: only the mark itself is kept, C-u C-SPC going no farther back
  (flet ((point-after (length)
           (let ((tuatara-user:*mark-ring-length* length))
             (multiple-value-bind (f editor)
                 (run-keys "C-SPC C-f C-f C-SPC C-f C-f C-u C-SPC C-u C-SPC" :text "abcdefgh")
               (declare (ignore f))
               (session-point editor)))))
    (is = 0 (point-after 16))
    (is = 2 (point-after 0))))

;;; A list setting with an entry written wrong

(define-test (config wrong-entries-in-lists-do-not-stop-the-editor)
  ;; the lists whose entries are only described take any entry: what reads them says so, or passes it over, and
  ;; you go on typing and saving
  (loop for (setting value name keys said)
          in '((tuatara-user:*language-servers* ("pylsp") "a.py" "M-x l s p RET" "pylsp")
               (tuatara-user:*language-formatters* ("black") "a.py" "M-x f o r m a t - b u f f e r RET" "black")
               (tuatara-user:*lsp-languages* (42) "a.py" "M-x l s p RET" "*lsp-languages*")
               (tuatara-user:*format-on-save* (42) "a.py" "x" "42")
               (tuatara-user:*formatted-file-types* (:org) "a.org" "M-x r e n a m e - f o r m a t t e d RET" "ORG")
               (tuatara-user:*grammars-on* (42) "a.py" "" nil)
               (tuatara-user:*org-todo-keyword-faces* ("NEXT") "a.org" "C-c C-t" "NEXT")
               (tuatara-user:*org-refile-targets* (:agenda-files) "a.org" "C-c C-w" "AGENDA-FILES")
               (tuatara-user:*org-agenda-custom-commands* ("u") "a.org" "C-x a a" "\"u\"")
               (tuatara-user:*open-externally-programs* ("image") "a.png" "M-x o p e n - e x t e r n a l l y RET"
                "image"))
        do (with-test-directory (dir)
             (ensure-directories-exist (merge-pathnames ".git/" dir))
             (let ((file (namestring (merge-pathnames name dir)))
                   (old (symbol-value setting))
                   (from (if (tuatara.buffer:find-buffer "*Messages*") (length (messages-text)) 0))
                   (tuatara.defaults::*modal-editing* nil)
                   (tuatara-user:*untrusted-directories* '())
                   ;; never the desktop's own opener
                   (tuatara-user:*open-externally-program* "tuatara-no-such-opener"))
               (if (string= name "a.png")
                   (alexandria:write-byte-vector-into-file
                    (coerce #(137 80 78 71 13 10 26 10 0 0 0 13) '(vector (unsigned-byte 8))) file)
                   (put-file file (format nil "* TODO a~%")))
               (setf (symbol-value setting) value)
               (unwind-protect
                    (progn
                      (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                               keys (list :wait 0.1)
                                               "C-g M-> z z C-x C-s" (list :wait 0.1)))
                      (unless (string= name "a.png")
                        (true (search "zz" (file-text file)) "~a: ~s not saved" setting (file-text file)))
                      (let ((messages (messages-text)))
                        (when said
                          (true (search said messages :start2 (min from (length messages)))
                                "~a: nothing said of ~a in ~a" setting said
                                (subseq messages (min from (length messages)))))))
                 (setf (symbol-value setting) old)
                 (tuatara.lsp::lsp-stop-all))))))

;;; Limits set small: held, said in words, the file not read whole

(defun limit-outcomes (name values function)
  "What FUNCTION gives with the setting NAME at each of VALUES in turn, set back
afterwards: its value, or the words of the error it signals."
  (let ((old (symbol-value name)))
    (unwind-protect
         (loop for value in values
               do (setf (symbol-value name) value)
               collect (handler-case (funcall function)
                         (error (condition) (princ-to-string condition))))
      (setf (symbol-value name) old))))

(define-test (config note-template-file-limit-held-at-its-edge)
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "plain.txt" dir))))
      (put-file file "0123456789")
      (destructuring-bind (under at over)
          (limit-outcomes 'tuatara-user:*note-template-file-limit* '(9 10 11)
                          (lambda () (tuatara.defaults::read-file-text file)))
        (true (search "*note-template-file-limit*" under) "~a" under)
        (is equal "0123456789" at)
        (is equal "0123456789" over)))))

(define-test (files-and-lists differences-limit-held-at-its-edge)
  (with-test-directory (dir)
    (let ((old (namestring (merge-pathnames "old" dir)))
          (new (namestring (merge-pathnames "new" dir))))
      (put-file old (format nil "one~%"))
      (put-file new (format nil "two~%"))
      (if (not (eq :ready (tuatara.io:sandbox-status)))
          (skip "no sandbox here" (true nil))
          (let ((size (tuatara.text:rope-octet-length (tuatara.defaults::file-differences old new))))
            (destructuring-bind (under at over)
                (limit-outcomes 'tuatara-user:*differences-limit* (list (1- size) size (1+ size))
                                (lambda ()
                                  (tuatara.text:rope-octet-length (tuatara.defaults::file-differences old new))))
              (true (stringp under) "~a" under)
              (is equal size at)
              (is equal size over))
            ;; all of several together held to the same
            (destructuring-bind (under over)
                (limit-outcomes 'tuatara-user:*differences-limit* (list (1+ size) (* 3 size))
                                (lambda ()
                                  (tuatara.text:rope-octet-length
                                   (tuatara.defaults::differences-with-each old (list new new)))))
              (true (and (stringp under) (search "*differences-limit*" under)) "~a" under)
              (true (and (integerp over) (> over (* 2 size))) "~a" over)))))))

(define-test (files-and-lists archive-listing-limit-held-at-its-edge)
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "no sandbox here" (true nil))
      (with-test-directory (dir)
        (let ((archive (merge-pathnames "box.zip" dir))
              (said 0))
          (put-file (merge-pathnames "a.txt" dir) "words")
          (bsdtar-make archive "zip" "-C" (namestring dir) "a.txt")
          (let ((full (tuatara.defaults::archive-listing (namestring archive))))
            ;; the octets the listing program says, which the limit is of
            (sb-int:encapsulate 'tuatara.defaults::run-archive-program 'measured
                                (lambda (function &rest arguments)
                                  (let ((text (apply function arguments)))
                                    (setf said (max said (length (sb-ext:string-to-octets
                                                                  text :external-format :utf-8))))
                                    text)))
            (unwind-protect (tuatara.defaults::archive-listing (namestring archive))
              (sb-int:unencapsulate 'tuatara.defaults::run-archive-program 'measured))
            (destructuring-bind (under at over)
                (limit-outcomes 'tuatara-user:*archive-listing-limit* (list (1- said) said (1+ said))
                                (lambda () (tuatara.defaults::archive-listing (namestring archive))))
              (true (and (not (equal full under)) (not (search "a.txt" under))) "~a" under)
              (is equal full at)
              (is equal full over)))))))

(define-test (rimu preview-size-held-at-its-edge)
  ;; *rimu-preview-size*: a larger file shows its start, its name saying how much
  (with-test-directory (dir)
    (put-file (merge-pathnames "note.txt" dir) "0123456789")
    (flet ((previewed (limit)
             (let ((tuatara-user:*rimu-preview-size* limit)
                   (tuatara-user:*rimu-preview* t)
                   (tuatara-user:*rimu-preview-delay* 0)
                   (tuatara.defaults::*modal-editing* nil)
                   (shown nil))
               (rimu-forget)
               (auto-save-session
                (list (format nil "C-x d C-a C-k ~a C-j" (rimu-typed (namestring dir))) "C-n C-n"
                      (list :until (lambda ()
                                     (let ((buffer (find "note.txt (preview" tuatara.buffer:*buffers*
                                                         :key #'tuatara.buffer:buffer-name
                                                         :test #'uiop:string-prefix-p)))
                                       (and buffer
                                            (setf shown (list (tuatara.buffer:buffer-name buffer)
                                                              (tuatara.buffer:buffer-string buffer)))))))))
               shown)))
      (destructuring-bind (name text) (previewed 9)
        (true (search "first 9" name) "~a" name)
        (is string= "012345678" text))
      (dolist (limit '(10 11))
        (destructuring-bind (name text) (previewed limit)
          (false (search "first" name) "~a" name)
          (is string= "0123456789" text))))))

(defun org-nesting (node)
  "How many elements and objects deep the parse tree under NODE goes."
  (if (tuatara.defaults::org-node-p node)
      (1+ (reduce #'max (mapcar #'org-nesting (tuatara.defaults::org-node-children node)) :initial-value 0))
      0))

(define-test (org depth-limit-holds-the-parser)
  ;; *org-depth-limit*: the parse of lists nested deeper goes no farther down
  (let ((text (format nil "~{~a~%~}"
                      (loop for i from 0 below 8
                            collect (format nil "~a- level~d" (make-string (* 2 i) :initial-element #\Space) i)))))
    (flet ((depth (limit)
             (let ((tuatara-user:*org-depth-limit* limit))
               (org-nesting (tuatara.defaults::org-parse text)))))
      (let ((one (depth 1)) (five (depth 5)) (whole (depth 200)))
        (true (< one five whole) "~a ~a ~a" one five whole)
        (true (<= five 8) "~a" five)))))

(define-test (org formula-depth-limit-held-at-its-edge)
  (flet ((read-nested (n)
           (lambda ()
             (tuatara.defaults::org-formula-parse
              (format nil "~v@{(~}1~:*~v@{)~}" n nil))
             :read)))
    (let ((read (limit-outcomes 'tuatara-user:*org-formula-depth-limit* '(5)
                                (lambda ()
                                  (loop for n from 1 to 8 collect (handler-case (funcall (read-nested n))
                                                                    (error (e) (princ-to-string e))))))))
      (destructuring-bind (one two three four five six seven eight) (first read)
        (is equal '(:read :read :read :read) (list one two three four))
        (dolist (refused (list five six seven eight))
          (true (and (stringp refused) (search "nested too deeply" refused)) "~a" refused))))))

;;; Looks and habits

;; *soft-wrap-indicator* and *syntax-tree-indicator*: the text given, or nothing
(define-test (display wrap-and-tree-marks-as-set)
  (with-test-directory (dir)
    (let ((prose (namestring (merge-pathnames "a.txt" dir)))
          (code (namestring (merge-pathnames "a.py" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (put-file prose (format nil "~{~a ~}~%" (make-list 30 :initial-element "word")))
      (put-file code (format nil "a = 1~%"))
      (flet ((shown (file wrap tree)
               (let ((tuatara-user:*soft-wrap-indicator* wrap)
                     (tuatara-user:*syntax-tree-indicator* tree))
                 (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (if (eq file prose) "M-x s o f t - w r a p - m o d e RET" "")
                                          (list :wait 0.5))
                                    :width 80 :height 8))))
        (true (tuatara.frontend.fake:fake-frame-showing (shown prose "»" "T") "»"))
        (true (tuatara.frontend.fake:fake-frame-showing (shown code "»" "TREE") "TREE"))
        (let ((f (shown prose nil "T")))
          (false (tuatara.frontend.fake:fake-frame-showing f "»"))
          (false (tuatara.frontend.fake:fake-frame-showing f "↪")))
        (false (tuatara.frontend.fake:fake-frame-showing (shown code nil nil) "TREE"))))))

(define-test (mouse wheel-lines-as-set)
  ;; *wheel-scroll-lines*: how far a turn of the wheel scrolls
  (let ((tuatara-user:*wheel-scroll-lines* 7)
        (tuatara.defaults::*modal-editing* nil))
    (let ((f (run-events '((:wheel-down 3 2))
                         :text (format nil "~{row~d.~%~}" (loop for i from 1 to 30 collect i)) :height 8)))
      (is string= "row8." (string-trim " " (tuatara.frontend.fake:fake-screen-line f 0))))))

(define-test (snippets tab-off-puts-no-snippet-in)
  ;; *snippet-tab* nil: TAB after a snippet's key leaves the key as typed
  (with-snippets (("fundamental-mode" "pair" (format nil "# key: pr~%# --~%(pair)")))
    (let ((tuatara-user:*snippet-tab* nil))
      (let ((text (session-text (nth-value 1 (run-keys "p r TAB" :text "")))))
        (false (search "(pair)" text) "~s" text)
        (true (search "pr" text) "~s" text)))))

(define-test (rimu order-and-set-back-names-as-set)
  ;; *rimu-directories-first* nil: one order; *rimu-ignored-extensions*: the endings named set back
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "mid/" dir))
    (put-file (merge-pathnames "alpha.keep" dir) "a")
    (put-file (merge-pathnames "zulu.o" dir) "z")
    (flet ((listed (first ignored)
             (let ((tuatara-user:*rimu-directories-first* first)
                   (tuatara-user:*rimu-ignored-extensions* ignored))
               (multiple-value-bind (f editor) (rimu-session dir "")
                 (values (sort (copy-list '("alpha.keep" "mid" "zulu.o")) #'<
                               :key (lambda (name) (search name (session-text editor))))
                         (member :list-dim (alexandria:ensure-list (rimu-faces-on f "alpha.keep")))
                         (member :list-dim (alexandria:ensure-list (rimu-faces-on f "zulu.o"))))))))
      (multiple-value-bind (order alpha zulu) (listed t '(".o"))
        (is equal '("mid" "alpha.keep" "zulu.o") order)
        (false alpha)
        (true zulu))
      (multiple-value-bind (order alpha zulu) (listed nil '(".keep"))
        (is equal '("alpha.keep" "mid" "zulu.o") order)
        (true alpha)
        (false zulu)))))

(define-test (search-filters record-modes-as-set)
  ;; *line-record-modes*: a log's lines are hidden by a filter only while its mode is named
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "a.log" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (put-file file (format nil "keep one~%drop two~%keep three~%"))
      (flet ((dropped-shown (modes)
               (let ((tuatara-user:*line-record-modes* modes)
                     (buffer (tuatara.buffer:find-buffer "a.log")))
                 (when buffer (tuatara.buffer:kill-buffer buffer))
                 (let ((f (run-keys "C-x / s k e e p RET" :file file :width 60 :height 10)))
                   (not (null (search "drop two"
                                      (tuatara.frontend.fake::fake-screen-across-rows
                                       (tuatara.frontend.fake:fake-screen f)))))))))
        (false (dropped-shown '(tuatara.defaults::log-mode)))
        (true (dropped-shown '()))))))

(define-test (formatted keyword-order-as-set)
  ;; *formatted-file-sort-keywords* nil: the keywords of a name as given
  (let ((tuatara-user:*formatted-file-sort-keywords* nil))
    (is equal '("zoo" "ant") (tuatara.defaults::name-keywords '("zoo" "Ant" "zoo"))))
  (let ((tuatara-user:*formatted-file-sort-keywords* t))
    (is equal '("ant" "zoo") (tuatara.defaults::name-keywords '("zoo" "Ant" "zoo")))))

(define-test (calendar days-not-marked-until-asked)
  ;; *calendar-mark-days* nil: the calendar marks no day until calendar-mark-days
  (flet ((marking (marks keys)
           (let ((tuatara-user:*calendar-mark-days* marks))
             (calendar-keys keys)
             (not (null (tuatara.defaults::calendar-marking-p (tuatara.buffer:find-buffer "*Calendar*")))))))
    (true (marking t ""))
    (false (marking nil ""))
    (true (marking nil "M-x c a l e n d a r - m a r k - d a y s RET"))))

(define-test (org looks-as-set)
  ;; the face of a keyword of your own, the language a block's name means, the word on a task's dated line,
  ;; RET on a link, and the links of a table of contents
  (let ((tuatara-user:*org-todo-keyword-faces* '(("NEXT" . :org-wait))))
    (is eq :org-wait (tuatara.defaults::org-todo-keyword-face "NEXT" nil))
    (is eq :org-todo (tuatara.defaults::org-todo-keyword-face "WAIT" nil)))
  (let ((tuatara-user:*org-src-languages* '(("kitty" . "ini") ("lisp" . nil))))
    (is eq (tuatara.defaults::find-language 'ini) (tuatara.defaults::org-src-language "kitty"))
    (false (tuatara.defaults::org-src-language "lisp")))
  (flet ((task-line (word)
           (let ((tuatara-user:*org-agenda-task-kind-text* word)
                 (tuatara-user:*org-agenda-span* :day))
             (agenda-shown "C-x a a a" "* TODO Ring" "<2026-10-14 Wed>"))))
    (true (search "Chore:" (task-line "Chore:")))
    (false (search "Task:" (task-line "Chore:"))))
  (flet ((returned (follows)
           (let ((tuatara-user:*org-return-follows-link* follows))
             (org-note-after "C-f RET" (format nil "[[*There][go]]~%* There~%")))))
    (is string= (format nil "[[*There][go]]~%* There~%") (returned t))
    (false (string= (format nil "[[*There][go]]~%* There~%") (returned nil))))
  (flet ((contents (style)
           (let ((tuatara-user:*org-toc-style* style)
                 (text (format nil "* Contents :TOC:~%* A headline~%")))
             (nth-value 2 (tuatara.defaults::toc-change text)))))
    (true (search "[[#a-headline][A headline]]" (contents "gh")) "~a" (contents "gh"))
    (false (search "#a-headline" (contents "org")) "~a" (contents "org"))))

(define-test (git recent-commits-and-message-column-as-set)
  ;; *git-recent-commits*: that many in the status, none with 0; *git-commit-fill-column*: a message filled to it
  (flet ((listed (count)
           (with-test-directory (dir)
             (scratch-repository dir)
             (git-output dir "commit" "-q" "--allow-empty" "-m" "Second")
             ;; set, not bound: git is read on a job's thread
             (let ((old tuatara-user:*git-recent-commits*))
               (setf tuatara-user:*git-recent-commits* count)
               (unwind-protect
                    (let ((f (git-session dir "a.txt" (list (list :wait 0.2)))))
                      (list (and (tuatara.frontend.fake:fake-frame-showing f "Second") t)
                            (and (tuatara.frontend.fake:fake-frame-showing f "First") t)))
                 (setf tuatara-user:*git-recent-commits* old))))))
    (is equal '(t t) (listed 10))
    ;; the head's own subject stays in the head's line
    (is equal '(t nil) (listed 1))
    (is equal '(nil nil) (listed 0)))
  (with-test-directory (dir)
    (let ((file (namestring (ensure-directories-exist (merge-pathnames ".git/COMMIT_EDITMSG" dir))))
          (tuatara.defaults::*modal-editing* nil))
      (put-file file (format nil "Subject~%~%one two three four five six~%"))
      (let ((tuatara-user:*git-commit-fill-column* 10))
        (is string= (format nil "Subject~%~%one two~%three four~%five six~%")
            (session-text (nth-value 1 (run-keys (format nil "C-x C-f C-a C-k ~a RET C-n C-n M-q RET" (rimu-typed file))
                                                 :width 80 :height 10))))))))

;;; A list setting with an entry of the wrong shape, given by an init file

(defparameter *entries-tried*
  `((tuatara-user:*language-servers* ((python "basedpyright") (markdown) ("rust" ("my-server" "--stdio")) (go nil) nil)
                                     ("pylsp" (python . "pylsp") (python 42)))
    (tuatara-user:*language-formatters* ((python "ruff" "format" "-") (markdown) (go nil)
                                         (rust "rustfmt" "--edition" tuatara.lsp::cargo-edition))
                                        ("black" (python 42)))
    (tuatara-user:*lsp-languages* (go rust c cpp python latex lua bash "nix") (42))
    (tuatara-user:*lsp-languages* (:not markdown latex) (42))
    (tuatara-user:*format-on-save* (rust "python") (42))
    (tuatara-user:*grammars-on* (:common nix "awk") (42 ("yaml")))
    (tuatara-user:*org-todo-keyword-faces* (("NEXT" . :org-wait) ("WAIT" :org-wait :bold) ("LATER") (soon . :org-wait) nil)
                                           ("NEXT" ("HELD" . "bold")))
    (tuatara-user:*org-agenda-custom-commands* (("w" "Work" :tags-todo "work" :header "Work") (#\d "Done" :todo "DONE")
                                                ("n" "Next" :todo nil))
                                               ("u" nil ("x" "X" :agenda "a") ("y" "Y" :tags)
                                                ("z" "Z" :tags "a" :face :bold)))
    (tuatara-user:*formatted-file-types* ((:rst ".rst" :text "") (:note ".note" :text "title: {title}"))
                                         (:org (:x ".x" :rst "") (:y ".y" :org)))
    (tuatara-user:*org-refile-targets* ((:agenda-files . 3) (:this-file . 3) ("~/notes/projects.org" . 2))
                                       (:agenda-files (:this-file) (:everywhere . 2)))
    (tuatara-user:*open-externally-programs* (("application/pdf" . "zathura") ("video/*" "mpv" "--fs") nil)
                                             ("image" ("image/png") ("text/plain" 42)))
    (tuatara-user:*lsp-semantic-faces* (("macro" . :comment) ("parameter" . :variable.other) ("mine") nil)
                                       ("type" (type . :type) ("class" . "type")))
    (tuatara-user:*package-sources* (("mine" . "~/Projects/my-packages/") nil) ("mine" ("theirs" "/two/words/"))))
  "Each list setting whose entries are only described, with entries that work and
entries of the wrong shape, as (SETTING GOOD BAD).")

(define-test (config wrong-entries-given-are-left-out-and-the-others-kept)
  ;; as after a form of the init file: the good entries stay, the wrong ones go, and one message names the
  ;; setting and each of them once
  (loop for (setting good bad) in *entries-tried*
        do (let ((old (symbol-value setting)))
             (unwind-protect
                  (let ((snapshot (tuatara.runtime:settings-snapshot))
                        (mixed (append good bad)))
                    (false (tuatara.runtime:setting-value-fault setting good) "~a refuses ~s" setting good)
                    (false (tuatara.runtime:setting-value-fault setting (tuatara.runtime:setting-standard-value setting))
                           "~a refuses its standard value" setting)
                    (setf (symbol-value setting) mixed)
                    (true (tuatara.runtime:setting-value-fault setting) "~a: self-check says nothing" setting)
                    (let ((said (tuatara.runtime:put-back-misfit-settings snapshot))
                          (name (string-downcase (symbol-name setting))))
                      (is equal good (symbol-value setting) "~a" setting)
                      (is = 1 (length said) "~a: ~s" setting said)
                      (true (search name (first said)) "~a: ~s" setting said)
                      (dolist (entry (subseq bad 0 (min 5 (length bad))))
                        (true (search (tuatara.runtime::shown-value entry) (first said)) "~a: ~s not in ~s"
                              setting entry said)))
                    ;; said once: nothing more at the next look
                    (is equal '() (tuatara.runtime:put-back-misfit-settings (tuatara.runtime:settings-snapshot)))
                    ;; the editor's own way of setting refuses the whole of it
                    (fail (tuatara.runtime:set-setting setting mixed) 'tuatara.runtime:refusal))
               (setf (symbol-value setting) old))))
  ;; a time grid is one value, not a list of entries: a wrong one is not taken at all
  (let ((old tuatara-user:*org-agenda-time-grid*))
    (unwind-protect
         (progn
           (dolist (good (list nil old '((:today) (900)) '((:daily))))
             (false (tuatara.runtime:setting-value-fault 'tuatara-user:*org-agenda-time-grid* good) "~s" good))
           (dolist (bad '((:today) ((:today) ("900")) ((:today) (900) "" 4) ((:today) (900) "" "" "")))
             (let ((snapshot (tuatara.runtime:settings-snapshot)))
               (setf tuatara-user:*org-agenda-time-grid* bad)
               (true (tuatara.runtime:put-back-misfit-settings snapshot) "~s" bad)
               (is equal old tuatara-user:*org-agenda-time-grid* "~s" bad))))
      (setf tuatara-user:*org-agenda-time-grid* old)))
  ;; one given before a package defines its setting
  (let ((name (intern (format nil "*KIWI-FRUIT-~36r*" (random (expt 36 8))) :tuatara-user)))
    (setf (symbol-value name) '(1 "two" 3))
    (unwind-protect
         (progn
           (eval `(tuatara.runtime:define-setting ,name '() "The kiwis." :values (list-of (such "a number" numberp))))
           (is equal '(1 3) (symbol-value name)))
      (let ((settings tuatara.runtime::*settings*))
        (when (and (plusp (length settings)) (eq name (aref settings (1- (length settings)))))
          (vector-pop settings))
        (makunbound name)
        (unintern name :tuatara-user)))))

(define-test (config init-file-list-entries-of-wrong-shape-said-once)
  (with-init-home (home init)
    (let ((servers tuatara-user:*language-servers*) (faces tuatara-user:*org-todo-keyword-faces*)
          (views tuatara-user:*org-agenda-custom-commands*))
      (unwind-protect
           (let ((text (init-report-after home init
                                          (format nil "(setf *language-servers* '((python \"basedpyright\") \"pylsp\"))~%~
                                                       (push \"NEXT\" *org-todo-keyword-faces*)~%~
                                                       (push \"u\" *org-agenda-custom-commands*)"))))
             (flet ((times (part)
                      (loop for at = (search part text) then (search part text :start2 (1+ at))
                            while at count at)))
               (dolist (name '("*language-servers*" "*org-todo-keyword-faces*" "*org-agenda-custom-commands*"))
                 (is = 1 (times (format nil "~a: the entry" name)) "~a: ~a" name text))
               (dolist (part '("\"pylsp\"" "\"NEXT\"" "\"u\""))
                 (true (plusp (times part)) "~a: ~a" part text)))
             (is equal '((tuatara-user::python "basedpyright")) tuatara-user:*language-servers*)
             (is equal faces tuatara-user:*org-todo-keyword-faces*)
             (is equal views tuatara-user:*org-agenda-custom-commands*))
        (setf tuatara-user:*language-servers* servers
              tuatara-user:*org-todo-keyword-faces* faces
              tuatara-user:*org-agenda-custom-commands* views)))))

(define-test (config init-file-report-counts-every-failure)
  ;; more failures than are kept: the rest is counted, and no more is claimed to hold
  (with-init-home (home init)
    (let ((most tuatara.defaults::*init-file-failures-most*))
      (unwind-protect
           (flet ((shown (forms)
                    (init-report-after home init forms)))
             (setf tuatara.defaults::*init-file-failures-most* 3)
             (let ((text (shown (format nil "~{~a~%~}" (make-list 5 :initial-element "(car 1)")))))
               (report-says (text) "lines 1, 2, 3 failed, and there were 2 more failures after those"
                            "2 more failures are not listed here" "which has every one")
               (false (search "The rest of it holds" text) "~a" text))
             ;; where the reading stopped is kept however many came before
             (let ((text (shown (format nil "~{~a~%~}(list 1" (make-list 4 :initial-element "(car 1)")))))
               (report-says (text) "was read only to line 5" "1 more failure after those"
                            "1 more failure is not listed here" "is never closed"))
             (let ((text (shown "(car 1)")))
               (report-says (text) "The rest of it holds")
               (false (search "more failure" text) "~a" text)))
        (setf tuatara.defaults::*init-file-failures-most* most)))))

(define-test (config attachment-save-says-where-it-offers)
  ;; its help names the setting that decides, not the place of before
  (let ((help (documentation 'tuatara.defaults::pdf-view-attachment-save 'function)))
    (true (search "*COPY-OUT-DIRECTORY*" help) "~a" help)
    (false (search "download directory" help) "~a" help)))
