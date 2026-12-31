;;;; test/keys.lisp --- Keys named in text: \[command] and the rest.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test keys-in-text
  :description "Help, documentation and messages name a command's keys as \\[COMMAND]: shown as the
keys bound at the time, a rebinding included, in :help-key-binding; \\<KEYMAP> names the keymap to
look in, \\{KEYMAP} gives its summary, \\`KEYS' a key sequence as it is, \\= quotes what follows;
every docstring names real commands and keymaps.")

(define-test (keys-in-text substituted)
  (with-editor-session (editor)
    (flet ((keys (text &rest options) (apply #'tuatara.command:substitute-command-keys text options)))
      (is string= "visit with C-x C-f" (keys "visit with \\[find-file]"))
      ;; no key: M-x and the command
      (is string= "run M-x mark-defun" (keys "run \\[mark-defun]"))
      ;; a keymap named first: the NORMAL state's, a major mode's, then the global one after it
      (is string= "y copies" (keys "\\<*tuatara-normal-keymap*>\\[copy-selection-or-char] copies"))
      (is string= "r refreshes" (keys "\\<buffers-mode>\\[revert-buffer] refreshes"))
      (is string= "C-x C-f" (keys "\\<buffers-mode>\\[find-file]"))
      ;; a major mode's key only where its keymap is named: it works in its buffers alone
      (is string= "M-x list-mark-entry" (keys "\\[list-mark-entry]"))
      (is string= "m" (keys "\\<buffers-mode>\\[list-mark-entry]"))
      ;; the keys every list has, from special-mode's keymap under its own
      (is string= "r" (keys "\\<help-mode>\\[revert-buffer]"))
      ;; the fewest keys when there are several
      (is string= "C-x u" (keys "\\[undo]"))
      ;; a key sequence as it is, and quoting
      (is string= "type C-u 3 M-u" (keys "type \\`C-u 3 M-u'"))
      (is string= "not \\`a key!' here" (keys "not \\`a key!' here"))
      (is string= "the \\[find-file] syntax" (keys "the \\=\\[find-file] syntax"))
      (is string= "no backslash" (keys "no backslash"))
      ;; a keymap's summary
      (let ((summary (keys "\\{buffers-mode}")))
        (true (cl-ppcre:scan "(?m)^r +revert-buffer" summary))
        (true (cl-ppcre:scan "(?m)^q +quit-window" summary)))
      ;; the keys' places, kept for the text; marked for FORMAT, a ~ doubled
      (multiple-value-bind (text spans) (tuatara.command:unmark-keys (keys "a \\[find-file] b" :marks t))
        (is string= "a C-x C-f b" text)
        (is equal '((2 9 :help-key-binding)) spans)
        (is equal spans (tuatara.command:text-spans text)))
      (is string= "tilde ~ as is"
          (format nil (tuatara.command:unmark-keys (keys "tilde \\`~' as is" :marks t :for-format t)))))))

(define-test (keys-in-text follow-rebinding)
  ;; a command bound anew is named by its new keys
  (with-editor-session (editor)
    (let ((global (tuatara.command:editor-global-keymap editor)))
      (unwind-protect
           (progn
             (tuatara.command:define-key global "C-c t" 'tuatara.defaults::mark-defun)
             (is string= "C-c t marks" (tuatara.command:substitute-command-keys "\\[mark-defun] marks")))
        (tuatara.command:define-key global "C-c t" nil))
      (is string= "M-x mark-defun marks" (tuatara.command:substitute-command-keys "\\[mark-defun] marks")))))

(define-test (keys-in-text written-in-alike)
  ;; a message, the echo area and a text formatted with keys write a command's keys in alike
  (with-editor-session (editor "" :width 80 :height 8)
    (let ((said (tuatara.command:message "Visit with \\[find-file], ~a" "then")))
      (is string= "Visit with C-x C-f, then" said)
      (is string= said (tuatara.command:unmark-keys
                        (tuatara.command:format-with-keys nil "Visit with \\[find-file], ~a" "then")))
      (tuatara.command:echo "Visit with \\[find-file], ~a" "then")
      (is string= said (tuatara.command:editor-message editor)))))

(define-test (keys-in-text echo-row-ends-in-ellipsis)
  ;; a message wider than the row ends in an ellipsis in its last column and
  ;; *Messages* keeps it whole; one that fits exactly is left as it is
  (with-editor-session (editor "" :width 40 :height 8)
    (let* ((long "not done: evil.tar: tar failed: the reason follows here")
           (echo (lambda () (first (car (last (tuatara.command:panel-rows editor)))))))
      (tuatara.command:message "~a" long)
      (is = 40 (tuatara.command::panel-columns (funcall echo)))
      (is string= (concatenate 'string (subseq long 0 39) "…") (funcall echo))
      (true (search long (tuatara.buffer:buffer-string (tuatara.command:messages-buffer))))
      (tuatara.command:message "~a" (make-string 40 :initial-element #\x))
      (is string= (make-string 40 :initial-element #\x) (funcall echo))
      ;; wide characters count two columns
      (tuatara.command:message "~a" (make-string 21 :initial-element (code-char #x4E2D)))
      (is string= (concatenate 'string (make-string 19 :initial-element (code-char #x4E2D)) "…") (funcall echo)))))

(define-test (keys-in-text coloured-where-shown)
  ;; a message's keys, in the echo area
  (with-editor-session (editor "" :width 80 :height 8)
    (let ((text (tuatara.command:message "Visit with \\[find-file], ~a" "then")))
      (is string= "Visit with C-x C-f, then" text)
      (is equal '((11 18 :help-key-binding)) (tuatara.command:text-spans (tuatara.command:editor-message editor)))
      (is equal '((11 18 :help-key-binding))
          (third (first (last (tuatara.command:panel-rows editor)))))))
  ;; help shows a docstring's keys as keys, coloured
  (multiple-value-bind (f editor) (run-keys "C-h x f i l l - p a r a g r a p h RET" :text "" :width 100 :height 30)
    (declare (ignore editor))
    (let* ((b (tuatara.buffer:find-buffer "*Help*"))
           (text (tuatara.buffer:buffer-string b))
           (spans (tuatara.defaults::made-spans-list b)))
      (true (search "M-q" text))
      (true (find :help-key-binding spans :key #'third))
      (true (some (lambda (span) (string= "M-q" (subseq text (first span) (second span)))) spans))
      (true (tuatara.frontend.fake:fake-frame-showing f "M-q")))))

(define-test (keys-in-text marks-read-from-the-editor-alone)
  ;; a name given as an argument shows each character it has: marks of keys in it are written out, never read
  (with-editor-session (editor "" :width 80 :height 8)
    (let ((name (format nil "a~cb~cc" (code-char #xFDD0) (code-char #xFDD1))))
      (flet ((said (control &rest arguments)
               (let ((text (apply #'tuatara.command:message control arguments)))
                 (list text (tuatara.command:text-spans (tuatara.command:editor-message editor))))))
        (is equal '("Wrote a<FDD0>b<FDD1>c" nil) (said "Wrote ~a" name))
        (is equal '("Wrote a<FDD0>b<FDD1>c, C-x C-f" ((23 30 :help-key-binding)))
            (said "Wrote ~a, \\[find-file]" name))
        (is equal '("a<FDD0>b<FDD1>c" nil) (said "~{~a~}" (list name)))
        ;; keys the editor wrote into an argument are keys
        (is equal '("C-x C-f a<FDD0>b<FDD1>c" ((0 7 :help-key-binding)))
            (said "~a ~a" (tuatara.command:substitute-command-keys "\\[find-file]" :marks t) name))
        (is equal '("Wrote a<FDD0>b<FDD1>c, C-x C-f" ((23 30 :help-key-binding)))
            (said "~{~a~}" (list (tuatara.command:format-with-keys nil "Wrote ~a, \\[find-file]" name))))
        ;; a key MARK-KEY wrote, as the recorded keys' message gives the quit key
        (is equal '("Quit with C-g" ((10 13 :help-key-binding))) (said "Quit with ~a" (tuatara.command:mark-key "C-g")))
        ;; marks in the text SUBSTITUTE-COMMAND-KEYS is given are its characters, never keys
        (is equal '("a<FDD0>b<FDD1>c C-x C-f" ((16 23 :help-key-binding)))
            (said "~a" (tuatara.command:substitute-command-keys (format nil "~a \\[find-file]" name) :marks t)))))))

(define-test (keys-in-text help-pages-show-keys)
  ;; help made through a stream shows the keys it names as keys, never as the codes of their marks
  (with-editor-session (editor "" :width 100 :height 30)
    (loop for (command named) in '((describe-bindings "\\[find-file]")
                                   (describe-capture-template-settings "\\[org-capture]")
                                   (list-digraphs "\\[insert-digraph]")
                                   (describe-buffer-places "\\[describe-function]"))
          do (funcall (find-symbol (symbol-name command) '#:tuatara.defaults))
             (let* ((b (tuatara.buffer:find-buffer "*Help*"))
                    (text (tuatara.buffer:buffer-string b))
                    (key (tuatara.command:substitute-command-keys named)))
               (false (find-if #'tuatara.command:key-mark-p text) "~(~a~)" command)
               (false (search "<FDD0>" text) "~(~a~)" command)
               (false (search "<FDD1>" text) "~(~a~)" command)
               (true (find-if (lambda (span)
                                (and (eq (third span) :help-key-binding)
                                     (string= key (tuatara.text:octets-string (tuatara.text:string-octets text)
                                                                              :start (first span) :end (second span)))))
                              (tuatara.defaults::made-spans-list b))
                     "~(~a~) shows ~a as a key" command key)))))

(defvar *keys-test-file-name* nil
  "A file's name for the tests of keys named in text.")

(define-test (keys-in-text outside-words-shown-as-they-are)
  ;; what a file or a server says shows every character it has: the marks of keys in it are written out
  (let ((name (format nil "a~cb~cc.pdf" (code-char #xFDD0) (code-char #xFDD1))))
    ;; C-u C-x = on such a character
    (multiple-value-bind (f editor) (run-keys "" :text (format nil "~cb~cc" (code-char #xFDD0) (code-char #xFDD1)))
      (declare (ignore f))
      (let ((tuatara.command:*editor* editor))
        (tuatara.defaults::describe-char)
        (let ((b (tuatara.buffer:find-buffer "*Help*")))
          (true (uiop:string-prefix-p "<FDD0> at point" (tuatara.buffer:buffer-string b)))
          (false (find :help-key-binding (tuatara.defaults::made-spans-list b) :key #'third)))))
    ;; a variable's value in its help
    (with-editor-session (editor)
      (let ((*keys-test-file-name* name))
        (let ((text (tuatara.defaults::pieces-text
                     (tuatara.defaults::describe-variable-pieces '*keys-test-file-name*) :keys t)))
          (true (search "a<FDD0>b<FDD1>c.pdf" text)))))
    ;; a language server's words, in help and in the completion box
    (is string= "a<FDD0>b<FDD1>c.pdf" (tuatara.lsp::markup-text name))
    ;; a mail's words filled as help is
    (is string= (format nil "a<FDD0>b<FDD1>c.pdf \\[find-file]~%")
        (with-output-to-string (out)
          (tuatara.defaults::write-filled out "" (format nil "~a \\[find-file]" name) :keys nil)))
    (is string= "a<FDD0>b<FDD1>c.pdf" (tuatara.command:escape-key-marks name))))

(define-test (keys-in-text hint-echoed-without-copies)
  ;; a reminder echoed on each key formats once: no copies of it beyond writing it out for the echo area
  (with-editor-session (editor)
    (let* ((hint (tuatara.command:substitute-command-keys tuatara.defaults::*linear-selection-hint* :marks t))
           (arguments (list hint))
           (echoed (octets-per-call (lambda () (tuatara.command::echo-area-text "~a" arguments))))
           (written (octets-per-call (lambda ()
                                       (tuatara.command:unmark-keys
                                        (tuatara.command:escape-controls (format nil "~a" hint)))))))
      (true (< echoed (+ written 256)) "~d octets a key, ~d to write it out" echoed written))))

(define-test (keys-in-text marks-without-a-backslash-not-read)
  ;; a mark in a text that names no keys is a character of it, wherever keys are written in
  (with-editor-session (editor)
    (let* ((name (format nil "a~cb~cc.pdf" (code-char #xFDD0) (code-char #xFDD1)))
           (plain "a<FDD0>b<FDD1>c.pdf")
           (path (pathname (format nil "/tmp/~a" name))))
      (is string= plain (tuatara.command:substitute-command-keys name))
      (is string= plain (tuatara.command:substitute-command-keys name :marks t))
      (is string= (format nil "~a~%" plain)
          (with-output-to-string (out) (tuatara.defaults::write-filled out "" name)))
      ;; a fact of the self-check report, a grammar's place or an init file's error
      (let ((tuatara.defaults::*self-check-pieces* '()))
        (tuatara.defaults::self-check-put name)
        (is string= plain (car (first tuatara.defaults::*self-check-pieces*))))
      ;; a pathname is formatted once unless its name holds a mark, and then the mark is written out
      (false (tuatara.command::stray-marks-p #p"/tmp/notes.org"))
      (true (tuatara.command::stray-marks-p path))
      (is string= (format nil "C-x C-f /tmp/~a" plain)
          (tuatara.command:unmark-keys (tuatara.command:format-with-keys nil "\\[find-file] ~a" path))))))

(define-test (keys-in-text editor-keys-kept-when-written-again)
  ;; text the editor wrote keys into keeps them when keys are written into it again or it is made by a stream
  (with-editor-session (editor)
    (let ((once (tuatara.command:format-with-keys nil "\\[find-file] ~a" "\\`C-g'")))
      (multiple-value-bind (text spans)
          (tuatara.command:unmark-keys (tuatara.command:substitute-command-keys once :marks t))
        (is string= "C-x C-f C-g" text)
        (is equal '((0 7 :help-key-binding) (8 11 :help-key-binding)) spans)))
    ;; a setting's values naming a key, in its help
    (unwind-protect
         (progn
           (setf (get '*keys-test-file-name* 'tuatara.runtime::setting-values) "a name \\[find-file] reads")
           (multiple-value-bind (text spans)
               (tuatara.defaults::pieces-text
                (tuatara.defaults::describe-variable-pieces '*keys-test-file-name*) :keys t)
             (true (search "Values: a name C-x C-f reads" text))
             (false (search "<FDD" text))
             (true (find :help-key-binding spans :key #'third))))
      (remprop '*keys-test-file-name* 'tuatara.runtime::setting-values))))

(defun docstring-references (text)
  "The keys TEXT, a docstring, names: a list of (KIND NAME), KIND :COMMAND for
\\[NAME], :KEYMAP for \\<NAME> and \\{NAME}, :KEYS for \\`NAME'."
  (let ((out '()) (i 0) (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)) (next (and (< (1+ i) n) (char text (1+ i)))))
               (cond ((not (and (char= c #\\) next)) (incf i))
                     ((char= next #\=) (incf i 3))
                     ((find next "[<{`")
                      (let ((close (position (case next (#\[ #\]) (#\< #\>) (#\{ #\}) (#\` #\')) text :start (+ i 2))))
                        (when close
                          (push (list (case next (#\[ :command) (#\` :keys) (t :keymap))
                                      (subseq text (+ i 2) close)) out))
                        (setf i (if close (1+ close) (+ i 2)))))
                     (t (incf i 2)))))
    (nreverse out)))

(define-test (keys-in-text docstrings-name-real-commands)
  ;; every \[COMMAND] in the editor's documentation (its modes' and faces' too) names a
  ;; command, every \<KEYMAP> a keymap
  (with-editor-session (editor)
    (let ((bad '()))
      (dolist (package (tuatara-packages))
        (do-symbols (symbol package)
          (when (eq (symbol-package symbol) package)
            (dolist (kind '(function variable type))
              (let ((doc (ignore-errors (documentation symbol kind))))
                (when doc
                  (loop for (what name) in (docstring-references doc)
                        do (unless (ecase what
                                     (:command (tuatara.command:command-symbol name))
                                     (:keymap (tuatara.command:host-keymap-named tuatara.runtime:*host* name))
                                     (:keys (tuatara.command:valid-key-text-p name)))
                             (push (format nil "~s names ~(~a~) ~s" symbol what name) bad)))))))))
      ;; and the faces' documentation
      (maphash (lambda (name face)
                 (let ((doc (tuatara.display:face-doc face)))
                   (when doc
                     (loop for (what reference) in (docstring-references doc)
                           do (unless (ecase what
                                        (:command (tuatara.command:command-symbol reference))
                                        (:keymap (tuatara.command:host-keymap-named tuatara.runtime:*host* reference))
                                        (:keys (tuatara.command:valid-key-text-p reference)))
                                (push (format nil "face ~s names ~(~a~) ~s" name what reference) bad))))))
               tuatara.display:*faces*)
      (true (null bad) "Docstrings naming what is not there: ~{~a~^; ~}" (sort bad #'string<)))))

(define-test (keys-in-text standard-keys-without-the-leader)
  ;; the leader is empty as standard; what it once held has keys of its own under C-x, C-c and M-g
  (with-editor-session (editor)
    (let ((global (tuatara.command:editor-global-keymap editor)))
      (loop for (keys command) in '(("C-x b" switch-to-buffer)
                                    ("C-x x b" switch-other-buffer)
                                    ("C-x C-b" buffer-manager)
                                    ("C-x C-r" find-recent-file)
                                    ("M-g o" buffer-outline)
                                    ("C-x C-j" rimu-jump)
                                    ("C-x n f" find-file-formatted)
                                    ("C-x n o" open-file-formatted)
                                    ("C-x n n" new-file-formatted)
                                    ("C-x n g" search-in-formatted)
                                    ("C-x n j" journal-new-or-existing-entry)
                                    ("C-x n a" calendar)
                                    ("C-x n e" new-empty-buffer)
                                    ("C-x a a" org-agenda)
                                    ("C-x a c" org-capture)
                                    ("C-x a l" org-store-link)
                                    ("C-x a o" org-clock-out)
                                    ("C-x T h" current-line-mode)
                                    ("C-x T v" display-fill-column-mode)
                                    ("C-x w h" swap-window-left)
                                    ("C-x w t" transpose-window-layout)
                                    ("C-x 4 0" kill-buffer-and-window)
                                    ("C-x 8 &" insert-digraph) ("C-M-h" select-window-left))
            do (is eq (find-symbol (string-upcase (symbol-name command)) :tuatara.defaults)
                   (tuatara.command:lookup-key global (tuatara.frontend:parse-key-sequence keys))
                   "~a" keys)))))

(define-test (keys-in-text org-keys-first-for-point)
  ;; C-c's hints show first, under a title, the keys for what the cursor is on in Org
  (let ((tuatara.defaults::*modal-editing* nil)
        (text (format nil "* A heading~%See [[https://example.org][a link]] here.~%| a | b |~%| 1 | 2 |~%")))
    (flet ((hints (keys)
             (run-keys (format nil "M-x o r g - m o d e RET M-< ~a C-c" keys) :text text :width 120 :height 24)))
      (let ((f (hints "C-n C-f C-f C-f C-f C-f C-f")))
        (true (tuatara.frontend.fake:fake-frame-showing f "link at point"))
        (true (tuatara.frontend.fake:fake-frame-showing f "C-o org-open-at-point")))
      (true (tuatara.frontend.fake:fake-frame-showing (hints "C-n C-n C-f C-f") "table at point"))
      (true (tuatara.frontend.fake:fake-frame-showing (hints "") "heading at point"))
      ;; on plain text: the hints as before, no title
      (false (tuatara.frontend.fake:fake-frame-showing (hints "C-n C-e")
               (format nil " at point ~c" (code-char #x2500)))))))

(define-test (keys-in-text one-order-of-keys)
  ;; the fewest keys first, then the shortest to read, then by name
  (is equal '("M-q" "S-SPC" "g q" "C-x f" "C-x C-f")
      (sort (list "C-x C-f" "g q" "S-SPC" "C-x f" "M-q") #'tuatara.command:key-description<))
  ;; the tutor names the keys a command's documentation names in NORMAL state
  (run-keys "C-g")
  (multiple-value-bind (text spans) (tuatara.defaults::tutor-text)
    (let* ((octets (tuatara.text:string-octets text))
           (keys (mapcar (lambda (span) (tuatara.text:octets-string octets :start (car span) :end (cdr span))) spans))
           (names (cl-ppcre:all-matches-as-strings "\\\\\\[[a-z-]+\\]" tuatara.defaults::*tuatara-tutor-text*)))
      (dolist (name (remove-duplicates names :test #'string=))
        (let* ((command (tuatara.command:command-symbol (subseq name 2 (1- (length name)))))
               (key (tuatara.command:command-key command (list tuatara.defaults:*tuatara-normal-keymap*))))
          (when key
            (true (member key keys :test #'string=) "~a" name)))))))

(define-test (keys-in-text child-keymap-shadows-its-parent)
  ;; a key the child binds again runs the child's command; one it takes away runs nothing
  (let* ((parent (tuatara.command:make-keymap :name "parent"))
         (child (tuatara.command:make-keymap :name "child" :parent parent)))
    (tuatara.command:define-keys parent
      '(("C-c a" parent-command) ("C-c b" other-parent-command) ("C-c d" kept-command)))
    (tuatara.command:define-keys child '(("C-c a" child-command) ("C-c b" :undefined)))
    (let ((summary (tuatara.command:keymap-summary child)))
      (true (search "child-command" summary))
      (false (search "parent-command" summary))
      (true (search "kept-command" summary)))
    (is equal '() (tuatara.command:where-is 'parent-command (list child)))
    (is equal '() (tuatara.command:where-is 'other-parent-command (list child)))
    (is equal '("C-c a") (tuatara.command:where-is 'child-command (list child)))
    (is equal '("C-c d") (tuatara.command:where-is 'kept-command (list child)))
    ;; an earlier keymap in the list shadows a later one
    (let ((later (tuatara.command:make-keymap :name "later")))
      (tuatara.command:define-key later "C-c a" 'later-command)
      (is equal '() (tuatara.command:where-is 'later-command (list child later))))))

(define-test (keys-in-text keymap-entries-own-and-inherited)
  ;; a keymap's entries with its parents', the child's shadowing, or its own alone
  (let* ((parent (tuatara.command:make-keymap :name "parent"))
         (child (tuatara.command:make-keymap :name "child" :parent parent)))
    (tuatara.command:define-keys parent '(("a" parent-command) ("b" kept-command)))
    (tuatara.command:define-key child "a" 'child-command)
    (flet ((commands (entries) (sort (mapcar #'cdr entries) #'string<)))
      (is equal '(child-command kept-command) (commands (tuatara.command:keymap-entries child)))
      (is equal '(child-command) (commands (tuatara.command:keymap-entries child :own t))))))

(define-test (keys-in-text default-takes-every-other-key)
  ;; a keymap with a default takes every key it does not bind, prefixes of later keymaps too
  (let ((menu (tuatara.command:make-keymap :name "menu"))
        (later (tuatara.command:make-keymap :name "later")))
    (tuatara.command:define-key menu "a" 'menu-command)
    (tuatara.command:define-keys later '(("b" later-command) ("C-x C-s" saving-command)))
    (setf (tuatara.command::keymap-default menu) 'caught-command)
    (flet ((runs (keys) (tuatara.command::keymaps-lookup (list menu later) (tuatara.frontend:parse-key-sequence keys))))
      (is eq 'menu-command (runs "a"))
      (is eq 'caught-command (runs "b"))
      (is eq 'caught-command (runs "C-x")))
    ;; without one, the later keymap's key
    (setf (tuatara.command::keymap-default menu) nil)
    (is eq 'later-command
        (tuatara.command::keymaps-lookup (list menu later) (tuatara.frontend:parse-key-sequence "b")))))

(define-test (keys-in-text keys-behind-a-command-cannot-be-typed)
  ;; a later keymap's longer key is not reached when an earlier one runs a command, or takes the key away, on the way
  (let ((mode (tuatara.command:make-keymap :name "mode"))
        (global (tuatara.command:make-keymap :name "global")))
    (tuatara.command:define-keys mode '(("g" mode-g-command) ("C-x" :undefined)))
    (tuatara.command:define-keys global
      '(("g r" global-g-r-command) ("C-x C-f" finding-command) ("C-c a" kept-command)))
    (flet ((runs (keys) (tuatara.command:keymaps-lookup (list mode global) (tuatara.frontend:parse-key-sequence keys))))
      (is eq nil (runs "g r"))
      (is eq nil (runs "C-x C-f"))
      (is eq 'kept-command (runs "C-c a")))
    (is equal '() (tuatara.command:where-is 'global-g-r-command (list mode global)))
    (is equal '() (tuatara.command:where-is 'finding-command (list mode global)))
    ;; within one keymap and its parent alike
    (let ((child (tuatara.command:make-keymap :name "child" :parent global)))
      (tuatara.command:define-key child "g" 'child-g-command)
      (is eq nil (tuatara.command:lookup-key child (tuatara.frontend:parse-key-sequence "g r"))))))

(define-test (keys-in-text bindings-held-while-walked)
  ;; a key bound on another thread waits until a walk of the keymaps has ended
  (let ((map (tuatara.command:make-keymap :name "walked"))
        (bound-meanwhile :unknown))
    (tuatara.command:define-key map "C-c a" 'walked-command)
    (tuatara.command:map-keymap-bindings
     (lambda (keys command)
       (declare (ignore keys command))
       (let ((binder (sb-thread:make-thread (lambda () (tuatara.command:define-key map "C-c b" 'later-command)))))
         (sleep 0.2)
         (setf bound-meanwhile (sb-thread:thread-alive-p binder))))
     (list map))
    (true bound-meanwhile "the binding waited")
    (loop repeat 100 until (tuatara.command:lookup-key map
                                                       (tuatara.frontend:parse-key-sequence "C-c b")) do (sleep 0.01))
    (is eq 'later-command (tuatara.command:lookup-key map (tuatara.frontend:parse-key-sequence "C-c b")))))

(define-test (keys-in-text new-keymap-keeps-what-was-worked-out)
  ;; a keymap made for a menu or a question changes no binding: the keys found stay found
  (let ((map (tuatara.command:make-keymap :name "kept")))
    (tuatara.command:define-key map "C-c k" 'kept-command)
    (let ((table (tuatara.command::where-is-table (list map))))
      (tuatara.command:make-keymap :name "another")
      (is eq table (tuatara.command::where-is-table (list map))))))

(define-test (keys-in-text recorded-keys-help-names-the-quit-key)
  ;; the help of recording and playing keys names the key that really gives them up, never a
  ;; command no key runs
  (with-editor-session (editor)
    (dolist (command '(tuatara.defaults::start-recording-keys tuatara.defaults::play-recorded-keys))
      (let ((help (tuatara.command:substitute-command-keys (documentation command 'function))))
        (false (search "M-x keyboard-quit" help) "~(~a~)" command)
        (true (search "the quit key" help :test #'char-equal) "~(~a~)" command)
        (true (search "C-g" help) "~(~a~)" command)))))

(define-test command-families
  :description "Commands of one family share a prefix in M-x: the old names are no longer commands, the
new ones are, and keep the keys the old ones had.")

(define-test (command-families renamed)
  (dolist (old '("encrypt-region" "encrypt-file" "decrypt-region" "decrypt-file" "decrypt-with-passphrase"
                 "sign-region" "sign-file" "verify-region" "verify-file" "list-keys" "import-keys"
                 "import-keys-region" "choose-encryption-keys" "copy-to-register" "insert-register"
                 "jump-to-register" "point-to-register" "number-to-register" "add-to-register"
                 "prepend-to-register" "list-registers" "bookmarks-rename" "bookmarks-set-categories"
                 "packages-update-marked" "list-search-filters" "remove-search-filter"
                 "remove-search-filters" "list-hide-records" "list-show-records" "list-fonts"
                 "list-archive" "rimu-archive" "rimu-extract" "latex-compile-pdf" "latex-compile-pdf-buffer"
                 "latex-compile-pdf-xdg" "copy-latex-template"
                 "export-latex-compile-pdf" "export-latex-compile-pdf-buffer" "export-latex-compile-pdf-xdg"
                 "export-latex-template-copy" "org-export-latex-pdf-xdg" "org-export-latex-pdf-enhanced-xdg"
                 "org-export-docx-xdg" "gpg-import-keys" "gpg-import-keys-region" "pdf-attachment-save" "credits"
                 "org-metaup" "org-metadown" "org-metaleft" "org-metaright" "org-shiftmetaleft" "org-shiftmetaright"
                 "org-shiftmetaup" "org-shiftmetadown" "org-shiftright" "org-shiftleft" "org-ctrl-c-ctrl-c"
                 "org-ctrl-c-minus" "org-do-promote" "org-do-demote" "ielm" "ielm-return"
                 "pp-macroexpand-last-expression" "pp-macroexpand-all-last-expression"
                 "calendar-scroll-left-three-months" "calendar-scroll-right-three-months"
                 "make-template-from-docx" "make-template-from-latex" "check-redactions" "copy-capture-template"))
    (false (tuatara.command:find-command old) "~a is still a command" old))
  (dolist (new '("gpg-encrypt-region" "gpg-encrypt-file" "gpg-decrypt-region" "gpg-decrypt-file"
                 "gpg-decrypt-with-passphrase" "gpg-sign-region" "gpg-sign-file" "gpg-verify-region"
                 "gpg-verify-file" "gpg-keys-manager" "gpg-keys-import" "gpg-keys-import-region"
                 "gpg-choose-encryption-keys" "register-copy" "register-insert" "register-jump"
                 "register-point" "register-number" "register-add" "register-prepend" "register-manager"
                 "bookmark-rename" "bookmark-set-categories" "package-update-marked" "search-filter-list"
                 "search-filter-remove" "search-filter-remove-all" "search-filter-hide-records"
                 "search-filter-show-records" "font-list" "rimu-archive-list"
                 "rimu-archive-create" "rimu-archive-extract"
                 "latex-export-pdf" "latex-export-pdf-buffer" "latex-export-pdf-externally"
                 "export-template-copy-latex" "org-export-latex-pdf-externally"
                 "org-export-latex-pdf-enhanced-externally" "org-export-docx-externally"
                 "org-export-odt" "org-export-odt-externally"
                 "org-export-html-externally" "pdf-view-attachment-save" "describe-credits"
                 "org-move-up" "org-move-down" "org-promote" "org-demote" "org-promote-subtree" "org-demote-subtree"
                 "org-delete-row" "org-insert-row" "org-next-state" "org-previous-state" "org-act-here"
                 "org-rule-or-bullet" "lisp-repl" "lisp-repl-return" "lisp-macroexpand" "lisp-macroexpand-all"
                 "calendar-next-months" "calendar-previous-months"
                 "export-template-from-docx" "export-template-from-latex" "export-check-redactions"
                 "org-capture-template-copy"))
    (true (tuatara.command:find-command new) "~a is not a command" new)))

(define-test (command-families keys-kept)
  (with-editor-session (editor)
    (loop for (command keys) in '(("register-copy" "C-x r s") ("register-point" "C-x r p")
                                  ("register-number" "C-x r n") ("register-add" "C-x r +")
                                  ("register-insert" "C-x r i") ("register-jump" "C-x r j")
                                  ("register-manager" "C-x r l") ("search-filter-list" "C-x / l")
                                  ("search-filter-remove-all" "C-x / r")
                                  ("search-filter-show-records" "C-x / f")
                                  ("search-filter-hide-records" "C-x / h")
                                  ("selected-filter-hide-records" "C-x / H"))
          do (is string= keys (tuatara.command:substitute-command-keys (format nil "\\[~a]" command))))))

(define-test (command-families managers)
  ;; a list of things to change or delete opens by NAME-manager, as buffer-manager does
  (loop for (old new) in '(("list-jobs" "jobs-manager") ("gpg-list-keys" "gpg-keys-manager")
                           ("list-auto-saves" "auto-saves-manager") ("register-list" "register-manager")
                           ("rimu-trash" "trash-manager"))
        do (false (tuatara.command:find-command old) "~a is still a command" old)
           (true (tuatara.command:find-command new) "~a is not a command" new))
  (with-editor-session (editor)
    (is string= "C-x j" (tuatara.command:substitute-command-keys "\\[jobs-manager]"))))

(define-test (keys-in-text daemon-stop-words-follow-rebinding)
  ;; where to stop the daemon is said by the key daemon-quit is bound to now, not a key written in
  (with-editor-session (editor)
    (let ((global (tuatara.command:editor-global-keymap editor))
          (lost (tuatara.buffer:make-buffer "lost.txt" :text "x")))
      (unwind-protect
           (progn
             (tuatara.command:define-key global "C-x C-d" nil)
             (true (search "(M-x daemon-quit)" (tuatara.defaults::lost-changes-words (list lost)))))
        (tuatara.command:define-key global "C-x C-d" 'tuatara.defaults::daemon-quit)
        (tuatara.buffer:kill-buffer lost)))))

(define-test (keys-in-text refusals-name-the-keys-bound)
  ;; the keys a refusal's own words name are written in, as a message's are, wherever it is caught; what its
  ;; arguments hold, a file's name or a program's words, is shown as it is
  (flet ((said (control &rest arguments)
           (handler-case (apply #'tuatara.runtime:refuse control arguments)
             (tuatara.runtime:refusal (refusal) (princ-to-string refusal))))
         (key (named) (tuatara.command:substitute-command-keys named)))
    (is string= (format nil "No bookmarks (~a sets one)" (key "\\[bookmark-set]"))
        (said "No bookmarks (\\[bookmark-set] sets one)"))
    (is string= "kea: s stages it" (said "~a: \\<git-status-mode>\\[git-stage] stages it" "kea"))
    (is string= "\\[find-file] \\<git-status-mode>~a is not C-x C-s"
        (said "~a is not \\[save-buffer]" "\\[find-file] \\<git-status-mode>~a"))
    ;; a key that FORMAT would read as its own
    (is string= "kea: C-c ~" (said "~a: \\`C-c ~'" "kea"))
    ;; with no command loop there are no keys to write
    (let ((tuatara.runtime:*host* (make-instance 'tuatara.runtime:host)))
      (is string= "kea" (said "~a" "kea")))))
