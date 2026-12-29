;;;; test/config.lisp --- The init file and bind-key.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test config
  :description "The init file is loaded in TUATARA-USER; bind-key binds in the global, NORMAL and leader maps; an error in it becomes a message.")

(define-modal-test (config bind-key)
  (let ((file (merge-pathnames (format nil "tuatara-init-~a.lisp" (random 1000000)) (uiop:temporary-directory)))
        ;; what the leader's ; is before "; ;" makes it a prefix, put back after
        (semicolon (tuatara.command:lookup-key tuatara.defaults::*tuatara-leader-keymap*
                                               (tuatara.frontend:parse-key-sequence ";"))))
    (unwind-protect
         (progn
           (with-open-file (o file :direction :output)
             (format o "(bind-key \"C-c t\" 'end-of-buffer)~%(bind-key \"SPC .\" 'beginning-of-buffer :map :normal)~%(bind-key \"; ;\" 'end-of-line :map :leader)~%"))
           (let ((tuatara.defaults:*config-file* file))
             (multiple-value-bind (f editor) (run-keys "C-c t" :text "abc")
               (declare (ignore f))
               (is = 3 (session-point editor)))
             (multiple-value-bind (f editor) (run-keys "g e SPC ." :text "abc")
               (declare (ignore f))
               (is = 0 (session-point editor)))
             (multiple-value-bind (f editor) (run-keys "SPC ; ;" :text "abc")
               (declare (ignore f))
               (is = 3 (session-point editor))))
           ;; faces can be changed from the init file
           (with-open-file (o file :direction :output :if-exists :supersede)
             (format o "(set-face :comment :fg :cyan :italic nil)~%"))
           (let ((tuatara.defaults:*config-file* file))
             (run-keys "" :text "")
             (is eq :cyan (tuatara.display:face-attribute :comment :fg))
             (false (tuatara.display:face-attribute :comment :italic)))
           ;; set-face is your own setting, kept across themes: clear it for the other tests
           (setf tuatara.display:*user-face-settings* '())
           (tuatara.display:apply-theme nil)
           ;; special buffers' maps are reachable by name
           (with-open-file (o file :direction :output :if-exists :supersede)
             (format o "(bind-key \"z\" 'quit-window :map :buffers)~%"))
           (let ((tuatara.defaults:*config-file* file))
             (multiple-value-bind (f editor) (fresh-list-session "C-x C-b z")
               (declare (ignore f))
               (is string= "*scratch*" (current-name editor))))
           ;; a broken init file reports and the editor still runs
           (with-open-file (o file :direction :output :if-exists :supersede)
             (format o "(bind-key \"C-c u\" 'no-such-command)~%"))
           (let ((tuatara.defaults:*config-file* file))
             (multiple-value-bind (f editor) (run-keys "" :text "abc" :width 300)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "Init file, line 1 (C-h e): " "no-such-command")))))
      (ignore-errors (delete-file file))
      ;; leave no binding behind for the other tests
      (tuatara-user:unbind-key "C-c t")
      (tuatara-user:unbind-key "SPC ." :map :normal)
      (tuatara-user:unbind-key "; ;" :map :leader)
      (tuatara.command:define-key tuatara.defaults::*tuatara-leader-keymap* ";" semicolon)
      (tuatara-user:unbind-key "z" :map :buffers))))

(define-modal-test (config key-labels)
  ;; the leader's prefixes are labelled; bind-key labels a key, either way it
  ;; takes a label, and a prefix; the key hints show the labels
  (flet ((hints (keys) (run-keys keys :text "abc" :width 140 :height 20)))
    ;; the standard prefixes are named
    (let ((f (let ((tuatara-user:*key-hint-rows* 30)) (run-keys "C-x" :text "abc" :width 140 :height 40))))
      (true (tuatara.frontend.fake:fake-frame-showing f "r +rectangles"))
      (true (tuatara.frontend.fake:fake-frame-showing f "m +bookmarks"))
      (true (tuatara.frontend.fake:fake-frame-showing f "4 +other window"))
      (true (tuatara.frontend.fake:fake-frame-showing f "n +notes")))
    (let ((f (hints "SPC")))
      (true (tuatara.frontend.fake:fake-frame-showing f "t +toggle"))
      (true (tuatara.frontend.fake:fake-frame-showing f "w +window"))
      (true (tuatara.frontend.fake:fake-frame-showing f "i +input")))
    (let ((file (merge-pathnames (format nil "tuatara-init-~a.lisp" (random 1000000)) (uiop:temporary-directory))))
      (unwind-protect
           (progn
             (with-open-file (o file :direction :output)
               (format o "(bind-key \"t z\" 'end-of-buffer :map :leader :label \"to the end\")~%~
                          (bind-key \"t y\" '(\"to the top\" . beginning-of-buffer) :map :leader)~%~
                          (bind-key \"t\" nil :map :leader :label \"toggles\")~%"))
             (let ((tuatara.defaults:*config-file* file))
               (true (tuatara.frontend.fake:fake-frame-showing (hints "SPC") "t +toggles"))
               (let ((f (hints "SPC t")))
                 (true (tuatara.frontend.fake:fake-frame-showing f "z to the end"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "y to the top"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "h current-line-mode")))
               ;; a labelled key still runs its command
               (is = 3 (session-point (nth-value 1 (run-keys "SPC t z" :text "abc"))))))
        (ignore-errors (delete-file file))
        (tuatara-user:unbind-key "t z" :map :leader)
        (tuatara-user:unbind-key "t y" :map :leader)
        (tuatara-user:bind-key "t" nil :map :leader :label "toggle")))
    ;; unbound, a key keeps no label
    (let ((leader tuatara.defaults::*tuatara-leader-keymap*))
      (false (tuatara.command:key-label (tuatara.command:lookup-key leader (tuatara.frontend:parse-key-sequence "t"))
                                        (first (tuatara.frontend:parse-key-sequence "z")))))
    ;; a key bound to a command is no prefix to label under
    (fail (tuatara-user:bind-key "b x" nil :map :leader :label "no"))))

(define-modal-test (config keys-for-modes)
  (flet ((point-after (keys) (session-point (nth-value 1 (run-keys keys :text "abc"))))
         (hints (keys) (run-keys keys :text "abc" :width 140 :height 20)))
    (unwind-protect
         (progn
           ;; SPC o z everywhere, another in Org and Markdown, SPC o y in text modes and those made from them
           (tuatara-user:bind-key "o z" 'end-of-buffer :map :leader)
           (tuatara-user:bind-key "o z" 'beginning-of-buffer :map :leader :mode '(org-mode markdown-mode))
           (tuatara-user:bind-key "o y" 'end-of-line :map :leader :mode 'text-mode)
           (tuatara-user:bind-key "o" nil :map :leader :label "own")
           (is = 3 (point-after "SPC o z"))
           (is = 0 (point-after "M-x o r g - m o d e RET g e SPC o z"))
           (is = 0 (point-after "M-x m a r k d o w n - m o d e RET g e SPC o z"))
           (is = 3 (point-after "M-x o r g - m o d e RET SPC o y"))
           (is = 0 (point-after "SPC o y"))
           ;; the key hints: the mode's keys over the others, the prefix's label as everywhere
           (true (tuatara.frontend.fake:fake-frame-showing (hints "M-x o r g - m o d e RET SPC") "o +own"))
           (let ((f (hints "M-x o r g - m o d e RET SPC o")))
             (true (tuatara.frontend.fake:fake-frame-showing f "z beginning-of-buffer"))
             (true (tuatara.frontend.fake:fake-frame-showing f "y end-of-line")))
           (true (tuatara.frontend.fake:fake-frame-showing (hints "SPC o") "z end-of-buffer"))
           ;; a mode's keys in a state; a map that is no state's nor the leader's refused with :mode
           (tuatara-user:bind-key "C-c z" 'beginning-of-buffer :map :normal :mode 'org-mode)
           (is = 0 (point-after "M-x o r g - m o d e RET g e C-c z"))
           (fail (tuatara-user:bind-key "x" 'end-of-line :map :buffers :mode 'org-mode))
           (fail (tuatara-user:bind-key "x" 'end-of-line :map :leader :mode 'no-such-mode))
           ;; unbound for the mode, the key everywhere is the key there too
           (tuatara-user:unbind-key "o z" :map :leader :mode '(org-mode markdown-mode))
           (is = 3 (point-after "M-x o r g - m o d e RET SPC o z")))
      (tuatara-user:unbind-key "o" :map :leader)
      (tuatara-user:unbind-key "o" :map :leader :mode '(org-mode markdown-mode text-mode))
      (tuatara-user:unbind-key "C-c z" :map :normal :mode 'org-mode))))

(define-modal-test (config keys-for-modes-in-support-buffers)
  (let ((ran '()))
    (tuatara.command:define-command support-key-probe (:interactive nil) "Note that a test's key ran."
      (push t ran))
    (flet ((runs (keys)
             (setf ran '())
             (run-keys keys :text "abc")
             ran)
           (agenda ()
             ;; a support buffer whose keys are the lists', not the support keymap
             (setf (tuatara.buffer:buffer-local (tuatara.command:current-buffer) :tuatara-support-keymap)
                   tuatara.defaults::*tuatara-list-keymap*)))
      (unwind-protect
           (progn
             (tuatara-user:bind-key "Z" 'support-key-probe :map :support :mode 'buffers-mode)
             (tuatara-user:bind-key "o z" 'support-key-probe :map :leader :mode 'buffers-mode)
             (true (runs "C-x C-b Z"))
             (true (runs "C-x C-b SPC o z"))
             (true (runs (list "C-x C-b" #'agenda "j" "Z")))
             ;; not in other support buffers, nor in NORMAL state
             (false (runs "C-h m Z"))
             (false (runs "Z"))
             ;; under the list's own keys
             (tuatara-user:bind-key "m" 'support-key-probe :map :support :mode 'buffers-mode)
             (false (runs "C-x C-b m")))
        (tuatara-user:unbind-key "Z" :map :support :mode 'buffers-mode)
        (tuatara-user:unbind-key "m" :map :support :mode 'buffers-mode)
        (tuatara-user:unbind-key "o" :map :leader :mode 'buffers-mode)))))

(define-modal-test (config leader-on-another-key)
  (unwind-protect
       (let ((tuatara-user:*leader-key* ","))
         (tuatara-user:bind-key "o z" 'end-of-buffer :map :leader)
         (tuatara-user:bind-key "o y" 'end-of-line :map :leader :mode 'org-mode)
         ;; the leader's keys after , in NORMAL state and in a mode's own; SPC no longer opens them
         (is = 3 (session-point (nth-value 1 (run-keys ", o z" :text "abc"))))
         (is = 3 (session-point (nth-value 1 (run-keys "M-x o r g - m o d e RET , o y" :text "abc"))))
         (true (tuatara.frontend.fake:fake-frame-showing (run-keys "," :text "abc" :width 140 :height 20) "o +"))
         (false (eq tuatara.defaults::*tuatara-leader-keymap*
                    (tuatara.command:lookup-key tuatara.defaults::*tuatara-normal-keymap*
                                                (tuatara.frontend:parse-key-sequence "SPC")))))
    (tuatara-user:unbind-key "o" :map :leader)
    (tuatara-user:unbind-key "o" :map :leader :mode 'org-mode)
    (tuatara.defaults::put-leader-on "SPC")
    (true (eq tuatara.defaults::*tuatara-leader-keymap*
              (tuatara.command:lookup-key tuatara.defaults::*tuatara-normal-keymap*
                                          (tuatara.frontend:parse-key-sequence "SPC"))))))

(define-test (config leader-on-c-x-spc)
  ;; C-x SPC opens the leader's keys, with their key hints, in NORMAL and INSERT state, with modal
  ;; editing off and in a list; moving the leader to another key leaves it there
  (flet ((point-after (keys &key (modal t))
           (let ((tuatara.defaults::*modal-editing* modal))
             (session-point (nth-value 1 (run-keys keys :text "abc")))))
         (hints-after (keys &key (modal t))
           (let ((tuatara.defaults::*modal-editing* modal))
             (run-keys keys :text "abc" :width 140 :height 20))))
    (unwind-protect
         (progn
           (tuatara-user:bind-key "o z" 'end-of-buffer :map :leader)
           (tuatara-user:bind-key "o" nil :map :leader :label "own")
           (is = 3 (point-after "C-x SPC o z" :modal nil))
           (is = 3 (point-after "i C-x SPC o z"))
           (is = 3 (point-after "C-x SPC o z"))
           (is = 3 (point-after "SPC o z"))
           (true (tuatara.frontend.fake:fake-frame-showing (hints-after "C-x SPC" :modal nil) "o +own"))
           (true (tuatara.frontend.fake:fake-frame-showing (hints-after "i C-x SPC") "o +own"))
           (true (tuatara.frontend.fake:fake-frame-showing (hints-after "C-x SPC o" :modal nil) "z end-of-buffer"))
           ;; in the list of buffers, as M-> there
           (dolist (modal '(t nil))
             (is = (point-after "C-x C-b M->" :modal modal) (point-after "C-x C-b C-x SPC o z" :modal modal))
             (isnt = (point-after "C-x C-b" :modal modal) (point-after "C-x C-b C-x SPC o z" :modal modal))
             (true (tuatara.frontend.fake:fake-frame-showing (hints-after "C-x C-b C-x SPC" :modal modal) "o +own")))
           ;; the leader moved to another key
           (let ((tuatara-user:*leader-key* ","))
             (tuatara.defaults::put-leader-on ",")
             (is = 3 (point-after "C-x SPC o z" :modal nil))
             (is = 3 (point-after "i C-x SPC o z"))
             (is = 3 (point-after ", o z"))))
      (tuatara.defaults::put-leader-on "SPC")
      (tuatara-user:unbind-key "o z" :map :leader)
      (tuatara-user:unbind-key "o" :map :leader))))

(define-test (config mode-leader-on-c-x-spc)
  ;; a leader key bound for one mode is reached after C-x SPC in that mode alone, in INSERT state
  ;; and with modal editing off, with its key hint
  (flet ((point-after (keys &key (modal t))
           (let ((tuatara.defaults::*modal-editing* modal))
             (session-point (nth-value 1 (run-keys keys :text "abc"))))))
    (unwind-protect
         (progn
           (tuatara-user:bind-key "o y" 'end-of-line :map :leader :mode 'org-mode)
           (is = 3 (point-after "M-x o r g - m o d e RET C-x SPC o y" :modal nil))
           (is = 3 (point-after "M-x o r g - m o d e RET i C-x SPC o y"))
           (is = 3 (point-after "M-x o r g - m o d e RET C-x SPC o y"))
           (isnt = 3 (point-after "C-x SPC o y" :modal nil))
           (true (tuatara.frontend.fake:fake-frame-showing
                  (let ((tuatara.defaults::*modal-editing* nil))
                    (run-keys "M-x o r g - m o d e RET C-x SPC o" :text "abc" :width 140 :height 20))
                  "y end-of-line")))
      (tuatara-user:unbind-key "o y" :map :leader :mode 'org-mode))))

(define-test (config options-reach-the-editor)
  ;; the options documented for the init file are, read in
  ;; TUATARA-USER, the very variables the editor uses
  (loop for (name used) in '(("*MESSAGES-KEPT*" tuatara.command:*messages-kept*)
                             ("*SORT-IGNORES-CASE*" tuatara.defaults::*sort-ignores-case*)
                             ("*RELOAD-CHANGED-FILES*" tuatara.defaults::*reload-changed-files*)
                             ("*LINE-NUMBERS-DEFAULT*" tuatara.defaults::*line-numbers-default*)
                             ("*INDENT-NEW-LINES*" tuatara.defaults::*indent-new-lines*)
                             ("*STARTUP-BUFFER*" tuatara-user:*startup-buffer*)
                             ("*DARK-THEME*" tuatara-user:*dark-theme*)
                             ("*LIGHT-THEME*" tuatara-user:*light-theme*))
        do (multiple-value-bind (symbol status) (find-symbol name :tuatara-user)
             (is eq used symbol)
             (is eq :external status)
             (true (boundp symbol))
             (true (documentation symbol 'variable)))))

(define-test (config starter-names-every-setting)
  ;; every setting the starter init file sets is one the init file reaches, an
  ;; external of TUATARA-USER, and every such setting is named there (a package's
  ;; own, in the example of one, and an obsolete one aside)
  (let ((starter tuatara.defaults::*starter-config*) (set '()))
    (loop with start = 0
          for at = (search "(setf *" starter :start2 start)
          while at
          do (let ((end (position-if (lambda (c) (member c '(#\Space #\Newline #\)))) starter :start (+ at 6))))
               (pushnew (subseq starter (+ at 6) end) set :test #'string=)
               (setf start end)))
    (dolist (name set)
      (unless (search "*example-" name)
        (multiple-value-bind (symbol status) (find-symbol (string-upcase name) :tuatara-user)
          (declare (ignore symbol))
          (is eq :external status "~a, set in the starter init file" name))))
    (do-external-symbols (symbol :tuatara-user)
      (when (and (boundp symbol) (eq :special (sb-int:info :variable :kind symbol))
                 (not (tuatara.runtime:setting-obsolete symbol)))
        (true (search (string-downcase (symbol-name symbol)) starter) "~(~a~) in the starter init file" symbol)))))

;; A paragraph of the starter init file: its words, then the settings it sets, commented out.
(defun starter-paragraphs ()
  "The paragraphs of the starter init file, each a list of its lines, split at blank lines."
  (let ((paragraphs '()) (lines '()))
    (dolist (line (append (uiop:split-string tuatara.defaults::*starter-config* :separator '(#\Newline)) (list ""))
                  (nreverse paragraphs))
      (if (zerop (length (string-trim " " line)))
          (when lines (push (nreverse lines) paragraphs) (setf lines '()))
          (push line lines)))))

;; the value after "Not set:" is checked where it is nil, t or a whole number
(defun starter-code-line-p (line)
  "True when LINE, of the starter init file, is a form commented out (a call of a function or macro the init file
has), not words that open with a parenthesis."
  (cl-ppcre:register-groups-bind (name) ("^\\s*;; \\(([a-z-]+)[ )]" line)
    (let ((symbol (find-symbol (string-upcase name) :tuatara-user)))
      (and symbol (or (fboundp symbol) (special-operator-p symbol))))))

(define-test (config starter-paragraphs-stand-alone)
  ;; each setting of the starter init file has a paragraph of its own: no words of another after the setting in
  ;; one paragraph, and the value it gives after "Not set:", when that is nil, t or a whole number, is the
  ;; setting's own
  (dolist (paragraph (starter-paragraphs))
    (let ((code (position-if #'starter-code-line-p paragraph)))
      (when code
        (let ((words (find-if (lambda (line) (cl-ppcre:scan "^\\s*;; [^ ]" line))
                              (remove-if #'starter-code-line-p paragraph) :start code)))
          (false words "~a, after ~a" words (nth code paragraph))))
      (let ((name (cl-ppcre:register-groups-bind (name)
                      ("^\\s*;; \\(setf (\\*[^ ]+\\*)" (or (and code (nth code paragraph)) ""))
                    name))
            (said (cl-ppcre:register-groups-bind (value)
                      ("Not set: (nil|t|[0-9][0-9,]*)(?:[.;:)]|, )" (format nil "~{~a ~}" paragraph))
                    (remove #\, value))))
        (when (and name said)
          (let ((symbol (find-symbol (string-upcase name) :tuatara-user)))
            (when (and symbol (boundp symbol))
              (let ((value (tuatara.runtime:setting-standard-value symbol)))
                (cond ((string= said "nil") (false value "~a is ~s, not nil" name value))
                      ((string= said "t") (is eq t value "~a is ~s, not t" name value))
                      ((integerp value) (is = (parse-integer said) value "~a" name)))))))))))

(define-modal-test (config starting-past-a-slip)
  ;; an init file setting the pairs as one dotted pair: the editor starts, says the value is
  ;; refused, and pairs as standard
  (let* ((file (merge-pathnames (format nil "init-~36r.lisp" (random (expt 36 8))) (tuatara.io:cache-directory)))
         (pairs tuatara-user:*pair-delimiters*)
         (mode tuatara-user:*auto-close-mode*))
    (unwind-protect
         (progn
           (with-open-file (out (ensure-directories-exist file) :direction :output :if-exists :supersede)
             (write-string "(setf *pair-delimiters* '(#\\( . #\\)))
(setf *auto-close-mode* t)
" out))
           (let ((tuatara.defaults:*config-file* file))
             ;; q leaves the buffer that tells what went wrong
             (multiple-value-bind (f editor) (run-keys "q i ( a C-g" :text "" :width 140)
               (declare (ignore f))
               (true (search "*pair-delimiters* is " (cdr tuatara.defaults::*init-file-outcome*))
                     "~s" tuatara.defaults::*init-file-outcome*)
               (is string= "(a)" (session-text editor)))))
      (setf tuatara-user:*pair-delimiters* pairs
            tuatara-user:*auto-close-mode* mode)
      (ignore-errors (delete-file file))))
  ;; a step of starting that fails is said, and the rest carries on
  (let ((said nil))
    (false (tuatara.defaults::after-init-step "Binding something" (lambda () (error "it broke"))))
    (setf said (tuatara.defaults::after-init-step "Something else" (lambda () :done)))
    (is eq :done said)))

;; the commented settings of an init file, each read as it would be without its ;;
(defun commented-forms (text)
  "The forms of TEXT, an init file, that are commented out with ;; in front of
each of their lines, read; a form over several lines read whole. A form
commented inside another one commented (;;   ;; (setf ...) in a load-package's
:config) is read too, by itself, its lines being those of its own depth."
  (let ((forms '()) (pending (make-hash-table :test 'equal)))
    (dolist (line (uiop:split-string text :separator '(#\Newline)) (nreverse forms))
      (let* ((run (or (position-if-not (lambda (c) (member c '(#\Space #\;))) line) (length line)))
             (last (position #\; line :end run :from-end t)))
        (when (and last (plusp last) (char= #\; (char line (1- last))))
          (let* ((prefix (subseq line 0 (1+ last)))
                 (content (subseq line (1+ last)))
                 (so-far (gethash prefix pending)))
            (when (or so-far (uiop:string-prefix-p "(" (string-left-trim " " content)))
              (let* ((text (if so-far (format nil "~a~%~a" so-far content) content))
                     (form (handler-case (read-from-string text) (end-of-file () :more))))
                (if (eq form :more)
                    (setf (gethash prefix pending) text)
                    (progn (push form forms) (remhash prefix pending)))))))))))

(define-test (config starter-init-file)
  (let* ((home (ensure-directories-exist
                (merge-pathnames (format nil "config-~36r/" (random (expt 36 8))) (tuatara.io:cache-directory))))
         (file (merge-pathnames "tuatara/init.lisp" home))
         (old (uiop:getenv "XDG_CONFIG_HOME"))
         ;; loading the starter sets tabs for some modes: put back afterwards
         (tabs tuatara-user:*indent-with-tabs-modes*))
    (unwind-protect
         (progn
           ;; the first start without an init file writes one there and says so
           (sb-posix:setenv "XDG_CONFIG_HOME" (namestring home) 1)
           (let ((tuatara.defaults:*config-file* nil))
             (multiple-value-bind (f editor) (run-keys "" :text "abc" :width 200)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "Wrote a starter init file" "tuatara/init.lisp"))))
           ;; and reads it at once: Makefiles have their tabs from the first start
           (true (tuatara.modes:mode-setting 'tuatara.defaults::makefile-mode tuatara-user:*indent-with-tabs-modes*))
           (let ((text (uiop:read-file-string file)))
             (true (search "(setf *reload-changed-files* t)" text))
             (true (search "(bind-key \"C-c t\" 'toggle-light-dark-theme)" text))
             (true (search "(set-colouring 'rust :sparse)" text))
             ;; every line of it is a comment but the tabs some languages' own
             ;; tools require, an entry a line, and the load-package forms holding
             ;; the settings, by what they are for
             (true (every (lambda (line)
                            (let ((line (string-left-trim " " line)))
                              (or (zerop (length line)) (char= (char line 0) #\;)
                                  (string= line ":config") (string= line ")")
                                  (cl-ppcre:scan "^\\(load-package \"[a-z-]+\"$" line)
                                  (string= line "(setf *indent-with-tabs-modes*")
                                  (cl-ppcre:scan "^'?\\((;;.*|[a-z-]+ \\. t\\)\\)*)$" line))))
                          (uiop:split-string text :separator '(#\Newline))))
             (true (search "(makefile . t)" text))
             (true (search "(go . t)" text)))
           ;; each setting in it works once its ;; is taken away, from every line of it
           (let ((*package* (find-package :tuatara-user)))
             (dolist (form (commented-forms (uiop:read-file-string file)))
               (when (and (consp form) (eq (first form) 'setf))
                 (true (every #'boundp (loop for (place) on (rest form) by #'cddr collect place))))))
           ;; never written again, never written over
           (with-open-file (o file :direction :output :if-exists :supersede) (write-string ";; mine" o))
           (false (tuatara.defaults::write-starter-config file))
           (let ((tuatara.defaults:*config-file* nil))
             (run-keys "" :text "abc"))
           (is string= ";; mine" (uiop:read-file-string file)))
      (if old (sb-posix:setenv "XDG_CONFIG_HOME" old 1) (sb-posix:unsetenv "XDG_CONFIG_HOME"))
      (setf tuatara-user:*indent-with-tabs-modes* tabs)
      (uiop:delete-directory-tree home :validate #'tests-own-path-p))))

(define-test (config bind-key-a-mode-either-way)
  ;; :map 'csv-mode and :map :global :mode 'csv are the same keys: the mode's own
  (is equal (tuatara.defaults::mode-keymaps 'csv-mode nil) (tuatara.defaults::mode-keymaps :global 'csv))
  (is eq (tuatara.defaults::mode-keymap 'tuatara.defaults::csv-mode)
      (first (tuatara.defaults::mode-keymaps 'csv-mode nil))))

(define-test (config init-file-read-past-an-error)
  ;; a form that fails is said with its line, and the forms after it are read all the same
  (let ((file (merge-pathnames (format nil "init-~36r.lisp" (random (expt 36 8))) (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file
            (format nil "(setf (symbol-value 'tuatara-user::*init-test-mark*) :before)~%;; a comment~%~%(load-package \"calendr\")~%(setf (symbol-value 'tuatara-user::*init-test-mark*) :after)~%")
            file :if-exists :supersede)
           (let ((tuatara.defaults:*config-file* file))
             (multiple-value-bind (f editor) (run-keys "" :text "abc" :width 160)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "line 4" "did you mean calendar?"))))
           (is eq :after (symbol-value 'tuatara-user::*init-test-mark*))
           (true (consp tuatara.defaults::*init-file-outcome*)))
      (ignore-errors (delete-file file))
      (makunbound 'tuatara-user::*init-test-mark*))))

(define-test (config error-line-past-a-block-comment)
  ;; the line said is the failing form's, not that of a block comment before it
  (is = 10 (tuatara.defaults::next-form-start "  #| a |# (x)" 0))
  (is = 23 (tuatara.defaults::next-form-start (format nil "#| a #| nested |# b |#~%(x)") 0))
  (is = 4 (tuatara.defaults::next-form-start "#| a" 0))
  (is = 0 (tuatara.defaults::next-form-start "#'car" 0))
  (let ((said nil) (*package* (find-package :tuatara-user)))
    (tuatara.defaults::map-text-forms (format nil "(a)~%#| one~%two |#~%(b c d)~%")
                                      (lambda (form line) (push (cons form line) said)))
    (is equal '((tuatara-user::a . 1) (tuatara-user::b . 4))
        (mapcar (lambda (each) (cons (first (car each)) (cdr each))) (reverse said)))))

(define-test (config bind-key-maps-said-exist)
  ;; every map the help of bind-key names is one it takes
  (let* ((help (documentation 'tuatara-user:bind-key 'function))
         (named (remove-duplicates
                 (mapcar (lambda (word) (intern (string-upcase (subseq word 1)) :keyword))
                         (cl-ppcre:all-matches-as-strings ":[a-z][a-z-]*" help))))
         (maps (list* :minibuffer (mapcar #'car (tuatara.defaults::keymap-registry)))))
    (true (member :pattern named))
    (is equal '() (set-difference named (list* :map :mode :label maps)))))

(define-test (config data-directory-not-kept-in-the-program)
  ;; a saved program forgets where data/ was when it was built
  (true (member 'tuatara.defaults::forget-data-directory sb-ext:*save-hooks*))
  (let ((tuatara.defaults::*data-directory* tuatara.defaults::*data-directory*))
    (tuatara.defaults::forget-data-directory)
    (is eq nil tuatara.defaults::*data-directory*)))

(define-test (config subdirectories-named-by-config-path)
  ;; every subdirectory of the configuration directory is named by CONFIG-PATH, and so
  ;; follows XDG_CONFIG_HOME alike
  (true (< 100 (length (source-files "lisp"))))
  (dolist (file (source-files "lisp"))
    (unless (equal (pathname-name file) "config")
      (false (search "xdg-config-home" (uiop:read-file-string file)) "~a" (enough-namestring file))))
  (let ((config (tuatara.defaults::config-path ""))
        (tuatara-user:*capture-template-directories* nil)
        (tuatara-user:*logos-directory* nil)
        (tuatara.defaults::*note-templates-directory* nil))
    (dolist (directory (list (first (tuatara.defaults::capture-template-directories))
                          (first (tuatara.defaults::logos-directories))
                          (tuatara.defaults::docx-templates-directory)
                          (tuatara.defaults::odt-templates-directory)
                          (tuatara.defaults::latex-templates-directory)
                          (tuatara.defaults::note-templates-directory)))
      (true (uiop:string-prefix-p config directory) "~a" directory))))

(define-test (config budgets-are-not-settings)
  ;; limits the editor decides for itself are neither the init file's settings nor in the starter
  ;; init file; those that became internal are still there, documented, where they are used
  (let ((starter tuatara.defaults::*starter-config*))
    (loop for (name home) in '(("*LSP-EVENTS-KEPT*" :tuatara.lsp)
                               ("*LSP-EVENT-LENGTH*" :tuatara.lsp)
                               ("*LSP-MOST-CHANGES*" :tuatara.lsp)
                               ("*LSP-WATCHED-MOST*" :tuatara.lsp)
                               ("*LSP-LOCATION-FILES-TOTAL*" :tuatara.lsp)
                               ("*LSP-SYNC-DELAY*" nil)
                               ("*SYNTAX-HELPER-MEMORY*" :tuatara.syntax)
                               ("*SYNTAX-HELPER-WAIT*" :tuatara.syntax)
                               ("*SYNTAX-HELPERS-MOST*" :tuatara.syntax)
                               ("*TYPING-PAUSE-OCTETS*" nil)
                               ("*SEARCH-FILTER-SCREEN-SECONDS*" :tuatara.defaults)
                               ("*VC-GUTTER-MAX-BYTES*" :tuatara.defaults)
                               ("*CONFLICT-MARKERS-MAX-BYTES*" :tuatara.defaults)
                               ("*DOCX-READ-MOST-STAND-INS*" :tuatara.defaults)
                               ("*MAGICK-LARGEST-SIDE*" :tuatara.defaults)
                               ("*LATEX-IMPORT-PICTURE-LIMIT*" nil)
                               ("*ORG-MACRO-LIMIT*" :tuatara.defaults)
                               ("*GLOBAL-MARK-RING-MAX*" nil)
                               ("*PICTURE-SECONDS*" nil)
                               ("*NO-ONE-TO-ASK-SAVE-SECONDS*" :tuatara.defaults)
                               ("*ARCHIVE-LEAST-FILES-LEFT*" :tuatara.defaults))
          do (isnt eq :external (nth-value 1 (find-symbol name :tuatara-user)) "~a a setting" name)
             (false (search (string-downcase name) starter) "~(~a~) in the starter init file" name)
             (when home
               (let ((symbol (find-symbol name home)))
                 (true (and symbol (boundp symbol) (documentation symbol 'variable)) "~a in ~a" name home))))))

(define-test (config definitions-named-in-the-init-file)
  ;; help names the init file as where its commands and recorded keys are defined, and its
  ;; link goes to the line there
  (let* ((file (merge-pathnames (format nil "init-~36r.lisp" (random (expt 36 8))) (tuatara.io:cache-directory)))
         (names '(tuatara-user::test-init-command tuatara-user::test-init-keys)))
    (unwind-protect
         (progn
           (with-open-file (out (ensure-directories-exist file) :direction :output :if-exists :supersede)
             (write-string "(define-command test-init-command () \"Say hello.\" (message \"hello\"))
(define-recorded-keys 'test-init-keys \"C-e\")
" out))
           (let ((tuatara.defaults:*config-file* file))
             (multiple-value-bind (f editor) (run-keys "C-h f t e s t - i n i t - k e y s RET" :text "abc" :width 100)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f (format nil "Defined in ~a" (file-namestring file))))
               (false (tuatara.frontend.fake:fake-frame-showing f "recorded-keys.lisp"))))
           (dolist (name names)
             (let ((words (tuatara.defaults::pieces-text (tuatara.defaults::source-location-pieces name :function))))
               (true (search (format nil "Defined in ~a" (file-namestring file)) words) "~(~a~): ~a" name words)))
           (let ((definitions (tuatara.defaults::lisp-definitions 'tuatara-user::test-init-keys)))
             (is = 1 (length definitions))
             (multiple-value-bind (buffer at) (funcall (tuatara.defaults::definition-locate (first definitions)))
               (unwind-protect
                    (let ((line "(define-recorded-keys 'test-init-keys"))
                      (is string= line (subseq (tuatara.buffer:buffer-string buffer) at (+ at (length line)))))
                 (when buffer (tuatara.buffer:kill-buffer buffer))))))
      (dolist (name names)
        (tuatara.command:forget-command name)
        (remhash name tuatara.defaults::*init-file-definitions*)
        (fmakunbound name))
      (ignore-errors (delete-file file)))))

(define-test (config files-the-init-file-loads-keep-their-own-source)
  ;; a file compiled and loaded, or loaded as it is, while the init file is read is where its
  ;; own definitions are, for help and its link, never the init file
  (let* ((dir (ensure-directories-exist
               (merge-pathnames (format nil "init-~36r/" (random (expt 36 8))) (tuatara.io:cache-directory))))
         (init (merge-pathnames "init.lisp" dir))
         (compiled (merge-pathnames "compiled-helper.lisp" dir))
         (plain (merge-pathnames "plain-helper.lisp" dir))
         (names '(tuatara-user::test-compiled-helper tuatara-user::test-plain-helper)))
    (unwind-protect
         (progn
           (with-open-file (out compiled :direction :output :if-exists :supersede)
             (write-string "(in-package :tuatara-user)
(defun test-compiled-helper () \"One.\" 1)
" out))
           (with-open-file (out plain :direction :output :if-exists :supersede)
             (write-string "(in-package :tuatara-user)
(defun test-plain-helper () \"Two.\" 2)
" out))
           (with-open-file (out init :direction :output :if-exists :supersede)
             (format out "(cl:load (cl:compile-file ~s :output-file ~s))~%(cl:load ~s)~%"
                     (namestring compiled)
                     (namestring (merge-pathnames "compiled-helper.fasl" dir))
                     (namestring plain)))
           (let ((tuatara.defaults:*config-file* init))
             (run-keys "" :text "abc"))
           (loop for name in names
                 for file in (list compiled plain)
                 do (let ((words (tuatara.defaults::pieces-text (tuatara.defaults::source-location-pieces name :function))))
                      (true (search (format nil "Defined in ~a" (file-namestring file)) words) "~(~a~): ~a" name words))
                    (is equal (list (file-namestring file))
                        (mapcar (lambda (d) (file-namestring (tuatara.defaults::definition-group d)))
                                (tuatara.defaults::lisp-definitions name)))))
      (dolist (name names) (fmakunbound name))
      (uiop:delete-directory-tree dir :validate (lambda (p) (search "/init-" (namestring p)))))))

(define-test (config starter-config-failure-reported)
  ;; a directory that may not be looked into: not written, and why; with debug mode on, in its log too
  (with-test-directory (dir)
    (let* ((directory (ensure-directories-exist (merge-pathnames "closed/" dir)))
           (file (namestring (merge-pathnames "tuatara/init.lisp" directory))))
      (drain-debug-reports)
      (sb-posix:chmod (namestring directory) 0)
      (unwind-protect
           (progn
             (multiple-value-bind (written why) (tuatara.defaults::write-starter-config file)
               (false written)
               (true (stringp why)))
             (tuatara.runtime:set-debug t)
             (false (tuatara.defaults::write-starter-config file))
             (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                while report collect (princ-to-string (fourth report)))))
               (true (find-if (lambda (text) (search (format nil "writing the starter init file ~a failed" file) text))
                              texts)
                     "~s" texts)))
        (sb-posix:chmod (namestring directory) #o700)
        (drain-debug-reports)))))

(define-test (config renamed-setting-carried-over)
  ;; a setting set by its name before a rename still takes effect, and the name to write instead is said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (tuatara-user:*directory-tree-depth-limit* 200))
      (alexandria:write-string-into-file (format nil "(setf *folder-tree-depth-limit* 50)~%") file)
      (unwind-protect
           (let ((tuatara.defaults:*config-file* file)
                 (compiler (make-string-output-stream)))
             (with-messages-said (said)
               (let ((*error-output* compiler))
                 (run-keys "" :text ""))
               (is = 50 tuatara-user:*directory-tree-depth-limit*)
               (true (search "*folder-tree-depth-limit*, now called *directory-tree-depth-limit*" (said)) "~a" (said))
               ;; and without a warning of an undefined variable
               (let ((warned (get-output-stream-string compiler)))
                 (false (search "undefined variable" warned) "~a" warned))))
        (let ((old (find-symbol "*FOLDER-TREE-DEPTH-LIMIT*" :tuatara-user)))
          (when old (makunbound old)))))))

(define-test (config removed-setting-said)
  ;; a setting taken away, set or added to by the init file: said to be gone, with what decides instead,
  ;; and the rest of the file read; the directories of *safe-directories* added to *untrusted-directories*;
  ;; a setting taken away reads as nil
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (tuatara-user:*untrusted-directories* '(:downloads))
          (tuatara-user:*directory-tree-depth-limit* 200))
      (alexandria:write-string-into-file
       (format nil "(setf *export-trusted-directories* '(\"~~/latex/\"))~%(push \"~~/Evidence/\" *safe-directories*)~%~
                    (setf *trusted-projects* '(\"~~/src/\"))~%(push \"~~/code/\" *lsp-trusted-projects*)~%~
                    (setf *directory-tree-depth-limit* 60)~%~
                    (when *export-trusted-folders* (setf *directory-tree-depth-limit* 1))~%")
       file)
      (let ((tuatara.defaults:*config-file* file)
            (compiler (make-string-output-stream)))
        (with-messages-said (said)
          (let ((*error-output* compiler))
            (run-keys "" :text ""))
          (true (search "*export-trusted-directories*, which is gone: *untrusted-directories* decides" (said))
                "~a" (said))
          (true (search "*safe-directories*, which is gone: its entries are added to *untrusted-directories*"
                        (said))
                "~a" (said))
          (is equal '(:downloads "~/Evidence/") tuatara-user:*untrusted-directories*)
          (true (search "*trusted-projects*, which is gone: *untrusted-directories* decides" (said)) "~a" (said))
          (true (search "*lsp-trusted-projects*, which is gone: *untrusted-directories* decides" (said)) "~a" (said))
          (is = 60 tuatara-user:*directory-tree-depth-limit*)
          (let ((warned (get-output-stream-string compiler)))
            (false (search "undefined variable" warned) "~a" warned))
          (false (boundp (find-symbol "*SAFE-DIRECTORIES*" :tuatara-user))))))))

(define-test (config renamed-setting-added-to)
  ;; a list setting added to by its name before a rename gets what was added, and the name to
  ;; write instead is said; a setting the init file left alone keeps its value
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (evidence tuatara-user:*evidence-directories*)
          (tuatara-user:*directory-tree-depth-limit* 200))
      (alexandria:write-string-into-file (format nil "(push \"/nonexistent/tuatara-test-case/\" *evidence-folders*)~%")
                                         file)
      (unwind-protect
           (let ((tuatara.defaults:*config-file* file))
             (setf tuatara-user:*evidence-directories* (list "/nonexistent/tuatara-test-kept/"))
             (with-messages-said (said)
               (run-keys "" :text "")
               (is equal '("/nonexistent/tuatara-test-case/" "/nonexistent/tuatara-test-kept/")
                   tuatara-user:*evidence-directories*)
               (is = 200 tuatara-user:*directory-tree-depth-limit*)
               (true (search "*evidence-folders*, now called *evidence-directories*" (said)) "~a" (said))
               (false (search "*folder-tree-depth-limit*" (said)) "~a" (said))
               (false (boundp (find-symbol "*EVIDENCE-FOLDERS*" :tuatara-user)))))
        (setf tuatara-user:*evidence-directories* evidence)))))

(define-test (config renamed-place-settings)
  ;; an init file setting the old names of the places settings gives their values to the new ones,
  ;; and is told the new names
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (tuatara-user:*remember-places* t)
          (tuatara-user:*remembered-places-limit* 400))
      (alexandria:write-string-into-file
       (format nil "(setf *save-place-mode* nil)~%(setf *save-place-limit* 12)~%") file)
      (let ((tuatara.defaults:*config-file* file))
        (with-messages-said (said)
          (run-keys "" :text "")
          (false tuatara-user:*remember-places*)
          (is = 12 tuatara-user:*remembered-places-limit*)
          (true (search "*save-place-mode*, now called *remember-places*" (said)) "~a" (said))
          (true (search "*save-place-limit*, now called *remembered-places-limit*" (said)) "~a" (said))
          (false (boundp (find-symbol "*SAVE-PLACE-MODE*" :tuatara-user))))))))

(define-test (config emacs-named-settings-renamed)
  ;; each setting named the Emacs way has its new name, a setting an init file reaches with its
  ;; documentation; an init file setting the old name gives the value to the new one and is told
  (let ((renamed '(("*DEBUG-ON-ERROR*" "*BACKTRACE-ON-ERROR*") ("*MESSAGE-LOG-MAX*" "*MESSAGES-KEPT*")
                   ("*KILL-RING-MAX*" "*KILL-RING-LENGTH*") ("*KILL-RING-MAX-SIZE*" "*KILL-RING-OCTETS*")
                   ("*MARK-RING-MAX*" "*MARK-RING-LENGTH*") ("*SHOW-PAREN-MODE*" "*SHOW-MATCHING-BRACKET*")
                   ("*BLINK-MATCHING-PAREN*" "*SAY-MATCHING-BRACKET*") ("*ELECTRIC-PAIR-MODE*" "*AUTO-CLOSE-MODE*")
                   ("*ELECTRIC-PAIR-TYPING*" "*AUTO-CLOSE-DELIMITERS*")
                   ("*ELECTRIC-PAIR-SAFE-EXCLUSIONS*" "*AUTO-CLOSE-SAFE-EXCLUSIONS*")
                   ("*INDENT-TABS-MODE*" "*INDENT-WITH-TABS*") ("*TAB-ALWAYS-INDENT*" "*TAB-KEY-ACTION*")
                   ("*GLOBAL-HL-LINE-MODE*" "*GLOBAL-CURRENT-LINE-MODE*") ("*HL-LINE-MODES*" "*CURRENT-LINE-MODES*")
                   ("*GLOBAL-CURSOR-COLUMN-MODE*" "*GLOBAL-CURRENT-COLUMN-MODE*")
                   ("*CURSOR-COLUMN-MODES*" "*CURRENT-COLUMN-MODES*") ("*SORT-FOLD-CASE*" "*SORT-IGNORES-CASE*")
                   ("*DEFAULT-DIRECTORY*" "*NO-FILE-DIRECTORY*"))))
    (loop for (old new) in renamed
          do (multiple-value-bind (symbol status) (find-symbol new :tuatara-user)
               (is eq :external status "~a" new)
               (true (tuatara.runtime:setting-values symbol) "~a" new)
               (true (documentation symbol 'variable) "~a" new))
             (is eq (find-symbol new :tuatara-user)
                 (cdr (assoc old tuatara.defaults::*renamed-settings* :test #'string=)) "~a" old))
    (with-test-directory (dir)
      (let ((file (merge-pathnames "init.lisp" dir))
            (tuatara-user:*sort-ignores-case* nil)
            (tuatara-user:*kill-ring-length* 120))
        (alexandria:write-string-into-file (format nil "(setf *sort-fold-case* t)~%(setf *kill-ring-max* 7)~%") file)
        (let ((tuatara.defaults:*config-file* file))
          (with-messages-said (said)
            (run-keys "" :text "")
            (true tuatara-user:*sort-ignores-case*)
            (is = 7 tuatara-user:*kill-ring-length*)
            (true (search "*sort-fold-case*, now called *sort-ignores-case*" (said)) "~a" (said))
            (true (search "*kill-ring-max*, now called *kill-ring-length*" (said)) "~a" (said))))))))

(define-test (config renamed-setting-off-by-both-names)
  ;; a setting turned off by its old name and its new: said to use the new name's value, not to have had entries
  ;; added, which an empty list does not have
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (tuatara-user:*show-matching-bracket* t))
      (alexandria:write-string-into-file
       (format nil "(setf *show-paren-mode* nil)~%(setf *show-matching-bracket* nil)~%") file)
      (let ((tuatara.defaults:*config-file* file))
        (with-messages-said (said)
          (run-keys "" :text "")
          (false tuatara-user:*show-matching-bracket*)
          (false (search "entries" (said)) "~a" (said))
          (true (search "the value of the second is used" (said)) "~a" (said)))))))

(define-test (config renamed-setting-not-taken)
  ;; a value given by a setting's old name that the setting does not take is put back, and said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (tuatara-user:*evidence-directories* (list "/cases/")))
      (alexandria:write-string-into-file (format nil "(setf *evidence-folders* 7)~%") file)
      (let ((tuatara.defaults:*config-file* file))
        (with-messages-said (said)
          (run-keys "" :text "")
          (is equal '("/cases/") tuatara-user:*evidence-directories*)
          (true (search "Your init file: *evidence-directories* is 7, but it takes a list" (said)) "~a" (said)))))))

(define-test (config settings-refused-where-given)
  ;; a setting given a value it does not take is refused, with what it takes, and keeps its
  ;; value: by the editor's own setting, M-:, a form of the init file (whose other settings
  ;; stand), a package's :config
  (let ((padding tuatara-user:*gui-padding*) (width tuatara-user:*fill-column*) (said '())
        (message (find-symbol "MESSAGE" :tuatara.packages))
        (file (merge-pathnames (format nil "init-~36r.lisp" (random (expt 36 8))) (uiop:temporary-directory))))
    (flet ((refused (function)
             (handler-case (progn (funcall function) nil)
               (tuatara.runtime:refusal (e) (princ-to-string e)))))
      (unwind-protect
           (progn
             (setf tuatara-user:*gui-padding* 8)
             (dolist (value '(x 4.5 -30))
               (let ((words (refused (lambda () (tuatara.runtime:set-setting 'tuatara-user:*gui-padding* value)))))
                 (true (search "*gui-padding* is " words) "~s" words)
                 (true (search "but it takes a whole number, 0 or more, or a list" words) "~s" words)
                 (true (search "it keeps 8" words) "~s" words))
               (is eql 8 tuatara-user:*gui-padding*))
             (is equal '(4 12) (tuatara.runtime:set-setting 'tuatara-user:*gui-padding* '(4 12)))
             (setf tuatara-user:*gui-padding* padding)
             (multiple-value-bind (f editor)
                 (run-keys (format nil "M-: ~a RET" (key-string "(setf *fill-column* 66 *gui-padding* 'x)")) :width 160)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing
                      f "*gui-padding* is x, but it takes a whole number, 0 or more, or a list")))
             (is equal padding tuatara-user:*gui-padding*)
             (is = 66 tuatara-user:*fill-column*)
             (alexandria:write-string-into-file
              (format nil "(setf *gui-padding* \"wide\" *fill-column* 64)~%") file :if-exists :supersede)
             (let ((tuatara.defaults:*config-file* file))
               (multiple-value-bind (f editor) (run-keys "" :text "abc" :width 160)
                 (declare (ignore editor))
                 (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "line 1 (C-h e): *gui-padding* is \"wide\""))))
             (is equal padding tuatara-user:*gui-padding*)
             (is = 64 tuatara-user:*fill-column*)
             (sb-int:encapsulate message 'said (lambda (f control &rest arguments)
                                                 (push (apply #'format nil control arguments) said)
                                                 (apply f control arguments)))
             (tuatara.packages::run-package-forms "kiwi" :config '((setf tuatara-user:*fill-column* "narrow")))
             (is = 64 tuatara-user:*fill-column*)
             (true (find-if (lambda (line) (and (search "kiwi's :config: " line)
                                                (search "*fill-column* is \"narrow\"" line)))
                            said)
                   "~s" said))
        (sb-int:unencapsulate message 'said)
        (ignore-errors (delete-file file))
        (setf tuatara-user:*gui-padding* padding tuatara-user:*fill-column* width)))))

(define-test (config setting-defined-after-a-value-it-does-not-take)
  ;; an init file may set a package's setting before the package defines it: a value the setting
  ;; does not take is then replaced by the standard value, and said
  (let ((name (intern (format nil "*KIWI-LATE-~36r*" (random (expt 36 8))) :tuatara-user)) (said '())
        (message (find-symbol "MESSAGE" :tuatara.packages)))
    (setf (symbol-value name) :x)
    (sb-int:encapsulate message 'said (lambda (f control &rest arguments)
                                        (push (apply #'format nil control arguments) said)
                                        (apply f control arguments)))
    (unwind-protect
         (progn
           (eval `(tuatara.runtime:define-setting ,name 3 "How many kiwi." :values (integer 0 *)))
           (is = 3 (symbol-value name))
           (true (find-if (lambda (line)
                            (search "is :x, but it takes a whole number, 0 or more: it is given its standard value, 3"
                                    line))
                          said)
                 "~s" said)
           (fail (tuatara.runtime:set-setting name -1))
           (is = 3 (symbol-value name)))
      (sb-int:unencapsulate message 'said)
      ;; the setting made for the test is let go
      (let ((settings tuatara.runtime::*settings*))
        (when (and (plusp (length settings)) (eq name (aref settings (1- (length settings)))))
          (vector-pop settings))
        (makunbound name)
        (unintern name :tuatara-user)))))

(define-test (config times-in-words-read-in-linear-time)
  ;; a time written with long runs of spaces is read at once, whether it is one or not
  (let ((spaces (make-string 40000 :initial-element #\Space)))
    (dolist (words (list (concatenate 'string "1" spaces "x" spaces "y") (concatenate 'string "1h" spaces "2")
                         (concatenate 'string spaces "1h" spaces "30m" spaces)))
      (let ((start (monotonic-seconds)))
        (tuatara.runtime::seconds-in-words words)
        (true (< (- (monotonic-seconds) start) 1/2))))
    (is eql 5400 (tuatara.runtime::seconds-in-words (concatenate 'string spaces "1h" spaces "30m" spaces)))))

(define-test (config sizes-and-times-in-words)
  ;; a setting holding octets or a time takes words for them, turned into its number where a value is
  ;; looked at: the editor's own setting, a form of the init file, a value given before the setting was
  ;; defined; words that give none it takes are refused and the setting keeps its value
  (let ((g (expt 1024 3)) (m (expt 1024 2)))
    (loop for (words octets) in `(("20G" ,(* 20 g)) ("512M" ,(* 512 m)) ("1.5G" ,(* 3/2 g)) ("20 GB" ,(* 20 g))
                                  ("20GiB" ,(* 20 g)) (" 2t " ,(* 2 1024 g)) ("1.5k" 1536) ("300" 300) ("300B" 300)
                                  (".5K" 512) ("20Q" nil) ("G" nil) ("" nil) ("1.2.3G" nil) ("-5G" nil) ("5 G B" nil))
          do (is eql octets (tuatara.runtime::octets-in-words words) "~s" words)))
  (loop for (words seconds) in '(("90s" 90) ("500ms" 1/2) ("1.5h" 5400) ("30m" 1800) ("2 h" 7200) ("14d" 1209600)
                                 ("10" 10) ("90 minutes" nil) ("h" nil) ("1:30" nil)
                                 ("1h30m" 5400) ("1h 3m 10s" 3790) ("1h30" nil) ("h30m" nil) ("1h30x" nil))
        do (is eql seconds (tuatara.runtime::seconds-in-words words) "~s" words))
  (loop for (description words value) in '(((or (member nil) (octets 1 *)) "1.5G" 1610612736)
                                           ((octets 1 *) "0" "0")
                                           ((minutes 0 *) "90s" 1.5)
                                           ((minutes 0 *) "5" 5)
                                           ((minutes 0 * :whole) "90s" "90s")
                                           ((minutes 0 * :whole) "2h" 120)
                                           ((seconds 0 *) "500ms" 0.5)
                                           ((seconds 1 * :whole) "1.5h" 5400)
                                           ((integer 0 *) "20G" "20G")
                                           ((octets 1 *) "8E" "8E")
                                           ((octets 1 *) "4E" "4E")
                                           ((seconds 0 *) "40000d" "40000d"))
        do (is equalp value (tuatara.runtime::converted-setting-value description words) "~s ~s" description words))
  (let ((limit tuatara-user:*sandbox-memory-copy-limit*) (seconds tuatara-user:*sandbox-seconds*))
    (unwind-protect
         (progn
           (is = (* 512 1024 1024) (tuatara.runtime:set-setting 'tuatara-user:*sandbox-memory-copy-limit* "512M"))
           (is = (* 512 1024 1024) tuatara-user:*sandbox-memory-copy-limit*)
           (let ((words (handler-case (progn (tuatara.runtime:set-setting 'tuatara-user:*sandbox-memory-copy-limit*
                                                                           "lots")
                                             "")
                          (tuatara.runtime:refusal (e) (princ-to-string e)))))
             (true (search "*sandbox-memory-copy-limit* is \"lots\", but it takes" words) "~a" words)
             (true (search "a size in words such as 512M, 1.5G or 20 GB" words) "~a" words))
           (is = (* 512 1024 1024) tuatara-user:*sandbox-memory-copy-limit*)
           (let ((snapshot (tuatara.runtime:settings-snapshot)))
             (setf tuatara-user:*sandbox-memory-copy-limit* "1.5G" tuatara-user:*sandbox-seconds* "2m")
             (is equal '() (tuatara.runtime:put-back-misfit-settings snapshot))
             (is = (* 3/2 1024 1024 1024) tuatara-user:*sandbox-memory-copy-limit*)
             (is = 120 tuatara-user:*sandbox-seconds*))
           (let ((snapshot (tuatara.runtime:settings-snapshot)))
             (setf tuatara-user:*sandbox-memory-copy-limit* "20Q")
             (let ((said (tuatara.runtime:put-back-misfit-settings snapshot)))
               (true (search "*sandbox-memory-copy-limit* is \"20Q\"" (first said)) "~s" said))
             (is = (* 3/2 1024 1024 1024) tuatara-user:*sandbox-memory-copy-limit*))
           ;; sizes and times past any sensible end are refused
           (true (tuatara.runtime:setting-value-fault 'tuatara-user:*sandbox-memory* (expt 2 63)))
           (false (tuatara.runtime:setting-value-fault 'tuatara-user:*sandbox-memory* (expt 2 40)))
           (true (tuatara.runtime:setting-value-fault 'tuatara-user:*sandbox-seconds* (* 200 365 24 3600)))
           ;; a string left in a setting, as a LET gives it, is a fault the self-check names
           (true (tuatara.runtime:setting-value-fault 'tuatara-user:*sandbox-seconds* "90s")))
      (setf tuatara-user:*sandbox-memory-copy-limit* limit tuatara-user:*sandbox-seconds* seconds)))
  (let ((name (intern (format nil "*KIWI-SIZE-~36r*" (random (expt 36 8))) :tuatara-user)))
    (setf (symbol-value name) "2G")
    (unwind-protect
         (progn
           (eval `(tuatara.runtime:define-setting ,name 1024 "How large a kiwi may be." :values (octets 1 *)))
           (is = (* 2 1024 1024 1024) (symbol-value name)))
      (let ((settings tuatara.runtime::*settings*))
        (when (and (plusp (length settings)) (eq name (aref settings (1- (length settings)))))
          (vector-pop settings))
        (makunbound name)
        (unintern name :tuatara-user)))))

(define-test (config setting-checks-make-nothing)
  ;; a value is checked, and the settings looked at after a form, without garbage, so that the
  ;; checks after each form of the init file and each evaluation cost no more than looking
  (let* ((snapshot (tuatara.runtime:settings-snapshot))
         (check (lambda (n)
                  (dotimes (i n)
                    (tuatara.runtime:setting-value-fault 'tuatara-user:*gui-padding* '(4 12 4 12))
                    (tuatara.runtime:setting-value-fault 'tuatara-user:*fill-column* 72)
                    (tuatara.runtime:put-back-misfit-settings snapshot)))))
    (flet ((consed (n)
             (loop repeat 3 minimize (nth-value 2 (tuatara.bench::measuring (funcall check n))))))
      (let ((made (- (consed 1100) (consed 100))))
        (true (< made 1000) "~d octets for 1000 checks" made)))))

(define-test (config settings-of-a-name-take-text-too)
  ;; a theme named as text is found as one named by a symbol is, and so taken; a setting with no
  ;; value is refused in words, not with an error of Lisp's
  (dolist (setting '(tuatara-user:*dark-theme* tuatara-user:*light-theme*))
    (false (tuatara.runtime:setting-value-fault setting "terminal")))
  (let ((name (gensym "UNBOUND")))
    (setf (get name 'tuatara.runtime::setting-values) 'boolean)
    (true (search "it has no value" (handler-case (progn (tuatara.runtime:set-setting name :maybe) "")
                                      (tuatara.runtime:refusal (e) (princ-to-string e)))))))

(define-test (config renamed-setting-set-by-both-names)
  ;; an init file half moved to the new names, pushing to a list by both: nothing it gave is lost; a value
  ;; that is no list keeps the new name's; both said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir))
          (evidence tuatara-user:*evidence-directories*)
          (tuatara-user:*directory-tree-depth-limit* 200))
      (alexandria:write-string-into-file
       (format nil "(push \"/nonexistent/case-a/\" *evidence-folders*)~%~
                    (push \"/nonexistent/case-b/\" *evidence-directories*)~%~
                    (setf *folder-tree-depth-limit* 50)~%(setf *directory-tree-depth-limit* 60)~%")
       file)
      (unwind-protect
           (let ((tuatara.defaults:*config-file* file))
             (setf tuatara-user:*evidence-directories* (list "/nonexistent/case-0/"))
             (with-messages-said (said)
               (run-keys "" :text "")
               (is equal '("/nonexistent/case-b/" "/nonexistent/case-0/" "/nonexistent/case-a/")
                   tuatara-user:*evidence-directories*)
               (is = 60 tuatara-user:*directory-tree-depth-limit*)
               (true (search "sets both *evidence-folders* and *evidence-directories*" (said)) "~a" (said))
               (true (search "sets both *folder-tree-depth-limit* and *directory-tree-depth-limit*" (said))
                     "~a" (said))))
        (setf tuatara-user:*evidence-directories* evidence)))))

(define-test (config init-file-reading-timed)
  ;; how long the init file took is kept in *Messages*, and an error in it stays on the echo row
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir)))
      (flet ((messages-after (text)
               (alexandria:write-string-into-file text file :if-exists :supersede)
               (let ((buffer (tuatara.buffer:find-buffer "*Messages*")))
                 (when buffer (tuatara.buffer:kill-buffer buffer)))
               (let* ((tuatara.defaults:*config-file* file)
                      (frame (run-keys "" :text "abc" :width 160)))
                 (values (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*")) frame))))
        (true (cl-ppcre:scan "(?m)  Read .*init\\.lisp in \\d+\\.\\d ms$" (messages-after "(+ 1 2)")))
        (multiple-value-bind (said frame) (messages-after "(error \"a mistake\")")
          (true (cl-ppcre:scan "(?m)  Read .*init\\.lisp in \\d+\\.\\d ms$" said) "~a" said)
          (true (tuatara.frontend.fake:fake-frame-showing frame "line 1" "a mistake")))))))

(define-test (config init-file-read-past-running-out-of-stack)
  ;; a form that recurses without end is said with its line, like any failing form, and the forms after it
  ;; are read
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir)))
      (alexandria:write-string-into-file
       (format nil "(defun init-test-deep (n) (+ 1 (init-test-deep n)))~%(init-test-deep 1)~%~
                    (setf (symbol-value 'tuatara-user::*init-test-mark*) :after)~%")
       file)
      (unwind-protect
           (let ((tuatara.defaults::*init-file-outcome* :read) (*package* (find-package :tuatara-user)))
             (with-messages-said (said)
               (tuatara.defaults::read-init-file file)
               (true (search "line 2" (said)) "~a" (said)))
             (is eq :after (symbol-value 'tuatara-user::*init-test-mark*))
             (true (consp tuatara.defaults::*init-file-outcome*)))
        (makunbound 'tuatara-user::*init-test-mark*)
        (let ((deep (find-symbol "INIT-TEST-DEEP" :tuatara-user)))
          (when deep (fmakunbound deep) (unintern deep :tuatara-user)))))))

(define-test (config init-file-atoms-at-top-level)
  ;; a string, a number or a dotted pair at the top of the init file evaluates as itself, no error said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "init.lisp" dir)))
      (alexandria:write-string-into-file (format nil "\"Keys\"~%5~%:mark~%'(a . b)~%") file)
      (let ((tuatara.defaults::*init-file-outcome* :read) (*package* (find-package :tuatara-user)))
        (with-messages-said (said)
          (tuatara.defaults::read-init-file file)
          (false (search "Error in" (said)) "~a" (said)))
        (is eq :read tuatara.defaults::*init-file-outcome*)))))

(define-test (config config-home-with-wild-characters)
  ;; a configuration directory whose name holds [ and * is taken as it is written
  (with-test-directory (directory)
    (let* ((home (tuatara.io:path-join directory "a[b]*/"))
           (init (tuatara.io:path-join home "tuatara/init.lisp")))
      (with-environment-variable ("XDG_CONFIG_HOME" home)
        (is string= init (tuatara.defaults::config-path "init.lisp"))
        (let ((tuatara.defaults:*config-file* nil))
          (is string= init (tuatara.io:native (tuatara.defaults::config-file))))))))

(define-test (config label-goes-with-its-command)
  ;; a labelled key given another command loses the label; the same command again, or a label given first, keeps it
  (let ((map (tuatara.command:make-keymap :name "labels")) (h (first (tuatara.frontend:parse-key-sequence "h"))))
    (flet ((label () (tuatara.command:key-label map h)))
      (tuatara.command:set-key-label map "h" "undo it")
      (tuatara.command:define-key map "h" 'undo)
      (is equal "undo it" (label))
      (tuatara.command:define-key map "h" 'undo)
      (is equal "undo it" (label))
      (tuatara.command:define-key map "h" 'redo)
      (is equal nil (label))
      (tuatara.command:set-key-label map "h" "redo it")
      (tuatara.command:define-key map "h x" 'undo)
      (is equal nil (label)))))

;;; An init file that cannot be read, or takes long

(defun joined-words (text)
  "TEXT with every run of blanks one space, so that filled words are found."
  (cl-ppcre:regex-replace-all "\\s+" text " "))

(defmacro report-says ((text) &rest words)
  "Check that TEXT, a report, holds each of WORDS, in their order, however it is filled."
  (let ((joined (gensym)) (at (gensym)) (word (gensym)))
    `(let ((,joined (joined-words ,text)) (,at 0))
       (dolist (,word (list ,@words))
         (let ((found (search ,word ,joined :start2 ,at)))
           (true found "no ~s, or not in its place, in ~a" ,word ,joined)
           (when found (setf ,at found)))))))

(defparameter *not-known-words*
  "Your evidence directories are not known: NOTHING is treated as evidence in this session. Proceed with caution."
  "What the report says in capitals when the evidence directories are not known.")

(defun init-session-said (home keys &key pending (width 200))
  "Run a session typing KEYS whose configuration directory is HOME, the init
file there its own; three values: what was said, the text the session left,
and the frontend, WIDTH columns wide. PENDING is the frontend's, a function
telling whether keys wait. The buffer telling what went wrong with the init file
is left out, so that KEYS reach the text (INIT-REPORT-SHOWN shows it)."
  (with-environment-variable ("XDG_CONFIG_HOME" (namestring home))
    (let ((tuatara.defaults:*config-file* nil)
          (f (tuatara.frontend.fake:make-fake-frontend :width width :height 10)))
      (when pending (setf (tuatara.frontend.fake::fake-pending f) pending))
      (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
        (when scratch (tuatara.buffer:kill-buffer scratch)))
      (tuatara.buffer:make-buffer "*scratch*" :text "")
      (queue-test-keys f keys)
      (with-messages-said (said)
        (with-functions-replaced ((tuatara.defaults::show-init-file-report (constantly nil)))
          (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                      :buffer (tuatara.buffer:find-buffer "*scratch*"))))
            (values (said) (session-text editor) f)))))))

(defmacro with-init-home ((home init) &body body)
  "Run BODY with HOME a new configuration directory and INIT the native name of
the init file in it, not made, its directory made; the session's trace of
an init file not read forgotten after, and the tabs the starter init file sets
for some modes taken back."
  (let ((dir (gensym "DIR")) (tabs (gensym "TABS")))
    `(with-test-directory (,dir)
       (let* ((,home (ensure-directories-exist (merge-pathnames "config/tuatara/" ,dir)))
              (,init (tuatara.io:path-join ,home "init.lisp"))
              (,home (merge-pathnames "config/" ,dir))
              (,tabs tuatara-user:*indent-with-tabs-modes*))
         (unwind-protect (progn ,@body)
           (setf tuatara.defaults::*init-file-stop* nil
                 tuatara-user:*indent-with-tabs-modes* ,tabs))))))

(define-test (config init-file-that-cannot-be-read-is-said)
  ;; whatever keeps the init file from being read, the editor starts, types, and says that it was not read and
  ;; why; nothing is written there, and no package counts as unused
  (flet ((starts-saying (what home &rest words)
           (multiple-value-bind (said text) (init-session-said home "i a b")
             (is string= "ab" text "~a: ~a" what text)
             (dolist (word (list* "Your init file was not read: " words))
               (true (search word said) "~a: no ~s in ~a" what word said))
             (is eq :unread (car (alexandria:ensure-list tuatara.defaults::*init-file-outcome*)) what)
             (true (consp tuatara.defaults::*init-file-stop*) what))))
    (with-init-home (home init)
      (put-file init "(setf *tab-width* 3)")
      (sb-posix:chmod init 0)
      (starts-saying "no leave to read it" home "ermission denied")
      (sb-posix:chmod init #o600)
      (is string= "(setf *tab-width* 3)" (uiop:read-file-string init)))
    (with-init-home (home init)
      (put-file init "(setf *tab-width* 3)")
      (let ((directory (tuatara.io:parent-path init)))
        (sb-posix:chmod directory 0)
        (unwind-protect (starts-saying "no leave to look in its directory" home "ermission denied")
          (sb-posix:chmod directory #o700))))
    (with-init-home (home init)
      (sb-posix:mkdir init #o700)
      (starts-saying "a directory" home "directory")
      (is eq :directory (tuatara.io:path-kind init)))
    (with-init-home (home init)
      (sb-posix:mkfifo init #o600)
      (starts-saying "a named pipe" home))
    (with-init-home (home init)
      (sb-posix:symlink "/nonexistent/dotfiles/init.lisp" init)
      (starts-saying "a link to nothing" home "it is a link to /nonexistent/dotfiles/init.lisp")
      (is string= "/nonexistent/dotfiles/init.lisp" (sb-posix:readlink init)))
    (with-init-home (home init)
      (sb-posix:symlink "init.lisp" init)
      (starts-saying "a loop of links" home "it is a link to init.lisp" "links"))))

(define-test (config init-file-not-utf-8-is-said)
  ;; an init file in another encoding is read as far as it can be, the first line that is not UTF-8 said; a
  ;; byte-order mark before its first form is no part of it
  (with-init-home (home init)
    (flet ((read-with (octets)
             (with-open-file (out init :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
               (write-sequence octets out))
             (init-session-said home "")))
      (unwind-protect
           (let ((form (tuatara.text:string-octets
                        "(setf (symbol-value 'tuatara-user::*init-test-mark*) :read)")))
             (let ((said (read-with (concatenate 'vector (tuatara.text:string-octets (format nil ";; one~%;; f"))
                                                 #(#xF6) #(10) form))))
               (true (search "line 2: it is not UTF-8 text there" said) "~a" said))
             (is eq :read (symbol-value 'tuatara-user::*init-test-mark*))
             (makunbound 'tuatara-user::*init-test-mark*)
             (let ((said (read-with (concatenate 'vector #(#xEF #xBB #xBF) form))))
               (false (search "Error in" said) "~a" said))
             (is eq :read (symbol-value 'tuatara-user::*init-test-mark*))
             ;; UTF-16, as some editors elsewhere save
             (true (search "line 1: it is not UTF-8 text there"
                           (read-with (concatenate 'vector #(#xFF #xFE)
                                                   (loop for o across form collect o collect 0))))))
        (makunbound 'tuatara-user::*init-test-mark*)))))

(defun init-forms-run (home init forms &key (quits 0) (after 1))
  "Write FORMS, a string, to INIT, the init file of HOME, and run a session with
it, a form named once it takes half a second; QUITS times \\`C-g' is typed AFTER
seconds after the start. Three values: what was said, the text the session
left, and the frontend."
  (put-file init forms)
  (let ((patience tuatara.defaults::*init-form-patience*) (left quits) (began (get-internal-real-time)))
    (unwind-protect
         (progn
           (setf tuatara.defaults::*init-form-patience* 1/2)
           (init-session-said home (format nil "~{~a ~}i a" (make-list quits :initial-element "C-g"))
                              :pending (lambda (f)
                                         (declare (ignore f))
                                         (and (plusp left) (> (tuatara.runtime:seconds-since began) after)
                                              (decf left)
                                              t))))
      (setf tuatara.defaults::*init-form-patience* patience))))

(defmacro with-init-marks ((&rest marks) &body body)
  "Run BODY, in which an init file sets the variables of TUATARA-USER named by
MARKS, which have no value before nor after it."
  `(unwind-protect (progn ,@body)
     (mapc #'makunbound '(,@marks))))

(define-test (config init-file-form-without-end)
  ;; a form that never ends is said once it takes long, and C-g gives it up: the forms after it are read
  (with-init-home (home init)
    (with-init-marks (tuatara-user::*init-test-mark*)
      (multiple-value-bind (said text f)
          (init-forms-run home init ";; a form without end
(loop)
(setf (symbol-value '*init-test-mark*) :after)"
                          :quits 1)
        (is string= "a" text)
        (true (search "line 2, is taking long: C-g gives that line up" said) "~a" said)
        (true (search "line 2: it was given up with C-g" said) "~a" said)
        (true (tuatara.frontend.fake:fake-frame-showing f "line 2, is taking long"))
        (is eq :after (symbol-value 'tuatara-user::*init-test-mark*))))))

(define-test (config init-file-form-slow-to-read)
  ;; a form that runs code as it is read is given up as any other: that code is not run again, and the forms
  ;; after it are read
  (with-init-home (home init)
    (with-init-marks (tuatara-user::*init-test-mark* tuatara-user::*init-test-runs*)
      (let ((said (init-forms-run home init "(setf (symbol-value '*init-test-runs*) 0)
(list #.(progn (incf (symbol-value '*init-test-runs*)) (loop)) \")\")
(setf (symbol-value '*init-test-mark*) :after)" :quits 1)))
        (true (search "line 2: it was given up with C-g" said) "~a" said)
        (false (search "was not read past" said) "~a" said)
        (is eql 1 (symbol-value 'tuatara-user::*init-test-runs*))
        (true (boundp 'tuatara-user::*init-test-mark*))))))

(define-test (config init-file-quits-give-up-one-form)
  ;; C-g typed twice, or before a form was named, gives up no form but the one named
  (with-init-home (home init)
    (with-init-marks (tuatara-user::*init-test-mark*)
      (let ((slow (format nil "(let ((end (+ (get-internal-real-time) (* 3/2 internal-time-units-per-second))))
  (loop until (> (get-internal-real-time) end)) (setf (symbol-value '*init-test-mark*) :whole))~%")))
        (let ((said (init-forms-run home init (format nil "(loop)~%~a" slow) :quits 2)))
          (true (search "line 1: it was given up with C-g" said) "~a" said)
          (true (search "line 2, is taking long" said) "~a" said)
          (true (boundp 'tuatara-user::*init-test-mark*) "typed twice: ~a" said))
        (makunbound 'tuatara-user::*init-test-mark*)
        (let ((said (init-forms-run home init slow :quits 1 :after 0)))
          (true (boundp 'tuatara-user::*init-test-mark*) "typed before: ~a" said))))))

(define-test (config init-file-form-not-left-in-c)
  ;; C-g never leaves a C function in the middle, whose locks would stay locked: the form goes on until Lisp runs,
  ;; named all the same, and said to be out of reach once it stays so
  (with-init-home (home init)
    (with-init-marks (tuatara-user::*init-test-mark*)
      (let ((seconds tuatara.defaults::*init-form-stuck-seconds*))
        (unwind-protect
             (progn
               (setf tuatara.defaults::*init-form-stuck-seconds* 1/2)
               (multiple-value-bind (said text f)
                   (init-forms-run home init "(progn (sleep 2) (setf (symbol-value '*init-test-mark*) :whole))"
                                   :quits 1 :after 1/2)
                 (declare (ignore text))
                 (true (tuatara.frontend.fake:fake-frame-showing f "line 1, is taking long"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Line 1 cannot be given up yet" "tuatara -Q"))
                 (true (boundp 'tuatara-user::*init-test-mark*) "~a" said)))
          (setf tuatara.defaults::*init-form-stuck-seconds* seconds))))))

(define-test (config init-file-form-waiting-given-up)
  ;; a form that waits for a program, nearly always inside the system's call, is named and given up all the same
  (with-init-home (home init)
    (with-init-marks (tuatara-user::*init-test-mark*)
      (let ((said (init-forms-run home init "(progn (sb-ext:run-program \"/usr/bin/sleep\" '(\"6\"))
  (setf (symbol-value '*init-test-mark*) :whole))" :quits 1)))
        (true (search "line 1: it was given up with C-g" said) "~a" said)
        (false (boundp 'tuatara-user::*init-test-mark*))))))

(define-test (config init-file-form-that-reads-forms)
  ;; a form that reads forms of its own is still watched after them
  (with-init-home (home init)
    (with-init-marks (tuatara-user::*init-test-mark*)
      (let ((said (init-forms-run home init
                                  "(let ((end (+ (get-internal-real-time) (* 4 internal-time-units-per-second))))
  (tuatara.defaults::map-text-forms \"1 2\" #'list)
  (loop until (> (get-internal-real-time) end))
  (setf (symbol-value '*init-test-mark*) :whole))" :quits 1)))
        (true (search "line 1: it was given up with C-g" said) "~a" said)
        (false (boundp 'tuatara-user::*init-test-mark*))))))

(define-test (config init-file-trouble-stays-in-sight)
  ;; at 80 columns why the init file was not read is on the echo row whole, and once a key has cleared it the mode
  ;; line still says that it was not read; *Messages* says what is not known
  (with-init-home (home init)
    (flet ((shows (forms mode sign echoed &rest words)
             (put-file init forms)
             (sb-posix:chmod init mode)
             (multiple-value-bind (said text f) (init-session-said home "i a b" :width 80)
               (sb-posix:chmod init #o600)
               (is string= "ab" text)
               (true (tuatara.frontend.fake:fake-frame-showing f echoed) "~a: not on the echo row" echoed)
               (true (search sign (tuatara.frontend.fake:fake-screen-across-rows
                                   (first (tuatara.frontend.fake::fake-history f))))
                     "~a: not on the mode line at the end" sign)
               (dolist (word words) (true (search word said) "no ~s in ~a" word said)))))
      (shows "(setf *tab-width* 3)" 0 "Init file not read"
             "Init file not read (C-h e): Permission denied; evidence directories not known"
             "Permission denied. None of the settings in " "evidence directories are not known"
             "nor untrusted directories it adds")
      (shows (format nil "(list 1)~%(setf *evidence-directories* '(\"/x/\")") #o600 "Init file not read to its end"
             "Init file read to line 2 only (C-h e): "
             "not read past line 2: evidence directories and untrusted directories set from there on are not known")
      (shows (format nil "(list 1)~%(setf *evidence-directories* (car 1))") #o600 "Init file: a line failed"
             "Init file, line 2 (C-h e): " "The evidence directories and untrusted directories line 2")
      (put-file init "(list 1)")
      (false (tuatara.frontend.fake:fake-frame-showing (nth-value 2 (init-session-said home "i a")) "Init file")))))

(defun starter-with-evidence (form)
  "The starter init file, FORM, a string, standing where it has the evidence
directories, inside the starter's block of settings, in place of the comment."
  (let* ((starter tuatara.defaults::*starter-config*)
         (at (search ";; (setf *evidence-directories*" starter))
         (end (search (string #\Newline) starter :start2 (search ":then \"evidence\")))" starter :start2 at))))
    (concatenate 'string (subseq starter 0 at) form (subseq starter end))))

(define-test (config init-file-failures-inside-a-block)
  ;; whatever keeps the evidence directories from being set where the starter init file has them, inside a
  ;; load-package, is a failure of the init file: on the mode line, for self-check, and known not to be known
  (with-init-home (home init)
    (flet ((shows (form outcome known &rest words)
             (let* ((old tuatara-user:*evidence-directories*)
                    (quits (if (search "(loop)" form) 1 0)))
               (unwind-protect
                    (multiple-value-bind (said text f)
                        (init-forms-run home init (starter-with-evidence form) :quits quits)
                      (declare (ignore text))
                      (is eq outcome (car (alexandria:ensure-list tuatara.defaults::*init-file-outcome*)) form)
                      (is eq known (tuatara.defaults::directories-known-p) form)
                      (is eq (not (eq outcome :read))
                          (and (search " Init file" (tuatara.frontend.fake:fake-screen-across-rows
                                                     (first (tuatara.frontend.fake::fake-history f))))
                               t)
                          "the sign for ~a" form)
                      (dolist (word words)
                        (true (search word said) "~a: no ~s in ~a" form word said)
                        (true (search word (tuatara.defaults::init-file-trouble)) "~a: no ~s for self-check" form
                              word)))
                 (setf tuatara-user:*evidence-directories* old)))))
      (shows "" :read t)
      (shows "(setf *evidence-directories* '(\"/no-such-cases/\"))" :read t)
      (shows "(setf *evidence-directories* (list (no-such-function)))" :error nil "NO-SUCH-FUNCTION")
      (shows "(setf *evidence-directories* \"/no-such-cases/\")" :error nil
             "*evidence-directories* is \"/no-such-cases/\"")
      (shows "(progn (loop) (setf *evidence-directories* '(\"/no-such-cases/\")))" :error nil "given up with C-g")
      (shows "(setf *evidence-directories* '(\"/no-such-cases/\")" :stopped nil "a bracket or a quote is not closed")
      ;; what fails beside it, and cannot set it, is a failure and no more
      (shows "(error \"beside it\") (setf *evidence-directories* '(\"/no-such-cases/\"))" :error t "beside it"))))

(define-test (config init-file-package-that-did-not-load)
  ;; a load-package whose source is not there leaves its :config unrun: a failure of the init file, and evidence
  ;; directories set there are not known, nor while the block has still to run
  (with-init-home (home init)
    (flet ((known (forms)
             ;; what waits for a group of the test's waits no longer after it
             (let ((tuatara.packages::*packages-waiting* '())) (init-forms-run home init forms))
             (tuatara.defaults::directories-known-p)))
      (let ((missing "(load-package \"no-such-pack\" :source \"/no-such-directory/\" :config ~a)"))
        (false (known (format nil missing "(setf *evidence-directories* '(\"/no-such-cases/\"))")))
        (true (search "is not there" (tuatara.defaults::init-file-trouble)))
        (true (known (format nil missing "(setf *tab-width* 3)")))
        (is eq :error (car (alexandria:ensure-list tuatara.defaults::*init-file-outcome*))))
      (false (known "(load-package \"some-group\" :after \"another-group\"
  :config (setf *evidence-directories* '(\"/no-such-cases/\")))"))
      (false (known "(defun no-such-settings () (car 1)) (no-such-settings)"))
      (true (known "(bind-key \"C-c u\" 'no-such-command)")))
    ;; a file that cannot be read tells nothing of them
    (put-file init "(list 1)")
    (sb-posix:chmod init 0)
    (init-session-said home "")
    (sb-posix:chmod init #o600)
    (false (tuatara.defaults::directories-known-p))))

(define-test (config init-file-words-without-the-stream)
  ;; why the reading stopped is said without Lisp's own words for the text it reads, on one line
  (with-init-home (home init)
    (dolist (forms '("(list 1))" "(list no-such-package:thing)"))
      (let ((said (init-forms-run home init forms)))
        (true (search "Error in" said))
        (false (search "Stream:" said) "~a" said)
        (false (search "^J" said) "~a" said)
        (false (search "STREAM" (tuatara.defaults::init-file-trouble)))))))

(define-test (config init-file-mended-with-a-cache-directory-chosen)
  ;; while an evidence entry cannot be read nothing is written in the cache directory you chose either; the init
  ;; file is still opened, to mend the entry
  (with-init-home (home init)
    (put-file init "(list 1)")
    (let ((cache tuatara-user:*cache-directory*) (tuatara.defaults:*config-file* init))
      (unwind-protect
           (with-evidence-directories ('("seized/evidence/"))
             (setf tuatara-user:*cache-directory* (ensure-directories-exist (merge-pathnames "chosen-cache/" home)))
             (fail (tuatara.io:cache-directory) 'tuatara.io:writing-refused)
             (false (tuatara.defaults::untrusted-cache-p init))
             (true (tuatara.defaults::untrusted-cache-p
                    (format nil "~a~aa.txt" (tuatara.io:native tuatara-user:*cache-directory*)
                            (first tuatara.defaults::*untrusted-cache*)))))
        (setf tuatara-user:*cache-directory* cache)))))

(define-test (config init-file-on-a-drive-that-does-not-answer)
  ;; the init file on a server that does not answer is never looked at by the editor itself: the start goes on
  ;; once a program asking there has had its time, and says so
  (with-init-home (home init)
    (put-file init "(setf (symbol-value 'tuatara-user::*init-test-mark*) :read)")
    (let ((slow (merge-pathnames "slow" home)) (seconds tuatara.defaults::*drive-answer-seconds*))
      (put-file slow (format nil "#!/bin/sh~%exec sleep 60~%"))
      (sb-posix:chmod slow #o700)
      (with-mounted-remote (home)
        (unwind-protect
             (progn
               (setf tuatara.defaults::*drive-answer-seconds* 1/2)
               (with-functions-replaced ((tuatara.io:system-program (constantly (namestring slow))))
                 ;; nor is another file of that directory: user-dirs.dirs, for a buffer visiting no file
                 (is equal '(0 0)
                     (multiple-value-list
                      (counting-calls (tuatara.io:download-directory)
                        (nth-value 1 (counting-calls (tuatara.defaults::init-file-text)
                                       (multiple-value-bind (said text) (init-session-said home "i a")
                                         (is string= "a" text)
                                         (true (search "its drive did not answer" said) "~a" said))))))))
               (false (boundp 'tuatara-user::*init-test-mark*))
               (report-says ((tuatara.defaults::init-file-report-text))
                            "exists but could not be read" *not-known-words* "its drive did not answer"
                            "look at the network")
               ;; one that answers is read as any other
               (setf tuatara.defaults::*drive-answer-seconds* seconds)
               (init-session-said home "")
               (is eq :read (symbol-value 'tuatara-user::*init-test-mark*)))
          (setf tuatara.defaults::*drive-answer-seconds* seconds)
          (makunbound 'tuatara-user::*init-test-mark*))))))

(define-test (config init-file-keeps-its-reader-to-itself)
  ;; what an init file changes of Lisp's reader and printer holds to its end, and no longer
  (with-init-home (home init)
    (put-file init "(setf (readtable-case *readtable*) :preserve)
(SETF *READ-BASE* 16 *PRINT-BASE* 2 *PRINT-CASE* :DOWNCASE *PRINT-LENGTH* 1 *READ-EVAL* NIL)
(SETF (SYMBOL-VALUE 'TUATARA-USER::*INIT-TEST-MARK*) 10)
(IN-PACKAGE :CL-USER)")
    (let ((*readtable* (copy-readtable nil)) (*read-base* 10) (*print-base* 10) (*print-case* :upcase)
          (*print-length* nil) (*read-eval* t) (package *package*))
      (unwind-protect
           (let ((said (init-session-said home "")))
             (false (search "Error in" said) "~a" said)
             (is = 16 (symbol-value 'tuatara-user::*init-test-mark*))
             (is eq :upcase (readtable-case *readtable*))
             (is equal '(10 10 :upcase nil t)
                 (list *read-base* *print-base* *print-case* *print-length* *read-eval*))
             (is eq package *package*))
        (makunbound 'tuatara-user::*init-test-mark*)))))

;;; The buffer that tells what went wrong with the init file

(defun init-report-after (home init forms &rest options)
  "The text of the buffer shown in front as a session starts with FORMS in INIT, the
init file of HOME, OPTIONS as INIT-FORMS-RUN takes them, and its name as a second
value."
  (put-file init forms)
  (apply #'init-report-shown home options))

(defun init-report-shown (home &key (quits 0) files)
  "The text of the buffer shown in front as a session starts with the init file of
HOME there, its lines joined; its name, whether it is read-only, and the frontend.
FILES are opened, \\`C-g' typed QUITS times."
  (let ((patience tuatara.defaults::*init-form-patience*) (left quits) (began (get-internal-real-time)))
    (unwind-protect
         (with-environment-variable ("XDG_CONFIG_HOME" (namestring home))
           (setf tuatara.defaults::*init-form-patience* 1/2)
           (let ((tuatara.defaults:*config-file* nil)
                 (tuatara-user:*untrusted-directories*
                   (tuatara.runtime:setting-standard-value 'tuatara-user:*untrusted-directories*))
                 (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 24)))
             (setf (tuatara.frontend.fake::fake-pending f)
                   (lambda (f)
                     (declare (ignore f))
                     (and (plusp left) (> (tuatara.runtime:seconds-since began) 1) (decf left) t)))
             (queue-test-keys f (format nil "~{~a~^ ~}" (make-list quits :initial-element "C-g")))
             (with-messages-said (said)
               (let* ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :files files))
                      (buffer (session-buffer editor)))
                 (values (session-text editor) (tuatara.buffer:buffer-name buffer)
                         (tuatara.buffer:buffer-read-only-p buffer) f editor)))))
      (setf tuatara.defaults::*init-form-patience* patience))))

(define-test (config init-file-report-for-each-failure)
  ;; whatever goes wrong with the init file, a buffer tells of it in front as the editor starts, what happened
  ;; first, then what holds of the evidence directories, why, and what to do; read-only, no line past the column
  (with-init-home (home init)
    (flet ((shown (forms &rest options)
             (multiple-value-bind (text name read-only) (apply #'init-report-after home init forms options)
               (is string= "*Init file*" name)
               (true read-only)
               (false (find-if (lambda (line) (> (length line) 72)) (uiop:split-string text :separator '(#\Newline)))
                      "~a" text)
               text)))
      (report-says ((shown (format nil "(list 1)~%(setf *evidence-directories* (no-such-function 1))")))
                   "was read, but line 2 failed" *not-known-words* "the standard ones" "Why" "Line 2:"
                   "NO-SUCH-FUNCTION" "(setf *evidence-directories* (no-such-function 1))" "What to do"
                   "misspelt name" "start Tuatara again")
      (report-says ((shown (format nil "(car 1)~%(car 2)")))
                   "lines 1, 2 failed" "evidence directories are known: the init file names none" "Line 1:"
                   "LIST (car 1) Line 2:"
                   "put a ; before")
      (report-says ((shown (format nil "(list 1)~%~%(setf *evidence-directories* '(\"/no-such-cases/\")")))
                   "was read only to line 3" *not-known-words*
                   "Directories named as evidence from line 3 on are NOT treated as evidence: files in them can be"
                   "a bracket or a quote is not closed"
                   "(setf *evidence-directories*" "The form that begins on line 3 is never closed")
      (report-says ((shown "(loop)" :quits 1))
                   "line 1 failed" "given up with C-g" "(loop)" "you gave it up")
      (report-says ((shown "(setf *tab-width* :wide)"))
                   "line 1 failed" "evidence directories are known" "a value it does not take")
      (report-says ((shown (starter-with-evidence "(setf *evidence-directories* (list (no-such-function)))")))
                   " failed" *not-known-words* "NO-SUCH-FUNCTION" "config of tuatara"
                   "(setf *evidence-directories* (list (no-such-function)))" "What to do")
      (report-says ((shown "(load-package \"no-such-pack\" :source \"/no-such-directory/\")"))
                   "evidence directories are known" "is not there" "its commands, keys and settings are missing" "mend its :source" "lists it with what went wrong")
      ;; one set before another failed: it holds, and no more is claimed
      (let ((old tuatara-user:*evidence-directories*))
        (unwind-protect
             (let ((text (shown (format nil "(setf *evidence-directories* '(\"/no-such-cases/\"))~%~
                                             (push (car 1) *evidence-directories*)"))))
               (report-says (text) "may not all be known: ONLY those of the 1 entry in force")
               (false (search "NOTHING" text)))
          (setf tuatara-user:*evidence-directories* old)))
      ;; one set before the file ends early: those named further down are said not to count
      (let ((old tuatara-user:*evidence-directories*))
        (unwind-protect
             (report-says ((shown (format nil "(setf *evidence-directories* '(\"/no-such-cases/\"))~%(list 1~%~
                                               (push \"/no-such-other/\" *evidence-directories*)")))
                          "was read only to line 2" "ONLY those of the 1 entry in force"
                          "Directories named as evidence from line 2 on are NOT treated as evidence")
          (setf tuatara-user:*evidence-directories* old)))
      ;; untrusted directories that failed leave the evidence known
      (let ((text (shown "(setf *untrusted-directories* (car 1))")))
        (report-says (text) "evidence directories are known"
                     "Untrusted directories you added are not known; the standard")
        (false (search "NOTHING" text))))))

(define-test (config init-file-report-when-unreadable)
  ;; an init file that cannot be read is told of with its owner and mode and the command that gives leave, for the
  ;; file or the directory that refuses; one that is no UTF-8 with the octet; nothing is said of one not there
  (with-init-home (home init)
    (put-file init "(list 1)")
    (sb-posix:chmod init 0)
    (let ((text (init-report-shown home)))
      (report-says (text) "exists but could not be read" *not-known-words*
                   "Directories it names as evidence are NOT treated as evidence: files in them can be changed."
                   "Why" "Permission denied" "What to do"
                   "belongs to you and has the mode ---------- (0000)")
      (true (search (format nil "chmod u+r ~a" (tuatara.text:shell-quoted init)) text) "~a" text))
    (is = 0 (logand #o777 (sb-posix:stat-mode (sb-posix:stat init))))
    (sb-posix:chmod init #o600)
    (let ((directory (tuatara.io:parent-path init)))
      (sb-posix:chmod directory 0)
      (let ((text (unwind-protect (init-report-shown home) (sb-posix:chmod directory #o700))))
        (true (search "chmod u+x " text) "~a" text)))
    (with-open-file (out init :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence #(59 32 97 10 59 32 #xF6 10) out))
    (report-says ((init-report-shown home)) "line 2 failed" "not UTF-8" "octet 7 of the file")
    (delete-file init)
    (sb-posix:symlink "/nonexistent/init.lisp" init)
    (report-says ((init-report-shown home)) "could not be read" "it is a link to /nonexistent/init.lisp"))
  (with-init-home (home init)
    (put-file init "(list 1)")
    (false (string= "*Init file*" (nth-value 1 (init-report-shown home)))))
  (with-init-home (home init)
    ;; none there: a starter is written, and no report shown
    (false (string= "*Init file*" (nth-value 1 (init-report-shown home))))
    (true (tuatara.io:path-kind init))))

(define-test (config init-file-report-in-front)
  ;; the report stands in front of the file named on the command line, which is opened behind it: q shows that, RET
  ;; opens the init file at the line that failed; and it is shown once
  (with-init-home (home init)
    (put-file init (format nil "(list 1)~%(car 2)~%(list 3)"))
    (let ((other (tuatara.io:native (merge-pathnames "other.txt" home))))
      (put-file other "kea")
      (flet ((after (keys)
               (with-environment-variable ("XDG_CONFIG_HOME" (namestring home))
                 (let ((tuatara.defaults:*config-file* nil)
                       (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 24)))
                   (queue-test-keys f keys)
                   (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :files (list other))))))
        (let ((editor (after "")))
          (is string= "*Init file*" (tuatara.buffer:buffer-name (session-buffer editor)))
          (true (tuatara.buffer:find-buffer "other.txt")))
        (is string= "kea" (session-text (after "q")))
        (let ((editor (after "RET")))
          (is string= "init.lisp" (tuatara.buffer:buffer-name (session-buffer editor)))
          (is = 9 (session-point editor)))
        (is = 1 (length (tuatara.command:editor-windows (after ""))))))))

(define-test (config init-file-report-shows-codes)
  ;; what the init file holds shows as text, control characters and those that turn text as codes, and no key's mark
  ;; in it is read as a key
  (with-init-home (home init)
    (let ((text (init-report-after home init (format nil "(error \"a~ab~ac~ad\")" (code-char 27) (code-char #x202E)
                                                     (code-char #xFDD0)))))
      (dolist (code (list 27 #x202E #xFDD0)) (false (find (code-char code) text) "~x" code))
      (report-says (text) "a^[b<202E>c<FDD0>d"))))

(define-test (config init-file-report-of-an-evidence-entry)
  ;; an entry of the evidence directories that cannot be read: the init file was read, every file counts as
  ;; evidence, and the report says so
  (with-init-home (home init)
    (let ((old tuatara-user:*evidence-directories*))
      (unwind-protect
           (let ((text (init-report-after home init "(setf *evidence-directories* '(\"seized/evidence/\"))")))
             (report-says (text) "was read, but an entry of *evidence-directories* in it cannot be read"
                          "EVERY file counts as evidence" "is not a path from the root" "Mend the entry")
             (false (search "NOTHING" text)))
        (setf tuatara-user:*evidence-directories* old)))))

(define-test (config init-file-report-says-evidence-unread)
  ;; the mode line of *Init file* itself says that the evidence setting is unread, as every file's does
  (with-init-home (home init)
    (let ((old tuatara-user:*evidence-directories*))
      (flet ((sign-p (forms)
               (init-report-after home init forms)
               (let ((buffer (tuatara.buffer:find-buffer "*Init file*")))
                 (search "Evidence: setting unread"
                         (or (first (tuatara.defaults::evidence-mode-line nil buffer)) "")))))
        (unwind-protect
             (progn (true (sign-p "(setf *evidence-directories* '(\"seized/evidence/\"))"))
                    (false (sign-p "(setf *evidence-directories* '()) (car 1)")))
          (setf tuatara-user:*evidence-directories* old))))))

(defun init-file-session (home steps)
  "Run STEPS (AUTO-SAVE-SESSION) with the init file of HOME, a configuration
directory; the frontend and the editor."
  (with-environment-variable ("XDG_CONFIG_HOME" (namestring home))
    (let ((tuatara.defaults:*config-file* nil))
      (auto-save-session steps :width 240))))

(defun init-file-state ()
  "How the reading of the init file went, as one keyword, and whether the evidence directories are known."
  (list (car (alexandria:ensure-list tuatara.defaults::*init-file-outcome*))
        (tuatara.defaults::directories-known-p)))

(define-test (config init-file-mark-goes-with-the-key-in)
  ;; the init file's one package refused for want of the key, the key imported, the package loaded: nothing is
  ;; wrong with the init file any more, on the mode line and for the evidence directories the block sets
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-tuatara-editor-repository (dir '("pkgv") address)
        (with-carried-key (dir print keys)
          (with-init-home (home init)
            (let ((tuatara-user:*package-ask-before-loading* nil) (evidence tuatara-user:*evidence-directories*)
                  (refused nil))
              (let ((*trust-gnupg-home* keys)) (trust-version dir "one" :gpg print))
              (put-file init (format nil "(load-package \"pkgv\" :source ~s :version \"latest\"~% :config ~
                                          (setf *evidence-directories* '(\"/no-such-cases/\")))~%" (address "pkgv")))
              (unwind-protect
                   (let ((f (init-file-session
                             home (list (list :until #'import-question-shown)
                                        (list :until (lambda () (setf refused (init-file-state)) t))
                                        "y"
                                        (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))))))
                     (is equal '(:error nil) refused)
                     (is equal '(:read t) (init-file-state))
                     (false tuatara.defaults::*init-file-stop*)
                     (is equal '() tuatara.defaults::*init-file-failures*)
                     (is equal '("/no-such-cases/") tuatara-user:*evidence-directories*)
                     (true (tuatara.frontend.fake:fake-frame-showing f "Init file: a line failed"))
                     (false (search "a line failed" (tuatara.frontend.fake:fake-screen-across-rows
                                                     (first (tuatara.frontend.fake::fake-history f))))))
                (setf tuatara-user:*evidence-directories* evidence))))))))

(define-test (config init-file-failures-left-once-a-package-loads)
  ;; a package whose directory was not there loads once it is: only that failure goes, the first one left told in
  ;; its place, in the buffer telling of it too; one of its :config, and where the reading stopped, stays, as when
  ;; more failed than are kept
  (let ((most tuatara.defaults::*init-file-failures-most*) (evidence tuatara-user:*evidence-directories*))
    (loop for (forms config before after line words kept)
            in '(("" "(list 1)" (:error t) (:read t) nil "is mended")
                 ("(error \"kea\")" "(list 1)" (:error t) (:error t) 2 "kea")
                 ("" "(error \"kea\")" (:error t) (:error t) 1 "kea")
                 ("" "(setf *evidence-directories* '(\"/no-such-cases/\"))" (:error nil) (:read t) nil "is mended")
                 ("" "(setf *evidence-directories* (no-such-kiwi))" (:error nil) (:error nil) 1 "NO-SUCH-KIWI")
                 ("(setf *evidence-directories* (no-such-kiwi))" "(list 1)" (:error nil) (:error nil) 2 "NO-SUCH-KIWI")
                 ("(list 1" "(list 1)" (:stopped nil) (:stopped nil) 2 "is not closed")
                 ("(car 1)" "(list 1)" (:error t) (:error t) 1 "is not there" 1))
          do (with-trust-repository (dir where)
               (with-init-home (home init)
                 (let ((tuatara-user:*package-ask-before-loading* nil) (start nil)
                       (source (namestring (merge-pathnames "later/" dir))))
                   (put-file init (format nil "(load-package \"pkgv\" :source ~s :config ~a)~%~a" source config forms))
                   (unwind-protect
                        (progn
                          (setf tuatara.defaults::*init-file-failures-most* (or kept most))
                          (init-file-session
                           home (list (list :until (lambda ()
                                                     (setf start (init-file-state))
                                                     (trust-version dir "one")
                                                     (sb-posix:mkdir source #o700)
                                                     (sb-posix:rename (namestring (merge-pathnames "pkgv" dir))
                                                                      (concatenate 'string source "pkgv"))
                                                     (tuatara.packages::load-packages-again '("pkgv"))
                                                     t))
                                      (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))))
                          (is equal before start "~a ~a" forms config)
                          (is equal after (init-file-state) "~a ~a" forms config)
                          (is eql line (car tuatara.defaults::*init-file-stop*) "~a ~a" forms config)
                          (true (or (null line) (search words (cdr tuatara.defaults::*init-file-stop*)))
                                "~a ~a: ~a" forms config tuatara.defaults::*init-file-stop*)
                          (let ((told (substitute #\Space #\Newline
                                                  (tuatara.buffer:buffer-string
                                                   (tuatara.buffer:find-buffer "*Init file*")))))
                            (true (search words told) "~a ~a: ~a" forms config told))
                          (is = (if line 1 0) (length tuatara.defaults::*init-file-failures*) "~a ~a" forms config))
                     (setf tuatara.defaults::*init-file-failures-most* most
                           tuatara-user:*evidence-directories* evidence))))))))

(defun forget-loaded-pkgv ()
  "Have the package pkgv count as not loaded, as at a new start."
  (makunbound 'tuatara-user::*package-trust-version*)
  (setf tuatara.packages::*loaded-packages* (remove "pkgv" tuatara.packages::*loaded-packages* :test #'string=)
        tuatara.packages::*package-failures* '()))

(define-test (config init-file-directories-that-hang-on-a-package)
  ;; a setting that may run only when a load-package beside it gave its file is not known when it gave NIL, whatever
  ;; wraps the two, at the start and once the package has loaded; one in a form of its own, or in the block, is
  (let ((evidence tuatara-user:*evidence-directories*)
        (setting "(setf *evidence-directories* '(\"/no-such-cases/\"))"))
    (loop for (form known later)
            in '(("(when ~a ~a)" nil nil)
                 ("(if ~a ~a)" nil nil)
                 ("(and ~a ~a)" nil nil)
                 ("(let ((loaded ~a)) (when loaded ~a))" nil nil)
                 ("(progn (when ~a ~a))" nil nil)
                 ("(load-package \"kea-settings\" :config (when ~a ~a))" nil nil)
                 ("(defun kea-cases () ~*~a) (when ~2:*~a (kea-cases))" nil nil)
                 ("~a ~a" t t)
                 ("(progn ~a ~a)" t t)
                 ("(let ((kea-place 1)) (list kea-place) ~a) ~a" t t)
                 ("(when t ~a) ~a" t t))
          do (with-trust-repository (dir where)
               (with-init-home (home init)
                 (let* ((tuatara-user:*package-ask-before-loading* nil) (start nil)
                        (source (namestring (merge-pathnames "later/" dir)))
                        (block (format nil "(load-package \"pkgv\" :source ~s)" source)))
                   (put-file init (format nil form block setting))
                   (unwind-protect
                        (progn
                          (init-file-session
                           home (list (list :until (lambda ()
                                                     (setf start (tuatara.defaults::directories-known-p))
                                                     (trust-version dir "one")
                                                     (sb-posix:mkdir source #o700)
                                                     (sb-posix:rename (namestring (merge-pathnames "pkgv" dir))
                                                                      (concatenate 'string source "pkgv"))
                                                     (let ((*package* (find-package :tuatara-user)))
                                                       (eval (read-from-string block)))
                                                     t))
                                      (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))))
                          (is eq known start "~a" form)
                          (is eq later (tuatara.defaults::directories-known-p) "~a" form)
                          (is eq known (equal '("/no-such-cases/") tuatara-user:*evidence-directories*) "~a" form)
                          ;; there from the start, it loads as the file is read, and what hangs on it runs
                          (forget-loaded-pkgv)
                          (init-file-session home (list (list :until (lambda () (packages-settled-p)))))
                          (true (tuatara.defaults::directories-known-p) "~a, loaded at once" form)
                          (is equal '("/no-such-cases/") tuatara-user:*evidence-directories* "~a" form))
                     (when (fboundp 'tuatara-user::kea-cases) (fmakunbound 'tuatara-user::kea-cases))
                     (setf tuatara-user:*evidence-directories* evidence))))))))

(define-test (config init-file-misspelt-settings)
  ;; a name given a value as if it were a setting is told with its line, and the setting it may be; a variable of
  ;; one's own, a package's setting named before the package loads, and what a form binds itself are not
  (with-init-home (home init)
    (let ((old tuatara-user:*tab-width*))
      (unwind-protect
           (with-init-marks (tuatara-user::*tab-widht* tuatara-user::*no-such-thing-at-all* tuatara-user::*kea-colour*
                             tuatara-user::*own-of-mine* tuatara-user::*first-own* tuatara-user::plain-name)
             (let ((text (init-report-after home init
                                            (format nil "(list 1)~%(progn (setf *tab-width* 3~%  *tab-widht* 4))~%~
                                                         (setq *no-such-thing-at-all* 1)"))))
               (report-says (text) "lines 2, 4 failed" "*tab-widht* is no setting: did you mean *tab-width*?"
                            "*no-such-thing-at-all* is no setting" "look for a misspelt name")
               (is = 3 tuatara-user:*tab-width*))
             (init-report-after home init "(load-package \"kea\" :disabled t) (setf *kea-colour* 1)
(defvar *own-of-mine*) (setf *own-of-mine* 2) (setf *first-own* 2) (defparameter *first-own* 3)
(let ((*print-base* 10)) (setf *print-base* 8)) (setf plain-name 2)")
             (is eq :read tuatara.defaults::*init-file-outcome*))
        (setf tuatara-user:*tab-width* old)))))

(define-test (config init-file-report-in-a-terminal)
  ;; the same words for a terminal, the keys in them unmarked
  (with-init-home (home init)
    (let ((text (init-report-after home init "(car 1)")))
      (is string= text (with-output-to-string (out) (tuatara.defaults:write-init-file-report out)))
      (init-report-after home init "(list 1)")
      (is string= "" (with-output-to-string (out) (tuatara.defaults:write-init-file-report out))))))

(define-test (config init-file-trouble-one-sentence)
  ;; a reason that ends in a full stop is not followed by "; ", and the key stands before it
  (dolist (kind '(:unread :stopped :error))
    (let ((tuatara.defaults::*init-file-outcome* (list kind))
          (tuatara.defaults::*init-file-stop* (cons 2 "The function NO-SUCH is undefined.")))
      (let ((words (tuatara.defaults::init-file-trouble-echoed)))
        (true (search "undefined; " words) "~a" words)
        (true (< (search "(C-h e)" words) (search "NO-SUCH" words)) "~a" words)))))
