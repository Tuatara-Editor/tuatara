;;;; lisp/setup.lisp --- Installing the defaults into an editor.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defparameter *global-bindings*
  '(("C-x C-f" find-file) ("C-x C-s" save-buffer)
    ("C-x s" save-some-buffers)
    ("C-x C-w" write-file)
    ("C-x C-c" save-buffers-kill-editor) ("C-x C-d" daemon-quit)
    ("C-x C-q" read-only-mode)
    ("C-x C-r" find-recent-file) ("C-x x b" switch-other-buffer)
    ("C-x x n" narrow-to-region) ("C-x x s" narrow-to-section) ("C-x x w" widen)
    ("C-x j" jobs-manager) ("C-x J" stop-job)
    ;; windows swapped, rotated and turned, beside the C-x 0 1 2 3 o ^ { } + - keys
    ("C-x w h" swap-window-left)
    ("C-x w j" swap-window-below)
    ("C-x w k" swap-window-above)
    ("C-x w l" swap-window-right)
    ("C-x w x" window-swap-states)
    ("C-x w r" rotate-windows)
    ("C-x w R" rotate-windows-back)
    ("C-x w t" transpose-window-layout)
    ("C-x w ." rotate-window-layout-clockwise) ("C-x w ," rotate-window-layout-anticlockwise)
    ;; notes with formatted names, the journal and the calendar
    ("C-x n f" find-file-formatted)
    ("C-x n o" open-file-formatted)
    ("C-x n n" new-file-formatted)
    ("C-x n g" search-in-formatted)
    ("C-x n r" rename-formatted) ("C-x n k" rename-formatted-keywords) ("C-x n l" match-formatted-files-link)
    ("C-x n j" journal-new-or-existing-entry)
    ("C-x n a" calendar)
    ("C-x n A" calendar-here)
    ("C-x n e" new-empty-buffer)
    ;; Org's agenda, capture and links and the clock, from any buffer
    ("C-x a a" org-agenda)
    ("C-x a w" org-agenda-week-view)
    ("C-x a m" org-agenda-month-view)
    ("C-x a y" org-agenda-year-view)
    ("C-x a c" org-capture) ("C-x a l" org-store-link) ("C-x a o" org-clock-out) ("C-x a j" org-clock-goto)
    ;; what the display shows
    ("C-x T h" current-line-mode) ("C-x T c" current-column-mode) ("C-x T l" soft-wrap-mode)
    ("C-x T v" display-fill-column-mode)
    ("C-x T o" centred-text-mode)
    ("C-x T i" invisible-characters-mode)
    ("C-x T p" inline-pictures-mode)
    ("C-x T s" search-toggle-highlight)
    ("C-x T t" toggle-mode-line-tuatara)
    ;; characters and input methods
    ("C-x 8 &" insert-digraph)
    ("C-x 8 ." digraph-input-mode)
    ("C-x 8 -" deactivate-input-method)
    ("C-\\" toggle-input-method)
    ;; keys recorded and played back
    ("C-x (" start-recording-keys) ("C-x )" stop-recording-keys) ("C-x e" play-recorded-keys)
    ("C-x b" switch-to-buffer) ("C-x u" undo)
    ("C-x k" kill-buffer)
    ("M-(" insert-pair)
    ("M-;" comment-dwim)
    ("M-x" execute-extended-command) ("M-:" eval-expression) ("M-g g" goto-line)
    ("C-f" forward-char) ("C-b" backward-char) ("C-n" next-line) ("C-p" previous-line)
    ("<right>" forward-char) ("<left>" backward-char) ("<down>" next-line) ("<up>" previous-line)
    ("C-a" beginning-of-line) ("C-e" end-of-line) ("<home>" beginning-of-line) ("<end>" end-of-line)
    ("M-<" beginning-of-buffer) ("M->" end-of-buffer) ("M-f" forward-word) ("M-b" backward-word)
    ("M-}" forward-paragraph) ("M-{" backward-paragraph) ("M-e" forward-sentence) ("M-a" backward-sentence)
    ("M-@" mark-word) ("M-h" mark-paragraph)
    ("C-v" scroll-up-command) ("M-v" scroll-down-command) ("<next>" scroll-up-command) ("<prior>" scroll-down-command)
    ("C-l" recenter)
    ("RET" newline)
    ("C-j" newline)
    ("TAB" indent-for-tab-command)
    ("C-z TAB" tab-to-tab-stop)
    ("C-q" quoted-insert)
    ("DEL" delete-backward-char)
    ("<delete>" delete-forward-char)
    ("C-d" delete-char) ("C-k" kill-line) ("C-y" yank) ("C-w" kill-region) ("M-w" kill-ring-save)
    ("C-SPC" set-mark-command) ("C-x C-SPC" pop-global-mark) ("C-x C-x" exchange-point-and-mark) ("C-x z" repeat)
    ("C-x r SPC" rectangle-mark-mode) ("C-x r k" kill-rectangle) ("C-x r M-w" copy-rectangle-as-kill)
    ("C-x r d" delete-rectangle) ("C-x r y" yank-rectangle) ("C-x r t" string-rectangle)
    ("C-x r c" clear-rectangle) ("C-x r N" number-rectangle-lines)
    ("C-x r s" register-copy) ("C-x r p" register-point) ("C-x r n" register-number)
    ("C-x r +" register-add) ("C-x r i" register-insert) ("C-x r j" register-jump) ("C-x r l" register-manager)
    ("C-x U" redo) ("C-g" keyboard-quit) ("C-u" universal-argument)
    ("M-^" join-line) ("M-\\" delete-horizontal-space) ("M-SPC" cycle-spacing) ("C-o" open-line)
    ("M-m" back-to-indentation) ("C-x C-o" delete-blank-lines)
    ("C-t" transpose-chars) ("M-t" transpose-words) ("C-x C-t" transpose-lines) ("C-M-t" transpose-sexps)
    ("C-S-<backspace>" kill-whole-line)
    ("M-z" zap-up-to-char)
    ("M-/" expand-word)
    ("C-M-/" complete-word) ("C-z M-/" complete-word)
    ("M-=" count-words)
    ("C-M-f" forward-sexp) ("C-M-b" backward-sexp) ("C-x h" mark-whole-buffer)
    ;; the syntax tree: grow, shrink and step the selection (the keys of C-z m select by it)
    ("M-o" expand-selection) ("M-i" shrink-selection) ("M-n" select-next-sibling) ("M-p" select-previous-sibling)
    ("C-M-n" forward-list) ("C-M-p" backward-list) ("C-M-u" backward-up-list) ("C-M-d" down-list)
    ("C-M-a" beginning-of-defun) ("C-M-e" end-of-defun) ("C-M-SPC" mark-sexp) ("C-M-@" mark-sexp)
    ("C-M-DEL" backward-kill-sexp)
    ("C-s" regex-search-forward) ("C-r" regex-search-backward)
    ("C-x / s" search-filter-regex) ("C-x / l" search-filter-list) ("C-x / r" search-filter-remove-all)
    ("C-x / f" search-filter-show-records) ("C-x / h" search-filter-hide-records)
    ("C-x / H" selected-filter-hide-records) ("C-x / k" list-keep-records) ("C-x / d" list-delete-records)
    ("C-x / t" list-toggle-header) ("C-x / L" list-toggle-header-lock)
    ("C-M-s" literal-search-forward)
    ("C-M-r" literal-search-backward)
    ("M-%" query-replace)
    ("M-s g" search-in-files) ("M-s l" search-look-alikes) ("M-q" fill-paragraph) ("C-M-\\" indent-region)
    ("C-x f" set-fill-column) ("C-x i" insert-formatted-note-template)
    ("M-u" upcase-word) ("M-l" downcase-word) ("M-c" capitalize-word)
    ("C-x C-u" upcase-region) ("C-x C-l" downcase-region)
    ("<wheel-down>" scroll-by-wheel) ("<wheel-up>" scroll-by-wheel)
    ("<down-mouse-1>" mouse-set-point)
    ("<drag-mouse-1>" mouse-drag-region)
    ("<up-mouse-1>" mouse-release)
    ("<mouse-2>" mouse-yank-primary)
    ("<double-mouse-1>" mouse-select-word) ("<triple-mouse-1>" mouse-select-line))
  "The standard bindings, active in every modal state.")

(defun syntax-highlights-for-window (editor window rows)
  "Syntax colours from the major mode of WINDOW's buffer for ROWS."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (mode-syntax-highlights (buffer-major-mode buffer) buffer rows)))

(defun mode-line-extra-for-buffer (editor buffer)
  "The major mode's addition to the mode line for BUFFER."
  (declare (ignore editor))
  (mode-line-extra (buffer-major-mode buffer) buffer))

(defun mode-marks-point-of-buffer (buffer)
  "True when the major mode of BUFFER marks point in a look of its own."
  (mode-marks-point-p (buffer-major-mode buffer)))

(defun leave-mode-on-kill (buffer)
  "Let BUFFER's major mode release what it attached before the buffer is killed."
  (mode-exit (buffer-major-mode buffer) buffer))

(defun install-modes ()
  "Choose major modes for visited files and let modes colour text and extend
the mode line; bind \\`C-M-i' to complete the word at point in every
programming language's buffers. Idempotent: the hooks are named functions."
  (pushnew 'set-auto-mode tuatara.buffer:*find-file-functions*)
  (pushnew 'leave-mode-on-kill tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'syntax-highlights-for-window *syntax-highlight-functions*)
  (pushnew 'mode-line-extra-for-buffer *mode-line-functions*)
  (pushnew 'mode-marks-point-of-buffer *point-marked-functions*)
  (let ((map (mode-keymap 'prog-mode)))
    ;; C-M-i reaches a terminal as M-TAB
    (define-key map "C-M-i" 'completion-at-point)
    (define-key map "M-TAB" 'completion-at-point)))

(defun keymaps-for-keys ()
  "The keymaps a command's keys named in help and messages are looked for in,
in order: the global keymap, then the NORMAL state's keymap (its leader under
\\`SPC'). A major mode's keys are named only where the text names its keymap
first (\\=\\<buffers-mode>), as they work only in its buffers."
  (list *global-keymap* *tuatara-normal-keymap*))

(defmethod host-key-keymaps ((host defaults-host))
  "The keymaps a command's keys are named from (KEYMAPS-FOR-KEYS), once the
defaults are installed in an editor; before, as the core has them."
  (if *global-keymap* (keymaps-for-keys) (call-next-method)))

(defmethod host-keymap-named ((host defaults-host) name)
  "The keymap called NAME in help and messages: one bind-key names (normal,
leader, minibuffer, popup, as KEYMAP-REGISTRY has them), a variable of the editor's
holding one (*tuatara-normal-keymap*), else a major mode's (buffers-mode); NIL
when there is none."
  (or (cdr (assoc name (keymap-registry) :test (lambda (name key) (string-equal name (symbol-name key)))))
      (loop for package in (editor-packages)
            for symbol = (find-symbol (string-upcase name) package)
            when (and symbol (boundp symbol) (keymap-p (symbol-value symbol)))
              return (symbol-value symbol))
      (let ((mode (find (string-upcase name) (mode-names) :key #'symbol-name :test #'string=)))
        (and mode (mode-keymap mode)))))

(defvar *theme-before-colourless* nil
  "The theme the colourless one (*COLOURLESS-THEME*) stands in for while the
display has fewer than eight colours, put back once it has them again.")

(defun after-init-step (what function)
  "Call FUNCTION, a step of starting the editor that follows the init file's
settings; when it fails, say in *Messages* that WHAT failed and why, and go
on, so that a setting written wrong never stops the editor starting."
  (handling-errors-reported ("~a" what)
      (funcall function)
    (error (e)
      (message "~a failed (check the init file's settings): ~a" what (tuatara.runtime:failure-words e :said t))
      nil)))

(defparameter *global-prefix-labels*
  '(("C-x n" "notes") ("C-x a" "agenda")
    ("C-x T" "toggles")
    ("C-x w" "windows")
    ("C-z" "modal editing keys")
    ("C-x x" "buffers")
    ("C-x 8" "characters")
    ("C-x r" "rectangles and registers")
    ("C-x m" "bookmarks")
    ("C-x p" "project")
    ("C-x 4" "other window")
    ("C-x 5" "other frame")
    ("C-x RET" "input method")
    ("C-x /" "filters")
    ("M-s" "search"))
  "What the key hints call the prefixes of the standard keys.")

;;; C-c in every mode

(defparameter *context-keys-kept-from* '(tuatara.terminal-emulator:terminal-mode)
  "The modes whose keys are not put under \\`C-c': the terminal, where C-c goes to the program.")

(defun leave-context-key-to-program (name)
  "Take away, in the major mode called NAME, the keys of one character its
parent modes put under \\`C-c', so that \\`C-c' there goes to the program it runs."
  (let* ((keymap (mode-keymap name))
         (prefix (and (keymap-parent keymap)
                      (lookup-key (keymap-parent keymap) (tuatara.frontend:parse-key-sequence "C-c")))))
    (when (keymap-p prefix)
      (loop for (spec) in (keymap-entries prefix)
            for key = (tuatara.frontend:key-description spec)
            when (= 1 (length key))
              do (define-key keymap (format nil "C-c ~a" key) :undefined)))))

(defvar *mirrored-keys* (make-hash-table :test 'eq :weakness :key)
  "For each major mode's keymap, what MIRROR-MODE-KEYS has put under \\`C-c' in
it, as a list of (KEY . BINDING), so that it can be brought in line again once
the mode's keys have changed.")

(defun mirrored-key-p (keymap key binding)
  "True when BINDING is under \\`C-c' KEY, a string, for KEYMAP because
MIRROR-MODE-KEYS put it there, in KEYMAP or the nearest of its parents that
binds the key there, and not because the key was bound there itself."
  (let ((specs (tuatara.frontend:parse-key-sequence (format nil "C-c ~a" key))))
    (loop for map = keymap then (keymap-parent map)
          while map
          when (lookup-key map specs :parents nil)
            return (eq binding (cdr (assoc key (gethash map *mirrored-keys*) :test #'string=))))))

(defun mirror-mode-keys (name)
  "Put the keys of one character the major mode called NAME binds itself (a
list's h, r, q) under \\`C-c' too, and take away there those it takes away.
Run again, it follows the keys changed since: one given another command or
none is so under \\`C-c' as well. Those bound under \\`C-c' themselves are left
alone, and so are those taken away there. A parent mode's keys are under its
own \\`C-c', which the mode's falls through to."
  (let* ((keymap (mode-keymap name))
         (inherited (and (keymap-parent keymap) (keymap-entries (keymap-parent keymap))))
         (before (gethash keymap *mirrored-keys*))
         (now '())
         (by-hand '()))
    (flet ((under (key) (format nil "C-c ~a" key))
           (there (key &key (parents t))
             (lookup-key keymap (tuatara.frontend:parse-key-sequence (format nil "C-c ~a" key)) :parents parents)))
      ;; what was put there for a key as it was, taken away again; changed or taken away by hand since, it stays so
      (loop for (key . binding) in before
            do (if (eq binding (there key :parents nil))
                   (define-key keymap (under key) nil)
                   (push (cons key binding) by-hand)))
      (loop for (spec . binding) in (keymap-entries keymap)
            for key = (tuatara.frontend:key-description spec)
            when (and (= 1 (length key)) (graphic-char-p (char key 0)) (char/= (char key 0) #\Space)
                      (symbolp binding) binding
                      (not (assoc key by-hand :test #'string=))
                      (not (eq binding (cdr (assoc spec inherited :test #'equal)))))
              do (let ((there (there key)))
                   (when (if (eq binding :undefined)
                             (and there (not (eq there :undefined)))
                             (or (null there) (mirrored-key-p keymap key there)))
                     (define-key keymap (under key) binding)
                     (push (cons key binding) now)))))
    (setf (gethash keymap *mirrored-keys*) (nconc now by-hand))))

(defun mirror-context-keys ()
  "Put every mode's keys of one character (a list's h, r, q) under \\`C-c' too,
so that \\`C-c' shows, and runs, what the buffer at hand can do in every mode
\(MIRROR-MODE-KEYS); the modes of *CONTEXT-KEYS-KEPT-FROM* have none there."
  (dolist (name (tuatara.modes:mode-names))
    (if (member name *context-keys-kept-from*)
        (leave-context-key-to-program name)
        (mirror-mode-keys name))))

(defun install-editing-features (editor)
  "Install the features of editing and searching into EDITOR: pairs typed
together, input methods, recorded keys, search filters, rewrites and jobs."
  (install-pairs)
  (install-input-methods editor)
  (install-characters editor)
  (install-search-keys)
  (install-recorded-keys)
  (define-repeat-keys '(("z" repeat)))
  (install-search-filters)
  (install-rewrites)
  (install-jobs))

(defun install-file-features (editor)
  "Install the features of files, projects and the work on them into EDITOR:
visiting and saving, git, language servers, places, servers, compiling,
indexes and sorting; and the count of marked entries and the signs of work in
the mode line."
  (install-files)
  (install-narrowing)
  ;; here, as the order the mode line's parts are installed in decides the order they show in
  (install-list-marks)
  (install-recent-files)
  (install-auto-save)
  (install-memory-short)
  (install-session)
  (install-encrypted)
  (tuatara.lsp:install-lsp editor)
  (tuatara.git:install-git)
  (install-conflicts editor)
  (install-gpg-commands)
  (install-places)
  (install-bookmarks)
  (install-registers)
  (tuatara.packages:install-packages)
  (install-servers)
  (install-remote-files)
  (install-cache)
  (install-file-local-variables)
  (install-snippets editor)
  (install-paths-in-text editor)
  (install-next-place)
  (tuatara.compile:install-compile)
  (install-search-results)
  (install-look-alikes)
  (install-state-lists)
  (install-indexes)
  ;; here, after the recorded keys' part of the mode line, for the same reason
  (install-mode-line-signs)
  (install-sorting)
  (install-hex)
  ;; last, as its exit function is called before the others
  (install-ending))

(defun install-mode-features (editor)
  "Install the major modes, and the help, lists and buffers that go with them,
into EDITOR."
  (install-modes)
  (install-colouring)
  (install-lisp-mode editor)
  (install-show-matching-bracket)
  (install-xref)
  (install-backtrace)
  (install-lisp-repl)
  (install-macroexpand)
  (install-csv)
  (install-latex)
  (install-special-buffers)
  (install-entry-previews editor)
  (install-help)
  (install-faces-help)
  (install-about)
  (install-char-help)
  (install-debug)
  (install-notifications)
  (install-man)
  (install-outline)
  (install-buffers))

(defun install-viewers (editor)
  "Install into EDITOR the views of directories, of PDF, Office and picture
files, and the terminal."
  (install-rimu editor)
  (install-decoding)
  (install-pdf-view)
  (tuatara.terminal-emulator:install-terminal)
  (install-office-view)
  (install-metadata)
  (install-open-externally)
  (install-image-view))

(defun install-org-features (editor)
  "Install Org into EDITOR: its pictures, folding, editing, links, clock, items,
tables, formulas and agenda."
  (install-org-pictures)
  (install-org-folding editor)
  (install-org-parts)
  (install-org-editing)
  (install-org-links editor)
  (install-markdown-links)
  (install-linking)
  (install-org-clock)
  (install-org-schedule)
  (install-org-items)
  (install-org-tables)
  (install-org-formulas)
  (install-code-files)
  (install-org-agenda-view editor)
  (install-org-notify))

(defun install-display-features (editor)
  "Install the features of the display into EDITOR: toggles, the line
highlight, spelling, soft wrap, windows and frames, the calendar, fonts, the
gutter, and what a question acts on."
  (install-display-toggles)
  (install-current-line)
  (install-current-column)
  (install-colour-codes)
  (install-keys-written-in)
  (install-spellcheck)
  (install-soft-wrap)
  (install-centred-text)
  (install-display-fill-column)
  (install-windows)
  (install-frames)
  (tuatara.export:install-latex-export)
  ;; after the windows' standard rules, which it adds to
  (install-calendar)
  (tuatara.lsp:install-diagnostics-place)
  (install-journal)
  (install-font)
  (install-font-list)
  (install-line-numbers)
  (install-vc-gutter editor)
  (install-asked-scope))

(defun make-chosen-directories ()
  "Make each directory the init file chose for Tuatara's own files, saying of
one that cannot be made."
  (when *cache-directory*
    (ignoring-errors-reported ("making the cache directory") (tuatara.io:cache-directory)))
  (when *state-directory*
    (ignoring-errors-reported ("making the state directory") (tuatara.io:state-directory)))
  (when *packages-directory*
    (ignoring-errors-reported ("making the packages directory")
      (tuatara.packages:packages-directory))))

(defun install-defaults (editor)
  "Install the standard bindings and the modal editing into EDITOR. Pass as :SETUP to RUN-EDITOR."
  (let ((global (editor-global-keymap editor)))
    (setf *global-keymap* global)
    (define-keys global *global-bindings*)
    (label-keys global *global-prefix-labels*)
    (setf (editor-self-insert-command editor) 'self-insert-command)
    (install-editing-features editor)
    (install-file-features editor)
    (install-mode-features editor)
    (install-viewers editor)
    (install-org-features editor)
    (install-display-features editor)
    (install-tuatara-modal editor)
    ;; every mode's keys of one character under C-c too, once all are bound
    (mirror-context-keys)
    (install-theme)
    ;; until it is read, nothing is written where it may name evidence; this thread reads it
    (when tuatara.io:*own-directories-held-back*
      (setf tuatara.io:*own-directories-held-back* sb-thread:*current-thread*))
    (unwind-protect (load-user-config)
      (tuatara.io:free-own-directories))
    (pushnew 'init-file-mode-line *mode-line-name-functions*)
    ;; each directory the init file named looked at now, so that one not there is said at once
    (after-init-step "Making the directories the init file chose" #'make-chosen-directories)
    (after-init-step "Looking for directories kept in memory" (lambda () (tell-directories-in-memory editor)))
    ;; the logs in the cache directory the init file chose, unless that is evidence
    (after-init-step "Opening the logs in *cache-directory*"
                     (lambda ()
                       (tuatara.io:open-held-session-log)
                       (unless tuatara.runtime:*debug-log-path*
                         (setf tuatara.runtime:*debug-log-path*
                               (ignoring-errors-reported ("finding the debug log")
                                 (let ((path (merge-pathnames "debug.log" (tuatara.io:cache-directory))))
                                   (tuatara.io:check-writing (tuatara.io:native path) "write the log")
                                   (namestring path)))))))
    (after-init-step "Deleting the git shadows of sessions that ended" #'tuatara.git:forget-old-git-shadows-later)
    (after-init-step "Deleting what sessions that ended left in memory" #'forget-memory-directories)
    ;; debug mode, when the init file asks for it
    (after-init-step "Debug mode" (lambda () (if *debug-mode* (switch-debug-mode t) (tuatara.runtime:set-debug nil))))
    ;; after the init file, which may say which to make
    (after-init-step "Making the scratch buffers" #'ensure-scratch-buffers)
    ;; the patterns saved under a name, but those the init file names itself
    (after-init-step "Naming the saved patterns" #'define-saved-patterns)
    ;; the keys of modes the init file's packages brought, under C-c too
    (after-init-step "Putting the modes' keys under C-c" #'mirror-context-keys)
    ;; the list of recent files loses the files no longer there, unless the init file said not to
    (after-init-step "Cleaning up the recent files" (lambda () (start-recent-files-cleanup editor)))
    ;; the window's theme after the desktop's light or dark style, unless the init file chose one
    (after-init-step "Following the desktop's style" (lambda () (follow-desktop-style editor)))
    (install-garbage)
    ;; pairs the init file added are keys that wrap, too
    (after-init-step "Binding the wrap keys of *pair-delimiters*" #'tuatara-normal-claim-wrap-keys)
    (after-init-step "Looking at the modes the tab settings name" #'tell-unknown-tab-modes)
    ;; the leader's keys on the key the init file chose
    (after-init-step "Putting the leader's keys on *leader-key*" (lambda () (put-leader-on *leader-key*)))
    ;; colours would not show: use the colourless theme whatever was chosen, now and whenever the colours change
    (after-init-step "Choosing the colourless theme"
                     (lambda ()
                       ;; the colours the init file asked the frontend for first
                       (follow-settings editor)
                       (setf *theme-before-colourless* nil)
                       (follow-colour-count editor)
                       (pushnew 'follow-colour-count *tick-functions*)))
    ;; last, so that nothing said by the steps before takes its place
    (echo-init-file-trouble)
    (prepare-init-file-report editor)
    editor))

(defun follow-colour-count (editor)
  "Use *COLOURLESS-THEME* while every frontend of EDITOR shows fewer than eight
colours, whatever theme was chosen, and put back the theme it stands in for
once one shows eight or more (*TUI-COLOURS* changed while running, or a
client with colours come to a daemon): the theme is one for all of them, and
a frontend of few colours draws the basic ones as its terminal's own.
Called between commands; returns NIL, to be called again after the next key."
  (let ((few (every (lambda (frame) (< (tuatara.frontend:frontend-colour-count (frame-frontend frame)) 8))
                    (editor-frames editor)))
        (current tuatara.display:*current-theme*))
    (cond ((and few (not (same-theme-p current *colourless-theme*)))
           (setf *theme-before-colourless* current)
           (tuatara.display:apply-theme *colourless-theme*))
          ((and (not few) *theme-before-colourless* (same-theme-p current *colourless-theme*))
           (tuatara.display:apply-theme (shiftf *theme-before-colourless* nil)))))
  nil)
