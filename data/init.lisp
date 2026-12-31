;;;; ~/.config/tuatara/init.lisp --- Your Tuatara settings.
;;;;
;;;; Read at every start, after the defaults, in the package TUATARA-USER.
;;;; Each setting has a paragraph above it saying what it does, and after
;;;; "Not set:" what it is when it is not set. Every setting is commented out
;;;; but the tabs some languages' own tools require (*indent-with-tabs-modes*):
;;;; take away the ;; in front of one to use it, from every line of it when it
;;;; runs over several, or put it in front of one of those. Tuatara wrote this
;;;; file once, the first time it ran without one; it is yours now, and never
;;;; written again. An error here is shown on the echo row, and the editor
;;;; still starts. A size may be given in words, "512M" or "20G" (in 1024s),
;;;; and a time too, "90s", "30m" or "2h", in place of a number.
;;;;
;;;; Settings are kept together by what they are for, each group in a
;;;; load-package with the settings and keys after its :config: "tuatara" for
;;;; Tuatara itself, a mode's name ("org", "rimu", "csv", "terminal") for that
;;;; mode, a package's name for that package, or a name of your own for a
;;;; group of settings that go together ("writing"). Keys say their mode
;;;; themselves (bind-key ... :mode 'org), whichever group they are in.
;;;; The file is in parts, each begun by a banner of ==== lines; search for
;;;; "===" to jump from one part to the next.

;;;; ================================================================
;;;; CORE: keys, looks, editing, files, windows, searching
;;;; ================================================================

;;; Tuatara itself: what is for no one mode or package

(load-package "tuatara"
  :config

  ;;; Keys
  ;; C- is Control, M- Meta, S- Shift; C-h k shows what a key does, C-h f where
  ;; a command is.

  ;; A key of your own, in every buffer and both modal states.
  ;; (bind-key "C-c t" 'toggle-light-dark-theme)

  ;; Another name for a command, offered by M-x and bindable to a key; with
  ;; :obsolete "1.0" a rename that says the new name once a session.
  ;; (define-command-alias 'tt 'toggle-light-dark-theme)

  ;; SPC o in NORMAL state.
  ;; (bind-key "o" 'find-file :map :leader)

  ;; Only in CSV buffers.
  ;; (bind-key "C-c e" 'end-of-buffer :map 'csv-mode)

  ;; SPC m l only in Org and Markdown and the modes made from them; bound
  ;; without :mode, the same key stays as it is everywhere else.
  ;; (bind-key "m l" 'org-store-link :map :leader
  ;;           :mode '(org-mode markdown-mode))

  ;; The leader's keys after , in NORMAL state, the lists and the calendar, SPC
  ;; freed; C-x SPC opens them everywhere. Not set: "SPC".
  ;; (setf *leader-key* ",")

  ;; SPC t n, called "line numbers" in the key hints.
  ;; (bind-key "t n" '("line numbers" . toggle-line-numbers) :map :leader)

  ;; A prefix's label: SPC shows t +toggles.
  ;; (bind-key "t" nil :map :leader :label "toggles")

  ;; C-s finds every match up to 1 MB whole, across lines; slower.
  ;; (bind-key "C-s" 'regex-search-forward-thorough)

  ;; s the same.
  ;; (bind-key "s" 'split-selection-thorough :map :normal)

  ;; How r r and r q show a replacement while it is typed: the text going and
  ;; the text coming, as a difference shows them, each with its own colour and
  ;; ground. Not set: the theme's (Ao: red on dark red, green on dark green).
  ;; (set-face :replace-going :fg "#fa7970" :bg "#3a1416")
  ;; (set-face :replace-coming :fg "#81be83" :bg "#12301f" :bold t)

  ;; A key no longer bound.
  ;; (unbind-key "C-c t")

  ;; The leader, SPC in NORMAL state and C-x SPC in every buffer and state (also
  ;; with modal editing off), is yours alone and empty until you give it keys:
  ;; take out the ";; " before those you want. Every command also has a key of
  ;; its own under C-x, C-c or M-g (C-h f names it).
  ;; (bind-key "," 'switch-to-buffer :map :leader)
  ;; (bind-key "b" 'switch-other-buffer :map :leader)
  ;; (bind-key "I" 'buffer-manager :map :leader)
  ;; (bind-key "N" 'new-empty-buffer :map :leader)
  ;; (bind-key "c" 'calendar :map :leader)
  ;; (bind-key "C" 'calendar-here :map :leader)
  ;; (bind-key "f" 'find-file-formatted :map :leader)
  ;; (bind-key "r" 'find-recent-file :map :leader)
  ;; (bind-key ";" 'buffer-outline :map :leader)
  ;; (bind-key "d" nil :map :leader :label "formatted/rimu")
  ;; (bind-key "d f" 'open-file-formatted :map :leader)
  ;; (bind-key "d n" 'new-file-formatted :map :leader)
  ;; (bind-key "d g" 'search-in-formatted :map :leader)
  ;; (bind-key "d d" 'rimu-jump :map :leader)
  ;; (bind-key "d j" 'journal-new-or-existing-entry :map :leader)
  ;; (bind-key "d r" 'rename-formatted :map :leader)
  ;; (bind-key "d k" 'rename-formatted-keywords :map :leader)
  ;; (bind-key "d G" 'match-formatted-files-link :map :leader)
  ;; (bind-key "SPC" 'other-window :map :leader)
  ;; (bind-key "g" 'other-window :map :leader)
  ;; (bind-key "H" 'select-window-left :map :leader)
  ;; (bind-key "J" 'select-window-below :map :leader)
  ;; (bind-key "K" 'select-window-above :map :leader)
  ;; (bind-key "L" 'select-window-right :map :leader)
  ;; (bind-key "w" nil :map :leader :label "window")
  ;; (bind-key "w h" 'swap-window-left :map :leader)
  ;; (bind-key "w j" 'swap-window-below :map :leader)
  ;; (bind-key "w k" 'swap-window-above :map :leader)
  ;; (bind-key "w l" 'swap-window-right :map :leader)
  ;; (bind-key "w s" 'split-window-below :map :leader)
  ;; (bind-key "w v" 'split-window-right :map :leader)
  ;; (bind-key "w q" 'delete-window :map :leader)
  ;; (bind-key "w o" 'delete-other-windows :map :leader)
  ;; (bind-key "w w" 'other-window :map :leader)
  ;; (bind-key "w x" 'window-swap-states :map :leader)
  ;; (bind-key "w r" 'rotate-windows :map :leader)
  ;; (bind-key "w R" 'rotate-windows-back :map :leader)
  ;; (bind-key "w t" 'transpose-window-layout :map :leader)
  ;; (bind-key "w ." 'rotate-window-layout-clockwise :map :leader)
  ;; (bind-key "w ," 'rotate-window-layout-anticlockwise :map :leader)
  ;; (bind-key "w =" 'balance-windows :map :leader)
  ;; (bind-key "w +" 'enlarge-window :map :leader)
  ;; (bind-key "w -" 'shrink-window :map :leader)
  ;; (bind-key "w >" 'enlarge-window-horizontally :map :leader)
  ;; (bind-key "w <" 'shrink-window-horizontally :map :leader)
  ;; (bind-key "k" nil :map :leader :label "kill/window")
  ;; (bind-key "k K" 'delete-window :map :leader)
  ;; (bind-key "k k" 'kill-buffer-and-window :map :leader)
  ;; (bind-key "t" nil :map :leader :label "toggle")
  ;; (bind-key "t h" 'current-line-mode :map :leader)
  ;; (bind-key "t |" 'current-column-mode :map :leader)
  ;; (bind-key "t l" 'soft-wrap-mode :map :leader)
  ;; (bind-key "t v" 'display-fill-column-mode :map :leader)
  ;; (bind-key "t c" 'centred-text-mode :map :leader)
  ;; (bind-key "t i" 'invisible-characters-mode :map :leader)
  ;; (bind-key "i" nil :map :leader :label "input")
  ;; (bind-key "i &" 'insert-digraph :map :leader)
  ;; (bind-key "i ." 'digraph-input-mode :map :leader)
  ;; (bind-key "i -" 'deactivate-input-method :map :leader)
  ;; (bind-key "a" nil :map :leader :label "org/agenda/clock")
  ;; (bind-key "a I" 'org-clock-in :map :leader)
  ;; (bind-key "a O" 'org-clock-out :map :leader)
  ;; (bind-key "a C" 'org-clock-cancel :map :leader)
  ;; (bind-key "a J" 'org-clock-goto :map :leader)
  ;; (bind-key "a c" 'org-capture :map :leader)
  ;; (bind-key "a a" 'org-agenda :map :leader)
  ;; (bind-key "a w" 'org-agenda-week-view :map :leader)
  ;; (bind-key "a m" 'org-agenda-month-view :map :leader)
  ;; (bind-key "a y" 'org-agenda-year-view :map :leader)

  ;; An input method of your own on a key: define a command that calls
  ;; (turn-on-input-method "swedish-postfix" "swedish") and bind it here.

  ;;; Looks: themes, fonts, colours (M-x load-theme lists the themes)

  ;; A theme in force (ao-dark)
  ;; (load-theme 'ao-light)

  ;; No colours: bold, underline, reverse video and dim alone.
  ;; (load-theme 'plain)

  ;; A theme of your own: Ao with colours of yours for its roles.
  ;; (define-theme my-ao
  ;;   "Ao on black."
  ;;   :faces-from ao-dark
  ;;   :palette ((ground "#000000")))

  ;; And in force (the roles are in lisp/theme.lisp: ground, text, comment,
  ;; blue, selection ...)
  ;; (load-theme 'my-ao)

  ;; What M-x toggle-light-dark-theme turns to. Not set: ao-light.
  ;; (setf *light-theme* 'plain)

  ;; And back to. Not set: ao-dark.
  ;; (setf *dark-theme* 'terminal)

  ;; One theme, whatever the desktop's light or dark style. Not set: t: follows
  ;; it.
  ;; (setf *follow-desktop-style* nil)

  ;; A face of your own, kept when the theme changes.
  ;; (set-face :comment :italic t)

  ;; The window's font, tuatara --gui. Not set: the desktop's monospace font.
  ;; (setf *gui-font* "Adwaita Mono 12")

  ;; How the window is drawn: :gl, by the graphics card through OpenGL;
  ;; :vulkan; :cairo, by the processor; nil, as GTK chooses. M-x self-check,
  ;; in the window, measures which is faster here. Not set: :gl.
  ;; (setf *gui-renderer* :vulkan)

  ;; The window's title, from the buffer's name. Not set: "~a - Tuatara".
  ;; (setf *gui-title* "~a")

  ;; Pixels between the window's edges and the text; '(4 12) top and bottom,
  ;; sides. Not set: 8.
  ;; (setf *gui-padding* 12)

  ;; The terminal and plain themes in a window take the desktop's colours. Not
  ;; set: nil: black on white.
  ;; (setf *window-colours-from-desktop* t)

  ;; Cells between the terminal's edges and the text. Not set: 0.
  ;; (setf *tui-padding* 1)

  ;; No pictures in a terminal, their octets instead. Not set: :auto: where the
  ;; terminal draws them, kitty and Ghostty.
  ;; (setf *tui-pictures* nil)

  ;; The mouse off: clicks, drags and the wheel do nothing in the window, and
  ;; a terminal keeps its own selection, copying and scrolling. Not set: t.
  ;; (setf *mouse* nil)

  ;; In a terminal the mouse left to it, its own selection. Not set: t: as in
  ;; the window, Shift held for the terminal's.
  ;; (setf *tui-mouse* nil)

  ;; Colours in a terminal said outright, for one that does not say (COLORTERM
  ;; is not passed on by ssh): :24-bit, 256, 16, 8, or nil for none. Not set:
  ;; :auto: as the terminal says, none where NO_COLOR is set.
  ;; (setf *tui-colours* :24-bit)

  ;; Buffer names cut to 30 columns in the mode line, … in the middle. Not set:
  ;; nil: as they fit.
  ;; (setf *mode-line-name-limit* 30)

  ;; The mode line's sign, first, lit while a buffer's jobs run or wait: a Nerd
  ;; Font glyph. Not set: "P"; nil: none.
  ;; (setf *processing-indicator* "")

  ;; Every buffer coloured sparsely, types and constants the most coloured,
  ;; where its mode or language says nothing. Not set: :rich, everything its
  ;; rules name.
  ;; (set-colouring t :sparse)

  ;; Every programming language, before the setting for every buffer.
  ;; (set-colouring 'prog-mode :sparse)

  ;; Rust with fewer colours: :rich, :sparse or :none.
  ;; (set-colouring 'rust :sparse)

  ;; Only comments and strings (levels 1 to 4; 3)
  ;; (set-colouring 'lisp :sparse :level 1)

  ;; CSV and TSV: separators, quoted fields and # lines, no colour a
  ;; column (:rich)
  ;; (set-colouring 'csv-mode :sparse)

  ;; Org's headlines, comments, keywords, tags and emphasis, no dates (:rich)
  ;; (set-colouring 'org-mode :sparse :level 2)

  ;; The languages whose grammars colour and parse text without asking: the
  ;; common ones, and Nix and AWK. A file in another language asks whether to
  ;; turn its grammar on (M-x turn-on-grammar later); text in it inside other
  ;; files stays plain. Not set: '(:common); without :common, only those named.
  ;; (setf *grammars-on* '(:common nix awk))

  ;; Without the sandbox (bwrap), the grammars run for the files of projects
  ;; you trust all the same, not shut in; other text is never parsed without
  ;; it. Not set: nil, no text parsed without the sandbox.
  ;; (setf *syntax-helper-unconfined* t)

  ;; The cursor: a block in the colour of the text unless set, in the window and
  ;; the terminal alike

  ;; :block, :bar or :underline, for all. Not set: :block.
  ;; (setf *cursor-shape* :bar)

  ;; Its colour, as set-face takes colours. Not set: nil: the text's.
  ;; (setf *cursor-colour* "#dadada")

  ;; In NORMAL state. Not set: nil: *cursor-shape*.
  ;; (setf *tuatara-normal-cursor-shape* :block)

  ;; Ao's blue in NORMAL state. Not set: nil: *cursor-colour*.
  ;; (setf *tuatara-normal-cursor-colour* "#45b1e8")

  ;; In INSERT state, while typing. Not set: nil: *cursor-shape*.
  ;; (setf *tuatara-insert-cursor-shape* :bar)

  ;; Ao's red while typing. Not set: nil: *cursor-colour*.
  ;; (setf *tuatara-insert-cursor-colour* "#fa7970")

  ;; In lists, help and *Messages*. Not set: nil: *cursor-shape*.
  ;; (setf *tuatara-support-cursor-shape* :underline)

  ;; A colour: :red, a number 0-255 or "#rrggbb". Not set: nil: *cursor-colour*.
  ;; (setf *tuatara-support-cursor-colour* :green)

  ;; The other cursors of a split: :block, :bar or :underline (a terminal draws
  ;; a bar as a thin bar on an empty cell, else the character underlined). Not
  ;; set: nil: the real cursor's in the state.
  ;; (setf *split-cursor-shape* :underline)

  ;; Their colour, as set-face takes colours. Not set: nil: a softer shade of
  ;; the real cursor's.
  ;; (setf *split-cursor-colour* "#987654")

  ;;; Modal editing (NORMAL and INSERT states) and Escape

  ;; No NORMAL and INSERT states: each mode's keys and the global ones alone.
  ;; Not set: t.
  ;; (setf *modal-editing* nil)

  ;; Have the keys that comment a line move on to the next line afterwards.
  ;; Not set: the cursor stays.
  ;; (bind-key "C-z C" 'toggle-comment-lines-ret)
  ;; (bind-key "C" 'toggle-comment-lines-ret :map :normal)

  ;; Two keys typed quickly one after the other in INSERT state leave it for
  ;; NORMAL state, and neither stays in the text. Not set: nil.
  ;; (setf *insert-escape-keys* "jk")

  ;; The modal state alone in the mode line, [N], without TUATARA before it
  ;; (C-x T t switches it). Not set: t: TUATARA[N].
  ;; (setf *mode-line-tuatara* nil)

  ;; TAB in NORMAL state does nothing, in Org too. Not set: '(org-mode).
  ;; (setf *tuatara-normal-tab-modes* '())

  ;; Escape does what C-g does, everywhere, a terminal too. Not set: nil:
  ;; Escape is a key of its own, doing what it is bound to, and what C-g does
  ;; where nothing binds it (it leaves INSERT state); Meta only when a
  ;; terminal sends Escape and another key together.
  ;; (setf *escape-quits* t)

  ;; With Escape as quit, give it to a full-screen program in a terminal all the
  ;; same (nvim, less, htop); at a shell's prompt it still quits. Not set: nil.
  ;; (setf *terminal-send-escape* t)

  ;; A key that sends Escape to any program in a terminal, a shell at its prompt
  ;; too; no key as standard.
  ;; (push "C-;" *terminal-editor-keys*)
  ;; (bind-key "C-;" 'terminal-send-escape :mode 'terminal)

  ;; Never the kitty keyboard protocol in a terminal. Not set: :auto: asked of
  ;; the terminal; with it Escape and Alt arrive whole.
  ;; (setf *kitty-keyboard* nil)

  ;; AltGr types what the keyboard layout gives with a letter too (AltGr-e €),
  ;; as Polish, Czech, Hungarian, Romanian or Neo writers need. Not set: t:
  ;; AltGr with a letter is Meta (AltGr-x is M-x).
  ;; (setf *altgr-as-meta* nil)

  ;;; Editing: tabs, indentation, pairs, filling
  ;; TAB indents where the mode indents, else goes on to the next tab stop; C-z
  ;; TAB goes to it anywhere; C-q TAB puts a tab in

  ;; Tab stops every 8 columns: where TAB goes, how wide a tab shows. Not set:
  ;; 4.
  ;; (setf *tab-width* 8)

  ;; TAB and indentation put tabs in, not spaces. Not set: nil.
  ;; (setf *indent-with-tabs* t)

  ;; TAB indents only, never completes. Not set: :complete.
  ;; (setf *tab-key-action* t)

  ;; Tab stops for some major modes and those made from them, the nearest
  ;; mode counting first. Not set: none: *tab-width* for all.
  ;; (setf *tab-width-modes* '((c-mode . 8) (prog-mode . 2)))

  ;; C indented two columns a level (4)
  ;; (set-indentation 'c 2)

  ;; Tabs or spaces for some major modes and those made from them, the
  ;; nearest mode counting first; tsv-mode has tabs unless this says
  ;; otherwise. These are the languages whose own tools require tabs; a ;; in
  ;; front of one gives it spaces, and (bash . t) or (latex . t) gives those
  ;; tabs too. Not set: none: *indent-with-tabs* for all.
  (setf *indent-with-tabs-modes*
        '(;; Make: a recipe line must begin with a tab.
          (makefile . t)
          ;; Gofmt indents Go with tabs, go.mod and go.work too.
          (go . t)
          (go-mod . t)
          (go-work . t)
          ;; v fmt.
          (v . t)
          ;; Cue fmt.
          (cue . t)
          ;; Godot's style for GDScript, and gdformat.
          (gdscript . t)
          ;; Odinfmt.
          (odin . t)
          ;; The Linux kernel's checkpatch: Devicetree and Kconfig.
          (dts . t)
          (kconfig . t)))

  ;; New lines at column 0 (RET, o, O). Not set: t: indented as the mode
  ;; indents.
  ;; (setf *indent-new-lines* nil)

  ;; An ( typed puts ) after the cursor, and the other pairs the same. Not set:
  ;; nil.
  ;; (setf *auto-close-mode* t)

  ;; Every pair closes itself, : and ' too. Not set: :safe.
  ;; (setf *auto-close-delimiters* :all)

  ;; :safe closes ' too.
  ;; (setf *auto-close-safe-exclusions*
  ;;       (remove #\' *auto-close-safe-exclusions*))

  ;; A pair of your own: m i, wrapping, typing.
  ;; (setf *pair-delimiters* (cons '(#\# . #\#) *pair-delimiters*))

  ;; No showing the bracket that pairs with the one at point. Not set: t.
  ;; (setf *show-matching-bracket* nil)

  ;; Typing ) says nothing of its partner out of sight. Not set: t.
  ;; (setf *say-matching-bracket* nil)

  ;; g q, g Q and M-q fill to column 72. Not set: 80.
  ;; (setf *fill-column* 72)

  ;; Comments at the end of a line of code go to column 48, and in Lisp a
  ;; line of a comment begun with one ; too. Not set: 40.
  ;; (setf *comment-column* 48)

  ;; git's commit messages to 70. Not set: 72.
  ;; (setf *git-commit-fill-column* 70)

  ;; Two spaces between sentences: M-e, M-a and filling go by them. Not set:
  ;; nil: one; a file may say its own.
  ;; (setf *sentence-end-double-space* t)

  ;; Full stops of your own abbreviations end no sentence, for M-e, M-a and
  ;; filling. Not set: none past Tuatara's own (e.g., Dr., Sept.).
  ;; (setf *extra-sentence-abbreviations* '("Ph.D." "Inc."))

  ;; Full stops of these of Tuatara's abbreviations end a sentence after all.
  ;; Not set: none.
  ;; (setf *removed-sentence-abbreviations* '("St." "No."))

  ;; Paragraphs of up to 8 MB filled. Not set: 1 MB.
  ;; (setf *fill-paragraph-limit* "8M")

  ;; Filling at once, the column not asked. Not set: t.
  ;; (setf *fill-ask-column* nil)

  ;; M-x sort-lines ignores case. Not set: nil.
  ;; (setf *sort-ignores-case* t)

  ;;; Snippets (a key and TAB, or C-c y: text with fields to fill in)

  ;; Directories of your snippets, a directory a mode (org-mode/, prog-mode/,
  ;; fundamental-mode/) and a file a snippet. Not set: nil: snippets/ in the
  ;; configuration directory, ~/.config/tuatara/snippets/.
  ;; (setf *snippet-directories*
  ;;       (list "~/.config/tuatara/snippets/" "~/notes/snippets/"))

  ;; A snippet's key and TAB no longer put it in; C-c y still does. Not set: t.
  ;; (setf *snippet-tab* nil)

  ;; A snippet's file: # name: Shell block, # key: <sh, # --, then its text; $1
  ;; ${1:text} ${1|a,b|} are fields TAB goes through, $0 where the cursor ends,
  ;; $CURRENT_YEAR $TM_FILENAME_BASE $AUTHOR values.

  ;;; Killing, yanking, marks, input methods

  ;; Kills stay in the editor, off the system clipboard. Not set: t.
  ;; (setf *use-system-clipboard* nil)

  ;; Kills of up to 32 M characters go on the clipboard. Not set: 8 M.
  ;; (setf *clipboard-size-limit* (* 32 1024 1024))

  ;; The kill ring keeps the 60 newest kills. Not set: 120.
  ;; (setf *kill-ring-length* 60)

  ;; The kills kept hold 16 M characters at most together; past it the oldest
  ;; are forgotten. Not set: 64 M.
  ;; (setf *kill-ring-octets* (* 16 1024 1024))

  ;; Undo keeps at most 256 MB of changes a buffer; past it the oldest can no
  ;; longer be undone. Not set: nil, every change kept back to the file as
  ;; opened.
  ;; (setf *undo-limit* "256M")

  ;; Marks kept a buffer, for C-u C-SPC to go back through, and across
  ;; buffers, for C-x C-SPC. Not set: 16.
  ;; (setf *mark-ring-length* 32)

  ;; C-u C-SPC, then C-SPC C-SPC ... go on back through the marks. Not set: nil.
  ;; (setf *set-mark-command-repeat-pop* t)

  ;; C-\ turns this input method on and off. Not set: nil: asked the first time;
  ;; C-x RET C-\ chooses.
  ;; (setf *default-input-method* "german-postfix")

  ;;; Questions and lists in the minibuffer; several cursors

  ;; No 3/120 before the prompt of a question with choices. Not set: t.
  ;; (setf *show-completion-count* nil)

  ;; The prompt under the choices, on the bottom row. Not set: t: above them.
  ;; (setf *prompt-above-candidates* nil)

  ;; The key hints after C-x, SPC ... take up to 20 rows; C-h after the prefix
  ;; lists every key. Not set: nil: as many as the frame has room for.
  ;; (setf *key-hint-rows* 20)

  ;; Path questions (C-x C-f and the rest) start in the directory of the path
  ;; chosen last and list the entry chosen there last first, the others by
  ;; name; nil: they start in the current buffer's directory, listed by name
  ;; alone. Not set: t.
  ;; (setf *last-used-first* nil)

  ;; In path questions DEL after a whole name selects back to where it branches
  ;; from another entry of its directory, and deletes that next, the reverse of
  ;; TAB; :directories: after a directory's / alone; nil: DEL deletes one
  ;; character. Not set: t.
  ;; (setf *path-delete-by-branches* :directories)

  ;; Typing a slash in a path in the text (/etc/, ~/notes/, ./src/) lists
  ;; what that directory holds beside the cursor; TAB puts one in. Not set: t;
  ;; nil: no list.
  ;; (setf *complete-paths* nil)

  ;; The list of a path's directory by major mode, before the global setting.
  ;; (setf *complete-paths-modes* '((org-mode . nil) (prog-mode . t)))

  ;; Completing a word from the words in the buffers (M-/ puts them in one
  ;; after another, C-M-/ lists them) finds words whatever their case and
  ;; keeps the case typed: foo typed, Foobar put in as foobar. Not set: t;
  ;; nil: only words that start with exactly what is typed, put in as found.
  ;; (setf *word-completion-keep-case* nil)

  ;; Beside files their date, never an age such as 3 h ago. Not set: 14 days.
  ;; (setf *relative-age-limit* 0)

  ;; Up to 5,000 cursors at once: those t makes, c on an m v block puts on its
  ;; rows, and the matches s holds. Not set: 2,000; nil: as many as memory has
  ;; room for.
  ;; (setf *cursors-limit* 5000)

  ;; Past t's or a block's limit, asked whether to go on all the same. Not
  ;; set: nil.
  ;; (setf *split-limit-ask* t)

  ;; s leaves each cursor at its match's start, selecting nothing. Not set: t,
  ;; each match selected, the cursor at its end.
  ;; (setf *split-selects-matches* nil)

  ;; C-x / s narrows a file of these modes, a record a line, as a CSV, by
  ;; hiding the lines left out; here also a mode of your own. Not set: logs,
  ;; JSON Lines, todo.txt, hosts, passwd, requirements, .gitignore and .env.
  ;; (setf *line-record-modes* (cons 'ini-mode *line-record-modes*))

  ;; While a pattern is typed (C-s, C-x / s), a text too large to go through
  ;; at each key has its matches counted and filtered once typing pauses for
  ;; 3/10 s, the lines in the window shown at once; a smaller one at each key.
  ;; Changes are sent to language servers once typing pauses too. Not set: 1/2.
  ;; (setf *typing-pause* 3/10)

  ;; Named patterns of your own for every search, [[:nzphone:]] here, as
  ;; [[:ipv4:]] and Tuatara's others are: a name, what it finds, and the
  ;; pattern, in which a backslash is written twice; one may use another.
  ;; nzphone: 021 123 4567, (09) 123 4567, +64 21 123 4567, 0064 9 123 4567,
  ;; +64 (0)21 123 4567, 0800 123 456. Not set: Tuatara's only.
  ;; (define-named-pattern "nzlocal" "an NZ number after its 0 or +64"
  ;;   (concatenate 'string "(?:[34679][ -]?[0-9]{3}[ -]?[0-9]{4}|2[0-9][ -]?[0-9]{3,4}[ -]?[0-9]{3,4}"
  ;;                "|(?:800|508)[ -]?[0-9]{3}[ -]?[0-9]{3})"))
  ;; (define-named-pattern "nzphone"
  ;;   "a New Zealand phone number, national or international"
  ;;   (concatenate 'string "(?<![0-9+])(?:(?:\\+|00)64[ -]?(?:\\(0\\)[ -]?)?[[:nzlocal:]]|0[[:nzlocal:]]"
  ;;                "|\\(0[34679]\\)[ -]?[0-9]{3}[ -]?[0-9]{4})(?![0-9])"))

  ;;; Showing: line numbers, the line and column of point, wrapping, spelling

  ;; Line numbers in every buffer: :absolute or :relative. Not set: nil: none.
  ;; (setf *line-numbers-default* :relative)

  ;; Line numbers by major mode, before *line-numbers-default*.
  ;; (setf *line-numbers-modes* '((prog-mode . :relative) (org-mode . nil)))

  ;; Lines numbered from 0 wherever a line number is shown or typed (the mode
  ;; line, the gutter, goto-line, +LINE). Not set: 1.
  ;; (setf *line-number-start* 0)

  ;; Columns numbered from 0 wherever a column number is shown or typed (the
  ;; mode line's C, +LINE:COLUMN, a CSV file's $0). Not set: 1.
  ;; (setf *column-number-start* 0)

  ;; A $0 from a command that counts from 0 refused, while columns count from
  ;; 1, rather than read as that command's first column. Not set: t.
  ;; (setf *line-col-count-dwim* nil)

  ;; The line point is on lit only where C-x T h says. Not set: t.
  ;; (setf *global-current-line-mode* nil)

  ;; The line lit by major mode, before the global setting.
  ;; (setf *current-line-modes* '((csv-mode . nil)))

  ;; The line point is on, in a colour of your own.
  ;; (set-face :current-line :bg "#1f2937")

  ;; The column point is in lit down the window, everywhere C-x T c does not say
  ;; otherwise. Not set: nil.
  ;; (setf *global-current-column-mode* t)

  ;; The column lit by major mode, before the global setting.
  ;; (setf *current-column-modes* '((prog-mode . t)))

  ;; The column, in a colour of its own (:current-line's)
  ;; (set-face :current-column :bg "#1f2937")

  ;; Each colour written as #RRGGBB or #RGB drawn on that colour, in every
  ;; buffer. Not set: nil, but on in CSS, SCSS and Less buffers.
  ;; (setf *global-colour-codes-mode* t)

  ;; Colour codes by major mode, before the global setting.
  ;; (setf *colour-codes-modes* '((lisp-mode . t) (org-mode . t)))

  ;; Long lines wrap at a word's edge in every buffer, as C-x T l does in one.
  ;; Not set: nil.
  ;; (setf *global-soft-wrap-mode* t)

  ;; Wrapping by major mode, before the global setting. Help (describe-function,
  ;; the self-check report, credits) wraps unless you list help-mode and about-mode
  ;; as nil; the agenda, the calendar, the terminal and other views laid out in
  ;; columns never wrap.
  ;; (setf *soft-wrap-modes* '((org-mode . t) (csv-mode . nil)))

  ;; Wrapping at the window's edge, not at the fill column. Not set: t.
  ;; (setf *soft-wrap-at-fill-column* nil)

  ;; No mark beside the rows that go on. Not set: "↪".
  ;; (setf *soft-wrap-indicator* nil)

  ;; The row point is on where lines wrap, apart from :current-line (the same)
  ;; (set-face :soft-wrap-row :bg "#254862")

  ;; The column of text C-x T o centres in the window. Not set: 80.
  ;; (setf *centred-text-width* 80)

  ;; Buffers of these modes start with their text centred. Not set: none.
  ;; (setf *centred-text-modes* '((org-mode . t)))

  ;; The text centred in every buffer, as C-x T o does in one. Not set: nil.
  ;; (setf *global-centred-text-mode* t)

  ;; A line down every window at the fill column, as C-x T v does in one. Not
  ;; set: nil.
  ;; (setf *global-display-fill-column-mode* t)

  ;; That line by major mode, before the global setting.
  ;; (setf *display-fill-column-modes* '((text-mode . t)))

  ;; The line's colour.
  ;; (set-face :display-fill-column :bg "#540b0c")

  ;; Characters that draw nothing shown as their codes (<FEFF>, <200B>) in every
  ;; buffer, as C-x T i does in one. Not set: nil.
  ;; (setf *global-invisible-characters-mode* t)

  ;; Shown as their codes by major mode, before the global setting.
  ;; (setf *invisible-characters-modes* '((csv-mode . t)))

  ;; Files opened safely show them as any buffer does. Not set: t: as their
  ;; codes.
  ;; (setf *invisible-characters-when-safe* nil)

  ;; Right-to-left text (Hebrew, Arabic) shown in the order it is read: :auto,
  ;; each line in the direction of its first letter; :right-to-left or
  ;; :left-to-right, every line so; nil, the characters in the order stored, as
  ;; M-x text-direction-mode does in one buffer. Not set: :auto.
  ;; (setf *global-text-direction-mode* :right-to-left)

  ;; The same by major mode, before the global setting.
  ;; (setf *text-direction-modes*
  ;;       '((org-mode . :right-to-left) (csv-mode . nil)))

  ;; Files opened safely show right-to-left text in the order it is read too.
  ;; Not set: nil: in the order it is stored.
  ;; (setf *text-direction-when-safe* t)

  ;; Words spelt wrong marked in every buffer of text and code. Not set: nil.
  ;; (setf *global-spellcheck-mode* t)

  ;; Spelling checked by major mode, before the global setting; in code t checks
  ;; comments and strings, :comments, :strings or :all every word.
  ;; (setf *spellcheck-modes*
  ;;       '((org-mode . t) (prog-mode . :comments) (csv-mode . nil)))

  ;; The languages words are checked in, right in any of them. Not set: the
  ;; locale's, else en_US.
  ;; (setf *spellcheck-languages* '("en_GB" "de_DE"))

  ;; What counts as a comment, by face, for spelling in code. Not set: :comment.
  ;; (setf *spellcheck-comment-faces* '(:comment))

  ;; What counts as a string. Not set: :string.
  ;; (setf *spellcheck-string-faces* '(:string))

  ;; Text in these faces never checked (Org's code, verbatim, links, blocks ...)
  ;; (push :org-table *spellcheck-excluded-faces*)

  ;; Words spelt wrong underlined with dots; :underline t a line (:wave)
  ;; (set-face :spellcheck :underline :dotted)

  ;; The underline's colour (the theme's warning yellow)
  ;; (set-face :spellcheck :underline-colour "#ff6b6b")

  ;;; Files and buffers: starting, opening, keeping

  ;; Start in the Org scratch buffer. Not set: "*lisp-scratch*".
  ;; (setf *startup-buffer* "*org-scratch*")

  ;; Only *org-scratch* made by itself. Not set: both; nil: neither, M-x
  ;; lisp-scratch makes one.
  ;; (setf *auto-scratch-buffers* '("*org-scratch*"))

  ;; The scratch buffers' text kept between sessions, written with the
  ;; auto-saves and as Tuatara quits. Not set: nil: it goes when Tuatara quits.
  ;; (setf *scratch-text-kept* t)

  ;; Where a buffer with no file is: C-x C-f from it, M-s g. Not set: ~/; nil:
  ;; where Tuatara started.
  ;; (setf *no-file-directory* "~/notes/")

  ;; Buffers keep up with their files changed on disk. Not set: nil: asked; M-x
  ;; follow-file for one.
  ;; (setf *reload-changed-files* t)

  ;; A file's own settings (-*- mode: org -*-, Local Variables:) not taken. Not
  ;; set: t: its mode, tab width, tabs, fill column; nothing run.
  ;; (setf *file-local-variables* nil)

  ;; Files dropped on the window open safely, as C-u C-x C-f. Not set: nil.
  ;; (setf *open-dropped-files-safely* t)

  ;; Files with NUL octets (programs, pictures) open as usual. Not set: t:
  ;; safely.
  ;; (setf *open-binary-files-safely* nil)

  ;; Files with NUL octets open as text, not in the hex view. Not set: t.
  ;; (setf *hex-view-binary-files* nil)

  ;; Files open at their top. Not set: t: where you left them.
  ;; (setf *remember-places* nil)

  ;; How many files' places are kept. Not set: 400.
  ;; (setf *remembered-places-limit* 1000)

  ;; No list of the files visited. Not set: t; C-x C-r.
  ;; (setf *remember-recent-files* nil)

  ;; C-x C-r offers the last 100 files visited. Not set: 25.
  ;; (setf *recent-files-limit* 100)

  ;; Files no longer there kept in that list, shown not found. Not set: t: taken
  ;; out.
  ;; (setf *recent-files-auto-cleanup* nil)

  ;; How many bookmarks before C-x m m says you have more; none is ever dropped.
  ;; C-x m m sets one, C-x m b goes to one, C-x m l manages them. Not set: 1000.
  ;; (setf *bookmarks-kept* 5000)

  ;; C-x m m asks no categories; C-x m l, c sets them. Not set: t: asked after
  ;; the name.
  ;; (setf *bookmark-set-asks-categories* nil)

  ;; The file selected shown while choosing one (C-x C-f, C-x C-r), opened
  ;; safely. Not set: nil.
  ;; (setf *preview-files* t)

  ;; The same while choosing a note with C-x n o. Not set: nil.
  ;; (setf *preview-formatted-files* t)

  ;; The line found shown while searching notes with C-x n g. Not set: nil.
  ;; (setf *preview-formatted-search* t)

  ;; The line found shown while searching files with M-s g. Not set: nil.
  ;; (setf *preview-file-search* t)

  ;; Save the files that lines found by M-s g (C-c C-l lists them, C-c C-c there
  ;; writes the lines you changed back) are written into; nil leaves each
  ;; changed and not saved for you to look at. Not set: t.
  ;; (setf *search-results-save-files* nil)

  ;; The buffer selected shown while choosing one (C-x b). Not set: nil.
  ;; (setf *preview-buffers* t)

  ;; Files, directories and windows as they were, when starting without files.
  ;; Not set: nil.
  ;; (setf *keep-session* t)

  ;; The session written every 60 seconds while it changes, for a crash. Not
  ;; set: 30. Less than 1 acts as 1.
  ;; (setf *keep-session-interval* 60)

  ;; No copies of changes not saved. Not set: t: written now and then to a copy
  ;; of their own, never the file; M-x recover-file.
  ;; (setf *auto-save* nil)

  ;; Where those copies are kept, for you alone. Not set: auto-save/ in
  ;; ~/.local/state/tuatara/.
  ;; (setf *auto-save-directory* "~/auto-save/")

  ;; Copied 2 seconds after the last change. Not set: 5.
  ;; (setf *auto-save-idle* 2)

  ;; And at least every 30 seconds while changes go on. Not set: 60.
  ;; (setf *auto-save-interval* 30)

  ;; Buffers of up to 1 GB copied. Not set: 256 MB.
  ;; (setf *auto-save-size-limit* "1G")

  ;; Large files on ext4 saved by writing only what changed, into the file
  ;; itself: one changed line of a 10 GB file in a few hundredths of a second,
  ;; not a minute. The cost: after a crash or power cut during such a save,
  ;; another program may find the file half saved until Tuatara opens it again
  ;; and puts it back. Not set: nil: every save a new file, whole.
  ;; (setf *ext4-save-in-place* t)

  ;; C-x i (insert-formatted-note-template) reads other files of up to 64 MB.
  ;; Not set: 16 MB.
  ;; (setf *note-template-file-limit* "64M")

  ;; Your name: an export's author without #+author:, %author% and $AUTHOR. Not
  ;; set: the system's.
  ;; (setf *user-full-name* "Your Name")

  ;;; Windows: where buffers such as help and *Messages* are shown
  ;; One line a rule, for buffers by name ("*Messages*"), by kind (:help,
  ;; :messages) or by major mode ('help-mode); of the rules that fit a buffer,
  ;; the one made last counts. The places: :here this window, :other another
  ;; (split off one if need be), :below and :beside a new window below or right
  ;; of this one, :bottom and :right across the whole bottom or down the whole
  ;; right side, :nowhere. :size is a fraction of the screen (0.3), rows or
  ;; columns (12), or :fit; :keep t keeps the window for them, q closing it;
  ;; :select t moves you there. M-x describe-buffer-places lists the rules.

  ;; As standard.
  ;; (place-buffers :messages :bottom :size 0.3 :keep t :select t)

  ;; As standard.
  ;; (place-buffers :help :other)

  ;; As standard: you are moved there.
  ;; (place-buffers "*Apropos*" :other :select t)

  ;; Help down the right side.
  ;; (place-buffers :help :right :size 0.4)

  ;; Help in the window you are in.
  ;; (place-buffers :help :here)

  ;; As standard: exported PDFs down the right side, alone on a narrow screen.
  ;; (place-buffers :exported :right-or-alone)

  ;; Exported PDFs beside the window you are in.
  ;; (place-buffers :exported :beside)

  ;; The list of problems (C-c l) down the right side (across the bottom, 30%
  ;; high, selected)
  ;; (place-buffers 'diagnostics-mode :right :size 0.4)

  ;; :other splits side by side from 120 columns. Not set: 160.
  ;; (setf *split-width-threshold* 120)

  ;; :other splits one above the other from 60 rows. Not set: 80.
  ;; (setf *split-height-threshold* 60)

  ;; Scrolling starts 10 rows before point reaches the top or bottom of the
  ;; window, where there is text beyond it. Not set: 0, at the edge.
  ;; (setf *scroll-margin* 10)

  ;; When point leaves the window, or comes within *scroll-margin* rows of its
  ;; edge, its line goes to the middle of the window (as C-l). Not set: nil:
  ;; the window scrolls only as far as keeps point in view.
  ;; (setf *scroll-recenter* t)

  ;; A turn of the mouse wheel scrolls 5 lines. Not set: 3.
  ;; (setf *wheel-scroll-lines* 5)

  ;; No window under 6 rows when splitting. Not set: 4.
  ;; (setf *window-min-height* 6)

  ;; No window under 20 columns when splitting. Not set: 10.
  ;; (setf *window-min-width* 20)

  ;; Moved to the window help shows in (C-h f, C-h k ...), q there closing it.
  ;; Not set: nil.
  ;; (setf *help-window-select* t)

  ;;; Searching files as you type (M-s g, C-x n g)

  ;; Directories kept read in memory and current: C-x n o, C-x n g and M-s g
  ;; there answer at once. Not set: none.
  ;; (setf *indexed-directories* (list *formatted-file-directory*))

  ;; Indexes in memory only, read whole at each start. Not set: t: kept in the
  ;; cache.
  ;; (setf *indexes-kept-on-disk* nil)

  ;; Begin after 2 characters. Not set: 3.
  ;; (setf *search-files-min-input* 2)

  ;; Up to 4 GB of text in memory for searches and each index. Not set: 128 MB;
  ;; past it from disk.
  ;; (setf *search-files-limit* "4G")

  ;; Up to 5,000 matching lines listed. Not set: 2,000.
  ;; (setf *search-files-lines-limit* 5000)

  ;; The text of up to 200,000 files in memory for searches and each index.
  ;; Not set: 100,000; those past it searched from disk.
  ;; (setf *indexed-files-most* 200000)

  ;; What marks a project, all of which M-s g searches. Not set: '(".git"
  ;; ".project").
  ;; (setf *project-root-markers* '(".git" ".project" "Cargo.toml"))

  ;; The mode line's sign for kept directories: a Nerd Font glyph. Not set: "U";
  ;; nil: none.
  ;; (setf *indexing-indicator* "")

  ;; The sign lit while they are searched. Not set: "S"; nil: none.
  ;; (setf *searching-indicator* "")

  ;; The sign lit while the editor runs as a daemon. Not set: "D"; nil: none.
  ;; (setf *daemon-indicator* "")

  ;; The sign shown while a language server serves the buffer, in the error
  ;; colour once it died. Not set: "L"; nil: none.
  ;; (setf *language-server-indicator* "")

  ;; The sign shown while a tree-sitter grammar parses the buffer, in the error
  ;; colour once it went wrong. Not set: "T"; nil: none.
  ;; (setf *syntax-tree-indicator* "")

  ;;; Messages and debugging

  ;; Lines *Messages* keeps. Not set: 1000.
  ;; (setf *messages-kept* 5000)

  ;; Start in debug mode: what the editor does goes to *Debug*. Not set: nil;
  ;; M-x debug-mode, C-h E.
  ;; (setf *debug-mode* t)

  ;; Garbage left for its collection to come when it comes, maybe between two
  ;; keys. Not set: 0.3: collected after that many seconds with no key, once
  ;; there is enough of it.
  ;; (setf *idle-collection-seconds* nil)

  ;; Lines *Debug* keeps. Not set: 10000; nil: all.
  ;; (setf *debug-log-limit* 50000)

  ;; An error shows the calls under way in *Backtrace*. Not set: nil; M-x
  ;; toggle-backtrace-on-error.
  ;; (setf *backtrace-on-error* t)
  )

;;;; ================================================================
;;;; WRITING AND NOTES: notes, Org, exporting
;;;; ================================================================

(load-package "tuatara"
  :config

  ;;; Notes: files with formatted names
  ;; C-x n f finds or makes one, C-x n o opens one, C-x n n makes one, C-x n g
  ;; searches them.
  ;; In a header, {title} {date} {keywords} {identifier} are the file's own.

  ;; The directory of your notes. Not set: ~/.
  ;; (setf *formatted-file-directory* "~/notes/")

  ;; The keywords offered. Not set: none.
  ;; (setf *formatted-file-keywords* '("project" "meeting"))

  ;; What a new note asks, in order. Not set: '(:title :subdirectory :keywords
  ;; :file-type :template).
  ;; (setf *formatted-file-prompts*
  ;;       '(:subdirectory :title :keywords :file-type :template))

  ;; A new note's kind when not asked: :org :text :markdown. Not set: :org.
  ;; (setf *formatted-file-type* :text)

  ;; The ending C-x n f offers, RET taking it. Not set: none.
  ;; (setf *formatted-file-extension* "org")

  ;; Keywords kept in the order typed. Not set: t: sorted.
  ;; (setf *formatted-file-sort-keywords* nil)

  ;; The header of new Org notes.
  ;; (set-formatted-file-header :org (format nil "#+title: {title}~%~
  ;;                                         #+date: {date}~%~
  ;;                                         #+filetags: {keywords}~%~
  ;;                                         #+identifier: {identifier}~2%"))

  ;; A kind of your own: (name ending style header)
  ;; (push (list :rst ".rst" :text "") *formatted-file-types*)

  ;; The journal (C-x n j) and the calendar (C-x n a)

  ;; Where the journal is kept. Not set: nil: journal/ in
  ;; *formatted-file-directory*.
  ;; (setf *journal-directory* "~/journal/")

  ;; The keyword of journal entries' names. Not set: "journal".
  ;; (setf *journal-keyword* "diary")

  ;; Titles with the time; :day, :day-date-month-year-12h, "Week %V, %A", "",
  ;; nil to ask. Not set: :day-date-month-year.
  ;; (setf *journal-title-format* :day-date-month-year-24h)

  ;; An entry a week; :monthly, :yearly. Not set: :daily.
  ;; (setf *journal-interval* :weekly)

  ;; Entries in Markdown; :org, :text. Not set: nil: *formatted-file-type*.
  ;; (setf *journal-file-type* :markdown)

  ;; Plain names, the date as strftime writes it. Not set: nil: formatted names.
  ;; (setf *journal-file-name* "%Y-%m-%d.org")

  ;; Org entries get your notes' header. Not set: Denote's front matter.
  ;; (setf *journal-org-header* nil)

  ;; The calendar's weeks from Sunday. Not set: 1: Monday.
  ;; (setf *calendar-week-start-day* 0)

  ;; A year around point. Not set: 3, the month at point and those beside it;
  ;; 120 at most; nil: as many as fit side by side.
  ;; (setf *calendar-months* 12)

  ;; Months side by side, the rest in rows below. Not set: nil: as many as fit.
  ;; (setf *calendar-months-per-row* 3)

  ;; Days with agenda entries marked only on m. Not set: t: at once.
  ;; (setf *calendar-mark-days* nil)

  ;; C-c C-s and C-c C-d ask for the date without the calendar below. Not set:
  ;; t, as Org.
  ;; (setf *org-read-date-popup-calendar* nil)

  ;; Dates asked for at the prompt, not first chosen in the calendar below (h j
  ;; k l move, m marks, u unmarks, RET writes the days chosen at the prompt).
  ;; Not set: t.
  ;; (setf *org-read-date-in-calendar* nil)
  )

;;; Org

(load-package "org"
  :config

  ;; Org's keys under the leader: SPC O links, SPC t L how links show. Those
  ;; for the agenda and the clock, SPC a, are with the other leader keys above.
  ;; (bind-key "t L" 'org-toggle-link-display :map :leader :mode 'org-mode)
  ;; (bind-key "O" nil :map :leader :label "org")
  ;; (bind-key "O l" 'insert-link :map :leader :mode '(org-mode markdown-mode latex-mode))
  ;; (bind-key "O o" 'org-open-at-point :map :leader :mode 'org-mode)
  ;; (bind-key "O s" 'org-store-link :map :leader)
  ;; (bind-key "O b" 'org-update-all-dblocks :map :leader :mode 'org-mode)

  ;;; Org: how notes look and behave

  ;; Org files open as written, not indented. Not set: t: as org-indent-mode.
  ;; (setf *org-startup-indented* nil)

  ;; Org notes open with the pictures they link to drawn among their lines, as
  ;; C-x T p does in one. Not set: none.
  ;; (setf *inline-pictures-modes* '((org-mode . t)))

  ;; Linked pictures drawn among the lines in every buffer. Not set: nil.
  ;; (setf *global-inline-pictures-mode* t)

  ;; A note's #+STARTUP: inlineimages or latexpreview shows its pictures and
  ;; formulas as it opens. Not set: nil: its words only turn them off.
  ;; (setf *org-startup-shows-pictures* t)

  ;; Those pictures, where nothing gives their width, 600 pixels wide. Not set:
  ;; t: their own width.
  ;; (setf *inline-picture-width* 600)

  ;; Formulas shown as pictures drawn with the braket package too. Not set:
  ;; amsmath and amssymb.
  ;; (setf *formula-preamble*
  ;;       (format nil "\\usepackage{amsmath}~%\\usepackage{amssymb}~%~
  ;;                    \\usepackage{braket}"))

  ;; A headline level's colour, bold or not (levels 1 to 8)
  ;; (set-face :org-level-1 :fg "#99c7ff" :bold t)

  ;; In the window, first-level headlines a quarter larger (up to 3)
  ;; (set-face :org-level-1 :height 1.25)

  ;; In the window, a level in a font and weight of its own.
  ;; (set-face :org-level-1 :font "DejaVu Sans Mono Bold")

  ;; Headlines show their stars. Not set: '("◉" "○" "✸" "✿"), by level.
  ;; (setf *org-bullets* nil)

  ;; A headline's stars before its sign shown faint, not hidden. Not set: t.
  ;; (setf *org-hide-leading-stars* nil)

  ;; List items' - + * shown as these signs. Not set: nil: as written.
  ;; (setf *org-list-bullets* '(("-" . "•") ("+" . "◦") ("*" . "▸")))

  ;; Checkboxes shown as these signs. Not set: nil: as written.
  ;; (setf *org-checkbox-signs* '(("[ ]" . "☐") ("[-]" . "◐") ("[X]" . "☑")))

  ;; - [ stays as typed. Not set: t: becomes - [ ] , the cursor after it.
  ;; (setf *org-complete-checkboxes* nil)

  ;; RET in NORMAL state on a checkbox line does nothing. Not set: t: cycles [ ]
  ;; [-] [X].
  ;; (setf *org-return-cycles-checkboxes* nil)

  ;; Tasks TODO, NEXT, DONE where a file has no #+TODO:. Not set: TODO WAIT
  ;; open, DONE CANCELLED closed.
  ;; (setf *org-standard-todo-keywords* '(("TODO" "NEXT") . ("DONE")))

  ;; C-c C-t, S-right and RET stop on CANCELLED too. Not set: they pass over
  ;; CANCELLED, which C-c X sets.
  ;; (setf *org-todo-keywords-not-cycled* nil)

  ;; NEXT in WAIT's colour. Not set: WAIT and CANCELLED have their own.
  ;; (push '("NEXT" . :org-wait) *org-todo-keyword-faces*)

  ;; RET in NORMAL state on a headline with a TODO keyword does nothing. Not
  ;; set: t: its next keyword, TODO to WAIT to DONE and round.
  ;; (setf *org-return-cycles-todo* nil)

  ;; Ticking a checkbox logs nothing. Not set: t: its state and time in a
  ;; :LOGBOOK:.
  ;; (setf *org-log-checkboxes* nil)

  ;; A TODO with [n/m] stays when all its boxes are ticked. Not set: t: becomes
  ;; DONE.
  ;; (setf *org-todo-follows-checkboxes* nil)

  ;; TAB shows drawers (:LOGBOOK:) with the rest. Not set: t: they stay folded.
  ;; (setf *org-cycle-hide-drawers* nil)

  ;; Org files open with each task's drawers and notes shown. Not set: t:
  ;; folded to one line each, TAB opens one.
  ;; (setf *org-fold-metadata* nil)

  ;; TAB never folds a list item. Not set: t: as a headline.
  ;; (setf *org-cycle-include-plain-lists* nil)

  ;; Links and entities shown as written, [[target][label]], \dollar{}. Not set:
  ;; t: links as their labels, entities as their characters; C-c C-x L.
  ;; (setf *org-link-descriptive* nil)

  ;; RET on a link a new line. Not set: t: follows it; C-c C-o still does.
  ;; (setf *org-return-follows-link* nil)

  ;; #+begin_src kitty coloured as INI; Org's names (emacs-lisp, sh) known
  ;; already.
  ;; (push '("kitty" . "ini") *org-src-languages*)

  ;; C-c C-v t makes missing directories for every block. Not set: nil: :mkdirp
  ;; yes ones.
  ;; (setf *code-files-make-directories* t)

  ;; #+BEGIN: hello :who "you" made with C-c C-c or C-c C-x C-u.
  ;; (define-dblock-writer "hello" (params)
  ;;   (format nil "Hello, ~a~%" (getf params :who)))

  ;; A clock table your way: :formatter "mine".
  ;; (define-clocktable-formatter "mine" (tables params)
  ;;   (format nil "~d minutes~%"
  ;;           (reduce (quote +) tables :key (quote second))))

  ;; Saving leaves the table of contents. Not set: t: made again under :TOC:, as
  ;; toc-org.
  ;; (setf *org-toc-on-save* nil)

  ;; How deep a note's table of contents goes when neither its tag (:TOC_4:)
  ;; nor #+OPTIONS: toc:4 gives a depth. A default, not a limit. Not set: 2.
  ;; (setf *org-toc-max-depth* 3)

  ;; Its links to the titles, not GitHub's anchors. Not set: "gh".
  ;; (setf *org-toc-style* "org")

  ;; The same for Markdown's table of contents. Not set: t.
  ;; (setf *markdown-toc-on-save* nil)

  ;;; Org: logging, the agenda, capture

  ;; Clock lines right under the headline. Not set: t: in :LOGBOOK:.
  ;; (setf *org-clock-into-drawer* nil)

  ;; Nothing noted when a task is done. Not set: :time: CLOSED: and the time.
  ;; (setf *org-log-done* nil)

  ;; Notes (state changes, repeats, notes taken) right under the planning line.
  ;; Not set: t: into the task's :LOGBOOK: drawer.
  ;; (setf *org-log-into-drawer* nil)

  ;; No note or LAST_REPEAT when a repeating task is done. Not set: :time.
  ;; (setf *org-log-repeat* nil)

  ;; The date a task had logged when it is rescheduled. Not set: nil.
  ;; (setf *org-log-reschedule* :time)

  ;; The deadline a task had logged when it changes. Not set: nil.
  ;; (setf *org-log-redeadline* :time)

  ;; The files the agenda reads, and where capture puts tasks; directories and *
  ;; ? patterns too. Not set: '("~/org/agenda.org").
  ;; (setf *org-agenda-files* '("~/notes/*.org"))

  ;; Changes made from the agenda saved at once: t for every agenda file, or a
  ;; list. Not set: nil: saved with s.
  ;; (setf *org-agenda-autosave-files* t)

  ;; The agenda lists what was closed and clocked each day. Not set: nil.
  ;; (setf *org-agenda-log-mode* t)

  ;; Deadlines listed today from 7 days before. Not set: 14.
  ;; (setf *org-deadline-warning-days* 7)

  ;; Agenda entries with this tag are told on the desktop as their time comes,
  ;; while Tuatara runs. Not set: nil, and none are told: uncomment the row to
  ;; have them told.
  ;; (setf *org-notify-tag* "notify")

  ;; Headings with this tag are reminders on the agenda: one time, no
  ;; duration, kept on their day and faint once past; nil makes none.
  ;; Not set: "reminder".
  ;; (setf *org-reminder-tag* "remember")

  ;; Minutes before its time an entry tagged :notify: is told, as well as at
  ;; it; 0 for only at it. A NOTIFY_BEFORE property says otherwise for one
  ;; entry. Not set: 10.
  ;; (setf *org-notify-before* 15)

  ;; When an entry tagged :notify: with a date and no time is told that day;
  ;; nil never. Not set: "08:00".
  ;; (setf *org-notify-day-time* "07:30")

  ;; The program that shows notifications on the desktop, the agenda's and
  ;; packages'; they are kept in *Notifications* (C-h N) too. Not set:
  ;; "notify-send".
  ;; (setf *notify-program* "/usr/bin/notify-send")

  ;; The alarms that go with an entry tagged :notify: as it is told. :flash
  ;; flashes every mode line, then keeps it lit in :mode-line-alarm until a key
  ;; is pressed: seen without being heard. :bell rings the bell on every
  ;; screen: a terminal's, over ssh too, which it may show as a flash, or the
  ;; desktop's for Tuatara's window. A sound file is played on this computer by
  ;; the first of pw-play, paplay and aplay found. Not set: none.
  ;; (setf *org-notify-alarms*
  ;;       (list :flash :bell "/usr/share/sounds/freedesktop/stereo/alarm-clock-elapsed.oga"))

  ;; The colour of the flash (the theme's error colour unless set).
  ;; (set-face :mode-line-alarm :bg "#d70000" :fg "#ffffff")

  ;; C-x a a a shows one day: :day :week :month :year or a number of days. Not
  ;; set: :week.
  ;; (setf *org-agenda-span* :day)

  ;; Weeks start on Sunday, 1 Monday to 7 Sunday; nil on today. Not set: 1.
  ;; (setf *org-agenda-start-on-weekday* 7)

  ;; No time grid on today. Not set: 8:00 to 20:00 every two hours.
  ;; (setf *org-agenda-time-grid* nil)

  ;; The agenda's first column, each line's category (its file's name or
  ;; #+CATEGORY:), 16 wide, longer ones cut short with …. Not set: 12.
  ;; (setf *org-agenda-category-width* 16)

  ;; Lines with no time of day leave the time column empty. Not set: "all
  ;; day"; nil leaves the column out.
  ;; (setf *org-agenda-untimed-text* "")

  ;; Lines of an event, a date in the text with no Scheduled: or Deadline:,
  ;; leave the column of kinds empty. Not set: "Event:"; nil leaves it out.
  ;; (setf *org-agenda-event-kind-text* "")

  ;; Lines of a date in a task's text (not its SCHEDULED: or DEADLINE:) say
  ;; Date: instead. Not set: "Task:".
  ;; (setf *org-agenda-task-kind-text* "Date:")

  ;; Lines of a reminder say this in the column of kinds; "" leaves it empty
  ;; and nil uses the event's text. Not set: "Reminder:".
  ;; (setf *org-agenda-reminder-kind-text* "Remind:")

  ;; Dates written in a heading or a checkbox's line stay in its title on
  ;; the agenda's days, as Org shows them. Not set: taken out there.
  ;; (setf *org-agenda-date-in-title* t)

  ;; No line for the time now in the grid. Not set: "← now ───".
  ;; (setf *org-agenda-current-time-string* nil)

  ;; An agenda shown is drawn again every 5 minutes, and at midnight; nil only
  ;; at midnight, when an agenda file changes and when a line turns faint.
  ;; Not set: 10.
  ;; (setf *org-agenda-refresh-minutes* 5)

  ;; C-x a a w: the tasks tagged work (u: untagged tasks)
  ;; (push '("w" "Work" :tags-todo "work" :header "Work")
  ;;       *org-agenda-custom-commands*)

  ;; C-c C-q puts tags to end at column 77, as Org; positive: to start there.
  ;; Not set: 0: a space after the text.
  ;; (setf *org-tags-column* -77)

  ;; C-c C-w moves a heading under these files' headings, to that level.
  ;; (setf *org-refile-targets*
  ;;       '((:agenda-files . 3) (:this-file . 3)
  ;;         ("~/notes/projects.org" . 2)))

  ;; Your capture templates are there, a file each; M-x
  ;; org-capture-template-copy copies one of Tuatara's (t TODO, n note, j
  ;; journal, m meeting). Not set: nil: capture-templates/ in the configuration
  ;; directory, ~/.config/tuatara/capture-templates/.
  ;; (setf *capture-template-directories* (list "~/notes/capture/"))

  ;; Capture from anywhere with C-c c (C-x a c)
  ;; (bind-key "C-c c" 'org-capture)

  ;; Org text read up to 500 elements one within another, deeper ones as
  ;; plain text. Not set: 200.
  ;; (setf *org-depth-limit* 500)

  ;; A table formula nested up to 500 deep in brackets, signs and powers,
  ;; deeper ones refused. Not set: 200.
  ;; (setf *org-formula-depth-limit* 500)
  )

(load-package "tuatara"
  :config

  ;;; Exporting: PDFs of Org and LaTeX files
  ;; M-x org-export-latex-pdf and the -buffer, -externally, -enhanced ones;
  ;; latex-export-pdf.

  ;; Lualatex first, xelatex when it fails. Not set: '("xelatex" "lualatex");
  ;; full paths for programs elsewhere.
  ;; (setf *latex-engines* '("lualatex" "xelatex"))

  ;; The enhanced export's text font, for notes setting none. Not set: the first
  ;; installed of Libertinus Serif, Noto Serif ...
  ;; (setf *latex-main-font* "Libertinus Serif")

  ;; Its sans-serif font. Not set: Libertinus Sans, Noto Sans ...
  ;; (setf *latex-sans-font* "Noto Sans")

  ;; Its font for code. Not set: your window's font when installed, else
  ;; JetBrains Mono ...
  ;; (setf *latex-mono-font* "JetBrains Mono")

  ;; Commands hiding their argument, for M-x export-check-redactions. Not set:
  ;; '("R" "D" "redact").
  ;; (setf *latex-redaction-commands* '("R" "D" "anon"))

  ;; The directory of the pictures your templates ask a note for: #+logo: a name
  ;; alone (logo.png) is the file of that name there, and a picture a template
  ;; asks for comes from it or the note's own directory, never from elsewhere.
  ;; Not set: logos/ in the configuration directory (~/.config/tuatara/logos/).
  ;; (setf *logos-directory* "~/notes/logos/")
  )

;;;; ================================================================
;;;; PROGRAMMING: language servers, formatting, Git, the terminal
;;;; ================================================================

(load-package "tuatara"
  :config

  ;;; Running a build or the tests (M-x compile)

  ;; The command M-x compile offers before you have typed one, run from the
  ;; project's root. Not set: "make -k ".
  ;; (setf *compile-command* "cargo build ")

  ;; The most of a command's output *compile* keeps; past it the output is
  ;; counted, not kept, and the end says how much was left out. Not set: 256 MB;
  ;; nil: all of it.
  ;; (setf *compile-output-limit* "1G")

  ;;; Language servers and formatting (C-c in code lists their keys)

  ;; Servers for these languages alone; '(:not markdown) all but these. Not set:
  ;; t: every one with a server.
  ;; (setf *lsp-languages* '(go rust c cpp python latex lua bash))

  ;; Your own servers before each language's usual ones: by name, or (("program"
  ;; "--stdio")); (markdown) for none.
  ;; (setf *language-servers* '((python "basedpyright") (markdown)))

  ;; Your own formatters before each language's usual ones, code on standard
  ;; input; (LANGUAGE) for none.
  ;; (setf *language-formatters* '((python "ruff" "format" "-")))

  ;; These languages formatted before each save; t: every one with a
  ;; formatter. Not set: nil: none.
  ;; (setf *format-on-save* '(rust python))

  ;; Formatters run as any program, in trusted projects only. Not set: t: shut
  ;; in the sandbox, the project read only.
  ;; (setf *format-in-sandbox* nil)

  ;; A formatter stopped after 60 seconds, nothing changed. Not set: 30.
  ;; (setf *format-seconds* 60)

  ;; What is known where the cursor rests shown after 1 second. Not set: 0.5.
  ;; (setf *lsp-idle-delay* 1)

  ;; A problem the cursor rests on said in the echo area. Not set: :box: under
  ;; the cursor; nil: not said.
  ;; (setf *lsp-diagnostics-display* :echo)

  ;; Problems underlined with dots; :line, :background on a ground of their
  ;; colour. Not set: :wave.
  ;; (setf *lsp-diagnostics-style* :dotted)

  ;; One kind's colour (also -warning, -info, -hint; their -ground faces for
  ;; :background)
  ;; (set-face :diagnostic-error :underline-colour "#ff6b6b")

  ;; A completion or a definition waits 5 seconds for its server at most, a key
  ;; stopping it. Not set: 2.
  ;; (setf *lsp-wait* 5)

  ;; Files of up to 32 MB are given to their language servers. Not set: 8 MB.
  ;; (setf *lsp-largest-document* "32M")

  ;; Messages of up to 128 MB are read from a language server. Not set: 32 MB.
  ;; (setf *lsp-largest-message* "128M")

  ;; No call's parameters in the echo area. Not set: t.
  ;; (setf *lsp-signature-help* nil)

  ;; No type or signature of the thing under the cursor in the echo area. Not
  ;; set: t.
  ;; (setf *lsp-hover-echo* nil)

  ;; The other uses of the name under the cursor not lit. Not set: t.
  ;; (setf *lsp-highlight-symbol* nil)

  ;; M-g o lists the mode's headings, not the server's names. Not set: t.
  ;; (setf *lsp-outline* nil)

  ;; No types and parameter names faint within the code. Not set: t; C-c i.
  ;; (setf *lsp-inlay-hints* nil)

  ;; What servers say of lines (3 references) faint at their ends, C-c k running
  ;; one. Not set: nil; C-c K.
  ;; (setf *lsp-code-lenses* t)

  ;; Code coloured as its server sees it. Not set: nil; C-c S.
  ;; (setf *lsp-semantic-tokens* t)

  ;; The face a kind of name is coloured in.
  ;; (push '("parameter" . :variable.other) *lsp-semantic-faces*)

  ;; Servers not told of their project's files changed by other programs. Not
  ;; set: t.
  ;; (setf *lsp-watch-files* nil)

  ;; build/ directories not watched either (target, node_modules ...)
  ;; (push "build" *lsp-watch-skipped*)

  ;;; Git (C-x g)

  ;; No marks of what changed since the last commit beside the lines of files
  ;; under git. Not set: t, the marks shown; M-x vc-gutter-mode switches.
  ;; (setf *vc-gutter-enabled* nil)

  ;; The status shows the 20 latest commits. Not set: 10.
  ;; (setf *git-recent-commits* 20)

  ;; L there lists the 1000 latest, and C-x G reads a directory's history
  ;; 1000 commits at a time. Not set: 200.
  ;; (setf *git-log-length* 1000)

  ;; TAB on a file shows the first 3000 lines of its changes, and TAB on the
  ;; line after them 3000 more. Not set: 1000.
  ;; (setf *git-diff-lines* 3000)

  ;; Each section of the status (files in conflict, not tracked, changed,
  ;; staged, ignored) lists its first 3000 files, and TAB on the line after
  ;; them 3000 more. Not set: 1000.
  ;; (setf *git-section-lines* 3000)

  ;; A status on the screen is read again at most every 5 seconds when git
  ;; changes the repository (from a terminal too), nil never: r reads it
  ;; again. Not set: 2.
  ;; (setf *git-watch-seconds* 5)

  ;; The git menus (b for branches, Z for worktrees ... in the status) show
  ;; every action. Not set: :slim, the ones most used; ~ in a status switches.
  ;; (setf *git-menus* :full)

  ;; The slim menus show moving a branch too. Not set: the actions most used:
  ;; committing, amending, rewording, extending; checking out, making,
  ;; renaming, deleting branches; stashing, applying, popping, dropping;
  ;; making, showing, deleting worktrees. C-h in a menu lists the rest.
  ;; (push 'git-branch-reset *git-slim-actions*)
  )

;;; The terminal (M-x terminal)

(load-package "terminal"
  :config

  ;; Keys kept for the editor while you type in it, the rest going to the
  ;; program. Not set: as standard.
  ;; (setf *terminal-editor-keys* '("C-x" "M-x" "C-g" "C-\\" "C-q" "C-s"))

  ;; C-g to the program, C-\ alone stopping typing there.
  ;; (setf *terminal-editor-keys*
  ;;       (remove "C-g" *terminal-editor-keys* :test #'string=))

  ;; Keys that paste into it, a shell running nothing until RET. Not set: as
  ;; standard.
  ;; (setf *terminal-paste-keys* '("C-V" "S-<insert>"))

  ;; Columns of its title in the mode line. Not set: 40; nil: none.
  ;; (setf *terminal-title-limit* 60)

  ;; Where it shows: :bottom :top :left :right, or :full, the window you are in.
  ;; Not set: :bottom.
  ;; (setf *terminal-place* :right)

  ;; At the bottom or top: rows, or a fraction of the height. Not set: 0.3.
  ;; (setf *terminal-size* 15)

  ;; At the left or right: columns, or a fraction of the width. Not set: 0.5.
  ;; (setf *terminal-width* 80)

  ;; One key to show it and type there, or hide it (the same terminal, still
  ;; running)
  ;; (bind-key "C-`" 'terminal-toggle)

  ;; What it runs. Not set: nil: your shell, $SHELL.
  ;; (setf *terminal-program* '("bash" "-l"))

  ;; Lines it keeps that have gone up off its screen. Not set: 100,000.
  ;; (setf *terminal-scrollback* 500000)

  ;; Seconds quiet before its history is compressed. Not set: 10; nil: never.
  ;; (setf *terminal-compress-after* 30)

  ;; Octets of pictures it keeps for kitty icat, yazi ... Not set: 64 MB; 0:
  ;; none.
  ;; (setf *terminal-picture-memory* "256M")
  )

;;;; ================================================================
;;;; FORENSIC: what is not text, encryption and wiping
;;;; ================================================================

(load-package "tuatara"
  :config

  ;;; Where Tuatara keeps what files leave behind

  ;; Where Tuatara keeps what files you open leave behind, as on an encrypted
  ;; drive when the system's is not: its cache (compiled packages, previews,
  ;; pages drawn, the logs), what it remembers between sessions (recent files,
  ;; places, the session, auto-saved text) and the packages it fetches. Make
  ;; each directory yourself (mkdir -m 700); while one is not there, its drive
  ;; not mounted, Tuatara keeps those things in memory and says so. Move what
  ;; is in the standard directories there first. Not set: ~/.cache/tuatara/,
  ;; ~/.local/state/tuatara/ and ~/.local/share/tuatara/packages/.
  ;; (setf *cache-directory* "/run/media/you/Data/tuatara/cache/"
  ;;       *state-directory* "/run/media/you/Data/tuatara/state/"
  ;;       *packages-directory* "/run/media/you/Data/tuatara/packages/")

  ;; What the cache keeps for you to come back to (copies of files read from
  ;; other machines, mailboxes read by readpst) is cleared this long after
  ;; you last used it, never while in use; M-x cache-manager shows it, and C-c p
  ;; there pins an entry, kept until you delete it. Not set: "1d".
  ;; (setf *cache-keep* "3d")

  ;;; Viewing what is not text: the sandbox, pictures, PDFs, office documents

  ;; The program decoding a file runs shut in by bubblewrap (bwrap), with no
  ;; network and no file but the one; M-x self-check says whether it works.

  ;; A program decoding a file may run 30 seconds. Not set: 10.
  ;; (setf *sandbox-seconds* 30)

  ;; And take 2 GB of memory. Not set: 1 GB; nil: no limit.
  ;; (setf *sandbox-memory* "2G")

  ;; A large picture (a PNG, TIFF or WebP of a hundred megapixels) may be given
  ;; up to 8 GB to be drawn, a JPEG 2000 or JPEG XL the time that size takes.
  ;; Not set: 4 GB; a JPEG needs little whatever its size.
  ;; (setf *picture-memory* "8G")

  ;; All of one file's decoding together 4 GB. Not set: 2 GB, where systemd-run
  ;; holds it; nil: no limit.
  ;; (setf *sandbox-total-memory* "4G")

  ;; Files of up to 20 GB decoded, larger ones opened as octets. Not set: nil,
  ;; no limit but the room for the decoder's copy (*cache-directory*).
  ;; (setf *sandbox-input-limit* "20G")

  ;; The decoder's copy of a file of up to 512 MB kept in memory, of a larger
  ;; one in the cache directory, a file with no name gone when done. Not set:
  ;; 256 MB; 0: every copy on the drive; nil: every copy in memory.
  ;; (setf *sandbox-memory-copy-limit* "512M")

  ;; A program's output (a decoder's, the clipboard's) taken up to 256 MB;
  ;; more, and the program is stopped, its output not taken. Not set: 64 MB.
  ;; (setf *program-output-limit* "256M")

  ;; No file decoded: pictures and PDFs as octets and text. Not set: t,
  ;; decoders shut in by bubblewrap (bwrap).
  ;; (setf *sandbox* nil)

  ;; Decoding programs may make every system call. Not set: t: mounting,
  ;; namespaces, modules, tracing, io_uring, BPF, sockets refused.
  ;; (setf *sandbox-seccomp* nil)

  ;; PDF pages dark, as the theme. Not set: nil; d in a PDF.
  ;; (setf *pdf-view-dark-pages* t)

  ;; Word, Excel, PowerPoint and OpenDocument files read as text, LibreOffice
  ;; never run. Not set: t: pages drawn by LibreOffice in the sandbox, T for
  ;; text.
  ;; (setf *office-view-pages* nil)

  ;; A note read from an office file (Word, Excel, PowerPoint, OpenDocument)
  ;; holds up to 64 million characters, the rest left out and said so. Not
  ;; set: 16 million.
  ;; (setf *office-note-size-limit* "64M")

  ;; And up to 10,000 columns of one value (a cell, a formula), cut there
  ;; ending in …. Not set: 2000.
  ;; (setf *office-value-length-limit* 10000)

  ;; O opens an untrusted picture, PDF, sound, video in the desktop's program
  ;; at once. Not set: t: asks.
  ;; (setf *open-externally-ask* nil)

  ;; Only these kinds, by their contents. Not set: pictures, PDFs, sound, video.
  ;; (setf *open-externally-kinds* '(:pdf :png :jpeg :mp4))

  ;; These MIME types in these programs. Not set: the desktop's choice.
  ;; (setf *open-externally-programs*
  ;;       '(("application/pdf" . "zathura") ("video/*" "mpv" "--fs")))

  ;; What opens them otherwise. Not set: "xdg-open".
  ;; (setf *open-externally-program* "gio open")

  ;;; Encryption and wiping

  ;; The GnuPG program for .gpg files. Not set: "gpg".
  ;; (setf *gpg-program* "/usr/bin/gpg2")

  ;; gpg-agent's pinentry asks in the terminal; :agent, :minibuffer. Not set:
  ;; :auto: its window on a desktop, else the terminal.
  ;; (setf *gpg-passphrase-from* :terminal)

  ;; No window of its risks when the minibuffer asks for a passphrase. Not set:
  ;; t.
  ;; (setf *gpg-loopback-warning* nil)

  ;; A file wiped is written over 3 times before it is deleted. Not set: 1; more
  ;; help no SSD or btrfs.
  ;; (setf *wipe-passes* 3)

  ;; tar, 7-Zip or bsdtar packing, listing or extracting an archive (rimu's c,
  ;; C-c e and Z) is stopped after an hour. Not set: a day.
  ;; (setf *archive-seconds* (* 60 60))

  ;; Unpacking an archive (Z in rimu: tar, zip, 7z, rar, ISO 9660, cpio) stops
  ;; before the drive has less than 10 GB free. Not set: 1 GB.
  ;; (setf *archive-free-reserve* "10G")

  ;; What an archive holds (C-c e in rimu) is shown up to 16 MB of its list.
  ;; Not set: 64 MB.
  ;; (setf *archive-listing-limit* "16M")

  ;; The differences of two files (= in rimu, M-x diff-files) are shown up to
  ;; 16 MB of them. Not set: 64 MB.
  ;; (setf *differences-limit* "16M")

  ;; M-x show-file-metadata names the owners of an encrypted file's keys from
  ;; your keyring (runs gpg --list-keys; the file is never given to it); nil:
  ;; the key IDs alone. Not set: :ask each time.
  ;; (setf *metadata-look-up-key-owners* t)

  ;;; Files from outside and evidence directories

  ;; Directories whose files are not trusted: files you downloaded or were
  ;; given, and projects others wrote. Your evidence directories are never
  ;; trusted besides these. A file in one opens read-only in the safe visit:
  ;; no mode, hooks or version control, nothing written beside it. A PDF,
  ;; picture, Office document or mailbox there is still shown as such, read
  ;; in the sandbox; in an evidence directory it opens as octets. O opens
  ;; only a private copy of a picture, PDF, sound or video, and asks first:
  ;; y, n, or e to trust that one file and run it. An Org note there takes
  ;; setup files and pictures only from its own directory, and a project
  ;; there runs none of its own programs (language servers, Git hooks and
  ;; filters, build commands) until you trust it. Every other file is yours
  ;; and trusted, so clone or download what others made into one of these.
  ;; :downloads is your download directory, :removable-media where drives
  ;; and disk images are mounted (/run/media/, /media/, /mnt/), :temporary
  ;; /tmp/ and /var/tmp/. Tuatara's own copies of outside files, and a file
  ;; a browser marked as downloaded, are untrusted wherever they are. "/"
  ;; trusts nothing. Not set: '(:downloads :removable-media :temporary).
  ;; (setf *untrusted-directories*
  ;;       '(:downloads :removable-media :temporary "~/Clones/"))

  ;; Evidence directories: their files always open safely, and nothing is ever
  ;; written in them. * is any one directory, ** any directories; (:name ...) a
  ;; directory's name, (:regex ...) case directories with :then the evidence in
  ;; each. The package evidence adds the word Evidence to the mode line and
  ;; copying out with a log. Not set: none, nothing checked.
  ;; (load-package "evidence"
  ;;               :source "https://github.com/Tuatara-Editor/tuatara-evidence")
  ;; (setf *evidence-directories*
  ;;       '("~/cases/*/evidence/"
  ;;         (:regex "^[0-9]{4}-[0-9]{4}$" :within "~/cases/"
  ;;          :then "evidence")))

  ;; Where a file made from one you have open is offered (a file saved out of
  ;; a PDF, the colours of a CSV file's lines) when it cannot go beside that
  ;; file: the file is evidence, or nothing may be written beside it. A
  ;; directory, ~ your home; for a file opened over ssh it is on that file's
  ;; machine, so its copies stay there. :downloads is your download directory
  ;; here, which brings them here. Where nothing may be written, copied-out/
  ;; in Tuatara's state directory. Not set: "~/".
  ;; (setf *copy-out-directory* "~/Exports/")

  ;;; Clients of a daemon

  ;; Which clients stay when their last buffer is closed: :first, the one
  ;; opened first of those running; :last, only the last one left; :all, every
  ;; one; nil, none. K in C-x C-b makes another client the one that stays.
  ;; Not set: :first.
  ;; (setf *client-kept-without-buffers* :all)

  ;;; Files on another machine (/ssh:HOST:/path)

  ;; Seconds a server has to answer each request for its files, and ssh to
  ;; connect, before the work in hand fails. Not set: 30.
  ;; (setf *remote-seconds* 60)

  ;; The most a file on another machine may hold to be shown in the preview
  ;; of its list, which P turns on. Not set: 20 MB.
  ;; (setf *remote-preview-size-limit* (* 50 1000 1000))
  )

;;;; ================================================================
;;;; FILES AND DATA: Rimu, CSV files
;;;; ================================================================

;;; Rimu: lists of directories

(load-package "rimu"
  :config

  ;; C-x d lists one, C-x C-j the current file's; in a list l opens, h goes up.

  ;; Details before each name, as ls -l. Not set: nil; I in a list.
  ;; (setf *rimu-details* t)

  ;; Permissions as d755, -644. Not set: :symbolic, drwxr-xr-x.
  ;; (setf *rimu-permissions* :octal)

  ;; Details without these: :inode :permissions :links :owner :group :size :time
  ;; :sizes :git. Not set: none.
  ;; (setf *rimu-hidden-columns* '(:inode :group))

  ;; Names starting with a dot shown. Not set: nil; H in a list.
  ;; (setf *rimu-dotfiles* t)

  ;; The latest changed first. Not set: :name; s in a list.
  ;; (setf *rimu-sort* :time)

  ;; Directories among the rest. Not set: t: first.
  ;; (setf *rimu-directories-first* nil)

  ;; Names with these endings dimmed. Not set: compiled files, backups ...
  ;; (setf *rimu-ignored-extensions* '(".o" "~"))

  ;; No preview beside the list. Not set: t; P in a list.
  ;; (setf *rimu-preview* nil)

  ;; Seconds the cursor rests on an entry before the preview shows it. Not set:
  ;; 0.1.
  ;; (setf *rimu-preview-delay* 0.3)

  ;; The preview shows up to 4 MB of a file's start. Not set: 1 MB.
  ;; (setf *rimu-preview-size* "4M")

  ;; Each entry's last commit after its name. Not set: nil; G in a list.
  ;; (setf *rimu-git-info* t)

  ;; Each entry's size, a directory's with all under it. Not set: nil; S in a
  ;; list.
  ;; (setf *rimu-directory-sizes* t)

  ;; D and x delete for good, asked twice. Not set: t: to the trash.
  ;; (setf *rimu-delete-to-trash* nil)

  ;; Lists read again only with r. Not set: t: when their directory changes.
  ;; (setf *rimu-follow-changes* nil)

  ;; A bookmark to a directory, or a list going out of a project, lists it in a
  ;; new list. Not set: t: in the list of its project used last (of no project
  ;; for a directory in none), moved there, when there is one.
  ;; (setf *rimu-reuse-lists* nil)

  ;; Copying, moving and deleting directories go down through 400 directories
  ;; one inside another; deeper is refused. Not set: 200.
  ;; (setf *directory-tree-depth-limit* 400)
  )

;;; CSV files

(load-package "csv"
  :config

  ;; C-c C-s sets the separator of one, C-x / L keeps its header at the top,
  ;; C-x / t takes its first line as a header or a record.

  ;; Fields always apart by semicolons. Not set: :detect: what the first line
  ;; has most of.
  ;; (setf *csv-separator* #\;)

  ;; The header of a CSV, or of a log once C-x / t makes one, kept at the top as
  ;; the rest scrolls. Not set: nil.
  ;; (setf *list-header-lock* t)

  ;; The first line a record like the rest, not a header naming the columns.
  ;; Not set: t.
  ;; (setf *csv-header* nil)

  ;; Every CSV and TSV file shown in columns, as M-x csv-column-mode does in
  ;; one. Not set: nil.
  ;; (setf *global-csv-column-mode* t)

  ;; Columns by major mode, before the global setting. Not set: none.
  ;; (setf *csv-column-modes* '((tsv-mode . t)))

  ;; The most columns a field takes in columns; a wider one is cut with an
  ;; ellipsis. Not set: 40.
  ;; (setf *csv-column-limit* 60)

  ;; Each separator shown as a blank in columns, as column -t prints a file;
  ;; nil shows it at the start of the blanks after its field. Not set: t.
  ;; (setf *csv-column-hide-separator* nil)
  )

;;;; ================================================================
;;;; PACKAGES: where they come from, how to load them
;;;; ================================================================

;;; Packages

;; Where packages come from: a name for a git repository anyone hosts, or for a
;; directory of your disk, for load-package's :source, each kept in
;; *package-sources*. Not set: none.
;; (package-source "mine" "https://example.org/my-packages.git")

;; A package from a source: fetched in the background the first time (the
;; repository's newest tag by date), its directory example alone, kept for the
;; next start; asked about before it is compiled and loaded. M-x package-manager
;; lists them, M-x package-update fetches them again, and M-x
;; package-remove-unused deletes what is kept of sources nothing names now.
;; (load-package "example" :source "mine")

;; Its settings and keys, set once it has loaded (for one fetched, once the
;; fetching is done): the forms after :config.
;; (load-package "example" :source "mine"
;;   :config
;;   (setf *example-arguments* "-H")
;;   (bind-key "C-c r" 'example-run :mode 'csv))

;; A block left out as a whole: :disabled with a form that gives true (t
;; always), or :if with a form that gives nil, as on another machine.
;; Not set: every block read.
;; (load-package "example" :source "mine" :disabled t)
;; (load-package "looks" :if (string= (machine-instance) "laptop")
;;   :config
;;   (setf *gui-font* "DejaVu Sans Mono 14"))

;; Loaded later, so that Tuatara starts sooner: once the editor has started
;; (:defer t), when one of its commands is first run (:commands), or when a
;; buffer is first in one of its modes (:modes). :after waits for another
;; package to load first; :init runs before it loads. Each package loaded is
;; said in *Messages* with the time it took. Not set: loaded at once.
;; (load-package "example" :source "mine"
;;   :commands example-run example-run-buffer
;;   :modes csv
;;   :after "writing"
;;   :init
;;   (setf *example-program* "/usr/local/bin/example"))

;; A version of your choosing: a tag, branch or commit as written, or "latest"
;; for the newest commit. :file names its first file when it is not example.lisp
;; or load.lisp, :directory its directory when that is not example/. Not set:
;; the newest tag.
;; (load-package "example" :source "mine" :version "v1.2.0" :directory "lisp"
;;               :file "start.lisp")

;; Only versions signed by these keys taken from a source, from the first: an
;; SSH key's fingerprint (ssh-keygen -lf KEY.pub) or a GPG key's (gpg
;; --fingerprint). Not set: whoever signed the first version taken is
;; remembered, and a later version signed by another key, or unsigned when it
;; was signed, is refused until M-x package-trust-again; unsigned sources stay
;; usable.
;; (package-source "mine" "https://example.org/my-packages.git"
;;   :signers '("SHA256:hdVZ5mzqXcO1EQf8N4u9MJvZb7TfsHkLqR2wPaXyC0s"))

;; A source over http:// or git://, whose transport is not encrypted (a server
;; inside your organisation): refused unless its load-package says :plain t.
;; (load-package "example" :source "http://git.example.org/example.git"
;;   :plain t)

;; A package from a directory of your disk, without naming a source first.
;; (load-package "mine" :source "~/src/mine/")

;; Never asked before a package is compiled and loaded. Not set: t: asked, y,
;; n, or v to read its source first.
;; (setf *package-ask-before-loading* nil)

;; Never check who signed a package's version: every version of every source
;; is taken, signed by any key or by no one, and M-x self-check says so.
;; Not set: t, versions are checked.
;; (setf *package-check-signatures* nil)

;; A package fetched may take up to 2 GB on disk, its history and files
;; together; a larger fetch is ended and its files deleted. Not set: 512 MB.
;; (setf *package-size-limit* "2G")
