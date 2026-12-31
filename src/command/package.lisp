;;;; src/command/package.lisp --- Package definition for tuatara.command.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.command
  (:use #:cl #:alexandria)
  (:import-from #:tuatara.runtime #:define-record #:refuse #:define-setting #:quit #:quit-words #:publish)
  (:import-from #:tuatara-user #:*use-system-clipboard* #:*cursor-shape* #:*cursor-colour* #:message #:current-buffer
                #:*split-cursor-shape* #:*split-cursor-colour*
                #:*messages-kept* #:*mode-line-name-limit* #:*gui-title* #:place-buffers #:*split-height-threshold*
                #:*split-width-threshold* #:*show-completion-count* #:*prompt-above-candidates* #:*key-hint-rows*
                #:*backtrace-on-error*)
  (:import-from #:tuatara.buffer #:live-buffer-p)
  (:import-from #:tuatara.display #:escape-controls #:shown-name)
  (:import-from #:tuatara.io #:sandbox-outcome-words)
  (:documentation "Events, keymaps and key-sequence reading in precedence order, interactive calls,
hooks, the minibuffer core, the modal state slot.")
  (:export #:escape-controls #:escape-format-tildes)
  (:export #:buffer-owned-keymap #:buffer-given-directory #:buffer-mode-name #:buffer-kind)
  (:export #:keymap #:keymap-p #:make-keymap #:define-key #:define-keys #:label-keys #:lookup-key #:keymaps-lookup
           #:map-keymap-bindings #:keymap-parent #:keymap-entries #:keymap-name #:unbind-commands-if
           #:define-command #:define-command-alias #:key-only-command-p #:find-command #:command-symbol
           #:*commands*
           #:*keymaps-generation* #:forget-command #:install-command #:command-made-while-running-p
           #:quit #:keyboard-quit-signal #:editor #:editor-p #:make-editor #:*editor* #:current-buffer
           #:selected-window-buffer
           #:*current-buffer* #:with-buffer-current #:buffer-list #:host-command-refusal #:sandbox-outcome-words
           #:host-matches-later #:host-command-state #:host-restore-command-state #:*command-running*
           #:sandbox-shown-paths #:host-run-command #:call-command #:once-at-cursors-p #:alias-target
           #:editor-host #:current-window
           #:repeat-hint #:message #:say-with-command-messages #:*messages-gathered* #:*said-at*
           #:*exit-functions* #:*exit-code*
           #:cursor-look #:*cursor-colour-functions* #:echo #:*messages-kept* #:log-message #:add-to-log
           #:messages-buffer #:log-buffer #:host-messages-made #:read-string #:finish-minibuffer
           #:minibuffer-previous-history #:read-typed-answer
           #:minibuffer-next-history #:echo-question-p #:yes-or-no-p* #:y-or-n-p* #:read-password #:wipe-string
           #:*minibuffer-hidden* #:show-buffer #:run-editor #:visit-startup-files #:host-visit-file
           #:host-visit-standard-input #:command-loop #:redisplay #:redisplay-or-say
           #:quit-key-p #:*keys-as-typed* #:wait-interruptibly #:wait-until-interruptibly #:wait-while-interruptibly
           #:run-and-wait-interruptibly #:wait-for-clipboard-text #:give-up-waiting #:*commands-reading-keys*
           #:ending-p #:host-ending-asked-p #:frame-closing-p #:*ending-commands* #:*ending-under-way*
           #:question-unanswerable-p
           #:editor-unread #:editor-deferred #:running-editor #:defer-action #:note-work-goes-on #:call-with-editor-held
           #:away-from-editor-p #:on-editor-thread-p #:wake-editor #:later #:later-p #:take-answer
           #:editor-frontend #:editor-window #:editor-global-keymap #:editor-state-keymap #:editor-minibuffer-keymap
           #:editor-message #:editor-kill-ring #:editor-running #:editor-last-command #:editor-this-command
           #:editor-prefix-argument #:prefix-argument #:prefix-count #:set-prefix #:prefix-given #:call-without-prefix
           #:editor-mode-line-function #:editor-cursor-shape-function
           #:editor-post-command-functions #:buffer-directory #:editor-minibuffer-active #:editor-pending
           #:editor-this-key #:editor-self-insert-command #:minibuffer-insert #:replace-minibuffer-text
           #:mark-minibuffer-deletion #:delete-marked-minibuffer-text #:drop-offered-text
           #:*minibuffer-question-keymap* #:editor-collecting-prefix #:universal-argument #:insert-pasted-text
           #:editor-fallback-keymap #:*mode-line-functions* #:*mode-line-window* #:*mode-line-lead-functions*
           #:*mode-line-name-functions*
           #:host-startup-buffer #:*line-highlight-functions*
           #:resize #:run-command #:handle-key #:default-mode-line
           #:candidate #:make-candidate #:candidate-string #:candidate-annotation #:candidate-value #:candidate-result
           #:candidate-group #:candidate-columns #:candidate-suffix #:candidate-rank #:candidate-ranked
           #:group-candidates #:match-spans
           #:join-fields #:fit-fields #:fields-columns #:panel-columns
           #:filter-candidates #:component-match #:first-sentence #:where-is #:prefix-entries
           #:set-key-label #:key-label
           ;; keys named in text
           #:substitute-command-keys #:format-with-keys #:unmark-keys #:text-spans #:mark-key #:key-mark-p
           #:escape-key-marks
           #:+key-open+ #:+key-close+ #:key-description< #:command-key
           #:host-keymap-named #:keymap-summary #:valid-key-text-p #:host-key-keymaps
           #:completing-read #:completing-read-value #:key-waiting-p #:completion #:editor-completion #:editor-key-hints
           #:editor-width #:editor-height
           #:active-keymaps #:*root-mode-keymap* #:host-state-keymaps #:host-show-prefix-help #:resolve-keys
           #:panel-rows #:input-components #:components-score
           #:*highlight-functions* #:add-highlight-function #:remove-highlight-function
           #:*view-change-functions* #:look-at-views-again #:*key-hint-focus-functions*
           #:*job-highlight-functions*
           #:*syntax-highlight-functions* #:*text-highlight-functions* #:window-highlights-for #:window-syntax
           #:read-key #:read-key-choice #:discard-typed-ahead #:*typed-ahead-answers* #:read-event #:*tick-functions*
           #:*last-input-time* #:seconds-idle
           #:*after-tick-functions*
           #:save-now-words
           #:*title-functions* #:*background-work* #:*tick-interval* #:run-tick-functions
           #:*gutter-providers* #:add-gutter-provider #:gutter-width #:gutter-width-except #:window-margin-for
           #:gutter-cells #:*gutter-separator* #:*ruler-functions*
           #:editor-minibuffer-prompt #:editor-minibuffer-text #:editor-minibuffer-point
           ;; windows
           #:editor-windows #:frames-windows
           #:ring-bell #:mode-line-alarm-start #:editor-frames #:editor-frame #:frame-window #:frame-frontend
           #:open-frame #:open-frame-asked-for #:*most-frames* #:remove-frame
           #:do-frames-windows #:*question-variables*
           ;; clients
           #:client #:client-p #:make-client #:current-client #:editor-clients #:frame-client #:client-frontend
           #:client-remote
           #:client-number #:client-directory #:client-environment #:client-began #:client-ended
           #:client-startup-buffers #:client-exit-code #:client-exit-words #:client-endings #:add-client #:end-client
           #:client-frames #:client-buffers #:client-sees-buffer-p #:buffer-clients #:join-client
           #:client-shown-buffer-p #:client-heir #:hand-buffer-over #:call-for-frame #:carrying-work #:work-unseen-p
           #:*work-of-no-one* #:*ended-client-work-functions*
           #:keep-for-every-client #:buffer-for-every-client-p #:client-own-buffer-p
           #:*buffers-for-every-client* #:*client-end-functions* #:editor-idle-frontend #:idle-frame-p
           #:keep-idle-frame #:client-group-words #:*client-variables* #:*key-directory-variable*
           #:editor-key-directories #:forget-gone-key-directories #:client-variable-p #:client-far-p
           #:*buffers-asked-about* #:buffer-held-by-question-p
           #:select-frame #:call-in-frame #:follow-settings #:*display-generation* #:editor-job-waker #:buffer-window
           #:buffer-windows #:editor-selections #:one-window-p #:fit-windows #:select-window #:split-window
           #:remove-window #:only-window #:swap-windows #:rotate-window-states #:window-towards
           #:window-cursor-cell #:window-at-cell #:window-text-cell #:window-cell-position #:most-recent-window
           #:place-buffers #:*buffer-places* #:*places* #:buffer-place #:buffer-place-p #:buffer-place-which
           #:buffer-place-place #:buffer-place-size #:buffer-place-keep #:buffer-place-select
           #:buffer-place-for #:buffer-place-fits-p #:buffer-mode-named-p #:display-buffer #:display-buffer-at
           #:pop-to-buffer #:leave-window #:replace-buffer-in-windows
           #:replacement-buffer #:new-buffer #:host-new-buffer #:abbreviated-path #:other-buffer #:buffers-in-use-order
           #:note-selected-buffer #:*buffer-order* #:live-buffer-p #:*split-height-threshold* #:*split-width-threshold*
           #:*window-divider*
           ;; repeating
           #:define-repeat-keys #:*repeat-maps* #:*not-repeatable* #:editor-repeatable #:editor-repeat-map
           ;; recorded keys
           #:start-keys-recording #:stop-keys-recording #:drop-command-keys #:keys-recording-p #:keys-playing-p
           #:quit-while-playing-p #:quit-play #:pending-quit-p #:*problem-noted*
           #:play-keys #:note-command-failed #:*keys-play-progress*
           #:*show-completion-count* #:*prompt-above-candidates* #:completion-count-prefix #:*panel-max-rows*
           #:define-menu #:open-menu #:keep-menu-open #:menu-named #:menu-entry-argument #:menu-entry-command
           #:menu-groups #:menu-entries #:menu-arguments #:menu-open-p #:host-show-help
           #:host-call-with-details #:call-with-question-details #:*question-details-refresh*
           #:details-lines #:details-pieces #:details-kept-p #:details-shortened #:*question-rows-over*
           #:*question-last-command* #:editor-menu
           #:set-transient-map #:clear-transient-map #:editor-transient-map #:editor-transient-keep
           #:editor-transient-exit #:editor-pre-command-functions #:rectangle-rows
           #:rectangle-live-p #:end-rectangle #:rectangle-point-column #:keep-rectangle-column
           #:rectangle-columns #:region-rectangle-rows #:*other-cursor-functions* #:*point-marked-functions*
           #:*answer-replay* #:*mode-line-place-functions*
           #:*this-command-keys* #:this-command-keys
           #:*command-undo-since* #:*command-notes* #:editor-transient-fresh #:*dropped*
           #:*backtrace-on-error* #:host-show-backtrace #:*backtrace-frames* #:capture-backtrace
           ;; completing a word in the text
           #:complete-in-text #:complete-in-minibuffer #:popup-insert #:*popup-insert-functions* #:close-popup
           #:show-note #:close-note #:editor-note #:*note-limits* #:editor-popup #:popup-p #:popup-target
           #:popup-candidates #:popup-index
           #:*popup-keymap* #:*popup-chosen-keymap* #:*popup-rows* #:*popup-reach* #:editor-minibuffer-completer
           #:splice-row #:lay-boxes-over))
