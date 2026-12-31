;;;; lisp/git/package.lisp --- Package definition for tuatara.git.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

;; UIOP's define-package, as the names taken from the defaults may be defined
;; in files loaded after this one: each is made in TUATARA.DEFAULTS here, the
;; symbol that file then defines
(uiop:define-package #:tuatara.git
  (:use #:cl #:tuatara.command #:tuatara.modes #:tuatara.dates #:tuatara-user)
  (:import-from #:tuatara.io #:directory-name)
  (:import-from #:tuatara.runtime #:define-record #:reporting-errors #:handling-errors-reported
                #:ignoring-errors-reported #:refusal #:refuse
                #:define-setting #:user-count-number)
  (:import-from #:tuatara.defaults
                #:*after-save-functions* #:ask-project-trust #:ask-unrecorded #:buffer-in-mode #:buffer-remote
                #:call-answering-ssh #:check-not-saving #:column-text #:*command-refusal-functions* #:commands-for-mode
                #:conflict-look-through #:declare-list-kind #:delete-private-directory #:diff-files #:diff-mode
                #:directories-followed-changed #:directory-holds-evidence-p #:drop-selection #:entry-lines
                #:entry-list-keys #:entry-member #:*file-changing-commands* #:finish-in-play #:follow-directories-for
                #:forget-abandoned-directories #:fresh-made-buffer #:git-commit-mode #:git-rebase-mode #:*global-keymap*
                #:goto-shown #:kill-text #:killed-job-buffer-p #:list-entries #:list-entry-at #:list-entry-noun
                #:list-folded
                #:list-section-at #:list-step-entry #:list-toggle-all-folds #:list-toggle-fold #:list-toggle-section
                #:list-visit #:*made-text-keymap* #:make-owned-directory #:make-rimu-listing #:marked-directory
                #:mode-for-shown-text #:names-shown #:new-private-directory #:open-externally #:paths-changed
                #:plain-path-p #:private-cache-directory #:project-look-only-reason #:project-trusted-p
                #:quit-window #:read-native-path #:read-new-native-path #:read-whole-number #:real-directory
                #:remote-name-p #:rename-path-following #:render-made-table-list #:render-pieces #:rimu-archive-list
                #:rimu-buffer-name #:rimu-column-allowed-p #:rimu-column-in-background #:rimu-diff #:rimu-directory-p
                #:rimu-display-show #:*rimu-disk-commands* #:rimu-duplicates #:rimu-enter #:rimu-find #:rimu-find-text
                #:rimu-git
                #:rimu-goto-file #:rimu-home #:*rimu-keymap* #:rimu-last-directory #:rimu-list-directory #:rimu-list-p
                #:rimu-make-list #:rimu-mode #:rimu-path #:rimu-quick-edit #:rimu-reading-layout #:rimu-rewound
                #:rimu-set-column
                #:rimu-show-directory #:rimu-show-layout #:rimu-show-nearest #:rimu-source #:rimu-source-buffer-name
                #:rimu-source-call-with-entry #:rimu-source-listing #:rimu-source-open #:rimu-source-refusal-words
                #:rimu-source-shown #:rimu-source-taken #:rimu-source-top #:rimu-toggle #:rimu-toggle-picture
                #:rimu-update #:sandbox-time-zone #:save-buffer-with-care #:save-buffers-kill-editor #:say-in-background
                #:section-entry-p #:sectioned-pieces #:set-made-text #:show-file-metadata #:show-list-text #:shown-file
                #:special-mode #:ssh-window-askpass #:ssh-asking-script-path #:ssh-error-path
                #:ssh-log-arguments #:ssh-log-lines #:ssh-refusal-words #:ssh-said-words #:ssh-written #:system-ssh
                #:table-list-rows #:text-columns
                #:trash-changed #:trash-path-untrusted #:*trust-changed-functions* #:trusted-project-key
                #:trusted-project-key-current-p
                #:view-made-text #:visit-entry #:visit-path)
  (:documentation "Git from the editor. Every git command is run, never
through a shell nor on the editor's thread, with what keeps a repository not
trusted from running anything of its own. It has the status, log, commits,
branches, history and the rest of the git command, as git users expect them,
and rimu's git column and its lists of a directory as a commit left it. Other
parts of the editor run git through what is exported here.")
  (:export #:install-git #:forget-old-git-shadows-later
           ;; running git, for the change gutter, rimu, trust and packages
           #:run-git #:run-git-program #:*git-ssh-directory* #:git-network-environment
           #:git-failure-words #:git-hash-p #:git-address-p
           #:repository-top #:git-stamps #:*git-look-seconds* #:git-blob-octets #:git-object-name))
