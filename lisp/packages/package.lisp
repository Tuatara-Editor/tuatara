;;;; lisp/packages/package.lisp --- Package definition for tuatara.packages.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

;; UIOP's define-package, as the names taken from the defaults may be defined
;; in files loaded after this one: each is made in TUATARA.DEFAULTS here, the
;; symbol that file then defines
(uiop:define-package #:tuatara.packages
    (:use #:cl #:tuatara.command #:tuatara.modes #:tuatara.dates #:tuatara-user)
  ;; a parameter of this name, apart from Common Lisp's function
  (:shadow #:compile)
  (:import-from #:tuatara.io #:directory-name)
  (:import-from #:tuatara.runtime #:define-record #:reporting-errors #:handling-errors-reported
                #:ignoring-errors-reported #:refusal #:refuse
                #:define-setting #:user-count-number)
  (:import-from #:tuatara.git
                #:git-failure-words #:git-address-p #:git-hash-p #:*git-ssh-directory* #:git-network-environment
                #:run-git-program)
  (:import-from #:tuatara.defaults
                #:*display-toggles* #:*global-keymap* #:*init-file-stop* #:init-file-trouble
                #:*init-form-line* #:note-unsettled-directories #:settle-directories
                #:init-form-failure-words #:init-form-failure-kind #:note-init-file-failure
                #:forget-package-init-failures
                #:evaluate-form-of-init-file #:*load-package-gave-nil* #:*mode-commands*
                #:act-on-list #:ask-list-question #:buffer-in-mode #:call-with-ssh-directory
                #:commands-for-mode #:config-file
                #:define-state-list #:delete-entries #:delete-private-directory #:memory-bases #:new-memory-directory
                #:display-toggle-name #:editor-package-p #:name-near-p
                #:entry-list-keys #:entry-preview-again #:entry-preview-keys #:entry-preview-width
                #:data-file-text #:after-key-import #:gpg-failure-words #:gpg-home #:gpg-in-background #:gpg-run
                #:*gpg-listing-seconds*
                #:escape-path #:field-line-key #:gpg-signatures #:gpg-status-lines #:gpg-vouched-names
                #:init-file-text #:keep-shown-current
                #:list-entry-at
                #:list-entry-noun #:list-mark-face
                #:list-mark-sign #:list-preview-p #:list-question #:map-text-forms #:mark-from-outside
                #:marked-list-mode #:mode-named
                #:attachment-file-name #:outside-program-install-words #:file-sha256 #:sha256-hex-p
                #:call-with-program-shut-in
                #:sum-source #:user-program-path #:preview-entry
                #:render-table-list #:rimu-show-directory
                #:set-dumpable #:show-help #:side-preview-note #:state-line-fields #:state-list-drop
                #:state-list-entries #:state-list-find #:state-list-put #:table-columns-width #:unescape-path
                #:unmark-list #:visit-entry #:work-later)
  (:documentation "Packages: where they come from, fetched in the background, checked, asked
about, compiled apart from the editor, loaded and listed. The rest of the
editor installs it, reads the init file with the packages it loads timed,
makes a package's settings, and runs a compile of a package asked for in a
process of its own; a package repository's tests load its package through
LOAD-PACKAGE-FOR-TEST.")
  (:export #:install-packages #:packages-directory #:call-with-start-packages #:package-setting-name-p
           #:define-package-setting
           #:declare-package-needs #:*package-needs* #:package-need-state #:package-program #:package-refusals
           #:claim-package-setting #:compile-package-child #:load-package-for-test
           #:sandbox-call #:sandbox-call-report #:sandbox-call-child #:*sandbox-call-variable*
           #:sandbox-call-heap))
