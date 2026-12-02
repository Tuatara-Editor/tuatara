;;;; lisp/lsp/package.lisp --- Package definition for tuatara.lsp.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

;; UIOP's define-package, as the names taken from the defaults may be defined
;; in files loaded after this one: each is made in TUATARA.DEFAULTS here, the
;; symbol that file then defines
(uiop:define-package #:tuatara.lsp
  (:use #:cl #:tuatara.command #:tuatara.modes #:tuatara.dates #:tuatara-user)
  (:import-from #:tuatara.buffer #:buffer-read-only-p)
  (:import-from #:tuatara.runtime #:define-record #:reporting-errors #:handling-errors-reported
                #:ignoring-errors-reported #:refusal #:refuse
                #:run-hook-until-success #:define-setting #:user-count-number)
  (:import-from #:tuatara.defaults #:point
                #:*after-save-functions* #:*before-save-functions*
                #:*outside-work-functions* #:*places-in-force* #:*save-path* #:*save-then*
                #:*file-renamed-functions* #:*selection-ranges-functions* #:*trust-changed-functions*
                #:*language-server-state-functions*
                #:add-gutter-provider #:buffer-in-mode #:buffer-language #:buffer-indent-tabs-p #:buffer-tab-width
                #:buffer-visiting
                #:commands-for-mode #:directories-followed-changed #:entry-list-keys #:follow-directories-for
                #:forget-project-trust
                #:glob-alternatives
                #:glob-match #:go-to-definition
                #:goto #:goto-shown #:indent-lines #:indent-region #:language-key #:language-modes #:language-name
                #:language-p
                #:keep-shown-current #:keeping-list-selected #:list-entry-noun #:list-visit #:make-definition
                #:make-snippet #:marked-directory
                #:mode-completion-at-point #:mode-language #:mode-find-definitions #:mode-finds-definitions-p
                #:mode-name-at-point #:mode-outline
                #:org-block-header-arguments #:org-blocks-key #:org-buffer-parse #:org-buffer-parts
                #:org-commented-p #:org-commented-ranges #:org-mode #:org-node-children #:org-node-type
                #:org-parse-current-p #:org-parse-tree #:org-part-at #:org-part-code-lines #:org-part-index
                #:org-part-start #:org-parts-count #:org-property #:org-src-language #:org-tangle-file-name
                #:path-uri #:places-buffer #:places-name
                #:prog-mode #:project-root #:project-trusted-p #:push-xref-marker #:put-snippet #:line-edits
                #:put-text-by-lines
                #:region-or-point #:render-pieces #:untrusted-path-p #:untrusted-reason #:save-buffer-with-care
                #:say-places-end #:selected-region-or-say #:show-definitions #:show-help #:special-mode #:src-block
                #:step-place #:trusted-when-asked-p #:uri-path #:use-places #:visit-entry #:visit-path
                #:walk-directory #:word-bounds-at #:xref-find-definitions #:xref-go-back)
  (:documentation "Language servers and formatters: a server run for each project and language,
files kept in step with it, and what it knows shown in the editor (what it
found wrong, completion, definitions, hints, symbols, folds, the code blocks
of Org notes); a formatter run on a buffer before it is saved. The rest of the
editor installs it and asks what tools a language has here.")
  (:export #:install-lsp #:install-diagnostics-place #:language-tools-words #:*brought-language-servers-directory*
           #:language-server-program-name-p #:language-server-programs-here))
