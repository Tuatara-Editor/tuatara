;;;; lisp/lsp/package.lisp --- Package definition for tuatara.lsp.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

;; UIOP's define-package, as the names taken from the defaults may be defined
;; in files loaded after this one: each is made in TUATARA.DEFAULTS here, the
;; symbol that file then defines
(uiop:define-package #:tuatara.lsp
  (:use #:cl #:tuatara.command #:tuatara.modes #:tuatara.dates #:tuatara-user)
  (:import-from #:tuatara.buffer #:buffer-read-only-p)
  (:import-from #:tuatara.runtime #:define-record #:failure-words #:reporting-errors
                #:handling-errors-reported #:ignoring-errors-reported #:refusal #:refuse
                #:run-hook-until-success #:define-setting #:user-count-number #:wait-on #:publish #:published)
  (:import-from #:tuatara.defaults
                #:add-gutter-provider #:*after-save-functions* #:*before-save-functions* #:buffer-in-mode
                #:buffer-indent-tabs-p #:buffer-language #:buffer-tab-width #:buffer-visiting #:commands-for-mode
                #:delete-private-directory #:directories-followed-changed #:entry-list-keys #:*files-renamed-functions*
                #:follow-definition #:follow-directories-for #:forget-project-trust #:give-up-waiting-saves
                #:glob-alternatives #:glob-match #:goto #:goto-shown #:indent-lines #:indent-region
                #:keep-shown-current #:keeping-list-selected #:language-key #:language-modes #:language-name
                #:language-p #:*language-server-state-functions* #:line-edits #:list-entry-noun #:list-visit
                #:make-definition #:make-snippet #:make-waiting-saves #:marked-directory #:mode-completion-at-point
                #:mode-find-definitions #:mode-finds-definitions-p #:mode-language #:mode-name-at-point #:mode-outline
                #:names-shown #:new-memory-directory #:org-block-shown #:org-blocks-key #:org-blocks-tangle-files
                #:org-buffer-parse #:org-code-line #:org-code-line-reader #:org-commented-ranges #:org-mode
                #:org-note-source-blocks #:org-parse-current-p #:org-source-block-edge #:org-src-language
                #:*outside-work-functions* #:path-uri #:places-buffer #:*places-in-force* #:places-name #:point
                #:prog-mode #:project-root #:project-trusted-p #:push-xref-marker #:put-off-save #:put-snippet
                #:put-text-by-lines #:region-or-point #:render-pieces #:result-refusal #:save-buffer-with-care
                #:*save-path* #:*save-then* #:*saves-to-come* #:say-places-end #:say-with-save #:selected-region-or-say
                #:*selection-ranges-functions* #:show-definitions #:show-help #:special-mode #:step-place
                #:*trust-changed-functions* #:trusted-when-asked-p #:undone-said #:untrusted-path-p #:untrusted-reason
                #:uri-path #:use-places #:visit-entry #:visit-path #:waiting-saves #:walk-directory #:word-bounds-at
                #:xref-find-definitions #:xref-go-back)
  (:documentation "Language servers and formatters: a server run for each project and language,
files kept in step with it, and what it knows shown in the editor (what it
found wrong, completion, definitions, hints, symbols, folds, the code blocks
of Org notes); a formatter run on a buffer before it is saved. The rest of the
editor installs it and asks what tools a language has here.")
  (:export #:install-lsp #:install-diagnostics-place #:language-tools-words #:*brought-language-servers-directory*
           #:language-server-program-name-p #:language-server-programs-here))
