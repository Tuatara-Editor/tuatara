;;;; src/display/package.lisp --- Package definition for tuatara.display.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.display
  (:use #:cl #:alexandria)
  (:import-from #:tuatara-user #:*window-min-height* #:*window-min-width* #:*scroll-margin* #:*scroll-recenter*)
  (:import-from #:tuatara.runtime #:define-record #:define-setting #:control-char-display
                #:*direction-controls* #:in-ranges-p #:line-separator-code-p #:invisible-code-display
                #:*invisible-characters* #:mark-code-p #:hiding-code-p #:hiding-at-p #:raw-byte-display
                #:escape-controls #:publish #:published #:with-scratch-vectors)
  (:import-from #:tuatara.buffer #:hex-view-p)
  (:documentation "The layout engine producing glyph rows from snapshots and window state; faces,
fonts, rich cells, windows and frames.")
  (:export #:buffer-header-line #:static-header-line #:add-replacements #:remove-replacements #:buffer-replacements-p
           #:buffer-replacements #:*replacements-generation*)
  (:export #:escape-controls #:shown-name)
  (:export #:*direction-controls* #:in-ranges-p #:fit-columns #:pad-columns #:shorten-string #:shorten-told
           #:fill-words #:*screen-column-reach*)
  (:export #:char-columns #:cluster-columns #:mark-code-p #:*mark-base* #:string-columns #:string-column-starts
           #:chars-in-columns #:docstring-paragraphs #:next-tab-stop #:char-display #:control-char-display
           #:raw-byte-display #:*invisible-characters* #:invisible-code-p #:hiding-code-p #:hiding-at-p
           #:misleading-code-p #:line-separator-code-p #:invisible-code-display
           #:host-invisible-characters-p #:invisible-characters-of
           #:row #:row-p #:row-string #:row-bytes #:row-start #:row-end #:row-columns #:row-continuation-p #:row-last-p
           #:row-shown-end #:row-truncated-p
           #:row-column-of #:buffer-folds #:fold-region #:unfold-region #:unfold-ranges #:unfold-all #:fold-at
           #:fold-hiding #:range-folded-p #:fold-from #:fold-before #:folds-cut #:folds-hiding #:hold-folds
           #:release-folds #:folds-now #:folds-hide-line-p #:filters-hide-line-p
           #:hide-ranges #:hidden-bounds #:hidden-stretch-at #:hidden-touched-p #:buffer-hides-p #:hidden-edit-p
           #:hidden-leading-p
           #:shown-parts #:unhidden-parts #:hidden-lines
           #:shown-ranges #:note-shown-spans #:lines-left-out #:visible-line-start #:visible-line-end
           #:point-out-of-folds
           #:*fold-ellipsis* #:row-faces #:row-char-bytes #:row-spans #:row-extend #:merge-face #:apply-highlights
           #:layout #:point-row-column #:scan-columns
           #:face #:define-face #:find-face #:faces-named-p #:set-face-attributes #:add-face #:faces-version
           #:resolve-face-spec #:face-ground #:cursor-colour
           #:resolve-face-underline-colour #:combine-faces #:resolve-face-font #:*row-scaling* #:row-scale #:text-scale
           #:row-float-start
           #:face-attribute #:*theme-applied-functions* #:add-theme-function #:remove-theme-function
           #:*faces* #:*face-generation* #:*theme-generation*
           #:make-face-cache #:face-cache-table
           #:face-doc #:face-fg #:face-bg #:face-bold #:face-italic #:face-underline #:face-reverse #:face-dim
           #:face-extend #:face-font #:face-inherit #:face-underline-colour #:face-height #:*basic-colour-names*
           #:face-base #:face-name #:register-face
           #:theme #:define-theme #:register-theme #:apply-theme #:find-theme #:theme-names #:*themes* #:*current-theme*
           #:theme-name #:theme-doc #:theme-specs #:theme-settings #:theme-palette #:theme-faces-from #:theme-colourless
           #:theme-role-colour #:face-attribute-in-theme #:theme-source #:theme-chain #:role-p
           #:parse-hex-colour #:colour-hex #:mix-colours #:softer-shade #:readable-text-colour #:displayable
           #:colour-components #:relative-luminance #:contrast-ratio #:basic-colour-index
           #:nearest-palette-index #:palette-colour #:set-user-face #:*user-face-settings*
           #:reader #:make-reader #:reader-next #:reader-position
           #:window #:make-window #:window-buffer #:window-start #:call-keeping-window-starts
           #:call-keeping-window-lines #:window-width #:window-height #:window-wrap
           #:window-hscroll #:refresh-window-history #:line-prefix-columns #:*layout-probe* #:window-goal-column
           #:window-rows #:window-margin
           #:window-layout #:window-point-position #:large-column #:window-line-scale #:window-text-width
           #:window-rows-drawn #:window-row-top #:window-row-at #:window-float-in-force #:window-float-function
           #:window-ensure-point-visible #:step-lines #:window-scroll #:window-recenter #:display-column #:code-columns
           #:window-page-sideways #:advance-column #:screen-slice-keys #:buffer-slice-keys #:buffer-screen-column
           #:buffer-move-to-screen-column #:buffer-screen-slice #:scroll-lines
           #:host-tab-width #:sensible-tab-width #:tab-width-of #:host-soft-wrap #:host-text-width #:window-wraps-p
           #:window-layout-rows #:window-row-start #:rows-back #:row-away #:window-fill-to-end
           #:window-point #:window-point-anchor #:window-start-anchor #:window-divider #:window-use-time
           #:window-full-height
           #:window-header-rows #:window-text-top
           #:window-kept #:window-quit-restore #:window-previewing #:window-history #:*window-history-length*
           #:set-window-buffer #:remember-window-buffer #:forget-window-buffer #:window-state #:set-window-state
           ;; the layout of windows
           #:area #:area-parent #:area-share #:area-left #:area-top #:area-width #:area-height
           #:area-root #:area-windows #:area-extent #:area-least #:arrangement-of
           #:split #:split-arrangement #:split-children #:*window-min-height* #:*window-min-width*
           #:layout-area #:trim-area-bottom #:split-area #:replace-area #:delete-area #:window-in-direction
           #:turn-layout #:balance-area #:resize-area #:split-percentages
           ;; the hex view
           #:hex-view-p #:hex-point #:hex-layout #:hex-row-start #:+hex-row+ #:row-mixed
           ;; right-to-left text
           #:row-end-column #:row-position-at #:host-text-direction #:right-to-left-code-p #:joined-arabic
           #:right-to-left-face-p #:arabic-joining #:mirrored-char
           #:make-bidi-cache))
