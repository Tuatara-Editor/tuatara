;;;; src/text/package.lisp --- Package definition for tuatara.text.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.text
  (:use #:cl #:alexandria)
  (:import-from #:tuatara.runtime #:define-record #:one-line #:control-code-p #:define-c-function #:+o-cloexec+
                #:line-control-code-p #:duplicate-fd #:with-scratch-vectors)
  (:documentation "The text model: a rope of UTF-8 leaves with cached counts, mapped files, edit
batches, versions and anchors.")
  (:export #:escape-sequence-end #:sgr-parameters #:sgr-changes #:c1-control-p #:xml-entity #:xml-tag-end
   #:xml-section-end #:xml-declaration-end #:map-xml-pieces
   #:html-fetches
   #:xml-text-value #:xml-name #:xml-attribute #:xml-flag-p #:xml-children #:xml-child #:xml-root #:xml-local-name
   #:xml-unprefixed
   #:xml-local-children #:xml-find-all #:xml-outermost #:xml-all-text
   #:xml-first-text #:xml-parse #:*xml-deepest* #:*xml-most-elements* #:xml-escape
   #:xml-elements #:xml-element #:xml-top-elements #:xml-element-inner #:xml-element-inside #:xml-replace-elements
   #:xml-value #:xml-map-attributes #:xml-name-end-p #:xml-standard-names
   #:octet-at #:octets-integer #:octets-signed #:fits-octets-p #:octets-put-integer #:octets-at-p #:base64-value
   #:base64-octets
   #:base64-string
   #:octets-ascii #:octets-search #:octets-find #:needle-at-p #:scan-chunk #:scan-chunk-backward
   #:+near-octets+
   #:command-words #:shell-quoted #:software-version-numbers #:software-version-at-least-p #:count-substring #:spaces
   #:octets-words #:free-numbered-name
   #:utf-16-text #:utf-16-octets #:octets-text #:make-octet-counter #:fold-content-line #:content-text-escaped
   #:content-parameter-text
   #:parse-decimal #:ascii-digit-p #:whole-number #:split-words #:number-formatter
   #:merge-ranges #:ranges-octets #:ranges-meet-p #:ranges-overlap-p
   #:*blank-characters* #:blank-char-p #:apostrophe-p #:string-at-p #:unescape-with #:lowercase-hex-p #:+fnv-offset+
   #:+fnv-prime+ #:octets-hash #:rope-hash
   #:string-hash #:nul-fields
   ;; JSON
   #:json-read #:json-path-bounds #:json-write #:json-object #:json-get #:json-integer #:json-text #:json-items
   #:json-true-p #:json-error #:json-error-position #:json-error-text #:*json-deepest*
   ;; types and tunables
   #:octets #:make-octets #:with-octet-block #:fixvec #:+max-leaf+ #:+target-leaf+ #:+min-leaf+ #:+max-fanout+
   #:+span-size+
   ;; mapped files
   #:mapping #:mapping-p #:map-file #:map-fd #:close-mapping #:retarget-mapping #:retarget-mapping-range
   #:mapping-source #:mapping-sources #:live-mappings #:drop-cached #:read-ahead #:*large-mapping-octets*
   #:mapping-holes #:mapping-torn #:rope-check-arrived #:rope-arrived-around #:not-arrived #:refuse-not-arrived
   #:rope-holes #:rope-hole-at #:+kept-ends+ #:with-read-pass #:note-read #:begin-file-read-pass #:file-read-pass-note
   #:end-file-read-pass
   #:mapping-path #:mapping-length #:mapping-live #:mapping-sap #:mapping-rope #:map-rope-sources
   ;; ropes
   #:rope #:rope-p #:make-rope #:string->rope #:octets->rope #:join-octets #:open-file-rope #:index-rope
   #:rope-octet-length #:rope-chars #:rope-utf16 #:rope-lines #:rope-indexed-p #:rope-holds-return-p
   #:rope-statistics
   ;; conversions
   #:byte->char #:char->byte #:byte->utf16 #:utf16->byte #:byte->line #:line->byte #:byte->row #:row->byte
   #:char-boundary-p
   ;; reading
   #:map-leaf-pieces #:piece-copy #:piece-octet #:rope-octets #:rope-copy-into #:rope-copy-to-sap #:rope-string
   #:with-piece-sap #:rope-octets-equal-p #:rope-ranges-equal-p #:ropes-same-octets-p #:rope-octet
   #:rope-next-boundary #:rope-previous-boundary #:string-cluster-end #:string-cluster-start #:cluster-joins-p
   #:regional-indicator-code-p #:rope-char-start #:rope-char-at #:rope-find-octet #:rope-find-octet-backward
   #:rope-find-any-octet #:rope-bracket-match #:rope-escaped-p #:rope-skip-octets #:do-rope-windows #:*blank-octets*
   #:rope-line-downward #:rope-line-upward #:map-line-slices #:rope-count-chars #:*text-octets*
   #:tally #:tally-p #:make-tally #:tally-line-number #:tally-line-start #:tally-counted-lines
   #:rope-count-newlines #:rope-nth-newline #:rope-find-line-end #:rope-find-line-end-backward
   #:line-end-octet-p #:octets-line-end-p #:line-text-ends-p #:octets-line-end-position
   #:octets-line-end-position-backward #:octets-line-ends
   #:rope-line-start #:rope-line-end #:rope-line-pieces #:map-rope-line-pieces
   #:blank-line-octet-p #:*blank-line-octets* #:space-or-tab-char-p
   #:*separating-octets* #:separating-octet-p
   #:space-or-tab-octet-p #:blank-text-p #:joined-text #:edit-distance
   #:name-near-p #:names-near #:utf-8-mark-length #:indentation-end
   #:rope-pieces #:rope-slice #:splice-rope
   ;; edits
   #:edit #:edit-p #:make-edit #:edit-start #:edit-end #:edit-insert #:edit-insert-start #:edit-insert-end
   #:edit-insert-length #:edit-delete-length
   #:apply-edits #:rope-insert #:rope-delete
   ;; versions, batches and anchors
   #:version #:version-p #:make-version #:version-rope #:version-number #:version-batch
   #:version-current-p #:version-commit #:edits-batch #:swap-batch #:splice-batch #:version-swap
   #:version-adopt #:rejoin-version #:call-with-anchors-noted #:advance-version
   #:batch #:batch-p #:batch-swap #:batch-growth #:batch-edit-count #:batch-edit-start #:batch-edit-end
   #:batch-edit-insert-length #:batch-growth-before #:batch-edit-position #:batch-edit-insert #:batch-edit-deleted
   #:batch-taken-back #:batch-first-place #:batch-last-place
   #:text-before-batch #:text-after-batch #:batch-octets
   #:swap #:swap-p #:make-swap #:swap-before #:swap-after #:swap-forward #:swap-backward #:swap-shape
   #:map-position #:map-forward #:version-batches #:unchanged-before #:batch-rope-before #:changed-stretches
   #:carried-tally #:carried-tally-p #:carry-tally #:carried-lost-p
   #:carried-line-number #:carried-line-start #:carried-counted-lines
   #:*carried-count-octets*
   #:anchor #:anchor-p #:make-anchor #:anchor-position #:anchor-move #:anchor-link #:anchor-bias
   ;; invariants
   #:check-rope #:summarise #:continuation-byte-p
   ;; strict UTF-8
   #:octets-decode #:octets-char-start-p #:octets-pending #:octets-string #:octets-first-line #:string-octets
   #:put-string-octets #:string-octet-length #:string-octet-char-index
   #:char-octet-length #:lenient-string #:raw-byte-code-p #:raw-byte-octet #:raw-byte-char
   #:file-advise #:control-code-p
   #:crlf-octets-p #:line-text-end #:rope-line-text #:rope-line-text-end #:rope-line-text-ends-p #:rope-line-start-p
   #:rope-crlf-p
   #:*openers* #:*closers* #:*opening-octets* #:*closing-octets* #:*bracket-octets* #:rope-invalid
   ;; octets and lines of plain strings
   #:octets-latin-1 #:word-char-p #:word-goes-on-p #:combining-mark-p #:letter-or-mark-p #:name-char-p
   #:charset-encoding #:charset-text
   #:octets-hex #:*hex-pairs* #:short-sha256 #:sha3-256
   #:escaped-codes-decoded #:string-line-start #:ends-with-newline-p #:ensure-final-newline #:text-lines
   #:string-line-end #:one-line #:natural-string-lessp))
