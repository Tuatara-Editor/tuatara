;;;; src/syntax/package.lisp --- Package definition for tuatara.syntax.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.syntax
  (:use #:cl #:alexandria)
  (:import-from #:tuatara.io #:sap-octets #:with-foreign-memory #:poll-fd #:socket-pair #:send-with-descriptors
                #:foreign-grow #:foreign-free #:foreign-transfer #:+pollin+)
  (:import-from #:tuatara.runtime #:define-record #:define-setting #:null-pointer #:null-pointer-p #:milliseconds-left
                #:with-scratch-vectors)
  (:import-from #:tuatara.text #:*fold-table* #:needle-at-p #:scan-chunk #:scan-chunk-backward #:+near-octets+)
  (:import-from #:tuatara-user #:*syntax-helper-unconfined*)
  (:documentation "The search and regex interface, the tree-sitter binding, parsing in the
background, colouring and moving by syntax.")
  (:export #:url-scanner #:search-forward #:search-backward #:case-fold-p #:*serial-window* #:*parallel-piece*
           #:by-pattern-p #:named-pattern-p #:own-named-pattern-p #:forget-own-named-pattern
           #:compile-regex #:compile-pattern #:compile-pattern-or-why #:engine-tree #:every-start-scanner
           #:file-pattern-test #:*regex-thorough* #:*scan-cut-short* #:*looks-bounded* #:*look-at-once*
           #:*long-look-hook*
           #:regex-search-forward #:regex-search-backward #:match-chain-start #:regex-resync-start
           #:regex-search-all #:regex-within-line-p #:regex-line-alone-p #:regex-looks-far-p
           #:regex-thorough-p #:regex-reach #:fold-class
           #:literal-pattern-p #:regex-special-char-p #:regex-case-fold-p #:map-regex-matches #:matched-text
           #:regex-fixed-place-finder #:map-slice-matches #:make-decoder
           #:with-decoder #:*regex-longest-match* #:*regex-reach-most* #:+regex-overlap+
           #:map-literal-matches #:collect-matches #:join-pieces #:bracket-end #:quoted-end
           #:pattern-refused #:pattern-refused-words
           #:pattern-group-count #:pattern-goes-on-p
           #:compile-look-alikes #:matches-collector #:look-alike-places #:look-alike-differences
           #:look-alike-pattern-as-written
           ;; tree-sitter: grammars, parsing, queries
           #:find-grammar #:grammar-pending-p #:grammar #:grammar-p #:grammar-name #:grammar-symbols
           #:grammar-answered-p #:syntax-helper-program
           #:*helper* #:*parsing-buffer* #:text-key #:forget-text-faults #:with-own-helper #:buffer-helper
           #:buffer-helper-soon #:kept-helper #:forget-buffer-helper #:helper-memory #:*syntax-helper-memory*
           #:*syntax-helper-wait* #:host-trusted-text-p #:host-say-helper-ended #:host-say-helper-refused
           #:host-buffer-shown-p #:host-shown-ranges #:host-must-not-wait-p #:helper-parsing #:helper-kind
           #:helper #:helper-p #:helper-alive #:helper-shared-p #:helper-ended #:stop-helpers #:tree #:tree-p
           #:parser #:parser-p #:*grammar-directories* #:grammar-directories #:user-grammar-directory
           #:user-grammar-store #:store-refused-why #:user-grammar-file #:user-grammar-p #:grammar-name-p
           #:host-user-grammar-allowed-p
           #:make-parser #:delete-parser #:parse-rope #:free-tree #:edit-tree
           #:compile-query #:query #:query-p #:query-grammar #:query-captures #:query-properties
           #:query-not-answered #:query-error #:query-error-kind #:query-error-line #:query-error-text
           #:query-error-grammar
           #:map-query-matches #:matches-given-up #:matches-given-up-request #:code-nested-too-deep
           #:text-syntax #:matches-found
           #:*matches-at-hand* #:found-matches-entry #:found-matches
           #:query-non-local #:disable-query-pattern #:query-starts
           #:query-source
           ;; syntax trees of buffers, and their colours
           #:syntax #:syntax-p #:syntax-buffer #:buffer-syntax #:parse-state #:attach-syntax #:detach-syntax
           #:with-text-syntax
           #:syntax-tree #:syntax-grammar
           #:syntax-rope #:syntax-broken #:parse-memory-limit #:parse-time-limit #:host-say-syntax-fault
           #:host-say-syntax-slow #:*syntax-time-limit* #:*syntax-time-per-megabyte* #:*syntax-memory-limit*
           #:*syntax-memory-per-octet* #:grammar-faulted #:grammar-failure #:parsers-let-go #:syntax-too-big
           #:syntax-current #:syntax-job #:syntax-generation
           #:syntax-ready-tree #:parse-under-way-p #:copy-tree-pointer #:wait-for-parse #:catch-up #:refresh-syntax
           #:settle-injections
           #:*syntax-refresh-delay* #:*syntax-refresh-keeps-tree* #:syntax-patched #:syntax-no-refresh
           #:*syntax-size-limit* #:*syntax-wait* #:*syntax-edit-limit*
           #:syntax-highlights #:keep-lately #:*colours-kept* #:luhn-p #:iban-check-p #:iban-length
           #:*rules-generation* #:rich-highlights #:language-highlights #:injection-cut #:injection-window
           #:with-quick-budget
           #:*injection-reach* #:call-with-injections-kept
           ;; moving by the tree
           #:tree-node #:tree-node-p #:tree-node-start #:tree-node-end #:tree-node-name #:tree-node-named
           #:tree-node-children #:tree-node-broken #:tree-node-symbol #:node-child-ranges #:node-ancestry #:select-node
           #:expression-end #:expression-start #:enclosing-pairs
           #:text-enclosing-pairs
           #:opaque-spans #:grammar-named #:string-node-p #:comment-node-p #:opening-bracket-node-p
           #:closing-bracket-node-p
           #:+bracket-reach+ #:bracket-scan-near #:bracket-scan-between #:scan-next-bracket #:scan-previous-bracket
           #:next-group #:previous-group #:group-start-around #:group-end-around #:text-kind-around))
