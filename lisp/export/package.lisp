;;;; lisp/export/package.lisp --- Package definition for tuatara.export.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

;; Making a PDF, its programs, jobs and what LaTeX says, uses much of the
;; defaults and gives back the few names exported here. It keeps a package of
;; its own so that the rest is not leant on from there: the names imported say
;; what the export uses, and its own, some three hundred, are free to change.

;; UIOP's define-package, as the names taken from the defaults may be defined
;; in files loaded after this one: each is made in TUATARA.DEFAULTS here, the
;; symbol that file then defines
(uiop:define-package #:tuatara.export
    (:use #:cl #:tuatara.command #:tuatara.modes #:tuatara.dates #:tuatara-user)
  (:import-from #:tuatara.runtime #:define-record #:jobs-of #:ignoring-errors-reported #:refusal #:refuse
                #:*secret-at-hand* #:define-setting #:bisect #:user-count-number
                #:with-scratch-vectors)
  (:import-from #:tuatara.text #:name-char-p #:text-lines)
  (:import-from #:tuatara.defaults
                #:buffer-in-mode #:*built-in-latex-templates* #:code-point-label
                #:command-key-words #:commands-for-mode #:decrypted-source-name #:decrypted-text-allowed-p
                #:copy-chosen-own-file #:decode-pdf-page #:*decoding-carried-settings* #:decoding-job #:docx-import
                #:docx-templates-directory #:odt-templates-directory #:odt-import #:drop-selection
                #:end-safe-visit-words #:entry-lines #:entry-list-keys
                #:entry-place #:entry-places #:evidence-refusal #:export-directory-p #:export-language
                #:export-language-fact
                #:read-here-reason #:untrusted-path-p
                #:*export-languages* #:export-trusted-path-p #:file-kind #:file-sha256 #:find-pdf-decoder
                #:forget-old-copies #:forget-pictures-past #:formatted-template-text #:formula #:formula-inline
                #:formula-key #:formula-preamble #:formula-text #:*inline-picture-uses*
                #:keeping-list-selected #:kept-pictures-logged #:*latex-blank-line* #:latex-import #:latex-mode
                #:latex-character-at #:latex-templates-directory
                #:logos-directories #:map-org-hiding-calls #:mark-stopped #:mouse-key-cell #:mouse-select-word
                #:new-empty-buffer
                #:note-templates-directory #:octets-sha256 #:office-file-format #:open-externally-file
                #:org-buffer-parse #:org-current-headline #:org-docx-document #:org-odt-document
                #:org-export-file-name #:org-export-path
                #:*org-export* #:map-org-hidden-texts #:org-export-read-options
                #:org-headline-property #:org-hiding-kind
                #:org-macro-commas #:org-html-document #:org-hides-words-p #:org-macro-body-text-p
                #:org-macro-hiding-kinds #:org-export-option #:org-export-setups #:org-export-hidden #:org-now
                #:org-entities-as-characters #:org-export-author #:org-export-file #:org-export-keyword
                #:org-export-keywords #:org-export-macro-value #:org-html-stylesheet
                #:macro #:org-node-children #:org-parse-line
                #:org-plain-text #:org-template-name #:string-line-end #:string-line-start #:org-export-twin-setups
                #:*org-now*
                #:*org-export-twin* #:make-org-export-twin #:org-export-twin-note #:org-export-twin-export
                #:org-export-twin-unhidden
                #:*org-let-through* #:make-org-let-through #:org-let-through-texts #:org-let-through-standing
                #:org-let-through-met #:*org-standing-word-scanner* #:*org-files-read*
                #:org-insert-export-drawer #:org-latex-parts #:*org-macro-call-re* #:org-macro-definitions
                #:org-mode #:org-node-begin #:org-node-end #:org-node-post-blank #:org-node-type #:org-parse-char
                #:org-parse-point #:org-parse-text #:org-parse-tree #:org-property
                #:org-walk-tree #:outside-program-install-words #:page-size #:pdf-page-boxes
                #:pdf-view-info #:*pdf-view-keymap* #:pdf-view-maker #:pdf-view-mode #:pdf-view-of #:pdf-view-path
                #:pdf-view-place-at #:pdf-view-place-shown #:pdf-view-reload #:pdf-view-show-place #:pdf-view-task
                #:pdf-view-text-p #:pdf-view-visit #:*pdf-views* #:picture-source-image #:picture-source-size
                #:picture-source-words #:private-cache-directory #:read-native-path #:read-synctex #:region-active-p
                #:render-pieces #:replaced-type #:save-buffer-with-care #:selection-range #:set-search-filtering
                #:show-buffer-position #:show-file-line #:shown-file #:special-mode #:stopped-for-p #:*synctex-largest*
                #:synctex-line
                #:synctex-octets #:synctex-path #:synctex-place #:take-in-soon #:text-digest-name #:title-slug
                #:undone-said #:use-places #:visit-entry #:with-org-note-keywords
                #:buffer-remote-name #:call-with-work-held #:remote-name-p #:new-private-directory
                #:delete-private-directory #:read-directory-path #:remote-send-file)
  (:documentation "Org notes and LaTeX files made into PDFs, Word documents and web pages in the
background, with the templates, the redactions checked and the macros that
mark them. The rest of the editor installs it and asks, for the self-check
report, what the LaTeX engines and languages are here.")
  (:export #:install-latex-export #:latex-export-words #:latex-language-words
           #:latex-engines-found #:latex-engine-names))
