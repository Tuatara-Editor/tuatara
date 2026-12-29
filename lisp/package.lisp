;;;; lisp/package.lisp --- The defaults package.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.defaults
  ;; tuatara-user: every setting and function an init file may name, by the same names here
  (:use #:cl #:tuatara.command #:tuatara.modes #:tuatara.dates #:tuatara-user)
  ;; the command of this name here, kept apart from the init file's function
  (:shadow #:load-theme)
  (:shadowing-import-from #:tuatara.display #:define-theme)
  (:import-from #:tuatara.buffer #:buffer-char-before #:buffer-crlf-p #:buffer-line-head #:buffer-read-only-p
                #:crlf-newlines #:lf-newlines #:next-line-start #:text-for-buffer)
  (:import-from #:tuatara.display #:define-face #:next-tab-stop #:set-face-attributes #:static-header-line)
  (:import-from #:tuatara.io #:crc32 #:directory-name #:fd-octets #:inflate #:walk-directory #:zip-entries
                #:zip-entry-octets #:zip-error #:*zip-largest-entry* #:*zip-largest-ratio* #:zip-octets #:zip-write
                #:+pollpri+ #:+pollerr+)
  (:import-from #:tuatara.runtime #:call-hook-function #:close-fd-quietly #:define-record #:define-setting
                #:fd-for-program #:foreign-library-p #:handling-errors-reported #:hook-function-name
                #:ignoring-errors-reported #:jobs-of #:locked-table-entries #:publish #:published
                #:put-back-misfit-settings #:refusal #:refuse #:reporting-errors #:run-hook #:run-hook-until-done
                #:run-hook-until-success #:*secret-at-hand* #:set-setting #:setting-in-force #:setting-value-fault
                #:setting-values-words #:settings-snapshot #:setting-obsolete #:variable-value-words
                #:user-count-index #:user-count-number #:with-fd-closed-on-error #:with-scratch-store
                #:with-scratch-vectors)
  (:import-from #:tuatara.text #:blank-char-p #:*blank-characters* #:blank-text-p #:ends-with-newline-p
                #:edit-distance #:ensure-final-newline #:+fnv-offset+ #:indentation-end #:letter-or-mark-p
                #:name-char-p #:apostrophe-p #:ascii-digit-p #:joined-text #:name-near-p #:names-near
                #:number-formatter
                #:octets-integer #:octets-signed #:octets-text
                #:octets-words #:parse-decimal #:count-substring #:space-or-tab-char-p
                #:space-or-tab-octet-p #:spaces #:string-at-p
                #:unescape-with #:string-line-end #:string-line-start #:text-lines
                #:utf-16-text #:whole-number #:word-char-p #:word-goes-on-p #:combining-mark-p
                #:xml-all-text #:xml-attribute #:xml-flag-p #:xml-child #:xml-children
                #:*xml-deepest* #:xml-element #:xml-element-inner #:xml-element-inside #:xml-elements #:xml-entity
                #:xml-escape #:xml-find-all #:xml-first-text #:xml-local-children #:xml-local-name #:xml-outermost
                #:*xml-most-elements*
                #:xml-name #:xml-name-end-p #:xml-parse #:xml-replace-elements #:xml-root #:xml-standard-names
                #:xml-tag-end #:xml-map-attributes #:xml-text-value #:xml-top-elements #:xml-value)
  (:documentation "The defaults compiled into the image: the base editing commands, the
standard key bindings, the modal editing layer (TUATARA NORMAL and INSERT), and the setup function that installs
them into an editor.")
  (:export #:install-defaults #:*config-file* #:load-user-config #:drive-answers-p
           #:modal-state #:tuatara-normal #:tuatara-insert
           #:*tuatara-normal-keymap*
           #:*tuatara-insert-keymap*
           #:*tuatara-support-keymap*
           #:*tuatara-list-keymap*
           #:*tuatara-leader-keymap*
           #:*global-keymap* #:*tuatara-normal-bindings* #:buffer-modal-class
           ;; what the program's start (src/program/main.lisp) and its window use
           #:*starter-config* #:*daemon-default-name* #:*ssh-program* #:system-ssh #:*client-nursery-octets*
           #:run-bounded #:ssh-environment #:set-collection-policy #:plain-path-p #:daemon-path #:ssh-settings
           #:ssh-known-name
           #:ssh-error-path #:ssh-log-arguments #:ssh-refusal-words #:ssh-way-words #:ssh-written
           #:ssh-option-arguments #:gpgconf-path #:write-starter-config #:tuatara-tutor #:start-bare
           #:write-init-file-report #:call-ending-on-signals
           #:ssh-window-askpass #:show-start-places #:server-permissions #:say-started-bare #:run-daemon-editor
           #:openssh-version #:open-start-frames #:open-daemon #:merge-files-into #:make-owned-directory
           #:host-refusal #:forget-abandoned-directories #:end-daemon-on-terminate #:directory-refusal
           #:delete-private-directory #:data-file-text #:daemon-name-p #:daemon-directory #:config-path
           #:compare-paths))

(in-package #:tuatara.defaults)

(defvar *global-keymap* nil
  "The global keymap of the editor the defaults were last installed into.
Defined here, before any file of the defaults refers to it.")

;; Settings and keymaps some files use before the file that defines them is
;; loaded: special from the start, so that a binding of one is never lexical.
(declaim (special *virtual-cursor-keymap* *tuatara-list-keymap* *tuatara-calendar-keymap*
                  *rimu-quick-edit-normal-keymap* *rimu-quick-edit-keymap* *rewrite-threshold* *last-search*
                  *init-file-outcome* *image-formats* *enter-dwim-functions* *cursor-run-keymap* *cursor-keymap*
                  tuatara-user:*evidence-directories*
                  tuatara-user:*rimu-preview* tuatara-user:*gui-font* tuatara-user:*package-check-signatures*
                  *org-repeat-counts*))
