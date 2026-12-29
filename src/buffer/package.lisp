;;;; src/buffer/package.lisp --- Package definition for tuatara.buffer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.buffer
  (:use #:cl #:alexandria)
  (:import-from #:tuatara.runtime #:define-record #:refuse #:define-setting #:publish)
  (:import-from #:tuatara-user #:*undo-limit*)
  (:documentation "Buffer objects: rope plus anchors plus buffer-local variables, change hooks,
modification counters, versions and undo.")
  (:export #:buffer #:*buffers* #:make-buffer #:find-buffer #:live-buffer-p #:kill-buffer #:buffer-name #:buffer-version
           #:buffer-text #:buffer-size #:buffer-string #:buffer-char-at #:buffer-modified-p #:buffer-file
           #:buffer-point #:buffer-mark #:buffer-mark-active-p #:buffer-region
           #:buffer-start #:buffer-end #:buffer-narrowed-p #:buffer-narrowing #:narrow-buffer #:widen-buffer
           #:buffer-bounds #:within-narrowing #:keep-within-narrowing #:with-narrowing-lifted #:refuse-outside-narrowing
           #:with-narrowing-kept #:with-point-kept
           #:outside-narrowing-words #:host-widen-key #:lifted-narrowing-outside-p #:let-go-of-lifted-narrowing
           #:*narrowing-in-force*
           #:buffer-edit #:*hex-view-resizing* #:hex-view-refuses-p #:buffer-insert #:buffer-delete #:buffer-replace
           #:buffer-undo #:buffer-redo #:*undoing*
           #:buffer-undo-stack #:buffer-redo-stack #:forget-history #:buffer-change-functions #:buffer-swap-text
           #:buffer-take-in-job-result
           #:merge-undo-groups #:forget-texts-between #:with-histories-kept #:undo-back-to #:undo-back-to-group
           #:*undo-limit* #:*undo-let-go-functions* #:buffer-undo-octets
           #:make-undo-place #:forget-undo-place #:buffer-text-at #:span-after-batch
           #:buffer-forward-char #:buffer-forward-line #:buffer-char-before #:next-line-start #:buffer-line-start
           #:buffer-line-end #:buffer-line-text #:buffer-line-head #:buffer-line-number #:buffer-line-count
           #:buffer-indexed-p #:buffer-adopt-text #:ensure-indexed #:host-wait-for-index
           #:buffer-splice #:buffer-splice-spans #:buffer-slice #:text-octets #:buffer-lent-p #:*large-edit-octets*
           #:buffer-scan-line #:*line-scan-limit*
           #:buffer-goto-line #:buffer-column #:buffer-column-position #:follow-edits #:stop-following-edits
           #:buffer-read-only-p #:check-not-read-only #:check-within-narrowing #:hex-view-p
           #:buffer-local #:with-read-only-lifted #:buffer-mapping #:buffer-saved-number #:buffer-content-number
           #:buffer-mark-saved
           #:unique-buffer-name
           #:buffer-line-ending #:buffer-crlf-p #:buffer-newline #:+crlf+ #:whole-line-ends #:unjoined-line-ends
           #:lf-newlines #:crlf-newlines #:text-for-buffer #:detect-line-ending
           #:*find-file-functions* #:*make-buffer-functions* #:*kill-buffer-functions* #:*before-edit-functions*
           #:run-before-edit #:*whole-text-swapped*))
