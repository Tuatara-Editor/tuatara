;;;; src/io/package.lisp --- Package definition for tuatara.io.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.io
  (:use #:cl #:alexandria)
  (:import-from #:tuatara.runtime #:define-record #:refuse #:define-setting #:own-variable
                #:define-c-function #:c-type #:null-pointer #:null-pointer-p #:with-c-string #:sap-string
                #:+o-cloexec+ #:duplicate-fd #:keep-from-programs #:fd-for-program
                #:with-scratch-vectors)
  (:import-from #:tuatara.text #:control-code-p #:octet-at #:octets-integer #:octets-signed #:octets-put-integer
                #:octets-at-p
                #:base64-octets #:base64-string #:octets-ascii #:octets-search #:octets-find
                #:command-words #:software-version-numbers #:software-version-at-least-p #:octets-words #:drop-cached)
  (:import-from #:tuatara-user #:*no-file-directory* #:*cache-directory* #:*state-directory* #:*sandbox*
                #:*sandbox-seconds* #:*sandbox-memory* #:*sandbox-input-limit* #:*sandbox-memory-copy-limit*
                #:*sandbox-total-memory* #:*sandbox-seccomp* #:*program-output-limit* #:*directory-tree-depth-limit*
                #:*ext4-save-in-place*)
  (:documentation "Files: visiting them so that no other program can change the text shown,
saving them so that no crash or power cut loses a file, noticing when they change on
disk, and reverting. It works on every Linux file system, with faster paths where a
file system offers them. It also copies, moves, deletes and wipes files and directories,
keeps the trash, and runs programs, shut in a sandbox when they read files from
elsewhere.")
  (:export
   #:sandbox-outcome-words
   #:buffer-file-stamp #:note-file-renamed #:buffer-plaintext-p #:keep-text-as
   ;; errors
   #:file-system-error #:file-system-error-operation #:file-system-error-path #:file-system-error-reason
   #:file-system-error-errno #:file-changed-on-disk #:file-changed-on-disk-path
   ;; what the system says about files
   #:errno-missing-p #:drive-refuses-p
   #:stamp #:stamp-p #:path-stamp #:path-size #:fd-stamp #:mode-kind #:stamp-kind #:make-stamp #:same-content-p
   #:stamp-dev
   #:stamp-ino #:stamp-size #:stamp-mtime #:stamp-nlink #:stamp-mode #:stamp-uid #:stamp-gid #:stamp-ctime #:fd-holes-p
   #:standard-own-directories
   #:now-nanoseconds #:same-stamped-file-p #:same-state-p #:stamp-stands-p #:symlink-target
   #:fd-file-system #:path-file-system
   #:file-system-class #:mount-type-class #:path-class-from-mounts #:free-octets #:free-inodes #:set-path-mode
   #:umask-bits #:read-only-mount-p #:can-give-owner-p #:writable-p #:nearest-directory #:writing-refused
   #:host-writing-refusal #:writing-refusal #:writing-refused-anywhere-p #:check-writing #:check-tree-writing
   #:host-ask-before-writing #:ask-before-writing
   #:with-file-at-once #:with-places-looked-at-once #:*places-looked*
   #:host-tree-writing-refusal #:fd-real-path #:proc-link-path #:host-say-writing #:tell-writing #:take-read-lease
   #:lease-breaking-p #:release-lease
   ;; copies and scratch files
   #:clone-fd #:copy-fd-range #:copy-fd-contents #:read-fd-octets #:read-fd-into #:octet-pieces #:make-octet-pieces
   #:add-octet-piece #:octet-pieces-size #:joined-octets #:wipe-octet-pieces #:read-fd-at #:read-fd-exactly
   #:advise-will-need #:write-octets #:truncate-fd
   #:writer #:make-writer #:writer-p #:writer-fd #:writer-flush #:writer-length
   #:writer-octets #:writer-sap #:writer-rope #:writer-spaces #:copy-xattrs #:host-save-transform #:wipe-file
   #:copy-on-write-p #:fd-xattr-names #:fd-xattr-value #:path-times #:map-directories-up #:call-with-directory-held
   #:top-path-p
   ;; waiting
   #:terminal-window-size #:set-terminal-window-size #:wait-for-fds #:open-named-pipe #:open-named-pipe-to-write
   #:close-named-pipe #:new-pipe #:make-wake-pipe #:wake #:drain-wake-pipe #:close-wake-pipe #:poll-fd #:+pollin+
   #:+pollpri+
   #:+pollout+ #:+pollerr+ #:socket-pair #:shut-socket #:listen-at #:accept-on #:connect-to #:errno-reason
   #:peer-credentials #:peer-process #:pidfd-process #:open-pidfd #:mount-namespace #:started-by-ssh-server-p
   #:+most-socket-path+
   #:send-with-descriptors #:receive-with-descriptors #:+most-descriptors+ #:native #:remove-file #:touch-path
   #:make-symbolic-link #:make-hard-link #:copy-regular-file #:copy-open-file-to #:scratch-name #:saving-name-p
   #:call-making-copy #:file-system-syncer #:percent-encoded
   #:url-path #:path-file-name #:percent-decoded #:percent-decoded-octets #:path-within-p #:real-path #:real-path-so-far
   #:real-path-or-parent #:really-within-p #:path-in-directories-p #:ensure-directories #:native-file-name
   #:scope-owner #:owner-ended-p
   #:native-file-stem #:native-file-type #:file-octets #:file-text #:map-file-lines #:home-directory-names
   #:home-directory #:expand-path
   #:default-directory #:directory-pathname #:directory-entries #:directory-names #:list-directory #:listed
   #:make-listed #:listed-p #:listed-name #:listed-octets #:listed-stamp #:listed-used #:listed-device #:listed-target
   #:listed-target-stamp #:listed-target-failure #:listed-label #:listed-unread #:host-links-unread-reason
   #:links-unread-reason
   #:read-entry-start #:call-with-entry #:call-with-file #:read-fd-start
   #:octets-kind #:text-kind-p #:pdf-header-at #:openpgp-packet-header #:openpgp-packet-p #:octets-picture-size
   #:jpeg-frame-marker-p #:file-picture-size #:tiff-octets-p #:tiff-entries #:box-contents-start #:octets-reader
   #:j2k-header #:jp2-header #:jxl-header #:jxl-file-header #:jpeg-segments #:jpeg-scan-end #:*jpeg-segments-most*
   #:box-children
   #:box-find
   #:*compound-file-signature* #:kind-name-disagrees-p #:name-kinds #:sandbox-status #:sandbox-status-now
   #:sandbox-run-status #:landlock-status-now #:sandbox-run #:sandbox-start #:end-sandbox #:*sandbox-carried-settings*
   #:total-memory-for #:end-sandboxes #:sandbox-memory-scope-p #:shown-place-p #:place-unshown-why #:place-unshown-words
   #:*private-keys-shown*
   #:real-place #:sealed-copy #:sealed-copy-intact-p #:close-sealed-copy #:sandbox-input-refusal #:memory-file
   #:call-with-memory-file #:sealed-file-size #:sandbox-run-on-file #:sandbox-find-program #:system-program
   #:sandbox-filtered-p #:bwrap-version-at-least-p #:mark-shut-in #:*sandbox-path* #:*sandbox-file-limit*
   #:find-program #:program-search-path
   #:*default-program-path* #:program-missing #:program-output #:give-program-input
   #:program-environment #:*own-variables*
   #:program-variable #:own-directory #:variable-listed-p #:listed-environment #:host-program-environment
   #:host-key-directories
   #:start-program #:in-starter #:holding-starter #:call-with-program #:done-with-program #:end-unwanted-program
   #:end-programs-in-time
   #:user-shell #:session-command #:session-leader #:session-processes #:signal-session #:process-unreaped-p
   #:wait-for-program #:filter-through-program #:*program-said-limit* #:setpriv-command #:terminal-p #:desktop-p
   #:askpass-program #:*askpass-programs* #:*restricted-variables* #:restricted-environment #:rename-path
   #:make-directory #:path-join #:parent-path #:copy-path-tree #:unfinished-copy-name-p #:delete-tree #:move-path
   #:finish-moves #:begun-move-p #:trash-path #:trash-place #:put-back-from-trash #:walk-directory
   #:tree-size #:remove-special-entries #:trash-for #:home-trash #:scratch-directory #:buffer-scratch-directory
   #:kind-words #:size-words #:open-scratch-file #:open-unnamed-file #:name-unnamed-file #:cache-directory
   #:chosen-directory #:directory-in-memory-p #:*directories-in-memory*
   #:directories-in-memory-words #:memory-directory #:data-home #:config-home #:cache-home
   #:former-directories #:download-directory #:known-download-directory
   #:path-xattr-p #:path-xattr-value #:set-path-xattr #:remove-path-xattr
   #:read-line-bounded
   #:read-stream-octets #:flush-fd #:cut-short-writes #:session-log #:stderr-to-session-log
   #:open-held-session-log #:held-session-log-text
   #:*own-directories-held-back* #:when-own-directories-free #:free-own-directories
   #:own-directories-still-held-p #:own-directory-held-back-p
   #:state-directory
   #:write-private-file #:write-new-file
   #:replace-file #:open-lock-file #:lock-file-held-p #:call-with-state-lock #:sync-directory #:run-program-again
   #:*saved-program* #:*appimage* #:slash-ended #:slash-ended-p #:without-end-slash #:directory-name
   #:setsid-command #:drive-trash-sound-p
   #:ensure-private-directory #:path-kind #:fd-kind #:fd-size #:clean-path #:dot-entry-name-p #:entry-name-p
   #:fit-name #:part-name
   #:remove-file-if-there #:environment-without #:path-directory-and-name #:owner-name #:owner-group-name
   #:user-font-directories
   ;; new names, and what a program shut in came to
   #:random-name #:numbered-name #:name-with-type #:create-free-file #:copy-to-free-name #:new-file-target
   #:call-with-free-file #:append-to-file #:call-appending-whole
   ;; files read whole, zip archives
   #:fd-octets #:crc32 #:zip-write #:zip-octets #:zip-entries #:zip-entry-octets #:zip-locked-p #:inflate #:deflate
   #:zlib-deflate #:zip-error #:*zip-largest-entry* #:*zip-largest-ratio*
   ;; memory outside Lisp
   #:with-octets-sap #:with-foreign-memory #:sap-octets #:foreign-grow #:foreign-free #:foreign-transfer
   ;; visiting, checking, saving, reverting
   #:*memory-read-limit* #:*lease-large-files* #:*clone-large-files* #:*snapshot-large-files* #:*snapshot-free-margin*
   #:open-for-reading #:open-for-writing #:open-file-text #:visit-file #:buffer-for-file
   #:forgetting-visit-unless-done #:copy-descriptor-to-scratch
   #:copy-descriptor #:scratch-file-text #:safe-visit-p #:end-safe-visit #:safe-visit-reason #:safe-visit-kind
   #:host-visit-safely-reason #:host-check-visiting #:binary-head-p #:+binary-sample+ #:file-head #:call-with-file-heads
   #:open-examined
   #:buffer-arriving-p #:refuse-arriving-file #:note-disk-status #:index-job-of #:index-job-status #:index-progress
   #:start-indexing #:finish-indexing #:stop-indexing #:counted-line-number #:buffer-known-line-number
   #:buffer-known-line-position #:counted-line-start #:counted-lines #:file-isolation #:file-status #:finish-snapshots
   #:snapshots #:check-file #:file-disk-state #:finish-leases #:leases-moving-p #:take-file-looks #:directory-class
   #:watch-files #:call-on-watcher #:watch-directories #:take-directory-news #:*poll-interval* #:*settle-time*
   #:*burst-time*
   #:*settle-limit* #:saving-p #:append-from-disk #:resolve-links #:write-text-file #:start-save
   #:changed-under-save #:start-saves #:write-text-files #:new-copy-refusal #:new-text-left #:save-job-mates
   #:save-job-reason
   #:finish-saves #:saves-running #:save-of #:changes-unsaved-p #:save-progress #:save-job #:save-job-p
   #:save-job-buffer #:save-job-status #:save-job-error #:save-job-path #:save-job-target #:save-job-total
   #:save-job-started #:save-job-thread #:await-save #:revert-buffer-file #:read-file-again #:take-file-read-again
   #:call-as-unasked-reading
   #:discard-opened-file))
