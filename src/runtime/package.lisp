;;;; src/runtime/package.lisp --- Package definition for tuatara.runtime.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.runtime
  (:use #:cl #:alexandria)
  (:import-from #:tuatara-user #:*line-number-start* #:*column-number-start* #:*line-col-count-dwim*)
  (:documentation "What every part of the editor runs on: records, the host the core asks, where its
own files are, C functions, threads and the pool of workers that runs pieces of work in
parallel, the number of processors, work stopped at once, waiting with a time limit, locks,
jobs in the background and their one runner, the running of hooks, settings, where the
line and column numbers a person sees start, refusals and the reports of debug mode.")
  (:export #:define-record #:structure-function-names #:document-accessors
           #:one-line #:control-code-p #:control-char-display
           #:*direction-controls* #:in-ranges-p #:line-separator-code-p #:line-control-code-p #:invisible-code-display
           #:*invisible-characters* #:mark-code-p #:hiding-code-p #:flag-tags-end #:hiding-at-p
           #:raw-byte-display #:escape-controls
           #:host #:*host* #:host-wake #:host-waits-briefly-p #:host-work-here #:*work-carried* #:jobs-of
           #:make-spares #:take-spare #:give-back-spare #:with-spare #:with-scratch-vectors #:with-scratch-store
           #:heap-exhausted-p #:heap-short-p #:make-room-after #:make-room-again #:resource-directories #:own-variable
           #:foreign-library-p #:*source-tree*
           #:cpu-count #:physical-memory #:run-tasks
           ;; calling C
           #:define-c-function #:c-type #:null-pointer #:null-pointer-p #:with-c-string #:sap-string
           #:*task-wrappers* #:*around-long-work* #:wait-on #:wait-on-until
           #:*debug-on* #:*debug-start* #:*debug-reports* #:debug-report #:with-thread-guard #:make-guarded-thread
           #:starting-alone #:call-later #:cancel-call
           #:with-lisp-float-traps #:publish #:published
           #:bisect #:first-index-at-or-after #:last-index-at-or-before
           #:with-depth-limit #:carry-settings #:queue-debug-report #:*stop-wait*
           #:make-kept-answer #:kept-answer #:forget-kept-answer
           #:join-within #:counting-pending-work #:pending-work-p
           #:thread-result #:left-running #:locked-table-entries
           #:clock-milliseconds #:time-stamp #:stamped #:stamp-length
           #:set-debug #:milliseconds-since #:seconds-since #:waited-microseconds #:deadline-in #:deadline-passed-p
           #:seconds-left #:milliseconds-left
           #:wait-until #:*debug-log-path* #:lock-held-p #:open-to-lock #:debug-report-line #:backtrace-lines
           #:reporting-errors #:handling-errors-reported #:ignoring-errors-reported
           #:ignoring-errors-and-stops
           #:close-fd-quietly #:with-fd-closed-on-error
           #:+o-cloexec+ #:duplicate-fd #:keep-from-programs #:fd-for-program
           ;; hooks
           #:quit #:quit-words #:quit-secret-p #:quit-saying
           #:run-hook #:run-hook-to-the-end #:run-hook-until-success #:run-hook-until-done
           #:call-hook-function #:hook-function-name
           #:host-say-problem #:host-keep-note #:*hook-failures-said*
           #:*secret-at-hand* #:safe-to-report #:write-error-log #:secret-free #:refusal #:refuse
           #:host-write-keys
           ;; settings and the values they take
           #:define-setting #:seconds-in-words #:setting-values #:setting-values-words #:setting-value-fault
           #:setting-obsolete #:mark-secret #:variable-value-words #:secrets-hidden #:told-start
           #:set-setting #:setting-standard-value #:setting-in-force #:settings-snapshot #:put-back-misfit-settings
           #:settings-watch #:make-settings-watch #:settings-moved-p
           ;; the line and column numbers a person sees and types
           #:user-count-number #:user-count-index
           #:host-secret-buffer-p #:secret-buffer-p #:failure-words #:note-editor-busy
           #:editor-busy-seconds
           #:start-hang-watch #:*hang-report-seconds* #:lock-fd #:lock-fd-places #:unlock-fd
           #:open-rotated-log #:rotated-log-names
           ;; work stopped at once
           #:background-work #:start-background-work #:background-work-key #:background-work-value
           #:stop-background-work
           #:stoppable #:too-deep #:stoppable-work #:call-stoppable-for #:stop-work #:check-stopped
           #:leave-as-slow #:*slow-call-seconds*
           #:interrupted-in-lisp-p
           ;; jobs in the background
           #:job #:job-p #:job-buffer #:job-status #:job-error #:job-cancel #:current-job-cancel
           #:job-thread #:job-started #:job-wake
           #:job-frame #:job-of-no-one #:job-wake-editor #:job-process #:job-program-started
           #:*jobs* #:*job* #:host-job-started #:host-job-waits-p
           #:job-between-commands-p #:host-take-in-job #:host-wait-for-job
           #:host-end-program
           #:*job-buffer-name* #:job-buffer-name #:job-stopped #:job-running-p #:job-check-stop
           #:job-percent #:job-doing #:define-job-words #:job-state-words #:job-description #:job-verb #:job-left-words
           #:job-consequence #:job-stop #:job-holds-queue-p #:job-reads-text-p #:job-shows-processing-p
           #:job-kind #:job-at-exit #:job-at-exit-p #:job-take-in
           #:job-guarded-spans #:*job-taken-in* #:span-touched-p #:job-guards #:guard-touched #:job-guard-question
           #:job-guard-refusal
           #:job-ending-words #:job-stop-question #:part-percent #:running-percent #:running-job #:two-phase-percent
           #:two-phase-words
           #:report-job #:job-told #:job-state-told #:*secret-job-words* #:start-background-result
           #:start-job-thread #:condition-words #:forget-job #:take-in-jobs
           #:stop-and-settle #:when-job-taken-in #:*work-cancel*))
