;;;; lisp/lsp/servers.lisp --- Language servers started, kept in step and stopped, and what they say of themselves.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A server is started for a project and a language, told what the editor can
;;;; do, and given the documents that waited for it once it is ready. The tick
;;;; takes in what servers sent, sends them what changed, and gives up what they
;;;; did not answer in time. One that ends or is stopped has its documents
;;;; closed and what it found let go. Here too are the questions a server asks
;;;; of the editor, what it tells of its work, and the list of the messages
;;;; that went either way (M-x lsp-events). The messages themselves are written
;;;; and read by client.lisp.

(in-package #:tuatara.lsp)

;;; Starting and stopping

(defun lsp-server-for (name root)
  "The server NAME running for the project at ROOT, or NIL."
  (find-if (lambda (s) (and (string= (lsp-server-name s) name) (string= (lsp-server-root s) root)
                            (not (eq (lsp-server-status s) :stopped))))
           *lsp-servers*))

(defun lsp-capabilities ()
  "What Tuatara can do, as the protocol's initialize tells a server."
  (let ((o #'tuatara.text:json-object))
    (funcall o
             "general" (funcall o "positionEncodings" #("utf-8" "utf-16"))
             "workspace" (funcall o "configuration" t "workspaceFolders" t "applyEdit" t
                                  "workspaceEdit" (funcall o "documentChanges" t)
                                  "inlayHint"
                                  (funcall o "refreshSupport" t)
                                  "semanticTokens"
                                  (funcall o "refreshSupport" t)
                                  "symbol" (funcall o) "diagnostics" (funcall o "refreshSupport" t)
                                  "codeLens" (funcall o "refreshSupport" t)
                                  "didChangeWatchedFiles"
                                  (funcall o "dynamicRegistration" t "relativePatternSupport" t))
             "window" (funcall o "workDoneProgress" t "showMessage" (funcall o))
             ;; the commands of a server's own that Tuatara runs itself (DEFINE-LSP-CLIENT-COMMAND)
             "experimental" (funcall o "commands"
                                     (funcall o "commands"
                                              (coerce (loop for name being the hash-keys of *lsp-client-commands*
                                                            collect name)
                                                      'vector)))
             "textDocument"
             (funcall o "synchronization" (funcall o "didSave" t "dynamicRegistration" :false)
                      "publishDiagnostics" (funcall o "relatedInformation" :false "versionSupport" t "dataSupport" t)
                      "completion" (funcall o "completionItem"
                                            (funcall o "snippetSupport" t
                                                     "documentationFormat" #("plaintext" "markdown")
                                                     "resolveSupport"
                                                     (funcall o "properties"
                                                              #("documentation" "detail" "additionalTextEdits"))))
                      "hover" (funcall o "contentFormat" #("plaintext" "markdown"))
                      "signatureHelp"
                      (funcall o "signatureInformation" (funcall o "documentationFormat" #("plaintext" "markdown")))
                      "definition" (funcall o) "references" (funcall o) "implementation" (funcall o)
                      "typeDefinition" (funcall o)
                      "rename" (funcall o)
                      "formatting" (funcall o) "rangeFormatting" (funcall o)
                      "codeAction" (funcall o "codeActionLiteralSupport"
                                            (funcall o
                                                     "codeActionKind"
                                                     (funcall o "valueSet" #("" "quickfix" "refactor" "refactor.extract"
                                                                             "refactor.inline" "refactor.rewrite"
                                                                             "source" "source.organizeImports"))))
                      "inlayHint" (funcall o) "callHierarchy" (funcall o) "documentHighlight" (funcall o)
                      "diagnostic" (funcall o "relatedDocumentSupport" :false)
                      "codeLens" (funcall o) "foldingRange" (funcall o "lineFoldingOnly" t) "selectionRange" (funcall o)
                      "documentSymbol" (funcall o "hierarchicalDocumentSymbolSupport" t)
                      "semanticTokens" (funcall o "requests" (funcall o "full" t) "formats" #("relative")
                                                "tokenTypes" (lsp-token-kinds)
                                                "tokenModifiers" #()
                                                "overlappingTokenSupport" :false "multilineTokenSupport" :false)))))

(defun lsp-workspace-folders (server)
  "What workspaceFolders says to SERVER, as the protocol writes it: its root
alone, or :NULL when that may not be a workspace (LSP-WORKSPACE-P)."
  (let ((root (lsp-server-root server)))
    (if (lsp-server-workspace server)
        (vector (tuatara.text:json-object "uri" (path-uri root) "name" (tuatara.io:native-file-name root)))
        :null)))

(defun lsp-server-holds-p (server path)
  "True when the file at PATH is SERVER's to change unasked: in its project, or,
with no workspace (LSP-WORKSPACE-P), one of the documents open in it, a note's
blocks under the name they were given it by."
  (if (lsp-server-workspace server)
      (tuatara.io:really-within-p path (lsp-server-root server))
      (some (lambda (doc) (equal (uri-path (lsp-doc-uri doc)) path)) (lsp-server-documents server))))

(defun lsp-start-directory (server)
  "The directory SERVER's program is started in: its root, or, when that is no
workspace, a new one in memory with nothing of yours in it (OWN-DIRECTORY), as a
server given no workspace may take the directory it runs in for one."
  (if (lsp-server-workspace server)
      (lsp-server-root server)
      (setf (lsp-server-own-directory server) (new-memory-directory))))

(defun forget-own-directory (server)
  "Delete the directory SERVER, ended, was started in, when it was made for it."
  (let ((directory (shiftf (lsp-server-own-directory server) nil)))
    (when directory
      (ignoring-errors-reported ("deleting the directory of ~a" (lsp-server-name server))
        (delete-private-directory directory)))))

(defun lsp-initialize-params (server)
  "What the protocol's initialize tells SERVER: the editor, SERVER's workspace,
none when its root may not be one (LSP-WORKSPACE-P), what the editor can do, and
its options."
  (let ((root (and (lsp-server-workspace server) (lsp-server-root server))))
    (tuatara.text:json-object
     "processId" (sb-posix:getpid)
     "clientInfo" (tuatara.text:json-object "name" "Tuatara")
     "rootUri" (if root (path-uri root) :null)
     "rootPath" (if root (tuatara.io:native root) :null)
     "workspaceFolders" (lsp-workspace-folders server)
     "capabilities" (lsp-capabilities)
     "initializationOptions" (or (lsp-server-options server) :omit))))

(defun lsp-start (spec root language)
  "Start the server SPEC (a plist as LANGUAGE-SERVER-COMMANDS gives) for the
project at ROOT and LANGUAGE, and ask it to begin; the server, or NIL when its
program cannot be started (said so)."
  (let* ((command (getf spec :command))
         (program (installed-program command))
         (options (let ((text (getf spec :options)))
                    (and text (handler-case (tuatara.text:json-read text)
                                (tuatara.text:json-error (e)
                                  (message "~a's options are not JSON (~a): none given" (getf spec :name) e)
                                  nil)))))
         (server (make-lsp-server (getf spec :name) command root language options (editor-job-waker))))
    (unless program
      (message "~a is not installed: no language server for ~a" (first command) (abbreviated-path root))
      (return-from lsp-start nil))
    (setf (lsp-server-process server)
          (handling-errors-reported ("starting ~a" (getf spec :name))
              (tuatara.io:start-program (cons program (rest command)) :directory (lsp-start-directory server)
                                        :input :stream :output :stream :error :stream :external-format :latin-1
                                        :environment (append (getf spec :environment)
                                                             (tuatara.io:program-environment)))
            (error (e)
              (forget-own-directory server)
              (message "~a could not be started: ~a" (getf spec :name) e)
              (return-from lsp-start nil))))
    (push server *lsp-servers*)
    (lsp-start-reading server)
    (lsp-start-writing server)
    (lsp-request server "initialize" (lsp-initialize-params server)
                 (lambda (result error)
                   (if error
                       (progn (message "~a did not start: ~a" (lsp-server-name server) (lsp-error-words error))
                              (lsp-stop server))
                       (lsp-server-ready server result))))
    (message "Starting ~a for ~a" (lsp-server-name server) (abbreviated-path root))
    server))

(defun lsp-server-ready (server result)
  "SERVER answered its start with RESULT: keep what it can do, tell it all is
ready, and open the documents that waited for it."
  (let ((capabilities (tuatara.text:json-get result "capabilities")))
    (setf (lsp-server-capabilities server) capabilities
          (lsp-server-encoding server)
          (if (equal (tuatara.text:json-get capabilities "positionEncoding") "utf-8") :utf-8 :utf-16)
          (lsp-server-status server) :ready)
    (lsp-notify server "initialized" (tuatara.text:json-object))
    (dolist (doc (lsp-server-documents server))
      (lsp-open-document server doc))
    (message "~a is ready for ~a" (lsp-server-name server) (abbreviated-path (lsp-server-root server)))))

(defparameter *answered-server-end-seconds* 2
  "The seconds a language server that answered being asked to shut down has to end:
some write their index then.")

(defun shutdown-answered-p (server)
  "True once SERVER has answered being asked to shut down (LSP-STOP)."
  (let ((promise (lsp-server-shutdown server)))
    (and promise (lsp-promise-done promise) (null (lsp-promise-error promise)))))

(defun lsp-stop (server)
  "Close SERVER's documents, ask it to end, and end it, with the programs it
started (TUATARA.IO:DONE-WITH-PROGRAM), if it has not a second later, or
*ANSWERED-SERVER-END-SECONDS* once it has answered, as it may then write what it
keeps; what waited for its answers is told it stopped, and its project's
directories are no longer watched for it."
  (unless (eq (lsp-server-status server) :stopped)
    (dolist (doc (copy-list (lsp-server-documents server)))
      (lsp-forget-document server doc))
    (let ((waiting (loop for then being the hash-values of (lsp-server-waiting server) collect then)))
      (clrhash (lsp-server-waiting server))
      (break-promises server "the server stopped")
      (when (eq (lsp-server-status server) :ready)
        ;; asked, its answer not waited for here
        (setf (lsp-server-shutdown server) (lsp-promise server "shutdown" nil))
        (lsp-notify server "exit"))
      (setf (lsp-server-status server) :stopped
            *lsp-servers* (remove server *lsp-servers*))
      (directories-followed-changed)
      (sb-concurrency:send-message (lsp-server-outbox server) :end)
      (let ((process (lsp-server-process server)))
        (when process
          (tuatara.runtime:make-guarded-thread
           (lambda ()
             (sleep 1)
             (when (shutdown-answered-p server)
               (tuatara.runtime:wait-until (lambda () (not (sb-ext:process-alive-p process)))
                                           (- *answered-server-end-seconds* 1)))
             (tuatara.io:done-with-program process)
             (forget-own-directory server))
           :name "tuatara server ending")))
      (forget-file-diagnostics server)
      (dolist (then waiting)
        (call-waiting (lsp-server-name server) "telling what waited for ~a that it stopped"
                      then nil (tuatara.text:json-object "message" "the server stopped"))))))

(defun lsp-server-ended (server why)
  "SERVER's program ended, or must (WHY, words): say so, with its last words,
and stop it, each buffer it served marked as failed by it (LSP-BUFFER-STATE)
until a server opens it again."
  (unless (eq (lsp-server-status server) :stopped)
    (message "~a stopped (~a)~@[: ~a~]" (lsp-server-name server) why (first (lsp-said server)))
    (dolist (doc (lsp-server-documents server))
      (setf (tuatara.buffer:buffer-local (lsp-doc-buffer doc) 'lsp-failed) t))
    (lsp-stop server)))

(defun lsp-buffer-state (buffer)
  "How language servers serve BUFFER, for the mode line's sign
\(*LANGUAGE-SERVER-STATE-FUNCTIONS*): :READY while one that is ready has it
open, :FAILED once the one that served it died (LSP-SERVER-ENDED), else NIL."
  ;; asked of each window in each frame: nothing made
  (cond ((loop for doc in (buffer-docs buffer)
               thereis (loop for server in (lsp-doc-servers doc) thereis (eq (lsp-server-status server) :ready)))
         :ready)
        ((tuatara.buffer:buffer-local buffer 'lsp-failed) :failed)))

(defparameter *servers-end-seconds* 1/2
  "The seconds language servers are given to end, all together, as Tuatara ends: those
that have not answered being asked to (*ANSWERED-SERVER-END-SECONDS*).")

(defun lsp-stop-all (&optional editor)
  "End every language server (as the editor stops). What becomes of the changes not
saved is settled by then: the saves that waited for one are given up first
\(FORGET-WAITING-SAVES), as its end would have them made. The servers' programs
are waited for together, each *SERVERS-END-SECONDS* at most, or
*ANSWERED-SERVER-END-SECONDS* once it has answered being asked to end, and then
killed (TUATARA.IO:END-PROGRAMS-IN-TIME)."
  (declare (ignore editor))
  (forget-waiting-saves)
  (let ((servers (remove nil *lsp-servers* :key #'lsp-server-process)))
    (mapc #'lsp-stop *lsp-servers*)
    (tuatara.io:end-programs-in-time (mapcar #'lsp-server-process servers)
                                     (lambda (process)
                                       (if (shutdown-answered-p (find process servers :key #'lsp-server-process))
                                           *answered-server-end-seconds*
                                           *servers-end-seconds*)))))

;;; In step

(defun lsp-tick (editor)
  "Take in what servers sent (LSP-TAKE-IN) and the work done on it in the
background (LSP-TAKE-IN-BACKGROUND), send the changes waiting
\(LSP-SEND-CHANGES), and give up the questions not answered in their time
\(LSP-GIVE-UP-LATE); look again when the soonest change still waiting or
question's time is due, at once when not all that servers sent was taken in,
else not until a server sends something or a key is typed."
  (declare (ignore editor))
  (let ((left (nth-value 1 (lsp-take-in))))
    (lsp-take-in-background)
    (lsp-send-changes)
    (let* ((changes (lsp-changes-due-in))
           (late (lsp-give-up-late))
           (soonest (if (and changes late) (min changes late) (or changes late))))
      ;; what was left of what servers sent taken in soon, keys and drawing first
      (if left (min 0.001 (or soonest 0.001)) soonest))))

;;; The server's own questions, and what it tells

(define-lsp-request "workspace/configuration" (server params)
  ;; each item asked: what the server was given at its start under that section, else null
  (let ((options (lsp-server-options server)))
    (map 'vector (lambda (item)
                   (let ((section (tuatara.text:json-text item "section")))
                     (or (and options section
                              (apply #'tuatara.text:json-get options (uiop:split-string section :separator ".")))
                         :null)))
         (tuatara.text:json-items params "items"))))

(define-lsp-request "workspace/workspaceFolders" (server params)
  (lsp-workspace-folders server))

(define-lsp-request "window/workDoneProgress/create" (server params) :null)

(define-lsp-request "window/showMessageRequest" (server params)
  (message "~a: ~a" (lsp-server-name server) (tuatara.text:json-text params "message"))
  :null)

(define-lsp-notification "window/showMessage" (server params)
  ;; errors and warnings said; the rest kept in *Messages*
  (let ((text (format nil "~a: ~a" (lsp-server-name server) (tuatara.text:json-text params "message"))))
    (if (member (tuatara.text:json-integer params "type") '(1 2))
        (message "~a" text)
        (log-message text))))

(define-lsp-notification "window/logMessage" (server params)
  (tuatara.runtime:debug-report :file "~a: ~a" (lsp-server-name server) (tuatara.text:json-text params "message")))

(define-lsp-notification "$/progress" (server params)
  (let ((token (princ-to-string (tuatara.text:json-get params "token")))
        (value (tuatara.text:json-get params "value")))
    ;; each piece of work the server does (indexing, checking), as (TITLE WORDS PERCENT)
    (if (equal (tuatara.text:json-text value "kind") "end")
        (remhash token (lsp-server-progress server))
        (let* ((before (gethash token (lsp-server-progress server)))
               (title (or (tuatara.text:json-text value "title") (first before)))
               (percent (tuatara.text:json-get value "percentage")))
          (setf (gethash token (lsp-server-progress server))
                (list title
                      (format nil "~@[~a~]~@[: ~a~]" title (tuatara.text:json-text value "message"))
                      ;; the figure only rises
                      (if (realp percent) (max (round percent) (or (third before) 0)) (third before))))))))

(defun server-work (servers &key projects)
  "The work SERVERS are doing, each (WORDS PERCENT NAME), PERCENT NIL when the
server does not say, NAME the server's, with PROJECTS its project's after it."
  (loop for server in servers
        append (loop for (nil words percent) being the hash-values of (lsp-server-progress server)
                     collect (list words percent
                                   (if projects
                                       (format nil
                                               "~a ~a"
                                               (lsp-server-name server)
                                               (abbreviated-path (lsp-server-root server)))
                                       (lsp-server-name server))))))

(defun lsp-outside-work (&optional (buffer nil buffer-p))
  "The language servers' work, as *OUTSIDE-WORK-FUNCTIONS* has it: that of
the servers BUFFER is open in, or with none given that of every server, each
with its project."
  (if buffer-p
      (server-work (buffer-servers buffer))
      (server-work *lsp-servers* :projects t)))

;;; What went to and from the servers

(define-major-mode lsp-events-mode special-mode
  "The last messages to and from the language servers (\\[lsp-events]), the
newest last: when, which way (→ to the server, ← from it), and the message's
start; then the server's last lines on its error output.
\\<lsp-events-mode>\\[revert-buffer] lists them again; \\[quit-window] closes."
  :lighter "Events" :interactive nil)

(defun lsp-events-pieces (servers)
  "The text of the list of SERVERS' events, as RENDER-PIECES takes it."
  (if (null servers)
      (list (format nil "~%   No language server is running~%"))
      (loop for server in servers
            append (list* (cons (format nil "~a for ~a (~(~a~))~%" (lsp-server-name server)
                                        (abbreviated-path (lsp-server-root server)) (lsp-server-status server))
                                :header-line)
                          (append
                           (loop for (time to-it text) in (reverse (sb-thread:with-mutex ((lsp-server-lock server))
                                                                     (copy-list (lsp-server-events server))))
                                 collect (format nil "~a ~:[←~;→~] ~a~%"
                                                 (format-time "%T" time) to-it (tuatara.text:one-line text)))
                           (when (lsp-said server)
                             (cons (format nil "~%  Its error output, the last lines:~%")
                                   (mapcar (lambda (line) (format nil "  ~a~%" line)) (reverse (lsp-said server)))))
                           (list (string #\Newline)))))))

(define-command lsp-events (:cursors :once)
  "List the last messages to and from the language servers the current buffer
is open in (all those running when it is in none), the newest last, and what
each said on its error output: to see what a server was asked and answered
when it does not do what it should; the last *LSP-EVENTS-KEPT* of each are
kept."
  (let* ((servers (or (buffer-servers (current-buffer)) *lsp-servers*))
         (list (buffer-in-mode "*Language server events*" 'lsp-events-mode)))
    (render-pieces list (lambda () (lsp-events-pieces servers)) :point :start)
    (show-buffer list)
    (goto (tuatara.buffer:buffer-size list))))
