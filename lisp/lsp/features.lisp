;;;; lisp/lsp/features.lisp --- What language servers do for a buffer: completion, definitions, renames, layout.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a buffer open in a language server, M-x completion-at-point offers what
;;;; the server offers, M-x xref-find-definitions goes where it says a name is
;;;; defined, M-x lsp-find-references lists where it is used, M-x
;;;; lsp-describe-thing-at-point shows what the server knows of it, the echo
;;;; area shows the parameters of the call the cursor rests in, else what the
;;;; thing under it is, its other uses in the file are shown in
;;;; :symbol-highlight, M-x lsp-rename renames it everywhere, M-x
;;;; lsp-code-actions offers the server's fixes, and M-x format-buffer and M-x
;;;; format-region lay out code as the server does. Of several servers for one
;;;; language, each does what the language leaves to it.

(in-package #:tuatara.lsp)

(define-setting *lsp-signature-help* t
  "Whether the echo area shows the parameters of the call the cursor is in, as
the language server knows them, once the cursor rests there.
- t: it shows them.
- nil: it does not."
  :values boolean)

(define-setting *lsp-hover-echo* t
  "Whether the echo area shows what the thing the cursor rests on is (its type,
its signature), as the language server knows it, when the cursor is in no
call whose parameters are shown.
- t: it shows it.
- nil: it does not."
  :values boolean)

(define-setting *lsp-highlight-symbol* t
  "Whether the name the cursor rests on, and its other uses the language server
finds in the file, are shown in :symbol-highlight.
- t: they are.
- nil: they are not."
  :values boolean)

(define-setting *lsp-idle-delay* 0.5
  "How long the cursor rests before what is known of where it stands is shown:
what a server found wrong there, the parameters of the call, what the thing
is. A shorter rest shows it sooner and may ask the server more often as you
move; a longer one asks less and shows later.
- a time: seconds, or words such as \"500ms\" or \"1s\"; 0.5 as standard."
  :values (seconds 0 *))

(defun lsp-feature-allowed-p (server feature)
  "True when SERVER may serve FEATURE (\"completion\") for its language: not
left to another of the language's servers (the :ONLY and :EXCEPT of
LANGUAGE-TOOLS)."
  (let* ((tools (language-tools (lsp-server-language server)))
         (only (cdr (assoc (lsp-server-name server) (getf tools :only) :test #'string=)))
         (except (cdr (assoc (lsp-server-name server) (getf tools :except) :test #'string=))))
    (and (or (null only) (member feature only :test #'string=))
         (not (member feature except :test #'string=)))))

(defun server-capability-p (server &rest path)
  "True when SERVER said it has the capability PATH leads to in its
capabilities (\"hoverProvider\"; \"semanticTokensProvider\" \"full\"), ready
or not: there, and not JSON false."
  (let ((offered (apply #'tuatara.text:json-get (lsp-server-capabilities server) path)))
    (and offered (not (eq offered :false)))))

(defun server-offers-p (server capability &optional feature)
  "True when SERVER is ready, offers CAPABILITY (\"hoverProvider\") and may serve FEATURE."
  (and (eq (lsp-server-status server) :ready)
       (server-capability-p server capability)
       (or (null feature) (lsp-feature-allowed-p server feature))))

(defun doc-server-offers (doc capability &optional feature)
  "The first server DOC is open in that offers CAPABILITY and may serve FEATURE, or NIL."
  (find-if (lambda (server) (server-offers-p server capability feature)) (lsp-doc-servers doc)))

(defun lsp-doc-at (buffer position capability &optional feature)
  "The document of BUFFER that shows POSITION and has a server offering
CAPABILITY for FEATURE, and that server, as two values; NIL when there is none."
  (dolist (doc (buffer-docs buffer) nil)
    (when (lsp-doc-covers-p doc position)
      (let ((server (doc-server-offers doc capability feature)))
        (when server (return (values doc server)))))))

(defun lsp-server-offers (buffer capability &optional feature)
  "The document of BUFFER's whole text and its server that offers CAPABILITY
for FEATURE, as two values, as LSP-DOC-AT gives them; NIL for a buffer whose
whole text no server sees (a note: its blocks are seen apart)."
  (let ((doc (find-if-not #'lsp-doc-shadow (buffer-docs buffer))))
    (when doc
      (let ((server (doc-server-offers doc capability feature)))
        (and server (values doc server))))))

(defmacro with-lsp-server ((doc server) (buffer capability feature &key (position nil positioned) none else) &body body)
  "Run BODY with DOC and SERVER bound to the document of BUFFER and its server
that offers CAPABILITY for FEATURE, BUFFER's changes sent first so that what
is asked is asked of its text as it is. With POSITION, the document is the
one showing it (LSP-DOC-AT), else the one of the whole text
\(LSP-SERVER-OFFERS). With no such server, NONE is said, if given, and ELSE
is the value."
  `(progn
     (lsp-in-step ,buffer)
     (multiple-value-bind (,doc ,server)
         ,(if positioned
              `(lsp-doc-at ,buffer ,position ,capability ,feature)
              `(lsp-server-offers ,buffer ,capability ,feature))
       (if (null ,server)
           (progn ,@(and none `((message ,none))) ,else)
           (progn ,@body)))))

(defun lsp-failure-said (server what error)
  "Say that SERVER could not do WHAT (\"describe what is here\") and why when
ERROR, what a question to it came to as LSP-REQUEST gives it (a time out,
the server's words); true then."
  (when error
    (message "~a could not ~a: ~a" (lsp-server-name server) what (lsp-error-words error))
    t))

(defun lsp-ask-doc (server doc method params what then)
  "Ask SERVER METHOD with PARAMS of DOC and call THEN with the result on the
editor's thread once it comes, when DOC is as it was asked of; else say that
SERVER could not do WHAT, or that the text changed meanwhile. The editor goes on
meanwhile; *LSP-WAIT* seconds is the longest the answer is waited for."
  (let ((version (lsp-doc-version doc)))
    (lsp-request server method params
                 (lambda (result error)
                   (cond ((lsp-failure-said server what error))
                         ((not (doc-unchanged-p doc version))
                          (message "~a changed meanwhile: not ~a"
                                   (tuatara.buffer:buffer-name (lsp-doc-buffer doc)) what))
                         (t (funcall then result))))
                 :seconds *lsp-wait*)))

(defun lsp-later (doc server method params what then &optional (else (constantly nil)))
  "A LATER asking SERVER METHOD with PARAMS of DOC, for a command that takes
its answer when it comes (TAKE-ANSWER): its values are those THEN gives of
the result, values or a LATER, while DOC is as it was asked of, *LSP-WAIT*
seconds at most. When THEN gives NIL, or the server could not answer (said: it
could not do WHAT), stopped meanwhile included, they are those ELSE, a
function of no arguments, gives, values or a LATER. The same question of DOC
asked again before the answer comes takes its place: only the newer one is
answered."
  (let ((version (lsp-doc-version doc))
        (buffer (lsp-doc-buffer doc)))
    (later (lambda (give)
             (labels ((offer (&optional first &rest more)
                        (cond ((later-p first) (take-answer buffer #'offer first))
                              (first (apply give first more))
                              (t (multiple-value-call #'take-answer buffer give (funcall else))))))
               (lsp-ask-anew doc method server method params
                             (lambda (result error)
                               (cond ((lsp-failure-said server what error) (offer))
                                     ((doc-unchanged-p doc version)
                                      (multiple-value-call #'offer (funcall then result)))))
                             :seconds *lsp-wait*))))))

(defun markup-source (contents)
  "CONTENTS, what a server says of a thing (a string, MarkupContent, MarkedString
or a list of them), as one Markdown text: a MarkedString's code in a fence."
  (typecase contents
    (string contents)
    (hash-table (let ((value (or (tuatara.text:json-get contents "value") ""))
                      (language (tuatara.text:json-get contents "language")))
                  (if language (format nil "```~a~%~a~%```" language value) value)))
    (vector (format nil "~{~a~^~%~%~}" (map 'list #'markup-source contents)))
    (t "")))

(defun markup-text (contents)
  "CONTENTS, what a server says of a thing (MARKUP-SOURCE), as plain text: code
fences taken out, blank lines kept single, nothing in it read as a key where
help or the completion box shows it (ESCAPE-KEY-MARKS)."
  (let ((text (markup-source contents)))
    (escape-key-marks
     (string-trim '(#\Newline #\Space)
                  (cl-ppcre:regex-replace-all "\\n{3,}"
                                              (cl-ppcre:regex-replace-all "(?m)^```[^`\\n]*$" text "")
                                              (format nil "~%~%"))))))

;;; Completion

(defun lsp-word-bounds (buffer position)
  "Where the name at POSITION of BUFFER (TUATARA.TEXT:NAME-CHAR-P) starts and
ends, as two values (WORD-BOUNDS-AT); both POSITION when there is none."
  (word-bounds-at buffer position #'tuatara.text:name-char-p))

(defun lsp-word-at (buffer position)
  "The name at POSITION of BUFFER (LSP-WORD-BOUNDS), or NIL."
  (multiple-value-bind (start end) (lsp-word-bounds buffer position)
    (and (< start end) (tuatara.buffer:buffer-string buffer :start start :end end))))

(defvar *completions-resolved* (make-hash-table :test 'eq :weakness :key)
  "The completions servers offered whose details have been asked for
\(LSP-RESOLVE-COMPLETION), each kept only while the completion is: :ASKED,
then :ANSWERED once the answer came.")

(defvar *completion-origins* (make-hash-table :test 'eq :weakness :key)
  "The completions servers offered, each kept only while the completion is,
with what it was offered for: (DOC SERVER THEN POSITION), THEN a copy of DOC
with the text it was asked of (DOC-COPY-AS-SENT), POSITION the byte asked at.")

(defun server-resolves-p (server provider)
  "True when SERVER gives what it leaves out of what PROVIDER, a capability
\(\"completionProvider\", \"codeLensProvider\"), sends only when asked: its
resolveProvider is true."
  (tuatara.text:json-true-p (tuatara.text:json-get (lsp-server-capabilities server) provider "resolveProvider")))

(defun lsp-resolve-completion (server item &optional then)
  "Ask SERVER, once, for what it leaves out of ITEM, a completion it offered,
until it is chosen (its documentation, what it is, the other edits it makes);
put in ITEM once it comes, for the box beside the list to show. THEN, when
given, is called with no arguments once it is put in; it is asked again for
that when it was asked before and has not yet answered."
  (when (and (server-resolves-p server "completionProvider")
             (or (not (gethash item *completions-resolved*))
                 (and then (eq (gethash item *completions-resolved*) :asked))))
    (setf (gethash item *completions-resolved*) :asked)
    (lsp-request server "completionItem/resolve" item
                 (lambda (result error)
                   (when (and (null error) (hash-table-p result))
                     (setf (gethash item *completions-resolved*) :answered)
                     (dolist (key '("documentation" "detail" "additionalTextEdits"))
                       (let ((value (tuatara.text:json-get result key)))
                         (when value (setf (gethash key item) value))))
                     (when then (funcall then))))
                 :seconds *lsp-wait*)))

(defun completion-item-insert (item)
  "What ITEM, a completion a server offers, puts in: its edit's text, its text,
or its label."
  (or (tuatara.text:json-text item "textEdit" "newText") (tuatara.text:json-text item "insertText")
      (tuatara.text:json-text item "label") ""))

(defun lsp-completion-item-text (item)
  "What ITEM, a completion a server offers, is matched by and shown as: what
it puts in; for a snippet (put in by LSP-COMPLETION-INSERTED), its label."
  (if (snippet-item-p item)
      (or (tuatara.text:json-text item "filterText") (tuatara.text:json-text item "label") "")
      (completion-item-insert item)))

(defun snippet-item-p (item)
  "True when ITEM, a completion a server offers, is a snippet: text with fields to fill in."
  (and (hash-table-p item) (eql 2 (tuatara.text:json-get item "insertTextFormat"))))

(defun put-completion-edits (buffer item)
  "Make the other edits of ITEM, a server's completion just put in BUFFER
\(an import of the name), as one change: placed in the text it was offered
for (*COMPLETION-ORIGINS*), moved with what was typed since; true when they
were made."
  (destructuring-bind (&optional doc server then position) (gethash item *completion-origins*)
    (declare (ignore position))
    (let ((edits (and doc (member doc (buffer-docs buffer))
                      (doc-text-edits then server (tuatara.text:json-get item "additionalTextEdits")))))
      (and edits (plusp (put-in-edits buffer edits))))))

(defun completion-item-range (item)
  "The range of text ITEM, a completion a server offers, is to replace, as the server sent it; NIL when it names none."
  (or (tuatara.text:json-get item "textEdit" "range") (tuatara.text:json-get item "textEdit" "insert")))

(defun completion-place-edits (buffer item start end)
  "The edits that make ITEM, a server's completion just put in BUFFER from
START below END, replace the text it names and no other: what it names before
START and after END taken out, and what is before its range there again; and
where the completion then starts and ends. Three values, the edits an empty
vector when it replaced just that, or when the line is not as it was when the
completion was asked for."
  (destructuring-bind (&optional doc server then position) (gethash item *completion-origins*)
    (declare (ignore doc))
    (let* ((range (and then (completion-item-range item)))
           (sent (and range (lsp-doc-sent-rope then)))
           (now (tuatara.buffer:buffer-text buffer))
           (line-start (tuatara.text:line->byte now (tuatara.text:byte->line now start))))
      (flet ((sent-byte (key)
               (multiple-value-bind (line character) (position-line-character (tuatara.text:json-get range key))
                 (and line (sent-line-byte (lsp-server-encoding server) sent
                                           (and (lsp-doc-shadow then) (lsp-doc-rope then)) (lsp-doc-skipped then)
                                           line character))))
             (same-p (from to at)
               ;; the text sent from FROM to TO is BUFFER's text now from AT
               (and (<= from to) (<= 0 at (+ at (- to from)) (tuatara.text:rope-octet-length now))
                    (tuatara.text:char-boundary-p now at) (tuatara.text:char-boundary-p now (+ at (- to from)))
                    (string= (tuatara.text:rope-string sent :start from :end to)
                             (tuatara.text:rope-string now :start at :end (+ at (- to from)))))))
        (let* ((from (and range (sent-byte "start")))
               (to (and range (sent-byte "end")))
               (sent-start (and from (tuatara.text:line->byte sent (tuatara.text:byte->line sent from))))
               ;; where the text put in begins, in the text sent
               (word (and from (+ sent-start (- start line-start)))))
          (if (and from to (<= from position to) (<= word position) (same-p sent-start word line-start)
                   (same-p position to end))
              (let ((kept (if (< word from) (tuatara.text:rope-octets sent :start word :end from) nil))
                    (before (max 0 (- word from))))
                (values (coerce (append (and (or kept (plusp before))
                                             (list (tuatara.text:make-edit (- start before) start kept)))
                                        (and (< position to)
                                             (list (tuatara.text:make-edit end (+ end (- to position))))))
                                'vector)
                        (+ (- start before) (length kept))
                        (+ (- end before) (length kept))))
              (values #() start end)))))))

(defun lsp-completion-inserted (buffer candidate start end)
  "After CANDIDATE was put in BUFFER from START below END: when it is a
server's that names the text it replaces, that text replaced and no other
\(COMPLETION-PLACE-EDITS); when it is a snippet, the snippet in its place, its
fields to fill in; then the other edits the completion makes (an import of the
name), in the same step of undo. Those its server gives only when asked are put
in once it answers, while nothing else has changed the text, joined to that
step."
  (let ((item (candidate-value candidate))
        ;; the undo history before the candidate went in, which may be put in outside a command
        (since (cdr (tuatara.buffer:buffer-undo-stack buffer))))
    (when (hash-table-p item)
      (multiple-value-bind (edits from to) (completion-place-edits buffer item start end)
        (when (plusp (put-in-edits buffer edits))
          (setf start from end to)
          (tuatara.buffer:merge-undo-groups buffer since))))
    (when (snippet-item-p item)
      (put-snippet buffer start end
                   (make-snippet (tuatara.text:json-text item "label") nil (completion-item-insert item))))
    (let ((origin (and (hash-table-p item) (gethash item *completion-origins*))))
      (cond ((null origin))
            ((tuatara.text:json-get item "additionalTextEdits")
             (when (put-completion-edits buffer item)
               (tuatara.buffer:merge-undo-groups buffer since)))
            ((not (eq (gethash item *completions-resolved*) :answered))
             (let ((version (tuatara.buffer:buffer-version buffer)))
               (lsp-resolve-completion (second origin) item
                                       (lambda ()
                                         (when (and (live-buffer-p buffer)
                                                    (eq version (tuatara.buffer:buffer-version buffer))
                                                    (tuatara.text:json-get item "additionalTextEdits"))
                                           (let ((since (cdr (tuatara.buffer:buffer-undo-stack buffer))))
                                             (when (put-completion-edits buffer item)
                                               (tuatara.buffer:merge-undo-groups buffer since))))))))))))

(defun completion-items (result)
  "The completions RESULT, a server's answer, offers, as a list: a list's
items, or an array of them; any that is no object left out."
  (remove-if-not #'hash-table-p
                 (coerce (if (hash-table-p result)
                             (tuatara.text:json-items result "items")
                             (tuatara.text:json-items result)) 'list)))

(defun lsp-completion-start (buffer doc server items position)
  "Where the text completed at POSITION of BUFFER begins: where ITEMS,
SERVER's completions for DOC, say their edits begin, when those that say so
agree, or the start of the name there, whichever comes first; the start of the
name when they differ, each put in its own place once chosen
\(COMPLETION-PLACE-EDITS)."
  (let* ((starts (loop for item in items
                       for range = (completion-item-range item)
                       for start = (and range (multiple-value-list
                                               (position-line-character (tuatara.text:json-get range "start"))))
                       when (first start) collect start))
         (edit-start (and starts (every (lambda (start) (equal start (first starts))) (rest starts))
                          (doc-line-byte doc server (first (first starts)) (second (first starts))))))
    (min position (or edit-start position) (lsp-word-bounds buffer position))))

(defun lsp-completion-annotation (candidate)
  "What is said beside CANDIDATE, a server's completion: what it is, else its
label when that is not what it puts in."
  (let ((item (candidate-value candidate)))
    (format nil "~@[~a~]" (or (tuatara.text:json-text item "detail")
                              (let ((label (tuatara.text:json-text item "label")))
                                (and label (string/= label (candidate-string candidate)) label))))))

(defun lsp-completion-at-point (buffer position else)
  "What a server offers to complete at POSITION of BUFFER, as
MODE-COMPLETION-AT-POINT gives it, a LATER (LSP-LATER): the word's start and
end, the candidates, and the functions giving what is said beside each and
its documentation, and, last, true when the server says they are only a part of
what there is (isIncomplete). When no server completes there, or it offers
nothing or does not answer in time, what ELSE, a function of no arguments,
gives."
  (with-lsp-server (doc server) (buffer "completionProvider" "completion" :position position :else (funcall else))
    (lsp-later doc server "textDocument/completion" (doc-params doc server position) "complete"
               (lambda (result)
                 (let ((items (completion-items result))
                       (origin (list doc server (doc-copy-as-sent doc) position)))
                   (dolist (item items)
                     (setf (gethash item *completion-origins*) origin))
                   (when items
                     (values (lsp-completion-start buffer doc server items position) position
                             (mapcar (lambda (item) (make-candidate (lsp-completion-item-text item) :value item))
                                     items)
                             #'lsp-completion-annotation
                             (lambda (candidate)
                               (let ((item (candidate-value candidate)))
                                 (if (tuatara.text:json-get item "documentation")
                                     (markup-text (tuatara.text:json-get item "documentation"))
                                     ;; none yet: asked of the server, which may send it later
                                     (progn (lsp-resolve-completion server item)
                                            (values nil (and (server-resolves-p server "completionProvider")
                                                             (not (eq (gethash item *completions-resolved*)
                                                                      :answered))))))))
                             #'tuatara.text:name-char-p
                             nil
                             (tuatara.text:json-true-p (tuatara.text:json-get result "isIncomplete"))))))
               else)))

(defmethod mode-completion-at-point :around (mode buffer position)
  "In a buffer open in a language server that completes, what the server
offers once it answers; else, or when it offers nothing, what the mode offers."
  (if (buffer-servers buffer)
      (lsp-completion-at-point buffer position (lambda () (call-next-method)))
      (call-next-method)))

;;; Definitions and references

(defvar *location-files* nil
  "While a server's places are made DEFINITIONs, the texts of the files read
for them, ropes by path, each file read once; NIL otherwise.")

(defvar *lsp-location-file-largest* (* 2 1024 1024)
  "The largest file, in octets, whose line a server names is read to show it
beside the place.")

(defvar *lsp-location-line-length* 200
  "The most characters of a line shown beside a place a server names.")

(defvar *lsp-location-files-total* (* 16 1024 1024)
  "The most octets of files read in all to show the lines of the places one
question to a server names; past it, the places of files not read yet are
shown without their lines, so that hundreds of them never hold the editor up.")

(defvar *location-octets-left* nil
  "While a server's places are made DEFINITIONs, the octets of files that may
still be read for their lines (*LSP-LOCATION-FILES-TOTAL*); NIL when they are
not counted.")

(defun location-file-rope (server path)
  "The text of the file at PATH, for the places SERVER names in it, as a
rope: read when it is in SERVER's project, not untrusted (UNTRUSTED-PATH-P), no
larger than *LSP-LOCATION-FILE-LARGEST* and than the octets left to read
\(*LSP-LOCATION-FILES-TOTAL*); else NIL. Each file read once while
*LOCATION-FILES* keeps them; its lines are found in the rope, never made
into strings but for the line shown."
  (multiple-value-bind (kept known) (if *location-files* (gethash path *location-files*) (values nil nil))
    (if known
        kept
        (let ((rope (and (or (null *location-octets-left*) (plusp *location-octets-left*))
                         (tuatara.io:really-within-p path (lsp-server-root server))
                         (not (untrusted-path-p path))
                         (let ((octets (handler-case
                                           (tuatara.io:file-octets
                                            path :limit (min *lsp-location-file-largest*
                                                             (or *location-octets-left* most-positive-fixnum)))
                                         ;; a file that cannot be read, or is too large, shows no line
                                         (tuatara.io:file-system-error () nil))))
                           (when octets
                             (when *location-octets-left* (decf *location-octets-left* (length octets)))
                             (tuatara.text:octets->rope (coerce octets 'tuatara.text:octets)))))))
          (when *location-files* (setf (gethash path *location-files*) rope))
          rope))))

(defun shown-line-text (rope line)
  "The 0-based LINE of ROPE as shown beside a place a server names: without
the spaces and tabs about it, *LSP-LOCATION-LINE-LENGTH* characters at most,
no more than four times as many octets of it read."
  (let ((text (string-trim '(#\Space #\Tab) (tuatara.text:rope-line-text rope line (* 4 *lsp-location-line-length*)))))
    (subseq text 0 (min (length text) *lsp-location-line-length*))))

(defun location-line (server path line)
  "The text of the 0-based LINE of the file at PATH, for a place SERVER names:
from the buffer that has it open, else from the file (LOCATION-FILE-ROPE);
empty otherwise. At most *LSP-LOCATION-LINE-LENGTH* characters of it."
  (let* ((open (buffer-visiting path))
         (rope (if open (tuatara.buffer:buffer-text open) (location-file-rope server path))))
    (if rope (shown-line-text rope line) "")))

(defun location-uri (location)
  "The uniform resource identifier (URI) of the file LOCATION, a place a
server names (a Location or a LocationLink), is in, or NIL."
  (or (tuatara.text:json-text location "targetUri") (tuatara.text:json-text location "uri")))

(defun lsp-location-definition (server location)
  "LOCATION, a place a server names (a Location or a LocationLink), as a
DEFINITION: in a note's source blocks when it names them; NIL when it names
no place."
  (let* ((uri (location-uri location))
         (range (or (tuatara.text:json-get location "targetSelectionRange") (tuatara.text:json-get location "range")))
         (doc (and uri (lsp-doc-of-uri uri))))
    (cond ((not (and uri (position-line-character (tuatara.text:json-get range "start")))) nil)
          ((and doc (lsp-doc-shadow doc))
           (let* ((buffer (lsp-doc-buffer doc))
                  (rope (tuatara.buffer:buffer-text buffer))
                  (at (doc-byte doc server (tuatara.text:json-get range "start")))
                  (line (tuatara.text:byte->line rope at)))
             (make-definition (format nil "~d: ~a" (user-count-number line :line) (shown-line-text rope line))
                              (tuatara.buffer:buffer-name buffer)
                              (lambda ()
                                (if (live-buffer-p buffer) (values buffer (min at (tuatara.buffer:buffer-size buffer)))
                                    (values nil "Its buffer is gone"))))))
          (t (file-location-definition server uri (tuatara.text:json-get range "start"))))))

(defun file-location-definition (server uri start)
  "The place START, a position SERVER sent, of the file uniform resource
identifier (URI) names, as a DEFINITION."
  (let ((path (uri-path uri))
        (line (tuatara.text:json-integer start "line")))
    (make-definition (format nil "~d: ~a" (user-count-number line :line) (if path (location-line server path line) ""))
                     (if path (abbreviated-path path) uri)
                     (lambda ()
                       (multiple-value-bind (buffer at) (uri-place server uri start :visit t)
                         (if buffer
                             (values buffer at)
                             (values nil (format nil "~a is no file here" (if path (abbreviated-path path) uri)))))))))

(defun location-definitions (server result then)
  "Call THEN on the editor's thread with RESULT, the places SERVER named (a
Location, or a vector of Locations or LocationLinks), as DEFINITIONs, those
naming no place left out: at once when none is in a file not open, else once
those files are read for their lines in the background, each read once,
*LSP-LOCATION-FILES-TOTAL* octets in all."
  (let* ((locations (if (hash-table-p result) (vector result) (tuatara.text:json-items result)))
         (paths (remove-duplicates
                 (loop for location across locations
                       for uri = (location-uri location)
                       for path = (and uri (not (lsp-doc-of-uri uri)) (uri-path uri))
                       when (and path (not (buffer-visiting path))) collect path)
                 :test #'equal)))
    (flet ((definitions (files)
             ;; the files not read have no line to show: none is read here, on the editor's thread
             (let ((*location-files* files)
                   (*location-octets-left* 0))
               (funcall then (remove nil (map 'list (lambda (location) (lsp-location-definition server location))
                                              locations))))))
      (if (null paths)
          (definitions (make-hash-table :test 'equal))
          (lsp-in-background (lambda ()
                               (let ((*location-files* (make-hash-table :test 'equal))
                                     (*location-octets-left* *lsp-location-files-total*))
                                 (dolist (path paths *location-files*)
                                   (location-file-rope server path))))
                             (lambda (files) (definitions (or files (make-hash-table :test 'equal)))))))))

(defun location-params (doc server position extra-params)
  "The parameters asking SERVER of the thing at POSITION of DOC, with
EXTRA-PARAMS (keys and values) added."
  (let ((params (doc-params doc server position)))
    (loop for (key value) on extra-params by #'cddr do (setf (gethash key params) value))
    params))

(defun lsp-locations (buffer method capability feature else &key (position (tuatara.buffer:buffer-point buffer)))
  "The places the server of BUFFER that offers CAPABILITY names for the thing
at POSITION (point), asked by METHOD, as DEFINITIONs, a LATER (LSP-LATER).
When no server offers it, or it names none or does not answer in time (said
in the echo area), what ELSE, a function of no arguments, gives."
  (with-lsp-server (doc server) (buffer capability feature :position position :else (funcall else))
    (lsp-later doc server method (doc-params doc server position) "find that"
               (lambda (result) (later (lambda (give) (location-definitions server result give))))
               else)))

(defun lsp-ask-locations (buffer method capability feature then &key position extra-params)
  "Ask the server of BUFFER that offers CAPABILITY for FEATURE, by METHOD with
EXTRA-PARAMS (keys and values) added, for the places it names for the thing at
POSITION, and call THEN with them as DEFINITIONs once they come, while BUFFER
is as it was asked of (LSP-ASK-DOC). The editor goes on meanwhile. :NONE when
no server offers it."
  (with-lsp-server (doc server) (buffer capability feature :position position :else :none)
    (lsp-ask-doc server doc method (location-params doc server position extra-params) "find that"
                 (lambda (result) (location-definitions server result then)))))

(defmethod mode-name-at-point :around (mode buffer position)
  "In a buffer open in a server that finds definitions, the word at point; else as the mode finds it."
  (or (call-next-method)
      (and (lsp-doc-at buffer position "definitionProvider" "goto-definition") (lsp-word-at buffer position))))

(defmethod mode-finds-definitions-p :around (mode buffer)
  "True in a buffer open in a server that finds definitions; else as the mode says."
  (or (and (lsp-doc-at buffer (tuatara.buffer:buffer-point buffer) "definitionProvider" "goto-definition") t)
      (call-next-method)))

(defmethod mode-find-definitions :around (mode buffer name)
  "In a buffer open in a server that finds definitions, where the server says
the name at point is defined, once it answers, *LSP-WAIT* seconds at most;
else, or when it names none, as the mode finds them."
  (flet ((own ()
           (let ((own (call-next-method)))
             (if (eq own :none) '() own))))
    (let* ((point (tuatara.buffer:buffer-point buffer))
           (server (nth-value 1 (lsp-doc-at buffer point "definitionProvider" "goto-definition"))))
      (cond ((null server) (call-next-method))
            ((equal name (lsp-word-at buffer point))
             (lsp-locations buffer "textDocument/definition" "definitionProvider" "goto-definition" #'own))
            (t (own))))))

(defun show-server-places (found title again &key (nothing "None the server knows of") one-at-once)
  "Show FOUND, the places a server names (DEFINITIONs), in *xref* under TITLE,
AGAIN a function giving them anew; with ONE-AT-ONCE, go to the only one at
once. NOTHING is said when there are none."
  (cond ((null found) (message "~a" nothing))
        ((and one-at-once (null (rest found))) (follow-definition (first found)))
        (t (push-xref-marker)
           (show-definitions title found :again again))))

(defun lsp-go-to-locations (method capability feature what &key extra-params one-at-once title)
  "Show where the server of the current buffer that offers CAPABILITY says,
asked by METHOD with EXTRA-PARAMS, the thing at point has WHAT
\(\"implementations\"), in *xref* once it answers (SHOW-SERVER-PLACES,
ONE-AT-ONCE as it takes it), under TITLE or WHAT of the thing's name."
  (let* ((buffer (current-buffer))
         (position (point))
         (title (or title (format nil "~a of ~a" what (or (lsp-word-at buffer position) "this")))))
    (labels ((ask (then)
               (lsp-ask-locations buffer method capability feature then
                                  :position (min position (tuatara.buffer:buffer-size buffer))
                                  :extra-params extra-params))
             (again ()
               ;; the list kept until the server answers, then shown anew
               (ask (lambda (found) (when found (show-definitions title found :again #'again))))
               nil))
      (when (eq (ask (lambda (found)
                       (show-server-places found title #'again
                                           :nothing (format nil "No ~a the server knows of" what)
                                           :one-at-once one-at-once)))
                :none)
        (message "No language server here finds ~a" what)))))

(define-command lsp-find-implementations ()
  "Go to the implementations of the thing at point (of a trait, an interface,
an abstract method), as its language server finds them: there at once when it
is one, else listed in *xref*."
  (lsp-go-to-locations "textDocument/implementation" "implementationProvider" "goto-implementation" "implementations"
                       :one-at-once t))

(define-command lsp-find-type-definition ()
  "Go to the definition of the type of the thing at point (a variable's type,
a function's result), as its language server finds it."
  (lsp-go-to-locations "textDocument/typeDefinition" "typeDefinitionProvider" "goto-type-definition" "type definitions"
                       :one-at-once t))

(define-command lsp-find-references (:cursors :once)
  "List where the thing at point is used, as its language server finds it, in
*xref*: RET goes to one."
  (lsp-go-to-locations "textDocument/references" "referencesProvider" "goto-reference" "uses"
                       :extra-params (list "context" (tuatara.text:json-object "includeDeclaration" t))
                       :title (or (lsp-word-at (current-buffer) (point)) "this")))

;;; What the server knows of a thing

(define-command lsp-describe-thing-at-point (:cursors :once)
  "Show what the language server knows of the thing at point (its type, its
documentation) in *Help*, once it answers."
  (let ((buffer (current-buffer)))
    (with-lsp-server (doc server) (buffer "hoverProvider" "hover" :position (point)
                                          :none "No language server here describes things")
      (lsp-ask-doc server doc "textDocument/hover" (doc-params doc server (point)) "describe what is here"
                   (lambda (result)
                     (let ((text (and result (markup-text (tuatara.text:json-get result "contents")))))
                       (if (or (null text) (zerop (length text)))
                           (message "~a knows nothing of what is here" (lsp-server-name server))
                           (show-help (format nil "~a~%~%(~a)~%" text (lsp-server-name server))))))))))

(defun lsp-signature-words (result)
  "RESULT, a server's signature help, as a line: the signature, the parameter
the cursor is at named."
  (let* ((signatures (tuatara.text:json-items result "signatures"))
         (signature (and (plusp (length signatures))
                         (aref signatures
                               (max 0
                                    (min (or (tuatara.text:json-integer result "activeSignature") 0)
                                         (1- (length signatures)))))))
         (label (tuatara.text:json-text signature "label"))
         (parameter (tuatara.text:json-text signature "parameters"
                                            (or (tuatara.text:json-integer signature "activeParameter")
                                                (tuatara.text:json-integer result "activeParameter") -1)
                                            "label")))
    (and label (if parameter (format nil "~a  — ~a" label parameter) label))))

(defun last-fenced-block (text)
  "The code of the last block TEXT, Markdown, fences with ``` (the lines after
the opening fence's line, up to the closing fence), or NIL when it has none.
Complexity: O(length of TEXT)."
  (let ((start 0) (last nil))
    (loop (let* ((open (search "```" text :start2 start))
                 (newline (and open (position #\Newline text :start (+ open 3))))
                 (close (and newline (search "```" text :start2 (1+ newline)))))
            ;; with no fence closed after this one's line, none later can be either
            (unless close (return last))
            (setf last (subseq text (1+ newline) close)
                  start (+ close 3))))))

(defun hover-summary (contents)
  "What a server says of a thing (CONTENTS, as MARKUP-TEXT takes it) as one
line: its last block of code, which is its type or signature, else its first
line of words."
  (let* ((text (markup-source contents))
         (code (last-fenced-block text))
         (line (if code
                   (format nil "~{~a~^ ~}" (remove "" (mapcar (lambda (l) (string-trim '(#\Space #\Tab) l))
                                                              (uiop:split-string code :separator '(#\Newline)))
                                                   :test #'string=))
                   (find-if (lambda (l) (plusp (length l)))
                            (mapcar (lambda (l) (string-trim '(#\Space #\Tab) l))
                                    (uiop:split-string (markup-text contents) :separator '(#\Newline)))))))
    (and line (plusp (length line)) line)))

(defun lsp-echo-hover (buffer position)
  "Ask the server of BUFFER that describes things what the thing at POSITION
is, and say it in a line once it comes, while the cursor is still there and
nothing else is said."
  (multiple-value-bind (doc server) (and *lsp-hover-echo* (lsp-word-at buffer position)
                                         (lsp-doc-at buffer position "hoverProvider" "hover"))
    (when server
      (lsp-ask-anew doc :hover server "textDocument/hover" (doc-params doc server position)
                    (lambda (result error)
                      (declare (ignore error))
                      (let ((line (and (hash-table-p result)
                                       (hover-summary (tuatara.text:json-get result "contents")))))
                        (when (and line
                                   (eq (current-buffer) buffer)
                                   (eql (point) position)
                                   (null (editor-message *editor*)))
                          (echo "~a" line))))
                    :seconds *lsp-wait*))))

(defun lsp-echo-at (buffer position)
  "Say in the echo area the parameters of the call at POSITION of BUFFER, as
its server knows them, once they come; with no call there, what the thing at
POSITION is (LSP-ECHO-HOVER)."
  (multiple-value-bind (doc server)
      (and *lsp-signature-help* (lsp-doc-at buffer position "signatureHelpProvider" "signature-help"))
    (if (null server)
        (lsp-echo-hover buffer position)
        (lsp-ask-anew doc :signature server "textDocument/signatureHelp" (doc-params doc server position)
                      (lambda (result error)
                        (declare (ignore error))
                        (let ((words (and (hash-table-p result) (lsp-signature-words result))))
                          (cond ((not (and (eq (current-buffer) buffer) (eql (point) position))))
                                (words (when (null (editor-message *editor*)) (echo "~a" words)))
                                (t (lsp-echo-hover buffer position)))))
                      :seconds *lsp-wait*))))

;;; The name at the cursor, and its other uses

(defvar *lsp-most-highlights* 2000
  "The most uses of the name the cursor rests on that are shown in a buffer.")

(defun symbol-highlight-items (doc server result)
  "RESULT, SERVER's answer of a name's uses in DOC, as the places to show them
in :symbol-highlight, each (START END FACE), *LSP-MOST-HIGHLIGHTS* at most, a
vector in order of place."
  (sort (coerce (loop for h across (tuatara.text:json-items result)
                      for i below *lsp-most-highlights*
                      for (start end) = (multiple-value-list
                                         (doc-range-bytes doc server (tuatara.text:json-get h "range")))
                      when start
                        collect (list start end :symbol-highlight))
                'simple-vector)
        #'< :key #'first))

(defun lsp-ask-symbol-highlights (buffer position)
  "Ask the server of BUFFER that finds a name's uses for those of the name at
POSITION in its file, and show them once they come, while the cursor is still
there."
  (multiple-value-bind (doc server) (and *lsp-highlight-symbol* (lsp-word-at buffer position)
                                         (lsp-doc-at buffer position "documentHighlightProvider" "document-highlight"))
    (when server
      (lsp-ask-anew doc :highlight server "textDocument/documentHighlight" (doc-params doc server position)
                    (lambda (result error)
                      (when (and (null error) (live-buffer-p buffer)
                                 (eql (tuatara.buffer:buffer-point buffer) position))
                        (setf (tuatara.buffer:buffer-local buffer 'lsp-symbol-highlights)
                              (make-placed (tuatara.buffer:buffer-version buffer)
                                           (symbol-highlight-items doc server result)))))
                    :seconds *lsp-wait*))))

(defun symbol-highlights-here-p (buffer position)
  "True when POSITION of BUFFER is within one of the uses of a name shown.
Only the use found there is moved with the text typed since (PLACED-ITEM).
Complexity: O(log uses)."
  (let ((placed (tuatara.buffer:buffer-local buffer 'lsp-symbol-highlights)))
    (and placed
         (let ((i (placed-first placed buffer (lambda (h) (>= (second h) position)))))
           (and (< i (length (placed-items placed)))
                (<= (first (placed-item placed i buffer)) position))))))

(defun symbol-highlights (editor window rows)
  "The uses of the name the cursor rests on in ROWS of WINDOW. Complexity:
O(log uses + those shown)."
  (declare (ignore editor))
  (let* ((buffer (tuatara.display:window-buffer window))
         (placed (tuatara.buffer:buffer-local buffer 'lsp-symbol-highlights)))
    (when (and placed (plusp (length rows)))
      (placed-between placed buffer (tuatara.display:row-start (aref rows 0))
                      (tuatara.display:row-end (aref rows (1- (length rows))))))))

(defvar *lsp-rest* nil
  "Where the cursor last stopped in a buffer open in a language server, as
\(BUFFER POSITION WHEN DONE), WHEN in internal time, DONE true once what is
known there was shown.")

(defun lsp-note-rest (editor)
  "After a command: note where the cursor stopped, so that what is known
there is shown once it rests (LSP-REST-TICK); the box under the cursor closed
when the cursor is no longer where it was shown."
  (let* ((buffer (current-buffer))
         (position (tuatara.buffer:buffer-point buffer))
         (note (editor-note editor)))
    (when (and note (not (and (eq (first note) buffer) (eql (second note) position))))
      (close-note editor))
    ;; the uses of the name shown while the cursor is on one of them
    (unless (symbol-highlights-here-p buffer position)
      (setf (tuatara.buffer:buffer-local buffer 'lsp-symbol-highlights) nil))
    (unless (and *lsp-rest* (eq (first *lsp-rest*) buffer) (eql (second *lsp-rest*) position))
      (setf *lsp-rest* (and (buffer-docs buffer) (list buffer position (get-internal-real-time) nil))))))

(defun lsp-rest-tick (editor)
  "Once the cursor has rested *LSP-IDLE-DELAY* seconds where LSP-NOTE-REST
saw it stop: show what a server found there (DIAGNOSTIC-SAY), say in the
echo area the parameters of the call, or what the thing is (LSP-ECHO-AT), and
show the other uses of the name there (LSP-ASK-SYMBOL-HIGHLIGHTS)."
  (when (and *lsp-rest* (not (fourth *lsp-rest*)))
    (destructuring-bind (buffer position when done) *lsp-rest*
      (declare (ignore done))
      (let ((left (- *lsp-idle-delay* (tuatara.runtime:seconds-since when))))
        (cond ((plusp left) left)
              ((or (not (eq buffer (current-buffer))) (not (eql position (point))) (editor-minibuffer-active editor))
               (setf *lsp-rest* nil))
              (t (setf (fourth *lsp-rest*) t)
                 (lsp-in-step buffer)
                 (unless (and (diagnostic-say editor) (eq *lsp-diagnostics-display* :echo))
                   (lsp-echo-at buffer position))
                 (unless (symbol-highlights-here-p buffer position)
                   (lsp-ask-symbol-highlights buffer position))
                 nil))))))

;;; Changes a server makes: renames, fixes, layout

(defun text-edits (edits range-bytes)
  "EDITS, a server's TextEdits, as a vector of TUATARA.TEXT:EDIT in order of
place, RANGE-BYTES a function of an edit's range giving where it starts and
ends (two values, NIL for no range); NIL when any of them says not where it
goes, or two overlap."
  (let ((made '()))
    (loop for e across (tuatara.text:json-items edits)
          do (multiple-value-bind (start end) (funcall range-bytes (tuatara.text:json-get e "range"))
               (unless start (return-from text-edits nil))
               (let ((text (or (tuatara.text:json-text e "newText") "")))
                 (push (tuatara.text:make-edit start end (and (plusp (length text)) (tuatara.text:string-octets text)))
                       made))))
    ;; edits at one place go in in the order the server gave them
    (let ((sorted (stable-sort (nreverse made) #'< :key #'tuatara.text:edit-start)))
      (and (loop for (a b) on sorted while b always (<= (tuatara.text:edit-end a) (tuatara.text:edit-start b)))
           (coerce sorted 'vector)))))

(defparameter *edits-of-no-place* "changes that say not where they go"
  "What is said of a server's TextEdits TEXT-EDITS cannot place.")

(defun doc-text-edits (doc server edits)
  "EDITS, SERVER's TextEdits for DOC, as TEXT-EDITS gives them, of DOC's
buffer: each where the text as it was sent has it, moved with the text typed
since; in a note's source blocks written as the blocks have their lines
\(CODE-TEXT-EDITS). NIL, and words saying why, when they cannot be made."
  (if (lsp-doc-shadow doc)
      (code-text-edits doc server edits)
      (or (text-edits edits (lambda (range) (doc-range-bytes doc server range)))
          (values nil *edits-of-no-place*))))

(defun put-in-edits (buffer edits)
  "Make EDITS, a vector of TUATARA.TEXT:EDIT, in BUFFER as one change undo
takes back whole; how many. They are made wherever they go, though BUFFER is
narrowed to another part, as a server's changes reach the whole file."
  (when (plusp (length edits))
    (tuatara.buffer:with-narrowing-lifted (buffer)
      (tuatara.buffer:buffer-edit buffer edits)))
  (length edits))

(defun workspace-edit-changes (edit)
  "The changes of EDIT, a server's WorkspaceEdit, a file at a time: each (URI
EDITS VERSION) with the file's uniform resource identifier (URI) first, and
the number of the text they were worked out for, or NIL when they name none;
and as a second value how many files it would make, rename or delete. Of
the two ways a server may give them, the documentChanges win when there are
any, as they do for a client that announces them. What it gives for one text
in several parts is one, as every part is of that text before any is made."
  (let ((changes '()) (others 0)
        (by-document (tuatara.text:json-items edit "documentChanges")))
    (let ((by-uri (and (zerop (length by-document)) (tuatara.text:json-get edit "changes"))))
      (when (hash-table-p by-uri)
        (maphash (lambda (uri edits) (push (list uri edits nil) changes)) by-uri)))
    (loop for change across by-document
          do (if (tuatara.text:json-get change "kind")
                 (incf others)
                 (let* ((uri (tuatara.text:json-text change "textDocument" "uri"))
                        (version (tuatara.text:json-integer change "textDocument" "version"))
                        (edits (tuatara.text:json-items change "edits"))
                        (same (find-if (lambda (other) (and (equal (first other) uri) (eql (third other) version)))
                                       changes)))
                   (if same
                       (setf (second same) (concatenate 'vector (second same) edits))
                       (push (list uri edits version) changes)))))
    (values (nreverse changes) others)))

(defun lsp-apply-file-edits (server uri edits &optional version)
  "Make EDITS, SERVER's TextEdits of what the address uniform resource
identifier (URI) names, in its buffer as one change, the file opened when
no buffer has it: true when it changed, NIL when there was nothing to
change; else words saying why not, among them a buffer with changes not
saved that is not open in SERVER, whose edits are of the file as saved.
VERSION, when given, is the number of the text sent that EDITS were worked
out for: their places are read in that text (DOC-AS-SENT), and nothing is
changed once it is no longer kept."
  (let ((path (uri-path uri)))
    (cond ((null path) (format nil "~a is no file here" uri))
          ((let ((why (untrusted-reason path)))
             (and why (format nil "~a is untrusted: ~a" (abbreviated-path path) why))))
          (t (multiple-value-bind (buffer doc) (uri-buffer uri :visit t)
               ;; a document of another server's is not the text this one has: it read the file
               (when (and doc (not (member server (lsp-doc-servers doc))))
                 (setf doc nil))
               (let ((then (and doc (doc-as-sent doc version))))
                 (when (and doc (null then))
                   (return-from lsp-apply-file-edits
                     (format nil "~a has changed since its server worked out its changes"
                             (tuatara.buffer:buffer-name buffer))))
                 (setf doc then))
               (cond ((null buffer) (format nil "~a is not there (no file is made)" (abbreviated-path path)))
                     ((and (null doc) (tuatara.buffer:buffer-modified-p buffer))
                      (format nil "~a has changes its server has not seen" (tuatara.buffer:buffer-name buffer)))
                     ((or (buffer-read-only-p buffer) (tuatara.io:safe-visit-p buffer))
                      (format nil
                              "~a is ~:[read only~;opened safely~]"
                              (tuatara.buffer:buffer-name buffer)
                              (tuatara.io:safe-visit-p buffer)))
                     (t (multiple-value-bind (made why)
                            (if doc
                                (doc-text-edits doc server edits)
                                (let ((rope (tuatara.buffer:buffer-text buffer)))
                                  (text-edits edits (lambda (range) (lsp-range-bytes server rope range)))))
                          (cond ((null made) (format nil "~a: ~a" (tuatara.buffer:buffer-name buffer)
                                                     (or why *edits-of-no-place*)))
                                ((zerop (length made)) nil)
                                (t (put-in-edits buffer made) t))))))))))

(defun workspace-edit-question (server paths asked)
  "The question whether to make SERVER's change of the files at PATHS: one it
ASKED for of itself, or one that reaches outside its project. Two values:
the prompt, and the details beside it naming the files, those outside the
project first."
  (let* ((root (lsp-server-root server))
         (paths (remove-duplicates paths :test #'equal :from-end t))
         (outside (remove-if (lambda (p) (lsp-server-holds-p server p)) paths))
         (inside (remove-if (lambda (p) (member p outside :test #'equal)) paths)))
    (flet ((shown (path) (values (escape-controls (abbreviated-path path)))))
      (values (format nil "Change ~d file~:p for ~a?" (length paths) (lsp-server-name server))
              (format nil "It ~:[would change them~;asks to change them of itself~]~@[, ~d outside its project~].~%~
                           ~{~{~a ~a:~%~{  ~a~^~%~}~}~^~%~}"
                      asked (and outside (length outside))
                      (loop for (where files) in (list (list "Outside" outside) (list "In" inside))
                            when files collect (list where (shown root) (mapcar #'shown files))))))))

(defun lsp-texts-sent (server)
  "The number of the text last sent of each document SERVER has, each (URI .
VERSION): what a change SERVER sends now is of where it names no version."
  (mapcar (lambda (doc) (cons (lsp-doc-uri doc) (lsp-doc-version doc))) (lsp-server-documents server)))

(defun lsp-apply-workspace-edit (server edit &key asked texts)
  "Make EDIT, a server's WorkspaceEdit, in the buffers of its files, those not
open opened first: each file's changes one change undo takes back whole,
nothing saved. Asked first when it would change a file outside the server's
project, or always when the server ASKED for it of itself. Never made: files
to make, rename or delete, files not there, in *untrusted-directories*, read only
or opened safely, and changes that say not where they go. TEXTS, what
LSP-TEXTS-SENT gave as EDIT came, says which text the changes that name none
are of, for one made only once something was chosen or asked. Returns how many
files changed, NIL when it was not made, and as a second value words saying
what was left alone, or NIL."
  (multiple-value-bind (changes others) (workspace-edit-changes edit)
    (let ((paths (remove nil (mapcar (lambda (change) (uri-path (car change))) changes))))
      (when (or (null paths)
                (not (or asked (notevery (lambda (p) (lsp-server-holds-p server p)) paths)))
                (multiple-value-bind (prompt details) (workspace-edit-question server paths asked)
                  (y-or-n-p* prompt :fresh asked :details details)))
        (let ((done 0) (left '()))
          (loop for (uri edits version) in changes
                do (let ((outcome (lsp-apply-file-edits server uri edits
                                                          (or version (cdr (assoc uri texts :test #'equal))))))
                     (cond ((stringp outcome) (push outcome left))
                           (outcome (incf done)))))
          (when (plusp others)
            (push (format nil "~d file~:p to make, rename or delete" others) left))
          (values done (and left (format nil "left alone: ~{~a~^; ~}" (nreverse left)))))))))

(define-lsp-request "workspace/applyEdit" (server params)
  ;; asked as the next command, where the command that makes the change was chosen; the server answered once that is
  ;; done
  (let ((answer *lsp-answer*)
        (acting (lsp-acting-p server))
        (texts (lsp-texts-sent server)))
    (flet ((change ()
             ;; C-g is no: the server waits for its answer all the same
             (multiple-value-bind (files left)
                 (undone-said ()
                   (lsp-apply-workspace-edit server (tuatara.text:json-get params "edit")
                                             :asked (not acting) :texts texts))
               (cond ((null files) (message "~a's change not made" (lsp-server-name server)))
                     ((or (plusp files) left)
                      (message "~a changed ~d file~:p~@[ (~a)~]~@[; ~a~]"
                               (lsp-server-name server) files (tuatara.text:json-text params "label") left)))
               (funcall answer (if (and files (null left))
                                   (tuatara.text:json-object "applied" t)
                                   (tuatara.text:json-object "applied" :false
                                                             "failureReason" (or left "not made")))))))
      (funcall (or acting #'funcall) (lambda () (defer-action #'change))))
    :later))

(define-command lsp-rename (:cursors :once)
  "Rename the thing at point everywhere the language server knows it is used,
the new name asked for: each file's changes one change undo takes back,
nothing saved (\\[save-some-buffers] saves them). Asked first when it would
change files outside the project."
  (let* ((buffer (current-buffer))
         (old (lsp-word-at buffer (point))))
    (with-lsp-server (doc server) (buffer "renameProvider" "rename-symbol" :position (point)
                                          :none "No language server here renames things")
      (let ((new (string-trim " " (read-string (format nil "Rename ~@[~a ~]to: " old)
                                               :initial (or old "") :select-initial t))))
        (if (or (zerop (length new)) (equal new old))
            (message "No new name given")
            (progn
              (lsp-in-step buffer)
              (lsp-ask-doc server doc "textDocument/rename"
                           (let ((params (doc-params doc server (point)))) (setf (gethash "newName" params) new) params)
                           (format nil "rename ~:[this~;~:*~a~]" old)
                           (lambda (result)
                             (if (not (hash-table-p result))
                                 (message "Nothing to rename here")
                                 ;; it may ask first, as a command of its own
                                 (let ((texts (lsp-texts-sent server)))
                                   (defer-action
                                       (lambda ()
                                         (multiple-value-bind (files left)
                                             (undone-said ()
                                               (lsp-apply-workspace-edit server result :texts texts))
                                           (if files
                                               (message "Renamed in ~d file~:p; not saved~@[; ~a~]" files left)
                                               (message "Not renamed")))))))))))))))

(defun code-action-params (doc server start end diagnostics &optional only)
  "What a server is asked for the changes it offers for DOC from START to END
of its buffer: DIAGNOSTICS, what servers found there, those of SERVER alone
sent back to it as it sent them, their ranges as they are now; and ONLY, a
vector of the kinds wanted, or NIL for all."
  (tuatara.text:json-object
   "textDocument" (doc-identifier doc)
   "range" (doc-range doc server start end)
   "context" (tuatara.text:json-object
              ;; whole, as a server finds the fixes by what it put in them (code, data)
              "diagnostics" (map 'vector (lambda (d)
                                           (let ((sent (alexandria:copy-hash-table (diagnostic-json d))))
                                             (setf (gethash "range" sent)
                                                   (doc-range doc server (diagnostic-start d) (diagnostic-end d)))
                                             sent))
                                 (remove-if-not (lambda (of) (eq of server)) diagnostics :key #'diagnostic-server))
              "only" (or only :omit))))

(define-command lsp-code-actions (:cursors :once)
  "Offer the language server's fixes and changes for the selection, or for
point: those for what it found wrong there first; the one chosen is made."
  (let ((buffer (current-buffer)))
    (with-lsp-server (doc server) (buffer "codeActionProvider" "code-action" :position (point)
                                          :none "No language server here offers changes")
      (multiple-value-bind (start end) (region-or-point buffer)
        (lsp-ask-doc server doc "textDocument/codeAction"
                     (code-action-params doc server start end (diagnostics-in buffer start end))
                     "offer changes"
                     (lambda (result)
                       (let ((actions (remove-if-not (lambda (a) (tuatara.text:json-text a "title"))
                                                     (coerce (tuatara.text:json-items result) 'list)))
                             (texts (lsp-texts-sent server)))
                         (if (null actions)
                             (message "~a offers nothing here" (lsp-server-name server))
                             ;; chosen as a command of its own, which asks
                             (defer-action
                                 (lambda ()
                                   (let ((action (completing-read-value
                                                  "Change: "
                                                  (mapcar (lambda (a) (make-candidate (tuatara.text:json-text a "title")
                                                                                      :value a))
                                                          actions)
                                                  :require-match t :keep-order t)))
                                     (when (hash-table-p action)
                                       (lsp-do-action server action :texts texts)))))))))))))

(defun title-in-a-sentence (title)
  "TITLE, a server's name for an action (Import `HashMap`), as it reads
inside a sentence: its first letter small, unless the second is a capital
too (an abbreviation, as in CSS)."
  (if (and (plusp (length title)) (upper-case-p (char title 0))
           (not (and (> (length title) 1) (upper-case-p (char title 1)))))
      (concatenate 'string (string (char-downcase (char title 0))) (subseq title 1))
      title))

(defparameter *lsp-command-seconds* 300
  "How long a command of a language server chosen to be run (a code action's,
a code lens's, which may run tests) is waited for before it is given up, its
changes after that asked about as those it makes of itself.")

(defun lsp-do-action (server action &key texts)
  "Make ACTION, one of SERVER's CodeActions (its edit, then its command) or a
Command alone, and say its title: a command the editor runs itself
\(*LSP-CLIENT-COMMANDS*) run here, any other by the server. Its edit is asked
about first as LSP-APPLY-WORKSPACE-EDIT asks, TEXTS as it takes them; not made
\(declined, or every file of it left alone), its command is not run and it is
said so."
  (let ((edit (tuatara.text:json-get action "edit"))
        (command (let ((c (tuatara.text:json-get action "command")))
                   (cond ((hash-table-p c) c) ((stringp c) action))))
        (left nil))
    (when edit
      (multiple-value-bind (files why)
          (undone-said () (lsp-apply-workspace-edit server edit :texts texts))
        (setf left why)
        ;; an edit of nothing, as some servers send with their command, is made
        (when (or (null files) (and (zerop files) why))
          (message "~a: not made~@[ (~a)~]" (tuatara.text:json-text action "title") left)
          (return-from lsp-do-action nil))))
    (let ((own (and command (gethash (tuatara.text:json-text command "command") *lsp-client-commands*))))
      (cond (own (funcall own server (tuatara.text:json-items command "arguments")))
            (command
             (let ((id nil))
               (setf id (lsp-request server "workspace/executeCommand"
                                     (tuatara.text:json-object
                                      "command" (tuatara.text:json-text command "command")
                                      "arguments" (tuatara.text:json-items command "arguments"))
                                     (lambda (result error)
                                       (declare (ignore result))
                                       (setf (lsp-server-acting server)
                                             (remove id (lsp-server-acting server) :key #'car))
                                       (when error
                                         (message "~a could not ~a: ~a" (lsp-server-name server)
                                                  (title-in-a-sentence (or (tuatara.text:json-text action "title")
                                                                           "do it"))
                                                  (lsp-error-words error :seconds *lsp-command-seconds*
                                                                         :setting nil))))
                                     :seconds *lsp-command-seconds*))
               ;; what the server changes meanwhile (workspace/applyEdit) is what was chosen
               (when (gethash id (lsp-server-waiting server))
                 (push (cons id (carrying-work #'funcall)) (lsp-server-acting server)))))))
    (message "~a~@[; ~a~]" (tuatara.text:json-text action "title") left)))

(define-lsp-client-command "rust-analyzer.showReferences" (server arguments)
  ;; the file, the place, and the places to show (a lens's implementations, references)
  (let ((locations (if (> (length arguments) 2) (tuatara.text:json-items arguments 2) #())))
    (location-definitions server locations
                          (lambda (found) (show-server-places found "places" nil :nothing "Nowhere to show")))))

(define-command lsp-organise-imports (:cursors :once)
  "Have the language server put the file's imports in order, as its own
action for that does it (unused ones taken out, where it does that), once it
answers, when the file is still as it was asked of."
  (let ((buffer (current-buffer)))
    (with-lsp-server (doc server) (buffer "codeActionProvider" "code-action"
                                          :none "No language server here puts imports in order")
      (lsp-ask-doc server doc "textDocument/codeAction"
                   (code-action-params doc server 0 (tuatara.buffer:buffer-size buffer) '() #("source.organizeImports"))
                   "put imports in order"
                   (lambda (result)
                     (let ((action (find-if (lambda (a)
                                              (let ((kind (tuatara.text:json-text a "kind")))
                                                (and kind (uiop:string-prefix-p "source.organizeImports" kind))))
                                            (tuatara.text:json-items result))))
                       (if action
                           ;; made as a command of its own, which may ask first
                           (let ((texts (lsp-texts-sent server)))
                             (defer-action (lambda () (lsp-do-action server action :texts texts))))
                           (message "~a has nothing to put in order here" (lsp-server-name server)))))))))

(defun lsp-formatting-options (buffer)
  "How BUFFER is indented, as a server's formatting is told."
  (tuatara.text:json-object "tabSize" (buffer-tab-width buffer)
                            "insertSpaces" (if (buffer-indent-tabs-p buffer) :false t)))

(defun take-in-server-format (buffer doc server version result error &key whole then)
  "Put in what SERVER answered, RESULT or ERROR, when asked to lay out DOC's
text in BUFFER at VERSION, or say why not; WHOLE and THEN as FINISH-FORMATTING
takes them."
  (multiple-value-bind (made refused)
      (and (null error)
           (handling-errors-reported ("reading what ~a laid out" (lsp-server-name server))
               (doc-text-edits doc server result)
             (error (e) (values nil (failure-words e :said t)))))
    (finish-formatting buffer (lsp-server-name server) version
                       (cond (error (lsp-error-words error :seconds *format-seconds* :setting '*format-seconds*))
                             ((null made) refused))
                       (lambda () (put-in-edits buffer made))
                       :whole whole :then then)))

(defun lsp-format (buffer &key start end then)
  "Have BUFFER's server lay out its text, or that from START to END, and make
its changes once it answers, when the buffer is as it was asked of; THEN, a
function of the buffer and whether its text was laid out, called once it is
over, and then the saves that waited for it are made. What came of it is said
\(FINISH-FORMATTING), the places changed, that it was laid out already, or why
nothing changed: the server's own words when it failed, no answer within
*FORMAT-SECONDS*, its changes not saying where they go, or the buffer changed
meanwhile. NIL when no server lays it out."
  (let ((range (and start end)))
    (with-lsp-server (doc server) (buffer (if range "documentRangeFormattingProvider" "documentFormattingProvider")
                                          "format")
      (let ((version (tuatara.buffer:buffer-version buffer)) (awaited t) (asked nil))
        (labels ((note-asked (by)
                   (setf (tuatara.buffer:buffer-local buffer 'formats-asked)
                         (+ by (tuatara.buffer:buffer-local buffer 'formats-asked 0))))
                 (over () (when (shiftf awaited nil) (note-asked -1))))
          (note-asked 1)
          (unwind-protect
               (progn
                 (lsp-request server (if range "textDocument/rangeFormatting" "textDocument/formatting")
                              (tuatara.text:json-object "textDocument" (doc-identifier doc)
                                                        "options" (lsp-formatting-options buffer)
                                                        "range" (if range (doc-range doc server start end) :omit))
                              (lambda (result error)
                                (over)
                                (when (live-buffer-p buffer)
                                  (take-in-server-format buffer doc server version result error
                                                         :whole (not range) :then then)))
                              :seconds *format-seconds*)
                 (setf asked t))
            ;; no answer comes to a question that could not be asked
            (unless asked (over)))
          server)))))

(defun servers-not-formatting-words (buffer &optional part)
  "Why no language server lays out BUFFER's code, or with PART the part of
it shown, in words: there is none for it; its servers see only a note's
source blocks; else of each of its servers, that it is still starting,
leaves formatting to the language's other servers, does not format code,
or formats whole files only."
  (let ((servers (buffer-servers buffer)))
    (cond ((null servers) "no language server formats it")
          ((every #'lsp-doc-shadow (buffer-docs buffer)) "its language servers see only its source blocks")
          (t (format nil "~{~a~^, ~}"
                     (mapcar (lambda (s)
                               (format nil "~a ~a" (lsp-server-name s)
                                       (cond ((eq (lsp-server-status s) :starting) "is still starting")
                                             ((not (lsp-feature-allowed-p s "format"))
                                              "leaves formatting to other servers")
                                             ((and part (server-offers-p s "documentFormattingProvider" "format"))
                                              "formats whole files only")
                                             (t "does not format code"))))
                             servers))))))

(define-command format-region ()
  "Lay out the code selected as the language server does; with no server that
lays out a part, each line selected indented as the mode indents it."
  (let ((buffer (current-buffer)))
    (multiple-value-bind (start end) (selected-region-or-say buffer 'format-region :change t)
      (when start
        (unless (lsp-format buffer :start start :end end)
          (indent-region))))))

(defparameter *code-context-keys*
  '(("C-c d" xref-find-definitions "definition") ("C-c D" xref-go-back "back")
    ("C-c r" lsp-find-references "references")
    ("C-c R" lsp-rename "rename") ("C-c a" lsp-code-actions "fixes") ("C-c h" lsp-describe-thing-at-point "describe")
    ("C-c f" format-buffer "format buffer") ("C-c F" format-region "format selection")
    ("C-c n" lsp-next-diagnostic "next problem") ("C-c p" lsp-previous-diagnostic "previous problem")
    ("C-c l" lsp-diagnostics "problems")
    ("C-c i" lsp-inlay-hints-mode "inlay hints")
    ("C-c S" lsp-semantic-tokens-mode "server colours")
    ("C-c I" lsp-find-implementations "implementations") ("C-c T" lsp-find-type-definition "type")
    ("C-c o" lsp-organise-imports "organise imports") ("C-c z" lsp-fold "fold") ("C-c Z" lsp-fold-all "fold all")
    ("C-c k" lsp-code-lens "run lens") ("C-c K" lsp-code-lenses-mode "code lenses")
    ("C-c c" lsp-incoming-calls "callers")
    ("C-c C" lsp-outgoing-calls "calls made")
    ("C-c g" lsp-find-symbol "project symbol")
    ("C-c L" lsp "start server"))
  "The keys of code under \\`C-c', in every programming language's buffers:
each its keys, its command and what the key hints call it.")

(defun code-context-keys (editor prefix)
  "For \\`C-c' in code open in a language server: what the cursor is on, as
*KEY-HINT-FOCUS-FUNCTIONS* has it, the keys that act on it first, something
a server found wrong, or a name."
  (declare (ignore editor))
  (let ((buffer (current-buffer)))
    (when (and (equalp prefix (tuatara.frontend:parse-key-sequence "C-c"))
               (typep (buffer-major-mode buffer) 'prog-mode)
               (buffer-docs buffer))
      (let ((position (tuatara.buffer:buffer-point buffer)))
        (cond ((diagnostics-at buffer position) '("problem at point" "a" "n" "p" "l"))
              ((lsp-word-at buffer position) '("name at point" "d" "r" "R" "h" "I" "T" "c" "C")))))))

(defun install-lsp-features (editor)
  "Show what servers know of where the cursor rests: what they found wrong,
the parameters of the call, what the thing is; ask for the inlay hints of the
lines shown as they are drawn; bind code's keys under \\`C-c'."
  (pushnew 'lsp-note-rest (editor-post-command-functions editor))
  (pushnew 'lsp-rest-tick *tick-functions*)
  (add-highlight-function 'symbol-highlights :marks)
  (pushnew 'note-hint-view *view-change-functions*)
  (pushnew 'code-context-keys *key-hint-focus-functions*)
  (pushnew 'lsp-completion-inserted *popup-insert-functions*)
  (let ((keymap (mode-keymap 'prog-mode)))
    (loop for (keys command label) in *code-context-keys*
          do (define-key keymap keys command)
          (set-key-label keymap keys label))))
