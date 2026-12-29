;;;; lisp/lsp/diagnostics.lisp --- What language servers find wrong: underlined, marked beside the line, listed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A server says what it finds wrong in a file as it changes: errors,
;;;; warnings, information and hints, each a range of the text and words. They
;;;; are underlined in the text (:diagnostic-error and the rest), marked beside
;;;; their lines (E, W, i, ·), counted in the mode line, shown in a box under
;;;; the cursor as it rests on one (*LSP-DIAGNOSTICS-DISPLAY*), and listed by
;;;; M-x lsp-diagnostics across the bottom, with what servers find in files not
;;;; open; M-x lsp-next-diagnostic and
;;;; M-x lsp-previous-diagnostic go from one to the next, and so do M-g n and
;;;; M-g p once they have (the list of places in force). Each moves with the
;;;; text typed before the server has looked again.

(in-package #:tuatara.lsp)

(define-setting *lsp-diagnostics-display* :box
  "How what a language server found where the cursor rests is said.
- :box: in a box under the cursor, as standard.
- :echo: in the echo area.
- nil: not at all; the list of \\[lsp-diagnostics] still has it."
  :values (member :box :echo nil))

(define-setting *lsp-diagnostics-style* :wave
  "How the text a language server finds something wrong in is marked. The
colours stay the theme's (:diagnostic-error and the rest, set-face changing
them).
- :wave: errors and warnings underlined wavy, information and hints dotted,
  as standard.
- :dotted: all dotted.
- :line: all with a straight line.
- :background: the text on a ground of its kind's colour (the theme's
  error, warning and information grounds), not underlined."
  :values (member :wave :dotted :line :background))

(defvar *diagnostics-style-shown* :wave
  "The *LSP-DIAGNOSTICS-STYLE* the diagnostic faces are underlined in now.")

(defun show-diagnostics-style ()
  "Underline the diagnostic faces as *LSP-DIAGNOSTICS-STYLE* says, when it
changed since they were: all in its kind of line, or with :wave as standard."
  (let ((style *lsp-diagnostics-style*))
    (unless (or (eq style *diagnostics-style-shown*) (not (member style '(:wave :dotted :line :background))))
      (unless (eq style :background)
        (loop for face in '(:diagnostic-error :diagnostic-warning :diagnostic-info :diagnostic-hint)
              for standard in '(:wave :wave :dotted :dotted)
              do (tuatara.display:set-user-face face :underline (case style (:wave standard) (:dotted :dotted) (t t)))))
      (setf *diagnostics-style-shown* style))))

(define-record (diagnostic (:type list) (:constructor make-diagnostic
                                             (start end severity message source &optional server json))
                           (:copier nil))
  "What a language server found wrong: from byte START to END of its buffer;
SEVERITY 1 an error, 2 a warning, 3 information, 4 a hint; MESSAGE, its
words; SOURCE, what found it (the server, or a checker of its own). JSON is
the Diagnostic as SERVER sent it, which knows it by more than is shown."
  (start nil :documentation "The byte of the buffer where DIAGNOSTIC starts.")
  (end nil :documentation "The byte of the buffer where DIAGNOSTIC ends.")
  (severity nil :documentation "How serious DIAGNOSTIC is: 1 an error, 2 a warning, 3 information, 4 a hint.")
  (message nil :documentation "The words of DIAGNOSTIC.")
  (source nil :documentation "What found DIAGNOSTIC, the server or a checker of its own.")
  (server nil :documentation "The language server that sent DIAGNOSTIC.")
  (json nil :documentation "DIAGNOSTIC as its server sent it, a JSON object, sent back when its fixes are asked for."))

(defvar *lsp-most-diagnostics* 5000
  "The most of what one language server found wrong in one document that is
kept, and the most the list of \\[lsp-diagnostics] shows, the worst of it: a
generated file can have tens of thousands.")

(defun diagnostic-table (buffer)
  "What BUFFER's language servers found wrong in it, as five values. The first
is a PLACED of them all, its items a vector in order of place. The second is
a vector of how far they reach. The third and fourth count the errors and the
warnings among them. The fifth is the version of the text the reaches are
offsets in (a TUATARA.TEXT:VERSION), which stays as it was when the PLACED's
items are moved on.

The reaches are for finding quickly what touches a place (DIAGNOSTICS-NEAR).
They are laid out as a balanced tree over the items, the middle item of each
stretch its root. Each is the furthest any item in its stretch reaches, an
item reaching its end, or the octet after its start when that is further.

The table is made again only when what was found changes. The places are moved
with the text typed as they are looked at. Complexity: O(found log found) when
what was found changed, else O(1)."
  (let ((found (tuatara.buffer:buffer-local buffer 'lsp-diagnostics))
        (kept (tuatara.buffer:buffer-local buffer 'lsp-diagnostics-sorted)))
    (unless (and kept (eq (first kept) found))
      (let* ((all (loop for (nil . placed) in found
                        append (map 'list #'copy-list (placed-items-now placed buffer))))
             (vector (coerce (stable-sort all #'< :key #'diagnostic-start) 'simple-vector))
             (reach (make-array (length vector) :element-type 'fixnum)))
        (labels ((fill-reach (low high)
                   ;; the furthest reach of the stretch LOW below HIGH, kept at its middle
                   (if (>= low high)
                       -1
                       (let* ((middle (floor (+ low high) 2))
                              (d (svref vector middle)))
                         (setf (aref reach middle)
                               (max (diagnostic-end d) (1+ (diagnostic-start d))
                                    (fill-reach low middle) (fill-reach (1+ middle) high)))))))
          (fill-reach 0 (length vector)))
        (setf kept (list found (make-placed (tuatara.buffer:buffer-version buffer) vector) reach
                         (count 1 vector :key #'diagnostic-severity) (count 2 vector :key #'diagnostic-severity)
                         (tuatara.buffer:buffer-version buffer))
              (tuatara.buffer:buffer-local buffer 'lsp-diagnostics-sorted) kept)))
    (values-list (rest kept))))

(defun buffer-diagnostics (buffer)
  "What BUFFER's language servers found wrong in it, in order of place, where
the text as it is now has them, as a list."
  (coerce (placed-items-now (diagnostic-table buffer) buffer) 'list))

(defun diagnostics-near (buffer from to)
  "Those of what BUFFER's servers found that start at or before TO and reach
FROM (the octet after their start counted as reached), in order of place: all
that touch FROM to TO among them, however long some are.
Complexity: O((1 + those touching) log found)."
  (multiple-value-bind (placed reach errors warnings then) (diagnostic-table buffer)
    (declare (type (simple-array fixnum (*)) reach) (ignore errors warnings))
    (let ((now (tuatara.buffer:buffer-version buffer))
          (touching '()))
      (labels ((reach (i)
                 ;; the reach moved with the text typed since, which keeps their order
                 (if (eq then now) (aref reach i) (tuatara.text:map-forward (aref reach i) then now :before)))
               (walk (low high)
                 ;; a stretch reaching no further than before FROM holds none of them
                 (when (< low high)
                   (let ((middle (floor (+ low high) 2)))
                     (when (>= (reach middle) from)
                       (walk low middle)
                       (let ((d (placed-item placed middle buffer)))
                         ;; those after it start no sooner
                         (when (<= (diagnostic-start d) to)
                           (when (>= (max (diagnostic-end d) (1+ (diagnostic-start d))) from)
                             (push d touching))
                           (walk (1+ middle) high))))))))
        (walk 0 (length reach))
        (nreverse touching)))))

(defparameter *diagnostic-severities*
  '((1 "error" "E" :error :diagnostic-error :diagnostic-error-ground)
    (2 "warning" "W" :warning :diagnostic-warning :diagnostic-warning-ground)
    (3 "information" "i" :info :diagnostic-info :diagnostic-info-ground)
    (4 "hint" "·" :hint :diagnostic-hint :diagnostic-hint-ground))
  "How each severity of what a language server finds is shown, the worst
first: its number, its word, its mark beside the line, the face of that mark
\(and of its line in the list, and of its kind in the box under the cursor),
and the faces of the text it is found in, underlined or on a ground.")

(defun severity-entry (severity)
  "The entry of SEVERITY in *DIAGNOSTIC-SEVERITIES*: a hint's for any severity not there."
  (or (assoc severity *diagnostic-severities*) (car (last *diagnostic-severities*))))

(defun diagnostic-severity-words (severity)
  "SEVERITY, a diagnostic's, as a word."
  (second (severity-entry severity)))

(defun json-diagnostic (server item start end)
  "ITEM, a Diagnostic SERVER sent, as a DIAGNOSTIC from START to END: an error
when it says no severity known, what found it the server when it says not,
on one line (TUATARA.TEXT:ONE-LINE)."
  (make-diagnostic start end (first (severity-entry (or (tuatara.text:json-integer item "severity") 1)))
                   (string-trim '(#\Space #\Newline) (or (tuatara.text:json-text item "message") ""))
                   (tuatara.text:one-line (or (tuatara.text:json-text item "source") (lsp-server-name server)))
                   server item))

(defvar *lsp-file-diagnostics* (make-hash-table :test 'equal)
  "What language servers found wrong in files not open, by the file's native
name: each a list of (SERVER . DIAGNOSTICS), DIAGNOSTICS as the server sent
them.")

(defvar *lsp-most-file-diagnostics* 20000
  "The most of what language servers found wrong in files not open that is
kept, all files together: past it, a file has the worst of what was found
in it kept as room allows.")

(defvar *diagnostics-changes* 0
  "How many times what the language servers found has changed: the list of
\\[lsp-diagnostics] is made again when it is not the count it was made at,
at most once a second (DIAGNOSTICS-LIST-KEY).")

(defvar *diagnostics-listed* (cons 0 0)
  "The count of changes (*DIAGNOSTICS-CHANGES*) the list of diagnostics was
last made for, and when, in internal time units.")

(defun file-in-project-p (server path)
  "True when the file at PATH is in SERVER's project, its links followed. The
answer is kept with the server: a server tells of the same files again and
again, and each look at the disk is one the editor's thread waits on."
  (let ((known (lsp-server-files-within server)))
    (when (> (hash-table-count known) 4096) (clrhash known))
    (eq :in (or (gethash path known)
                (setf (gethash path known)
                      (if (tuatara.io:really-within-p path (lsp-server-root server)) :in :out))))))

(defun keep-file-diagnostics (server uri items)
  "Keep ITEMS, what SERVER found wrong in the file uniform resource identifier
(URI) names, not open, when the file is in its project, the worst
*LSP-MOST-DIAGNOSTICS* of them (WORST-DIAGNOSTICS), fewer when those kept of
all files would be more than *LSP-MOST-FILE-DIAGNOSTICS*; the list of them
shown again. Complexity: O(items + files with something found)."
  (let ((path (uri-path uri)))
    (when (and path (file-in-project-p server path))
      (let* ((others (remove server (gethash path *lsp-file-diagnostics*) :key #'car))
             (kept (loop for file being the hash-keys of *lsp-file-diagnostics* using (hash-value found)
                         sum (loop for (by . file-items) in found
                                   unless (and (eq by server) (equal file path)) sum (length file-items))))
             (items (worst-diagnostics items (max 0 (min *lsp-most-diagnostics*
                                                         (- *lsp-most-file-diagnostics* kept))))))
        (if (plusp (length items))
            (setf (gethash path *lsp-file-diagnostics*) (acons server items others))
            (if others (setf (gethash path *lsp-file-diagnostics*) others) (remhash path *lsp-file-diagnostics*))))
      (incf *diagnostics-changes*))))

(defun forget-file-diagnostics (server)
  "Let go of what SERVER, stopped, found wrong in files not open."
  (maphash (lambda (path found)
             (let ((others (remove server found :key #'car)))
               (cond ((eq others found))
                     (others (setf (gethash path *lsp-file-diagnostics*) others))
                     (t (remhash path *lsp-file-diagnostics*)))))
           *lsp-file-diagnostics*)
  (incf *diagnostics-changes*))

(defun file-diagnostic-entries ()
  "What running servers found wrong in files not open, for the list: each
\(PATH SERVER DIAGNOSTIC-JSON), by file; *LSP-MOST-DIAGNOSTICS* at most, the
worst kept. The count of all there are is the second value."
  (let ((entries '()) (count 0))
    (maphash (lambda (path found)
               (unless (buffer-visiting path)
                 (loop for (server . items) in found
                       when (member server *lsp-servers*)
                       do (loop for d across items do (push (list path server d) entries) (incf count)))))
             *lsp-file-diagnostics*)
    (values (stable-sort (worst-of (nreverse entries) *lsp-most-diagnostics* (lambda (e) (json-severity (third e))))
                         #'string< :key #'first)
            count)))

(define-lsp-notification "textDocument/publishDiagnostics" (server params)
  (let* ((uri (tuatara.text:json-text params "uri"))
         (doc (and uri (lsp-doc-of-uri uri)))
         (buffer (and doc (lsp-doc-buffer doc)))
         (version (tuatara.text:json-integer params "version")))
    (when (and uri (null doc) (lsp-feature-allowed-p server "diagnostics"))
      (keep-file-diagnostics server uri (tuatara.text:json-items params "diagnostics")))
    ;; in place of all it said of the file before, found in the text of VERSION (that last sent
    ;; when it names none), and moved on with what was typed since it was sent
    (when (and doc (member server (lsp-doc-servers doc)) (lsp-feature-allowed-p server "diagnostics"))
      (let ((found-in (doc-as-sent doc version)))
        (when found-in
          (keep-diagnostics buffer
                            (cons doc server)
                            (diagnostic-entries found-in server (tuatara.text:json-items params "diagnostics")))
          (note-heard doc server version)
          ;; the server has looked at the text: its hints too, when none came before
          (unless (tuatara.buffer:buffer-local buffer 'lsp-hints)
            (lsp-ask-hints doc)))))))

(defun json-severity (item)
  "The severity ITEM, a Diagnostic a server sent, says it is of: 1, an error, when it says none."
  (or (tuatara.text:json-integer item "severity") 1))

(defun worst-of (items most severity)
  "The worst MOST of ITEMS, a list of what servers found, SEVERITY a function
giving how bad each is (1 the worst), in the order they are in; ITEMS itself
when there are no more than that. Complexity: O(items)."
  (if (<= (length items) most)
      items
      (let ((room (make-array 5 :initial-element 0)))
        (flet ((kind (item) (max 1 (min 4 (funcall severity item)))))
          (dolist (item items) (incf (aref room (kind item))))
          ;; how many of each kind there is room for, the worst kinds first
          (loop with left = most
                for kind from 1 to 4
                do (setf (aref room kind) (min left (aref room kind)))
                   (decf left (aref room kind)))
          (loop for item in items
                unless (minusp (decf (aref room (kind item))))
                  collect item)))))

(defun worst-diagnostics (items &optional (most *lsp-most-diagnostics*))
  "ITEMS, a vector of Diagnostics a server sent, MOST at most, the worst kept
\(WORST-OF)."
  (if (<= (length items) most)
      items
      (coerce (worst-of (coerce items 'list) most #'json-severity) 'vector)))

(defun diagnostic-entries (doc server items)
  "ITEMS, a vector of the Diagnostics SERVER gave for DOC, as DIAGNOSTICs;
any that says not where it is left out. *LSP-MOST-DIAGNOSTICS* at most, the
worst kept (WORST-DIAGNOSTICS)."
  (let ((items (worst-diagnostics items)))
    (loop for d across items
          for (start end) = (multiple-value-list (doc-range-bytes doc server (tuatara.text:json-get d "range")))
          when start
          collect (json-diagnostic server d start end))))

(defun keep-diagnostics (buffer key entries)
  "Keep ENTRIES, DIAGNOSTICs of BUFFER, under KEY (a document and its server,
and how they came), in place of those kept so before; the list of them shown
again."
  (keep-placed buffer 'lsp-diagnostics key entries)
  (incf *diagnostics-changes*))

(defun lsp-pull-diagnostics (doc)
  "Ask each of DOC's servers that gives what it finds wrong only when asked
\(diagnosticProvider) for it, kept once it comes while the text is still as
asked of; what it found unchanged since it was last asked kept as it was."
  (let ((buffer (lsp-doc-buffer doc)))
    (dolist (server (lsp-doc-servers doc))
      (when (server-offers-p server "diagnosticProvider" "diagnostics")
        (let* ((version (lsp-doc-version doc))
               (key (list doc server :asked))
               (ids (or (tuatara.buffer:buffer-local buffer 'lsp-diagnostic-ids)
                        (setf (tuatara.buffer:buffer-local buffer 'lsp-diagnostic-ids)
                              (make-hash-table :test 'equal)))))
          (lsp-ask-anew doc (list :diagnostics server) server "textDocument/diagnostic"
                        (tuatara.text:json-object "textDocument" (doc-identifier doc)
                                                  "previousResultId" (or (gethash key ids) :omit))
                        (lambda (result error)
                          (when (and (null error) (hash-table-p result) (doc-unchanged-p doc version))
                            (setf (gethash key ids) (tuatara.text:json-text result "resultId"))
                            (when (equal (tuatara.text:json-text result "kind") "full")
                              (keep-diagnostics buffer key
                                                (diagnostic-entries doc server
                                                                    (tuatara.text:json-items result "items"))))))))))))

(defun lsp-forget-diagnostics (buffer doc server)
  "DOC, of BUFFER, is no longer open in SERVER: what SERVER found in it let go,
with what it was last asked for (LSP-PULL-DIAGNOSTICS), what the others found
kept."
  (let ((ids (tuatara.buffer:buffer-local buffer 'lsp-diagnostic-ids)))
    (when ids (remhash (list doc server :asked) ids)))
  (setf (tuatara.buffer:buffer-local buffer 'lsp-diagnostics)
        (remove-if (lambda (key)
                     ;; (DOC . SERVER) for what it sent, (DOC SERVER :ASKED) for what it was asked
                     (and (eq (car key) doc) (eq (if (consp (cdr key)) (second key) (cdr key)) server)))
                   (tuatara.buffer:buffer-local buffer 'lsp-diagnostics) :key #'car))
  (incf *diagnostics-changes*))

;;; Shown

(defun diagnostic-mark-face (severity)
  "The face of the mark beside a line, of the line in the list, and of the
kind said in the box under the cursor, for what is of SEVERITY."
  (fourth (severity-entry severity)))

(defun diagnostic-face (severity)
  "The face text of SEVERITY is marked in, as *LSP-DIAGNOSTICS-STYLE* has it."
  (let ((entry (severity-entry severity)))
    (if (eq *lsp-diagnostics-style* :background) (sixth entry) (fifth entry))))

(defun diagnostic-highlights (editor window rows)
  "The ranges of the text in ROWS of WINDOW its servers found wrong, underlined."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (when (and (tuatara.buffer:buffer-local buffer 'lsp-diagnostics) (plusp (length rows)))
      (show-diagnostics-style)
      (let ((from (tuatara.display:row-start (aref rows 0)))
            (to (tuatara.display:row-end (aref rows (1- (length rows)))))
            (size (tuatara.buffer:buffer-size buffer)))
        (loop for d in (diagnostics-near buffer from to)
              for start = (min (diagnostic-start d) size)
              ;; one of no width marks the character it stands before
              for end = (min size (max (diagnostic-end d) (1+ start)))
              when (and (< start to) (> end from))
              collect (list start end (diagnostic-face (diagnostic-severity d))))))))

(defun diagnostic-gutter-width (editor window)
  "One column for marks while the buffer has something its servers found wrong."
  (declare (ignore editor))
  (if (tuatara.buffer:buffer-local (tuatara.display:window-buffer window) 'lsp-diagnostics) 1 0))

(defun diagnostic-lines (buffer from to)
  "The worst of what BUFFER's servers found on each line whose start is from
byte FROM to byte TO, by where each starts: a list of (LINE . SEVERITY).
Complexity: O(log found + those there)."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (placed (diagnostic-table buffer))
         (lines '()))
    (loop for i from (placed-first placed buffer (lambda (d) (>= (min size (diagnostic-start d)) from)))
          below (length (placed-items placed))
          for d = (placed-item placed i buffer)
          for start = (min size (diagnostic-start d))
          while (<= start to)
          do (let* ((line (tuatara.text:byte->line rope start))
                    (entry (assoc line lines)))
               (if entry
                   (setf (cdr entry) (min (cdr entry) (diagnostic-severity d)))
                   (push (cons line (diagnostic-severity d)) lines))))
    lines))

(defun diagnostic-gutter-prepare (editor window rows)
  "The worst found on each line of ROWS of WINDOW, worked out once a frame (DIAGNOSTIC-LINES)."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (when (and (plusp (length rows)) (tuatara.buffer:buffer-local buffer 'lsp-diagnostics))
      (diagnostic-lines buffer
                        (tuatara.buffer:buffer-line-start buffer (tuatara.display:row-start (aref rows 0)))
                        (tuatara.buffer:buffer-line-end buffer
                                                        (tuatara.display:row-end (aref rows (1- (length rows)))))))))

(defun diagnostic-gutter-cell (editor window row line &optional (lines nil prepared))
  "The mark beside ROW of the worst its servers found on LINE: E, W, i or ·;
from LINES, as DIAGNOSTIC-GUTTER-PREPARE gives them for the frame, when given."
  (declare (ignore editor row))
  (let ((buffer (tuatara.display:window-buffer window)))
    (if (null line)
        (values " " nil)
        (let ((worst (cdr (assoc line (if prepared
                                          lines
                                          (let ((start (tuatara.text:line->byte (tuatara.buffer:buffer-text buffer)
                                                                                line)))
                                            (diagnostic-lines buffer start
                                                              (tuatara.buffer:buffer-line-end buffer start))))))))
          (if (assoc worst *diagnostic-severities*)
              (values (third (severity-entry worst)) (diagnostic-mark-face worst))
              (values " " nil))))))

(defun diagnostic-mode-line (editor buffer)
  "How many errors and warnings BUFFER's servers found, for the mode line."
  (declare (ignore editor))
  (when (tuatara.buffer:buffer-local buffer 'lsp-diagnostics)
    (multiple-value-bind (placed reach errors warnings) (diagnostic-table buffer)
      (declare (ignore placed reach))
      (let ((errors (and (plusp errors) errors))
            (warnings (and (plusp warnings) warnings)))
        (when (or errors warnings)
          (list (format nil "~@[✘~d~]~:[~; ~]~@[⚠~d~]" errors (and errors warnings) warnings)
                (if errors :error :warning)))))))

(defun diagnostic-words (diagnostic)
  "DIAGNOSTIC as a line of words: its kind, what found it, and what it says."
  (format nil "~a (~a): ~a" (diagnostic-severity-words (diagnostic-severity diagnostic)) (diagnostic-source diagnostic)
          (tuatara.text:one-line (diagnostic-message diagnostic))))

(defun diagnostics-in (buffer start end)
  "All that BUFFER's servers found from START to END, touching either, the worst first."
  (stable-sort (remove-if-not (lambda (d)
                                (and (<= (diagnostic-start d) end)
                                     (<= start (max (diagnostic-end d) (diagnostic-start d)))))
                              (diagnostics-near buffer start end))
               #'< :key #'diagnostic-severity))

(defun diagnostics-at (buffer position)
  "All that BUFFER's servers found at POSITION, the worst first."
  (diagnostics-in buffer position position))

(defun diagnostic-say (editor)
  "With the cursor resting on something a server found, say it as
*LSP-DIAGNOSTICS-DISPLAY* has it: each in the box under the cursor, its kind
and what found it over what it says; or the worst in the echo area when
nothing else is said there. True when something was said."
  (let* ((buffer (current-buffer))
         (here (and *lsp-diagnostics-display* (tuatara.buffer:buffer-local buffer 'lsp-diagnostics)
                    (not (editor-minibuffer-active editor))
                    (diagnostics-at buffer (point)))))
    (when here
      (ecase *lsp-diagnostics-display*
        (:box (show-note editor buffer (point)
                         (loop for d in here
                               collect (list (format nil
                                                     "~:(~a~) (~a)"
                                                     (diagnostic-severity-words (diagnostic-severity d))
                                                     (diagnostic-source d))
                                             (diagnostic-mark-face (diagnostic-severity d)))
                               collect (list (diagnostic-message d) nil))))
        (:echo (when (null (editor-message editor))
                 (echo "~a" (diagnostic-words (first here))))))
      t)))

;;; Moving and listing

(define-record (diagnostic-places (:constructor make-diagnostic-places (buffer)) (:copier nil))
  "What the language servers found wrong in BUFFER, as a list of places
\(STEP-PLACE): \\[next-place] and \\[previous-place] go from one to the next."
  (buffer nil :read-only t :documentation "The buffer whose diagnostics a DIAGNOSTIC-PLACES goes through."))

(defmethod places-buffer ((places diagnostic-places))
  "The buffer whose diagnostics PLACES goes through."
  (diagnostic-places-buffer places))

(defmethod places-name ((places diagnostic-places))
  "What the language servers found wrong in its buffer: the diagnostics of notes.rs."
  (format nil "the diagnostics of ~a" (tuatara.buffer:buffer-name (diagnostic-places-buffer places))))

(defmethod step-place ((places diagnostic-places) direction)
  "Go to the next place after point the servers found something wrong in the
buffer (DIRECTION 1), or before it (-1), that buffer shown here, and say what."
  (let ((buffer (diagnostic-places-buffer places)))
    (if (live-buffer-p buffer)
        (progn (unless (eq buffer (current-buffer)) (show-buffer buffer))
               (goto-diagnostic (plusp direction)))
        (message "~a has been killed" (tuatara.buffer:buffer-name buffer)))))

(defun goto-diagnostic (forward)
  "Go to the next of what the servers found after point, FORWARD, else before
it, and say it; what they found in this buffer is the list of places in force
then (USE-PLACES)."
  (unless (let ((places *places-in-force*))
            (and (diagnostic-places-p places) (eq (diagnostic-places-buffer places) (current-buffer))))
    (use-places (make-diagnostic-places (current-buffer))))
  (let* ((all (buffer-diagnostics (current-buffer)))
         (here (point))
         (d (if forward
                (find-if (lambda (d) (> (diagnostic-start d) here)) all)
                (find-if (lambda (d) (< (diagnostic-start d) here)) all :from-end t))))
    (cond ((null all) (message "Nothing found wrong here~@[ (no language server)~]"
                               (null (buffer-servers (current-buffer)))))
          ((null d) (say-places-end *places-in-force* (if forward 1 -1)))
          (t (goto-shown (current-buffer) (diagnostic-start d))
             (unless (diagnostic-say *editor*)
               (message "~a" (diagnostic-words d)))))))

(define-command lsp-next-diagnostic ()
  "Go to the next place the language servers found something wrong, and say what."
  (goto-diagnostic t))

(define-command lsp-previous-diagnostic ()
  "Go to the place before point where the language servers found something wrong, and say what."
  (goto-diagnostic nil))

(define-major-mode diagnostics-mode special-mode
  "What the language servers found wrong in the open files and the files of
their projects (\\[lsp-diagnostics]), a line each: where, how bad, what found it
and what it says. \\<diagnostics-mode>\\[list-visit] goes there, in another
window, \\[list-visit-other] with the list kept selected, \\[revert-buffer]
lists them again (they are listed again while it is shown as servers find
more); \\[quit-window] closes."
  :lighter "Diagnostics" :interactive nil)

(defun file-diagnostic-piece (path server item)
  "The line of the list of diagnostics for ITEM, a Diagnostic SERVER sent of
the file at PATH, not open: where the server says, its line and column as it
counts them, numbered from *LINE-NUMBER-START* and *COLUMN-NUMBER-START*."
  (let ((d (json-diagnostic server item 0 0)))
    (list (format nil "  ~a:~d:~d  ~a~%" (escape-controls (abbreviated-path path))
                  (user-count-number (or (tuatara.text:json-integer item "range" "start" "line") 0) :line)
                  (user-count-number (or (tuatara.text:json-integer item "range" "start" "character") 0) :column)
                  (diagnostic-words d))
          (diagnostic-mark-face (diagnostic-severity d)))))

(defun buffer-diagnostic-piece (buffer d)
  "The line of the list of diagnostics for D, a DIAGNOSTIC of BUFFER, its line
and its column in octets numbered from *LINE-NUMBER-START* and
*COLUMN-NUMBER-START*."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (start (min (diagnostic-start d) (tuatara.text:rope-octet-length rope)))
         (line (tuatara.text:byte->line rope start)))
    (list (format nil "  ~a:~d:~d  ~a~%" (escape-controls (tuatara.buffer:buffer-name buffer))
                  (user-count-number line :line)
                  (user-count-number (- start (tuatara.text:line->byte rope line)) :column) (diagnostic-words d))
          (diagnostic-mark-face (diagnostic-severity d)))))

(defun diagnostics-list-key (list)
  "The count of changes the list of diagnostics LIST shows
\(*DIAGNOSTICS-CHANGES*), taken up at most once a second, so that a project
checked a file at a time lists them again once a second, not for each file
\(KEEP-SHOWN-CURRENT)."
  (declare (ignore list))
  (let ((listed *diagnostics-listed*))
    (when (and (/= (car listed) *diagnostics-changes*) (>= (tuatara.runtime:seconds-since (cdr listed)) 1))
      (setf *diagnostics-listed* (cons *diagnostics-changes* (get-internal-real-time))))
    (car *diagnostics-listed*)))

(defun diagnostics-list-tick (editor)
  "Tick function: while a window of EDITOR shows the list of diagnostics and it
has changes to take up (DIAGNOSTICS-LIST-KEY), the seconds until it may; else
NIL, a hidden list being made again when it is shown."
  (let ((listed *diagnostics-listed*))
    (and (/= (car listed) *diagnostics-changes*)
         (let ((buffer (tuatara.buffer:find-buffer "*Diagnostics*")))
           (and buffer
                (block shown
                  (do-frames-windows (window editor)
                    (when (and window (eq (tuatara.display:window-buffer window) buffer))
                      (return-from shown t))))))
         (max 1/20 (- 1 (tuatara.runtime:seconds-since (cdr listed)))))))

(defun diagnostics-show (buffer &optional (point 1))
  "Fill BUFFER, the list of what the servers found, point on line POINT, or
with :keep where it was: those of the open buffers, then of the files not
open (FILE-DIAGNOSTIC-ENTRIES), the worst *LSP-MOST-DIAGNOSTICS* of them all."
  (multiple-value-bind (files all-files) (file-diagnostic-entries)
    (let* ((open (loop for b in tuatara.buffer:*buffers*
                       nconc (loop for d in (buffer-diagnostics b) collect (cons b d))))
           (all (+ (length open) all-files))
           (entries (worst-of (nconc open files) *lsp-most-diagnostics*
                              (lambda (entry)
                                (if (stringp (first entry))
                                    (json-severity (third entry))
                                    (diagnostic-severity (cdr entry)))))))
      (render-pieces buffer
                     (cons (format nil "  Found by the language servers: ~d~@[, the worst ~d shown~]~%"
                                   all (and (< (length entries) all) (length entries)))
                           (loop for entry in entries
                                 collect (if (stringp (first entry))
                                             (apply #'file-diagnostic-piece entry)
                                             (buffer-diagnostic-piece (car entry) (cdr entry)))))
                     :point point :entries (coerce entries 'vector) :first-line 1
                     :refill (lambda (buffer) (diagnostics-show buffer :keep))))))

(define-command lsp-diagnostics (:cursors :once)
  "List what the language servers found wrong in the open files, a line each,
then in the files of their projects not open, in a window across the bottom;
RET there goes to it, opening the file."
  (let ((buffer (buffer-in-mode "*Diagnostics*" 'diagnostics-mode)))
    (diagnostics-show buffer)
    (display-buffer buffer)))

(defmethod list-entry-noun ((mode diagnostics-mode))
  "A diagnostic, what a language server found."
  "diagnostic")

(defmethod visit-entry ((mode diagnostics-mode) list entry other)
  "Go to the place ENTRY, a line of the list of diagnostics, names, in another
window, with OTHER the list kept selected."
  (declare (ignore list))
  (keeping-list-selected other (lambda () (visit-diagnostic entry))))

(defun visit-diagnostic (entry)
  "Go to the place ENTRY, a line of the list of diagnostics, names, in another
window, selected."
  (cond ((stringp (first entry))
         ;; a file not open: opened, and the place found as its server counts
         (destructuring-bind (path server d) entry
           (multiple-value-bind (buffer at)
               (uri-place server (path-uri path) (tuatara.text:json-get d "range" "start") :visit t)
             (if (null buffer)
                 (message "~a cannot be opened" (abbreviated-path path))
                 (progn (pop-to-buffer buffer :other t)
                        (goto-shown buffer at))))))
        ((live-buffer-p (car entry))
         (use-places (make-diagnostic-places (car entry)))
         (pop-to-buffer (car entry) :other t)
         (goto-shown (car entry) (min (diagnostic-start (cdr entry)) (tuatara.buffer:buffer-size (car entry))))
         (message "~a" (diagnostic-words (cdr entry))))
        (t (message "~a has been killed" (tuatara.buffer:buffer-name (car entry))))))

(defun install-diagnostics ()
  "Show what the language servers find: underlined, beside the lines, in the mode line."
  (add-highlight-function 'diagnostic-highlights :marks)
  (pushnew 'diagnostic-mode-line *mode-line-functions*)
  (add-gutter-provider :diagnostics 'diagnostic-gutter-width 'diagnostic-gutter-cell
                       :prepare 'diagnostic-gutter-prepare)
  (keep-shown-current 'diagnostics-mode 'diagnostics-list-key)
  (pushnew 'diagnostics-list-tick *tick-functions*)
  (entry-list-keys 'diagnostics-mode "the list of diagnostics (\\[lsp-diagnostics])"))
