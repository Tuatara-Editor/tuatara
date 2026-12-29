;;;; lisp/lsp/documents.lisp --- Which buffers a language server sees, and keeping it in step with their text.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A language server runs the project's code and reads its settings: a build
;;;; script, a plugin, a macro. So it starts by itself only for a project
;;;; trusted (trust.lisp: outside *UNTRUSTED-DIRECTORIES*, or M-x lsp asks,
;;;; once, and remembers), and never for a file opened safely, the text of an
;;;; encrypted file, or one not all UTF-8. A
;;;; buffer of a project that has one is opened in it, and each change sent once
;;;; typing pauses (*TYPING-PAUSE*): only what changed, to a server that takes
;;;; changes so, else its whole text. What a server says of a place is moved
;;;; with the text typed meanwhile (PLACED), so that nothing it marks jumps
;;;; about or stands in the wrong place.

(in-package #:tuatara.lsp)

(defun lsp-refusal (buffer)
  "Why BUFFER is never given to a language server, in words, or NIL: no file,
kept from other programs (OUTSIDE-PROGRAM-REFUSAL), or not all UTF-8, which
the protocol sends. What is too large is left out by LSP-DOC-SPECS."
  (let ((text (tuatara.buffer:buffer-text buffer)))
    (cond ((null (tuatara.buffer:buffer-file buffer)) "it has no file")
          ((outside-program-refusal buffer))
          ((not (tuatara.text:rope-indexed-p text)) "it is still being read")
          ((plusp (tuatara.text:rope-invalid text)) "it is not valid UTF-8"))))

(defun lsp-project-of (buffer language)
  "The top of the project BUFFER's file is in, for LANGUAGE's servers: as
FORMAT-PROJECT-DIRECTORY finds it, a native name ending in /."
  (tuatara.io:slash-ended (tuatara.io:native (format-project-directory buffer language))))

;;; Documents: what a server sees of a buffer

(define-record (lsp-doc (:constructor make-lsp-doc (buffer language uri &optional shadow)) (:copier nil))
  "What servers of LANGUAGE see of BUFFER, by the address uniform resource
identifier (URI): its whole text, or, with SHADOW, the code of its LANGUAGE
alone (a note's source blocks). SHADOW is then a function of the buffer. It
returns that text, line for line with the buffer (the lines of no such code
empty). It also returns the stretches of the buffer's lines that are code, a
vector in order of CODE-BLOCKs: the lines FIRST below LAST, OCTETS the octets
left out at the start of each, or NIL for code of another language.
SHADOW is also called with the document and the stretches of the buffer
changed since it was last sent (CHANGED-STRETCHES). Then it returns what
changed in that text instead, as DOC-CHANGES does, and that vector as it is
now. It returns NIL when the text is to be sent whole. ROPE and SKIPPED keep
that text and vector as last sent, positions being reckoned with them. SENT is
the buffer's text as last sent (a TUATARA.TEXT:VERSION). SERVERS are the
servers it is open in. VERSION is the number of the text last sent. KEPT is
the texts last sent that a server may yet speak of, the newest first, each
\(VERSION SENT ROPE SKIPPED) as they were then (DOC-AS-SENT). HEARD is the
number of the newest text each server has said what it found in, each (SERVER
. VERSION). SAVED is the one of KEPT that was last sent when the file was last
saved, kept while KEPT has room for what a check of the file saved says of
it. ASKING is the questions of each kind asked of it and not yet answered,
each (KIND SERVER . ID), so that one asked anew lets the last go
\(LSP-ASK-ANEW). HINT-LINES is the lines whose inlay hints were last asked
for, (FIRST . LAST), or NIL."
  (buffer nil :documentation "The buffer LSP-DOC shows to servers.")
  (language nil :documentation "The language of the servers that see LSP-DOC.")
  (uri nil :documentation "The address (URI) of LSP-DOC.")
  (shadow nil
          :documentation "A function of the buffer giving the code of LANGUAGE alone, as described above, or NIL when
servers see the whole text.")
  (rope nil :documentation "The text of SHADOW as last sent.")
  (skipped nil :documentation "The vector of stretches of code of SHADOW as last sent, the octets left out of each.")
  (sent nil :documentation "The text of the buffer as last sent (a TUATARA.TEXT:VERSION).")
  (servers '() :documentation "The servers LSP-DOC is open in.")
  (version 0 :documentation "The number of the text of LSP-DOC last sent.")
  (kept '()
        :documentation "The texts last sent that a server may yet speak of, newest first, each (VERSION SENT ROPE
SKIPPED).")
  (heard '()
         :documentation "The number of the newest text each server has said what it found in, each (SERVER . VERSION).")
  (saved nil :documentation "The one of KEPT last sent when the file was last saved.")
  (asking '() :documentation "The questions asked of LSP-DOC and not yet answered, each (KIND SERVER . ID).")
  (hint-lines nil :documentation "The lines whose inlay hints were last asked for, (FIRST . LAST), or NIL."))

(setf (documentation 'lsp-doc-p 'function) "True when OBJECT is an LSP-DOC.")

(defun buffer-docs (buffer)
  "What servers see of BUFFER, as LSP-DOCs."
  (tuatara.buffer:buffer-local buffer 'lsp-docs))

(defun buffer-servers (buffer)
  "The language servers BUFFER is open in, by any of its documents."
  (remove-duplicates (loop for doc in (buffer-docs buffer) append (lsp-doc-servers doc))))

(defun lsp-doc-of-uri (uri)
  "The document of an open buffer whose address is uniform resource identifier
(URI), or NIL."
  (loop for buffer in tuatara.buffer:*buffers*
        thereis (find uri (buffer-docs buffer) :key #'lsp-doc-uri :test #'equal)))

(defun uri-buffer (uri &key visit)
  "The buffer of what the address uniform resource identifier (URI) names, and
its document named so (or NIL), as two values: the buffer it is open in (a
note, for its source blocks), or the one visiting the file it names; with
VISIT, the file opened when no buffer has it, if there is such a file (none
is made). NIL when there is no such buffer."
  (let ((doc (lsp-doc-of-uri uri))
        (path (uri-path uri)))
    (cond (doc (values (lsp-doc-buffer doc) doc))
          ((null path) nil)
          ((buffer-visiting path))
          ((and visit (tuatara.io:path-stamp path))
           (let ((buffer (visit-path path :show #'identity)))
             ;; a file shown by a view of its own (a PDF) is no text to change or go to
             (and (typep buffer 'tuatara.buffer:buffer) buffer))))))

(defun uri-place (server uri position &key visit)
  "The buffer of what the address uniform resource identifier (URI) names
(URI-BUFFER, VISIT as it takes it) and its byte at POSITION, a position
SERVER sent, as two values: the start of the text when POSITION is none;
NIL when there is no such buffer."
  (multiple-value-bind (buffer doc) (uri-buffer uri :visit visit)
    (when buffer
      (values buffer (min (tuatara.buffer:buffer-size buffer)
                          (or (if doc
                                  (doc-byte doc server position)
                                  (lsp-byte server (tuatara.buffer:buffer-text buffer) position))
                              0))))))

(defun lsp-doc-text (doc)
  "DOC's text as it is now, its ROPE, SKIPPED and SENT made from it: a rope
when DOC is its buffer's text as it is (a string is made of it where it is
written, LSP-TEXT-STRING), else a string."
  (let ((buffer (lsp-doc-buffer doc)))
    (setf (lsp-doc-sent doc) (tuatara.buffer:buffer-version buffer))
    (if (null (lsp-doc-shadow doc))
        (tuatara.buffer:buffer-text buffer)
        (multiple-value-bind (text skipped) (funcall (lsp-doc-shadow doc) buffer)
          (setf (lsp-doc-rope doc) (tuatara.text:string->rope text)
                (lsp-doc-skipped doc) skipped)
          text))))

(defun lsp-text-string (text)
  "TEXT, what LSP-DOC-TEXT gives, as a string."
  (if (stringp text) text (tuatara.text:rope-string text)))

(defun lsp-text-octets (text)
  "The octets TEXT, what LSP-DOC-TEXT gives, comes to in UTF-8."
  (if (stringp text) (tuatara.text:string-octet-length text) (tuatara.text:rope-octet-length text)))

(defun lsp-doc-sent-rope (doc)
  "DOC's buffer's text as it was last sent, which what its servers say is of."
  (let ((sent (lsp-doc-sent doc)))
    (if sent (tuatara.text:version-rope sent) (tuatara.buffer:buffer-text (lsp-doc-buffer doc)))))

(defun lsp-doc-shown-rope (doc)
  "DOC's text as its servers have it: its buffer's as last sent, or what it
showed of it then (ROPE)."
  (if (lsp-doc-shadow doc) (lsp-doc-rope doc) (lsp-doc-sent-rope doc)))

(defconstant +lsp-texts-kept+ 8
  "The most texts sent to a language server that are kept for what it says
of them (NOTE-SENT).")

(defun note-sent (doc)
  "Keep DOC's text as just sent, under its number, with those sent before it
that a server may yet speak of, +LSP-TEXTS-KEPT+ at most: what a server says
of one of them is put where it belongs."
  (push (list (lsp-doc-version doc) (lsp-doc-sent doc) (lsp-doc-rope doc) (lsp-doc-skipped doc)) (lsp-doc-kept doc))
  (let ((last (nthcdr (1- +lsp-texts-kept+) (lsp-doc-kept doc))))
    (when last (setf (cdr last) nil)))
  (unless (member (lsp-doc-saved doc) (lsp-doc-kept doc) :test #'eq)
    (setf (lsp-doc-saved doc) nil))
  (forget-unspoken doc))

(defun note-heard (doc server version)
  "Note that SERVER has said what it found in DOC's text numbered VERSION,
the text last sent when it names none, and let go of the texts no server
will speak of any more (FORGET-UNSPOKEN)."
  (let ((version (or version (lsp-doc-version doc)))
        (entry (assoc server (lsp-doc-heard doc))))
    (if entry
        (setf (cdr entry) (max (cdr entry) version))
        (push (cons server version) (lsp-doc-heard doc))))
  (forget-unspoken doc))

(defun forget-unspoken (doc)
  "Let go of DOC's texts sent before the oldest each of its servers may still
speak of. For one that has said what it found, that is the newest it spoke of
\(NOTE-HEARD). One whose findings are not shown, or that gives them only when
asked (diagnosticProvider) and has said none unasked, speaks of none. All but
the last sent go when none may. The text of the last save (SAVED) stays, which
a check of the file saved may speak of later."
  (let ((oldest (loop with oldest = (lsp-doc-version doc)
                      for s in (lsp-doc-servers doc)
                      for heard = (cdr (assoc s (lsp-doc-heard doc)))
                      do (cond (heard (setf oldest (min oldest heard)))
                               ((not (eq (lsp-server-status s) :ready)))
                               ((not (lsp-feature-allowed-p s "diagnostics")))
                               ((server-offers-p s "diagnosticProvider"))
                               (t (return nil)))
                      finally (return oldest))))
    (when oldest
      (setf (lsp-doc-kept doc)
            (delete-if (lambda (then) (and (< (first then) oldest) (not (eq then (lsp-doc-saved doc)))))
                       (lsp-doc-kept doc))))))

(defun doc-copy-as-sent (doc &optional (kept (list (lsp-doc-version doc) (lsp-doc-sent doc) (lsp-doc-rope doc)
                                                   (lsp-doc-skipped doc))))
  "A copy of DOC holding the text it was last sent, or the one KEPT, an entry
of its KEPT: for reading positions of that text however much is sent later."
  (destructuring-bind (version sent rope skipped) kept
    (let ((copy (make-lsp-doc (lsp-doc-buffer doc) (lsp-doc-language doc) (lsp-doc-uri doc) (lsp-doc-shadow doc))))
      (setf (lsp-doc-version copy) version (lsp-doc-sent copy) sent
            (lsp-doc-rope copy) rope (lsp-doc-skipped copy) skipped)
      copy)))

(defun doc-as-sent (doc version)
  "DOC as it was when its text numbered VERSION was sent, for reading
positions a server gave of that text: DOC itself for the text last sent or
for no VERSION; else a copy holding that text, when it is one of those
kept (NOTE-SENT); NIL when it is not."
  (if (or (null version) (eql version (lsp-doc-version doc)))
      doc
      (let ((then (find version (lsp-doc-kept doc) :key #'first)))
        (and then (doc-copy-as-sent doc then)))))

(define-record (code-block (:constructor make-code-block (first last octets &optional name)) (:copier nil))
  "A stretch of a note's lines that is the code of a source block: the
0-based lines FIRST below LAST; OCTETS, a vector of the octets left out at
the start of each line in what a document shows of it, NIL for a block of
another language, or one read again whose language is not looked at yet;
NAME, for one read again, the language as its header names it."
  (first nil :documentation "The first line of CODE-BLOCK, counted from 0, the line of its code below its header.")
  (last nil :documentation "The last line of CODE-BLOCK, counted from 0, below the last line of its code.")
  (octets nil
          :documentation "A vector of the octets left out at the start of each line of CODE-BLOCK in what a document
shows of it; NIL for a block of another language or one read again whose language is not looked at yet.")
  (name nil :documentation "The language of CODE-BLOCK as its header names it, for a block read again."))

(defun skipped-octets (blocks line)
  "The octets left out at the start of the 0-based LINE of a note in what a
document shows of its source blocks, BLOCKS being the document's SKIPPED; NIL
for a line of no such code. Complexity: O(log blocks)."
  (let ((at (and blocks (1- (tuatara.runtime:bisect (mid 0 (length blocks))
                                                     (<= (code-block-first (svref blocks mid)) line))))))
    (when (and at (>= at 0))
      (let ((block (svref blocks at)))
        (and (code-block-octets block) (< line (code-block-last block))
             (aref (code-block-octets block) (- line (code-block-first block))))))))

(defun doc-skipped (doc line)
  "The octets left out at the start of the 0-based LINE of DOC's buffer in
what DOC shows of a note's source blocks; NIL for a line of no such code.
Complexity: O(log blocks)."
  (skipped-octets (lsp-doc-skipped doc) line))

(defun lsp-doc-covers-p (doc byte)
  "True when BYTE of DOC's buffer is in what DOC shows: anywhere for a whole
text, on a line of its code for a note's source blocks."
  (or (null (lsp-doc-shadow doc))
      (and (doc-skipped doc (tuatara.text:byte->line (tuatara.buffer:buffer-text (lsp-doc-buffer doc)) byte)) t)))

;;; Positions

(defun rope-line-text (rope line &optional most)
  "The text of the 0-based LINE of ROPE, without its line end; empty past its
last line. With MOST, no more than its first MOST octets, cut before a
character the limit falls in, so that a line of megabytes is never made
whole."
  (if (<= 0 line (tuatara.text:rope-lines rope))
      (let* ((start (tuatara.text:line->byte rope line))
             (end (tuatara.text:rope-line-end rope start)))
        (tuatara.text:rope-string rope :start start
                                       :end (if (and most (> (- end start) most))
                                                (tuatara.text:rope-char-start rope (+ start most))
                                                end)))
      ""))

(defun line-end-byte (rope line)
  "The byte offset where the 0-based LINE of ROPE ends, before its line end;
its last line's end past it."
  (tuatara.text:rope-line-end rope (tuatara.text:line->byte rope (min line (tuatara.text:rope-lines rope)))))

(defun lsp-position (server rope byte)
  "BYTE of ROPE as a position SERVER counts: a JSON object of its 0-based line
and the characters before it on that line, in octets or UTF-16 units as the
server counts them."
  (let* ((line (tuatara.text:byte->line rope byte))
         (start (tuatara.text:line->byte rope line)))
    (tuatara.text:json-object "line" line
                              "character" (if (eq (lsp-server-encoding server) :utf-8)
                                              (- byte start)
                                              (- (tuatara.text:byte->utf16 rope byte)
                                                 (tuatara.text:byte->utf16 rope start))))))

(defun position-line-character (position)
  "The 0-based line and the character of POSITION, a position a server sent,
as two values; NIL when it is none (either missing, or not a whole number)."
  (let ((line (tuatara.text:json-integer position "line"))
        (character (tuatara.text:json-integer position "character")))
    (and line character (values line character))))

(defun lsp-byte (server rope position)
  "The byte offset of ROPE at POSITION, a position SERVER sent (LSP-POSITION):
one past a line's end or the text's end kept to it; NIL when POSITION is none."
  (multiple-value-bind (line character) (position-line-character position)
    (and line (rope-line-byte (lsp-server-encoding server) rope line character))))

(defun rope-line-byte (encoding rope line character)
  "The byte offset of ROPE at the 0-based LINE and CHARACTER, characters counted
in ENCODING (:UTF-8 octets or :UTF-16 units), as LSP-BYTE finds it: within that
line, at the start of a character."
  (let* ((line (max 0 (min line (tuatara.text:rope-lines rope))))
         (start (tuatara.text:line->byte rope line))
         ;; before the line's end, a carriage return and a line feed taken as one
         (end (tuatara.text:rope-line-text-end rope start (tuatara.text:rope-line-end rope start) t))
         (character (max 0 character)))
    (if (eq encoding :utf-8)
        (tuatara.text:rope-char-start rope (min end (+ start character)))
        (let ((unit (+ (tuatara.text:byte->utf16 rope start) character)))
          (if (>= unit (tuatara.text:byte->utf16 rope end))
              end
              (tuatara.text:utf16->byte rope unit))))))

(defun shown-byte-in-note (rope shadow blocks byte)
  "Where BYTE of SHADOW, what a document shows of a note's BLOCKS, is in ROPE, the
note's text."
  (let* ((shown (tuatara.text:byte->line shadow byte)) (line (min shown (tuatara.text:rope-lines rope))))
    (min (line-end-byte rope line)
         (+ (tuatara.text:line->byte rope line)
            (or (skipped-octets blocks line) 0)
            (- byte (tuatara.text:line->byte shadow shown))))))

(defun sent-line-byte (encoding rope shadow skipped line character)
  "The byte of ROPE, a buffer's text as sent to a server counting characters
in ENCODING, at the 0-based LINE and CHARACTER the server gave. For a note's
source blocks, SHADOW is the text the server was sent of them, and SKIPPED
the blocks as the document keeps them; else SHADOW is NIL. It depends on
nothing but its arguments, so that any thread may call it with a document's
texts as they were sent."
  (if (null shadow)
      (rope-line-byte encoding rope line character)
      (shown-byte-in-note rope shadow skipped (rope-line-byte encoding shadow line character))))

(defun lsp-range (server rope start end)
  "The range of ROPE from byte START to END, as SERVER counts it."
  (tuatara.text:json-object "start" (lsp-position server rope start) "end" (lsp-position server rope end)))

(defun lsp-range-bytes (server rope range)
  "The byte offsets of ROPE where RANGE, as SERVER sent it, starts and ends, as
two values; NIL when it is no range, or starts after it ends."
  (let ((start (lsp-byte server rope (tuatara.text:json-get range "start")))
        (end (lsp-byte server rope (tuatara.text:json-get range "end"))))
    (and start end (<= start end) (values start end))))

(defun doc-position (doc server byte)
  "BYTE of DOC's buffer as a position of DOC for SERVER: the same for a whole
text; for a note's source blocks, on the same line, less the octets left out
at its start."
  (let ((rope (tuatara.buffer:buffer-text (lsp-doc-buffer doc))))
    (if (null (lsp-doc-shadow doc))
        (lsp-position server rope byte)
        (let* ((line (tuatara.text:byte->line rope byte))
               (shadow (lsp-doc-rope doc))
               (line (min line (tuatara.text:rope-lines shadow)))
               (skipped (or (doc-skipped doc line) 0))
               (start (tuatara.text:line->byte rope (min line (tuatara.text:rope-lines rope))))
               (column (max 0 (- byte start skipped))))
          (lsp-position server shadow
                        (min (line-end-byte shadow line) (+ (tuatara.text:line->byte shadow line) column)))))))

(defun doc-byte (doc server position &optional (bias :before))
  "The byte of DOC's buffer at POSITION, a position of DOC SERVER sent
\(DOC-POSITION), in the text as it was sent, moved to where the text typed
since has put it; BIAS :AFTER moves it past text typed right at it. NIL when
POSITION is none."
  (multiple-value-bind (line character) (position-line-character position)
    (and line (doc-line-byte doc server line character bias))))

(defun doc-line-byte (doc server line character &optional (bias :before))
  "The byte of DOC's buffer at the 0-based LINE and CHARACTER of DOC as SERVER
counts them, as DOC-BYTE finds it."
  (let ((at (sent-line-byte (lsp-server-encoding server) (lsp-doc-sent-rope doc)
                            (and (lsp-doc-shadow doc) (lsp-doc-rope doc)) (lsp-doc-skipped doc) line character))
        (sent (lsp-doc-sent doc))
        (now (tuatara.buffer:buffer-version (lsp-doc-buffer doc))))
    (if (and sent (not (eq sent now)))
        (tuatara.text:map-forward at sent now bias)
        at)))

(defun doc-byte-function (doc server)
  "A function of a position of DOC SERVER sent giving the byte of DOC's buffer
there, as DOC-BYTE does, or NIL for no position, for any thread to call: it
reads DOC's texts as they are now, whatever is sent or typed later."
  (let ((encoding (lsp-server-encoding server))
        (rope (lsp-doc-sent-rope doc))
        (shadow (and (lsp-doc-shadow doc) (lsp-doc-rope doc)))
        (skipped (lsp-doc-skipped doc))
        (sent (lsp-doc-sent doc))
        (now (tuatara.buffer:buffer-version (lsp-doc-buffer doc))))
    (lambda (position)
      (multiple-value-bind (line character) (position-line-character position)
        (when line
          (let ((at (sent-line-byte encoding rope shadow skipped line character)))
            (if (and sent (not (eq sent now))) (tuatara.text:map-forward at sent now :before) at)))))))

(defun doc-range (doc server start end)
  "The range of DOC's buffer from START to END as SERVER counts it in DOC."
  (tuatara.text:json-object "start" (doc-position doc server start) "end" (doc-position doc server end)))

(defun doc-range-bytes (doc server range)
  "Where RANGE, a range of DOC SERVER sent, starts and ends in DOC's buffer, as
two values: text typed since at its start left out of it, as at its end; NIL
when it is no range, or starts after it ends as sent."
  (let ((start (doc-byte doc server (tuatara.text:json-get range "start") :after))
        (end (doc-byte doc server (tuatara.text:json-get range "end"))))
    ;; a range sent the wrong way round is none; one emptied by text typed since at it is kept, empty
    (and start end (not (range-reversed-p range)) (values (min start end) end))))

(defun range-reversed-p (range)
  "True when RANGE, as a server sent it, starts after it ends."
  (let ((start (tuatara.text:json-get range "start"))
        (end (tuatara.text:json-get range "end")))
    (flet ((at (position key) (or (tuatara.text:json-integer position key) 0)))
      (or (> (at start "line") (at end "line"))
          (and (= (at start "line") (at end "line")) (> (at start "character") (at end "character")))))))

;;; Places that follow the text

(define-record (placed (:constructor make-placed (version items)) (:copier nil))
  "What a server said of places in a buffer, kept where the text typed since
puts them. ITEMS is a list or a vector of lists each beginning with the byte
offsets it starts and ends at in the text of VERSION (a TUATARA.TEXT:VERSION),
as PLACED-ITEMS-NOW moves them on. VERSIONS is, once items of a vector have
been moved on one by one (PLACED-ITEM), the version each item's offsets are
in."
  (version nil
           :documentation "The version of the text that the items of PLACED are placed in (a TUATARA.TEXT:VERSION).")
  (items '()
         :documentation "The items of PLACED, a list or a vector of lists each beginning with the byte offsets it
starts and ends at.")
  (versions nil
            :documentation "The version each item of PLACED has its offsets in, once the items have been moved on one
by one, or NIL."))

(defun move-placed-item (item then now)
  "Move ITEM's offsets from the text of version THEN to that of NOW: text
typed at its start or end left out of it, the text it covered deleted leaving
it empty where that was."
  (unless (eq then now)
    (let ((start (tuatara.text:map-forward (first item) then now :after))
          (end (tuatara.text:map-forward (second item) then now :before)))
      (setf (first item) (min start end) (second item) end)))
  item)

(defun placed-items-now (placed buffer)
  "PLACED's items, their places moved to where BUFFER's text as it is now has
them (MOVE-PLACED-ITEM). Complexity: O(items) when the text changed."
  (let ((now (tuatara.buffer:buffer-version buffer))
        (then (placed-version placed))
        (versions (placed-versions placed)))
    (cond (versions
           (loop for item across (placed-items placed)
                 for i from 0
                 do (move-placed-item item (svref versions i) now))
           (setf (placed-versions placed) nil))
          ((not (eq now then))
           (map nil (lambda (item) (move-placed-item item then now)) (placed-items placed))))
    (setf (placed-version placed) now)
    (placed-items placed)))

(defun placed-item (placed index buffer)
  "Item INDEX of PLACED, whose items are a vector, its places moved to where
BUFFER's text as it is now has them, the others left as they are until they
are wanted. Complexity: O(1) while the text is unchanged."
  (let ((now (tuatara.buffer:buffer-version buffer))
        (item (svref (placed-items placed) index)))
    (unless (and (eq now (placed-version placed)) (null (placed-versions placed)))
      (let ((versions (or (placed-versions placed)
                          (setf (placed-versions placed)
                                (make-array (length (placed-items placed)) :initial-element (placed-version placed))))))
        (unless (eq (svref versions index) now)
          (move-placed-item item (svref versions index) now)
          (setf (svref versions index) now))))
    item))

(defun placed-first (placed buffer test)
  "The index of the first of PLACED's items, a vector in order of place, that
TEST, a function of an item as BUFFER's text now has it, is true of, TEST
being false of all before it and true of all after; their number when none.
Only the items looked at are moved on (PLACED-ITEM). Complexity: O(log items)."
  (tuatara.runtime:bisect (mid 0 (length (placed-items placed)))
                          (not (funcall test (placed-item placed mid buffer)))))

(defun placed-between (placed buffer from to)
  "PLACED's items that take in some of BUFFER's text as it is now from byte FROM
to byte TO, those left with no text out of it: a new list of the items
themselves, which are read, never changed. PLACED's items are a vector in order
of place. Complexity: O(log items + those there)."
  (loop for i from (placed-first placed buffer (lambda (item) (> (second item) from)))
          below (length (placed-items placed))
        for item = (placed-item placed i buffer)
        while (< (first item) to)
        when (< (first item) (second item)) collect item))

(defun keep-placed (buffer local key items &optional (version (tuatara.buffer:buffer-version buffer)))
  "Keep ITEMS, what a server said of places in BUFFER as PLACED keeps them,
their offsets in the text of VERSION (BUFFER's as it is, unless given),
under KEY in the buffer's LOCAL list of (KEY . PLACED), in place of what was
kept so before; with no ITEMS, only that let go."
  (let ((others (remove key (tuatara.buffer:buffer-local buffer local) :key #'car :test #'equal)))
    (setf (tuatara.buffer:buffer-local buffer local)
          (if items (acons key (make-placed version items) others) others))))

(defun doc-unchanged-p (doc version)
  "True when DOC is still open in its buffer and its text is still that of
VERSION, the number of the text sent: an answer asked of it then still holds."
  (let ((buffer (lsp-doc-buffer doc)))
    (and (live-buffer-p buffer) (member doc (buffer-docs buffer)) (eql version (lsp-doc-version doc)))))

(defun lsp-ask-anew (doc kind server method params then &key seconds)
  "Ask SERVER METHOD with PARAMS of DOC, as LSP-REQUEST asks, THEN called with
the answer's result and error, SECONDS the longest it is waited for when
given: a question of the same KIND (:HINTS, (:DIAGNOSTICS SERVER), a method's
name) of DOC not yet answered no longer wanted (LSP-CANCEL), so that the
server does not work out answers that would be let go."
  (let ((before (assoc kind (lsp-doc-asking doc) :test #'equal)))
    (when before
      (lsp-cancel (cadr before) (cddr before))
      (setf (lsp-doc-asking doc) (remove before (lsp-doc-asking doc)))))
  (let* ((entry (list* kind server nil))
         (id (lsp-request server method params
                          (lambda (result error)
                            (setf (lsp-doc-asking doc) (remove entry (lsp-doc-asking doc)))
                            (funcall then result error))
                          :seconds seconds)))
    (setf (cddr entry) id)
    ;; an answer at once (the server not running) has left it no question to keep
    (when (gethash id (lsp-server-waiting server))
      (push entry (lsp-doc-asking doc)))
    id))

(defun doc-identifier (doc)
  "The JSON object naming DOC for a server."
  (tuatara.text:json-object "uri" (lsp-doc-uri doc)))

(defun doc-params (doc server byte)
  "The parameters naming BYTE of DOC's buffer for SERVER: DOC and the position."
  (tuatara.text:json-object "textDocument" (doc-identifier doc) "position" (doc-position doc server byte)))

;;; Opening, keeping in step, closing

(defun lsp-sync-kind (server)
  "How SERVER wants changes: 0 not at all, 1 the whole text, 2 only what changed."
  (let* ((sync (tuatara.text:json-get (lsp-server-capabilities server) "textDocumentSync"))
         (kind (if (hash-table-p sync) (tuatara.text:json-get sync "change") sync)))
    (if (typep kind '(integer 0 2)) kind 0)))

(defun lsp-kept-back-p (buffer)
  "True when BUFFER's text was decrypted in it (TUATARA.IO:BUFFER-PLAINTEXT-P),
after it was opened in its servers or while they started: none is sent it,
and those that have BUFFER are made to forget it (LSP-FORGET-BUFFER)."
  (when (tuatara.io:buffer-plaintext-p buffer)
    (lsp-forget-buffer buffer)
    t))

(defun lsp-open-document (server doc)
  "Tell SERVER that DOC is open, with its whole text; the changes not yet
sent to DOC's other servers sent to them first, whenever DOC was last sent
of another text than its buffer's, as what is sent from then on counts from
the text as it is now. When that closes DOC, grown larger than
*LSP-LARGEST-DOCUMENT* (LSP-CLOSE-TOO-LARGE), it is opened nowhere. A server's
failure there before is forgotten (LSP-BUFFER-STATE). Nothing is sent of a
buffer kept back (LSP-KEPT-BACK-P)."
  (when (lsp-kept-back-p (lsp-doc-buffer doc))
    (return-from lsp-open-document nil))
  (setf (tuatara.buffer:buffer-local (lsp-doc-buffer doc) 'lsp-failed) nil)
  (let ((servers (lsp-doc-servers doc))
        (sent (lsp-doc-sent doc)))
    (when (and sent (not (eq sent (tuatara.buffer:buffer-version (lsp-doc-buffer doc)))))
      (setf (lsp-doc-servers doc) (remove server servers))
      (unwind-protect (lsp-send-doc doc)
        (cond ((member doc (buffer-docs (lsp-doc-buffer doc)))
               (setf (lsp-doc-servers doc) servers))
              ;; closed as too large: SERVER, never told of it, has it no more either
              (t (setf (lsp-server-documents server) (remove doc (lsp-server-documents server)))
                 (return-from lsp-open-document nil))))))
  (let ((text (lsp-doc-text doc))
        (version (incf (lsp-doc-version doc))))
    (lsp-notify server "textDocument/didOpen"
                (lambda ()
                  (tuatara.text:json-object
                   "textDocument" (tuatara.text:json-object "uri" (lsp-doc-uri doc)
                                                            "languageId" (language-server-id (lsp-doc-language doc))
                                                            "version" version
                                                            "text" (lsp-text-string text))))
                (+ *lsp-message-size* (lsp-text-octets text))))
  (note-sent doc)
  (lsp-ask-all doc))

(defun lsp-ask-all (doc)
  "Ask DOC's servers for what they show of its text as it was last sent:
inlay hints, colours, code lenses and what they find wrong. The windows
showing its buffer look again at what they show (LOOK-AT-VIEWS-AGAIN), for the
hints of the lines in sight."
  (look-at-views-again (lsp-doc-buffer doc))
  (lsp-ask-hints doc)
  (lsp-ask-tokens doc)
  (lsp-ask-lenses doc)
  (lsp-pull-diagnostics doc))

;; a server that asks for what it shows again: asked of each of its documents
(dolist (entry '(("workspace/inlayHint/refresh" . lsp-ask-hints)
                 ("workspace/semanticTokens/refresh" . lsp-ask-tokens)
                 ("workspace/codeLens/refresh" . lsp-ask-lenses)
                 ("workspace/diagnostic/refresh" . lsp-pull-diagnostics)))
  (let ((ask (cdr entry)))
    (define-lsp-request (car entry) (server params)
      (mapc ask (lsp-server-documents server))
      :null)))

(defun lsp-attach (server doc)
  "Have DOC open in SERVER: told now when it is ready, else once it is; each
change of its buffer noted to be sent (LSP-NOTE-CHANGE)."
  (unless (member server (lsp-doc-servers doc))
    (let ((buffer (lsp-doc-buffer doc)))
      (push server (lsp-doc-servers doc))
      (push doc (lsp-server-documents server))
      (pushnew 'lsp-note-change (tuatara.buffer:buffer-change-functions buffer))
      (when (eq (lsp-server-status server) :ready)
        (lsp-open-document server doc)))))

(defun lsp-forget-document (server doc)
  "Have SERVER forget DOC: told it is closed, when it runs; what it found there
let go, what the other servers of DOC found kept. The inlay hints and
semantic tokens of DOC are let go when SERVER may have given them, and asked
of the next server that gives them."
  (when (member server (lsp-doc-servers doc))
    (let ((hinting (server-capability-p server "inlayHintProvider"))
          (colouring (server-capability-p server "semanticTokensProvider")))
      (when (eq (lsp-server-status server) :ready)
        (lsp-notify server "textDocument/didClose" (tuatara.text:json-object "textDocument" (doc-identifier doc))))
      (setf (lsp-doc-servers doc) (remove server (lsp-doc-servers doc))
            (lsp-doc-heard doc) (remove server (lsp-doc-heard doc) :key #'car)
            (lsp-server-documents server) (remove doc (lsp-server-documents server)))
      (let ((buffer (lsp-doc-buffer doc)))
        (lsp-forget-diagnostics buffer doc server)
        (when hinting
          (drop-hints buffer (lambda (key) (eq key doc)))
          ;; asked again of the next server as the window is drawn
          (setf (lsp-doc-hint-lines doc) nil))
        (when (eq server (car (tuatara.buffer:buffer-local buffer 'lsp-lenses)))
          (forget-lenses buffer))
        (when colouring
          (keep-placed buffer 'lsp-tokens doc nil)
          (when (lsp-doc-servers doc)
            (lsp-ask-tokens doc)))
        (unless (lsp-doc-servers doc)
          (setf (lsp-doc-kept doc) '() (lsp-doc-saved doc) nil
                (tuatara.buffer:buffer-local buffer 'lsp-docs) (remove doc (buffer-docs buffer))))
        (unless (buffer-docs buffer)
          (setf (tuatara.buffer:buffer-change-functions buffer)
                (remove 'lsp-note-change (tuatara.buffer:buffer-change-functions buffer))))))))

(defvar *lsp-most-changes* 1000
  "The most changes sent to a language server at once, each a stretch of the
text changed since it was last sent: past that, the whole text is sent
instead, as it is when the changes would take more octets than the whole
text.")

(defconstant +lsp-change-octets+ 64
  "About the octets a change's range takes in a message to a language server,
beside its text: the whole text is sent instead of changes that would take
more than it and one such range (DOC-CHANGES).")

(defun whole-text-changes (stretches rope)
  "STRETCHES, as CHANGED-STRETCHES gives them, as changes of a whole text
\(DOC-CHANGES), ROPE the text as it is now."
  (coerce (loop for (old-start old-end new-start new-end) in stretches
                unless (and (= old-start old-end) (= new-start new-end))
                collect (list old-start old-end (tuatara.text:rope-string rope :start new-start :end new-end)))
          'simple-vector))

(defun changes-off-line-ends (rope changes)
  "CHANGES of ROPE (DOC-CHANGES), none of them beginning or ending between a
carriage return and its line feed, where no position of a line a server
counts stands: each such edge taken over the return or the feed. NIL when a
change would then reach into the one before it."
  (let ((size (tuatara.text:rope-octet-length rope)) (reach 0))
    (flet ((octet (at) (and (< -1 at size) (tuatara.text:rope-octet rope at))))
      (map 'simple-vector
           (lambda (change)
             (destructuring-bind (start end text) change
               (when (and (eql (octet (1- start)) 13) (eql (octet start) 10))
                 (setf start (1- start) text (concatenate 'string (string #\Return) text)))
               (when (and (eql (octet (1- end)) 13) (eql (octet end) 10))
                 (setf end (1+ end) text (concatenate 'string text (string #\Newline))))
               (when (< start reach)
                 (return-from changes-off-line-ends nil))
               (setf reach end)
               (list start end text)))
           changes))))

(defun doc-changes (doc)
  "What changed in DOC's text since it was last sent, as a simple-vector in
order of (START END TEXT), the octets START below END of the text as last
sent (LSP-DOC-SHOWN-ROPE) replaced by the string TEXT; for a note's source
blocks, what SKIPPED is now as a second value. NIL when the text is to be sent
whole: never sent, replaced whole since, changed within a character, not
all UTF-8, more than *LSP-MOST-CHANGES* changes, or
changes taking more octets than the whole text would, by more than one range
\(+LSP-CHANGE-OCTETS+ for each beside its text). Complexity: O(the edits
since and the text they changed), and for a note's blocks O(blocks) and the
lines of the blocks changed."
  (let* ((buffer (lsp-doc-buffer doc))
         (sent (lsp-doc-sent doc))
         (now (tuatara.buffer:buffer-version buffer))
         (rope (tuatara.text:version-rope now))
         (stretches (if (and sent (zerop (tuatara.text:rope-invalid rope)))
                        (tuatara.text:changed-stretches sent now)
                        :whole)))
    (when (and (listp stretches) (<= (length stretches) *lsp-most-changes*))
      (multiple-value-bind (changes skipped)
          (cond ((lsp-doc-shadow doc) (funcall (lsp-doc-shadow doc) buffer doc stretches))
                ;; an edit made within a character, at octets of the text: sent whole
                ((loop for (old-start old-end new-start new-end) in stretches
                       always (and (tuatara.text:char-boundary-p (tuatara.text:version-rope sent) old-start)
                                   (tuatara.text:char-boundary-p (tuatara.text:version-rope sent) old-end)
                                   (tuatara.text:char-boundary-p rope new-start)
                                   (tuatara.text:char-boundary-p rope new-end)))
                 (whole-text-changes stretches rope)))
        (let* ((shown (lsp-doc-shown-rope doc))
               (changes (and changes (changes-off-line-ends shown changes))))
          (when (and changes
                     (<= (length changes) *lsp-most-changes*)
                     (loop for (start end text) across changes
                           for octets = (tuatara.text:string-octet-length text)
                           sum (+ octets +lsp-change-octets+) into taken
                           sum (- octets (- end start)) into grown
                           finally (return (<= taken
                                               (+ (tuatara.text:rope-octet-length shown) grown +lsp-change-octets+)))))
            (values changes skipped)))))))

(defun changes-json (server rope changes)
  "CHANGES of ROPE (DOC-CHANGES) as contentChanges for SERVER: the last
first, so that each is where the text sent before it leaves it."
  (let* ((n (length changes))
         (out (make-array n)))
    (loop for i from 0 below n
          do (destructuring-bind (start end text) (svref changes (- n i 1))
               (setf (svref out i) (tuatara.text:json-object "range" (lsp-range server rope start end) "text" text))))
    out))

(defun take-changes (doc changes skipped)
  "Note that DOC's text is now its buffer's, CHANGES (DOC-CHANGES) made to
what it showed and SKIPPED what SKIPPED is now."
  (when (lsp-doc-shadow doc)
    (setf (lsp-doc-rope doc)
          (if (zerop (length changes))
              (lsp-doc-rope doc)
              (tuatara.text:apply-edits (lsp-doc-rope doc)
                                        (map 'simple-vector
                                             (lambda (change)
                                               (destructuring-bind (start end text) change
                                                 (tuatara.text:make-edit start end
                                                                         (and (plusp (length text))
                                                                              (tuatara.text:string-octets text)))))
                                             changes)))
          (lsp-doc-skipped doc) skipped))
  (setf (lsp-doc-sent doc) (tuatara.buffer:buffer-version (lsp-doc-buffer doc))))

(defvar *lsp-changed* '()
  "The buffers changed since their text was last sent to their servers, each (BUFFER . WHEN), WHEN in internal time.")

(defun lsp-note-change (buffer batch)
  "Note that BUFFER changed (BATCH, its edits), to be sent once typing pauses."
  (declare (ignore batch))
  (let ((entry (assoc buffer *lsp-changed*)))
    (if entry
        (setf (cdr entry) (get-internal-real-time))
        (push (cons buffer (get-internal-real-time)) *lsp-changed*))))

(defun lsp-send-changes (&key now)
  "Send the text of each buffer changed *TYPING-PAUSE* seconds ago or more
\(or at once, with NOW) to its servers that want it."
  (let ((due (- (get-internal-real-time) (* *typing-pause* internal-time-units-per-second))))
    (dolist (entry *lsp-changed*)
      (destructuring-bind (buffer . when) entry
        (when (or now (<= when due) (not (live-buffer-p buffer)))
          (setf *lsp-changed* (remove entry *lsp-changed*))
          (when (live-buffer-p buffer)
            (lsp-send-text buffer)))))))

(defun lsp-changes-due-in ()
  "The seconds until the soonest change waiting in *LSP-CHANGED* is due to be
sent (*TYPING-PAUSE* after it was made), or NIL when none waits."
  (when *lsp-changed*
    (let ((soonest (reduce #'min *lsp-changed* :key #'cdr)))
      (max 0.01 (- *typing-pause*
                   (/ (- (get-internal-real-time) soonest) internal-time-units-per-second))))))

(defun lsp-send-text (buffer)
  "Send what each of BUFFER's documents shows now to its servers that are
ready and want changes (LSP-SEND-DOC); a note's source blocks looked at
again first, a language's blocks added or gone opened or closed
\(LSP-CONNECT). Nothing is sent of a buffer kept back (LSP-KEPT-BACK-P)."
  (unless (lsp-kept-back-p buffer)
    (when (lsp-doc-specs-change-p buffer)
      (lsp-connect buffer :start t))
    (mapc #'lsp-send-doc (copy-list (buffer-docs buffer)))))

(defun changes-growth (changes)
  "How many octets CHANGES (DOC-CHANGES) add to the text they are made in,
fewer when they take more away."
  (loop for (start end text) across changes
        sum (- (tuatara.text:string-octet-length text) (- end start))))

(defun lsp-close-too-large (doc)
  "Have DOC's servers forget it, its text now larger than
*LSP-LARGEST-DOCUMENT*, and say so."
  (dolist (server (copy-list (lsp-doc-servers doc)))
    (lsp-forget-document server doc))
  (message "~a is larger than *lsp-largest-document* now: its language servers see it no more"
           (if (lsp-doc-shadow doc)
               (format nil
                       "The ~(~a~) code of ~a"
                       (language-name (lsp-doc-language doc))
                       (tuatara.buffer:buffer-name (lsp-doc-buffer doc)))
               (tuatara.buffer:buffer-name (lsp-doc-buffer doc)))))

(defun lsp-send-doc (doc)
  "Send what DOC shows now to its servers that are ready and want changes:
only what changed to those that take changes so, when that can be told
\(DOC-CHANGES), else the whole text; nothing, DOC closed instead
\(LSP-CLOSE-TOO-LARGE), once it is larger than *LSP-LARGEST-DOCUMENT*;
nothing either when what the servers see of it is as last sent."
  (let ((servers (remove-if-not (lambda (s) (and (eq (lsp-server-status s) :ready) (plusp (lsp-sync-kind s))))
                                (lsp-doc-servers doc))))
    (when (and servers (not (eq (lsp-doc-sent doc) (tuatara.buffer:buffer-version (lsp-doc-buffer doc)))))
      (let* ((shown (lsp-doc-shown-rope doc))
             (changes '()) (skipped nil))
        (when (some (lambda (s) (= 2 (lsp-sync-kind s))) servers)
          (setf (values changes skipped) (doc-changes doc)))
        ;; nothing the servers see changed (prose of a note around its blocks): nothing to tell or ask again
        (when (and changes (zerop (length changes)) (every (lambda (s) (= 2 (lsp-sync-kind s))) servers))
          (return-from lsp-send-doc (take-changes doc changes skipped)))
        (flet ((too-large-p (size) (> size *lsp-largest-document*)))
          (when (too-large-p (cond ((null (lsp-doc-shadow doc)) (tuatara.buffer:buffer-size (lsp-doc-buffer doc)))
                                   (changes (+ (tuatara.text:rope-octet-length shown) (changes-growth changes)))
                                   (t 0)))
            (return-from lsp-send-doc (lsp-close-too-large doc)))
          ;; only what changed, to each server that takes it so; else the whole text, made once
          (let ((text (and (or (null changes) (some (lambda (s) (/= 2 (lsp-sync-kind s))) servers))
                           (lsp-doc-text doc)))
                (version (1+ (lsp-doc-version doc))))
            (when (and text (lsp-doc-shadow doc) (too-large-p (tuatara.text:rope-octet-length (lsp-doc-rope doc))))
              (return-from lsp-send-doc (lsp-close-too-large doc)))
            (setf (lsp-doc-version doc) version)
            (loop for server in servers
                  do (flet ((params (contents)
                              (tuatara.text:json-object "textDocument" (tuatara.text:json-object "uri" (lsp-doc-uri doc)
                                                                                                 "version" version)
                                                        "contentChanges" contents)))
                       (if (and changes (= 2 (lsp-sync-kind server)))
                           (lsp-notify server "textDocument/didChange" (params (changes-json server shown changes)))
                           (lsp-notify server "textDocument/didChange"
                                       (lambda ()
                                         (params (vector (tuatara.text:json-object "text" (lsp-text-string text)))))
                                       (+ *lsp-message-size* (lsp-text-octets text))))))
            (unless text
              (take-changes doc changes skipped))))
        (note-sent doc)
        (lsp-ask-all doc)))))

(defun lsp-in-step (buffer)
  "Send BUFFER's text now when it changed since it was last sent, so that a
question about it is asked of the text as it is."
  (when (assoc buffer *lsp-changed*)
    (setf *lsp-changed* (remove buffer *lsp-changed* :key #'car))
    (lsp-send-text buffer)))

(defun lsp-saved (buffer)
  "Tell the servers of BUFFER's whole text it was saved, its changes not yet
sent sent first: what they find in the file saved is of the text they have,
which is kept for what they say of it while there is room (SAVED)."
  (lsp-in-step buffer)
  (dolist (doc (buffer-docs buffer))
    (unless (lsp-doc-shadow doc)
      (setf (lsp-doc-saved doc) (first (lsp-doc-kept doc)))
      (dolist (server (lsp-doc-servers doc))
        (when (eq (lsp-server-status server) :ready)
          (lsp-notify server "textDocument/didSave" (tuatara.text:json-object "textDocument" (doc-identifier doc))))))))

(defun lsp-forget-buffer (buffer)
  "Have BUFFER's servers forget it, as it is killed (a kill-buffer function) or
its text is no longer for them (LSP-KEPT-BACK-P)."
  (dolist (doc (copy-list (buffer-docs buffer)))
    (dolist (server (copy-list (lsp-doc-servers doc)))
      (lsp-forget-document server doc))))

;;; Which documents and servers a buffer has

(defvar *lsp-doc-spec-functions* '()
  "Functions of a buffer giving what servers see of it instead of its whole
text, each a list of (LANGUAGE uniform resource identifier (URI) SHADOW SIZE),
as an LSP-DOC is made from, SIZE the octets of the text SHADOW gives, or NIL
to leave it to the next: a note's source blocks.")

(defun lsp-doc-specs (buffer &key all any-size)
  "What servers see of BUFFER, as a list of (LANGUAGE uniform resource
identifier (URI) SHADOW SIZE): its source blocks for a note
(*LSP-DOC-SPEC-FUNCTIONS*), else its whole text in its language, SIZE the
octets of each; NIL for a buffer no server may see \(LSP-REFUSAL). Those of
a language *LSP-LANGUAGES* leaves out are left out too, unless ALL, and
those larger than *LSP-LARGEST-DOCUMENT*, unless ANY-SIZE."
  (when (null (lsp-refusal buffer))
    (remove-if-not (lambda (spec) (and (or all (lsp-language-on-p (first spec)))
                                       (or any-size (<= (fourth spec) *lsp-largest-document*))))
                   (or (run-hook-until-success *lsp-doc-spec-functions* buffer)
                       (let ((language (buffer-language buffer)))
                         (and language (list (list language (path-uri (tuatara.buffer:buffer-file buffer)) nil
                                                   (tuatara.buffer:buffer-size buffer)))))))))

(defun doc-spec-key (spec)
  "What tells apart the documents SPEC, as LSP-DOC-SPECS gives one, and
another describe: its language and its address, as a list."
  (list (first spec) (second spec)))

(defun whole-text-current-p (buffer)
  "True when BUFFER is seen by its servers as one whole text, of the file it
visited when it was opened in them (LSP-CONNECT), in its language now, and no function of
*LSP-DOC-SPEC-FUNCTIONS* gives other documents for it: what they see of it is
still right. Complexity: O(1) besides those functions."
  (let ((docs (buffer-docs buffer)))
    (and docs (null (rest docs)) (null (lsp-doc-shadow (first docs)))
         (eq (tuatara.buffer:buffer-local buffer 'lsp-docs-file) (tuatara.buffer:buffer-file buffer))
         (eq (lsp-doc-language (first docs)) (buffer-language buffer))
         (not (run-hook-until-success *lsp-doc-spec-functions* buffer)))))

(defun lsp-doc-specs-change-p (buffer)
  "True when what servers should see of BUFFER is no longer what they do (a
language's source blocks added to a note, or gone, a file saved under
another name, the buffer's language changed), nor what was last asked of
them for it: what no server took
\(a project not trusted) is asked again only once it changes."
  (and *lsp-doc-spec-functions*
       (not (whole-text-current-p buffer))
       (let ((wanted (sort (mapcar #'doc-spec-key (lsp-doc-specs buffer)) #'string< :key #'second)))
         (and (not (equal wanted (sort (mapcar (lambda (doc) (list (lsp-doc-language doc) (lsp-doc-uri doc)))
                                               (buffer-docs buffer))
                                       #'string< :key #'second)))
              (not (equal wanted (shiftf (tuatara.buffer:buffer-local buffer 'lsp-docs-asked) wanted)))))))

(defun lsp-end-untrusted (server)
  "End SERVER, its project no longer trusted (PROJECT-TRUSTED-P), and say so."
  (lsp-stop server)
  (message "~a ended: ~a is not trusted" (lsp-server-name server) (abbreviated-path (lsp-server-root server))))

(defun lsp-trust-changed (root)
  "After whether a project was trusted was answered anew (ROOT, which may be
above or below a server's project): end each language server whose project
is no longer trusted; not one whose project is still being looked through
for evidence directories, the answer still to come (PROJECT-TRUSTED-P's
:PENDING)."
  (declare (ignore root))
  (dolist (server (copy-list *lsp-servers*))
    (multiple-value-bind (trusted pending) (project-trusted-p (lsp-server-root server))
      (unless (or trusted pending)
        (lsp-end-untrusted server)))))

(defun lsp-connect-project (server buffer)
  "Open in SERVER, just started, what it serves of every live buffer but
BUFFER whose file is in its project's directory (LSP-CONNECT), so that it
knows the project's files open and their changes not saved. Complexity:
O(buffers), nothing looked up on the disk for a buffer of another directory."
  (let ((root (lsp-server-root server)))
    (dolist (other (copy-list tuatara.buffer:*buffers*))
      (let ((file (tuatara.buffer:buffer-file other)))
        (when (and file (not (eq other buffer)) (tuatara.io:path-within-p (tuatara.io:native file) root))
          (lsp-connect other))))))

(defun lsp-servers-for (buffer language &key start (root (lsp-project-of buffer language)))
  "The servers LANGUAGE has for the project of BUFFER, whose top is ROOT
\(LSP-PROJECT-OF), those running found, and with START those not yet
running started, each with the project's other buffers opened in it
\(LSP-CONNECT-PROJECT). None while the project is not trusted
\(PROJECT-TRUSTED-P): its servers still running are ended then, as after an
evidence directory or an untrusted directory named in or above it, but while
it is still being looked through for evidence directories, when none is
started and those running are left (PROJECT-TRUSTED-P's :PENDING). Before a
server starts, the project is asked again as its tree stands now."
  (multiple-value-bind (trusted pending) (project-trusted-p root)
    (if trusted
        (remove nil
                (mapcar (lambda (spec)
                          (or (lsp-server-for (getf spec :name) root)
                              (and start (installed-program (getf spec :command))
                                   ;; about to run the project's program: its tree asked as it stands now
                                   (project-trusted-p root :anew t)
                                   (let ((server (lsp-start spec root language)))
                                     (when server (lsp-connect-project server buffer))
                                     server))))
                        (language-server-commands language)))
        (unless pending
          (dolist (spec (language-server-commands language))
            (let ((running (lsp-server-for (getf spec :name) root)))
              (when running (lsp-end-untrusted running))))))))

(defun lsp-connect (buffer &key start (roots nil roots-p))
  "Open what servers see of BUFFER (LSP-DOC-SPECS) in its languages' servers
for its project, starting those not running with START; what they no longer
see closed. ROOTS, when given, is the top of the project of each language
to open, (LANGUAGE . ROOT), those of other languages not opened; else each
is found (LSP-PROJECT-OF). Returns the servers."
  (let ((specs (lsp-doc-specs buffer)) (servers '()))
    (setf (tuatara.buffer:buffer-local buffer 'lsp-docs-file) (tuatara.buffer:buffer-file buffer))
    ;; documents no longer wanted closed
    (dolist (doc (copy-list (buffer-docs buffer)))
      (unless (find (list (lsp-doc-language doc) (lsp-doc-uri doc)) specs :key #'doc-spec-key :test #'equal)
        (dolist (server (copy-list (lsp-doc-servers doc)))
          (lsp-forget-document server doc))))
    (loop for (language uri shadow) in specs
          for root = (if roots-p (cdr (assoc language roots)) (lsp-project-of buffer language))
          for running = (and root (lsp-servers-for buffer language :start start :root root))
          when running
          do (let ((doc (or (find-if (lambda (doc)
                                       (and (equal (lsp-doc-uri doc) uri) (eq (lsp-doc-language doc) language)))
                                     (buffer-docs buffer))
                            (car (push (make-lsp-doc buffer language uri shadow)
                                       (tuatara.buffer:buffer-local buffer 'lsp-docs))))))
               (dolist (server running)
                 (lsp-attach server doc)
                 (pushnew server servers))))
    servers))

(defun lsp-installed-servers (buffer)
  "The servers installed for what servers would see of BUFFER, by project:
a list of (ROOT LANGUAGE SPEC...)."
  (loop for (language) in (lsp-doc-specs buffer)
        for installed = (remove-if-not (lambda (s) (installed-program (getf s :command)))
                                       (language-server-commands language))
        when installed
        collect (list* (lsp-project-of buffer language) language installed)))

(defun installed-roots (installed)
  "The top of the project of each language of INSTALLED, as
LSP-INSTALLED-SERVERS gives them, as LSP-CONNECT's ROOTS take them."
  (mapcar (lambda (entry) (cons (second entry) (first entry))) installed))

(defvar *lsp-offered* '()
  "The projects whose language servers \\[lsp] has been offered for this session, not to say so again.")

(defun lsp-visit (buffer)
  "As BUFFER's file is opened (its mode set by then): open it in its project's
language servers, started when the project is trusted; else, when one is
installed, say once that \\[lsp] starts them."
  (defer-action
      (lambda ()
        (when (live-buffer-p buffer)
          (with-installed-programs-seen ()
            (let ((entries (lsp-installed-servers buffer)))
              (loop for (root nil . installed) in entries
                    unless (or (project-trusted-p root) (member root *lsp-offered* :test #'string=))
                      do (push root *lsp-offered*)
                         (message "~{~a~^, ~} can serve ~a: \\[lsp] starts ~:[it~;them~] ~
                                   (~:*~:[it runs~;they run~] the project's code)"
                                  (mapcar (lambda (s) (getf s :name)) installed) (abbreviated-path root)
                                  (rest installed)))
              ;; started in a project trusted; those already running see it too
              (when entries
                (lsp-connect buffer :start t :roots (installed-roots entries)))))))))

(defun lsp-unserved-words (buffer installed)
  "Why no language server can start for BUFFER, in words, INSTALLED being
its servers installed (LSP-INSTALLED-SERVERS); NIL when one can."
  (let ((specs (lsp-doc-specs buffer))
        (refusal (lsp-refusal buffer)))
    (cond (refusal (format nil "No language server for ~a: ~a" (tuatara.buffer:buffer-name buffer) refusal))
          ((and (null specs) (null (lsp-doc-specs buffer :all t)) (lsp-doc-specs buffer :all t :any-size t))
           (format nil "No language server for ~a: what a server would see of it is larger than *lsp-largest-document*"
                   (tuatara.buffer:buffer-name buffer)))
          ((and (null specs) (lsp-doc-specs buffer :all t))
           (format nil "Language servers are off for ~{~(~a~)~^, ~} (*lsp-languages*)"
                   (mapcar (lambda (spec) (language-name (first spec))) (lsp-doc-specs buffer :all t))))
          ((null specs) (format nil "~a has no language a server knows" (tuatara.buffer:buffer-name buffer)))
          ((null installed)
           (format nil "No language server is installed for ~{~(~a~)~^, ~}~@[: ~{~a~^, ~} would serve it~]"
                   (mapcar (lambda (spec) (language-name (first spec))) specs)
                   (loop for (language) in specs
                         append (mapcar (lambda (s) (first (getf s :command)))
                                        (language-server-commands language))))))))

(define-command lsp (:cursors :once)
  "Start the language servers of the current buffer's language for its project,
after asking whether you trust the project: a server runs the project's code
\(build scripts, macros, plugins). Trusted, its servers start by themselves
whenever one of its files is opened, in later sessions too; \\[lsp-forget-project]
takes that back. In a note, those of its source blocks' languages. A file
opened safely, in *untrusted-directories*, or the text of an encrypted file is
never given to a server, nor one that is not all UTF-8."
  (with-installed-programs-seen ()
    (let* ((buffer (current-buffer))
           (installed (lsp-installed-servers buffer))
           (unserved (lsp-unserved-words buffer installed)))
      (if unserved
          (message "~a" unserved)
          (when (every #'trusted-when-asked-p
                       (remove-duplicates (mapcar #'first installed) :test #'string=))
            (unless (lsp-connect buffer :start t :roots (installed-roots installed))
              (message "No language server could be started")))))))

(define-command lsp-forget-project (:cursors :once)
  "Trust the current buffer's project no more: its language servers end, and
all the trust it was given goes, so that it is asked about again before any
of it runs. Its language servers no longer start by themselves, git no longer
runs the programs it names (hooks, filters) and its build commands (M-x
compile) are asked about again (FORGET-PROJECT-TRUST). The project is the
directory its language servers work in; a git repository trusted above it
stays trusted, and so does a project outside *UNTRUSTED-DIRECTORIES*."
  (let* ((buffer (current-buffer))
         (roots (and (tuatara.buffer:buffer-file buffer)
                     (remove-duplicates (mapcar (lambda (spec) (lsp-project-of buffer (first spec)))
                                                (lsp-doc-specs buffer))
                                        :test #'string=))))
    (if (null roots)
        (message "~a is no file of a project" (tuatara.buffer:buffer-name buffer))
        (dolist (root roots)
          (forget-project-trust root)
          (dolist (server (copy-list *lsp-servers*))
            (when (string= (lsp-server-root server) root) (lsp-stop server)))
          (message "~a is trusted no more~:[~;; it is outside *untrusted-directories*, which still trusts it~]"
                   (abbreviated-path root) (project-trusted-p root))))))

(define-command lsp-shutdown (:cursors :once)
  "End the language servers the current buffer is open in; \\[lsp] starts them again."
  (let ((servers (buffer-servers (current-buffer))))
    (if (null servers)
        (message "~a is open in no language server" (tuatara.buffer:buffer-name (current-buffer)))
        (progn (mapc #'lsp-stop servers)
               (message "Ended ~{~a~^, ~}" (mapcar #'lsp-server-name servers))))))

(define-command lsp-restart (:cursors :once)
  "End the language servers the current buffer is open in and start them
again; in a project not trusted, none is started (\\[lsp] asks first)."
  (let ((buffer (current-buffer)))
    (mapc #'lsp-stop (buffer-servers buffer))
    (unless (lsp-connect buffer :start t)
      (message "~a" (substitute-command-keys
                     "No language server started: \\[lsp] starts them, asking first in a project not trusted")))))
