;;;; src/modes/modes.lisp --- The major-mode tree.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A major mode is a CLOS class; a buffer holds an instance in its :major-mode
;;;; local. Each mode has a keymap whose parent is its parent mode's keymap, so
;;;; bindings inherit down the tree, and behaviour that differs by mode is a
;;;; generic function specialised on the class, so it inherits the same way.

(in-package #:tuatara.modes)

(define-record (mode-info (:constructor make-mode-info (name)) (:copier nil))
  "What the editor knows about major mode NAME. It holds its PARENT mode, DOC,
the LIGHTER shown in the mode line, its KEYMAP, the MODAL-CLASS it gives modal
editing (:editing, :support, :excluded, or NIL to inherit), and its HOOKS.
It holds how its language writes comments. COMMENT is the marker a commented
line starts with and what commenting a line puts there. BLOCK-COMMENT is what
begins and ends a comment that has an end. Each is a list of two strings or
NIL to inherit.
LARGEST is the most octets a file opened in the mode may have (LARGEST-FILE).
KNOWN-MODAL-CLASS is the modal class it gives its buffers once worked out
along its inheritance, NIL until then. INTERACTIVE is NIL for a mode only for
the buffers other commands make."
  (name nil :read-only t :documentation "The mode's name, a symbol naming its class.")
  (parent nil :documentation "The parent mode's name, or NIL for the root.")
  (doc "" :documentation "What the mode is for.")
  (lighter "" :documentation "The name shown in the mode line.")
  (keymap nil :documentation "The mode's keymap; its parent is the parent mode's keymap.")
  (modal-class nil :documentation "The modal class the mode sets, or NIL to inherit.")
  (hooks '() :documentation "Functions called with the buffer when the mode is entered.")
  (comment nil :documentation "The marker of the mode's comments at the start
of a line and what commenting a line puts there, as a list of two strings; NIL
to inherit.")
  (block-comment nil :documentation "What begins and ends the mode's comments
that have an end, as a list of two strings; NIL to inherit.")
  (largest nil :documentation "The most octets a file opened in the mode may
have, a number or a variable holding one; NIL for no limit.")
  (known-modal-class nil :documentation "The modal class the mode gives its
buffers once worked out, or NIL until then.")
  (interactive t :documentation "True when a command switches a buffer to the
mode; NIL for a mode only for the buffers other commands make."))

(defvar *modes* (make-hash-table :test 'eq)
  "Every major mode's MODE-INFO, keyed by the mode's name.")

(defvar *auto-mode-extensions* (make-hash-table :test 'equal)
  "File extensions (without the dot) and the mode they select. A file's extension
is looked for as it is written, then in any case: .C selects C++ while .c
selects C, and .PY selects Python.")
(defvar *auto-mode-file-names* (make-hash-table :test 'equal)
  "Exact file names (Makefile, Dockerfile) and the mode they select.")
(defvar *auto-mode-interpreters* (make-hash-table :test 'equal)
  "Interpreter names from a #! line (python3, bash) and the mode they select.")
(defvar *auto-mode-patterns* '()
  "Regular expressions on the whole path, tried before extensions, each
\(REGEX MODE SCANNER): the expression as written, the mode it selects, and the
expression compiled once.")

(defvar *mode-precedence* (make-hash-table :test 'eq :synchronized t)
  "MODE-PRECEDENCE's answer for each class asked about since a major mode was
last defined or forgotten.")

(defun find-mode (name)
  "The MODE-INFO of major mode NAME, or NIL."
  (gethash name *modes*))

(defun require-mode (name)
  "The MODE-INFO of major mode NAME; refuses when there is no such mode."
  (or (find-mode name) (refuse "No major mode named ~(~a~)" name)))

(defun mode-keymap (name)
  "The keymap of major mode NAME."
  (mode-info-keymap (require-mode name)))

(defun mode-lighter (name)
  "The mode-line name of major mode NAME."
  (mode-info-lighter (require-mode name)))

(defun mode-names ()
  "The names of all major modes, sorted."
  (sort (hash-table-keys *modes*) #'string< :key #'symbol-name))

(defun mode-short-name (name)
  "The name of the major mode NAME, a symbol or a string, in lower case and
without the -mode it ends in: org for org-mode."
  (let* ((text (string-downcase (string name)))
         (end (- (length text) (length "-mode"))))
    (if (and (plusp end) (string= "-mode" text :start2 end)) (subseq text 0 end) text)))

(defun mode-names-near (given)
  "The names of the major modes a letter or two from GIVEN, a string, as written
or without their -mode: three at most, in lower case."
  (names-near given (mapcar (lambda (mode) (string-downcase (symbol-name mode))) (mode-names)) :also #'mode-short-name))

(defun mode-named (name)
  "The major mode NAME stands for, matched by name from any package: the mode
of that name, or the one of that name with -mode after it, as org stands for
org-mode. Signals an error when there is none, naming the few modes whose
names are a letter or two from it (MODE-NAMES-NEAR)."
  (let ((modes (mode-names)))
    (or (find (symbol-name name) modes :key #'symbol-name :test #'string=)
        (find (concatenate 'string (symbol-name name) "-MODE") modes :key #'symbol-name :test #'string=)
        (let ((given (string-downcase (symbol-name name))))
          (refuse "No major mode called ~a~@[; perhaps ~{~a~^, ~}~]" given (mode-names-near given))))))

(defun mode-file-rules (name)
  "The rules that choose major mode NAME for a file, as four values, each a
sorted list of strings: the extensions (without their dot), the whole file
names, the interpreters of a #! line, and the regular expressions on the
whole path."
  (flet ((keys (table)
           (sort (loop for key being the hash-keys of table using (hash-value mode)
                       when (eq mode name) collect key)
                 #'string<)))
    (values (keys *auto-mode-extensions*) (keys *auto-mode-file-names*) (keys *auto-mode-interpreters*)
            (sort (loop for (regex mode) in *auto-mode-patterns* when (eq mode name) collect regex) #'string<))))

(defun default-lighter (name)
  "The mode-line name derived from mode NAME: python-mode gives \"Python\"."
  (string-capitalize (mode-short-name name)))

(defun drop-auto-mode-rules (name)
  "Take away every rule that opens files in major mode NAME."
  (dolist (table (list *auto-mode-extensions* *auto-mode-file-names* *auto-mode-interpreters*))
    (maphash (lambda (k v) (when (eq v name) (remhash k table))) table))
  (setf *auto-mode-patterns* (remove name *auto-mode-patterns* :key #'second)))

(defun forget-major-mode (name)
  "Make NAME no longer a major mode: no file is opened in it and it is no
longer listed; a buffer in it stays so. Its command is forgotten apart
\(FORGET-COMMAND)."
  (drop-auto-mode-rules name)
  (remhash name *modes*)
  (forget-mode-tree))

(defun forget-mode-tree ()
  "Make what follows from the tree of modes be worked out again when next
asked, after a mode is defined again or forgotten: each mode's modal class,
and the modes each is made from (MODE-PRECEDENCE)."
  (loop for info being the hash-values of *modes*
        do (setf (mode-info-known-modal-class info) nil))
  (clrhash *mode-precedence*))

(defun register-major-mode (name parent doc &key lighter modal-class comment block-comment extensions file-names
                                                 interpreters patterns largest-file (interactive t))
  "Record major mode NAME with PARENT, DOC and the rest, creating its keymap
on first registration (a re-registration keeps the keymap and its bindings) and
replacing its auto-mode rules. The keymap of a mode with no PARENT, the root,
is that of a buffer given no mode (TUATARA.COMMAND:*ROOT-MODE-KEYMAP*). Called
by DEFINE-MAJOR-MODE."
  (let ((info (or (find-mode name) (setf (gethash name *modes*) (make-mode-info name)))))
    (setf (mode-info-parent info) parent
          (mode-info-doc info) doc
          (mode-info-lighter info) (or lighter (default-lighter name))
          (mode-info-modal-class info) modal-class
          (mode-info-comment info) (if (stringp comment) (list comment comment) comment)
          (mode-info-block-comment info) block-comment
          (mode-info-largest info) largest-file
          (mode-info-interactive info) interactive)
    (forget-mode-tree)
    (unless (mode-info-keymap info)
      (setf (mode-info-keymap info) (tuatara.command:make-keymap :name (string-downcase (symbol-name name)))))
    (setf (tuatara.command:keymap-parent (mode-info-keymap info)) (and parent (mode-keymap parent)))
    (unless parent
      (setf tuatara.command:*root-mode-keymap* (mode-info-keymap info)))
    (drop-auto-mode-rules name)
    (dolist (e extensions) (setf (gethash e *auto-mode-extensions*) name))
    (dolist (f file-names) (setf (gethash f *auto-mode-file-names*) name))
    (dolist (i interpreters) (setf (gethash i *auto-mode-interpreters*) name))
    (dolist (p patterns)
      (push (list p name (tuatara.syntax:every-start-scanner (tuatara.syntax:engine-tree p))) *auto-mode-patterns*))
    name))

(defmacro define-major-mode (name parent doc &key lighter modal-class comment block-comment extensions file-names
                                                interpreters patterns largest-file (interactive t))
  "Define major mode NAME as a subclass of mode PARENT (NIL only for the
root), documented by DOC. LIGHTER is the mode-line name (derived from NAME by
default); MODAL-CLASS is :editing, :support or :excluded for modal editing
\(inherited when omitted). COMMENT is how the mode's language writes comments
at the start of a line: the marker, \"#\", or a list of the marker and what
commenting a line puts there, (\";\" \";;\"). BLOCK-COMMENT, for a language
with no such comments, is a list of what begins a comment and what ends it,
\(\"<!--\" \"-->\"). Both are inherited when omitted. EXTENSIONS, FILE-NAMES,
INTERPRETERS and PATTERNS (regexes on the path) select the mode for files.
LARGEST-FILE, a number of octets or a variable holding one, is the largest
file opened in the mode by itself: a larger one opens in the nearest parent
mode without that limit (MODE-FOR-SIZE). Also defines the command NAME, which
switches the current buffer to the mode, unless INTERACTIVE is NIL: a mode
only for the buffer a command of its own makes, as the list of jobs is. The
commands of other modes refuse in such a buffer (SWITCH-MAJOR-MODE)."
  (check-type doc string "a docstring; every mode documents itself")
  `(progn
     (defclass ,name ,(if parent (list parent) '()) ()
       (:documentation ,doc))
     (register-major-mode ',name ',parent ,doc :lighter ,lighter :modal-class ,modal-class
                          :comment ',comment :block-comment ',block-comment
                          :extensions ',extensions :file-names ',file-names
                          :interpreters ',interpreters :patterns ',patterns :largest-file ',largest-file
                          :interactive ,interactive)
     ,@(when interactive
         `((tuatara.command:define-command ,name (:cursors :once)
             ,(format nil "Switch the current buffer to ~(~a~). ~a" name (tuatara.command:first-sentence doc))
             (switch-major-mode (tuatara.command:current-buffer) ',name))))
     ',name))

(define-major-mode fundamental-mode nil
  "The root of the major-mode tree: no assumptions about the text. Buffers without
another mode behave this way."
  :modal-class :editing)

;;; Behaviour by mode

(defgeneric mode-enter (mode buffer)
  (:documentation "Called when BUFFER switches to MODE, after the mode's keymap and name are
installed and before its hooks run. Methods should call CALL-NEXT-METHOD.")
  (:method (mode buffer) (declare (ignore mode buffer)) nil))

(defgeneric mode-exit (mode buffer)
  (:documentation "Called when BUFFER leaves MODE, or is killed, to release what MODE-ENTER set up.")
  (:method (mode buffer) (declare (ignore mode buffer)) nil))

(defgeneric mode-syntax-highlights (mode buffer rows)
  (:documentation "Syntax colours for the text laid out in ROWS of BUFFER, as a list of
lists of (START END FACE) byte ranges, painted in turn, a later list over an
earlier one; NIL when MODE colours nothing. The lists may be ones MODE keeps,
lent until the text changes or is parsed again: read, never changed or kept.")
  (:method (mode buffer rows) (declare (ignore mode buffer rows)) nil))

(defgeneric mode-marks-point-p (mode)
  (:documentation "True when MODE shows where point is in a look of its own (the calendar
its day), so that no cursor is drawn over it.")
  (:method (mode) (declare (ignore mode)) nil))

(defgeneric mode-wraps-p (mode)
  (:documentation "True when the lines of a buffer in MODE may wrap (\\[soft-wrap-mode]); false
for a view laid out in fixed columns or by the row (the agenda, the calendar,
a terminal, a picture), which wrapping would break.")
  (:method (mode) (declare (ignore mode)) t))

(defgeneric mode-keeps-place-p (mode)
  (:documentation "True when where point is in a file in MODE is remembered and put back
on the next visit (*SAVE-PLACE-MODE*); false for a file written afresh each
time, as git's commit messages are.")
  (:method (mode) (declare (ignore mode)) t))

(defun mode-comment-field (mode accessor)
  "The first of the comment specifications ACCESSOR reads from MODE's definition
and the definitions of the modes it is made from, nearest first, as two
values: its first and its second element; NIL when none gives one."
  (let ((comment (loop for name in (mode-precedence mode) thereis (funcall accessor (find-mode name)))))
    (and comment (values (first comment) (second comment)))))

(defun mode-comment-syntax (mode)
  "How MODE's language writes comments at the start of a line, as two values:
the marker a commented line starts with (\";\" in Lisp, \"//\" in Rust), and what
commenting a line puts there (\";;\" in Lisp); NIL when the language has no such
comments. The :COMMENT of MODE's definition, or of the nearest mode it is made
from that gives one."
  (mode-comment-field mode #'mode-info-comment))

(defun mode-block-comment-syntax (mode)
  "How MODE's language writes a comment that has an end, for a language with
no comments at the start of a line (MODE-COMMENT-SYNTAX), as two values: what
begins it and what ends it (\"<!--\" and \"-->\" in HTML); NIL when there is none.
The :BLOCK-COMMENT of MODE's definition, or of the nearest mode it is made from
that gives one."
  (mode-comment-field mode #'mode-info-block-comment))

(defun mode-comment-style (mode)
  "How MODE's language writes a comment, as four values: the marker a
commented line starts with and what commenting a line puts there
\(MODE-COMMENT-SYNTAX), or for a language with none of those, NIL and NIL and
then what begins and what ends a comment that has an end
\(MODE-BLOCK-COMMENT-SYNTAX); all NIL when the language has no comments."
  (multiple-value-bind (marker insert) (mode-comment-syntax mode)
    (if marker
        (values marker insert nil nil)
        (multiple-value-bind (opener closer) (mode-block-comment-syntax mode)
          (values nil nil opener closer)))))

(defgeneric mode-indent-lines (mode text syntax start end &optional blank-lines)
  (:documentation "How MODE indents the lines of TEXT, a rope, from the one holding octet START
to the one holding END, SYNTAX being TEXT's syntax tree (a TUATARA.SYNTAX:SYNTAX)
or NIL: a list of (LINE-START . COLUMN), in order, for each line whose
indentation should become COLUMN, positions as the text is now and each column
worked out as if the lines before it were already indented; lines left out
stay as they are, blank ones among them unless BLANK-LINES. :NONE when MODE
has no rules for indenting.")
  (:method (mode text syntax start end &optional blank-lines)
    (declare (ignore mode text syntax start end blank-lines))
    :none))

(defgeneric mode-code-blocks (mode buffer start end &optional wait)
  (:documentation "The stretches of BUFFER, in MODE, holding code in a language of its own (a
note's source blocks) that reach the lines from the one holding octet START to
the one holding END: a list in order of (FROM TO CODE-MODE), the code's lines
beginning at octet FROM and ending before octet TO, where the line after the
last begins, CODE-MODE the name of the major mode that edits the language.
Code in a language no mode edits is left out. NIL, as for most modes, when
there is none. With WAIT, a reading of BUFFER that is behind its text is
waited for; without, what it has not read yet is left out.")
  (:method (mode buffer start end &optional wait)
    (declare (ignore mode buffer start end wait))
    nil))

(defgeneric mode-line-extra (mode buffer)
  (:documentation "Extra text MODE shows in the mode line for BUFFER (the CSV column at point,
for example), or NIL.")
  (:method (mode buffer) (declare (ignore mode buffer)) nil))

(defun mode-precedence (mode)
  "The names of the registered modes MODE is made from, most specific first,
MODE's own first: MODE a major mode, or the name of one (none for a name of
no class). Worked out once for each class while the modes stay as they are
\(*MODE-PRECEDENCE*), the list then shared: the caller does not change it."
  (let ((class (if (symbolp mode) (find-class mode nil) (class-of mode))))
    (when class
      (multiple-value-bind (known found) (gethash class *mode-precedence*)
        (if found
            known
            (progn
              (unless (sb-mop:class-finalized-p class) (sb-mop:finalize-inheritance class))
              (setf (gethash class *mode-precedence*)
                    (loop for c in (sb-mop:class-precedence-list class)
                          for name = (class-name c)
                          when (find-mode name) collect name))))))))

(defun names-mode-p (given name)
  "True when GIVEN, a name written in a setting, stands for the major mode
called NAME: a symbol from any package or a string, with or without -mode,
upper or lower case, so that org, org-mode and \"org-mode\" all name
org-mode. NIL and T name no mode."
  (or (eq given name)
      (and (or (stringp given) (and (symbolp given) given (not (eq given t))))
           (let* ((written (string given)) (mode (symbol-name name)) (n (length written)))
             (or (string-equal written mode)
                 (and (= (length mode) (+ n 5))
                      (string-equal written mode :end2 n)
                      (string-equal "-mode" mode :start2 n)))))))

(defun mode-setting (mode settings)
  "What SETTINGS says of major mode MODE (an instance, or a mode's name), as
two values: the value and T; NIL and NIL when it says nothing of MODE or the
modes MODE is made from. The nearest mode decides: what is said of org-mode
counts before what is said of text-mode, which Org is made from. SETTINGS is a
list whose entries are (NAME . VALUE) or a bare NAME, which means T; a NAME is
matched as NAMES-MODE-P has it, and the first entry for a mode counts. Linear
in the modes MODE is made from times the entries (MODE-PRECEDENCE)."
  (when settings
    (dolist (name (and mode (mode-precedence mode)))
      (dolist (entry settings)
        (when (names-mode-p (if (consp entry) (car entry) entry) name)
          (return-from mode-setting (values (if (consp entry) (cdr entry) t) t))))))
  (values nil nil))

(defun mode-value (mode settings global &optional defaults)
  "The value of a setting chosen by major mode that MODE (an instance, or a
mode's name) has: what SETTINGS says of it or the nearest mode it is made from
\(MODE-SETTING), else what DEFAULTS, a list of the same kind, says; else
GLOBAL."
  (multiple-value-bind (value found) (mode-setting mode settings)
    (if found
        value
        (multiple-value-bind (value found) (mode-setting mode defaults)
          (if found value global)))))

(defun buffer-setting (buffer key settings global &optional defaults)
  "BUFFER's value of a setting it may choose for itself: its own, the
buffer-local KEY, when it has one; else what its major mode has (MODE-VALUE of
SETTINGS, GLOBAL and DEFAULTS)."
  (let ((own (tuatara.buffer:buffer-local buffer key '%unset)))
    (if (eq own '%unset)
        (mode-value (buffer-major-mode buffer) settings global defaults)
        own)))

(defun mode-modal-class (mode)
  "The modal class MODE gives its buffers: the nearest modal class set along
its inheritance, :editing when none is. Worked out once a mode, until a mode is
defined again."
  (flet ((worked-out ()
           (or (loop for name in (mode-precedence mode)
                     thereis (mode-info-modal-class (find-mode name)))
               :editing)))
    (let ((info (find-mode (if (symbolp mode) mode (class-name (class-of mode))))))
      (if info
          (or (mode-info-known-modal-class info)
              (setf (mode-info-known-modal-class info) (worked-out)))
          (worked-out)))))

;;; Buffers and modes

(defvar *fundamental* nil "The shared FUNDAMENTAL-MODE instance of buffers that have no mode yet.")

(defun buffer-major-mode (buffer)
  "The major mode instance of BUFFER; FUNDAMENTAL-MODE when it has none yet."
  (or (tuatara.buffer:buffer-local buffer :major-mode)
      *fundamental*
      (setf *fundamental* (make-instance 'fundamental-mode))))

(defun add-mode-hook (mode function)
  "Call FUNCTION with the buffer whenever a buffer enters MODE or a mode derived from it."
  (pushnew function (mode-info-hooks (require-mode mode))))

(defun set-major-mode (buffer name)
  "Switch BUFFER to major mode NAME: leave the old mode, install the new mode's
keymap and name, call MODE-ENTER, then run the hooks of NAME and its ancestors,
the root's first. Returns the new mode instance."
  (let ((old (tuatara.buffer:buffer-local buffer :major-mode))
        (info (require-mode name)))
    (when old (mode-exit old buffer))
    (let ((mode (make-instance name)))
      (setf (tuatara.buffer:buffer-local buffer :major-mode) mode
            (tuatara.buffer:buffer-local buffer :keymap) (mode-info-keymap info)
            (tuatara.command:buffer-mode-name buffer) (mode-info-lighter info))
      (mode-enter mode buffer)
      (dolist (ancestor (reverse (mode-precedence mode)))
        (dolist (hook (reverse (mode-info-hooks (find-mode ancestor))))
          (funcall hook buffer)))
      mode)))

(defun switch-major-mode (buffer name)
  "Switch BUFFER to major mode NAME as the mode's command does (SET-MAJOR-MODE),
and return the new mode instance. Refuses, changing nothing, when BUFFER is in
a mode only for the buffers other commands make (:INTERACTIVE NIL in
DEFINE-MAJOR-MODE), as a directory list or a help text is: in another mode it
would lose its keys."
  (let ((info (find-mode (type-of (buffer-major-mode buffer)))))
    (when (and info (not (mode-info-interactive info)))
      (refuse "This buffer stays in ~a: ~(~a~) is for files and other text" (mode-info-lighter info) name)))
  (set-major-mode buffer name))

(defun find-or-make-buffer (name &key mode made)
  "The buffer called NAME; when there is none, a new one, in the major MODE
when given, MADE (a function of the buffer) called on it to set it up."
  (or (tuatara.buffer:find-buffer name)
      (let ((buffer (tuatara.buffer:make-buffer name)))
        (when mode (set-major-mode buffer mode))
        (when made (funcall made buffer))
        buffer)))

(defun shebang-interpreter (line)
  "The interpreter named by LINE if it is a #! line (#!/usr/bin/env python3
gives \"python3\"), else NIL. After env, its options, the value of -u and -C,
and settings NAME=VALUE are passed over (#!/usr/bin/env -u HOME LANG=C python3
gives \"python3\")."
  (when (and (> (length line) 2) (string= "#!" line :end2 2))
    (let* ((words (tuatara.text:split-words (subseq line 2) '(#\Space #\Tab)))
           (program (first words)))
      (when program
        (let ((base (tuatara.io:native-file-name program)))
          (if (and (string= base "env") (second words))
              (let ((next (loop for word in (rest words)
                                and skip = nil then (member word '("-u" "-C" "--unset" "--chdir") :test #'string=)
                                unless (or skip (char= (char word 0) #\-) (find #\= word))
                                  return word)))
                (and next (tuatara.io:native-file-name next)))
              base))))))

(defun extension-mode (type)
  "The mode extension TYPE selects: as it is written, else in any case."
  (or (gethash type *auto-mode-extensions*)
      (gethash (string-downcase type) *auto-mode-extensions*)
      (loop for extension being the hash-keys of *auto-mode-extensions* using (hash-value mode)
            when (string-equal extension type) return mode)))

(defun mode-for-file (path &optional first-line)
  "The major mode for a file at PATH whose first line is FIRST-LINE: by exact
file name, then path pattern, then extension (as it is written, else in any
case), then #! interpreter (with a trailing version number removed, so
python3.12 finds python), else FUNDAMENTAL-MODE."
  (let* ((name (tuatara.io:native-file-name path))
         (dot (position #\. name :from-end t))
         (type (and dot (plusp dot) (< (1+ dot) (length name)) (subseq name (1+ dot)))))
    ;; an encrypted file has the mode of what it holds: notes.org.gpg, Org
    (when (and type (string-equal type "gpg") (> (length name) 4))
      (return-from mode-for-file
        (mode-for-file (subseq (tuatara.io:native path) 0 (- (length (tuatara.io:native path)) 4)) first-line)))
    (or (gethash name *auto-mode-file-names*)
        (loop with native = (tuatara.io:native path)
              for (nil mode scanner) in *auto-mode-patterns*
              when (cl-ppcre:scan scanner native) return mode)
        (and type (extension-mode type))
        (let ((interpreter (and first-line (shebang-interpreter first-line))))
          (and interpreter
               (or (gethash interpreter *auto-mode-interpreters*)
                   (gethash (string-right-trim "0123456789." interpreter) *auto-mode-interpreters*))))
        'fundamental-mode)))

(defun mode-largest-file (name)
  "The most octets a file opened in major mode NAME by itself may have, or NIL
for no limit (DEFINE-MAJOR-MODE's LARGEST-FILE)."
  (let* ((info (find-mode name))
         (largest (and info (mode-info-largest info))))
    (if (and largest (symbolp largest)) (symbol-value largest) largest)))

(defun mode-for-size (name octets)
  "Major mode NAME, or for a file of OCTETS too large for it (MODE-LARGEST-FILE)
the nearest of its parents that takes a file that large."
  (loop for mode = name then (mode-info-parent (find-mode mode))
        for largest = (and mode (mode-largest-file mode))
        while mode
        when (or (null largest) (<= octets largest)) return mode
        finally (return 'fundamental-mode)))

(defun mode-for-octets (path octets)
  "The major mode for a file at PATH that begins with OCTETS: MODE-FOR-FILE,
given as first line the one OCTETS begin with."
  (mode-for-file path (tuatara.text:octets-first-line octets)))

(defun set-auto-mode (buffer)
  "Give BUFFER the major mode its file name and first line call for, or one
of that mode's parents when the file is too large for it (MODE-FOR-SIZE),
saying so."
  (let* ((path (tuatara.buffer:buffer-file buffer))
         (rope (tuatara.buffer:buffer-text buffer))
         (end (min (tuatara.text:rope-octet-length rope) 512))
         (wanted (if path
                     (mode-for-octets path (tuatara.text:rope-octets rope :start 0 :end end))
                     'fundamental-mode))
         (mode (mode-for-size wanted (tuatara.text:rope-octet-length rope))))
    (unless (eq mode wanted)
      (tuatara.command:message "~a is larger than ~(~a~) opens (~a): opened in ~(~a~)"
                               (tuatara.buffer:buffer-name buffer) wanted
                               (tuatara.text:octets-words (mode-largest-file wanted)) mode))
    (set-major-mode buffer mode)))
