;;;; lisp/editing/toggles.lisp --- Display toggles: ways of showing text, switched on and off one way.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Soft wrap, the line at the fill column, centred text, the highlighted line,
;;;; line numbers and the characters that draw nothing shown as their codes
;;;; (defined here, on in a file opened safely) are each made by
;;;; define-display-toggle, and so behave alike: on in a buffer as it chose for
;;;; itself, else as the list for its major mode says, else as the setting for
;;;; every buffer says; a command for the buffer and global- the same for every
;;;; buffer, which say "Soft wrap on" and "Soft wrap off in every buffer"; and a
;;;; word in the mode line for those that move the text about (Wrap, Centred).
;;;; Each way of showing is read afresh whenever a window is drawn, so a change
;;;; shows at once.

(in-package #:tuatara.defaults)

(define-record (display-toggle (:constructor make-display-toggle (name label key lookup global modes values word never
                                                                switched))
                              (:copier nil) (:predicate nil))
  "A way of showing text made by define-display-toggle. It holds its NAME and
the LABEL its messages begin with. KEY is the buffer-local key a buffer's own
choice is kept under. LOOKUP is its function of a buffer. GLOBAL and MODES are
the names of its global setting and of its modes list. VALUES are the values
it takes when on, each (VALUE WORD), WORD words or a function of the buffer,
or NIL for every buffer, that returns them. WORD is what the mode line shows
while it is on, or NIL for none. NEVER, NIL or a list (FUNCTION WHERE) as
define-display-toggle's UNLESS, says where it cannot work. SWITCHED, NIL or a
function, is called with the buffer once it is switched there, or with NIL
once it is switched for every buffer."
  (name nil :documentation "The name of TOGGLE.")
  (label nil :documentation "The label the messages of TOGGLE begin with.")
  (key nil :documentation "The buffer-local key a buffer's own choice of TOGGLE is kept under.")
  (lookup nil :documentation "The function of a buffer that gives its choice of TOGGLE.")
  (global nil :documentation "The name of the global setting of TOGGLE.")
  (modes nil :documentation "The name of the list of modes TOGGLE is on in.")
  (values nil
          :documentation "The values TOGGLE takes when on, each (VALUE WORD), or WORDS or a function of the buffer, or
NIL for every buffer, that returns them.")
  (word nil :documentation "What the mode line shows while TOGGLE is on, NIL for nothing.")
  (never nil :documentation "Where TOGGLE cannot work: NIL, or a list (FUNCTION WHERE).")
  (switched nil :documentation "NIL, or the function called with the buffer TOGGLE is switched in, NIL for
every buffer."))

(defvar *display-toggles* '()
  "Every way of showing text define-display-toggle has made, as
DISPLAY-TOGGLEs, the last made first.")

(defun find-display-toggle (name)
  "The display toggle called NAME (a DISPLAY-TOGGLE); an error when there is none."
  (or (find name *display-toggles* :key #'display-toggle-name)
      (refuse "No display toggle called ~(~a~)." name)))

(defun switched-by-count (on)
  "Whether a command that switches something on or off leaves it on, ON
saying whether it is on now: with no count, the other way round; with a
count, on when the count is positive, off when it is zero or less."
  (let ((argument (prefix-argument)))
    (cond ((null argument) (not on))
          ((and (integerp argument) (<= argument 0)) nil)
          (t t))))

(defun choose-display (buffer name value)
  "Make VALUE (NIL for off) BUFFER's own choice for the display toggle called
NAME, which counts before what its major mode and every buffer are set to."
  (setf (tuatara.buffer:buffer-local buffer (display-toggle-key (find-display-toggle name))) value))

(defun set-display (name value &key everywhere)
  "Set the display toggle called NAME to VALUE (NIL for off) for the current
buffer, or with EVERYWHERE for every buffer (its global setting, which buffers
that chose for themselves and the modes its list names keep out of), and say
so in one form for every toggle: Soft wrap on, Line numbers relative, Soft
wrap off in every buffer. Every frame shows the change."
  (let* ((toggle (find-display-toggle name))
         (never (display-toggle-never toggle)))
    (let ((where (and never value (not everywhere) (funcall (first never) (current-buffer)))))
      (when where
        (refuse "~a does not work ~a." (display-toggle-label toggle) (if (stringp where) where (second never)))))
    (if everywhere
        (set-setting (display-toggle-global toggle) value)
        (choose-display (current-buffer) name value))
    (when (display-toggle-switched toggle)
      (funcall (display-toggle-switched toggle) (and (not everywhere) (current-buffer))))
    ;; the frames not worked in show it too
    (incf *display-generation*)
    (message "~a ~a~:[~; in every buffer~]" (display-toggle-label toggle)
             (display-toggle-words toggle value (and (not everywhere) (current-buffer)))
             everywhere)))

(defun display-toggle-words (toggle value buffer)
  "What TOGGLE, a DISPLAY-TOGGLE, set to VALUE is said to do in BUFFER, or in
every buffer when BUFFER is NIL: off for NIL, else the word its VALUES give
VALUE, or what their function returns for BUFFER; on when they give none."
  (let ((word (and value (second (assoc value (display-toggle-values toggle))))))
    (cond ((null value) "off")
          ((null word) "on")
          ((stringp word) word)
          (t (funcall word buffer)))))

(defun switch-display (name &key value everywhere)
  "Switch the display toggle called NAME for the current buffer, or with
EVERYWHERE for every buffer, and say so (SET-DISPLAY): to VALUE, or the
toggle's first value, when it is not that now, else off; with a count, to it
when the count is positive, off when it is zero or less."
  (let* ((toggle (find-display-toggle name))
         (value (or value (first (first (display-toggle-values toggle)))))
         (now (if everywhere
                  (symbol-value (display-toggle-global toggle))
                  (funcall (display-toggle-lookup toggle) (current-buffer)))))
    (set-display name (and (switched-by-count (if (eq value t) now (eq now value))) value)
                 :everywhere everywhere)))

(defun display-toggles-mode-line (editor buffer)
  "Mode line function: the words of the display toggles on in BUFFER that
have one, as Wrap while its long lines wrap and Centred while its text is
centred."
  (declare (ignore editor))
  (let ((words (loop for toggle in *display-toggles*
                     when (and (display-toggle-word toggle) (funcall (display-toggle-lookup toggle) buffer))
                       collect (display-toggle-word toggle))))
    (and words (format nil "~{~a~^  ~}" words))))

(defun install-display-toggles ()
  "Show the words of the display toggles on in a buffer in its mode line."
  (pushnew 'display-toggles-mode-line *mode-line-functions*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun filled-docstring (control &rest arguments)
    "CONTROL formatted with ARGUMENTS, as FORMAT does, its words filled into
lines of at most 78 columns (TUATARA.DISPLAY:FILL-WORDS), as a docstring is
written."
    (format nil "~{~a~^~%~}"
            (tuatara.display:fill-words
             (tuatara.text:split-words (apply #'format nil control arguments) '(#\Space #\Newline)) 78)))

  (defun modes-docstring (what example global command default-modes values-doc)
    "The docstring of the modes list of a display toggle that WHAT describes:
EXAMPLE a list of modes, GLOBAL the name of its global setting, COMMAND the
name of its command, DEFAULT-MODES the modes counting when a mode has no
entry, and VALUES-DOC the list of values that ends it."
    (format nil "~a~%~a"
            (filled-docstring "Major modes whose buffers ~a, or not: a list of (MODE . VALUE), MODE a major ~
                               mode's name, with or without -mode, for example ~a. A mode counts for the modes ~
                               made from it, the nearest one listed deciding; it says more than ~a, and a ~
                               buffer's own \\[~(~a~)] more than either.~@[ Without an entry for a mode, these ~
                               count: ~{~(~s~)~^, ~}.~] VALUE is one of these."
                              what example global command default-modes)
            values-doc)))

(defmacro define-display-toggle (name label doc &key command lookup global default global-doc what example
                                                     (values '((t "on"))) values-doc mode-line unless where
                                                     default-modes switched)
  "Define NAME, a way of showing a buffer's text that is switched on and off:
LOOKUP, a function of a buffer (the current one unless given) true where it is
on, or the value it takes there of VALUES: the buffer's own choice, made with
COMMAND; else what *NAME-MODES*, a list of (MODE . VALUE), says of its major
mode or the nearest mode that mode is made from (MODE-SETTING); else
DEFAULT-MODES, a list of (MODE . VALUE) of the same kind, for modes the list
leaves out; else GLOBAL, the setting for every buffer, DEFAULT unless the init
file sets it (its docstring GLOBAL-DOC, or one made from WHAT). Never where
UNLESS, a list (FUNCTION WHERE), says so of the buffer, WHERE saying where in
words unless FUNCTION returns words of its own; at VALUE (its first value unless given), where WHERE, a list (FUNCTION
WHERE VALUE), says so of a buffer that made no choice of its own, whatever its
major mode and GLOBAL say. COMMAND, documented by DOC, switches it for the
current buffer, and global-COMMAND for every buffer (SWITCH-DISPLAY); each says
LABEL and what it did. WHAT says in a few words what it does, as \"wrap long
lines at a word's edge\", and EXAMPLE gives an example of the list of modes, for
the documentation. VALUES, each (VALUE WORD), are what it is when on, the first
the one COMMAND switches to; one, T and on, unless given. VALUES-DOC, when there
are others, lists what each does, a line \"- VALUE: what it does.\" for NIL and
each, for the documentation of both settings. WORD is said after LABEL once it
is set: words, or the name of a function of the buffer (NIL when set for every
buffer) that returns them, where what it does differs from buffer to buffer.
MODE-LINE is the word the mode line shows while it is on, or NIL for none.
SWITCHED, a function's name, is called with the buffer switched (NIL: all).
Defined by a package (its Lisp package uses TUATARA), GLOBAL and *NAME-MODES*
are settings of the package, as DEFINE-PACKAGE-SETTING makes them, so NAME and
GLOBAL begin with the package's name."
  (check-type doc string "a docstring for the command")
  (let* ((package-p (member (find-package '#:tuatara) (package-use-list *package*)))
         (modes (intern (format nil "*~a-MODES*" (symbol-name name))))
         (modes (if package-p (tuatara.packages:claim-package-setting (symbol-name modes) *package*) modes))
         (global (if package-p (tuatara.packages:claim-package-setting (symbol-name global) *package*) global))
         (setting (if package-p 'tuatara.packages:define-package-setting 'define-setting))
         (global-command (intern (format nil "GLOBAL-~a" (symbol-name command))))
         (key (intern (symbol-name name) :keyword))
         (valued (not (equal values '((t "on")))))
         (what-capital (concatenate 'string (string-upcase (subseq what 0 1)) (subseq what 1)))
         (count-doc "with a count, on when it is positive, off when it is zero or less.")
         (values-doc (cond (values-doc)
                           (valued (error "~a takes values but gives no VALUES-DOC" name))
                           (t (format nil "- t: ~a.~%- nil: not." what)))))
    `(progn
       (,setting ,global ,default
         ,(format nil "~a~%~a"
                  (or global-doc
                      (filled-docstring "Whether to ~a, in every buffer (~:[nil~;t~] unless set); a buffer's own ~
                                         \\[~(~a~)], and the list for its major mode in ~a, say otherwise for it. ~
                                         Set it in the init file; \\[~(~a~)] switches it while the editor runs."
                                        what default command modes global-command))
                  values-doc)
         :values ,(if valued `(member nil ,@(mapcar #'first values)) 'boolean))
       (,setting ,modes '()
         ,(modes-docstring what example global command default-modes values-doc)
         :values (list-of (cons symbol ,(if valued `(member nil ,@(mapcar #'first values)) 'boolean))))
       (defun ,lookup (&optional (buffer (current-buffer)))
         ,(filled-docstring "True when BUFFER (the current buffer unless given) is set to ~a, as it chose for ~
                             itself with \\[~(~a~)], ~@[else ~a, ~]else as ~a says of its major mode, else as ~a says~
                             ~@[; the value is then ~{~(~s~)~^ or ~}~].~@[ Never ~a.~]"
                  what command (second where) modes global (and valued (mapcar #'first values)) (second unless))
         (and ,@(when unless `((not (,(first unless) buffer))))
              ,(if where
                   `(if (and (eq (tuatara.buffer:buffer-local buffer ,key '%unset) '%unset) (,(first where) buffer))
                        ',(if (cddr where) (third where) (first (first values)))
                        (buffer-setting buffer ,key (setting-in-force ',modes) ,global ,default-modes))
                   `(buffer-setting buffer ,key (setting-in-force ',modes) ,global ,default-modes))))
       (define-command ,command (:cursors :once)
         ,(filled-docstring "~a The buffer keeps its choice whatever ~a and ~a say; ~a" doc modes global count-doc)
         (switch-display ',name))
       (define-command ,global-command (:cursors :once)
         ,(filled-docstring "~a, in every buffer, or stop, while the editor runs (~a in the init file keeps ~
                             it); a buffer that chose with \\[~(~a~)], and the modes ~a names, keep theirs; ~a"
                            what-capital global command modes count-doc)
         (switch-display ',name :everywhere t))
       (setf *display-toggles*
             (cons (make-display-toggle ',name ,label ,key ',lookup ',global ',modes ',values ,mode-line ',unless
                                        ',switched)
                   (remove ',name *display-toggles* :key #'display-toggle-name)))
       ',name)))

;;; The characters that draw nothing, shown as their codes

(define-setting *invisible-characters-when-safe* t
  "Whether a file opened safely (\\[find-file-safely]) shows the characters that
draw nothing as their codes (<FEFF>, <200B>), unless the buffer chose
otherwise with \\[invisible-characters-mode].
- t: show them (the standard).
- nil: leave those buffers to *INVISIBLE-CHARACTERS-MODES* and
  *GLOBAL-INVISIBLE-CHARACTERS-MODE*, as any other."
  :values boolean)

(defun invisible-characters-safe-p (buffer)
  "True when BUFFER shows the characters that draw nothing as their codes for
being opened safely: it is, and *INVISIBLE-CHARACTERS-WHEN-SAFE* says so."
  (and *invisible-characters-when-safe* (tuatara.io:safe-visit-p buffer)))

(define-display-toggle invisible-characters "Invisible characters"
  "Show the characters that draw nothing in the current buffer as their
codes, or stop: the byte-order mark as <FEFF>, a zero-width space as <200B>,
the soft hyphen, the joiners, the word joiner, the marks that set the
direction text is drawn in and the tags the same way, in the
:invisible-character face, each taking the columns its code takes. The
cursor stands on the code's first column while point is on the character,
and the text itself is not changed: selecting, copying and deleting work on
the character as ever. The mode line says Invisible while it is on."
  :command invisible-characters-mode :lookup invisible-characters-p
  :global *global-invisible-characters-mode*
  :what "show the characters that draw nothing as their codes, <FEFF> for the byte-order mark"
  :example "'((text-mode . t) (csv-mode . t))"
  :mode-line "Invisible"
  :where (invisible-characters-safe-p "always in a file opened safely (*invisible-characters-when-safe*)"))

(defmethod tuatara.display:host-invisible-characters-p ((host defaults-host) buffer)
  "True when BUFFER shows the characters that draw nothing as their codes
\(\\[invisible-characters-mode])."
  (invisible-characters-p buffer))

;;; Right-to-left text, shown in the order it is read

(define-setting *text-direction-when-safe* nil
  "Whether a file opened safely (\\[find-file-safely]) shows right-to-left text
in the order it is read, unless the buffer chose otherwise with
\\[text-direction-mode].
- t: show it in the order it is read.
- nil: show it in the order it is stored (the standard)."
  :values boolean)

(defun text-direction-as-stored-p (buffer)
  "True when BUFFER shows its text in the order stored unless it chose
otherwise: it was opened safely and *TEXT-DIRECTION-WHEN-SAFE* is NIL, or the
editor is shown in a terminal that turns right-to-left text round itself
\(Konsole, mlterm), which then shows the stored order as it is read."
  (or (and (not *text-direction-when-safe*) (tuatara.io:safe-visit-p buffer))
      (let ((editor tuatara.command:*editor*))
        (and editor (tuatara.frontend:frontend-reorders-text-p (tuatara.command:editor-frontend editor))))))

(define-display-toggle text-direction "Text direction"
  "Show the lines of the current buffer that hold right-to-left text
\(Hebrew, Arabic and the others) in the order they are read, or each line's
characters in the order they are stored. In the order read, the runs
written from right to left are turned round, numbers among them still read
from left to right and brackets mirrored, and a line whose first letter is
written from right to left begins at the window's right edge. The text
itself is not changed: \\[forward-char] and \\[backward-char] go through it in
the order it is stored, so that the cursor may step from one end of a run to
the other, and a region may show in two pieces. The characters that set the
direction text is drawn in are shown as a ? set apart in the
:invisible-character face, or as their codes (<202E>) while
\\[invisible-characters-mode] is on. A file opened safely shows its text in
the order stored unless *TEXT-DIRECTION-WHEN-SAFE* says otherwise, and so does
a terminal that turns such text round itself (Konsole, mlterm), where the
terminal then shows it in the order read. Arabic letters are joined: in a
terminal by sending it the forms that join them, so that the terminal's own
selection with the mouse copies what is drawn (those forms, in the order
shown), while Tuatara's own copying and killing give the text as stored. A
stretch of a line too long to work out whole, beyond an embedding or
override, or far into the line, is shown in the order stored, its
right-to-left letters in the :stored-order face."
  :command text-direction-mode :lookup text-direction-p
  :global *global-text-direction-mode* :default :auto
  :global-doc "How lines holding right-to-left text are shown in buffers that
have not chosen, and whose major mode *TEXT-DIRECTION-MODES* says nothing of.
Set it in the init file; \\[text-direction-mode] still chooses for one buffer,
and \\[global-text-direction-mode] switches it while the editor runs."
  :what "show right-to-left text in the order it is read"
  :example "'((org-mode . :right-to-left) (csv-mode . nil))"
  :values ((:auto "in the order read") (:right-to-left "right to left") (:left-to-right "left to right"))
  :values-doc "- :auto: the order they are read, each line from left to right or
  from right to left as its first letter is written (the standard).
- :right-to-left: the order they are read, every line from right to left,
  whatever its first letter.
- :left-to-right: the order they are read, every line from left to right,
  whatever its first letter.
- nil: the characters in the order they are stored."
  :where (text-direction-as-stored-p
          "in the order stored in a file opened safely (*text-direction-when-safe*) or in a
           terminal that turns text round itself"
          nil))

(defmethod tuatara.display:host-text-direction ((host defaults-host) buffer)
  "How BUFFER's lines holding right-to-left text are shown
\(\\[text-direction-mode]): NIL, :AUTO, :RIGHT-TO-LEFT or :LEFT-TO-RIGHT."
  (text-direction-p buffer))
