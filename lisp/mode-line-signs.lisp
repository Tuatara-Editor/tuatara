;;;; lisp/mode-line-signs.lisp --- The signs of work and state before [-] in the mode line.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each sign of work stands for one kind of it: P for the buffer's jobs, U
;;;; and S for the directories kept read being read and searched, D for a
;;;; daemon. A sign is lit while its work goes on, U and S also for a moment
;;;; after it began or ended (NOTE-SIGN-WORK), else faint, in a colour a little off the
;;;; mode line's ground that follows the theme. After them the signs of state,
;;;; L for a language server and T for a syntax tree, are there only while
;;;; what they stand for serves the buffer, or failed it.

(in-package #:tuatara.defaults)

(defparameter *sign-lit-seconds* 1/2
  "The least time a sign of the mode line stays lit once its work begins or
ends, so that work done in a moment is seen too.")

(defvar *signs-lit-until* (make-hash-table :test 'eq :synchronized t)
  "For each sign of the mode line, the internal real time it stays lit until.")

(sb-ext:defglobal **sign-fader** (list nil)
  "True in its car while a thread waits to wake the frontend once the signs
lit last are to be drawn faint (NOTE-SIGN-WORK): one at most, however many
signs are lit meanwhile.")

(defun note-sign-work (sign &optional editor)
  "Record that the work SIGN (a keyword: :indexing, :searching) shows began or
ended now, from any thread, so that its sign is lit for *SIGN-LIT-SECONDS*
however quick the work; wake EDITOR, when given, to show it lit now and
again once the moment is over, to show it faint, a question in the minibuffer
open or not. One thread at most waits for that moment, for every sign lit."
  (setf (gethash sign *signs-lit-until*) (tuatara.runtime:deadline-in *sign-lit-seconds*))
  (when editor
    (wake-editor editor)
    (when (null (sb-ext:compare-and-swap (car **sign-fader**) nil t))
      (tuatara.runtime:make-guarded-thread
       (lambda ()
         (flet ((left ()
                  (let ((latest 0))
                    (sb-ext:with-locked-hash-table (*signs-lit-until*)
                      (maphash (lambda (sign until) (declare (ignore sign)) (setf latest (max latest until)))
                               *signs-lit-until*))
                    (tuatara.runtime:seconds-left latest))))
           ;; until the last sign lit is due to fade, however often they were lit again
           (loop
             (let ((left (left)))
               (when (plusp left) (sleep left)))
             (wake-editor editor)
             (setf (car **sign-fader**) nil)
             ;; one lit as this one let go waits on here, unless another thread took it
             (unless (and (plusp (left)) (null (sb-ext:compare-and-swap (car **sign-fader**) nil t)))
               (return)))))
       :name "tuatara sign fading" :kept t))))

(defparameter *sign-idle-fraction* 1/6
  "How far the mode line's signs before [-], while their work is not going on,
stand from its ground towards its text: 0 the ground itself, unseen, 1 the
text's colour.")

(sb-ext:defglobal **sign-colours-generation** nil
  "The face generation (TUATARA.DISPLAY:*FACE-GENERATION*) the idle sign's
colour was last worked out for (FOLLOW-MODE-LINE-COLOURS).")

(defun follow-mode-line-colours ()
  "Give :mode-line-sign-idle a colour a little off the mode line's ground
\(*SIGN-IDLE-FRACTION* towards its text), from the mode line's colours as the
theme in force has them, so that any theme, or a mode line you coloured, gets
a sign that matches. Left alone when you set the face yourself, under a theme
without colours, or where the mode line's colours are not known. Worked out
again only once the faces have changed."
  (unless (or (eql **sign-colours-generation** tuatara.display:*face-generation*)
              (assoc :mode-line-sign-idle tuatara.display:*user-face-settings*)
              (let ((theme (tuatara.display:find-theme tuatara.display:*current-theme*)))
                (and theme (tuatara.display:theme-colourless theme))))
    (let* ((reverse (tuatara.display:face-attribute :mode-line :reverse))
           (fg (or (tuatara.display:face-attribute :mode-line :fg) (tuatara.display:face-attribute :default :fg)))
           (bg (or (tuatara.display:face-attribute :mode-line :bg) (tuatara.display:face-attribute :default :bg)))
           (ground (tuatara.display:colour-hex (if reverse fg bg)))
           (ink (tuatara.display:colour-hex (if reverse bg fg))))
      (when (and ground ink)
        (let ((colour (tuatara.display:mix-colours ground ink *sign-idle-fraction*)))
          (unless (equal colour (tuatara.display:face-attribute :mode-line-sign-idle :fg))
            (tuatara.display:set-face-attributes :mode-line-sign-idle :fg colour :dim nil))))))
  (setf **sign-colours-generation** tuatara.display:*face-generation*))

(defun sign-lit-p (sign working)
  "True while SIGN, a keyword naming a sign of the mode line, is to be lit:
while WORKING, and for *SIGN-LIT-SECONDS* after its work last began or ended
\(NOTE-SIGN-WORK)."
  (or working (not (tuatara.runtime:deadline-passed-p (gethash sign *signs-lit-until* 0)))))

(defun mode-line-sign (indicator working)
  "The part of the mode line for INDICATOR, a sign before [-]: lit in
:mode-line-sign while WORKING, else faint in :mode-line-sign-idle; NIL with
no indicator."
  (when (and indicator (plusp (length indicator)))
    (if working
        (list indicator :mode-line-sign)
        (progn (follow-mode-line-colours)
               (list indicator :mode-line-sign-idle)))))

(define-setting *language-server-indicator* "L"
  "What the mode line shows after the signs of work (P, U, S and D) while a
language server serves the buffer: one started for its language and project,
and ready. It is there only then, in :mode-line-state, and in
:mode-line-state-failed once the server that served the buffer has died, so
that a failure never looks like no server at all. Work a server does for the
buffer shows in P.
- \"L\": L (for language server), which any font has (the standard).
- any other text: that text.
- nil: nothing."
  :values (or (member nil) string))

(define-setting *syntax-tree-indicator* "T"
  "What the mode line shows after *LANGUAGE-SERVER-INDICATOR* while the
buffer's text is parsed by its tree-sitter grammar into a syntax tree, which
colours it and moves by its structure. It is there only then, in
:mode-line-state, and in :mode-line-state-failed once the grammar has gone
wrong on the text (it crashed, hung or failed), so that a failure never looks
like no grammar at all.
- \"T\": T (for tree), which any font has (the standard).
- any other text: that text.
- nil: nothing."
  :values (or (member nil) string))

(defvar *language-server-state-functions* '()
  "Functions of a buffer telling how language servers serve it, for the mode
line's *LANGUAGE-SERVER-INDICATOR*: :READY while one serves it, :FAILED once
the one that served it died, NIL when they have nothing to say. The first
that says something is taken.")

(defun state-sign (indicator state)
  "The part of the mode line for INDICATOR, a sign of state after the signs of
work: in :mode-line-state when STATE is :READY, in :mode-line-state-failed
when it is :FAILED; NIL when STATE is NIL or there is no indicator."
  (when (and indicator state (plusp (length indicator)))
    (list indicator (if (eq state :failed) :mode-line-state-failed :mode-line-state))))

(defun language-server-mode-line (editor buffer)
  "The mode line's sign of a language server for BUFFER,
*LANGUAGE-SERVER-INDICATOR*, as *LANGUAGE-SERVER-STATE-FUNCTIONS* tell it
\(STATE-SIGN); NIL when none serves it nor failed it."
  (declare (ignore editor))
  (and *language-server-indicator* buffer
       (state-sign *language-server-indicator*
                   (loop for function in *language-server-state-functions* thereis (funcall function buffer)))))

(defun syntax-tree-mode-line (editor buffer)
  "The mode line's sign of a syntax tree for BUFFER, *SYNTAX-TREE-INDICATOR*,
as TUATARA.SYNTAX:PARSE-STATE tells it (STATE-SIGN); NIL when its text is not
parsed and no grammar went wrong on it."
  (declare (ignore editor))
  (and *syntax-tree-indicator* buffer (state-sign *syntax-tree-indicator* (tuatara.syntax:parse-state buffer))))

(defun signs-tick (editor)
  "Tick function: while a sign of the mode line is lit, the seconds until the
next is to be drawn faint again, for the editor to look again then; NIL when
none is lit."
  (declare (ignore editor))
  (let ((now (get-internal-real-time)) (soonest nil))
    (sb-ext:with-locked-hash-table (*signs-lit-until*)
      (maphash (lambda (sign until)
                 (declare (ignore sign))
                 (when (> until now)
                   (let ((seconds (/ (- until now) internal-time-units-per-second)))
                     (setf soonest (if soonest (min soonest seconds) seconds)))))
               *signs-lit-until*))
    soonest))

(defun mode-line-signs (editor buffer)
  "Mode line function, before [-]: the sign of work for BUFFER
\(PROCESSING-MODE-LINE), then while directories are kept read the signs of
their reading (INDEXING-MODE-LINE) and of their searching
\(SEARCHING-MODE-LINE), and the sign of a daemon (DAEMON-MODE-LINE), side by
side, PUSD; after them the signs of state, a language server's
\(LANGUAGE-SERVER-MODE-LINE) and a syntax tree's (SYNTAX-TREE-MODE-LINE), LT.
Each NIL leaves its sign out. Each reads only what is kept already."
  (remove nil (list (processing-mode-line editor buffer)
                    (indexing-mode-line editor buffer)
                    (searching-mode-line editor buffer)
                    (daemon-mode-line editor buffer)
                    (language-server-mode-line editor buffer)
                    (syntax-tree-mode-line editor buffer))))

(defun install-mode-line-signs ()
  "Show the signs of work before [-] in every mode line (MODE-LINE-SIGNS),
each faded once its work is over (SIGNS-TICK)."
  (pushnew 'signs-tick *tick-functions*)
  (pushnew 'mode-line-signs *mode-line-lead-functions*))
