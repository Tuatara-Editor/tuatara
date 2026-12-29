;;;; src/runtime/host.lisp --- The host: what the core asks of what is loaded on it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Some answers the code asking cannot have, because they live in what is
;;;; loaded after it. Two kinds: the lower core asks the upper (the runtime,
;;;; which knows no editor, has an editor woken, a job tied to the frame it
;;;; was begun in, a failure said in the echo area); and the core asks the
;;;; features loaded on it (how wide a tab is in a buffer, what C-h after a
;;;; prefix key shows, whether a file may be written where it is). Each such
;;;; question is a generic function named HOST-..., in the package of the code
;;;; that asks it, whose first argument is the host, *HOST*; its method on
;;;; HOST, in its DEFGENERIC, is the answer of the code that asks, so that
;;;; every question has one from the moment it is defined. The command loop
;;;; answers more as EDITOR-HOST, made the host once it is loaded, and the
;;;; defaults as DEFAULTS-HOST, made from EDITOR-HOST, each answer a method
;;;; beside what it comes from.
;;;;
;;;; The names say what kind of question each is: HOST-SAY-... says something
;;;; to the person (a failure, a file written); HOST-SHOW-... shows a buffer
;;;; (*Help*, *Backtrace*); HOST-...-STARTED and HOST-...-MADE tell the host of
;;;; something that began; a verb does what it says (HOST-WAKE, HOST-VISIT-FILE,
;;;; HOST-TAKE-IN-JOB); and the others are answers, a noun or a predicate
;;;; (HOST-TAB-WIDTH, HOST-COMMAND-REFUSAL, HOST-TRUSTED-TEXT-P).

(in-package #:tuatara.runtime)

(defclass host () ()
  (:documentation "What is loaded on the core, as the code that asks the HOST-... generic
functions sees it: its methods are the answers of the code asking, those of its
subclasses (the command loop's EDITOR-HOST, the defaults' DEFAULTS-HOST) the
answers of what is loaded after it."))

(defvar *host* (make-instance 'host)
  "What is loaded on the core, which the core asks what only that knows
\(HOST): the command loop's once it is loaded, the defaults' once they are.")

(defgeneric host-waits-briefly-p (host)
  (:documentation "True on a thread that never waits long for a lock held by
another, the editor's own: a wait of a tenth of a second at most, then a
refusal that says so. Without a command loop, none.")
  (:method ((host host))
    nil))

(defvar *work-carried* nil
  "What the work of this thread is part of, as HOST-WORK-HERE gave it where the
thread was made (MAKE-GUARDED-THREAD), or where the tasks it runs were handed
out (RUN-TASKS); NIL on a thread kept for all work and on the editor's own.")

(defgeneric host-work-here (host)
  (:documentation "What the work done here is part of, for a thread made here to
carry (*WORK-CARRIED*): in an editor the frame it is done in and whether it is
anyone's, so that what the thread says or hands on is that frame's too. NIL when
it is part of nothing. Without a command loop, what this thread carries.")
  (:method ((host host))
    *work-carried*))

(defgeneric host-wake (host &optional buffers ranges)
  (:documentation "Have the editor running look again at what work on other threads has for it
\(a parse finished, a report made, words checked), called on such a thread;
nothing on the editor's own thread, which looks before it waits. BUFFERS, a
list, are those the work may have changed the look of, text and mode line;
with RANGES, a list of (START . END), only what those octets of them show.
NIL when it changed none by itself: what the editor then does with it, as
adding a report to a text, shows as any change does. T, as when it is not
given, for work that may show in any buffer. Without a command loop, there is
no editor to wake.")
  (:method ((host host) &optional (buffers t) ranges)
    (declare (ignore buffers ranges))
    nil))
