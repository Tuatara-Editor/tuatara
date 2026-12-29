;;;; src/syntax/helper.lisp --- Speaking to the program that parses, shut in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Grammars are not run in the editor: tuatara-syntax-helper, built beside
;;;; them (syntax/helper.c), loads them and holds the syntax trees, shut in as
;;;; programs decoding files are (src/io/sandbox.lisp), and the editor asks it
;;;; over a local socket for what it wants to know of a tree. One such helper
;;;; parses the files of projects you trust; each other file or buffer has one
;;;; of its own, so that its text, whatever it sets going in a grammar,
;;;; reaches nothing of any other; one more loads the grammars and compiles
;;;; their rules, and is never given text. Without the sandbox none is started
;;;; for text outside the projects you trust. A helper that ends, or does not
;;;; answer in time, is ended and its trees are gone; the next that is needed
;;;; is started afresh.
;;;;
;;;; A call is made of messages as syntax/helper.c says, over a connection of
;;;; its own (CALL), with foreign memory for what is sent and what comes back,
;;;; kept from one call to the next. The editor's end of each connection never
;;;; waits: the whole of a call, the request written, the text its parse asks
;;;; for given, and the reply read, has one deadline, past which the helper is
;;;; ended. A parse asks for its text over its own connection, while it runs;
;;;; anything else it asks ends it, as does a reply that cannot be right.

(in-package #:tuatara.syntax)

(defvar *grammar-directories* '()
  "Directories searched in order for the program that parses and the
grammars; when empty, grammars/ beside the program, then the source tree's
build/grammars/.")

(defun user-grammar-directory ()
  "The directory of the grammars you add yourself: tuatara/grammars/ in your
data directory ($XDG_DATA_HOME, ~/.local/share/ unless set), each NAME.so with
its rules in rules/, indents/, textobjects/, injections/, locals/ and tags/
beside it, as Tuatara's own syntax/ has them. Grammars are never loaded from it:
turned on, one is copied into USER-GRAMMAR-STORE."
  (merge-pathnames "tuatara/grammars/" (tuatara.io:data-home)))

(sb-ext:defglobal **store-refused** nil
  "Why the directory of grammars you added and turned on cannot be used, in
words, or NIL (USER-GRAMMAR-STORE).")

(sb-ext:defglobal **directories-found** nil
  "What GRAMMAR-DIRECTORIES last found, (WHAT-IT-DEPENDS-ON . DIRECTORIES).")

(sb-ext:defglobal **no-helper-program** nil
  "What was found of the program that parses when it was last looked for and none
could be used: (STALE AGAIN . SETTINGS), STALE the path of one of another protocol
or NIL when there was none, AGAIN when to look again (*HELPER-LOOK-AGAIN*, a
deadline), SETTINGS the values of what says where it is looked for,
as they were (HELPER-PROGRAM-MISSING-P); NIL when one was found, or none looked for.")

(defun store-refused-why ()
  "Why the directory of grammars you added and turned on cannot be used, in
words, as USER-GRAMMAR-STORE last found; NIL when it can."
  **store-refused**)

(defun grammar-store-directory (&key make)
  "The directory USER-GRAMMAR-STORE keeps grammars in, whether or not it is
there or may be used. With MAKE, the state directory it is in is made if needed."
  (merge-pathnames "grammar-store/" (tuatara.io:state-directory :name-only (not make))))

(defun user-grammar-store (&key make)
  "The directory the grammars you added and turned on are kept in, as they were
turned on: grammar-store/ in Tuatara's state directory, for you alone. The
program running grammars loads them from here. Made only when MAKE is true, as
a grammar is turned on, so that looking for grammars writes nothing. NIL, with
why in **STORE-REFUSED**, when what is there is a link, no directory, or
someone else's, or when there is none and MAKE is false; a directory of yours
others may read or write is made yours alone."
  (let* ((directory (grammar-store-directory :make make))
         (name (string-right-trim "/" (uiop:native-namestring directory)))
         (stamp (tuatara.io:path-stamp name :follow nil :failure nil)))
    (when (and (null stamp) (not make))
      (return-from user-grammar-store nil))
    (unless stamp
      (setf **directories-found** nil)
      (handler-case (tuatara.io:make-directory name #o700) (tuatara.io:file-system-error () nil))
      (setf stamp (tuatara.io:path-stamp name :follow nil :failure nil)))
    (let ((why (cond ((null stamp) "it cannot be made")
                     ((not (eq (tuatara.io:stamp-kind stamp) :directory)) "it is a link or no directory")
                     ((/= (tuatara.io:stamp-uid stamp) (sb-posix:getuid)) "it is someone else's")
                     ((not (or (= (logand (tuatara.io:stamp-mode stamp) #o777) #o700)
                               (handler-case (tuatara.io:set-path-mode name #o700)
                                 (tuatara.io:file-system-error () nil))))
                      "it cannot be made yours alone"))))
      (setf **store-refused** (and why (format nil "~a: ~a" name why)))
      (and (not why) directory))))

(defun own-grammar-directories ()
  "The directories of Tuatara's own grammars and the program that runs them:
*GRAMMAR-DIRECTORIES* when set, else grammars/ beside the program, then the
source tree's build/grammars/."
  (or *grammar-directories* (tuatara.runtime:resource-directories "grammars/" "build/grammars/")))

(defun grammar-directories (&key fresh)
  "The directories searched, in order, for the program that parses and the
grammars: Tuatara's own (OWN-GRAMMAR-DIRECTORIES), then the copies of the
grammars you added and turned on (USER-GRAMMAR-STORE), never taken in place
of one of Tuatara's. Looked for again with FRESH, which has the program that
parses looked for again too, as a helper is started or a grammar turned on, or
when the settings and environment variables they come from change, or the
store is made; else the same list as before, found without touching the
file system."
  (when fresh (setf **no-helper-program** nil))
  (let ((found **directories-found**)
        (depends (list *grammar-directories* tuatara-user:*state-directory* tuatara.runtime:*source-tree*
                       (tuatara.runtime:own-variable "XDG_STATE_HOME") (tuatara.runtime:own-variable "HOME"))))
    (if (and found (not fresh) (equal (car found) depends))
        (cdr found)
        (let* ((own (own-grammar-directories))
               (store (user-grammar-store))
               (directories (if (or (null store) (member store own :test #'equal)) own (append own (list store)))))
          (setf **directories-found** (cons depends directories))
          directories))))

(defun foreign-string (pointer &optional length)
  "The UTF-8 text of LENGTH octets at the foreign POINTER, as a string; without
LENGTH, the octets up to the first zero."
  (tuatara.text:lenient-string (sap-octets pointer length)))

(defvar *syntax-helper-memory* (* 4 1024 1024 1024)
  "The octets of memory each program parsing for the editor (its syntax
helper, which runs the grammars) may take, 4 GB; NIL for no limit. A
helper that runs out stops its parses, as a parse over its budget is
stopped (*SYNTAX-MEMORY-LIMIT*).")

(defvar *syntax-helper-wait* 2
  "The seconds a program parsing for the editor (its syntax helper) may take
to answer, over the time a parse may take: one that takes longer, a grammar's
code looping in it, is ended, and another started when it is next needed.")

(defconstant +quick-answer-wait+ 1/4
  "The seconds the editor waits, as you type and move, for the program parsing
to answer what it answers at once (an edit told to a tree, a step through
it): one that hangs is ended then, and holds the editor no longer.")

(defgeneric host-trusted-text-p (host buffer)
  (:documentation "True when BUFFER's text may be parsed by the helper parsing the files of
projects you trust; on the core's own host, never: each buffer then has a
helper of its own.")
  (:method ((host tuatara.runtime:host) buffer)
    (declare (ignore buffer))
    nil))

(define-setting *syntax-helper-unconfined* nil
  "Whether the grammars run, where there is no sandbox, for the files of
projects you trust, in a program of their own that is not shut in.
Files outside those projects are never parsed without the sandbox, whatever
this says.
- t: they run, for those projects.
- nil: without the sandbox no text is parsed (the standard)."
  :values boolean)

(defgeneric host-say-helper-refused (host trusted)
  (:documentation "Say, once, that text is not parsed because there is no sandbox: TRUSTED true
when the text is that of a project you trust (see *SYNTAX-HELPER-UNCONFINED*).")
  (:method ((host tuatara.runtime:host) trusted)
    (declare (ignore trusted))
    nil))

(defvar *syntax-helpers-most* 16
  "The most programs parsing for the editor that buffers have of their own at
once: past them, the one used longest ago is ended, its buffer's text parsed
again, in one of its own, when it is next shown or edited.")

(defparameter *syntax-helper-processes* 4096
  "The processes and threads a program parsing for the editor may have: one
for each parser it holds, and its own.")

(defparameter *helper-program* "tuatara-syntax-helper"
  "The name of the program that parses for the editor, beside the grammars.")

(defconstant +top-bit+ #x80000000
  "The bit a request of the helper's own has set in its number.")

;;; Operations, as syntax/helper.c numbers them

(defconstant +op-grammar+ 1 "Load a grammar by its name: its version and its symbols.")
(defconstant +op-parser+ 2 "Make a parser for a grammar loaded.")
(defconstant +op-parser-delete+ 3 "Let go of a parser.")
(defconstant +op-parse+ 4 "Parse with a parser, from an old tree or none, within a time and a budget: a tree.")
(defconstant +op-cancel+ 5 "Stop one parse of a parser, known by its number, on the first connection; no reply.")
(defconstant +op-copy+ 7 "Copy a tree.")
(defconstant +op-tree-delete+ 8 "Let go of a tree.")
(defconstant +op-query+ 9 "Compile a query of a grammar from its source: its captures and patterns, or where it fails.")
(defconstant +op-query-delete+ 10 "Let go of a query.")
(defconstant +op-disable+ 11 "Leave one pattern of a query out of its matches from now on.")
(defconstant +op-matches+ 12 "The matches of a query in a tree between two octets.")
(defconstant +op-ancestry+ 13 "The nodes of a tree that hold a stretch of it.")
(defconstant +op-select+ 14 "The node of a tree to select from a stretch, by how it is asked: found, start and end.")
(defconstant +op-children+ 15 "The children of a symbol's node holding a stretch of a tree, some of them.")
(defconstant +op-has-error+ 16 "Whether a tree holds a syntax error.")
(defconstant +op-reset+ 17 "Make a parser forget a parse it was stopped in; refused while it parses.")
(defconstant +op-memory+ 18 "The memory the helper holds, whether it gave some back, and how much it has left.")
(defconstant +op-connect+ 19 "Hand the helper another connection, on the first one; no reply.")
(defconstant +op-parse-ranges+ 20 "Parse the texts in other languages within a tree, each in its ranges, with matches.")
(defconstant +op-matches-many+ 21 "The matches of several queries in their trees at once.")
(defconstant +op-children-many+ 22 "The children of several nodes at once, as +OP-CHILDREN+ gives them.")
(defconstant +op-edits+ 23 "Tell a tree, or a copy of it, of edits made to its text.")
(defconstant +op-version+ 24 "Never asked: the first message of a helper, written as it starts, giving its protocol.")
(defconstant +op-read+ 64 "Asked by the helper of the editor while it parses: the octets of the text from one on.")

(defconstant +status-too-large+ 2
  "The status of a reply that would be larger than +REPLY-MOST+: nothing is given.")

(defconstant +status-too-many+ 3
  "The status of a reply that would give more matches than were asked for:
nothing is given.")

(defconstant +status-partial+ 4
  "The status of a reply giving matches that are not all there are: more
were under way at once than the helper follows.")

(defconstant +helper-protocol+ 6
  "The number of what the helper's requests and replies hold, as
syntax/helper.c numbers it (PROTOCOL): it goes up by one with every change to
one of them, in both. A helper giving another is not used.")

;;; A helper

(define-record (helper (:constructor %make-helper (process fd directories kind)) (:copier nil))
  "A program parsing for the editor. It holds its PROCESS, file descriptor (FD)
its first connection (over which the others are handed to it, and parses are
stopped), the grammar DIRECTORIES it was given, and its KIND. :OWN parses one
buffer's text, :SHARED parses the files of projects you trust, and :RULES
loads the grammars and compiles their rules, never given any text.
FAULTED holds the names of the grammars that crashed in it, or in the helpers
before it for the same buffer. IDLE holds its connections no call uses now,
CONNECTIONS all it has. WRITE-LOCK is held while the first connection is
written to, and while IDLE and CONNECTIONS change. QUERIES holds the numbers
of the queries it has been given. LATE-READERS counts the replies come late
read on now (+LATE-READERS-MOST+ at most). ALIVE is set until it ends, ENDED
says what ended it, USED when it was last asked something. PROGRAM is the
path it was started from, and CHECKED true once it is known to give
+HELPER-PROTOCOL+."
  (process nil :read-only t :documentation "The helper's process.")
  (fd -1 :type fixnum :read-only t :documentation "The helper's first connection.")
  (directories '() :read-only t :documentation "The grammar directories the helper was given.")
  (kind :own :read-only t :documentation "What the helper is for: :OWN, :SHARED or :RULES.")
  (faulted '() :documentation "The names of the grammars that crashed in the
helper, or in those before it for its buffer.")
  (parsing (list 0) :documentation "How many parses run in the helper now, in a cons for atomic counting.")
  (kept nil :documentation "True while the helper is in use for work that must not
lose it (an export), never ended for room.")
  (buffer nil :documentation "The buffer whose text the helper parses, for one of its own.")
  (idle '() :documentation "The helper's connections no call uses now.")
  (connections '() :documentation "Every connection to the helper.")
  (write-lock (sb-thread:make-mutex :name "syntax helper") :read-only t
              :documentation "Held while the first connection is written to,
and the connections change.")
  (queries (make-hash-table :synchronized t) :read-only t
           :documentation "The numbers of the queries the helper has been given.")
  (late-readers (list 0) :documentation "How many replies come late are read on now, in a cons for atomic
counting.")
  (alive t :documentation "True until the helper ends.")
  (ended nil :documentation "What ended the helper: :CRASHED, :HUNG, :SLOW (honest
work past its time), :BROKEN (a reply that cannot be right), :STALE (another
protocol, HELPER-PROTOCOL-CHECKED-P) or :STOPPED; NIL while it runs.")
  (used (get-internal-real-time) :documentation "When the helper was last asked something, in internal time units.")
  (program nil :documentation "The path of the helper's program, when it was started from one.")
  (checked t :documentation "True once the helper is known to give +HELPER-PROTOCOL+
\(HELPER-PROTOCOL-CHECKED-P); NIL from its start until its first reply."))

(defun helper-shared-p (helper)
  "True when HELPER parses the files of projects you trust."
  (eq (helper-kind helper) :shared))

(defmethod print-object ((helper helper) stream)
  (print-unreadable-object (helper stream :type t :identity t)
    (format stream "~(~a~)~:[ ended~;~]" (helper-kind helper) (helper-alive helper))))

(defconstant +late-readers-most+ 2
  "The most replies come late a helper's connections are kept open for at
once: one more ends the helper, as one that does not answer.")

(sb-ext:defglobal **helpers** '()
  "Every helper running.")

(sb-ext:defglobal **helpers-lock** (sb-thread:make-mutex :name "syntax helpers")
  "Held while **HELPERS** and the shared helpers are changed, and while a
buffer's own helper is set or taken from it.")

(sb-ext:defglobal **kept-helpers** '()
  "The helpers kept for all to use, the one parsing the files of projects you
trust and the one compiling rules, for the list of grammar directories they
load from, as ((KIND . DIRECTORIES) . HELPER).")

;;; Calls: a connection to a helper, used by one thread at a time

(defconstant +read-size+ 65536
  "The most octets a parse is given at a time.")

(define-record (call (:constructor %make-call (helper fd)) (:copier nil))
  "A connection to HELPER over the socket open as file descriptor (FD), used
by one call at a time. OUT is foreign memory the request is written in (its
header first), OUT-SIZE octets of it used of OUT-ROOM. IN is where the
reply's body is put, IN-SIZE octets of IN-ROOM. HEADER is where a message's
header is read. TEXT is where the text a parse reads is given from. STATUS is
what the reply's header said, :DEAD when the helper ended first. OPEN is true
while a request is out and its reply not read whole, as when reading it was
cut short: such a connection is closed when given back, never used again; or
a function, when the reply came late and is to be read on (CALL-SEND's
LATE), which reads it when the connection is given back."
  (helper nil :read-only t :documentation "The helper the connection is to.")
  (fd -1 :type fixnum :read-only t :documentation "The connection's socket.")
  (out (null-pointer) :type sb-sys:system-area-pointer :documentation "Foreign memory the request is written in.")
  (out-size 0 :type fixnum :documentation "The octets of the request written.")
  (out-room 0 :type fixnum :documentation "The octets there is room for in the request.")
  (in (null-pointer) :type sb-sys:system-area-pointer :documentation "Foreign memory the reply's body is put in.")
  (in-size 0 :type fixnum :documentation "The octets of the reply's body.")
  (in-room 0 :type fixnum :documentation "The octets there is room for in the reply.")
  (header (null-pointer) :type sb-sys:system-area-pointer
          :documentation "Foreign memory a message's header is read into.")
  (text (null-pointer) :type sb-sys:system-area-pointer
        :documentation "Foreign memory the text a parse reads is given through.")
  (status nil :documentation "How the request went: its reply's third number, or :DEAD.")
  (open nil :documentation "True while the connection's request is out and its reply not read whole; a
function reading on a reply come late."))

(defun send-descriptor (fd descriptor)
  "Ask the helper over its first connection file descriptor (FD) to take the
socket DESCRIPTOR as a new connection (+OP-CONNECT+); NIL when it cannot be
sent."
  (sb-alien:with-alien ((header (array (sb-alien:unsigned 32) 3)))
    (let ((h (sb-alien:alien-sap header)))
      (setf (sb-sys:sap-ref-32 h 0) 0 (sb-sys:sap-ref-32 h 4) 0 (sb-sys:sap-ref-32 h 8) +op-connect+)
      (= 12 (send-with-descriptors fd h 12 (list descriptor))))))

(defun take-call (helper)
  "A connection to HELPER no other call uses, made when none is idle; NIL
when HELPER has ended or no connection can be made."
  (or (sb-thread:with-mutex ((helper-write-lock helper))
        (and (helper-alive helper) (pop (helper-idle helper))))
      (and (helper-alive helper)
           (multiple-value-bind (mine theirs)
               (tuatara.runtime:ignoring-errors-reported ("making a connection to the syntax helper") (socket-pair))
             (when mine
               (let ((sent (sb-thread:with-mutex ((helper-write-lock helper))
                             (and (helper-alive helper) (send-descriptor (helper-fd helper) theirs)))))
                 (sb-posix:close theirs)
                 (if (not sent)
                     (progn (sb-posix:close mine) nil)
                     (make-call helper mine))))))))

(defun make-call (helper fd)
  "A connection to HELPER over the socket open as file descriptor (FD), one of
its connections."
  (let ((call (%make-call helper fd)))
    (multiple-value-bind (out room) (foreign-grow (null-pointer) 0 4096)
      (setf (call-out call) out (call-out-room call) room))
    (multiple-value-bind (in room) (foreign-grow (null-pointer) 0 4096)
      (setf (call-in call) in (call-in-room call) room))
    (setf (call-header call) (foreign-grow (null-pointer) 0 16)
          (call-text call) (foreign-grow (null-pointer) 0 (+ 12 +read-size+)))
    (sb-thread:with-mutex ((helper-write-lock helper))
      (push call (helper-connections helper)))
    call))

(defun close-call (call)
  "Close the connection CALL and let go of its memory."
  (tuatara.runtime:ignoring-errors-reported ("closing a connection to the syntax helper")
    (sb-posix:close (call-fd call)))
  (dolist (sap (list (call-out call) (call-in call) (call-header call) (call-text call)))
    (foreign-free sap)))

(defconstant +kept-room+ (* 1024 1024)
  "The most octets of memory a connection keeps for its requests and replies
between calls: more, taken for a large one, is let go.")

(defun give-back-call (call)
  "Keep the connection CALL to be used again, its memory for requests and
replies no more than +KEPT-ROOM+, or close it when its helper has ended or
the reply to its request was not read whole (CALL-OPEN). A reply come late,
to be read on, is read first on a thread of its own, which gives CALL back
after."
  (when (functionp (call-open call))
    (return-from give-back-call (read-late-reply call)))
  (when (> (call-in-room call) +kept-room+)
    (foreign-free (call-in call))
    (multiple-value-bind (in room) (foreign-grow (null-pointer) 0 4096)
      (setf (call-in call) in (call-in-room call) room (call-in-size call) 0)))
  (when (> (call-out-room call) +kept-room+)
    (foreign-free (call-out call))
    (multiple-value-bind (out room) (foreign-grow (null-pointer) 0 4096)
      (setf (call-out call) out (call-out-room call) room (call-out-size call) 0)))
  (let ((helper (call-helper call)))
    (when (sb-thread:with-mutex ((helper-write-lock helper))
            (if (and (helper-alive helper) (not (call-open call)))
                (progn (push call (helper-idle helper)) nil)
                (progn (setf (helper-connections helper) (remove call (helper-connections helper))) t)))
      (close-call call))))

(defun read-late-reply (call)
  "Read on, in a thread of its own, the reply come late to CALL's request
\(CALL-OPEN, a function then), and give CALL back after. A helper no thread
can be made for is ended, as one that did not answer."
  (let* ((read-on (call-open call))
         (carried (helper-settings-carrier))
         (helper (call-helper call))
         ;; taken by the thread or by the fallback below, never both: one of them gives CALL back
         (claim (list nil)))
    (flet ((give-back ()
             (sb-ext:atomic-decf (car (helper-late-readers helper)))
             (give-back-call call)))
      (unless (tuatara.runtime:ignoring-errors-reported ("reading a late reply of the syntax helper")
                (tuatara.runtime:make-guarded-thread
                 (lambda ()
                   (unless (sb-ext:compare-and-swap (car claim) nil :thread)
                     (unwind-protect
                          (catch 'reply-malformed
                            (funcall carried read-on))
                       (give-back))))
                 :name "syntax helper's late reply"))
        (unless (sb-ext:compare-and-swap (car claim) nil :here)
          (setf (call-open call) t)
          (end-helper helper :hung)
          (give-back))))))

(defun call-room (call octets)
  "Make room in CALL's request for OCTETS more."
  (when (> (+ (call-out-size call) octets) (call-out-room call))
    (multiple-value-bind (out room) (foreign-grow (call-out call) (call-out-room call) (+ (call-out-size call) octets))
      (setf (call-out call) out (call-out-room call) room))))

(defun call-begin (call op)
  "Start in CALL a request asking OP."
  (setf (call-out-size call) 12
        (sb-sys:sap-ref-32 (call-out call) 8) op)
  call)

(defun call-number (call value octets)
  "Add VALUE to CALL's request as a number of OCTETS octets, 4 or 8, a negative
one as two's complement. An error, nothing added, when it does not fit in
them: an offset in a text larger than the parsing program reads is refused,
never cut to its low bits."
  (unless (tuatara.text:fits-octets-p value octets)
    (error "~d does not fit in ~d octets" value octets))
  (call-room call octets)
  (let ((sap (call-out call)) (at (call-out-size call)))
    (ecase octets
      (4 (setf (sb-sys:sap-ref-32 sap at) (ldb (byte 32 0) value)))
      (8 (setf (sb-sys:sap-ref-64 sap at) (ldb (byte 64 0) value)))))
  (incf (call-out-size call) octets)
  call)

(declaim (inline call-u32 call-u64))
(defun call-u32 (call value)
  "Add the 32-bit number VALUE to CALL's request (CALL-NUMBER)."
  (call-number call value 4))

(defun call-u64 (call value)
  "Add the 64-bit number VALUE to CALL's request (CALL-NUMBER)."
  (call-number call value 8))

(defun call-octets (call octets &key pad)
  "Add OCTETS (an octet vector) to CALL's request, with PAD, made up to a
multiple of four octets."
  (let* ((n (length octets)) (total (if pad (* 4 (ceiling n 4)) n)))
    (call-room call total)
    (sb-sys:with-pinned-objects (octets)
      (sb-kernel:system-area-ub8-copy (sb-sys:vector-sap octets) 0 (call-out call) (call-out-size call) n))
    (loop for i from n below total do (setf (sb-sys:sap-ref-8 (call-out call) (+ (call-out-size call) i)) 0))
    (incf (call-out-size call) total)
    call))

(defun reply-overrun (call)
  "End the helper of CALL, whose reply cannot be right, and leave the
WITH-CALL that CALL belongs to, which gives NIL."
  (reply-malformed (call-helper call))
  (throw 'reply-malformed nil))

(declaim (inline reply-has))
(defun reply-has (call at size)
  "Check that CALL's reply holds SIZE octets from octet AT (REPLY-OVERRUN)."
  (unless (and (<= 0 at) (<= 0 size) (<= (+ at size) (call-in-size call)))
    (reply-overrun call)))

(defun reply-u32 (call i)
  "The I-th 32-bit number of CALL's reply."
  (reply-has call (* 4 i) 4)
  (sb-sys:sap-ref-32 (call-in call) (* 4 i)))

(defun reply-u32-at (call at)
  "The 32-bit number of CALL's reply at octet AT."
  (reply-has call at 4)
  (sb-sys:sap-ref-32 (call-in call) at))

(defun reply-i64-at (call at)
  "The signed 64-bit number of CALL's reply at octet AT."
  (reply-has call at 8)
  (sb-sys:signed-sap-ref-64 (call-in call) at))

(defun reply-count (call at each)
  "The 32-bit number of CALL's reply at octet AT, a count of things that take
at least EACH octets each after it: more than the reply could hold ends the
helper (REPLY-OVERRUN)."
  (let ((count (reply-u32-at call at)))
    (reply-has call (+ at 4) (* count each))
    count))

(defun reply-string (call at length)
  "The text of LENGTH octets of CALL's reply from octet AT."
  (reply-has call at length)
  (foreign-string (sb-sys:sap+ (call-in call) at) length))

(define-record (parse-input (:constructor make-parse-input
                                         (rope &optional (end (tuatara.text:rope-octet-length rope)) (number 0)
                                                                          (size end)))
                           (:copier nil))
  "The text a parse reads: ROPE, up to octet END (the end of the last range of
it read, for text in another language), by the parser NUMBER (0 for those
parsing text in other languages), SIZE octets of text in all. FAILED is set
when reading it went wrong, and the parse is then thrown away; OVER when it
asked for its text more times over than a parse does (READ-BACK-MOST), and
was given no more of it."
  (rope nil :read-only t :documentation "The rope being parsed.")
  (end 0 :type fixnum :read-only t :documentation "The octet the parse reads no further than.")
  (number 0 :type fixnum :read-only t :documentation "The number of the parser reading the text.")
  (size 0 :type fixnum :read-only t :documentation "The octets of text the parse is of, in all.")
  (given 0 :type fixnum :documentation "The octets of text given to the parse so far.")
  (failed nil :documentation "True when reading the text went wrong.")
  (over nil :documentation "True when the parse asked for more of its text than it may have."))

(setf (documentation 'make-parse-input 'function) "A PARSE-INPUT reading ROPE up to END (its end
unless given) by the parser NUMBER.")

(defparameter *read-back-times* 64
  "How many times over a parse may read its text: a grammar reads text again
as it tries one way of reading it and then another, nested brackets most.")

(defparameter *read-back-more* (* 16 1024 1024)
  "The octets a parse may read besides *READ-BACK-TIMES* its text.")

(defun read-back-most (input)
  "The most octets of text a parse of INPUT may be given in all, past which
it is given no more, and given up as too slow: its time is held by its
deadline, this is for a parse that would read without end."
  (+ (* *read-back-times* (parse-input-size input)) *read-back-more*))

(defconstant +reply-most+ (* 256 1024 1024)
  "The most octets a helper's reply may hold.")

(defun give-text (call input id byte deadline)
  "Answer the helper's asking, numbered ID, for the text from octet BYTE on of
INPUT, which the parse asked on CALL reads: up to +READ-SIZE+ octets of it,
none past its end, by DEADLINE; as TRANSFER says."
  (let ((out (call-text call)) (size 0))
    (tuatara.runtime:handling-errors-reported ("giving the syntax helper text from octet ~d" byte)
        (let* ((rope (parse-input-rope input))
               (total (min (parse-input-end input) (tuatara.text:rope-octet-length rope))))
          (when (and (< byte total) (not (parse-input-over input)))
            (setf size (tuatara.text:rope-copy-to-sap rope byte (min total (+ byte +read-size+))
                                                      (sb-sys:sap+ out 12)))))
      (serious-condition ()
        (setf (parse-input-failed input) t size 0)))
    (setf (sb-sys:sap-ref-32 out 0) size (sb-sys:sap-ref-32 out 4) id (sb-sys:sap-ref-32 out 8) 0)
    (incf (parse-input-given input) size)
    (foreign-transfer (call-fd call) out (+ 12 size) :write deadline)))

(defun op-reply-most (op)
  "The most octets a reply to a request asking OP may hold. Asked for every
request, so nothing is made."
  (case op
    ((#.+op-has-error+ #.+op-copy+ #.+op-parser+ #.+op-edits+) 4)
    (#.+op-parse+ 8)
    (#.+op-select+ 12)
    ;; a grammar's node types, names of a few hundred octets at most
    (#.+op-grammar+ (* 16 1024 1024))
    (#.+op-memory+ 24)
    (#.+op-ancestry+ (* 20 4096))
    (#.+op-children+ (+ 4 (* 8 4096)))
    ((#.+op-parser-delete+ #.+op-tree-delete+ #.+op-reset+ #.+op-disable+ #.+op-query-delete+) 0)
    (t +reply-most+)))

(defun call-send (call &key seconds cancel input most (late :hung))
  "Send CALL's request and wait for its reply: its status (0 when it went
well, a number when not, :DEAD when the helper ended first). The helper is
ended when the whole call, its request, the text its parse asks for and its
reply, takes more than SECONDS (*SYNTAX-HELPER-WAIT* unless given), or its
reply is longer than MOST octets (unless given, the most for what it asked,
OP-REPLY-MOST); ended as LATE when late (:HUNG unless given: :SLOW for work
that may honestly take that long). With LATE :DROP, for a reply no one needs,
the helper is not ended for being late, the connection is closed and :LATE
given. LATE may instead be a function of CALL, for a request that asks no
text: the helper is then not ended for being late, and :LATE is given. Its
reply, when it comes within *SYNTAX-HELPER-WAIT* more seconds, is read on a
thread of its own once CALL is given back, and when it went well the function
is called with CALL holding it, and may ask more on CALL; a helper that does
not answer by then, or with +LATE-READERS-MOST+ replies come late read on
already, is ended as :HUNG. A reply is taken in as it comes, the room for it
growing with what came, not with what its header says. CANCEL, a function of
no arguments, is called now and then while waiting, to say a parse is to stop;
INPUT is the text a parse reads (a PARSE-INPUT), given as it asks."
  (let* ((helper (call-helper call))
         (sap (call-out call))
         (deadline (tuatara.runtime:deadline-in (or seconds *syntax-helper-wait*)))
         (most (min +reply-most+ (or most (op-reply-most (sb-sys:sap-ref-32 (call-out call) 8))))))
    (setf (sb-sys:sap-ref-32 sap 0) (- (call-out-size call) 12)
          (sb-sys:sap-ref-32 sap 4) 1
          (helper-used helper) (get-internal-real-time)
          (call-open call) t)
    (case (foreign-transfer (call-fd call) sap (call-out-size call) :write deadline)
      ;; a request not sent whole is never answered: the connection is closed when given back
      (:late (if (or (functionp late) (eq late :drop))
                 (setf (call-status call) :late)
                 (progn (end-helper helper late) (setf (call-status call) :dead))))
      (:ended (end-helper helper :crashed) (setf (call-status call) :dead))
      (t (call-reply call deadline most :cancel cancel :input input :late late)))))

(defun read-on-later (call most function header-got body-got)
  "Have the reply come late to CALL's request read on once CALL is given back
\(READ-LATE-REPLY), from HEADER-GOT octets of its header and BODY-GOT of its
body, and FUNCTION called with CALL when it went well, MOST as CALL-SEND
says; NIL when the helper has +LATE-READERS-MOST+ replies read on already."
  (let ((readers (helper-late-readers (call-helper call))))
    (if (>= (sb-ext:atomic-incf (car readers)) +late-readers-most+)
        (progn (sb-ext:atomic-decf (car readers)) nil)
        (setf (call-open call)
              (lambda ()
                (setf (call-open call) t)
                (when (eql 0 (call-reply call (tuatara.runtime:deadline-in *syntax-helper-wait*) most
                                         :header-got header-got :body-got body-got))
                  (funcall function call)))))))

(defun answer-text-asked (call input id size status deadline)
  "Answer the request for text the parse running on CALL's connection makes,
its header's SIZE, ID and STATUS read: the text it asks for, of INPUT, is
given (GIVE-TEXT) by DEADLINE. :BROKEN when it is no such request, or asks
for text past the end INPUT reads; else :LATE or :ENDED as FOREIGN-TRANSFER
gives them, or what giving the text gave."
  (if (not (and input (= size 8) (= status +op-read+)
                (= id (logior +top-bit+ (parse-input-number input)))))
      :broken
      (let ((result (foreign-transfer (call-fd call) (call-in call) 8 :read deadline)))
        (if (member result '(:late :ended))
            result
            (let ((number (sb-sys:sap-ref-32 (call-in call) 0))
                  (byte (sb-sys:sap-ref-32 (call-in call) 4)))
              (cond ((not (and (= number (parse-input-number input))
                               (<= byte (min (parse-input-end input)
                                             (tuatara.text:rope-octet-length (parse-input-rope input))))))
                     :broken)
                    (t
                     ;; past what a parse reads: no more text, its end taken as the text's
                     (when (> (parse-input-given input) (read-back-most input))
                       (setf (parse-input-over input) t))
                     (give-text call input id byte deadline))))))))

(defun call-reply (call deadline most &key cancel input (late :hung) (header-got 0) (body-got 0))
  "Wait for the reply to CALL's request, sent whole, by DEADLINE: as
CALL-SEND says, MOST, CANCEL, INPUT and LATE as there. HEADER-GOT and
BODY-GOT are the octets of the reply's header and body read before, when a
reply read late is read on."
  (let ((helper (call-helper call))
        (fd (call-fd call))
        (header (call-header call)))
    (labels ((dead (why)
               (end-helper helper why)
               (return-from call-reply (setf (call-status call) :dead)))
             (dropped ()
               ;; the connection, its reply not read whole (CALL-OPEN), is closed when given back
               (return-from call-reply (setf (call-status call) :late)))
             (late (header-got body-got)
               (cond ((eq late :drop) (dropped))
                     ((not (functionp late)) (dead late))
                     ((read-on-later call most late header-got body-got)
                      (return-from call-reply (setf (call-status call) :late)))
                     (t (dead :hung))))
             (moved (result)
               (case result
                 (:late (if (eq late :drop) (dropped) (dead (if (functionp late) :hung late))))
                 (:ended (dead :crashed)))))
      (loop
        (cond ((not (helper-alive helper)) (return (setf (call-status call) :dead)))
              ((and (zerop header-got) (tuatara.runtime:deadline-passed-p deadline)) (late 0 0))
              ;; woken every few milliseconds only to ask CANCEL; a helper ended shuts the connection
              ((and (zerop header-got)
                    (zerop (poll-fd fd +pollin+ (min (if cancel 5 1000) (milliseconds-left deadline)))))
               (when cancel (funcall cancel)))
              (t
               (multiple-value-bind (result done)
                   (foreign-transfer fd (sb-sys:sap+ header header-got) (- 12 header-got) :read deadline)
                 (case result
                   (:late (late (+ header-got done) 0))
                   (:ended (dead :crashed))))
               (setf header-got 0)
               (let ((size (sb-sys:sap-ref-32 header 0))
                     (id (sb-sys:sap-ref-32 header 4))
                     (status (sb-sys:sap-ref-32 header 8)))
                 (if (logtest id +top-bit+)
                     ;; the parse asked on this connection, while it runs, asks for its
                     ;; text: anything else is not answered, and ends the helper
                     (let ((result (answer-text-asked call input id size status deadline)))
                       (if (eq result :broken) (dead :broken) (moved result)))
                     (progn
                       (unless (and (= id 1) (<= size most)) (dead :broken))
                       ;; room made as the reply comes, at most twice what came before
                       (loop with got = body-got
                             while (< got size)
                             do (let ((part (min (- size got) (max 65536 got))))
                                  (when (> (+ got part) (call-in-room call))
                                    (multiple-value-bind (in room)
                                        (foreign-grow (call-in call) (call-in-room call) (+ got part))
                                      (setf (call-in call) in (call-in-room call) room)))
                                  (multiple-value-bind (result done)
                                      (foreign-transfer fd (sb-sys:sap+ (call-in call) got) part :read deadline)
                                    (case result
                                      ;; the header kept: read on from the octets of the body that came
                                      (:late (late 12 (+ got done)))
                                      (:ended (dead :crashed))))
                                  (incf got part)))
                       (setf (call-in-size call) size
                             (call-open call) nil)
                       ;; the helper's first reply: what it speaks is known by then
                       (unless (helper-protocol-checked-p helper) (dead :stale))
                       (return (setf (call-status call) status)))))))))))

(defmacro with-call ((call helper op) &body body)
  "Run BODY with CALL a connection to HELPER (CALL-SEND) no other call uses,
begun as a request of OP, given back after; nothing when HELPER has ended,
NIL then. A reply that cannot be right (REPLY-OVERRUN) leaves BODY with NIL."
  (let ((h (gensym "HELPER")))
    `(let* ((,h ,helper)
            (,call (and ,h (helper-alive ,h) (take-call ,h))))
       (when ,call
         (catch 'reply-malformed
           (unwind-protect (progn (call-begin ,call ,op) ,@body)
             (give-back-call ,call)))))))

(defun send-cancel (helper parser-number parse)
  "Have HELPER stop the parse numbered PARSE (PARSER-PARSES) of its parser
PARSER-NUMBER, over its first connection: begun already or not yet, and no
other parse of that parser, should it be done meanwhile."
  (sb-alien:with-alien ((message (array (sb-alien:unsigned 32) 5)))
    (let ((sap (sb-alien:alien-sap message)))
      (setf (sb-sys:sap-ref-32 sap 0) 8 (sb-sys:sap-ref-32 sap 4) 0 (sb-sys:sap-ref-32 sap 8) +op-cancel+
            (sb-sys:sap-ref-32 sap 12) parser-number (sb-sys:sap-ref-32 sap 16) parse)
      ;; a helper not reading its first connection is not waited for
      (let ((result (sb-thread:with-mutex ((helper-write-lock helper))
                      (and (helper-alive helper)
                           (foreign-transfer (helper-fd helper) sap 20 :write (tuatara.runtime:deadline-in 0.1))))))
        (case result
          (:late (end-helper helper :hung) nil)
          (:ended (end-helper helper :crashed) nil)
          (t result))))))

;;; Starting and ending helpers

(defun syntax-helper-program (&optional (directories (grammar-directories)))
  "The path of the program that parses for the editor, in the first of
DIRECTORIES that has it, where it really is (every link followed), or NIL:
without it, no text is parsed. Never taken from the store of grammars you
turned on (USER-GRAMMAR-STORE), whose files come from elsewhere, however the
store is reached: by another spelling of its name, through a link to it, or by
a link in place of the program that leads into it. The path given is the one
checked, so that a link put in the program's place afterwards is not followed.
Shut in, it is run where its directory is shown (SHUT-IN-HELPER-PROGRAM)."
  (flet ((directory-identity (path)
           (let ((stamp (and path (tuatara.io:path-stamp path :failure nil))))
             (and stamp (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp))))))
    (let ((store (directory-identity (uiop:native-namestring (grammar-store-directory)))))
      (loop for directory in directories
            for real = (tuatara.io:real-path (merge-pathnames *helper-program* directory))
            when (and real
                      (or (null store)
                          (not (equal store (directory-identity (tuatara.io:parent-path real))))))
              return (uiop:parse-native-namestring real)))))

(defun shut-in-helper-program (program directories)
  "Where PROGRAM, found by SYNTAX-HELPER-PROGRAM in one of DIRECTORIES, is run
shut in: within the place the sandbox shows the directory it really is in
\(TUATARA.IO:REAL-PLACE), which a link to a directory under /tmp, the
sandbox's own there, leaves as written."
  (let ((native (uiop:native-namestring program)))
    (multiple-value-bind (in name) (tuatara.io:path-directory-and-name native)
      (let ((directory (find-if (lambda (directory) (equal (tuatara.io:real-path directory) (string-right-trim "/" in)))
                                directories)))
        (if directory
            (tuatara.io:path-join (tuatara.io:real-place (uiop:native-namestring directory)) name)
            (tuatara.io:real-place native))))))

(defparameter *syntax-helper-descriptors* 256
  "The most files a program parsing for the editor may have open: its
connections, and a grammar's file while it is loaded.")

(sb-ext:defglobal **refused-said** nil
  "True once text has not been parsed for want of the sandbox, and that was said.")

(defun refuse-unconfined (trusted)
  "Say, once, that text is not parsed because there is no sandbox: TRUSTED
when it is that of a project you trust. NIL."
  (unless (shiftf **refused-said** t)
    (tuatara.runtime:debug-report
     :error "no syntax helper started: there is no sandbox~:[~; (*syntax-helper-unconfined* not set)~]" trusted)
    (tuatara.runtime:ignoring-errors-reported ("saying no syntax helper is started")
      (host-say-helper-refused tuatara.runtime:*host* trusted)))
  nil)

(defun helpers-refused-p (kind)
  "True when no helper of KIND is to be started, as is known already: there
is no sandbox, and KIND is :OWN, or none runs without one
\(*SYNTAX-HELPER-UNCONFINED*)."
  (and (member (tuatara.io:sandbox-status-now) '(:missing :broken :off))
       (or (eq kind :own) (not *syntax-helper-unconfined*))
       t))

(sb-ext:defglobal **stale-helper-programs** '()
  "The helper programs found to give another protocol than +HELPER-PROTOCOL+,
each (PATH . WRITTEN): none is started again while it is as it was.")

(defun stale-helper-program-p (program)
  "True when PROGRAM, a helper program's path, was found to give another
protocol, and has not been written since."
  (let ((entry (assoc (uiop:native-namestring program) **stale-helper-programs** :test #'string=)))
    (and entry (eql (cdr entry) (ignore-errors (file-write-date program))))))

(defparameter *helper-look-again* 5
  "The seconds after which a program that parses is looked for again where there
was none: one put there while the editor runs is found.")

(defun usable-helper-program (directories)
  "The program that parses in DIRECTORIES (SYNTAX-HELPER-PROGRAM), or NIL when
there is none or it gives another protocol (STALE-HELPER-PROGRAM-P): that is
remembered, so that it is not looked for again each time text is shown
\(HELPER-PROGRAM-MISSING-P). Complexity: a few looks at the file system for each
of DIRECTORIES."
  (let* ((program (syntax-helper-program directories)) (stale (and program (stale-helper-program-p program))))
    (setf **no-helper-program** (and (or (null program) stale)
                                     (list program (tuatara.runtime:deadline-in *helper-look-again*)
                                           *grammar-directories* tuatara-user:*state-directory*
                                           tuatara.runtime:*source-tree* *helper-program*)))
    (and (not stale) program)))

(defun helper-program-missing-p ()
  "True when no program that parses could be used as it was last looked for
\(USABLE-HELPER-PROGRAM), and nothing changed since that could bring one: the
settings that say where it is looked for are the same, no grammar was turned on
or off since, one of another protocol has not been written anew, and it was
looked for within the last *HELPER-LOOK-AGAIN* seconds. Costs a few comparisons,
no look at the file system and no memory; for a program of another protocol, one
look at when it was written. Once the seconds are over the directories are looked
for again too."
  (let ((found **no-helper-program**))
    (and found
         (destructuring-bind (stale again directories state tree name) found
           (and (or (not (tuatara.runtime:deadline-passed-p again))
                    (progn (grammar-directories :fresh t) nil))
                (eq directories *grammar-directories*) (eq state tuatara-user:*state-directory*)
                (eq tree tuatara.runtime:*source-tree*) (eq name *helper-program*)
                (or (null stale) (stale-helper-program-p stale)))))))

(defun note-stale-helper (program protocol)
  "Note that the helper program PROGRAM (its path, or NIL) gave PROTOCOL (a
number, or NIL for none) and not +HELPER-PROTOCOL+: said in the debug log,
and PROGRAM not started again until it is written anew, when the time it
was written is known (STALE-HELPER-PROGRAM-P)."
  (let ((written (and program (ignore-errors (file-write-date program)))))
    (when written
      (sb-thread:with-mutex (**helpers-lock**)
        (push (cons (uiop:native-namestring program) written) **stale-helper-programs**)))
    (tuatara.runtime:debug-report
     :error "syntax helper ~a gives protocol ~:[none~;~:*~d~], not ~d: it is not used, and no text is parsed"
     (and program (uiop:native-namestring program)) protocol +helper-protocol+)))

(defun read-helper-protocol (fd)
  "The protocol number the helper wrote on its first connection, file
descriptor (FD), as it started (+OP-VERSION+), read without waiting; NIL when
none is there, or it is not that message."
  (sb-alien:with-alien ((message (array (sb-alien:unsigned 32) 4)))
    (let ((sap (sb-alien:alien-sap message)))
      (and (logtest (poll-fd fd +pollin+ 0) +pollin+)
           (eq t (foreign-transfer fd sap 16 :read (tuatara.runtime:deadline-in 0.1)))
           (= (sb-sys:sap-ref-32 sap 0) 4) (= (sb-sys:sap-ref-32 sap 4) 0)
           (= (sb-sys:sap-ref-32 sap 8) +op-version+)
           (sb-sys:sap-ref-32 sap 12)))))

(defun helper-protocol-checked-p (helper)
  "True when HELPER gives +HELPER-PROTOCOL+, asked once a reply of it came. A
helper writes its protocol on its first connection as it starts, before it
reads anything, so that it is there by then, read without waiting. Else
NIL, and its program noted (NOTE-STALE-HELPER): it is to be ended as
:STALE. NIL, with nothing read or noted, for a helper ended meanwhile, whose
first connection may be closed and its number another's."
  (or (helper-checked helper)
      (sb-thread:with-mutex ((helper-write-lock helper))
        (cond ((helper-checked helper))
              ;; its connection open while it is alive, which changes under this lock alone
              ((not (helper-alive helper)) nil)
              (t (let ((protocol (read-helper-protocol (helper-fd helper))))
                   (if (eql protocol +helper-protocol+)
                       (setf (helper-checked helper) t)
                       (progn (note-stale-helper (helper-program helper) protocol)
                              nil))))))))

(defun start-helper (directories kind &key at-once held)
  "A new helper of KIND (see HELPER) loading grammars from DIRECTORIES, shut in
by the sandbox; NIL when its program is not found, or when there is no sandbox:
then a helper parsing a file outside the projects you trust is never started,
and another only when *SYNTAX-HELPER-UNCONFINED* says so, a process of its own
not shut in. AT-ONCE, when another start is under way, or this one takes more
than a moment, gives :BUSY (TUATARA.IO:IN-STARTER), which HELD says the caller
holds already."
  (let ((program (usable-helper-program directories)))
    (when program
      (multiple-value-bind (mine theirs) (socket-pair)
        (let* ((places (mapcar #'uiop:native-namestring (remove-if-not #'uiop:directory-exists-p directories)))
               (memory *syntax-helper-memory*)
               (processes *syntax-helper-processes*)
               (descriptors *syntax-helper-descriptors*)
               (unconfined (and *syntax-helper-unconfined* (not (eq kind :own))))
               (how nil)
               ;; the helper once made, for its sandbox ended by another to end it
               (made (list nil)))
          (multiple-value-bind (process error)
              (tuatara.io:in-starter
               ;; the helper's end of the socket is this work's own, closed by
               ;; it once given: run late, given up on, it touches nothing else
               (lambda ()
                 (let ((stream (sb-sys:make-fd-stream theirs :input t :output t :buffering :none :auto-close nil)))
                   (unwind-protect
                        (if (eq :ready (tuatara.io:sandbox-status))
                            (progn (setf how :shut-in)
                                   (tuatara.io:sandbox-start (shut-in-helper-program program places) places stream
                                                             :memory memory :directories places
                                                             :processes processes :descriptors descriptors
                                                             :ended (lambda ()
                                                                      (let ((helper (car made)))
                                                                        (when helper (end-helper helper :stopped))))))
                            (when unconfined
                              (setf how :unconfined)
                              (tuatara.io:start-program (cons (uiop:native-namestring program) places)
                                                        :input stream :environment '())))
                     (sb-posix:close theirs))))
               :at-once at-once :held held
               ;; the work never run: its end of the socket closed here
               :untaken (lambda () (sb-posix:close theirs)))
            (cond ((eq process :busy)
                   (sb-posix:close mine)
                   :busy)
                  (process
                   (let ((helper (%make-helper process mine directories kind)))
                     (setf (car made) helper)
                     (sb-thread:with-mutex (**helpers-lock**) (push helper **helpers**))
                     (tuatara.runtime:debug-report
                      :parse "syntax helper (~(~a~)) started, ~
                              ~:[not shut in: no sandbox, *syntax-helper-unconfined* set~;shut in~]"
                      kind (eq how :shut-in))
                     (setf (helper-program helper) program
                           (helper-checked helper) nil)
                     helper))
                  (t
                   (sb-posix:close mine)
                   (cond (error
                          (tuatara.runtime:debug-report :error "syntax helper (~(~a~)) not started: ~a" kind
                                                        (tuatara.runtime:failure-words error))
                          nil)
                         ((null how) (refuse-unconfined (not (eq kind :own)))))))))))))

(defgeneric host-say-helper-ended (host helper)
  (:documentation "Say, once, that HELPER ended or was ended without being asked to.
HELPER-PARSING says whether a parse was running in it, which says so itself.")
  (:method ((host tuatara.runtime:host) helper)
    (declare (ignore helper))
    nil))

(defmacro while-parsing ((helper) &body body)
  "Run BODY, a parse in HELPER, counted in HELPER-PARSING."
  (let ((h (gensym "HELPER")))
    `(let ((,h ,helper))
       (sb-ext:atomic-incf (car (helper-parsing ,h)))
       (unwind-protect (progn ,@body)
         (sb-ext:atomic-decf (car (helper-parsing ,h)))))))

(defvar *parsing-buffer* nil
  "What is being parsed or coloured now, to which what goes wrong is counted:
a buffer, or what an export of a text is known by (TEXT-KEY); NIL for none.")

(defun text-key (&key file text)
  "What a text is known by when what goes wrong in it is counted: the real
path of FILE, every link followed, else a digest of TEXT (a rope or a
string), the same however often it is opened or exported."
  (if file
      (or (tuatara.runtime:ignoring-errors-reported ("finding where ~a really is" file)
            (tuatara.io:real-path (tuatara.io:native (tuatara.io:expand-path file))))
          file)
      (list :text (let ((rope (if (stringp text) (tuatara.text:string->rope text) text)))
                    (tuatara.text:rope-hash rope 0 (tuatara.text:rope-octet-length rope))))))

(sb-ext:defglobal **faults-by-key** (make-hash-table :test 'equal :synchronized t)
  "What went wrong in each text known by a key (TEXT-KEY) and no buffer, as an export's.")

(sb-ext:defglobal **faults-lock** (sb-thread:make-mutex :name "syntax faults")
  "Held while a grammar gone wrong is added to what is noted for a buffer, a
helper or a text's key (NOTE-FAULTED), so that two noted at once on
different threads are both kept.")

(defun fault-holder (where)
  "Who holds what went wrong for WHERE: a buffer; the buffer a helper of its
own parses; a helper with none; or a text's key (TEXT-KEY)."
  (if (and (helper-p where) (helper-buffer where)) (helper-buffer where) where))

(defun faulted-names (where)
  "The names of the grammars gone wrong for WHERE (FAULT-HOLDER), :ALL among
them once anything went wrong there that no one grammar answers for."
  (let ((holder (fault-holder where)))
    (cond ((helper-p holder) (helper-faulted holder))
          ((typep holder 'tuatara.buffer:buffer) (tuatara.buffer:buffer-local holder :syntax-faulted))
          (holder (gethash holder **faults-by-key**)))))

(defun note-faulted (where name)
  "Add NAME, a grammar's name or :ALL, to what went wrong for WHERE
\(FAULTED-NAMES), on any thread."
  (let ((holder (fault-holder where)))
    (sb-thread:with-mutex (**faults-lock**)
      (cond ((helper-p holder) (pushnew name (helper-faulted holder) :test #'equal))
            ((typep holder 'tuatara.buffer:buffer)
             (pushnew name (tuatara.buffer:buffer-local holder :syntax-faulted) :test #'equal))
            (holder (pushnew name (gethash holder **faults-by-key**) :test #'equal))))))

(defun forget-text-faults (buffer)
  "Forget what went wrong in BUFFER's text, its grammars tried on it again,
as when it is read again (revert-buffer): with the buffer, and with what
its text is known by (TEXT-IDENTITY), as an export of its file has it."
  (setf (tuatara.buffer:buffer-local buffer :syntax-faulted) nil)
  (remhash (text-identity buffer) **faults-by-key**))

(defun text-identity (where)
  "What one text is known by, for counting the texts a grammar went wrong on:
its key (TEXT-KEY), from the file of the buffer WHERE stands for
\(FAULT-HOLDER), or the buffer's text when it has none; a helper parsing no
buffer's text is its own. Three different texts are three, by design."
  (let ((holder (fault-holder where)))
    (cond ((helper-p holder) holder)
          ((typep holder 'tuatara.buffer:buffer)
           (let ((file (tuatara.buffer:buffer-file holder)))
             (if file (text-key :file file) (text-key :text (tuatara.buffer:buffer-text holder)))))
          (t holder))))

(defun end-helper (helper why &key (wait (waiting-allowed-p)))
  "Mark HELPER as ended, WHY being :CRASHED, :HUNG, :SLOW, :BROKEN, :STALE or
:STOPPED: its process is ended, its end waited for here, or in another
thread unless WAIT, which is true unless this thread must not wait (the
editor's own, WAITING-ALLOWED-P); the calls waiting for it find it gone, and
the next helper wanted in its place is started afresh."
  (let ((first (sb-thread:with-mutex ((helper-write-lock helper))
                 (when (helper-alive helper)
                   (setf (helper-alive helper) nil
                         (helper-ended helper) why)
                   t))))
    (when first
      (sb-thread:with-mutex (**helpers-lock**)
        (setf **helpers** (remove helper **helpers**)
              **kept-helpers** (remove helper **kept-helpers** :key #'cdr)))
      (let ((process (helper-process helper)))
        (when process
          ;; its end waited for here, or, on a thread that must not wait, in another;
          ;; its connections closed below even when ending it fails
          (tuatara.runtime:ignoring-errors-reported ("ending the syntax helper's process")
            (tuatara.io:end-sandbox process :wait wait))))
      (tuatara.io:shut-socket (helper-fd helper))
      (tuatara.runtime:ignoring-errors-reported ("closing the syntax helper's connection")
        (sb-posix:close (helper-fd helper)))
      ;; the connections in use end for their callers, closed when given back
      (let ((idle (sb-thread:with-mutex ((helper-write-lock helper))
                    (dolist (call (helper-connections helper)) (tuatara.io:shut-socket (call-fd call)))
                    (setf (helper-connections helper)
                          (set-difference (helper-connections helper) (helper-idle helper)))
                    (shiftf (helper-idle helper) '()))))
        (mapc #'close-call idle))
      ;; one that stopped answering, or answered wrongly, while not parsing:
      ;; nothing more of its buffer is parsed, so that it does not hang again
      (when (and (member why '(:hung :broken)) (helper-buffer helper) (zerop (car (helper-parsing helper))))
        (note-faulted helper :all))
      (unless (eq why :stopped)
        (tuatara.runtime:debug-report :error "syntax helper (~(~a~)) ~(~a~)" (helper-kind helper) why)
        (tuatara.runtime:ignoring-errors-reported ("saying the syntax helper ended")
          (host-say-helper-ended tuatara.runtime:*host* helper))))))

(defun reply-malformed (helper)
  "End HELPER, whose reply cannot be right: what it holds is not trusted, and
the texts it parsed are parsed again by another. NIL."
  (end-helper helper :broken)
  nil)

(defun stop-helper (helper &key (wait t))
  "End HELPER, no longer needed; its process's end waited for unless WAIT is NIL."
  (when (helper-alive helper)
    (end-helper helper :stopped :wait wait)))

(defun stop-helpers ()
  "End every helper, as the program does before a saved image is made and when it ends."
  (dolist (helper (sb-thread:with-mutex (**helpers-lock**) (copy-list **helpers**)))
    (stop-helper helper)))

(pushnew 'forget-killed-buffer-helper tuatara.buffer:*kill-buffer-functions*)
(pushnew 'stop-helpers sb-ext:*save-hooks*)
(pushnew 'stop-helpers sb-ext:*exit-hooks*)

(defgeneric host-must-not-wait-p (host)
  (:documentation "True on a thread that must never wait for a helper to start (the editor's
own); on the core's own host, on none.")
  (:method ((host tuatara.runtime:host))
    nil))

(defun waiting-allowed-p ()
  "True when this thread may wait for a helper to start (HOST-MUST-NOT-WAIT-P)."
  (not (tuatara.runtime:ignoring-errors-reported ("asking whether this thread may wait")
         (host-must-not-wait-p tuatara.runtime:*host*))))

(sb-ext:defglobal **kept-locks** (list (cons :shared (sb-thread:make-mutex :name "shared syntax helper"))
                                       (cons :rules (sb-thread:make-mutex :name "rules syntax helper")))
  "For each kind of helper kept for all, the lock held while one is started.")

(sb-ext:defglobal **kept-starting** (list (cons :shared nil) (cons :rules nil))
  "For each kind of helper kept for all, true while one is started in the background.")

(defun known-kept-helper (key)
  "The helper kept for KEY, (KIND . DIRECTORIES), when it runs; else NIL."
  (sb-thread:with-mutex (**helpers-lock**)
    (let ((known (cdr (assoc key **kept-helpers** :test #'equal))))
      (and known (helper-alive known) known))))

(defun kept-helper (kind)
  "The helper of KIND kept for all to use (:SHARED or :RULES) for the grammar
directories there are now, started when there is none, one at a time, those
kept for other directories ended; NIL when it cannot be. On a thread that
must not wait (WAITING-ALLOWED-P), NIL while it is not running, and it is
started in the background, the editor woken once it is; not started while there is
no program for it, which is looked for now and then (HELPER-PROGRAM-MISSING-P)."
  (when (helper-program-missing-p)
    (return-from kept-helper nil))
  (let ((key (cons kind (grammar-directories))))
    (when (helpers-refused-p kind)
      (return-from kept-helper (refuse-unconfined t)))
    (or (known-kept-helper key)
        (if (waiting-allowed-p)
            (sb-thread:with-mutex ((cdr (assoc kind **kept-locks**)))
              ;; started meanwhile by another thread
              (or (known-kept-helper key)
                  (let* ((key (cons kind (grammar-directories :fresh t)))
                         (helper (start-helper (cdr key) kind)))
                    (when helper
                      (let ((old (sb-thread:with-mutex (**helpers-lock**)
                                   (prog1 (loop for (k . h) in **kept-helpers**
                                                when (eq (car k) kind) collect h)
                                     (setf **kept-helpers** (cons (cons key helper)
                                                                  (remove-if (lambda (entry) (eq (caar entry) kind))
                                                                             **kept-helpers**)))))))
                        (mapc #'stop-helper old)))
                    helper)))
            (let ((cell (assoc kind **kept-starting**)))
              (unless (or (cdr cell) (null (usable-helper-program (cdr key))))
                (setf (cdr cell) t)
                (start-in-background (lambda () (kept-helper kind))
                                     (lambda () (setf (cdr cell) nil))
                                     t))
              nil)))))

(defvar *helper* :none
  "The helper parsing the text being worked on (a buffer's, its syntax's),
for the parsers made meanwhile, as of text in another language in it. It is a
HELPER; or :OWN for one of its own, started when first wanted
\(WITH-OWN-HELPER); or :SHARED for the text of projects you trust, parsed in
the shared one; or :NONE, as it is unless bound, when the text is not to be
parsed. What parses text says which.")

(defun current-helper ()
  "The helper for what is parsed now (*HELPER*): NIL when there is none to be had."
  (let ((helper *helper*))
    (cond ((eq helper :shared) (kept-helper :shared))
          ((eq helper :own) (setf *helper* (or (start-own-helper :kept t) :none))
                            (current-helper))
          ((and (helper-p helper) (helper-alive helper)) helper))))

(defmacro with-own-helper (() &body body)
  "Run BODY with text it parses parsed in a helper of its own, started when
first wanted, never ended for room meanwhile, and ended after."
  `(let ((*helper* :own))
     (unwind-protect (progn ,@body)
       (when (helper-p *helper*) (stop-helper *helper*)))))

(sb-ext:defglobal **room-lock** (sb-thread:make-mutex :name "syntax helpers of their own")
  "Held while a helper of its own is started, room made for it first. A
killed buffer's helper is ended without it (FORGET-BUFFER-HELPER).")

(defun start-own-helper (&key kept buffer at-once)
  "Start a helper of its own (:OWN), room made for it first; KEPT when it is
never to be ended for room, BUFFER the one whose text it parses. When BUFFER
has a helper running by then, started meanwhile by another thread, that one;
NIL when none can be had (HELPER-PROGRAM-MISSING-P), or BUFFER is killed, before
or while it starts. AT-ONCE, for a thread that must not wait: :BUSY at once when
another start or making room is under way, room made only once the start is had,
helpers ended for room not waited for, and the start given up on (:BUSY) when it
takes more than a moment."
  (when (helpers-refused-p :own)
    (return-from start-own-helper (refuse-unconfined nil)))
  (when (helper-program-missing-p)
    (return-from start-own-helper nil))
  (unless (sb-thread:grab-mutex **room-lock** :waitp (not at-once))
    (return-from start-own-helper :busy))
  (unwind-protect
       (let ((running (and buffer (tuatara.buffer:buffer-local buffer :syntax-helper))))
         (cond ((and running (helper-alive running)) running)
               ((and buffer (not (tuatara.buffer:live-buffer-p buffer))) nil)
               (t (flet ((start ()
                           (make-room-for-helper :wait (not at-once))
                           (start-own-helper-now kept buffer at-once)))
                    ;; at once: the start had first, so that a busy one ends no helper for room
                    (if at-once (tuatara.io:holding-starter #'start) (start))))))
    (sb-thread:release-mutex **room-lock**)))

(defun start-own-helper-now (kept buffer at-once)
  "The work of START-OWN-HELPER, room made: the start, AT-ONCE within
TUATARA.IO:HOLDING-STARTER; a helper started for a buffer killed meanwhile
ended, ended in the background AT-ONCE."
  (let ((helper (start-helper (grammar-directories :fresh t) :own :at-once at-once :held at-once)))
    (cond ((not (helper-p helper)) helper)
          (t (setf (helper-kept helper) kept
                   (helper-buffer helper) buffer)
             (if (and buffer (not (sb-thread:with-mutex (**helpers-lock**)
                                    (and (tuatara.buffer:live-buffer-p buffer)
                                         (not (tuatara.buffer:buffer-local buffer :syntax-helper-forgotten))
                                         (setf (tuatara.buffer:buffer-local buffer :syntax-helper) helper)))))
                 ;; killed while it started: none left behind for it
                 (progn (stop-helper helper :wait (not at-once))
                        nil)
                 helper)))))

(defun buffer-text-trusted-p (buffer)
  "True when BUFFER's text is that of a project you trust
\(HOST-TRUSTED-TEXT-P)."
  (and (tuatara.runtime:ignoring-errors-reported ("asking whether ~a is trusted" (tuatara.buffer:buffer-name buffer))
         (host-trusted-text-p tuatara.runtime:*host* buffer))
       t))

(defun buffer-helper (buffer)
  "The helper to parse BUFFER's text: the shared one when HOST-TRUSTED-TEXT-P
says so (a file of a project you trust), its own helper ended then; else its
own, the one it has running or one started now, one at a time for a buffer
whatever thread asks. NIL when none can be had (no sandbox). Starting a helper
takes a moment: see BUFFER-HELPER-SOON for a thread that must not wait. What
went wrong in its text is kept with the buffer (FAULTED-NAMES), whichever
helper parses it."
  (let ((own (tuatara.buffer:buffer-local buffer :syntax-helper)))
    (cond ((buffer-text-trusted-p buffer)
           (when (and own (helper-alive own)) (forget-buffer-helper buffer))
           (kept-helper :shared))
          ((and own (helper-alive own)) own)
          (t (start-own-helper :buffer buffer)))))

(defun buffer-helper-soon (buffer)
  "BUFFER's helper (BUFFER-HELPER) when it is had at once. That is its own
running. On a thread that may wait (WAITING-ALLOWED-P), it is one started now.
On one that may not, as the editor's own, it is one set going now when the
sandbox is known and no other start holds it up. That waits for nothing, the
program's readiness waited for by the first parse in the background. Else NIL,
and it is started in the background, the editor woken (HOST-WAKE) once it is,
the text shown uncoloured meanwhile. Where there is no program that parses, it is
looked for here now and then, and nothing is started until there is one
\(HELPER-PROGRAM-MISSING-P)."
  (let ((own (tuatara.buffer:buffer-local buffer :syntax-helper)))
    (cond ((and own (helper-alive own) (not (buffer-text-trusted-p buffer))) own)
          ((waiting-allowed-p) (buffer-helper buffer))
          ((buffer-text-trusted-p buffer)
           ;; one of its own started before its project was trusted: ended
           (when own (forget-buffer-helper buffer))
           (kept-helper :shared))
          ((helpers-refused-p :own) (refuse-unconfined nil))
          ((helper-program-missing-p) nil)
          ;; the sandbox known and no other start under way: set going now,
          ;; which takes no waiting for the program to be ready
          ((and (not (eq :unknown (tuatara.io:sandbox-status-now)))
                (let ((started (start-own-helper :buffer buffer :at-once t)))
                  (and (helper-p started) started))))
          (t (unless (or (tuatara.buffer:buffer-local buffer :syntax-helper-starting)
                         (helper-program-missing-p)
                         (null (usable-helper-program (grammar-directories))))
               (setf (tuatara.buffer:buffer-local buffer :syntax-helper-starting) t)
               (start-in-background
                (lambda () (buffer-helper buffer))
                (lambda () (setf (tuatara.buffer:buffer-local buffer :syntax-helper-starting) nil))
                (list buffer)))
             nil))))

(defparameter *helper-setting-names*
  '(*grammar-directories* *syntax-helper-memory* *syntax-helpers-most* tuatara.runtime:*host*
    *syntax-helper-unconfined* *syntax-helper-wait*)
  "The settings that say how a helper is started and chosen, given to the
thread a parse runs in as they are where it was asked for.")

(defun helper-settings-carrier ()
  "A function that calls a function of no arguments with each of
*HELPER-SETTING-NAMES* bound as it is now (TUATARA.RUNTIME:CARRY-SETTINGS),
for work on another thread."
  (tuatara.runtime:carry-settings *helper-setting-names* #'funcall))

(defun start-in-background (function done buffers)
  "Call FUNCTION, which starts a helper, in a thread of its own, then DONE, a
function of no arguments, whatever became of it, then wake the editor
\(HOST-WAKE) to show what it now parses, the text of BUFFERS, T for any. With
no thread to be had, DONE is called at once, so that a start may be asked for
again."
  (unless (tuatara.runtime:ignoring-errors-reported ("starting a thread for a syntax helper")
            (tuatara.runtime:make-guarded-thread
             (tuatara.runtime:carry-settings *helper-setting-names*
                                             (lambda ()
                                               (unwind-protect
                                                    (tuatara.runtime:ignoring-errors-reported
                                                        ("starting a syntax helper in the background")
                                                      (funcall function))
                                                 (funcall done))
                                               (tuatara.runtime:ignoring-errors-reported
                                                   ("waking the editor after a helper started")
                                                 (tuatara.runtime:host-wake tuatara.runtime:*host* buffers))))
             :name "syntax helper starting in the background"))
    (funcall done)))

(defgeneric host-buffer-shown-p (host buffer)
  (:documentation "True while BUFFER's text is shown, asked from any thread: a helper of a buffer
shown, or parsing, is not ended for room. On the core's own host, never.")
  (:method ((host tuatara.runtime:host) buffer)
    (declare (ignore buffer))
    nil))

(defun helper-in-use-p (helper)
  "True when HELPER is not to be ended for room: kept (an export's), parsing,
or parsing for a buffer that is shown (HOST-BUFFER-SHOWN-P)."
  (or (helper-kept helper)
      (plusp (car (helper-parsing helper)))
      (let ((buffer (helper-buffer helper)))
        (and buffer
             (tuatara.runtime:ignoring-errors-reported ("asking whether a buffer is shown")
               (host-buffer-shown-p tuatara.runtime:*host* buffer))))))

(defun make-room-for-helper (&key (wait t))
  "End the helpers buffers have of their own that were used longest ago, so
that one more makes no more than *SYNTAX-HELPERS-MOST*; those in use
\(HELPER-IN-USE-P) are left running, and do not count when kept, the
helpers then going past the most, which the debug log says. Their
processes' ends waited for unless WAIT is NIL."
  (let* ((own (sort (remove-if-not (lambda (helper) (and (eq (helper-kind helper) :own) (not (helper-kept helper))))
                                   (sb-thread:with-mutex (**helpers-lock**) (copy-list **helpers**)))
                    #'< :key #'helper-used))
         (count (length own))
         (most (max 1 *syntax-helpers-most*)))
    (dolist (helper own)
      (when (< count most) (return))
      (unless (helper-in-use-p helper)
        (stop-helper helper :wait wait)
        (decf count)))
    (when (>= count most)
      (tuatara.runtime:debug-report :parse "~d syntax helpers of buffers in use, past *syntax-helpers-most* (~d)"
                                    (1+ count) most))))

(defun forget-buffer-helper (buffer)
  "End BUFFER's own helper, if it has one: its text is parsed no more. A
helper starting for BUFFER meanwhile is not waited for, nor, on a thread
that must not wait (the editor's own), the end of the helper's process."
  (let ((own (sb-thread:with-mutex (**helpers-lock**)
               (shiftf (tuatara.buffer:buffer-local buffer :syntax-helper) nil))))
    (when own
      (stop-helper own :wait (waiting-allowed-p)))))

(defun forget-killed-buffer-helper (buffer)
  "End the own helper of BUFFER, being killed, and the one a start under way
for it meanwhile makes, as soon as it is made."
  (sb-thread:with-mutex (**helpers-lock**)
    (setf (tuatara.buffer:buffer-local buffer :syntax-helper-forgotten) t))
  (forget-buffer-helper buffer))

(defun helper-memory (helper &key quick)
  "What HELPER says of its memory: the octets its trees and grammars hold,
whether the memory it keeps for running short is kept, and the octets it may
still take (-1 for no limit), as three values; NIL when it has ended. With
QUICK, for the editor's thread, NIL too when it does not answer within
+QUICK-ANSWER-WAIT+ seconds, the helper left running."
  (with-call (call helper +op-memory+)
    (when (eql 0 (if quick
                     (call-send call :seconds +quick-answer-wait+ :late :drop)
                     (call-send call)))
      (values (reply-i64-at call 0) (= 1 (reply-u32 call 2)) (reply-i64-at call 16)))))
