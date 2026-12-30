;;;; lisp/remote/sftp.lisp --- Files on another machine: a client of SFTP, version 3, through the system's ssh.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Files on a server are read, written and listed through the SSH File
;;;; Transfer Protocol (SFTP), version 3, as OpenSSH's sftp-server speaks it,
;;;; so that nothing need be installed there. The system's ssh is run once for
;;;; each server, killed with the editor, its standard input and output one end
;;;; of a local socket here: the options of *SSH-OPTIONS* (nothing forwarded, no
;;;; local or remote command), with what ssh asks put to you (asking.lisp), or
;;;; nothing asked and only known host keys when there is nobody to ask, the
;;;; host after --. Every answer is held to bounds (its length, its counts,
;;;; the names and handles in it), must answer a request asked and not yet
;;;; answered, and is waited for *REMOTE-SECONDS* at most; a server that breaks
;;;; any of this has its connection closed. Nothing a server says is run here,
;;;; and the names it gives are only data until cleaned to be shown.

(in-package #:tuatara.defaults)

(define-setting *remote-seconds* 30
  "Seconds a server reached for its files (/ssh:HOST:/path) has to answer each
request, and ssh to connect.
Past them the connection is closed and the work in hand fails, saying so. The
work itself runs in the background, so that the editor never waits on a server.
Raise it for a slow link or a busy server, at the price of waiting that long
before a dead connection is noticed; lower it to learn of one sooner.
- a time: seconds, or words such as \"90s\" or \"2m\"; 30 as standard."
  :values (seconds 0 *))

(defparameter *sftp-types*
  '((:init 1) (:version 2) (:open 3) (:close 4) (:read 5) (:write 6) (:lstat 7) (:fstat 8) (:setstat 9)
    (:fsetstat 10) (:opendir 11) (:readdir 12) (:remove 13) (:mkdir 14) (:rmdir 15) (:realpath 16) (:stat 17)
    (:rename 18) (:readlink 19) (:symlink 20) (:status 101) (:handle 102) (:data 103) (:name 104) (:attrs 105)
    (:extended 200) (:extended-reply 201))
  "The kinds of SFTP packet, version 3, and their numbers.")

(defparameter *sftp-answers* '(:version :status :handle :data :name :attrs :extended-reply)
  "The kinds of SFTP packet a server sends; any other from it breaks the protocol.")

(defconstant +sftp-most-packet+ (* 260 1024)
  "The most octets one packet from a server may hold: OpenSSH's bound of 256 KB, and room for the fields.")

(defconstant +sftp-piece+ 32768 "The octets of a file asked for, or sent, in one request.")

(defconstant +sftp-pieces-ahead+ 16 "How many requests for pieces of a file are sent before their answers come.")

(defconstant +sftp-most-name+ 4096 "The most octets of a name or path a server gives.")

(defconstant +sftp-most-handle+ 256 "The most octets of a handle a server gives, as the protocol bounds it.")

(defconstant +sftp-most-extensions+ 64 "The most extensions a server names, or attributes of its own it gives a file.")

(defconstant +sftp-most-said+ 4096 "The most octets of a server's words for why a request failed.")

(defparameter *sftp-most-listed* 100000
  "The most entries of one directory on a server listed; past them the listing is cut, and says so.")

(defparameter *sftp-most-listed-characters* (* 8 1024 1024)
  "The most characters of names one listing of a directory on a server holds
\(8 M, room for 100,000 names of 80 characters); past them the listing is
cut, as past *SFTP-MOST-LISTED* entries.")

(defparameter *sftp-status-words*
  #("done" "at the end" "there is no such file" "permission denied" "the server failed"
    "the server took the request for a bad one" "no connection" "the connection was lost"
    "the server does not do that")
  "What each status code of an SFTP answer says, from 0.")

;;; Fields of a packet

(defun sftp-put (box field)
  "Put FIELD in BOX as SFTP writes it: an integer as 4 octets, a string as
UTF-8 and octets as they are, each after its length; (:U64 N) as 8 octets;
\(:OCTETS VECTOR START END) as the octets of VECTOR from START below END, none
copied first; (:ATTRIBUTES PLIST) as a file's attributes
\(SFTP-PUT-ATTRIBUTES)."
  (etypecase field
    (integer (tuatara.frontend:put-number box field 4 :big-endian t))
    (string (sftp-put box (tuatara.text:string-octets field)))
    (vector (tuatara.frontend:put-number box (length field) 4 :big-endian t)
            (tuatara.frontend:put-octets box (coerce field 'tuatara.text:octets)))
    (cons (ecase (first field)
            (:u64 (tuatara.frontend:put-number box (second field) 8 :big-endian t))
            (:octets (destructuring-bind (octets start end) (rest field)
                       (tuatara.frontend:put-number box (- end start) 4 :big-endian t)
                       (tuatara.frontend:put-octets box octets start end)))
            (:attributes (sftp-put-attributes box (second field)))))))

(defun sftp-put-attributes (box attributes)
  "Put ATTRIBUTES, a plist, in BOX as SFTP writes a file's: those of its
:SIZE, :UID and :GID (both or neither) and :PERMISSIONS given, the others
left as the server has them."
  (destructuring-bind (&key size uid gid permissions &allow-other-keys) attributes
    (let ((owner (and uid gid)))
      (flet ((put (value count) (tuatara.frontend:put-number box value count :big-endian t)))
        (put (logior (if size 1 0) (if owner 2 0) (if permissions 4 0)) 4)
        (when size (put size 8))
        (when owner (put uid 4) (put gid 4))
        (when permissions (put permissions 4))))))

(defun sftp-take-span (inbox most what)
  "Where the string next in the packet being read from INBOX is in its
octets, two values, its start and end; malformed past MOST octets, WHAT
naming it."
  (let ((length (tuatara.frontend:take-number inbox 4 :big-endian t)))
    (unless (<= length most) (tuatara.frontend:malformed "~a of ~d octets, past its ~d" what length most))
    (let ((at (tuatara.frontend:take-place inbox length)))
      (values at (+ at length)))))

(defun sftp-take-text (inbox most what)
  "The string next in the packet being read from INBOX as text, at most MOST
octets (WHAT names it), what is not UTF-8 in it as raw bytes, so that it is
the same octets when sent back."
  (multiple-value-bind (start end) (sftp-take-span inbox most what)
    (tuatara.text:octets-string (tuatara.frontend:inbox-octets inbox) :start start :end end)))

(defun sftp-take-attributes (inbox)
  "The attributes of a file next in the packet being read from INBOX, as a
plist: :SIZE, :UID, :GID, :PERMISSIONS (the mode, its kind too), :ATIME and
:MTIME (seconds since 1970), each when given. Flags the protocol does not
have, or more than +SFTP-MOST-EXTENSIONS+ attributes of the server's own,
are malformed."
  (flet ((take (count) (tuatara.frontend:take-number inbox count :big-endian t)))
    (let ((flags (take 4)) (attributes '()))
      (unless (zerop (logandc2 flags #x8000000F))
        (tuatara.frontend:malformed "attributes with flags ~x the protocol does not have" flags))
      (when (logtest flags 1) (setf (getf attributes :size) (take 8)))
      (when (logtest flags 2) (setf (getf attributes :uid) (take 4) (getf attributes :gid) (take 4)))
      (when (logtest flags 4) (setf (getf attributes :permissions) (take 4)))
      (when (logtest flags 8) (setf (getf attributes :atime) (take 4) (getf attributes :mtime) (take 4)))
      (when (logtest flags #x80000000)
        (let ((count (take 4)))
          (unless (<= count +sftp-most-extensions+)
            (tuatara.frontend:malformed "~d attributes of the server's own, past ~d" count +sftp-most-extensions+))
          (dotimes (k (* 2 count))
            (sftp-take-span inbox +sftp-most-name+ "an attribute of the server's own"))))
      attributes)))

(defun sftp-long-name-links (octets start end)
  "How many names (hard links) a file has, from its long name in OCTETS
between START and END, as OpenSSH's server writes it in a listing (as ls -l
does: its mode, then that count); NIL when it does not say one."
  (let* ((space (position 32 octets :start start :end end))
         (from (and space (position-if-not (lambda (octet) (eql octet 32)) octets :start space :end end)))
         (to (and from (position 32 octets :start from :end end))))
    (when (and to (< from to (+ from 10)) (loop for i from from below to always (<= 48 (aref octets i) 57)))
      (let ((count 0))
        (loop for i from from below to do (setf count (+ (* 10 count) (- (aref octets i) 48))))
        count))))

(defun sftp-take-packet (inbox)
  "The kind of the next packet of INBOX, read whole, its fields to be taken
in order; NIL when the other end has gone. A packet shorter than its kind, longer than
+SFTP-MOST-PACKET+, or of a kind no server sends, is malformed."
  (unless (tuatara.frontend:fill-inbox inbox 4) (return-from sftp-take-packet nil))
  (let ((length (tuatara.text:octets-integer (tuatara.frontend:inbox-octets inbox) (tuatara.frontend:inbox-start inbox)
                                           4 :big-endian t)))
    (unless (<= 1 length +sftp-most-packet+)
      (tuatara.frontend:malformed "a packet of ~d octets, past ~d" length +sftp-most-packet+))
    (unless (tuatara.frontend:fill-inbox inbox (+ 4 length)) (return-from sftp-take-packet nil))
    (let* ((start (tuatara.frontend:inbox-start inbox))
           (code (aref (tuatara.frontend:inbox-octets inbox) (+ start 4)))
           (kind (first (find code *sftp-types* :key #'second))))
      (setf (tuatara.frontend:inbox-at inbox) (+ start 5)
            (tuatara.frontend:inbox-stop inbox) (+ start 4 length)
            (tuatara.frontend:inbox-start inbox) (+ start 4 length))
      (unless (member kind *sftp-answers*)
        (tuatara.frontend:malformed "a packet of kind ~d, which no server sends" code))
      kind)))

(defun sftp-take-answer (inbox kind)
  "What the answer of KIND, its request's number taken already, says, its
fields read from INBOX to the last (malformed when any is left over): for
:STATUS, its code and the server's words, cleaned (a server of an early
version may give none); for :HANDLE, the handle's octets; for :DATA, where
the octets are in INBOX's octets, (START . END); for :NAME, a list of
\(NAME . ATTRIBUTES), NAME as SFTP-TAKE-TEXT reads it, ATTRIBUTES with
:LINKS when its long name gives it (SFTP-LONG-NAME-LINKS); for :ATTRS, the
attributes (SFTP-TAKE-ATTRIBUTES); for :EXTENDED-REPLY, where its octets are."
  (prog1
      (ecase kind
        (:status (let ((code (tuatara.frontend:take-number inbox 4 :big-endian t)))
                   (if (= (tuatara.frontend:inbox-at inbox) (tuatara.frontend:inbox-stop inbox))
                       (list code "")
                       (prog1 (list code (tuatara.frontend:shown-words
                                          (tuatara.text:one-line (sftp-take-text inbox +sftp-most-said+ "words"))))
                         (sftp-take-span inbox 256 "a language tag")))))
        (:handle (multiple-value-bind (start end) (sftp-take-span inbox +sftp-most-handle+ "a handle")
                   (subseq (tuatara.frontend:inbox-octets inbox) start end)))
        (:data (multiple-value-bind (start end) (sftp-take-span inbox +sftp-most-packet+ "data")
                 (cons start end)))
        (:name (let ((count (tuatara.frontend:take-number inbox 4 :big-endian t)))
                 ;; each name at least the lengths of its name and long name, and its flags
                 (unless (<= (* count 12) (- (tuatara.frontend:inbox-stop inbox) (tuatara.frontend:inbox-at inbox)))
                   (tuatara.frontend:malformed "~d names, more than the packet holds" count))
                 (loop repeat count
                       collect (let ((name (sftp-take-text inbox +sftp-most-name+ "a name")))
                                 (multiple-value-bind (start end)
                                     (sftp-take-span inbox (* 2 +sftp-most-name+) "a long name")
                                   (let ((attributes (sftp-take-attributes inbox))
                                         (links (sftp-long-name-links (tuatara.frontend:inbox-octets inbox) start end)))
                                     (cons name (if links (list* :links links attributes) attributes))))))))
        (:attrs (sftp-take-attributes inbox))
        (:extended-reply (let ((start (tuatara.frontend:inbox-at inbox)) (end (tuatara.frontend:inbox-stop inbox)))
                           (tuatara.frontend:take-place inbox (- end start))
                           (cons start end))))
    (tuatara.frontend:message-read inbox)))

(defun sftp-take-version (inbox)
  "The version a server's first packet, read from INBOX, gives and the names
of the extensions it offers, two values; malformed past +SFTP-MOST-EXTENSIONS+
of them."
  (let ((version (tuatara.frontend:take-number inbox 4 :big-endian t)) (extensions '()))
    (loop while (< (tuatara.frontend:inbox-at inbox) (tuatara.frontend:inbox-stop inbox))
          do (when (>= (length extensions) +sftp-most-extensions+)
               (tuatara.frontend:malformed "more than ~d extensions" +sftp-most-extensions+))
          (push (sftp-take-text inbox 256 "an extension's name") extensions)
          (sftp-take-span inbox +sftp-most-name+ "an extension's data"))
    (values version (nreverse extensions))))

;;; The connection to a server

(define-record (sftp-link (:constructor make-sftp-link (host)) (:copier nil))
  "The connection to the SFTP server of HOST, as ssh takes it, used by one
thread at a time, holding LOCK. PROCESS is the ssh reaching it. FD is this end
of the local socket ssh reads and writes. INBOX and OUTBOX are what the server
said and not yet read, and what is to be sent. DIRECTORY is a private directory
holding what ssh said on its error output. NEXT-ID is the number of the last
request. WAITING is how many requests sent have no answer yet. WANTING has
a function for each thread that waits for the connection, true while its work is
still wanted (REMOTE-WORK-WANTED); for them whoever holds it gives it up between
its pieces (SFTP-LET-OTHERS-IN). GENERATION is counted up as the
connection is closed, so that a handle of one connection is never used on the
next. EXTENSIONS is the names of the extensions the server offers. REAL-PATHS
is where paths lead there as asked once for this connection
\(REMOTE-KEPT-REAL-PATH). LEFT is the new files a write left on the server,
to be taken away once connected again (kept between sessions too). HANDLES-LEFT is the handles left open
by work stopped while another held the connection, to be closed once it is
held again. FD is NIL while no connection is open."
  (host "" :type string :read-only t :documentation "The machine LINK reaches, as ssh takes it.")
  (lock (sb-thread:make-mutex :name "sftp connection") :read-only t :documentation "The lock held while LINK is used.")
  (process nil :documentation "The ssh reaching LINK's server, a process, or NIL.")
  (fd nil :documentation "This end of the socket of LINK's ssh, or NIL when LINK is closed.")
  (inbox nil :documentation "What LINK's server said and is not yet read.")
  (outbox nil :documentation "What is to be sent to LINK's server.")
  (directory nil :documentation "The private directory of what LINK's ssh said, or NIL.")
  (next-id 0 :type (unsigned-byte 32) :documentation "The number of the last request sent over LINK.")
  (waiting 0 :type fixnum :documentation "How many requests sent over LINK have no answer yet.")
  (extensions '() :documentation "The names of the extensions LINK's server offers.")
  (wanting '() :type list
           :documentation "For each thread waiting for LINK's connection, a function true while its work is wanted.")
  (generation 0 :type fixnum :documentation "How many times LINK's connection has been closed.")
  (asking nil :documentation "How LINK's ssh asks you what it needs, an SSH-ASKING, while it connects, or NIL.")
  (real-paths (make-hash-table :test 'equal) :read-only t
              :documentation "Where paths lead on LINK's server, as asked over this connection.")
  (left '() :documentation "The paths of new files a write left on LINK's server, to be taken away.")
  (handles-left '()
                :documentation "The handles work left open on LINK's server, each (GENERATION . HANDLE), to be
closed when LINK is held again (SFTP-LET-GO-LEFT)."))

(setf (documentation 'make-sftp-link 'function) "An SFTP-LINK to HOST, not yet connected."
      (documentation 'sftp-link-p 'function) "True when OBJECT is an SFTP-LINK.")

(sb-ext:defglobal **sftp-links** '()
  "The connections to servers, one for each host, as SFTP-LINK makes them.")

(sb-ext:defglobal **sftp-links-lock** (sb-thread:make-mutex :name "sftp connections")
  "The lock held while **SFTP-LINKS** is looked at or changed.")

(defun sftp-link (host)
  "The connection to HOST's SFTP server, made, not yet connected, when there is none."
  (sb-thread:with-mutex (**sftp-links-lock**)
    (or (find host **sftp-links** :key #'sftp-link-host :test #'string=)
        (first (push (make-sftp-link host) **sftp-links**)))))

(defun remote-name (host path)
  "The name of the file at PATH on HOST, as it is written to visit it: /ssh:HOST:PATH."
  (format nil "/ssh:~a:~a" host path))

(defun sftp-ssh-arguments (host asking directory)
  "The arguments of ssh reaching the SFTP server of HOST: what is asked as
ASKING has it (SSH-ASKING-OPTIONS), its log in DIRECTORY (SSH-LOG-ARGUMENTS),
no connection of another shared (ControlMaster), the options of *SSH-OPTIONS*,
the host after --."
  (append (list "-T") (ssh-log-arguments directory) (ssh-asking-options asking)
          (list "-o" "ControlMaster=no" "-o" "ControlPath=none")
          (ssh-option-arguments)
          (list "-s" "--" host "sftp")))

(defun sftp-close (link)
  "Close LINK's connection, its ssh ended and its directory deleted; it is
connected again when next used."
  (incf (sftp-link-generation link))
  (let ((fd (shiftf (sftp-link-fd link) nil)) (process (shiftf (sftp-link-process link) nil))
        (directory (shiftf (sftp-link-directory link) nil)))
    (when fd
      (ignoring-errors-reported ("closing the connection to ~a" (sftp-link-host link)) (sb-posix:close fd)))
    (when process (tuatara.io:done-with-program process))
    (close-link-asking link)
    (when directory (delete-private-directory directory))
    (clrhash (sftp-link-real-paths link))
    (setf (sftp-link-inbox link) nil (sftp-link-outbox link) nil (sftp-link-extensions link) '()
          (sftp-link-waiting link) 0)))

(defun close-link-asking (link)
  "Stop LINK's ssh asking anything more, once it is connected or has failed."
  (let ((asking (shiftf (sftp-link-asking link) nil)))
    (when asking (close-ssh-asking asking))))

(define-condition sftp-refusal (tuatara.io:file-system-error)
  ((code :initarg :code :initform nil :reader sftp-refusal-code
         :documentation "The status the server refused with (*SFTP-STATUS-WORDS*), or NIL."))
  (:documentation "Signalled when a server refuses a request, saying why, or
this end refuses what it would do there: the connection stays good. CODE is the
status the server answered with, NIL for a refusal of this end's own."))

(define-condition sftp-broken (tuatara.io:file-system-error)
  ((brief :initarg :brief :initform nil :reader sftp-broken-brief))
  (:documentation "Signalled when the connection to a server is lost, or the
server takes or says nothing in time: the connection is closed. BRIEF is the
reason in few words, for one line, or NIL when it has no shorter form."))

(defun remote-failure-reason (condition)
  "Why CONDITION, a TUATARA.IO:FILE-SYSTEM-ERROR of work on another machine, was
signalled, in as few words as there are for it, to be shown on one line; the
place it concerns is not named."
  (or (and (typep condition 'sftp-broken) (sftp-broken-brief condition))
      (tuatara.io:file-system-error-reason condition)))

(define-condition sftp-left (tuatara.runtime:job-stopped) ()
  (:documentation "Signalled when work stopped while it waited to take back a
connection it had given up for a moment (SFTP-LET-OTHERS-IN): the connection is
another's now, and nothing of the work touches it again."))

(define-condition remote-too-large (sftp-refusal)
  ((size :initarg :size :reader remote-too-large-size))
  (:documentation "Signalled when a file holds SIZE octets, more than the work asked for may take."))

(defun sftp-condition (type link operation path reason arguments &rest initargs)
  "A condition of TYPE, not signalled: OPERATION on PATH, a path on LINK's
server, refused for the REASON FORMAT makes of ARGUMENTS, with INITARGS as well."
  (apply #'make-condition type :operation operation :path (remote-name (sftp-link-host link) path)
                               :reason (apply #'format nil reason arguments) initargs))

(defun sftp-refuse (link operation path reason &rest arguments)
  "Signal an SFTP-REFUSAL: OPERATION on PATH, a path on LINK's server,
refused for the REASON FORMAT makes of ARGUMENTS, the connection still good."
  (error (sftp-condition 'sftp-refusal link operation path reason arguments)))

(defun sftp-refused-as-p (condition code)
  "True when CONDITION, a refusal of a server, is its answer of the status CODE
\(*SFTP-STATUS-WORDS*): 2 for no such file, 3 for permission denied, 5 for a
request it took for a bad one."
  (and (typep condition 'sftp-refusal) (eql code (sftp-refusal-code condition))))

(defun remote-missing-p (condition)
  "True when CONDITION, a refusal of a server, says there is no such file."
  (sftp-refused-as-p condition 2))

(defun sftp-fail (link operation path reason &rest arguments)
  "Signal a TUATARA.IO:FILE-SYSTEM-ERROR: OPERATION on PATH, a path on LINK's
server, refused for the REASON FORMAT makes of ARGUMENTS."
  (error (sftp-condition 'tuatara.io:file-system-error link operation path reason arguments)))

(defun sftp-break (link operation path reason &rest arguments)
  "Signal an SFTP-BROKEN: OPERATION on PATH, a path on LINK's server, failed
for the REASON FORMAT makes of ARGUMENTS, the connection lost."
  (error (sftp-condition 'sftp-broken link operation path reason arguments)))

(defun sftp-await-ssh (link on-slow)
  "Wait until LINK's ssh has something to say or is gone, answering what it
asks meanwhile (ANSWER-SSH-QUESTION). Once that has taken
*SSH-CONNECTING-SECONDS*, ON-SLOW is called again and again until it gives
true. Returns the deadline for ssh's first answer: *REMOTE-SECONDS* after the
last question, as the time you take to answer does not count. A
FILE-SYSTEM-ERROR when a question goes unanswered."
  (let* ((fd (sftp-link-fd link))
         (asking (sftp-link-asking link))
         (fds (if asking (list fd (ssh-asking-question asking)) (list fd)))
         (deadline (tuatara.runtime:deadline-in *remote-seconds*))
         (slow-at (tuatara.runtime:deadline-in *ssh-connecting-seconds*))
         (slow nil))
    (loop
     (tuatara.runtime:job-check-stop)
     (let ((ready (tuatara.io:wait-for-fds fds (min 1/4 (max 0 (tuatara.runtime:seconds-left deadline))))))
       (cond ((and asking (consp ready) (member (ssh-asking-question asking) ready))
              (unless (answer-ssh-question asking)
                (sftp-break link "reach" "" "ssh's question was not answered: not connected"))
              (setf deadline (tuatara.runtime:deadline-in *remote-seconds*)))
             ((and (consp ready) (member fd ready)) (return deadline))
             ((tuatara.runtime:deadline-passed-p deadline) (return deadline))
             ((and (not slow) (tuatara.runtime:deadline-passed-p slow-at))
              (setf slow (funcall on-slow))))))))

(defun sftp-connect (link)
  "Connect LINK: ssh started, killed with the editor, what it asks put to
you when there is an editor to ask in (SFTP-AWAIT-SSH), and the version of the
protocol agreed. A FILE-SYSTEM-ERROR saying why when it cannot be. The echo
area says so while a connection takes more than a moment and someone still waits
for it: this work, or other work waiting for LINK, may be given up meanwhile."
  (let ((host (sftp-link-host link)) (said nil) (mine (remote-work-wanted)))
    (flet ((wanted-p () (or (funcall mine) (some #'funcall (sftp-link-wanting link)))))
      (unwind-protect
           (progn (sftp-start-ssh link)
                  (sftp-agree-version link (lambda ()
                                             (when (wanted-p) (setf said (say-connecting host #'wanted-p))))))
        (close-link-asking link)
        (when said (unsay-connecting said))))))

(defun sftp-start-ssh (link)
  "Start LINK's ssh, this end of its socket in LINK, ready to ask what it
needs when there is someone to ask (SSH-CAN-ASK-P); FILE-SYSTEM-ERROR when it
cannot be started."
  (let* ((host (sftp-link-host link))
         (program (system-ssh)))
    (when (host-refusal host) (sftp-fail link "reach" "" "~a" (host-refusal host)))
    (unless program (sftp-fail link "reach" "" "ssh is not installed in the system's directories of programs"))
    (setf (sftp-link-directory link) (new-private-directory (private-cache-directory "remote/")))
    (when (ssh-can-ask-p program)
      (setf (sftp-link-asking link) (open-ssh-asking (sftp-link-directory link) host)))
    (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
      (setf (sftp-link-fd link) mine
            (sftp-link-inbox link) (tuatara.frontend:make-inbox mine :editor)
            (sftp-link-outbox link) (tuatara.frontend:make-outbox))
      ;; ssh's end of the socket is the start's to close, even one given up on and finished later
      (let ((stream (sb-sys:make-fd-stream theirs :input t :output t :buffering :none :auto-close nil))
            (asking (sftp-link-asking link)))
        (setf (sftp-link-process link)
              (handler-case
                  (tuatara.io:start-program (cons program
                                                  (sftp-ssh-arguments host asking (sftp-link-directory link)))
                                            :input stream :output stream
                                            :error (ssh-error-path (sftp-link-directory link))
                                            :if-error-exists :supersede
                                            :environment (apply #'ssh-environment (ssh-asking-environment asking))
                                            :with-editor t :close-fds (list theirs))
                (tuatara.runtime:refusal (condition) (sftp-fail link "reach" "" "~a" condition))
                (error (condition) (sftp-fail link "reach" "" "ssh could not be started: ~a" condition))))))))

(defun sftp-agree-version (link on-slow)
  "Agree the protocol's version over LINK, its ssh just started, waiting for it as SFTP-AWAIT-SSH does."
  (sftp-put-packet link :init (list 3))
  (sftp-flush link "" "reach")
  (let ((inbox (sftp-link-inbox link)))
    (setf (tuatara.frontend:inbox-deadline inbox) (sftp-await-ssh link on-slow))
    (case (sftp-take-packet inbox)
      ((nil) (sftp-unreached link))
      (:version (multiple-value-bind (version extensions) (sftp-take-version inbox)
                  (unless (= version 3)
                    (sftp-fail link "reach" "" "its SFTP server speaks version ~d, not 3" version))
                  (setf (sftp-link-extensions link) extensions)))
      (t (tuatara.frontend:malformed "a first packet that is not its version")))))

(defun sftp-unreached (link)
  "Signal that LINK's server could not be reached, in what ssh wrote: that a
host key changed since ssh last saw it, which is refused and is never asked
about, is revoked, or is not known yet (SSH-REFUSAL-WORDS), with how to accept
that one when nobody could be asked; else ssh's log and the error output, said
to be, or to quote, what may be the server's (SSH-SAID-WORDS)."
  (let* ((directory (sftp-link-directory link)) (host (sftp-link-host link))
         (written (and directory (ssh-written directory))))
    (multiple-value-bind (words kind)
        (ssh-refusal-words written :host host :script (and directory (ssh-asking-script-path directory)))
      (if (member kind '(nil :unknown))
          (error (sftp-condition
                  'sftp-broken link "reach" ""
                  "ssh could not reach it~@[: ~a~]~:[~;; a machine whose key ssh does not know yet ~
                   is refused: connect once with ssh ~a and check its key~]"
                  (list (or words (ssh-said-words written host))
                        (and (null (sftp-link-asking link)) (eq kind :unknown))
                        host)
                  :brief (or words (ssh-said-briefly written host))))
          (sftp-break link "reach" "" "~a" words)))))

(defun sftp-put-packet (link kind fields)
  "Put a packet of KIND with FIELDS (SFTP-PUT) in LINK's outbox, numbered
as the next request unless it is :INIT; its number."
  (let* ((box (sftp-link-outbox link))
         (at (tuatara.frontend:outbox-fill box))
         (id (and (not (eq kind :init))
                  (setf (sftp-link-next-id link) (ldb (byte 32 0) (1+ (sftp-link-next-id link)))))))
    (tuatara.frontend:put-number box 0 4 :big-endian t)
    (tuatara.frontend:put-number box (second (assoc kind *sftp-types*)) 1 :big-endian t)
    (when id
      (tuatara.frontend:put-number box id 4 :big-endian t)
      (incf (sftp-link-waiting link)))
    (dolist (field fields) (sftp-put box field))
    (tuatara.text:octets-put-integer (tuatara.frontend:outbox-octets box) (- (tuatara.frontend:outbox-fill box) at 4) 4
                                   :at at :big-endian t)
    id))

(defun sftp-flush (link path operation)
  "Send what LINK's outbox holds, for OPERATION on PATH: a FILE-SYSTEM-ERROR
when the server takes none of it for *REMOTE-SECONDS*, or has gone."
  (case (tuatara.frontend:send-outbox (sftp-link-fd link) (sftp-link-outbox link) *remote-seconds*)
    (:stalled (sftp-break link operation path "the server took nothing for ~d second~:p" *remote-seconds*))
    ((nil) (sftp-unreached link))))

(defun sftp-answer (link ids path operation &key refusals)
  "Wait for the next answer of LINK's server, *REMOTE-SECONDS* at most: its
kind, what it says (SFTP-TAKE-ANSWER) and the number of the request it
answers, which must be one of IDS. An answer of :STATUS done or at the end
comes as its kind; another signals a FILE-SYSTEM-ERROR for OPERATION on
PATH saying why, or with REFUSALS comes as the kind :REFUSED and the
SFTP-REFUSAL, not signalled."
  (let ((inbox (sftp-link-inbox link)))
    (setf (tuatara.frontend:inbox-deadline inbox) (tuatara.runtime:deadline-in *remote-seconds*))
    (let ((kind (sftp-take-packet inbox)))
      (unless kind (sftp-unreached link))
      (when (eq kind :version) (tuatara.frontend:malformed "a second version"))
      (let ((id (tuatara.frontend:take-number inbox 4 :big-endian t)))
        (unless (member id ids) (tuatara.frontend:malformed "an answer to request ~d, not asked" id))
        (let ((said (sftp-take-answer inbox kind)))
          (decf (sftp-link-waiting link))
          (if (eq kind :status)
              (destructuring-bind (code words) said
                (case code
                  (0 (values :done nil id))
                  (1 (values :end nil id))
                  (t (let ((refusal (sftp-condition
                                     'sftp-refusal link operation path "~a~@[ (~a)~]"
                                     (list (if (< code (length *sftp-status-words*))
                                               (aref *sftp-status-words* code)
                                               (format nil "the server gave status ~d" code))
                                           ;; the server's words where ours say less than it may
                                           (and (plusp (length words)) (not (member code '(2 3 8)))
                                                (tuatara.display:shorten-told words 200)))
                                     :code code)))
                       (if refusals (values :refused refusal id) (error refusal))))))
              (values kind said id)))))))

(defun sftp-ask (link kind fields path operation)
  "Send LINK's server one request of KIND with FIELDS, and wait for its
answer (SFTP-ANSWER), for OPERATION on PATH: its kind and what it says."
  (let ((id (sftp-put-packet link kind fields)))
    (sftp-flush link path operation)
    (multiple-value-bind (answer said) (sftp-answer link (list id) path operation)
      (values answer said))))

(defun sftp-ask-each (link requests path operation)
  "Send LINK's server REQUESTS, each (KIND FIELDS), +SFTP-PIECES-AHEAD+ at a
time before waiting for their answers, for OPERATION on PATH. KIND is one of
those whose answers stand apart from the packet they came in: :STAT, :LSTAT
and :FSTAT, answered by :ATTRS, or :READLINK and :REALPATH, answered by
:NAME; an answer of another kind breaks the protocol. The answers, in the
order asked, each (KIND . WHAT) as SFTP-ANSWER gives them, or for a request
the server refused, the SFTP-REFUSAL itself, not signalled. A request of
another kind is refused, with nothing sent. Stopped between lots when the job
doing it is asked to stop."
  (let ((results '())
        ;; each request with the kind of its answer, every kind known before anything is sent
        (requests (loop for (kind fields) in requests
                        collect (list kind fields
                                      (case kind
                                        ((:stat :lstat :fstat) :attrs)
                                        ((:readlink :realpath) :name)
                                        (t (refuse "~(~a~) is not a request SFTP-ASK-EACH can send" kind)))))))
    (loop while requests
          do (let* ((wanted (make-hash-table))
                    (ids (loop repeat +sftp-pieces-ahead+
                               while requests
                               collect (destructuring-bind (kind fields answer) (pop requests)
                                         (let ((id (sftp-put-packet link kind fields)))
                                           (setf (gethash id wanted) answer)
                                           id))))
                    (answers (make-hash-table)))
               (sftp-flush link path operation)
               (loop while (/= (hash-table-count answers) (length ids))
                     do (multiple-value-bind (kind said id)
                            (sftp-answer link (remove-if (lambda (id) (nth-value 1 (gethash id answers))) ids)
                                         path operation :refusals t)
                          (unless (or (eq kind :refused) (eq kind (gethash id wanted)))
                            (tuatara.frontend:malformed "~(~a~) where ~(~a~) was asked for" kind (gethash id wanted)))
                          (setf (gethash id answers) (if (eq kind :refused) said (cons kind said)))))
               (dolist (id ids) (push (gethash id answers) results))
               (tuatara.runtime:job-check-stop)))
    (nreverse results)))

(defvar *remote-cancel* nil
  "A cons whose car turns true when the work on this thread with a server is
no longer wanted, or a function of no arguments that then gives true; NIL for
work that is only stopped as a job is. Any thread may call the function, several
at once, also for a moment after the work has ended (REMOTE-WORK-WANTED): it
only looks, quickly, and changes nothing.")

(defun remote-work-wanted ()
  "A function of no arguments, for any thread to call, true while the work on this
thread with a server is wanted: neither its job asked to stop nor the work
itself cancelled (*REMOTE-CANCEL*)."
  (let ((cancel *remote-cancel*) (stop (tuatara.runtime:current-job-cancel)))
    (lambda () (not (or (car stop) (if (functionp cancel) (funcall cancel) (car cancel)))))))

(defun remote-cancelled-p ()
  "True when the work on this thread with a server is to end: its job was asked
to stop, or it is no longer wanted (REMOTE-WORK-WANTED)."
  (not (funcall (remote-work-wanted))))

(defun call-holding-sftp-link (link function)
  "Call FUNCTION, of no arguments, holding LINK's lock, and return what it
returns. Whoever holds the lock is waited for, a quarter of a second at a time,
with LINK told of the wait (SFTP-LINK-WANTING). The wait ends, the lock not
taken, as a job asked to stop does, once the job doing the work is asked to stop
or the work is no longer wanted (*REMOTE-CANCEL*). The lock is let go however
FUNCTION ends, and a stop that comes just as the lock is taken leaves it free
too."
  (let ((wanted (remote-work-wanted)))
    (flet ((waited ()
             ;; when the lock is taken or the wait ends, however far it came
             (sb-sys:without-interrupts
               (sb-ext:atomic-update (sftp-link-wanting link) (lambda (waiting) (remove wanted waiting))))))
      (unwind-protect
           (progn
             (sb-sys:without-interrupts
               (sb-ext:atomic-update (sftp-link-wanting link) (lambda (waiting) (cons wanted waiting))))
             (loop
               ;; taken and let go as one step, which no stop comes between
               (sb-thread:with-mutex ((sftp-link-lock link) :timeout 1/4)
                 (waited)
                 (return (funcall function)))
               (unless (funcall wanted) (error 'tuatara.runtime:job-stopped))))
        (waited)))))

(defun sftp-lost-p (condition)
  "True when CONDITION says the connection to a server is lost or broken: an
SFTP-BROKEN, or what the server sent breaking the protocol or coming too late."
  (typep condition '(or sftp-broken tuatara.frontend:malformed-message)))

(defun call-with-sftp (host path operation function)
  "Call FUNCTION with the connection to HOST's SFTP server, connected first
when it is not, holding it alone; for OPERATION on PATH. A server that breaks
the protocol, or does not answer in time, has its connection closed and an
SFTP-BROKEN signalled saying so; so has one left with a request half asked
or answered, the work stopped or failed meanwhile. Any other condition
FUNCTION is left by with no answer still to come, a server's refusal, a stop
or an error here, leaves the connection good. Work stopped or no longer
wanted while it waits for the connection (CALL-HOLDING-SFTP-LINK), or by the
time the connection is free, stops there, connecting to nothing."
  (let ((link (sftp-link host)) (ended nil) (lost nil) (left nil))
    (call-holding-sftp-link
     link
     (lambda ()
       (when (remote-cancelled-p) (error 'tuatara.runtime:job-stopped))
       (unwind-protect
            (handler-case
                (multiple-value-prog1
                    (progn (unless (sftp-link-fd link)
                             (sftp-connect link)
                             (sftp-take-away-left link))
                           (sftp-let-go-left link)
                           (handler-bind (((or error tuatara.runtime:job-stopped)
                                           ;; refused, stopped or failed here between requests, the connection
                                           ;; stays good
                                           (lambda (condition)
                                             (setf ended t)
                                             (when (sftp-lost-p condition)
                                               (setf lost t))
                                             (when (typep condition 'sftp-left)
                                               (setf left t)))))
                             (funcall function link)))
                  (setf ended t))
              (tuatara.frontend:malformed-message (condition)
                (sftp-close link)
                (sftp-break link operation path "~:[the server broke the protocol: ~a~;~*it did not answer ~
                                                 within ~d second~:p~]"
                            (typep condition 'tuatara.frontend:message-timeout)
                            (tuatara.frontend:malformed-message-reason condition) *remote-seconds*)))
         ;; answers still to come, or a connection begun again and not finished, are never read: closed; one
         ;; left to another is not touched
         (unless (or left (and ended (not lost) (sftp-link-fd link) (zerop (sftp-link-waiting link))))
           (sftp-close link)))))))

;;; Requests

(defun left-temporary-p (path)
  "True when PATH, a path on a server, begins with / and names a file as
SFTP-REPLACE names the new file it writes beside another: a dot, that file's
name, a dot, then one to thirteen capital letters and figures."
  (and (plusp (length path)) (char= #\/ (char path 0))
       (cl-ppcre:scan "^\\..+\\.[0-9A-Z]{1,13}$" path :start (1+ (position #\/ path :from-end t)))
       t))

(defun parse-left-temporary-line (line)
  "The entry LINE of the list of new files left on servers writes, (HOST
PATH), or NIL for a line that makes no sense: HOST a machine as ssh takes it
\(HOST-REFUSAL), PATH a new file there named as SFTP-REPLACE names one
\(LEFT-TEMPORARY-P), written as ESCAPE-PATH writes it. Fields after them are
passed over (STATE-LINE-FIELDS)."
  (let ((fields (state-line-fields line)))
    (when (<= 2 (length fields))
      (let ((host (first fields)) (path (unescape-path (second fields))))
        (and (null (host-refusal host)) (left-temporary-p path) (list host path))))))

(defun left-temporary-line (entry)
  "The line of the list of new files left on servers for ENTRY, (HOST PATH)."
  (state-fields-line (list (first entry) (escape-path (second entry)))))

(defun left-temporary-name (entry)
  "The name of the file ENTRY, (HOST PATH), of the list of new files left on
servers is about, as it is written to visit it (REMOTE-NAME)."
  (remote-name (first entry) (second entry)))

(define-state-list *left-temporaries* "remote-left" 'parse-left-temporary-line 'left-temporary-line nil
  :header (format nil "# The new files a write left on another machine beside the file it was to replace,~%~
                       # the connection lost before they could be taken away: the machine as ssh takes it,~%~
                       # and the path there. Each is taken away the next time Tuatara connects there.~%")
  :path-of 'left-temporary-name :fields 2 :trust t
  :line-key (lambda (line)
              (let ((fields (state-line-fields line)))
                (and (<= 2 (length fields)) (remote-name (first fields) (unescape-path (second fields)))))))

(defun sftp-take-away-left (link)
  "Take away on LINK's server, just connected, each new file a write left
beside the file it was to replace, the connection lost before it could be
\(SFTP-REPLACE): those of this session, and those kept from an earlier one
\(*LEFT-TEMPORARIES*). Only a plain file, not a link nor a directory, still
named as SFTP-REPLACE names one (LEFT-TEMPORARY-P), is taken away; one gone,
or no longer such a file, is left as it is and leaves the list. One the server
will not take away, or will not say what it is, is noted in the debug log and
tried again the next time a session connects there; it is there still, named
as the file it was to replace with a dot before it and random letters after."
  (let* ((host (sftp-link-host link))
         (kept (loop for (from path) in (state-list-entries *left-temporaries*)
                     when (string= from host) collect path))
         (settled '()))
    (dolist (temporary (remove-duplicates (append (shiftf (sftp-link-left link) '()) kept) :test #'string=))
      (handling-errors-reported ("taking away ~a, left by a write" (remote-name host temporary))
          (progn (when (and (left-temporary-p temporary)
                            (eq :regular (remote-kind (sftp-attributes link temporary :follow nil))))
                   (sftp-done link :remove (list temporary) temporary "remove"))
                 (push temporary settled))
        (sftp-refusal () nil)))
    (state-list-drop *left-temporaries* (loop for path in settled
                                              when (member path kept :test #'string=)
                                                collect (remote-name host path)))))

(defun sftp-handle (link kind fields path operation)
  "A handle of LINK's server, from a request of KIND (:OPEN or :OPENDIR) with FIELDS."
  (multiple-value-bind (answer handle) (sftp-ask link kind fields path operation)
    (unless (eq answer :handle) (tuatara.frontend:malformed "~(~a~) where a handle was asked for" answer))
    handle))

(defun sftp-let-go (link handle path)
  "Close HANDLE on LINK's server."
  (sftp-ask link :close (list handle) path "close"))

(defun sftp-let-go-left (link)
  "Close on LINK's server, held now, the handles work left open when it was
stopped while another held the connection (SFTP-LEFT); those of a connection
closed since went with it. One the server will not close is let go of."
  (let ((left (loop (let ((old (sftp-link-handles-left link)))
                      (when (eq old (sb-ext:compare-and-swap (sftp-link-handles-left link) old '()))
                        (return old))))))
    (loop for (generation . handle) in left
          when (= generation (sftp-link-generation link))
            do (handler-case (sftp-let-go link handle "")
                 (sftp-refusal () nil)))))

(defun sftp-with-handle (link kind fields path operation function)
  "What FUNCTION returns, called with a handle of LINK's server from a
request of KIND (:OPEN or :OPENDIR) with FIELDS, for OPERATION on PATH, the
handle closed after; closed too as FUNCTION is left for an error, the
server's refusal or one here, or the work being stopped, while no answer is
still to come over the connection, which then stays good. A connection broken is
closed whole, the handle with it (CALL-WITH-SFTP). Work stopped while another
held the connection (SFTP-LEFT) leaves the handle to be closed when the
connection is held again (SFTP-LET-GO-LEFT). The handle is closed once at
most."
  (let* ((handle (sftp-handle link kind fields path operation))
         (generation (sftp-link-generation link))
         (closed nil))
    (multiple-value-prog1
        (handler-bind (((or error tuatara.runtime:job-stopped)
                        (lambda (condition)
                          (cond ((or closed (sftp-lost-p condition)))
                                ((typep condition 'sftp-left)
                                 (setf closed t)
                                 (sb-ext:atomic-push (cons generation handle) (sftp-link-handles-left link)))
                                ((and (sftp-link-fd link) (zerop (sftp-link-waiting link)))
                                 (setf closed t)
                                 (handler-case (sftp-let-go link handle path)
                                   (sftp-refusal () nil)))))))
          (funcall function handle))
      (unless closed
        (setf closed t)
        (sftp-let-go link handle path)))))

(defun sftp-done (link kind fields path operation)
  "Ask LINK's server a request of KIND with FIELDS, which it answers done."
  (unless (eq :done (sftp-ask link kind fields path operation))
    (tuatara.frontend:malformed "an answer of another kind where done was asked for")))

(defun sftp-attributes (link path &key (follow t) handle)
  "The attributes of the file at PATH on LINK's server (SFTP-TAKE-ATTRIBUTES),
or with HANDLE of the file it has open; with FOLLOW NIL, those of a link
itself. NIL when there is no such file."
  (handler-case
      (multiple-value-bind (answer attributes)
          (sftp-ask link (cond (handle :fstat) (follow :stat) (t :lstat)) (list (or handle path)) path "examine")
        (unless (eq answer :attrs) (tuatara.frontend:malformed "~(~a~) where attributes were asked for" answer))
        attributes)
    (sftp-refusal (condition)
      (if (remote-missing-p condition) nil (error condition)))))

(defun remote-clean-name-p (name)
  "True when NAME, from a server, shows as it is, with no control character,
line separator nor one that could turn round or hide what it says
\(TUATARA.FRONTEND:SHOWN-WORDS), and holds no raw byte that is not UTF-8. A
soft hyphen or a filler in it is shown by its code."
  (and (string= name (tuatara.frontend:shown-words name))
       (notany (lambda (c) (<= #xDC80 (char-code c) #xDCFF)) name)))

(defun sftp-real-path (link path)
  "Where PATH leads on LINK's server, every link followed, from the root, as
the server says it; refused when that would not show as it is
\(REMOTE-CLEAN-NAME-P)."
  (multiple-value-bind (answer names) (sftp-ask link :realpath (list path) path "find")
    (unless (and (eq answer :name) (= 1 (length names)) (uiop:string-prefix-p "/" (car (first names))))
      (tuatara.frontend:malformed "a path not from the root where one was asked for"))
    (let ((real (car (first names))))
      (unless (remote-clean-name-p real)
        (sftp-refuse link "find" path "it leads to a path that would not show as it is: ~a" (escape-controls real)))
      real)))

(defun sftp-extension-p (link name)
  "True when LINK's server offers the extension NAME."
  (and (member name (sftp-link-extensions link) :test #'string=) t))

;;; What the rest of the editor asks

(defun remote-attributes (host path &key (follow t))
  "The attributes of the file at PATH on HOST, as SFTP-TAKE-ATTRIBUTES gives
them, a link's own with FOLLOW NIL; NIL when there is no such file."
  (call-with-sftp host path "examine" (lambda (link) (sftp-attributes link path :follow follow))))

(defun remote-real-path (host path)
  "Where PATH leads on HOST, links followed, from the root; \"\" or . for the home directory there."
  (call-with-sftp host path "find" (lambda (link) (sftp-real-path link (if (string= path "") "." path)))))

(defun remote-kept-real-path (host path)
  "Where PATH leads on HOST, as REMOTE-REAL-PATH says, or NIL when it is not
there: once found, kept with the connection to HOST and not asked again over
it; an answer not had is asked again each time, and any other refusal is
signalled."
  (call-with-sftp host path "find"
                  (lambda (link)
                    (let ((kept (sftp-link-real-paths link)))
                      (or (gethash path kept)
                          (let ((real (handler-case (sftp-real-path link path)
                                        (sftp-refusal (condition)
                                          (if (remote-missing-p condition) nil (error condition))))))
                            (when real (setf (gethash path kept) real))
                            real))))))

(defun remote-kind (attributes)
  "The kind of file ATTRIBUTES give, one of those TUATARA.IO:STAMP-KIND tells a
file here by: :REGULAR, :DIRECTORY, :SYMLINK, or :OTHER for any other; NIL when
they do not say."
  (let ((permissions (getf attributes :permissions)))
    (and permissions
         (let ((kind (tuatara.io:mode-kind permissions)))
           (if (member kind '(:directory :regular :symlink)) kind :other)))))

(defun sftp-each-name (link handle directory operation function)
  "Call FUNCTION with each entry (NAME . ATTRIBUTES) LINK's server lists of
DIRECTORY, open as HANDLE, for OPERATION, . and .. among them, until FUNCTION
gives true: what it gave. :CUT once the server has given more than
*SFTP-MOST-LISTED* names and two, . and .. counted and an answer of no names
counting as one, so that a server answering without end is asked that many
times at most; NIL when the listing ends first. Stopped between answers, as a job
asked to stop is, when the job doing it is asked to stop or the work is no
longer wanted (*REMOTE-CANCEL*)."
  (let ((given 0) (most (+ *sftp-most-listed* 2)))
    (loop
     (multiple-value-bind (answer names) (sftp-ask link :readdir (list handle) directory operation)
       (when (eq answer :end) (return nil))
       (unless (eq answer :name) (tuatara.frontend:malformed "~(~a~) where names were asked for" answer))
       (dolist (entry names)
         (let ((found (funcall function entry)))
           (when found (return-from sftp-each-name found))))
       (when (> (incf given (max 1 (length names))) most)
         (return :cut))
       (when (remote-cancelled-p) (error 'tuatara.runtime:job-stopped))))))

(defun remote-listing (host directory)
  "The entries of DIRECTORY on HOST, a path ending in /, each (NAME . ATTRIBUTES),
. and .. left out, in the server's order; with true as a second value when
it was cut at *SFTP-MOST-LISTED* entries, or *SFTP-MOST-LISTED-CHARACTERS*
characters of names, or the server gave that many answers without ending
\(SFTP-EACH-NAME)."
  (call-with-sftp
   host directory "list"
   (lambda (link)
     (sftp-with-handle
      link :opendir (list directory) directory "list"
      (lambda (handle)
        (let* ((entries '()) (count 0) (characters 0)
               (cut (sftp-each-name link handle directory "list"
                                    (lambda (entry)
                                      (let ((more (+ characters (length (car entry)))))
                                        (cond ((member (car entry) '("." "..") :test #'string=) nil)
                                              ;; an entry that would pass a bound is left out and ends the list
                                              ((or (>= count *sftp-most-listed*) (> more *sftp-most-listed-characters*))
                                               :over)
                                              (t (push entry entries)
                                                 (incf count)
                                                 (setf characters more)
                                                 nil)))))))
          (values (nreverse entries) (and cut t))))))))

(defconstant +remote-first-part+ (* 1024 1024)
  "Octets of the start of a large file on another machine read before it opens.")

(defconstant +remote-tail-opening+ (* 64 1024)
  "Octets of the end of a large file on another machine read before it opens.")

(define-record (arrival (:constructor make-arrival (size &key opening in-order)) (:copier nil))
  "How a file on another machine being read in pieces stands: SIZE, the
octets it holds there as it was opened; END, where it has been found to end,
SIZE unless the server gave no more past it; ARRIVED, the stretches (START .
END) here, in order, none touching another, a new list for each piece, never
changed in place, so that any thread may read it; WANTED, the stretch (START
. END) to read before the rest, or NIL; OPENING, true while only the file's
first part is to be read, the rest after it has opened; IN-ORDER, true to
read from the start to the end, nothing out of turn."
  (size 0 :type fixnum :read-only t :documentation "The octets ARRIVAL's file holds there, as it was opened.")
  (end 0 :type fixnum :documentation "Where ARRIVAL's file has been found to end.")
  (arrived '() :type list :documentation "The stretches (START . END) of ARRIVAL's file that are here.")
  (wanted nil :documentation "The stretch (START . END) of ARRIVAL's file to read first, or NIL.")
  (opening nil :documentation "True while only the first part of ARRIVAL's file is to be read.")
  (in-order nil :read-only t :documentation "True when ARRIVAL's file is read from start to end, nothing out of turn."))

(setf (documentation 'make-arrival 'function) "An ARRIVAL of a file of SIZE octets, none of it here yet.")

(defun arrival-add (arrival start end)
  "Note that the octets of ARRIVAL's file from START below END are here."
  (setf (arrival-arrived arrival) (tuatara.text:merge-ranges (cons (cons start end) (arrival-arrived arrival)))))

(defun arrival-complete-p (arrival)
  "True when all of ARRIVAL's file, as far as it was found to go, is here."
  (let ((arrived (arrival-arrived arrival)))
    (or (zerop (arrival-end arrival))
        (and arrived (zerop (car (first arrived))) (>= (cdr (first arrived)) (arrival-end arrival))))))

(defun arrival-holes (arrival)
  "The stretches (START . END) of ARRIVAL's file not here yet, in order."
  (let ((at 0) (holes '()))
    (loop for (start . end) in (arrival-arrived arrival)
          do (when (< at start) (push (cons at start) holes))
          (setf at (max at end)))
    (when (< at (arrival-size arrival)) (push (cons at (arrival-size arrival)) holes))
    (nreverse holes)))

(defun arrival-absent (arrival from to asked)
  "The offset of the first piece of ARRIVAL's file from FROM below TO that is
neither here nor among ASKED, a list of offsets, or NIL. Pieces are
+SFTP-PIECE+ octets from a multiple of it, but for the rest of one of which
only the start is here, which begins where what is here ends."
  (let ((at (* +sftp-piece+ (floor from +sftp-piece+)))
        (to (min to (arrival-end arrival)))
        (arrived (arrival-arrived arrival)))
    (loop while (< at to)
          do (let ((covering (find-if (lambda (range) (and (<= (car range) at) (< at (cdr range)))) arrived)))
               (cond (covering (setf at (cdr covering)))
                     ((member at asked) (setf at (* +sftp-piece+ (1+ (floor at +sftp-piece+)))))
                     (t (return at)))))))

(defun arrival-piece-length (arrival offset)
  "The octets of the piece of ARRIVAL's file at OFFSET (ARRIVAL-ABSENT): up
to the next multiple of +SFTP-PIECE+, or the end of the file."
  (- (min (* +sftp-piece+ (1+ (floor offset +sftp-piece+))) (arrival-end arrival)) offset))

(defun arrival-next (arrival asked)
  "The offset of the piece of ARRIVAL's file to ask for next, none of ASKED,
or NIL: first what a window wants (ARRIVAL-WANTED), then the start, then the
end (as much as the file reads back quickly, +KEPT-ENDS+, a little of it
while it opens), then the first piece not here going on from the start."
  (let ((wanted (arrival-wanted arrival)) (size (arrival-size arrival)))
    (when (arrival-in-order arrival)
      (return-from arrival-next (arrival-absent arrival 0 size asked)))
    (or (and wanted (arrival-absent arrival (car wanted) (cdr wanted) asked))
        (arrival-absent arrival 0 +remote-first-part+ asked)
        (let ((tail (min (if (arrival-opening arrival) +remote-tail-opening+ tuatara.text:+kept-ends+) size)))
          (arrival-absent arrival (- size tail) size asked))
        (and (not (arrival-opening arrival)) (arrival-absent arrival 0 size asked)))))

(defun sftp-let-others-in (link)
  "With no answer waited for: give up LINK's connection a moment when another
thread waits for it, so that a long transfer does not hold up other work on
that server, and take it back; a FILE-SYSTEM-ERROR when it was closed
meanwhile, even when connected again, the handles of the old connection being
of no use on the new. Taking it back waits a quarter of a second at a time,
ending as a job asked to stop does once the job doing the work is asked to
stop or the work is no longer wanted (*REMOTE-CANCEL*): SFTP-LEFT is then
signalled, the connection not held, its handles left to be closed when it
is held again (SFTP-WITH-HANDLE)."
  (when (sftp-link-wanting link)
    (let ((generation (sftp-link-generation link)))
      (sb-thread:release-mutex (sftp-link-lock link))
      (sb-thread:thread-yield)
      (sleep 1/100)
      (loop until (sb-thread:grab-mutex (sftp-link-lock link) :timeout 1/4)
            do (when (remote-cancelled-p)
                 (error 'sftp-left)))
      (unless (and (sftp-link-fd link) (= generation (sftp-link-generation link)))
        (sftp-unreached link)))))

(defconstant +remote-most-arriving+ (ash 1 46)
  "The most octets a server may say a file holds and have it read, or opened
before it has all come: what can be mapped into memory, however little of it
ever comes.")

(defun remote-check-room (copy wanted)
  "Refuse to go on reading into COPY when the file system holding it would be
left with less than TUATARA.IO:*SNAPSHOT-FREE-MARGIN* free, WANTED octets more being written."
  (let ((free (tuatara.io:free-octets (tuatara.io:parent-path copy))))
    (when (and free (< free (+ wanted tuatara.io:*snapshot-free-margin*)))
      (refuse "there is no room for the rest here: ~a free, ~a more to come"
              (octets-words free) (octets-words wanted)))))

(defun sftp-size-to-read (link path attributes most)
  "How many octets ATTRIBUTES say the file at PATH holds, on the connection
LINK. Refused when they do not say or say more than +REMOTE-MOST-ARRIVING+,
and with REMOTE-TOO-LARGE when MOST is given and the file holds more."
  (let ((size (or (getf attributes :size)
                  (sftp-fail link "read" path "the server does not say its size"))))
    (when (> size +remote-most-arriving+)
      (sftp-refuse link "read" path "the server says it holds ~a, more than can be read" (octets-words size)))
    (when (and most (> size most))
      (error (sftp-condition 'remote-too-large link "read" path "it holds ~a, more than ~a"
                             (list (octets-words size) (octets-words most)) :size size)))
    size))

(defun sftp-arrival-opened (link path attributes most arrival room)
  "The ARRIVAL of the file at PATH on LINK's server, just opened with
ATTRIBUTES, ready to be read: a new one, read in order, when ARRIVAL is NIL.
Refused when it is not a file, holds more than MOST or than can be read
\(SFTP-SIZE-TO-READ), or is not of ARRIVAL's size; with ROOM, the path of the
copy here, also when the file system holding it has no room for what is
still to come (REMOTE-CHECK-ROOM)."
  (let* ((size (sftp-size-to-read link path attributes most))
         (arrival (or arrival (make-arrival size :in-order t))))
    (unless (eq (remote-kind attributes) :regular) (sftp-fail link "read" path "it is not a file"))
    (unless (= size (arrival-size arrival))
      (sftp-fail link "read" path "it changed on the server as it was being read"))
    (setf (arrival-end arrival) size)
    (when room
      (remote-check-room room (tuatara.text:ranges-octets (arrival-holes arrival))))
    arrival))

(defun remote-download (host path fd &key arrival on-piece most room)
  "Read the file at PATH on HOST into the file open as FD, each piece where it
belongs, +SFTP-PIECE+ octets at a time, +SFTP-PIECES-AHEAD+ asked for before
their answers come. As many octets are read as the server said the file holds
as it was opened. Its connection is given up to other work between these when
some waits for it. The work stops between pieces when the job doing it is asked
to stop. With ARRIVAL, an ARRIVAL of that file, the pieces are read as it says
\(ARRIVAL-NEXT) until it has all that is asked of it, ON-PIECE, a function of
none, called as each lot comes, and the file is refused when it is not as
ARRIVAL has it. With MOST, a file the server says holds more octets is refused
before any is read; the work stops, as a job asked to stop does, once
*REMOTE-CANCEL* says so. A file that ends before the size the server gave as
it was opened is refused once read, never taken for the whole of it. With
ROOM, the path of the file FD is open as, the read is refused before any piece
is asked for when the file system holding it has no room for what is still to
come, by the size given as the file was opened (REMOTE-CHECK-ROOM). Its
attributes then, as SFTP-TAKE-ATTRIBUTES gives them."
  (call-with-sftp
   host path "read"
   (lambda (link)
     (sftp-with-handle
      link :open (list path 1 '(:attributes ())) path "read"
      (lambda (handle)
        (let* ((attributes (sftp-attributes link path :handle handle))
               (arrival (sftp-arrival-opened link path attributes most arrival room))
               (asked (make-hash-table)))
          (flet ((offsets () (loop for (offset) being the hash-values of asked collect offset)))
            (flet ((top-up ()
                     (loop while (< (hash-table-count asked) +sftp-pieces-ahead+)
                           do (let ((offset (arrival-next arrival (offsets))))
                                (unless offset (return))
                                (sftp-ask-piece link handle asked offset (arrival-piece-length arrival offset)))))
                   (finished ()
                     (and (zerop (hash-table-count asked))
                          (if (arrival-opening arrival)
                              (null (arrival-next arrival '()))
                              (arrival-complete-p arrival)))))
              ;; a file read in order keeps as many asked as it may; one read for a window goes
              ;; a lot at a time, so that what is wanted next is chosen afresh, and others can get in
              ;; whether to stop looked at once a turn: nothing asked once it turns true, nothing is waited for
              (loop for stop = (remote-cancelled-p)
                    until (finished)
                    do (when (and (not stop)
                                  (or (zerop (hash-table-count asked))
                                      (and (arrival-in-order arrival) (null (sftp-link-wanting link)))))
                         (top-up))
                       (when (zerop (hash-table-count asked))
                         (return))
                       (sftp-take-piece link handle asked path
                                        (lambda (offset octets start end)
                                          (tuatara.io:write-octets fd octets :start start :end end :path path
                                                                             :at offset)
                                          (arrival-add arrival offset (+ offset (- end start))))
                                        ;; the file is shorter now than it was as opened
                                        (lambda (offset)
                                          (setf (arrival-end arrival) (min (arrival-end arrival) offset)))
                                        :rest (not stop))
                       (when (zerop (hash-table-count asked))
                         (when on-piece (funcall on-piece))
                         (sftp-let-others-in link)))
              (when (remote-cancelled-p) (error 'tuatara.runtime:job-stopped))
              (when (< (arrival-end arrival) (arrival-size arrival))
                (sftp-refuse link "read" path "it became shorter on the server while it was read"))))
          attributes))))))

(defun sftp-ask-piece (link handle asked offset length)
  "Ask LINK's server for LENGTH octets at OFFSET of the file open as HANDLE,
the request kept in ASKED, a table of the requests not yet answered, as
\(OFFSET . LENGTH) by its number; sent with the next flush."
  (setf (gethash (sftp-put-packet link :read (list handle (list :u64 offset) length)) asked)
        (cons offset length)))

(defun sftp-take-piece (link handle asked path take ended &key (rest t))
  "Send what was asked of LINK's server, wait for the answer to one of the
requests in ASKED (SFTP-ASK-PIECE) for the file at PATH, open as HANDLE, and
take it off ASKED. Data is given to TAKE, a function of the offset it is at,
an octet vector and where in it the data begins and ends, once checked to be
of one octet at least and no more than was asked; with REST, as standard, the
rest of a piece given short is asked for again. The end of the file is given
to ENDED, a function of the offset asked for. Anything else is malformed."
  (sftp-flush link path "read")
  (multiple-value-bind (answer data id)
      (sftp-answer link (loop for id being the hash-keys of asked collect id) path "read")
    (destructuring-bind (offset . length) (gethash id asked)
      (remhash id asked)
      (case answer
        (:end (funcall ended offset))
        (:data (let ((got (- (cdr data) (car data))))
                 (unless (<= 1 got length)
                   (tuatara.frontend:malformed "~d octets where at most ~d were asked for" got length))
                 (funcall take offset (tuatara.frontend:inbox-octets (sftp-link-inbox link)) (car data) (cdr data))
                 (when (and rest (< got length))
                   (sftp-ask-piece link handle asked (+ offset got) (- length got)))))
        (t (tuatara.frontend:malformed "~(~a~) where data was asked for" answer))))))

(defun remote-read-stretches (host path stretches)
  "The octets of the file at PATH on HOST in each of STRETCHES, read through
one handle, +SFTP-PIECES-AHEAD+ pieces (of +SFTP-PIECE+ octets) asked before
their answers are waited for: a list of octet vectors, one for each stretch,
a cons of its start and end, in order. Refused, as a read is, when the file
there ends before a stretch does. Stopped when the work is cancelled or the
job is asked to stop."
  (call-with-sftp
   host path "read"
   (lambda (link)
     (sftp-with-handle
      link :open (list path 1 '(:attributes ())) path "read"
      (lambda (handle)
        (loop for (start . end) in stretches
              collect (let ((octets (make-array (- end start) :element-type '(unsigned-byte 8)))
                            (asked (make-hash-table))
                            (next start))
                        (loop
                          (loop while (and (< next end) (< (hash-table-count asked) +sftp-pieces-ahead+))
                                do (let ((length (min +sftp-piece+ (- end next))))
                                     (sftp-ask-piece link handle asked next length)
                                     (incf next length)))
                          (when (zerop (hash-table-count asked)) (return))
                          (sftp-take-piece link handle asked path
                                           (lambda (offset inbox from to)
                                             (replace octets inbox :start1 (- offset start) :start2 from :end2 to))
                                           (lambda (offset)
                                             (declare (ignore offset))
                                             (sftp-fail link "read" path "it ends before ~d" end)))
                          (when (remote-cancelled-p) (error 'tuatara.runtime:job-stopped)))
                        octets)))))))

(defvar *sftp-octets-sent* nil
  "A cons whose car SFTP-SEND-OCTETS sets to the octets sent so far, for the
work that shows its progress; NIL for none.")

(defun sftp-send-octets (link handle fd size path)
  "Write the SIZE octets of the file open as FD to the file open as HANDLE
on LINK's server, PATH, from its start, a piece of +SFTP-PIECE+ octets at a
time, +SFTP-PIECES-AHEAD+ sent before their answers come; stopped between
pieces when the job doing it is asked to stop."
  (let ((asked '()) (sent 0) (piece (make-array +sftp-piece+ :element-type '(unsigned-byte 8))))
    (loop while (or (< sent size) asked)
          do (loop while (and (< sent size) (< (length asked) +sftp-pieces-ahead+))
                   do (let ((count (tuatara.io:read-fd-at fd piece sent :end (min +sftp-piece+ (- size sent))
                                                          :path path)))
                        (when (zerop count) (sftp-fail link "write" path "its copy here ended early"))
                        (push (sftp-put-packet link :write (list handle (list :u64 sent) (list :octets piece 0 count)))
                              asked)
                        (incf sent count)))
          (when *sftp-octets-sent* (setf (car *sftp-octets-sent*) sent))
          (sftp-flush link path "write")
          (multiple-value-bind (answer said id) (sftp-answer link asked path "write")
            (declare (ignore said))
            (unless (eq answer :done) (tuatara.frontend:malformed "~(~a~) to a write" answer))
            (setf asked (remove id asked)))
          (tuatara.runtime:job-check-stop))))

(defun sftp-to-disk (link handle path)
  "Have LINK's server put what the file open as HANDLE holds on its disk, when it offers that (fsync@openssh.com)."
  (when (sftp-extension-p link "fsync@openssh.com")
    (sftp-done link :extended (list "fsync@openssh.com" handle) path "write")))

(defun sftp-entry-attributes (link path)
  "The attributes PATH's entry has in the listing of its directory on LINK's
server, with :LINKS, the count of its names, when the server's long name of
it says it (SFTP-LONG-NAME-LINKS); NIL when it is not listed. The directory is
read until the entry comes, as far as a listing goes at most (SFTP-EACH-NAME)."
  (multiple-value-bind (directory name) (tuatara.io:path-directory-and-name path)
    (sftp-with-handle
     link :opendir (list directory) directory "examine"
     (lambda (handle)
       (let ((found (sftp-each-name link handle directory "examine"
                                    (lambda (entry) (and (string= (car entry) name) entry)))))
         (and (consp found) (cdr found)))))))

(defun sftp-owner-refusal (link handle path like)
  "Why the new file open as HANDLE at PATH on LINK's server cannot be given
the owner and group LIKE, attributes, say, in words; NIL when it has them,
given them by the server if need be."
  (let ((uid (getf like :uid)) (gid (getf like :gid)) (made (sftp-attributes link path :handle handle)))
    (unless (or (null uid) (and (eql uid (getf made :uid)) (eql gid (getf made :gid))))
      (handler-case
          (progn (sftp-done link :fsetstat (list handle (list :attributes (list :uid uid :gid gid))) path "write")
                 nil)
        (sftp-refusal () "a new file could not be given its owner and group")))))

(defun sftp-replace (link path fd size permissions like check &optional vet)
  "Write the SIZE octets of the file open as FD into a new file beside PATH
on LINK's server, made with PERMISSIONS (else the server's own), and rename
it over PATH once CHECK, a function of no arguments, signals nothing; NIL
once done. With LIKE, attributes, the new file is first given their owner
and group, and once written exactly PERMISSIONS; words saying why not when
the server will not, the new file taken away and PATH left as it was. Words
too when the server will not make the new file because you may not write in
the directory (permission denied), or because its name, longer than PATH's,
is longer than a name may be. Any other refusal to make it, as of a full disk
or a quota, is signalled, PATH left as it was; so is every such refusal when
VET is given. VET, when given, a function of the new file's name there, is
called once it is written, and what it signals leaves PATH as it was and takes
the new file away. A server that cannot rename over a file in one step
\(posix-rename@openssh.com) has only a new file written. A write that fails
or is stopped takes the new file away, over a new connection when answers
to it were still to come or the connection is gone. When that cannot be, or
the work is being stopped, the new file is taken away once connected again
\(SFTP-TAKE-AWAY-LEFT)."
  (let* ((name (nth-value 1 (tuatara.io:path-directory-and-name path)))
         (beside (format nil ".~a.~a" name (tuatara.io:random-name)))
         (temporary (concatenate 'string (tuatara.io:path-directory-and-name path) beside))
         (handle nil) (made nil))
    (unwind-protect
         (block replacing
           ;; written, made, and only when nothing has the name yet; taken for made from the moment it is asked
           ;; for, as the server may make it though its answer is lost, until the server refuses it
           (setf made t
                 handle (handler-case
                            (sftp-handle link :open
                                         (list temporary #x2A (list :attributes (list :permissions permissions)))
                                         temporary "write")
                          (sftp-refusal (condition)
                            (setf made nil)
                            (let ((reason (tuatara.io:file-system-error-reason condition)))
                              (cond (vet (error condition))
                                    ;; no leave to write in the directory, or no room in a name for the new
                                    ;; file's: the file itself may still be written. A full disk or a quota
                                    ;; would cut the file there short as well, so that refusal stands.
                                    ((or (sftp-refused-as-p condition 3)
                                         (and (sftp-refused-as-p condition 5)
                                              (string/= beside (tuatara.io:fit-name beside))))
                                     (return-from replacing
                                       (format nil "a new file could not be made beside it (~a)" reason)))
                                    (t (sftp-refuse link "write" path
                                                    "a new file could not be made beside it (~a)" reason)))))))
           (let ((why (and like (sftp-owner-refusal link handle temporary like))))
             (when why (return-from replacing why)))
           (sftp-send-octets link handle fd size path)
           (when (and like permissions)
             (handler-case
                 (sftp-done link :fsetstat (list handle (list :attributes (list :permissions permissions)))
                            temporary "write")
               (sftp-refusal () (return-from replacing "a new file could not be given its permissions"))))
           (sftp-to-disk link handle path)
           (sftp-let-go link (shiftf handle nil) path)
           (when vet (funcall vet temporary))
           (funcall check)
           (cond ((sftp-extension-p link "posix-rename@openssh.com")
                  (sftp-done link :extended (list "posix-rename@openssh.com" temporary path) path "write"))
                 ((null (sftp-attributes link path :follow nil))
                  (sftp-done link :rename (list temporary path) path "write"))
                 (t (sftp-fail link "write" path "the server cannot put a new file in the place of another in ~
                                                  one step (posix-rename@openssh.com)")))
           (setf made nil)
           nil)
      (when made
        (sftp-take-away-new link temporary handle)))))

(defun sftp-take-away-new (link temporary handle)
  "Take away TEMPORARY, a new file on LINK's server a write that failed or was
stopped made (SFTP-REPLACE), HANDLE, when not NIL, open on it: closed first
when the connection is good; when answers are still to come or the
connection is gone, over a new connection, unless the work is being stopped.
When it cannot be taken away now, it is once connected again, in this
session or a later one (SFTP-TAKE-AWAY-LEFT)."
  (let ((taken nil))
    (if (and (sftp-link-fd link) (zerop (sftp-link-waiting link)))
        (when handle
          (tuatara.runtime:ignoring-errors-and-stops ("closing ~a" temporary) (sftp-let-go link handle temporary)))
        ;; the handle goes with the old connection
        (progn (sftp-close link)
               (unless (or (remote-cancelled-p)
                           (tuatara.runtime:ignoring-errors-and-stops ("connecting again to take away ~a" temporary)
                             (sftp-connect link)
                             t))
                 (sftp-close link))))
    (when (and (sftp-link-fd link) (zerop (sftp-link-waiting link)))
      (tuatara.runtime:ignoring-errors-and-stops ("taking away ~a" temporary)
        (sftp-done link :remove (list temporary) temporary "remove")
        (setf taken t)))
    ;; answers still to come are never read: the connection closed
    (unless (zerop (sftp-link-waiting link))
      (sftp-close link))
    (unless taken
      (push temporary (sftp-link-left link))
      (state-list-put *left-temporaries* (list (list (sftp-link-host link) temporary))))))

(defun sftp-write-in-place (link path fd size check partly)
  "Write the SIZE octets of the file open as FD over the file at PATH on LINK's
server itself, once CHECK has passed. CHECK is a function of no arguments that
signals when the file there may not be written over and else gives its
attributes, signalling nothing. The file is then opened and found to be the
very file CHECK found (its kind, permissions, owner, group, size and time). It
is written from its start and cut to SIZE, so that it keeps its owner, group,
permissions and other names. PARTLY, a cons, has true put in its car when the
work fails once writing has begun: the file there is then left partly written.
A server that will not cut it to SIZE leaves the end of the old file after the
new text, and that is said."
  (let ((found (funcall check)))
    (sftp-with-handle
     link :open (list path #x02 '(:attributes ())) path "write"
     (lambda (handle)
       (let ((opened (sftp-attributes link path :handle handle)))
         (unless (every (lambda (key) (eql (getf found key) (getf opened key))) '(:permissions :uid :gid :size :mtime))
           (sftp-refuse link "write" path "the file opened is not the one found there a moment before")))
       (handler-bind ((serious-condition (lambda (condition)
                                           (declare (ignore condition))
                                           (setf (car partly) t))))
         (sftp-send-octets link handle fd size path)
         (handler-case (sftp-done link :fsetstat (list handle (list :attributes (list :size size))) path "write")
           (sftp-refusal ()
             (sftp-refuse link "write" path "the server would not cut it to its new length: the end of the old file ~
                                             is left after the new text")))
         (sftp-to-disk link handle path))))))

(defun sftp-write-new (link path fd size permissions partly)
  "Write the SIZE octets of the file open as FD as a new file at PATH on
LINK's server, made with PERMISSIONS (else the server's own), only when
nothing has that name yet. A write that fails or is stopped takes the new
file away when the connection lets it, else leaves it partly written and puts
true in the car of PARTLY, a cons; one whose answer to making it was lost
does the latter, as the server may have made it."
  (let ((made nil) (opened nil) (done nil))
    (unwind-protect
         (progn
           ;; made from the moment it is asked for, until the server refuses it
           (setf made t)
           (handler-bind ((sftp-refusal (lambda (condition)
                                          (declare (ignore condition))
                                          (unless opened (setf made nil)))))
             (sftp-with-handle
              link :open (list path #x2A (list :attributes (list :permissions permissions))) path "write"
              (lambda (handle)
                (setf opened t)
                (sftp-send-octets link handle fd size path)
                (sftp-to-disk link handle path))))
           (setf done t))
      ;; taken away only once the server gave it open: what has the name may be another's file otherwise
      (when (and made (not done))
        (unless (and opened (sftp-link-fd link) (zerop (sftp-link-waiting link))
                     (ignoring-errors-reported ("taking away ~a" path)
                       (sftp-done link :remove (list path) path "remove")
                       t))
          (setf (car partly) t))))))

(defun remote-write-free-file (host path fd size)
  "Write the SIZE octets of the file open as FD as a new file on HOST, readable
by you alone, at PATH, or where that is taken at PATH with (2), (3) and so on
before its ending (TUATARA.IO:NUMBERED-NAME), never over anything there: each
name is made only when nothing has it (SFTP-WRITE-NEW). Returns the path
written. Refused when 10,000 names are taken, or as the server refuses the
file. A write that fails half-way and leaves the file there partly written,
as SFTP-WRITE-NEW does, says so. Complexity: O(SIZE + the names taken)."
  (multiple-value-bind (directory name) (remote-path-directory-and-name path)
    (call-with-sftp
     host path "write"
     (lambda (link)
       (loop for n from 1 to 10000
             for there = (concatenate 'string directory (tuatara.io:numbered-name name n))
             for partly = (list nil)
             unless (sftp-attributes link there :follow nil)
               do (handler-case (progn (sftp-write-new link there fd size #o600 partly)
                                       (return-from remote-write-free-file there))
                    (sftp-refusal (condition)
                      (cond ((car partly)
                             (sftp-fail link "write" there "it was left partly written: ~a" condition))
                            ;; made by another meanwhile: the next name; else the server's refusal stands
                            ((not (sftp-attributes link there :follow nil)) (error condition)))))
             finally (sftp-fail link "write" path "10,000 names like it are taken"))))))

(defun remote-upload (host path fd size &key permissions expected like linked-refusal vet (partly (list nil)))
  "Write the SIZE octets of the file open as FD as the file at PATH on HOST,
only when the file there is as EXPECTED says, a function of its attributes (NIL
when it is not there) that gives NIL when it may be written over, else words
saying why not; checked again just before the file is replaced. As a rule into
a new file beside it, with PERMISSIONS (else the server's own), renamed over it
\(SFTP-REPLACE). LIKE, the attributes of the file there as last read, makes the
new file like it: its owner and group, and exactly PERMISSIONS. When the server
will not give it those, will not let you make a file in that directory or has
no room in a name for the new file's, or the file there has more than one name
\(hard links, as the server's long name of it says), the file itself is written
over in place (SFTP-WRITE-IN-PLACE); one not there yet is made itself
\(SFTP-WRITE-NEW), or refused as the server refuses that. A new file refused
for any other reason, as on a full disk or past a quota, fails the write, the
file there untouched. Writing in place keeps the file's owner, group,
permissions, other names and the rest SFTP cannot copy. A write in place, or
of a new file made itself that cannot be taken away, that fails half-way leaves
the file partly written, and true is put in the car of PARTLY, a cons.
LINKED-REFUSAL, words or NIL: when given, a file with more than one name is
refused, saying them, not written in place. The attributes of the file
written, and as a second value why it was written in place, in words, or NIL
when it was replaced. With VET (SFTP-REPLACE), a file that cannot be replaced
is refused, never written in place."
  (call-with-sftp
   host path "write"
   (lambda (link)
     (flet ((check ()
              (let* ((attributes (sftp-attributes link path :follow nil))
                     (why (funcall expected attributes)))
                (when why (sftp-fail link "write" path "~a" why))
                attributes)))
       (let ((there (check))
             (why (and like
                       (let ((links (getf (sftp-entry-attributes link path) :links)))
                         (when (and links (> links 1))
                           (when linked-refusal
                             (sftp-refuse link "write" path "it has ~d names (hard links), and ~a" links
                                          linked-refusal))
                           (format nil "it has ~d names (hard links)" links))))))
         (unless why
           (setf why (sftp-replace link path fd size permissions like #'check vet)))
         (when (and why vet)
           (sftp-fail link "write" path "~a" why))
         (cond ((null why))
               ;; nothing there to write in place: the file itself made, or refused as the directory refuses it
               ((null there) (sftp-write-new link path fd size permissions partly))
               (t (sftp-write-in-place link path fd size #'check partly)))
         (values (sftp-attributes link path) why))))))

(defun remote-change (host operation path &optional to)
  "Do OPERATION on PATH on HOST: :REMOVE a file, :RMDIR an empty directory,
:MKDIR a directory, with TO its permissions when given, or :RENAME it TO, never
over a file there already."
  (call-with-sftp host path (string-downcase operation)
                  (lambda (link)
                    (sftp-done link operation (ecase operation
                                                ((:remove :rmdir) (list path))
                                                (:mkdir (list path (list :attributes (and to (list :permissions to)))))
                                                (:rename (list path to)))
                               path (ecase operation
                                      (:remove "remove") (:rmdir "remove") (:mkdir "make") (:rename "rename"))))))

(defun close-remote-links (&optional editor)
  "Close every connection to a server (as the editor stops)."
  (declare (ignore editor))
  (dolist (link (sb-thread:with-mutex (**sftp-links-lock**) (shiftf **sftp-links** '())))
    (sb-thread:with-mutex ((sftp-link-lock link) :wait-p nil)
      (sftp-close link))))
