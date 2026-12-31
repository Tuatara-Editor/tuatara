;;;; lisp/remote/asking.lisp --- What ssh asks, put to you in the minibuffer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A connection to a server's files runs ssh with nobody at its terminal, so
;;;; what it would ask there comes here: ssh runs a small script (SSH_ASKPASS)
;;;; in the connection's private directory, which passes the question through one
;;;; named pipe of that directory and prints the answer it gets through a named
;;;; pipe of its own, so that each answer reaches the question it answers.
;;;; A script needs no program of its own, in a package or an AppImage, and
;;;; starts at once. The words of a question may be a server's, so they are
;;;; cleaned before they are shown; a password or passphrase is read hidden,
;;;; goes through the pipe only, and is wiped here once sent. Git, fetching,
;;;; pulling or pushing over ssh, asks through the same pipes, answered on a
;;;; thread of their own while git runs (CALL-ANSWERING-SSH).

(in-package #:tuatara.defaults)

(defconstant +ssh-most-question+ 4096
  "The most octets of one question ssh asks that are read, however many pieces it comes in.")

(defconstant +ssh-most-answer+ 4096 "The most octets of an answer given to ssh; a longer one counts as none.")

(defconstant +ssh-most-shown+ 60
  "The most columns of what a server asks shown in the prompt: the question whole is in its details.")

(defconstant +ssh-most-questions+ 32
  "The most questions one connection may ask, past which it is ended: a server can go on asking for ever.")

(defparameter *ssh-asking-script*
  (format nil "#!/bin/sh~@
               [ \"$SSH_ASKPASS_PROMPT\" = none ] && exit 0~@
               export LC_ALL=C~@
               cd \"${0%/*}\" || exit 1~@
               [ -p question ] || exit 1~@
               mkfifo -m 600 \"answer.$$\" || exit 1~@
               e=$TUATARA_ASKING_PID~@
               kill -0 \"$e\" 2>/dev/null || e=~@
               (while sleep 1; do~@
               ~2@T[ -p question ] && { [ -z \"$e\" ] || kill -0 \"$e\" 2>/dev/null; } && continue~@
               ~2@Trm -f \"answer.$$\"; kill $$; exit~@
               done) </dev/null >/dev/null 2>&1 &~@
               w=$!~@
               trap 'kill $w 2>/dev/null; rm -f \"answer.$$\"' EXIT~@
               printf '%s\\0%.4000s\\0' \"$$\" \"$1\" >question || exit 1~@
               exec 3<\"answer.$$\" || exit 1~@
               IFS= read -r given <&3 || exit 1~@
               [ \"$given\" = y ] || exit 1~@
               head -n 1 <&3~%")
  "What ssh runs for each question (SSH_ASKPASS), in the connection's
directory: it does nothing for a mere notice of ssh's, else makes a named
pipe of its own for the answer, answer.PID, and passes on its process ID and
the question, its first 4000 octets at most, counted as octets whatever the
language set. It reads a first line from its pipe, y when an answer follows;
the answer goes from the pipe to ssh by a program reading one line of it,
through no argument and no variable of the shell. Any other first line, or
the pipe closed with nothing in it, ends it with a failure. So does the
editor ending (TUATARA_ASKING_PID, when that process can be seen) or the pipe
of questions being taken away while it waits, which a second process of the
script looks at each second.")

(defparameter *ssh-question-seconds* 2
  "How long the rest of a question of ssh's is waited for once the first of
it has come: the script writes it at once, but the shell may write it a line
at a time.")

(defparameter *ssh-connecting-seconds* 1
  "How long a connection to a server has taken before the echo area says so.")

(define-record (ssh-asking (:constructor make-ssh-asking (host jump directory question)) (:copier nil))
  "How ssh's questions for one connection reach you. HOST is the machine asked
for. JUMP is the machines ssh goes through to it (ProxyJump), or NIL, and T
until they are looked for (SSH-JUMP-SHOWN). DIRECTORY is the connection's
private directory. QUESTION is this end of the named pipe the scripts pass their
questions through, as a file descriptor, and PENDING what was read from it past
the last question, octets, or NIL. SKIPPING is how many zero octets of a
question cut off in time are still to come, what comes up to them dropped. ASKED
is how many questions it has asked. SHOWN is how many octets have been shown of
each file ssh wrote in, by its name."
  (host "" :type string :read-only t :documentation "The machine ASKING's connection is to, as ssh takes it.")
  (jump nil :documentation "The machines ASKING's ssh goes through, or NIL; T until they are looked for.")
  (directory "" :type string :read-only t :documentation "The private directory of ASKING's connection.")
  (question 0 :type fixnum :read-only t :documentation "This end of ASKING's pipe of questions.")
  (pending nil :documentation "What was read from ASKING's pipe of questions past the last question, or NIL.")
  (skipping 0 :type fixnum
            :documentation "How many zero octets of a question cut off are still to come on ASKING's pipe.")
  (asked 0 :type fixnum :documentation "How many questions ASKING's connection has asked.")
  (shown (make-hash-table :test 'equal) :read-only t
         :documentation "How many octets of each file ASKING's ssh writes in have been shown."))

(setf (documentation 'make-ssh-asking 'function) "An SSH-ASKING for HOST with that pipe of questions."
      (documentation 'ssh-asking-p 'function) "True when OBJECT is an SSH-ASKING.")

(defvar *ssh-may-ask* t
  "True when a connection made now may put ssh's questions to you: not for
work nobody is waiting on, such as completing a file name as it is typed.")

(defun someone-to-ask-p (editor)
  "True when EDITOR, the running one or NIL, shows a frame in which a question
can be answered: not one running in the background with no client."
  (and editor (not (idle-frame-p editor (editor-frame editor)))))

(defun ssh-can-ask-p (program)
  "True when questions of ssh, the program PROGRAM, can be put in the
minibuffer. That needs them allowed (*SSH-MAY-ASK*), someone to answer them
\(SOMEONE-TO-ASK-P), and OpenSSH 8.5 or later. That version reads
SSH_ASKPASS_REQUIRE, so never asks on the editor's terminal. It also writes
who a server's own question is for before it, so that a server cannot ask in
the words of a question of ssh's."
  (and *ssh-may-ask*
       (someone-to-ask-p (running-editor))
       (let ((version (openssh-version program)))
         (and version (tuatara.text:software-version-at-least-p version '(8 5))))))

(defun open-ssh-asking (directory host &key (jump t))
  "An SSH-ASKING for a connection to HOST through ssh, its pipe of questions and
script made in DIRECTORY, private to you; the pipe held open both ways here, so
that a script never waits to open it. A TUATARA.IO:FILE-SYSTEM-ERROR when it
cannot be made, nothing left open. The machines ssh goes through are looked for
once it asks something (SSH-JUMP-SHOWN), never before it connects; with JUMP
NIL, HOST being words naming the server and not a host ssh knows, not at all."
  (tuatara.io:write-new-file (ssh-asking-script-path directory) *ssh-asking-script* :mode #o700)
  (let ((question (tuatara.io:open-named-pipe (tuatara.io:path-join directory "question"))) (made nil))
    (unwind-protect
         (prog1 (make-ssh-asking host jump directory question)
           (setf made t))
      (unless made (sb-posix:close question)))))

(defun ssh-jump-shown (asking)
  "The machines ASKING's ssh goes through (SSH-JUMP), cleaned to be shown, or
NIL, looked for the first time this is asked. Not for the editor's own thread."
  (when (eq (ssh-asking-jump asking) t)
    (let ((jump (ssh-jump (ssh-asking-host asking))))
      (setf (ssh-asking-jump asking) (and jump (tuatara.frontend:shown-words jump)))))
  (ssh-asking-jump asking))

(defun ssh-asking-script-path (directory)
  "Where the script ssh runs for a question is in DIRECTORY, the connection's."
  (tuatara.io:path-join directory "ask"))

(defun close-ssh-asking (asking)
  "Take away ASKING's pipe of questions and close it, and end each question
waiting for its answer with none, its pipe taken away: a question asked later
finds no pipe and ends with no answer too."
  (let ((directory (ssh-asking-directory asking)))
    (tuatara.io:close-named-pipe (ssh-asking-question asking) (tuatara.io:path-join directory "question"))
    (dolist (entry (tuatara.io:directory-entries directory))
      (when (uiop:string-prefix-p "answer." (first entry))
        (send-ssh-answer asking (subseq (first entry) 7) nil)))))

(defun ssh-answer-path (asking number)
  "The named pipe the script asking with the process ID NUMBER, text, reads
its answer from, in ASKING's directory; NIL when NUMBER is no such ID or no
named pipe is there."
  (and (whole-number number :digits-only t :most-digits 10)
       (let ((path (tuatara.io:path-join (ssh-asking-directory asking) (format nil "answer.~a" number))))
         (and (eq :fifo (tuatara.io:path-kind path :follow nil)) path))))

(defun send-ssh-answer (asking number reply)
  "Send REPLY, octets, to the script of ASKING's ssh with the process ID
NUMBER, through its own named pipe (SSH-ANSWER-PATH), then take the pipe
away; with REPLY NIL, the pipe is closed with nothing in it, which ends the
script with no answer. A script gone, or not yet reading its pipe after
*SSH-QUESTION-SECONDS*, is sent nothing."
  (let ((path (ssh-answer-path asking number)))
    (when path
      (let ((deadline (tuatara.runtime:deadline-in *ssh-question-seconds*)) (fd nil))
        (unwind-protect
             (progn
               ;; the script opens its pipe just after asking; until then it has no reader
               (loop (setf fd (tuatara.io:open-named-pipe-to-write path))
                     (when (or fd (null reply) (tuatara.runtime:deadline-passed-p deadline))
                       (return))
                     (sleep 1/100))
               (when (and fd reply)
                 (tuatara.io:write-octets fd reply)))
          (when fd (sb-posix:close fd))
          (ignoring-errors-reported ("taking away ~a" path)
            (tuatara.io:remove-file-if-there path)))))))

(defun ssh-asking-options (asking)
  "The ssh options of a connection with ASKING, or NIL for one with nobody to
ask: first, as ssh takes the first of an option given twice. With ASKING a key
not seen before may be accepted, a changed one is refused all the same, and
ssh asks nothing beyond that and what logging in needs (no updated keys, no
keys added to an agent); with none, nothing is asked at all."
  (if asking
      (list "-o" "StrictHostKeyChecking=ask" "-o" "UpdateHostKeys=no" "-o" "AddKeysToAgent=no")
      (list "-o" "BatchMode=yes")))

(defun ssh-asking-environment (asking)
  "The settings of ssh's environment for a connection with ASKING, its script
told the editor's process ID (*SSH-ASKING-SCRIPT*); none without ASKING."
  (and asking
       (list (format nil "SSH_ASKPASS=~a" (ssh-asking-script-path (ssh-asking-directory asking)))
             "SSH_ASKPASS_REQUIRE=force"
             (format nil "TUATARA_ASKING_PID=~d" (sb-posix:getpid)))))

(define-record (awaited-answer (:constructor make-awaited-answer ()) (:copier nil))
  "An answer waited for from the editor's thread: STATE is :WAITING, then
:ANSWERED or, the job waiting having stopped, :ABANDONED; ANSWER, what was
answered; LOCK held while either is looked at or changed."
  (state :waiting :documentation "Whether AWAITED is :WAITING, :ANSWERED or :ABANDONED.")
  (answer nil :documentation "What AWAITED was answered.")
  (lock (sb-thread:make-mutex :name "ssh answer") :read-only t
        :documentation "The lock held while AWAITED is looked at or changed."))

(setf (documentation 'make-awaited-answer 'function) "An AWAITED-ANSWER, still waited for.")

(defun ask-for-awaited (awaited ask)
  "On the editor's thread, call ASK and keep its answer in AWAITED; ASK not
called when AWAITED is no longer waited for, and an answer that comes after
that wiped."
  (when (eq :waiting (sb-thread:with-mutex ((awaited-answer-lock awaited)) (awaited-answer-state awaited)))
    (let ((got nil))
      (unwind-protect (setf got (funcall ask))
        (sb-thread:with-mutex ((awaited-answer-lock awaited))
          (if (eq :abandoned (awaited-answer-state awaited))
              (wipe-string got)
              (setf (awaited-answer-answer awaited) got
                    (awaited-answer-state awaited) :answered)))))))

(defun abandon-awaited (awaited)
  "Stop waiting for AWAITED, its answer wiped when one came: the answer is
not taken."
  (sb-thread:with-mutex ((awaited-answer-lock awaited))
    (wipe-string (shiftf (awaited-answer-answer awaited) nil))
    (setf (awaited-answer-state awaited) :abandoned)))

(defvar *questions-given-up* nil
  "NIL, or a cons whose car turns true once the questions put to you from
this thread are given up (ASK-ON-EDITOR): bound while ssh run by another
program may ask, which ends before they are answered when that program
does.")

(sb-ext:defglobal **questions-from-work** (list 0)
  "A list whose car counts the questions work in the background waits to have
answered (ASK-ON-EDITOR).")

(defun question-from-work-p ()
  "True while work in the background waits for the answer to a question it handed
to the editor's thread (ASK-ON-EDITOR), put to you or still to be."
  (plusp (car **questions-from-work**)))

(defun ask-on-editor (ask)
  "What ASK, a function of no arguments that puts a question in the
minibuffer, gives on the editor's thread: run at once on that thread, else as
its next command, waited for as long as it takes, the job asking stopping the
wait, as does the car of *QUESTIONS-GIVEN-UP* turning true or the editor being
ended (EDITOR-ENDS-P). NIL when the question was given up; an answer that comes
as it is given up is wiped."
  (if (away-from-editor-p)
      (let ((awaited (make-awaited-answer))
            (given-up *questions-given-up*)
            (taken nil))
        (sb-ext:atomic-incf (car **questions-from-work**))
        (unwind-protect
             (progn (defer-action (lambda () (ask-for-awaited awaited ask)))
                    (tuatara.runtime:wait-until (lambda ()
                                                  (tuatara.runtime:job-check-stop)
                                                  (or (eq :answered (awaited-answer-state awaited))
                                                      (and given-up (car given-up))
                                                      (editor-ends-p)))
                                                nil)
                    (sb-thread:with-mutex ((awaited-answer-lock awaited))
                      (when (eq :answered (awaited-answer-state awaited))
                        (setf taken t)
                        (if (and given-up (car given-up))
                            (progn (wipe-string (awaited-answer-answer awaited)) nil)
                            (awaited-answer-answer awaited)))))
          (sb-ext:atomic-decf (car **questions-from-work**))
          (unless taken (abandon-awaited awaited))))
      (funcall ask)))

(defun quit-when-given-up (given-up)
  "A minibuffer question's UPDATE (READ-STRING) that ends the question, as
\\[keyboard-quit] would, once the car of GIVEN-UP, a cons, turns true: the
program that asked it has ended, looked at four times a second. NIL with
GIVEN-UP NIL, as such a question waits for its answer alone."
  (when given-up
    (lambda ()
      (when (car given-up)
        (keyboard-quit-signal "Given up: what asked has ended"))
      1/4)))

(defun ssh-question-words (text)
  "TEXT, a question of ssh's, its lines cleaned of what a server could have put
in them (TUATARA.FRONTEND:SHOWN-WORDS) and joined with a space."
  (format nil "~{~a~^ ~}" (remove "" (mapcar (lambda (line) (string-trim " " (tuatara.frontend:shown-words line)))
                                             (uiop:split-string text :separator '(#\Newline #\Return)))
                                  :test #'string=)))

(defun ssh-question-kind (text)
  "What TEXT, a question ssh asks as it wrote it, is: :KEY, ssh's own question
about a host key, :LOCAL, ssh asking for what unlocks a key of yours, or
:SERVER, anything else, as what a server asks. ssh writes who a server's
question is for before it, so that a server cannot begin one in these forms."
  (cond ((or (cl-ppcre:scan "(?s)\\AThe authenticity of host '.*\\(yes/no/\\[fingerprint\\]\\)\\? *\\z"
                            text)
             (cl-ppcre:scan "(?s)\\AWarning: the \\S+ host key for '.*\\(yes/no\\)\\? *\\z" text))
         :key)
        ((cl-ppcre:scan (concatenate 'string "\\A(Enter passphrase for key '[^\\n]*'|Enter PIN for [^\\n]* key [^\\n]*"
                                     "|Enter PIN for '[^\\n]*'): *\\z")
                        text)
         :local)
        (t :server)))

(defun ssh-question-prompt (host jump text said &key warnings)
  "What is shown to ask TEXT, a question of ssh's about HOST, as four values.
The first is the short prompt it is answered at; the second its kind
\(SSH-QUESTION-KIND); the third, for :KEY, the fingerprint that may be typed
for yes; the fourth its details: who asks, WARNINGS of ssh's, SAID (what ssh
passed on from the server since the last question), and the question whole.
JUMP, the machines ssh goes through, says the question may be for one of
them."
  (let* ((kind (ssh-question-kind text))
         (words (ssh-question-words text))
         (to (format nil "ssh to ~a~@[ (or the jump host ~a)~]" host jump))
         (question (string-right-trim ": " words)))
    (flet ((details (line)
             (format nil "~a~%~%~{~a~%~}~@[~%Said while connecting, perhaps by the server:~%~a~%~]~
                          ~%~a~%" to warnings (and (plusp (length said)) said) line)))
      (ecase kind
        (:key
         (let ((end (or (cl-ppcre:scan "\\s*\\(yes/no(/\\[fingerprint\\])?\\)\\?\\s*$" words) (length words)))
               (typed (search "[fingerprint]" text)))
           (values (format nil "Accept this key (yes/no~:[~;/fingerprint~]): " typed)
                   kind
                   (let ((found (nth-value 1 (cl-ppcre:scan-to-strings "key fingerprint is:? (\\S+?)\\.?(\\s|$)"
                                                                       words))))
                     (and found (aref found 0)))
                   (details (format nil "~a?~%~%Type yes~:[~; or the fingerprint~] to accept, anything else refuses."
                                    (subseq words 0 end) typed)))))
        (:local
         (values "Passphrase of your key (stays here): " kind nil
                 (details (format nil "Your key's passphrase, which stays here: ~a" question))))
        (:server
         (values (format nil "The server asks: ~a: " (tuatara.display:shorten-told question +ssh-most-shown+))
                 kind nil
                 (details (format nil "The server asks, and what you type goes to the server: ~a" question))))))))

(defun ssh-key-answer (typed fingerprint)
  "What is answered to ssh for TYPED, typed at its question about a host key:
TYPED when it is yes or FINGERPRINT, the key's, else NIL, a refusal."
  (let ((typed (string-trim " " typed)))
    (and (or (string= typed "yes") (and fingerprint (string= typed fingerprint))) typed)))

(defun ask-ssh-person (asking text)
  "Put TEXT, what ASKING's ssh asks, in the minibuffer: whether to accept a
key not seen before, its question in full, a yes typed out or its fingerprint
the only way to accept it; else a password or passphrase, hidden and kept
nowhere, said to be for your own key or for the server. What it says in full
is in the question's details, shown beside the short prompt; a
warning of ssh's goes to *Messages* too. The answer as a string, which the
caller wipes, or NIL for none and for a question given up."
  (multiple-value-bind (warnings said) (ssh-new-said asking)
    (multiple-value-bind (prompt kind fingerprint details)
        (ssh-question-prompt (ssh-asking-host asking) (ssh-jump-shown asking) text said :warnings warnings)
      (let ((given-up *questions-given-up*))
        (ask-on-editor
         (lambda ()
           (dolist (warning warnings) (message "ssh to ~a: ~a" (ssh-asking-host asking) warning))
           (let ((update (quit-when-given-up given-up)))
             (if (eq kind :key)
                 (ssh-key-answer (read-string prompt :fresh t :update update :details details) fingerprint)
                 (read-password prompt :fresh t :update update :details details)))))))))

(defparameter *ssh-warning-lines*
  '("WARNING: connection is not using a post-quantum key exchange algorithm."
    "This session may be vulnerable to \"store now, decrypt later\" attacks."
    "The server may need to be upgraded. See https://openssh.com/pq.html")
  "The lines ssh writes after ** in its log as warnings of its own once
connected. ssh quotes a server there too, and some releases write the name and
instructions of its question there, so that any other line that begins so may
be the server's.")

(defun ssh-said-parts (log said)
  "What ssh wrote in two parts, as two values: its warnings to you
\(*SSH-WARNING-LINES*, about a connection not safe against quantum computers),
a list of lines to be shown without the stars, taken from LOG, its own log
\(SSH-LOG-ARGUMENTS), alone; and all the rest of LOG and of SAID, its error
output, where a server's banner comes, cleaned, on one line."
  (let ((warnings '()) (rest '()))
    (dolist (line (uiop:split-string log :separator '(#\Newline #\Return)))
      (let ((warning (and (uiop:string-prefix-p "** " line)
                          (find (string-right-trim " " (subseq line 3)) *ssh-warning-lines* :test #'string=))))
        (if warning
            (push warning warnings)
            (push line rest))))
    (values (nreverse warnings) (ssh-question-words (format nil "~{~a~%~}~a" (nreverse rest) said)))))

(defun ssh-new-said (asking)
  "What ASKING's ssh, each when there are several, has written in its log and on
its error output since this was last asked, as two values: its warnings to you
and the rest (SSH-SAID-PARTS)."
  (let ((directory (ssh-asking-directory asking)) (shown (ssh-asking-shown asking)))
    (flet ((new (path)
             (let ((octets (or (ssh-written-octets path) (tuatara.text:make-octets 0)))
                   (seen (gethash path shown 0)))
               (setf (gethash path shown) (length octets))
               (tuatara.text:lenient-string (subseq octets (min seen (length octets)))))))
      (let ((parts (ssh-parts directory)))
        (ssh-said-parts (format nil "~{~a~%~}" (loop for part in parts collect (new (ssh-log-path directory part))))
                        (format nil "~{~a~%~}"
                                (loop for part in parts collect (new (ssh-error-path directory part)))))))))

(defun read-ssh-question (asking)
  "The question waiting in ASKING's pipe of questions, as three values: the
process ID of the script asking, text, the question, octets, and true when
it came whole. A script writes its ID and its question, each ended by a zero
octet; they are read as they come, in as many pieces as the script writes
them, for *SSH-QUESTION-SECONDS* at most once they have begun, and what comes
after them is kept for the next question (PENDING). One longer than
+SSH-MOST-QUESTION+ octets is read to its end all the same, so that its rest
is never taken for another question, and is not whole: its first octets are
given. One cut off in time is not whole either, and its rest, when it comes,
is dropped (SKIPPING); with its process ID cut off too, nothing names the
script that asked, and NIL is given. NIL when nothing is waiting."
  (let ((fd (ssh-asking-question asking))
        (chunk (tuatara.text:make-octets +ssh-most-question+))
        (number (tuatara.text:make-octets 10)) (numbered 0)
        (question (tuatara.text:make-octets +ssh-most-question+)) (asked 0)
        (ended 0) (whole t) (begun nil) (deadline nil))
    (labels ((take (octets end)
               ;; the octets below END taken in; once both parts have ended, what is left kept and true
               (dotimes (i end nil)
                 (let ((octet (aref octets i)))
                   (cond ((plusp (ssh-asking-skipping asking))
                          ;; the rest of a question cut off before
                          (when (zerop octet) (decf (ssh-asking-skipping asking))))
                         ((progn (setf begun t) (zerop octet))
                          (when (= (incf ended) 2)
                            (setf (ssh-asking-pending asking) (and (< (1+ i) end) (subseq octets (1+ i) end)))
                            (return t)))
                         ((zerop ended)
                          (if (< numbered (length number))
                              (setf (aref number numbered) octet numbered (1+ numbered))
                              (setf whole nil)))
                         ((< asked +ssh-most-question+)
                          (setf (aref question asked) octet asked (1+ asked)))
                         (t (setf whole nil))))))
             (given (whole)
               (values (tuatara.text:lenient-string (subseq number 0 numbered)) (subseq question 0 asked) whole))
             (cut-off ()
               ;; its rest dropped as it comes; without its whole process ID, nobody to answer
               (setf (ssh-asking-skipping asking) (- 2 ended))
               (if (zerop ended) nil (given nil))))
      (let ((pending (shiftf (ssh-asking-pending asking) nil)))
        (when (and pending (take pending (length pending)))
          (return-from read-ssh-question (given whole))))
      (loop
        (let ((got (tuatara.io:with-octets-sap (sap chunk)
                     (sb-unix:unix-read fd sap (length chunk)))))
          (when (and got (plusp got) (take chunk got))
            (return (given whole))))
        (cond ((not begun) (return nil))
              ((null deadline) (setf deadline (tuatara.runtime:deadline-in *ssh-question-seconds*)))
              ((tuatara.runtime:deadline-passed-p deadline) (return (cut-off))))
        (tuatara.io:wait-for-fds (list fd) (max 1/100 (tuatara.runtime:seconds-left deadline)))))))

(defun answer-ssh-question (asking)
  "Read each question waiting in ASKING's pipe (READ-SSH-QUESTION), put it to
you, and send the answer, or that there is none, as for a question that did
not come whole, back to the script that asked it (SEND-SSH-ANSWER): a second
question read with the first is answered after it, one refused too, not left
until the pipe is written again. True when each was given; NIL when one was
not or too many have been asked, and the connection should end."
  (let ((tuatara.runtime:*secret-at-hand* t)
        (all-given t))
    (loop
      (multiple-value-bind (number question whole) (read-ssh-question asking)
        (when (null number) (return all-given))
        (when (> (incf (ssh-asking-asked asking)) +ssh-most-questions+)
          (return nil))
        (unless (let* ((answer (and whole (ask-ssh-person asking (tuatara.text:lenient-string question))))
                       (line (if answer (tuatara.text:string-octets answer) (tuatara.text:make-octets 0)))
                       (given (and answer (<= (length line) +ssh-most-answer+)))
                       (end-at (and given (or (position 10 line) (length line))))
                       (reply (tuatara.text:make-octets (if given (+ 3 end-at) 2))))
                  (unwind-protect
                       (progn
                         (setf (aref reply 0) (char-code (if given #\y #\n))
                               (aref reply 1) 10)
                         (when given
                           (replace reply line :start1 2 :end2 end-at)
                           (setf (aref reply (1- (length reply))) 10))
                         (send-ssh-answer asking number reply)
                         given)
                    (wipe-string answer)
                    (fill line 0)
                    (fill reply 0)))
          (setf all-given nil))
        (unless (ssh-asking-pending asking) (return all-given))))))

;;; Questions of ssh run by another program

(defun answer-ssh-questions (asking done job)
  "Put each question ASKING's ssh asks to you, and send back the answer
\(ANSWER-SSH-QUESTION), until the car of DONE turns true or JOB, the job
the ssh is run for, or NIL, stops; a question still open then is given up
\(*QUESTIONS-GIVEN-UP*). A refusal goes back to ssh, which ends or asks
again; too many questions stop JOB, ending the program that ran ssh."
  (let ((tuatara.runtime:*job* job)
        (*questions-given-up* done))
    (handler-case
        (loop until (car done)
              do (let ((ready (tuatara.io:wait-for-fds (list (ssh-asking-question asking)) 1/4)))
                   (when (and (consp ready) (not (answer-ssh-question asking))
                              (> (ssh-asking-asked asking) +ssh-most-questions+))
                     (when job (tuatara.runtime:job-stop job))
                     (return))))
      (tuatara.runtime:job-stopped () nil))))

(defun call-with-ssh-directory (function)
  "Call FUNCTION with a new private directory for what one run of ssh writes
\(SSH-LOG-ARGUMENTS), deleted once it returns; its values are returned."
  (let ((directory (new-private-directory (private-cache-directory "remote/"))))
    (unwind-protect (funcall function directory)
      (delete-private-directory directory))))

(defun call-answering-ssh (who function)
  "Call FUNCTION, on a thread that is not the editor's, with what a program
running ssh by itself (git) needs so that what ssh asks is put to you in the
minibuffer while FUNCTION runs, as for a server's files: three values, the
command running ssh as a list (its full path, then SSH-ASKING-OPTIONS), the
environment settings (NAME=VALUE) the program gives it, and the private
directory ssh is to keep its log and its error output in, where its questions
look for them. A key not seen before is then asked about, its fingerprint shown
as ssh writes it, and ssh itself adds it to your known hosts on yes; a changed
key is refused by ssh all the same, and a passphrase is read hidden. WHO names
the server in the questions (the server of git fetch). FUNCTION gets NIL, NIL
and the directory when nobody can be asked (SSH-CAN-ASK-P) or ssh is not
installed. The questions stop, and their directory goes, once FUNCTION returns;
its values are returned."
  (let ((program (system-ssh)))
    (call-with-ssh-directory
     (lambda (directory)
       (if (not (and program (ssh-can-ask-p program)))
           (funcall function nil nil directory)
           (let ((asking nil) (answering nil) (done (list nil)) (job tuatara.runtime:*job*))
             (unwind-protect
                  (progn
                    (setf asking (open-ssh-asking directory who :jump nil)
                          answering (tuatara.runtime:make-guarded-thread
                                     (lambda () (answer-ssh-questions asking done job)) :name "ssh questions"))
                    (funcall function (cons program (ssh-asking-options asking)) (ssh-asking-environment asking)
                             directory))
               (setf (car done) t)
               (when answering (sb-thread:join-thread answering :default nil))
               (when asking (close-ssh-asking asking)))))))))

(defun say-connecting (host wanted)
  "Say in the echo area, not in the record of messages, that a connection to
HOST is being made; returns a cell for UNSAY-CONNECTING, its first part the words
said. Put off while a question is asked, it is never said once that was called or
WANTED, a function of no arguments, is false, nobody waiting for the connection
any more, so that it takes the place of nothing said since."
  (let ((saying (list (format nil "Connecting to ~a..." host))))
    (when (away-from-editor-p)
      (defer-action (lambda ()
                      (let ((words (car saying)))
                        (when (and words (funcall wanted)) (echo "~a" words))))
          :without-screen t))
    saying))

(defun unsay-connecting (saying)
  "Clear from the echo area what SAY-CONNECTING, which returned SAYING, said, unless
something else is shown there now."
  (let ((words (shiftf (car saying) nil)))
    (when (away-from-editor-p)
      (defer-action (lambda ()
                      (when (equal words (editor-message *editor*))
                        (setf (editor-message *editor*) nil)))
          :without-screen t))))
