;;;; lisp/gpg/gpg-commands.lisp --- GnuPG on files, regions and keys, and the keys listed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; GnuPG's work on files, regions and keys, under plain names. A file is
;;;; encrypted (FILE.gpg), decrypted (asked where, the text then on disk as it
;;;; is), signed (a detached signature FILE.sig, clear-signed text FILE.asc, or
;;;; a signed file FILE.gpg) or its signature verified, saying who signed it,
;;;; when, and how far that key is trusted; the same on the region, the armoured
;;;; blocks in it decrypted or verified in place; and the keys listed (M-x
;;;; gpg-keys-manager), their details shown, imported from a file or the region,
;;;; exported, inserted, deleted. gpg reads and writes through pipes as for
;;;; encrypted files (encrypted.lisp): a file is read by Tuatara without
;;;; changing its access time, and what gpg gives back is written by Tuatara, a
;;;; decrypted file for you alone. Work on a file runs in the background, or at
;;;; once with the terminal lent to gpg-agent's pinentry when it asks there.

(in-package #:tuatara.defaults)

;;; Running gpg on work that takes time

(define-record (gpg-job (:include tuatara.runtime:job)
                        (:constructor make-gpg-job (buffer words then quiet after &optional (left "nothing done")))
                        (:copier nil))
  "gpg at work on WORDS (decrypting report.pdf.gpg), a job; THEN, called on the
editor's thread with the RESULTS of its work, a list of values (what gpg gave:
its output, status lines, whether it ended well and what it said; or the keys
listed). QUIET, true for work that only shows something (the keys listed),
stopped without asking when its buffer is killed. AFTER, when given, is
called once the job is taken in, however it ended. LEFT is what stopping it
leaves, in words."
  (words nil :documentation "The words describing the work of GPG-JOB, as in \"decrypting report.pdf.gpg\".")
  (then nil :documentation "The function called on the editor's thread with the results of GPG-JOB.")
  (after nil
         :documentation "NIL, or a function called on the editor's thread once GPG-JOB is taken in, with true
when its work was done, NIL when it was stopped or failed.")
  (left "nothing done" :documentation "What is said GPG-JOB leaves when it is stopped, in words.")
  (quiet nil
         :documentation "True when GPG-JOB only shows something, so it is stopped without asking when its buffer is
killed.")
  (results nil
           :documentation "The list of values gpg gave for GPG-JOB: its output, status lines, whether it ended well
and what it said, or the keys listed."))

(defun gpg-job-verb (job)
  "What GPG-JOB does, for saying that it could not: \"verify the selection\" of
verifying the selection."
  (let* ((words (gpg-job-words job)) (end (or (position #\Space words) (length words))))
    (cond ((uiop:string-prefix-p "making " words) (concatenate 'string "make" (subseq words end)))
          ((uiop:string-suffix-p (subseq words 0 end) "ing")
           (concatenate 'string (subseq words 0 (- end 3)) (subseq words end)))
          (t words))))

(tuatara.runtime:define-job-words gpg-job
  :doing (gpg-job-words job)
  :description (format nil "gpg: ~a" (gpg-job-words job))
  :verb (gpg-job-verb job)
  :left-words (gpg-job-left job)
  ;; work that only shows something is stopped without asking
  :at-exit (if (gpg-job-quiet job) :quiet :stop))

(defun stop-gpg-looks ()
  "Keyboard-quit function: stop gpg's work for the current buffer that only
shows something, such as the check of the signatures in its text."
  (dolist (job (tuatara.runtime:jobs-of (current-buffer) :running t))
    (when (and (gpg-job-p job) (gpg-job-quiet job) (not (car (tuatara.runtime:job-cancel job))))
      (tuatara.runtime:job-stop job))))

(defmethod tuatara.runtime:job-take-in ((job gpg-job))
  "Hand the results of the job's work to its THEN; when it was stopped or
failed, wipe the octets it gave and say why. Then call its AFTER."
  (let ((done (eq (tuatara.runtime:job-status job) :done)))
    (unwind-protect
         (if done
             (apply (gpg-job-then job) (gpg-job-results job))
             (progn
               (dolist (result (gpg-job-results job))
                 (when (typep result '(vector (unsigned-byte 8))) (fill result 0)))
               (message "gpg: ~a: ~a" (gpg-job-words job) (tuatara.runtime:job-ending-words job))
               (note-command-failed)))
      ;; asked to stop too late for this work: what was to follow it is stopped still
      (when (gpg-job-after job)
        (funcall (gpg-job-after job) (and done (not (car (tuatara.runtime:job-cancel job)))))))))

(defun gpg-in-background (words work then &key (asker (gpg-asker)) (buffer (current-buffer)) quiet after
                                            (finished-p (constantly nil)) (left "nothing done"))
  "Call WORK, a function of a cancel cell running gpg, on WORDS's behalf (words
for the job, as decrypting FILE), and THEN on the editor's thread with the values
it returns, in the background, a job of BUFFER's (QUIET and AFTER as GPG-JOB
has them), which is returned. FINISHED-P, a function of those values, says that
all was done though the work was asked to stop, the job then done, not stopped;
LEFT is what is said of one stopped. The terminal is lent to gpg-agent's pinentry when
ASKER is :TERMINAL (START-GPG-JOB); AFTER is called with NIL when it could not
be lent."
  (let ((started nil))
    (unwind-protect
         (prog1 (start-gpg-job (make-gpg-job buffer words then quiet after left)
                               (lambda (job)
                                 (setf (gpg-job-results job)
                                       (multiple-value-list (funcall work (tuatara.runtime:job-cancel job))))
                                 (when (apply finished-p (gpg-job-results job))
                                   (tuatara.runtime:publish (tuatara.runtime:job-status job) :done)))
                               words asker "tuatara gpg")
           (setf started t))
      (when (and after (not started)) (funcall after nil)))))

(define-condition gpg-output-not-kept (error) ()
  (:documentation "Signalled to leave the file gpg was writing to as it was
\(GPG-RUN-TO-FILE), what gpg gave being no file to keep."))

(defun gpg-run-to-file (target keep private arguments &rest keys &key origin input input-path cancel
                                                                  &allow-other-keys)
  "Run gpg as GPG-RUN-EXPECTING does with ARGUMENTS and KEYS, what it writes
going a block at a time into a new file beside TARGET, never whole in memory;
that file is renamed over TARGET (TUATARA.IO:REPLACE-FILE, for you alone with
PRIVATE) when KEEP, a function of gpg's status lines, whether it ended well
and the octets it wrote, says to keep it, else taken away, TARGET left as
it was. ORIGIN is the file whose text it holds, encrypted or not, the one gpg is
given, or NIL when it holds none. It is opened once, and gpg reads what was opened,
whatever is put at ORIGIN meanwhile (CALL-WITH-SOURCE-OPEN); when that is
untrusted, then or once gpg is done, the new file is marked as come from outside, or
remembered where files carry no marks, before it has its name (CALL-KEEPING-UNTRUSTED). INPUT may be a
function that gives the octets for gpg, called with the name to read the file by;
they are wiped after. The renaming comes once all is written and on disk: a stop
that comes any time before leaves TARGET as it was, STOPPED then the last status
line.
GPG-RUN's four values, the first how many octets gpg wrote."
  (let ((results '()) (keys (alexandria:remove-from-plist keys :origin :input :input-path)))
    (labels ((contents (fd given path)
               (setf results (multiple-value-list
                              (apply #'gpg-run-expecting arguments
                                     :output-fd fd :input given :input-path (and (null given) path) keys)))
               (destructuring-bind (count statuses ok &rest more) results
                 (declare (ignore more))
                 (unless (funcall keep statuses ok count)
                   (error 'gpg-output-not-kept))
                 ;; the disk may take long: a stop meanwhile still counts
                 (tuatara.io:flush-fd fd target)
                 (when (and cancel (car cancel))
                   (setf (second results) (append statuses (list "STOPPED"))
                         (third results) nil)
                   (error 'gpg-output-not-kept))))
             (make-from (path &optional untrusted (outside (constantly nil)))
               (let ((given (if (functionp input) (funcall input path) input)))
                 (flet ((put (naming)
                          (tuatara.io:replace-file target (lambda (fd) (contents fd given path))
                                                   :private private
                                                   :naming (if origin
                                                               ;; written over in place while gpg read it, maybe
                                                               (lambda (now name)
                                                                 (funcall naming now name (funcall outside)))
                                                               naming))))
                   (unwind-protect (if origin
                                       (apply #'call-keeping-untrusted origin target #'put
                                              (and untrusted (list :origin origin)))
                                       (call-making-own target #'put))
                     (when (functionp input) (fill given 0)))))))
      (handler-case (if origin
                        (call-with-source-open origin #'make-from)
                        (make-from input-path))
        (gpg-output-not-kept () nil)))
    (values-list results)))

(defun run-gpg-work (words arguments then &key input-path input passphrase second-path (asker (gpg-asker))
                                               (buffer (current-buffer)) quiet after output-to read-whole
                                               expecting check (left "nothing done") vouched)
  "Run gpg with ARGUMENTS on WORDS's behalf (words for the job, decrypting
FILE), its input the file at INPUT-PATH or the octets INPUT, or what INPUT, a
function of the name to read that file by, called on the thread of the work,
gives; a detached signature at SECOND-PATH given as its second input; THEN called with what it
gave (its output, status lines, whether it ended well and what it said). With
OUTPUT-TO, a list of a path, a function, PRIVATE and ORIGIN as GPG-RUN-TO-FILE
takes them, what gpg writes goes into that file, and the output given THEN is how
many octets it wrote. EXPECTING, when given, is the kind of message
that is to be all there is, as GPG-RUN-EXPECTING takes it, and VOUCHED, a hash
table given again for the next of several files, spares listing a key again. READ-WHOLE is called
as GPG-RUN calls it, and CHECK, a function of no arguments that may refuse the
work, before gpg runs, both on the thread of the work. In the background, the
terminal lent to gpg-agent's pinentry when ASKER (GPG-ASKER) says it asks there
\(GPG-IN-BACKGROUND, BUFFER, QUIET, AFTER and LEFT as it takes them); asked to
stop once gpg was done, it is done, not stopped. INPUT, a copy
made for gpg, and PASSPHRASE, for the minibuffer's loopback, are wiped once gpg
has them, and in any case once the job is taken in, as when no thread could be
had for it."
  (flet ((wipe ()
           (when (typep input 'vector) (fill input 0))
           (wipe-string passphrase)))
    (gpg-in-background words
                       (lambda (cancel)
                         (unwind-protect
                              (progn
                                (when check (funcall check))
                                (when (and (functionp input) (null output-to))
                                  (setf input (funcall input input-path)))
                                ;; the files read by gpg's pipes a block at a time, never whole in memory
                                (if output-to
                                    (destructuring-bind (target keep private origin) output-to
                                      (gpg-run-to-file target keep private arguments
                                                       :origin origin :expecting expecting
                                                       :input input :input-path input-path
                                                       :passphrase passphrase :cancel cancel
                                                       :second-path second-path :asker asker
                                                       :read-whole read-whole :vouched vouched))
                                    (gpg-run-expecting arguments :expecting expecting
                                                       :input input :input-path (and (null input) input-path)
                                                       :passphrase passphrase :cancel cancel
                                                       :second-path second-path :asker asker
                                                       :read-whole read-whole :vouched vouched)))
                           (wipe)))
                       then :asker asker :buffer buffer :quiet quiet :left left
                            :finished-p (lambda (output statuses &rest more)
                                          (declare (ignore output more))
                                          (not (gpg-status-p statuses "STOPPED")))
                            :after (lambda (done)
                                     (wipe)
                                     (when after (funcall after done))))))

(defun gpg-files-in-turn (paths start &optional finally)
  "Have gpg work on each of PATHS in turn, one at a time: START, a function of
a path and of AFTER, starts the work on one (RUN-GPG-WORK and the commands
on files take AFTER), and the next is started once that is taken in, each a
job of the buffer current when this was called, whichever is current then.
Stopping one stops the rest; leaving START without starting the work, as
\\[keyboard-quit] at a question it asks does, stops them too, the files left
said. FINALLY, when given, a function of no arguments, is called once, when
none is left or the rest was stopped."
  (let ((buffer (current-buffer)) (ended nil) (said nil))
    (labels ((end ()
               (unless ended
                 (setf ended t)
                 (when finally (funcall finally))))
             (not-done (paths)
               (message "Not done: ~{~a~^, ~}" (mapcar #'tuatara.io:native-file-name paths))
               (note-command-failed))
             (from (left)
               (if (null left)
                   (end)
                   (let ((started nil))
                     (unwind-protect
                          (let ((*current-buffer* (if (live-buffer-p buffer) buffer (current-buffer))))
                            (funcall start (first left)
                                     (lambda (done)
                                       (cond (done (from (rest left)))
                                             (t (when (rest left) (not-done (rest left)))
                                                (end)))))
                            (setf started t))
                       (unless (or started said)
                         (setf said t)
                         (not-done left)
                         (end)))))))
      (from paths))))

(defun gpg-finish-in-play (buffer)
  "While recorded keys play, wait for the work of gpg begun for BUFFER to end, each
file's in turn, and the wiping after it (FINISH-IN-PLAY, RIMU-FINISH-WIPING), and for
the lists of directories to show what it made, so that the next key acts on them as it
did when it was recorded. Nothing is waited for otherwise."
  (flet ((next (type) (find-if (lambda (job) (typep job type)) (tuatara.runtime:jobs-of buffer))))
    (when (keys-playing-p)
      (loop for wiping = (next 'wipe-job)
            for job = (or wiping (next 'gpg-job))
            while job
            do (cond (wiping (rimu-finish-wiping wiping buffer))
                     (t (finish-in-play job)
                        ;; a file to be wiped now is known to go: the lists are waited for after that
                        (unless (next 'wipe-job) (rimu-await-lists (list (buffer-directory buffer))))))))))

(defun gpg-free-targets (paths target)
  "Those of PATHS whose file made by gpg, TARGET, a function of a path, gives
its name, is free (GPG-TARGET-FREE-P): each one there asked about in turn. Of
two whose files would have one name (a.gpg and a.asc, both decrypted to a),
the first alone is kept, the others said to be left out."
  (let ((taken (make-hash-table :test 'equal)) (left '()))
    (prog1 (remove-if-not (lambda (path)
                            (let ((made (funcall target path)))
                              (if (gethash made taken)
                                  (progn (push path left) nil)
                                  (progn (setf (gethash made taken) t) (gpg-target-free-p made)))))
                          paths)
      (when left
        (message "Left out, as another file is made into the same name: ~{~a~^, ~}"
                 (mapcar #'tuatara.io:native-file-name (nreverse left)))))))

(defun gpg-own-passphrase (what &key fresh)
  "With the minibuffer asking for passphrases (GPG-MINIBUFFER-P), the passphrase
of your key for WHAT, asked for: NIL for RET alone (gpg-agent has it). NIL
when gpg-agent's pinentry asks. With FRESH, for one asked for once work in the
background is done, keys typed before it is shown are thrown away, and those that
would go to a pinentry in the terminal too."
  (if (gpg-minibuffer-p)
      (let ((typed (gpg-read-passphrase (format nil "Passphrase of your key for ~a (RET: gpg-agent has it): " what)
                                        :fresh fresh)))
        (if (zerop (length typed)) nil typed))
      (when (and fresh (eq (gpg-asker) :terminal))
        (discard-typed-ahead *editor*)
        nil)))

(defun gpg-message-passphrase (octets what)
  "With the minibuffer asking for passphrases (GPG-MINIBUFFER-P), the
passphrase to decrypt an encrypted message with, OCTETS its first octets or
all of it, WHAT naming it, asked for: its own when a passphrase opens it
\(OPENPGP-PASSPHRASE-OPENS-P), else your key's (GPG-OWN-PASSPHRASE). NIL when
gpg-agent's pinentry asks."
  (when (gpg-minibuffer-p)
    (if (openpgp-passphrase-opens-p octets)
        (gpg-passphrase-for what)
        (gpg-own-passphrase what))))

(defun write-gpg-output (path octets)
  "Write OCTETS, what gpg gave (keys exported), as the file at PATH, never
through a link; and show it in the lists of its directory."
  (tuatara.io:write-text-file (tuatara.text:octets->rope (coerce octets 'tuatara.text:octets)) path
                              :expected :any :follow-links nil)
  (paths-changed (list path)))

(defun gpg-target-free-p (path)
  "True when nothing is at PATH, or you say to write over what is."
  (or (null (tuatara.io:path-stamp path :follow nil))
      (yes-or-no-p* (format nil "Write over ~a?" (tuatara.io:native-file-name path))
                    :details (list (format nil "~a exists." (abbreviated-path path))))))

(defun confirm-decrypting-to-disk (what &optional details)
  "True when, asked, you say to decrypt WHAT (words naming a file, or files) to
disk, where its text can then be read; DETAILS, when given, are shown before
what the answer does."
  (yes-or-no-p* (format nil "Decrypt ~a to disk?" what)
                :details (details-lines details (and details "") "Its text is then on disk, where it can be read.")))

(defun gpg-stripped-name (path endings)
  "PATH without the first of ENDINGS it ends in (.gpg), or NIL."
  (let ((ending (find-if (lambda (e) (uiop:string-suffix-p (string-downcase path) e)) endings)))
    (and ending (subseq path 0 (- (length path) (length ending))))))

(defun decrypted-name (path)
  "The name a decrypted copy of the file at PATH is given: PATH without its
.gpg, .pgp or .asc, else PATH with .decrypted after it."
  (or (gpg-stripped-name path '(".gpg" ".pgp" ".asc")) (concatenate 'string path ".decrypted")))

;;; Files

(defun gpg-file-to (path target verb arguments said &key status private passphrase then after check input
                                                           vouched (origin path))
  "Run gpg with ARGUMENTS to VERB (encrypt, decrypt, sign) the file at PATH,
PASSPHRASE, for the minibuffer's loopback, wiped once gpg has it (RUN-GPG-WORK,
AFTER, CHECK and VOUCHED as it takes them). What gpg gives goes a block at a time into
a new file beside TARGET, never whole in memory; when gpg ends well, has given
back anything, and has said STATUS when given, or, for a STATUS of
DECRYPTION_OKAY, decrypted it whole (GPG-DECRYPTED-P), that file takes TARGET's
place, for you alone when PRIVATE, and is shown in the lists of its directory,
marked as come from outside when ORIGIN, PATH unless given, is untrusted
\(GPG-RUN-TO-FILE; NIL for what holds none of its text); say SAID (words), with what
signatures within a decrypted file come to, and call THEN, when given, with the
stamp of the file at PATH when gpg was given all of it, unchanged meanwhile,
else with NIL; asked to stop meanwhile, it is not called, and that is said. After
a decryption, files a decryption cut short earlier may have left beside TARGET
are named (CUT-SHORT-WRITES), none of them touched. Else
TARGET is left as it was, and the file is said not to be VERBed, and why. INPUT,
when given, is what gpg is given in place of the file (RUN-GPG-WORK)."
  (let ((name (tuatara.io:native-file-name path)) (read nil) (left '())
        (decrypting (equal status "DECRYPTION_OKAY")))
    (flet ((keep-p (statuses ok count)
             (cond (decrypting (gpg-decrypted-p statuses ok))
                   ;; nothing gpg makes is empty
                   (t (and ok (plusp count) (or (null status) (gpg-status-p statuses status)))))))
      (run-gpg-work (format nil "~aing ~a" verb name) arguments
                    (lambda (count statuses ok words)
                      (if (keep-p statuses ok count)
                          (progn (paths-changed (list target))
                                 ;; asked to stop once this was made: nothing follows it, no file wiped
                                 (let ((stopped (and then tuatara.runtime:*job-taken-in*
                                                     (car (tuatara.runtime:job-cancel
                                                           tuatara.runtime:*job-taken-in*)))))
                                   (message "~@[~a. ~]~a~@[. ~a~]~:[~;. Stopped there, the original kept~]~
                                             ~@[. Decrypted text cut short earlier may be in ~{~a~^, ~}, beside it: ~
                                             delete what you do not need~]"
                                            (and decrypting (decrypted-warning statuses ok))
                                            said (and decrypting (decrypted-words statuses words ok)) stopped left)
                                   (when (and then (not stopped)) (funcall then read))))
                          (progn (message "~a was not ~aed: ~a" name verb (gpg-failure-words statuses words))
                                 (note-command-failed))))
                    :input input :input-path path :passphrase passphrase :after after :vouched vouched
                    :check (lambda ()
                             (when check (funcall check))
                             (when decrypting
                               (setf left (tuatara.io:cut-short-writes (tuatara.io:parent-path target)))))
                    :read-whole (lambda (stamp) (setf read stamp))
                    :expecting (and decrypting :encrypted)
                    :output-to (list target #'keep-p private origin)))))

(defun encrypt-file-to (path encryption &key then after (passphrase nil passphrase-p))
  "Encrypt the file at PATH as ENCRYPTION says (:KEYS, :SYMMETRIC, and the keys'
:KEY-WORDS to name them by, as READ-ENCRYPTION chooses) into PATH.gpg, written
over when it exists; THEN called once it is written, as GPG-FILE-TO calls it,
AFTER as RUN-GPG-WORK takes it. PASSPHRASE, for the minibuffer's
loopback, is asked for when not given, and wiped once gpg has it."
  (let ((target (concatenate 'string path ".gpg")))
    (gpg-file-to path target "encrypt" (gpg-encrypt-arguments encryption)
                 (format nil "Encrypted as ~a~@[ to ~{~a~^, ~}~]~:[~; with a passphrase~]" (abbreviated-path target)
                         (or (getf encryption :key-words) (getf encryption :keys)) (getf encryption :symmetric))
                 :status "END_ENCRYPTION" :then then :after after
                 :passphrase (if passphrase-p
                                 passphrase
                                 (gpg-passphrase-for (tuatara.io:native-file-name path) :encrypting encryption)))))

(defun gpg-files-argument (prompt verb)
  "The files a gpg command on files works on, words naming them, and details
about them to show beside its questions (NIL for none), as three values. In a
list of a directory: the files marked, or the one on the line, the details
telling where they are when that is elsewhere, and how many the search filters
hide (RIMU-QUESTION); an error saying why when there is none to VERB.
Elsewhere, or with \\[universal-argument]: the file shown or asked for with
PROMPT (SHOWN-FILE-ARGUMENT)."
  (let ((buffer (current-buffer)))
    (if (and (not (prefix nil)) (typep (buffer-major-mode buffer) 'rimu-mode))
        (let ((paths (or (rimu-chosen-paths buffer :files-only t)
                         (refuse "~a" (rimu-nothing-words
                                       buffer verb :files-only t
                                       :none "No file here: mark files, or put the cursor on one")))))
          (multiple-value-bind (words details)
              (rimu-question nil paths :here (rimu-list-directory buffer))
            (values paths words details)))
        (let ((path (shown-file-argument prompt)))
          (values (list path) (tuatara.io:native-file-name path))))))

(defun gpg-encryption-answers (what encryption wipe-question)
  "With the minibuffer asking for passphrases (GPG-MINIBUFFER-P), the
passphrase to encrypt WHAT with as ENCRYPTION says (GPG-PASSPHRASE-FOR); what
WIPE-QUESTION, a function asking whether to wipe the original, then answers;
and when it is to be wiped, the passphrase asked for again, as typed then, to
check it opens what is made: three values, a passphrase NIL when it is not
asked. Leaving a later question, as \\[keyboard-quit] does, wipes the first
passphrase."
  (let ((passphrase (gpg-passphrase-for what :encrypting encryption)) (done nil))
    (unwind-protect
         (let* ((wipe (funcall wipe-question))
                (check (and wipe (getf encryption :symmetric) (gpg-minibuffer-p)
                            (gpg-read-passphrase "The passphrase again, to check it opens what is made: "))))
           (setf done t)
           (values passphrase wipe check))
      (unless done (wipe-string passphrase)))))

(define-command gpg-encrypt-file (:cursors :once)
  "Encrypt the file shown (in a list of a directory, the files marked, or the
one on the line; with \\[universal-argument], or where there is none, one asked
for) each into FILE.gpg, to the keys or with a passphrase chosen in the
minibuffer, commas between several, asked once. When you say so, asked once
too, wipe each file once it is encrypted (\\[wipe-file]): with a passphrase,
only after it, asked again, opens what was made. What is made of an untrusted
file is untrusted too, and so is what it is decrypted to."
  (multiple-value-bind (paths what details) (gpg-files-argument "Encrypt file: " "encrypt")
    (choose-encryption
     what '()
     (lambda (encryption)
       (let ((paths (gpg-free-targets paths (lambda (path) (concatenate 'string path ".gpg")))))
         (when paths
           (multiple-value-bind (passphrase wipe check)
               (gpg-encryption-answers what encryption
                                       (lambda ()
                                         (ask-wipe-original "the originals once encrypted" paths
                                                                 encryption)))
             (gpg-files-in-turn
              paths
              (lambda (path after)
                ;; the checking passphrase copied only once the file is encrypted, for the check to wipe
                (encrypt-file-to path encryption
                                 :passphrase (and passphrase (copy-seq passphrase))
                                 :after after
                                 :then (and wipe (lambda (read)
                                                   (wipe-original path (concatenate 'string path ".gpg") encryption
                                                                  read
                                                                  :passphrase (and check (copy-seq check)))))))
              (lambda ()
                (wipe-string passphrase)
                (wipe-string check)))))))
     :details details)
    (gpg-finish-in-play (current-buffer))))

(defun decrypt-file-to (path target &key then after vouched)
  "Decrypt the file at PATH into the file TARGET, for you alone; THEN called
once it is written, as GPG-FILE-TO calls it, AFTER and VOUCHED as RUN-GPG-WORK
takes them."
  (gpg-file-to path target "decrypt" (list "--decrypt" "--output" "-")
               (format nil "Decrypted as ~a, for you alone" (abbreviated-path target))
               :status "DECRYPTION_OKAY" :private t :then then :after after :vouched vouched
               ;; the file read for it only when it is asked here
               :passphrase (and (gpg-minibuffer-p)
                                (gpg-message-passphrase (tuatara.io:file-head path)
                                                        (tuatara.io:native-file-name path)))))

(defun gpgconf-path ()
  "gpgconf, GnuPG's program that runs its parts: the one beside gpg
\(*GPG-PROGRAM*), else the one in the system's own directories of programs;
NIL when there is none."
  (let ((gpg (gpg-path)))
    (or (and gpg (tuatara.io:find-program (tuatara.io:path-join (tuatara.io:parent-path gpg) "gpgconf")))
        (tuatara.io:sandbox-find-program "gpgconf"))))

(define-command gpg-lock (:cursors :once)
  "Make gpg-agent forget every passphrase it keeps for a while (ten minutes,
as it comes, its default-cache-ttl), of encrypted files and of your keys: the
next to open one asks again. Text already open stays open: kill those
buffers too to lock it away."
  (let ((gpgconf (or (gpgconf-path)
                     (tuatara.io:program-missing "gpgconf" :why (outside-program-install-words :gpg))))
        (environment (gpg-environment :agent)))
    ;; reloading gpg-agent flushes its cache; one not running keeps nothing
    (gpg-in-background "making gpg-agent forget"
                       (lambda (cancel)
                         (declare (ignore cancel))
                         (nth-value 1 (tuatara.io:program-output (list gpgconf "--reload" "gpg-agent")
                                                                 :capture nil :seconds 5 :environment environment)))
                       (lambda (done)
                         (message (if done
                                      "gpg-agent has forgotten the passphrases it kept"
                                      "gpg-agent could not be told to forget its passphrases: gpgconf failed or took ~
                                       over 5 seconds")))
                       :asker :agent :quiet t)))

(define-command gpg-decrypt-file (:cursors :once)
  "Decrypt the file shown (in a list of a directory, the files marked, or the
one on the line; with \\[universal-argument], or where there is none, one asked
for) into its name without .gpg, for you alone, after asking once: the text is
then on disk where it can be read. One file is decrypted to a name asked for,
the one without .gpg offered. To read it, visit the encrypted file instead:
its text stays in memory."
  (multiple-value-bind (paths what details) (gpg-files-argument "Decrypt file: " "decrypt")
    (let ((named (and (null (rest paths))
                      (read-native-path "Decrypt to: " :initial (abbreviated-path (decrypted-name (first paths)))
                                                       :kind :any :writing t))))
      (flet ((target (path) (or named (decrypted-name path))))
        (when (or named (rest paths))
          (let ((paths (gpg-free-targets paths #'target)) (vouched (make-hash-table :test 'equal)))
            (when (and paths (confirm-decrypting-to-disk what details))
              (gpg-files-in-turn paths (lambda (path after)
                                         (decrypt-file-to path (target path) :after after :vouched vouched)))
              (gpg-finish-in-play (current-buffer)))))))))

(defparameter *signature-kinds*
  '(("detached signature (FILE.sig)" ".sig" "--detach-sign")
    ("clear-signed text (FILE.asc)" ".asc" "--clearsign")
    ("signed file (FILE.gpg)" ".gpg" "--sign"))
  "The kinds of signature gpg-sign-file makes: the words asked with, the ending of the file made, gpg's option.")

(defun read-signature-kind (&optional details)
  "The kind of signature to make, asked for, with DETAILS shown beside the
question when given: an entry of *SIGNATURE-KINDS*."
  (assoc (completing-read "Signature: "
                          (mapcar #'first *signature-kinds*)
                          :require-match t
                          :default (first (first *signature-kinds*))
                          :details details)
         *signature-kinds* :test #'string=))

(defun signature-name (path kind)
  "The name of the signature of the file at PATH that KIND, an entry of
*SIGNATURE-KINDS*, makes: PATH and the kind's ending."
  (concatenate 'string path (second kind)))

(defun clear-signing-p (kind)
  "True when KIND, an entry of *SIGNATURE-KINDS*, is clear-signed text."
  (equal (third kind) "--clearsign"))

(defun sign-file-as (path kind passphrase &key after without-blanks)
  "Sign the file at PATH as KIND (an entry of *SIGNATURE-KINDS*) says, into
its SIGNATURE-NAME, written over when it exists; PASSPHRASE, for the
minibuffer's loopback, wiped once gpg has it; AFTER as RUN-GPG-WORK takes it.
With WITHOUT-BLANKS, the text clear-signed is the file's without the blanks its
lines end in; the file stays as it is. Text with a line too long to clear-sign
is refused (REFUSE-CUT-LINES). A signature that holds the text is marked as come
from outside when the file at PATH is untrusted; a detached one never is."
  (let ((target (signature-name path kind)))
    (gpg-file-to path target "sign" (list (third kind) "--output" "-")
                 (format nil "Signed~:[~;, the blanks at line ends taken away~]: ~a" without-blanks
                         (abbreviated-path target))
                 :status "SIG_CREATED" :passphrase passphrase :after after
                 ;; a detached signature holds nothing of the text
                 :origin (if (equal (third kind) "--detach-sign") nil path)
                 :check (and (clear-signing-p kind) (not without-blanks)
                             (lambda () (call-with-file-text path (tuatara.io:path-stamp path) #'refuse-cut-lines)))
                 :input (and without-blanks (lambda (held) (file-without-line-end-blanks held path))))))

(defun sign-file-detached (path then &key key sha256)
  "Make a detached signature of the file at PATH in a new file beside it, PATH.sig,
in the background, check it as gpg checks any, and call THEN on the editor's
thread: with the signature's path and what gpg says of it in words; or with NIL
and the words saying why there is none. THEN is called once, whatever happens, when
you give up the passphrase, when that cannot be asked for, or when you stop the job.

KEY names the key to sign with (SETTLE-SIGNING-KEY): best its fingerprint, else its
ID, or a user ID, all of it, its address or its name. It is settled before anything
is signed: a name that fits no key of yours, or more than one, signs nothing, and so
does a part of a name. The key signs by the signing subkey gpg chooses, the newest.
To sign with one subkey, give its fingerprint, with or without gpg's ! at its end;
the primary key's with ! has the primary key itself sign. NIL is gpg's own choice
for you, your default key. The passphrase is asked for as \\[gpg-sign-file] asks for
it.

Nothing is written over: with a file of that name there, nothing is signed. The
signature of a file from outside is marked as come from outside too. The
signature is told as made only when it was read back from the disk and found good,
of the file at PATH, the only one in its file, and by KEY or a subkey of it; else
its file is deleted. With SHA256, the sum in hex of what is to be signed
\(SUMS-REPORT-SHA256), a file that holds anything else is not signed: the sum is
taken of the octets gpg is given. A signature shows that the file is the one signed,
and not when: the time in it is this computer's."
  (let ((name (tuatara.io:native-file-name path)) (told nil) (passphrase nil) (asker nil))
    (flet ((tell (signature words)
             (unless (shiftf told t) (funcall then signature words))))
      (let ((trouble (handling-errors-reported ("asking for the passphrase to sign ~a" path)
                         (progn (setf passphrase (gpg-own-passphrase (format nil "signing ~a" name) :fresh t)
                                      asker (gpg-asker))
                                nil)
                       (quit () "the passphrase was not given")
                       (error (condition)
                         (wipe-string passphrase)
                         (format nil "the passphrase could not be asked for: ~a"
                                 (tuatara.runtime:failure-words condition :said t))))))
        (if trouble
            (tell nil trouble)
            (gpg-in-background (format nil "signing ~a" name)
                               (lambda (cancel)
                                 (unwind-protect
                                      (handler-case (make-detached-signature path key sha256 passphrase asker cancel)
                                        ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
                                          (values nil (tuatara.runtime:failure-words condition :said t))))
                                   (wipe-string passphrase)))
                               #'tell
                               :asker asker :left "nothing signed"
                               :finished-p (lambda (signature words) (declare (ignore words)) signature)
                               :after (lambda (done)
                                        (declare (ignore done))
                                        (wipe-string passphrase)
                                        (tell nil "the signing was stopped or failed"))))))))

(defun make-detached-signature (path key sha256 passphrase asker cancel)
  "Do what SIGN-FILE-DETACHED says, on the thread of its job, PASSPHRASE, ASKER and
CANCEL as GPG-RUN takes them. Two values, as its THEN takes them."
  (let ((target (signature-name path (first *signature-kinds*))) (read nil) (kept nil))
    (when (tuatara.io:path-stamp target :follow nil) (refuse "~a is there already" target))
    (multiple-value-bind (given allowed) (and key (settle-signing-key key cancel))
      (multiple-value-bind (octets statuses ok said)
          (gpg-run (append '("--detach-sign") (and given (list "--local-user" given)) '("--output" "-"))
                   :input-path path :passphrase passphrase :cancel cancel :asker asker
                   :sum-read t :read-whole (lambda (stamp sum) (declare (ignore stamp)) (setf read sum)))
        ;; SIG_CREATED's sixth field is the fingerprint of the key that signed
        (let ((signer (sixth (tuatara.text:split-words (or (gpg-status-rest statuses "SIG_CREATED") "")
                                                       '(#\Space)))))
          (cond ((not (and ok signer (plusp (length octets)))) (values nil (gpg-failure-words statuses said)))
                ((null read) (values nil (format nil "~a changed while it was signed" path)))
                ((and sha256 (string-not-equal sha256 read))
                 (values nil (format nil "~a is not what was to be signed: its SHA-256 is ~a, not ~a"
                                     path read sha256)))
                ((and key (not (member signer allowed :test #'string-equal)))
                 (values nil (format nil "gpg signed with another key, ~a, than the one asked for" signer)))
                (t (keeping-untrusted (path target)
                     (tuatara.io:write-new-file target octets :sync t))
                   (unwind-protect
                        (multiple-value-bind (words good) (detached-signature-words path target signer cancel)
                          (setf kept good)
                          (if good (values target words) (values nil words)))
                     (unless kept (tuatara.io:remove-file-if-there target))))))))))

(defun detached-signature-words (path signature signer cancel)
  "What gpg says of the detached signature in the file SIGNATURE of the file at PATH,
in words, and true when it is good, the only one, and made by the key whose
fingerprint is SIGNER."
  (multiple-value-bind (output statuses ok said)
      (gpg-run-expecting (list "--verify" "--" :second-input "-")
                         :expecting :signature :input-path path :second-path signature :cancel cancel)
    (declare (ignore output))
    (let ((signatures (gpg-signatures statuses)))
      (values (signature-words statuses said ok)
              (and (member (signature-state statuses ok) '(:good :named :trusted))
                   (null (rest signatures))
                   (equal signer (getf (first signatures) :fingerprint)))))))

(defun file-without-line-end-blanks (path called)
  "The text of the file at PATH, CALLED so in messages, to clear-sign, without the
blanks its lines end in (WITHOUT-LINE-END-BLANKS), as octets. Refused when it cannot
be read, is too large to hold in memory, or has a line gpg would cut."
  (or (call-with-file-text path (tuatara.io:path-stamp path)
                           (lambda (rope)
                             (unless (heap-room-p (* 4 (tuatara.text:rope-octet-length rope)))
                               (refuse "there is no room in memory for its text without the blanks at line ends: ~
                                        take them away in the file first"))
                             (let ((octets (tuatara.text:rope-octets rope)))
                               (unwind-protect
                                    (let ((text (without-line-end-blanks octets)))
                                      (refuse-cut-lines (tuatara.text:make-rope text))
                                      text)
                                 (fill octets 0)))))
      (refuse "~a could not be read, or changed meanwhile" (tuatara.io:native-file-name called))))

(defun refuse-cut-lines (rope)
  "Refuse to clear-sign ROPE's text when gpg would cut a line of it, saying
which and what to do instead (UNSIGNED-LINE-WORDS)."
  (let ((words (unsigned-line-words rope 0 (tuatara.text:rope-octet-length rope) :plain)))
    (when words
      (refuse "gpg would cut off ~a: change that, or sign the file by a detached signature ~
               (FILE.sig) or as a signed file (FILE.gpg), which cover all of it" words))))

(defun line-end-blanks-p (rope)
  "True when a line of ROPE's text ends in blanks gpg would leave unsigned."
  (nth-value 1 (unsigned-line-words rope 0 (tuatara.text:rope-octet-length rope) :plain)))

(defun take-away-blanks-p (what)
  "True when, asked, you say to take away the blanks at line ends of WHAT, words
for the text to be clear-signed; NIL for no. Keys typed before the question shows,
while the text was looked at, do not answer it."
  (y-or-n-p* "Take away blanks at line ends?" :fresh t
             :details (list (format nil "gpg does not sign the blanks a line ends in, and ~a has some. Yes signs the ~
                                         text without them."
                                    what)
                            ""
                            "In a mail, the line \"-- \" above your name is known by its blank.")))

(define-command gpg-sign-file (:cursors :once)
  "Sign the file shown (in a list of a directory, the files marked, or the one
on the line; with \\[universal-argument], or where there is none, one asked for)
with your key: a detached signature (FILE.sig, the file left as it is),
clear-signed text (FILE.asc) or a signed file (FILE.gpg), asked which, once.
gpg does not sign the blanks at the end of a line of clear-signed text: when
there are some, looked for in the background, you are asked whether to sign the
text without them, the file left as it is, or else to make a detached signature,
which covers them. Text with a line of more than 19,993 octets is not
clear-signed, as gpg would cut the line. Of an untrusted file, clear-signed text
and a signed file are untrusted too, as they hold its text; a detached signature
is not."
  (multiple-value-bind (paths what details) (gpg-files-argument "Sign file: " "sign")
    (let ((kind (read-signature-kind details)))
      (if (clear-signing-p kind)
          (gpg-in-background (format nil "looking at ~a" what)
                             (lambda (cancel)
                               (declare (ignore cancel))
                               (remove-if-not (lambda (path)
                                                (call-with-file-text path (tuatara.io:path-stamp path)
                                                                     #'line-end-blanks-p))
                                              paths))
                             (lambda (blanks)
                               (undone-said ("Not signed: ~a" what) (sign-files-asking paths what kind blanks)))
                             :asker :agent)
          (sign-files-asking paths what kind '()))
      (gpg-finish-in-play (current-buffer)))))

(defun sign-files-asking (paths what kind blanks)
  "Sign the files at PATHS, WHAT in words, as KIND says, in turn, the questions
asked first: for BLANKS, those of PATHS to clear-sign that have blanks at line
ends, whether to take them away or to make detached signatures instead, neither
leaving them out; whether to write over files; and the passphrase."
  (let* ((names (format nil "~{~a~^, ~}" (mapcar #'tuatara.io:native-file-name blanks)))
         (taken (and blanks (take-away-blanks-p names)))
         (detached (and blanks (not taken)
                        (y-or-n-p* "Make a detached signature (FILE.sig) instead?" :fresh t
                                   :details
                                   (list (format nil "For ~a: it covers the blanks too, and leaves the file as it is."
                                                 names))))))
    (flet ((blank-p (path) (member path blanks :test #'string=)))
      (flet ((kind-of (path) (if (and detached (blank-p path)) (first *signature-kinds*) kind)))
        (when (and blanks (not taken) (not detached))
          (message "Not signed: ~a" names)
          (setf paths (remove-if #'blank-p paths)))
        (let* ((paths (gpg-free-targets paths (lambda (path) (signature-name path (kind-of path)))))
               (passphrase (and paths (gpg-own-passphrase (format nil "signing ~a" what) :fresh t))))
          (gpg-files-in-turn paths
                             (lambda (path after)
                               (sign-file-as path (kind-of path) (and passphrase (copy-seq passphrase))
                                             :after after :without-blanks (and taken (blank-p path) t)))
                             (lambda () (wipe-string passphrase))))))))

(defparameter *signature-troubles*
  '((:bad . "BAD signature") (:revoked . "key REVOKED") (:expired-key . "key EXPIRED") (:expired . "signature EXPIRED")
    (:missing . "signature NOT checked: no key") (:error . "signature NOT checked"))
  "What is wrong with a signature that is not good, worst first: each what
GPG-SIGNATURES calls it, and few words for it.")

(defun signature-trusted-p (signature)
  "True when the key of SIGNATURE, one of GPG-SIGNATURES, counts as trusted: gpg
trusts it under a name that is known. Trust is of a name of a key, not of the key."
  (and (member (getf signature :trust) *trusted-keys*) (getf signature :vouched) t))

(defun signature-other-name (signature)
  "The name gpg gives for the signer of SIGNATURE, one of GPG-SIGNATURES, when its
key is trusted under another name and nobody vouches for this one; else NIL."
  (and (signature-trusted-p signature)
       (string/= (getf signature :vouched) (or (getf signature :name) ""))
       (getf signature :name)))

(defun signature-troubles (statuses ok)
  "What must be known first of what gpg's STATUSES of a verification say, OK true
when gpg ended well: a list of a few words each, always the same ones, the worst
first, for a signature that is not good, for more than was signed, for a key
that is not trusted, and for one trusted that goes by a name nobody vouches for.
NIL when all is good, signed and by keys trusted."
  (let* ((signatures (gpg-signatures statuses))
         (kinds (mapcar (lambda (signature) (getf signature :status)) signatures)))
    (append (loop for (kind . words) in *signature-troubles* when (member kind kinds) collect words)
            (cond ((null signatures) (list "NOT checked"))
                  ((and (not ok) (every (lambda (kind) (eq kind :good)) kinds)) (list "NOT verified")))
            (cond ((null signatures) '())
                  ((gpg-status-p statuses "MORE") (list "NOT all signed"))
                  ((gpg-status-p statuses "UNSEEN") (list "perhaps NOT all signed")))
            (when (find-if (lambda (signature) (and (eq (getf signature :status) :good)
                                                    (not (signature-trusted-p signature))))
                           signatures)
              (list "key NOT trusted"))
            (when (some #'signature-other-name signatures) (list "another name NOT trusted")))))

(defun troubles-first (troubles words)
  "WORDS, with TROUBLES (SIGNATURE-TROUBLES) before them, if any: no width of a
window, and nothing a signer chose, then hides those."
  (format nil "~@[~{~a~^; ~}. ~]~a" troubles words))

(defun signer-shown (name)
  "NAME, the name a key gives its owner, in quotes, as whoever made the key chose
it: what would hide or end it is written out or replaced (ESCAPE-CONTROLS), and
a long one cut, by its width and by how many characters it has."
  (let* ((most 60)
         (name (tuatara.runtime:secrets-hidden name))
         ;; letters that take no width would never fill it
         (name (if (> (length name) (* 2 most)) (format nil "~a…" (subseq name 0 (* 2 most))) name))
         (plain (substitute-if #\' (lambda (char) (find char "\"“”„‟«»″＂ʺ˝")) (tuatara.display:escape-controls name))))
    (format nil "\"~a\"" (tuatara.display:shorten-told plain most))))

(defun signature-words (statuses said ok)
  "What gpg's STATUSES of a verification say, in words, of every signature in
turn, those that are not good first: who signed, when and how far the key is
trusted, or why the signature does not hold. A key trusted is given the name it
is trusted under. OK, true when gpg ended well, and SAID, what it said besides,
tell of a failure the signatures do not account for. It begins \"Good
signature\" only for a single good signature on which gpg ended well."
  (flet ((words (signature)
           (destructuring-bind (&key status key-id name made trust vouched &allow-other-keys) signature
             (let ((name (if name (signer-shown name) key-id)) (other (signature-other-name signature)))
               (ecase status
                 (:good (format nil "good signature by ~a (key ~a)~@[, made ~a~], by ~a~@[, which also calls itself ~
                                     ~a, a name nobody vouches for~]"
                                (if vouched (signer-shown vouched) name) key-id
                                (and made (time-words made))
                                (cond ((and (member trust *trusted-keys*) (not vouched))
                                       "a key gpg trusts, but under no name that could be told")
                                      (t (case trust
                                           (:ultimate "a key you trust ultimately (yours)")
                                           (:fully "a key trusted fully")
                                           (:marginal "a key trusted marginally")
                                           (:never "a key you never trust")
                                           (t "a key whose owner nothing confirms (not certified)"))))
                                (and other (signer-shown other))))
                 (:bad (format nil "BAD signature by ~a: the file was changed after it was signed, or the ~
                                    signature is not for it" name))
                 (:expired (format nil "signature by ~a, which has expired" name))
                 (:expired-key (format nil "signature by ~a, whose key has expired" name))
                 (:revoked (format nil "signature by ~a, whose key is revoked" name))
                 (:missing (format nil "signed by key ~a, which you do not have: import it (M-x gpg-keys-import) ~
                                        to check the signature" key-id))
                 (:error (format nil "a signature~@[ by key ~a~] that gpg could not check" key-id)))))))
    (let* ((signatures (stable-sort (copy-list (gpg-signatures statuses)) #'<
                                    :key (lambda (signature)
                                           (or (position (getf signature :status) *signature-troubles* :key #'car)
                                               (+ (length *signature-troubles*)
                                                  (cond ((not (signature-trusted-p signature)) 0)
                                                        ((signature-other-name signature) 1)
                                                        (t 2)))))))
           (text (format nil "~:[~*~;~d signatures: ~]~{~a~^; ~}"
                         (rest signatures) (length signatures) (mapcar #'words signatures))))
      (cond ((null signatures) (format nil "No signature checked: ~a" (gpg-failure-words statuses said)))
            ((and (not ok) (every (lambda (signature) (eq (getf signature :status) :good)) signatures))
             (format nil "Not verified, gpg failed (~a); of the signatures it said: ~a"
                     (gpg-failure-words statuses said) text))
            ((rest signatures) text)
            (t (concatenate 'string (string-upcase (subseq text 0 1)) (subseq text 1)))))))

(define-command gpg-verify-file (:cursors :once)
  "Check the signature of the file shown (in a list of a directory, the files
marked, or the one on the line; with \\[universal-argument], or where there is
none, one asked for): a detached signature (FILE.sig, FILE.asc) against its
file, else the signature within the file, which says nothing of another file it
is named after; say who signed it, when, and how far that key is trusted, and
when the file holds anything that was not signed, that it does. Of several,
say how many have a good signature for all of the file and which have not, and
list what was found of each in a window of its own, unless all are good by
keys trusted fully. Neither file's access time changes."
  (let ((paths (gpg-files-argument "Verify file: " "verify")) (found '())
        (vouched (make-hash-table :test 'equal)))
    (if (rest paths)
        (gpg-files-in-turn paths
                           (lambda (path after)
                             (verify-file-at path :after after :vouched vouched
                                                  :then (lambda (&rest what) (push (cons path what) found))))
                           (lambda () (say-verified paths (reverse found))))
        (gpg-files-in-turn paths (lambda (path after) (verify-file-at path :after after))))
    (gpg-finish-in-play (current-buffer))))

(defun signature-state (statuses ok)
  "What gpg's STATUSES of a verification come to, OK true when gpg ended well:
:TRUSTED for good signatures alone, each by a key trusted fully or yours; :NAMED
for such, one by a key that also goes by a name nobody vouches for; :GOOD for
good ones alone; :PART for good ones of a file that holds more than what
was signed, or may (GPG-RUN-EXPECTING); else NIL."
  (let ((signatures (gpg-signatures statuses)))
    (cond ((not (and ok signatures (every (lambda (signature) (eq (getf signature :status) :good)) signatures))) nil)
          ((or (gpg-status-p statuses "MORE") (gpg-status-p statuses "UNSEEN")) :part)
          ((some #'signature-other-name signatures) (if (every #'signature-trusted-p signatures) :named :good))
          ((every #'signature-trusted-p signatures) :trusted)
          (t :good))))

(defparameter *verified-states*
  '((nil . "NOT good") (:unchecked . "NOT checked") (:own . "NOT for the file named") (:part . "NOT all signed")
    (:good . "key NOT trusted") (:named . "another name NOT trusted") (:trusted . "good"))
  "What checking a signature came to (SIGNATURE-STATE, VERIFY-FILE-AT), worst
first, each with few words for it.")

(defun signature-signers (statuses)
  "The fingerprints of the primary keys that made the good signatures gpg's
STATUSES of a verification tell of, each once."
  (remove-duplicates (loop for signature in (gpg-signatures statuses)
                           when (and (eq (getf signature :status) :good) (getf signature :primary))
                             collect (getf signature :primary))
                     :test #'string=))

(defun verified-count-words (found things &optional signers)
  "How many of FOUND, each (NAME . STATE), came to each of *VERIFIED-STATES*,
the worst first and the good last, THINGS (\"3 files\") saying of how many;
then, when the good ones have more than one of SIGNERS (SIGNATURE-SIGNERS)
between them, by how many keys, and the names of those that are not good."
  (let ((groups (loop for (state . words) in *verified-states*
                      for names = (loop for (name . its) in found when (eq its state) collect name)
                      when names collect (list state words names))))
    (format nil "~{~a~^, ~} of ~a~@[, the good by ~d different keys~]~:{. ~a: ~a~}"
            (loop for (nil words names) in groups collect (format nil "~d ~a" (length names) words))
            things
            (let ((count (length (remove-duplicates signers :test #'string=)))) (and (> count 1) count))
            (loop for (state words names) in groups
                  unless (eq state :trusted) collect (list words (names-shown names :separator :words))))))

(defun say-verified (paths found)
  "Say what checking the signatures of the files at PATHS found: FOUND holds
\(PATH WORDS STATE SIGNERS) for each one checked, as VERIFY-FILE-AT gives them. One
message says how many are good, after how many are not, are not checked, are not
all signed or are by keys not trusted, which it names (VERIFIED-COUNT-WORDS); the
words of each are listed in a help buffer unless all are :TRUSTED."
  (flet ((name (path) (tuatara.display:shorten-told (tuatara.io:native-file-name path) 60)))
    (let ((states (loop for path in paths
                        for entry = (find path found :key #'first :test #'string=)
                        collect (cons (name path) (if entry (third entry) :unchecked)))))
      (unless (or (null found) (every (lambda (entry) (eq (cdr entry) :trusted)) states))
        (show-help (escape-key-marks
                    (format nil "Signatures checked~%~%~:{~a~%~}~@[Not checked: ~{~a~^, ~}~%~]"
                            (loop for (nil words) in found collect (list (tuatara.display:escape-controls words)))
                            (loop for (name . state) in states
                                  when (eq state :unchecked) collect (tuatara.display:escape-controls name))))))
      (message "~a" (verified-count-words states (format nil "~d files" (length paths))
                                          (loop for (nil nil state signers) in found
                                                when (eq state :trusted) append signers))))))

(defun gpg-status-rest (statuses name)
  "What follows NAME on the line of STATUSES, gpg's status lines, called so; NIL
when nothing does."
  (let ((line (gpg-status-p statuses name)))
    (and line (> (length line) (1+ (length name))) (subseq line (1+ (length name))))))

(defun unsigned-words (statuses)
  "What is to be said, after what the signatures come to, of the rest of what
gpg's STATUSES of a verification (GPG-RUN-EXPECTING) tell of; NIL when
everything was signed."
  (cond ((null (gpg-signatures statuses)) nil)
        ((gpg-status-p statuses "MORE")
         (format nil "; there is more in it that was NOT signed: ~a"
                 (or (gpg-status-rest statuses "MORE") "only the signed part was checked")))
        ((gpg-status-p statuses "UNSEEN")
         "; whether there is more in it that was not signed could not be seen: only the signed part was checked")
        ((or (gpg-status-p statuses "COMMENT") (gpg-status-p statuses "BLANKS"))
         (format nil "~@[; its armour has a line nobody signed: ~a~]~:[~;; blanks at line ends are not signed~]"
                 (gpg-status-rest statuses "COMMENT") (gpg-status-p statuses "BLANKS")))))

(defun signature-file-head (path)
  "The first 200 octets of the file at PATH, for telling what signature it
holds; none when it is no regular file or cannot be read."
  (or (tuatara.io:file-head path 200) (make-array 0 :element-type '(unsigned-byte 8))))

(defun clear-signed-file-p (path)
  "True when the file at PATH is clear-signed text, its signature its own
\(-----BEGIN PGP SIGNED MESSAGE-----)."
  (search "-----BEGIN PGP SIGNED MESSAGE-----" (tuatara.text:lenient-string (signature-file-head path))))

(defun detached-signature-file-p (path)
  "True when the file at PATH begins as a detached OpenPGP signature does:
armoured (-----BEGIN PGP SIGNATURE-----), or a signature packet. Clear-signed
text (CLEAR-SIGNED-FILE-P), whose armoured signature follows the text, is none."
  (let ((head (signature-file-head path)))
    (or (and (search "-----BEGIN PGP SIGNATURE-----" (tuatara.text:lenient-string head))
             (not (clear-signed-file-p path)))
        (eql 2 (tuatara.io:openpgp-packet-header head 0)))))

(defun verify-file-at (path &key after then vouched)
  "Check the signature of the file at PATH, as \\[gpg-verify-file] does, and say
what was found, or with THEN, call it instead with the words, what they come
to (SIGNATURE-STATE) and who signed (SIGNATURE-SIGNERS). AFTER and VOUCHED are as
RUN-GPG-WORK takes them. The words name the file checked, and the detached
signature it was checked by. A detached signature
\(.sig, .sign, .asc) is checked against the file it is beside, and a file with
one beside it against that. Else the signature the file holds itself is
checked, as for clear-signed text, a signed file, or a .asc beside a file that
is no detached signature. That tells nothing of the file it is named after,
when there is one: the words say first that it was not checked, and a good
signature comes to :OWN. When the file at PATH holds anything that was not
signed, before, after or around what was, the words say so. What is wrong comes
before all else in them (SIGNATURE-TROUBLES). A signature's file
holding anything but signatures vouches for nothing: gpg is not asked, and the
words say that the file it is for was not checked."
  (multiple-value-bind (signature data) (signature-to-verify path)
    (run-gpg-work (format nil "verifying ~a" (tuatara.io:native-file-name path))
                  (if data (list "--verify" "--" :second-input "-") (list "--verify" "--" "-"))
                  (lambda (output statuses ok said)
                    (declare (ignore output))
                    (let* ((named (if data
                                      (and (gpg-status-p statuses "NOT-DETACHED") data)
                                      (and (gpg-signatures statuses) (file-named-after path))))
                           (state (signature-state statuses ok))
                           (unchecked (and named (format nil "~a was NOT checked~:[, as this holds signed text of ~
                                                              its own. Of that text~;~]: "
                                                         (tuatara.io:native-file-name named) data)))
                           (words (troubles-first
                                   (append (and named (list "the file named NOT checked"))
                                           (signature-troubles statuses ok))
                                   (format nil "~a~@[ (by ~a)~]: ~@[~a~]~a~@[~a~]"
                                           (tuatara.io:native-file-name (or data path))
                                           (and data (tuatara.io:native-file-name signature))
                                           unchecked
                                           (signature-words statuses said ok)
                                           (unsigned-words statuses)))))
                      (if then
                          (funcall then words (if (and state named) :own state) (signature-signers statuses))
                          (message "~a" words))))
                  :input-path (or data signature) :second-path (and data signature) :after after :vouched vouched
                  :expecting (if data :signature :signed))))

(defparameter *signature-endings* '(".sig" ".sign" ".asc")
  "What the name of a detached signature's file ends in, after the name of the
file it signs, or two of them (report.pdf.sig.asc).")

(defun gpg-stripped-names (path endings)
  "PATH without the ending of ENDINGS it has, then without the one before that,
and so on: a list, the longest name first."
  (loop for name = (gpg-stripped-name path endings) then (gpg-stripped-name name endings)
        while (and name (not (uiop:string-suffix-p name "/"))) collect name))

(defun file-named-after (path)
  "The file that PATH, a signature's or a signed file's name, is named after
\(report.pdf for report.pdf.sig or report.pdf.sig.asc), when it is there, be it
a symbolic link that leads nowhere; else NIL."
  (find-if (lambda (name) (tuatara.io:path-kind name :follow nil))
           (gpg-stripped-names path (append *signature-endings* '(".gpg" ".pgp")))))

(defun signature-to-verify (path)
  "What checking the signature of the file at PATH reads (VERIFY-FILE-AT),
as three values: the file holding the signature; the file it signs when that
is a detached signature (*SIGNATURE-ENDINGS*, or one beside PATH), else NIL; and
the signature found beside PATH, else NIL."
  (let* ((names (gpg-stripped-names path *signature-endings*))
         ;; of report.pdf.sig.asc, report.pdf.sig is another form of the signature, not what it signs
         (stripped (or (find-if (lambda (name) (and (tuatara.io:path-stamp name)
                                                    (not (detached-signature-file-p name))))
                                names)
                       (first names)))
         (beside (and (null stripped) (not (clear-signed-file-p path))
                      (find-if (lambda (name) (and (tuatara.io:path-stamp name) (detached-signature-file-p name)))
                               (loop for ending in (append *signature-endings* '(".sig.asc"))
                                     collect (concatenate 'string path ending)))))
         (signature (or beside path))
         (data (or stripped (and beside path))))
    (values signature
            (and data (tuatara.io:path-stamp data) (detached-signature-file-p signature) data)
            beside)))

;;; The region

(defun region-or-error (buffer)
  "BUFFER's selection (SELECTED-REGION), as two values, its start and end; an
error when no text is selected."
  (values-list (or (selected-region buffer) (refuse "Select the text first"))))

(defun replace-region-when-unchanged (buffer start end version text words &key before line-end)
  "Replace BUFFER's text from START below END with TEXT (octets) as one edit, when
the buffer is still at VERSION, with LINE-END the buffer's own line end
\(BUFFER-NEWLINE) put in after it, the selection ending with the text it held,
BEFORE, a function of no arguments, called first when given; else say that
WORDS was not put in, the text having changed. A buffer made read-only
meanwhile is refused before BEFORE is called. True when it was put in."
  (if (and (live-buffer-p buffer) (eq (tuatara.buffer:buffer-version buffer) version))
      (progn (check-writable buffer)
             (when before (funcall before))
             (if line-end
                 (let ((octets (concatenate 'tuatara.text:octets text (tuatara.text:string-octets
                                                                       (tuatara.buffer:buffer-newline buffer)))))
                   (unwind-protect (tuatara.buffer:buffer-replace buffer start end octets)
                     (fill octets 0)))
                 (tuatara.buffer:buffer-replace buffer start end text))
             (drop-selection buffer)
             t)
      (progn (message "~a: the text changed meanwhile, nothing put in" words) nil)))

(define-command gpg-encrypt-region ()
  "Encrypt the text selected in place, as an armoured block (-----BEGIN PGP
MESSAGE-----), to the keys or with a passphrase chosen in the minibuffer."
  (let ((buffer (current-buffer)))
    (check-writable buffer)
    (multiple-value-bind (start end) (region-or-error buffer)
      (let ((version (tuatara.buffer:buffer-version buffer)))
        (choose-encryption "the selection" '()
                           (lambda (encryption)
                             (let* ((passphrase (gpg-passphrase-for "the selection" :encrypting encryption))
                                    (plain (tuatara.text:rope-octets (tuatara.text:version-rope version)
                                                                     :start start
                                                                     :end end)))
                               (run-gpg-work "encrypting the selection"
                                             (cons "--armor" (gpg-encrypt-arguments encryption))
                                             (lambda (output statuses ok said)
                                               (if (gpg-encrypted-p output statuses ok)
                                                   (when (replace-region-when-unchanged buffer start end version
                                                                                        output "Encrypting")
                                                     (message "The selection is encrypted in place"))
                                                   (message "Not encrypted: ~a" (gpg-failure-words statuses said))))
                                             :input plain :passphrase passphrase))))))))

(defun nonblank-octet (rope start end &optional (stop (constantly nil)))
  "Where the first octet of ROPE from START below END is that is no space, tab
or line end, or NIL; T when STOP, a function asked now and then, says to stop."
  (loop for at from start below end
        for octet = (tuatara.text:rope-octet rope at)
        unless (member octet '(9 10 13 32)) return at
        when (and (zerop (mod at 4096)) (funcall stop)) return t))

(defun armour-line (rope line start end stop &key backward)
  "Where LINE, the opening or closing line of an armoured block, stands in ROPE
from START below END as gpg reads it, at the start of a line (or at START) and
followed on that line by blanks at most: the first such place, or the last with
BACKWARD; NIL when there is none, or STOP, the search's function asked whether to
stop, said to. The start of the line after it, or its end when it is the last, is
a second value. A line quoted within signed text (- -----BEGIN) is none. A
byte-order mark the text begins with is no part of its first line."
  (loop
    (multiple-value-bind (found after)
        (if backward
            (tuatara.syntax:search-backward rope line :start end :end start :case-fold nil :stop stop)
            (tuatara.syntax:search-forward rope line :start start :end end :case-fold nil :stop stop))
      (unless (and (integerp found) (integerp after)) (return nil))
      (when (or (= found start) (= 10 (tuatara.text:rope-octet rope (1- found)))
                (= found (byte-order-mark-length rope 0)))
        (let* ((size (tuatara.text:rope-octet-length rope))
               (line-end (or (loop for at from after below size
                                   for octet = (tuatara.text:rope-octet rope at)
                                   when (= octet 10) return (1+ at)
                                   unless (member octet '(9 13 32)) return nil
                                   finally (return size)))))
          (when line-end (return (values found line-end)))))
      (if backward (setf end found) (setf start after)))))

(defun armour-opening (kind)
  "The line an armoured block of KIND (MESSAGE, SIGNED MESSAGE) begins with."
  (format nil "-----BEGIN PGP ~a-----" kind))

(defun armour-closing (rope kind begin limit stop)
  "The first closing line of an armoured block of KIND (MESSAGE, SIGNED MESSAGE)
in ROPE after BEGIN, ending at or before LIMIT, as (START . END), the line end
with it; NIL when there is none, or STOP, the search's function asked whether to
stop, said to."
  (multiple-value-bind (closing after)
      (armour-line rope (if (string= kind "SIGNED MESSAGE")
                            "-----END PGP SIGNATURE-----"
                            (format nil "-----END PGP ~a-----" kind))
                   begin limit stop)
    (and closing (cons closing after))))

(defun armoured-block-at (rope kind begin closing stop)
  "The armoured block of KIND (MESSAGE, SIGNED MESSAGE) whose opening line is
at BEGIN in ROPE and whose closing line is CLOSING, the first after it
\(ARMOUR-CLOSING), as (START . END); NIL when CLOSING is NIL or another of KIND
begins before it, or STOP, the search's function asked whether to stop, said to."
  (and closing
       (not (armour-line rope (armour-opening kind) (1+ begin) (car closing) stop))
       (cons begin (cdr closing))))

(defun armoured-block-behind (rope kind point stop)
  "The last armoured block of KIND in ROPE that begins at or before POINT, as
\(START . END), END NIL when it has no closing line of its own; NIL when none does."
  (let ((begin (armour-line rope (armour-opening kind) 0
                            (min (tuatara.text:rope-octet-length rope) (1+ point)) stop :backward t)))
    (and begin
         (or (armoured-block-at rope kind begin
                                (armour-closing rope kind begin (tuatara.text:rope-octet-length rope) stop) stop)
             (cons begin nil)))))

(defun armoured-blocks (rope kind start end stop)
  "The armoured blocks of KIND (MESSAGE, SIGNED MESSAGE) in ROPE from START below
END, in order, each (START . END), END NIL for one with no closing line of its
own there; and as a second value where text stands that is in none of them: a
list of (PLACE FROM TO), PLACE :BEFORE the first, :BETWEEN two or :AFTER the
last. STOP, a function asked whether to stop, ends the search with what was
found. Complexity: O(END - START), however many are never closed."
  (let ((blocks '()) (outside '()) (at (max start (byte-order-mark-length rope 0)))
        (closing (cons -1 -1)))
    (loop
      (let* ((begin (and (< at end) (armour-line rope (armour-opening kind) at end stop)))
             (block (when begin
                      ;; one closing line is the first after every opening line before it
                      (when (and closing (< (car closing) begin))
                        (setf closing (armour-closing rope kind begin end stop)))
                      (armoured-block-at rope kind begin closing stop))))
        (when (nonblank-octet rope at (or begin end) stop)
          (push (list (cond ((null blocks) :before) (begin :between) (t :after)) at (or begin end)) outside))
        (when begin (push (or block (cons begin nil)) blocks))
        (when (or (null begin) (funcall stop))
          (return (values (nreverse blocks) (nreverse outside))))
        (setf at (if block
                     (min end (cdr block))
                     ;; one never closed holds what follows it, up to the next
                     (or (armour-line rope (armour-opening kind) (1+ begin) end stop) end)))))))

(defun armoured-block (rope kind region stop)
  "The armoured block of KIND (MESSAGE, SIGNED MESSAGE) to work on in ROPE of a
selection, REGION (START . END): the first in it, as two values, where it starts
and ends; NIL when there is none, or STOP, a function the search asks, said to
stop. A third value tells what else is selected, a list of :BLOCKS for others of
KIND and :TEXT for text beside them, those that hold. The opening and closing
lines stand alone, as gpg reads them (ARMOUR-LINE)."
  (multiple-value-bind (blocks outside) (armoured-blocks rope kind (car region) (cdr region) stop)
    (let* ((whole (remove nil blocks :key #'cdr)) (block (first whole)))
      (and block
           (values (car block) (cdr block)
                   (append (and (rest whole) '(:blocks))
                           (and (or outside (< (length whole) (length blocks))) '(:text))))))))

(defconstant +armour-look+ (* 1024 1024)
  "The most octets looked through for a line that only looks like the opening line
of an armoured block (ARMOUR-LIKENESS).")

(defun armour-likeness (rope kind start end)
  "Where a line of ROPE starts, from START, the start of a line, below END, that a
reader may take for the opening line of an armoured block of KIND and gpg does
not: blanks, invisible characters or a sign before it, dashes of another kind,
more on the line. The last such line; NIL when there is none in the last
+ARMOUR-LOOK+ octets."
  (let* ((from (max start (- end +armour-look+)))
         (octets (tuatara.text:rope-octets rope :start from :end end))
         (opening (armour-opening kind))
         (wanted (tuatara.text:string-octets (remove-if-not #'alpha-char-p opening)))
         (last nil))
    (loop for at = 0 then (1+ line-end)
          while (< at (length octets))
          for line-end = (or (position-if (lambda (octet) (member octet '(10 13))) octets :start at) (length octets))
          do (when (and (search wanted (map '(vector (unsigned-byte 8)) (lambda (octet) (logandc2 octet 32))
                                            (remove-if-not (lambda (octet) (or (<= 65 octet 90) (<= 97 octet 122)))
                                                           (subseq octets at line-end))))
                        ;; after a carriage return alone no line begins for gpg
                        (or (and (plusp at) (= 13 (aref octets (1- at))))
                            (not (eql (+ from at) (armour-line rope opening (+ from at) (+ from line-end)
                                                               (constantly nil))))))
               (setf last (+ from at))))
    last))

(defun armour-likeness-words (rope kind line-start)
  "What is said of the line of ROPE at LINE-START, which looks like the opening line
of an armoured block of KIND to a reader, not to gpg (ARMOUR-LIKENESS); NIL for
NIL."
  (and line-start
       (format nil "line ~d looks like the beginning of ~a, but gpg would not read it as one"
               (user-count-number (tuatara.text:rope-count-newlines rope 0 line-start) :line) (armour-words kind))))

(defun armour-words (kind)
  "What an armoured block of KIND (MESSAGE, SIGNED MESSAGE) is called in a message."
  (if (string= kind "MESSAGE") "an encrypted block" "a signed message"))

(defun text-around (rope start end stop)
  "Where text stands in ROPE outside START below END, blanks and a byte-order mark
aside: a list of :BEFORE and :AFTER, those that hold. STOP is a function the
search asks whether to stop."
  (append (and (nonblank-octet rope (byte-order-mark-length rope 0) start stop) '(:before))
          (and (nonblank-octet rope end (tuatara.text:rope-octet-length rope) stop) '(:after))))

(defun armoured-block-around (rope kind point stop)
  "The armoured block of KIND (MESSAGE, SIGNED MESSAGE) that POINT is in in ROPE, as
\(START . END), END NIL when it has no closing line of its own; and where other text
stands, a list of :BEFORE and :AFTER. When POINT is in none, NIL, NIL and why, in
words: a line there that only looks like the beginning of one is told of, and
never is another block given for it. STOP is a function the search asks whether
to stop."
  (let* ((size (tuatara.text:rope-octet-length rope))
         (last (armoured-block-behind rope kind point stop))
         (end (cdr last)))
    (if (and last (or (null end) (< point end) (= point end size)))
        (values last (text-around rope (car last) (or end size) stop))
        (let* ((next (armour-line rope (armour-opening kind) (or end 0) size stop))
               (line-end (or (tuatara.text:rope-find-line-end rope :start point) size))
               (like (armour-likeness rope kind (or end 0) line-end))
               (nearest (or (car last) next))
               (encrypted (string= kind "MESSAGE"))
               (other (armoured-block-behind rope (if encrypted "SIGNED MESSAGE" "MESSAGE") point stop)))
          (values nil nil
                  (cond ((funcall stop) "stopped")
                        (like (armour-likeness-words rope kind like))
                        ((and other (< point (or (cdr other) size)))
                         (if encrypted
                             "point is in a signed message, which gpg-verify-region checks"
                             "point is in a message of another kind; gpg-verify-file checks a file of it"))
                        (nearest (format nil "point is in no ~a; one begins on line ~d"
                                         (subseq (armour-words kind) (1+ (position #\Space (armour-words kind))))
                                         (user-count-number (tuatara.text:rope-count-newlines rope 0 nearest) :line)))
                        (t (format nil "no ~a (~a) here"
                                   (subseq (armour-words kind) (1+ (position #\Space (armour-words kind))))
                                   (armour-opening kind)))))))))

(defun armoured-block-then (buffer kind words then)
  "Look for the armoured block of KIND (MESSAGE) to work on in BUFFER, the first
of its selection (ARMOURED-BLOCK), else the one point is in and no other
\(ARMOURED-BLOCK-AROUND), in the background, \\[keyboard-quit] stopping the
search, WORDS naming it for the job; then call THEN on the editor's thread, BUFFER
current, with the buffer's version searched, where the block starts and ends in
it, what else is selected or stands around it, or around the selection, as those
two tell it, and, when there is no block to work on, the two places NIL, why,
in words."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (rope (tuatara.text:version-rope version))
         (point (tuatara.buffer:buffer-point buffer))
         (region (and (region-active-p buffer)
                      (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer) (cons start end)))))
    (start-viewer-search buffer words
                         (lambda (stop)
                           (if region
                               (multiple-value-bind (start end more) (armoured-block rope kind region stop)
                                 (values start end
                                         (append more (and start (text-around rope (car region) (cdr region) stop)))
                                         (and (null start)
                                              (format nil "no whole block (~a) is selected" (armour-opening kind)))))
                               (multiple-value-bind (block around why) (armoured-block-around rope kind point stop)
                                 (if (or (null block) (cdr block))
                                     (values (car block) (cdr block) around why)
                                     (values nil nil nil "the block point is in has no closing line of its own")))))
                         (lambda (&optional start end more why) (funcall then version start end more why)))))

(defun beside-troubles (more)
  "What must be known first of MORE, what was selected beside the block decrypted
or stands around it (ARMOURED-BLOCK-THEN): a list of a few words, or NIL."
  (cond ((member :text more) (list "text beside NOT encrypted"))
        ((intersection '(:before :after) more)
         (list (format nil "text ~{~(~a~)~^, ~} NOT part of it" (remove :blocks more))))))

(defun line-end-wanted-p (rope start end output)
  "True when OUTPUT, octets, put in place of ROPE's text from START below END would
leave what follows on a line with it, or, when it is empty, with what stands
before START."
  (flet ((octet (place)
           (and (< -1 place (tuatara.text:rope-octet-length rope)) (tuatara.text:rope-octet rope place))))
    (let ((next (octet end)) (last (if (plusp (length output)) (aref output (1- (length output))) (octet (1- start)))))
      (and next last (not (member next '(10 13))) (not (tuatara.text:line-end-octet-p last next))))))

(defun decrypted-place-words (more line output line-end)
  "What is said of where OUTPUT, the octets of the text decrypted, now stands: which
block it was, when MORE (ARMOURED-BLOCK-THEN) tells of others; its lines, the first
LINE (from 0), when MORE says that it is not alone in the buffer; that it is
empty; and, with LINE-END, that one was put in after it. NIL for nothing."
  (let* ((size (length output))
         (ends (loop for i below size
                     count (tuatara.text:line-end-octet-p (aref output i) (and (< (1+ i) size) (aref output (1+ i))))))
         ;; the line end that closes its last line begins no other
         (last (+ line (if (and (plusp size) (tuatara.text:line-end-octet-p (aref output (1- size)) nil))
                           (1- ends)
                           ends)))
         (words (remove nil (list (and (member :blocks more)
                                       "the first block selected alone, the others left as they are")
                                  (cond ((zerop size) "its text is empty")
                                        (more (format nil "now ~:[lines ~d to ~d~;line ~d~]" (= line last)
                                                      (user-count-number line :line) (user-count-number last :line))))
                                  (and line-end "a line end put in after it")))))
    (and words (format nil "~{~a~^, ~}" words))))

(define-command gpg-decrypt-region ()
  "Decrypt in place the armoured block (-----BEGIN PGP MESSAGE-----) in the text
selected, or without a selection the one point is in, looked for in the
background. Point in none decrypts nothing, and that is said. When the selection
holds more than the block decrypted, its first, or other text stands around it,
that is said first, and which lines the decrypted text now takes: the rest was
never part of it. When the decrypted text does not end its last line and more
follows, a line end is put in between, and that is said. The buffer's text is then kept from the
disk as an encrypted file's is (no auto-save, no clipboard but on request), and a
save asks before writing the decrypted text to the file unencrypted. In a client
closed before gpg is done, with nobody to take its buffers up, the block stays
encrypted."
  (let ((buffer (current-buffer)))
    (check-writable buffer)
    (armoured-block-then
     buffer "MESSAGE" "an encrypted block"
     (lambda (version start end more why)
       (if (null start)
           (message "Not decrypted: ~a" why)
           (let* ((rope (tuatara.text:version-rope version))
                  (line (tuatara.text:rope-count-newlines rope 0 start))
                  (cipher (tuatara.text:rope-octets rope :start start :end end)))
             (run-gpg-work "decrypting the block" (list "--decrypt" "--output" "-")
                           (lambda (output statuses ok said)
                             ;; wiped however the replacement ends, refused for a buffer made read only too
                             (unwind-protect
                                  (cond ((not (gpg-decrypted-p statuses ok))
                                         (message "Not decrypted: ~a" (gpg-failure-words statuses said)))
                                        ;; the text would stand decrypted with nobody to read it or to close it
                                        ((work-unseen-p)
                                         (message "Not decrypted: the client that asked has closed; the block in ~a ~
                                                   stays encrypted" (tuatara.buffer:buffer-name buffer)))
                                        (t
                                          ;; kept from the disk before the decrypted text goes in
                                          (let* ((line-end (line-end-wanted-p rope start end output))
                                                 (place (decrypted-place-words more line output line-end)))
                                            (when (replace-region-when-unchanged
                                                   buffer start end version output "Decrypting"
                                                   :before (lambda () (keep-from-disk buffer))
                                                   :line-end line-end)
                                              (message "~@[~a. ~]Decrypted in place~@[, ~a~]: not auto-saved, and a ~
                                                        save asks before writing it unencrypted~@[. ~a~]"
                                                       (decrypted-warning statuses ok (beside-troubles more)) place
                                                       (decrypted-words statuses said ok))))))
                               (fill output 0)))
                           :input cipher :expecting :encrypted
                           :passphrase (gpg-message-passphrase cipher "the block"))))))))

(define-command gpg-sign-region ()
  "Clear-sign the text selected in place (-----BEGIN PGP SIGNED MESSAGE-----), with
your key. gpg does not sign the blanks at the end of a line: when there are
some, looked for in the background, you are asked whether to take them away; the
text is then signed and put in without them, one change to undo. Text with a
line of more than 19,993 octets is refused, as gpg would cut the line."
  (let ((buffer (current-buffer)))
    (check-writable buffer)
    (multiple-value-bind (start end) (region-or-error buffer)
      (let ((version (tuatara.buffer:buffer-version buffer)))
        (flet ((text () (tuatara.text:rope-octets (tuatara.text:version-rope version) :start start :end end)))
          (gpg-in-background "looking at the selection"
                             (lambda (cancel)
                               (declare (ignore cancel))
                               (let ((octets (text)))
                                 (unwind-protect (line-end-blanks-p (tuatara.text:make-rope octets))
                                   (fill octets 0))))
                             (lambda (blanks)
                               (undone-said ("Not signed: the selection is as it was")
                                 (if (or (null blanks) (take-away-blanks-p "the selection"))
                                     (sign-region-text buffer start end version #'text blanks)
                                     (message "Not signed: \\[gpg-sign-file] makes a detached signature of the ~
                                               file, which covers the blanks"))))
                             :asker :agent))))))

(defun sign-region-text (buffer start end version text blanks)
  "Clear-sign what TEXT, a function, gives, BUFFER's text from START below END
at VERSION, and put it in its place, as \\[gpg-sign-region] does, without the
blanks at line ends when BLANKS."
  (run-gpg-work "signing the selection" (list "--clearsign" "--output" "-")
                (lambda (output statuses ok said)
                  (if (and ok (gpg-status-p statuses "SIG_CREATED"))
                      (when (replace-region-when-unchanged buffer start end version output "Signing")
                        (message "The selection is signed in place~:[~;, the blanks at line ends taken away~]" blanks))
                      (message "Not signed: ~a" (gpg-failure-words statuses said))))
                :input (lambda (path)
                         (declare (ignore path))
                         (let* ((octets (funcall text))
                                (plain (if blanks
                                           (unwind-protect (without-line-end-blanks octets) (fill octets 0))
                                           octets)))
                           (refuse-cut-lines (tuatara.text:make-rope plain))
                           plain))
                :passphrase (gpg-own-passphrase "signing the selection" :fresh t) :buffer buffer))

(define-record (signed-block-check (:constructor make-signed-block-check (from to words state troubles
                                                                                            &optional signers))
                                   (:copier nil))
  "What checking one clear-signed message came to."
  (from nil :documentation "The line SIGNED-BLOCK-CHECK's message begins on, from 0.")
  (to nil :documentation "The last line of SIGNED-BLOCK-CHECK's message, from 0.")
  (words nil :documentation "What was found of SIGNED-BLOCK-CHECK's message, in words.")
  (state nil :documentation "What that comes to (SIGNATURE-STATE).")
  (troubles nil :documentation "What must be known of it first (SIGNATURE-TROUBLES).")
  (signers nil :documentation "The fingerprints of the keys it is signed with (SIGNATURE-SIGNERS)."))

(defun check-signed-blocks (rope blocks cancel)
  "Check with gpg each of BLOCKS (ARMOURED-BLOCKS), clear-signed messages in
ROPE, one after another, until CANCEL, a cancel cell, is true: a list of
SIGNED-BLOCK-CHECKs. Runs gpg: for a thread of its own."
  (let ((line 0) (counted 0) (vouched (make-hash-table :test 'equal)))
    (flet ((line-at (place)
             ;; the lines counted on from the message before
             (incf line (tuatara.text:rope-count-newlines rope counted place))
             (setf counted place)
             line))
      (loop for (begin . after) in blocks
            until (car cancel)
            collect
            (let ((from (line-at begin)))
              (if (null after)
                  (make-signed-block-check from from "the message has no whole signature of its own" nil
                                           (list "NOT checked"))
                  (multiple-value-bind (output statuses ok said)
                      (gpg-run-expecting (list "--verify" "-") :expecting :signed :cancel cancel :asker :agent
                                                               :vouched vouched
                                                               :input (tuatara.text:rope-octets rope :start begin
                                                                                                     :end after))
                    (declare (ignore output))
                    (make-signed-block-check
                     ;; the line its last octet is on, whether a line end follows it or not
                     from (max from (line-at (1- after)))
                     (format nil "~a~@[~a~]" (signature-words statuses said ok) (unsigned-words statuses))
                     (signature-state statuses ok) (signature-troubles statuses ok)
                     (signature-signers statuses)))))))))

(defun check-signed-region (rope start end cancel)
  "Check every clear-signed message in ROPE from START below END, a selection, as
CHECK-SIGNED-BLOCKS does; as further values what must be known first of the text
selected beside them, a list of a few words each, and more to say of it, or NIL."
  (multiple-value-bind (blocks outside) (armoured-blocks rope "SIGNED MESSAGE" start end (lambda () (car cancel)))
    (let ((other (armour-line rope (armour-opening "MESSAGE") start end (lambda () (car cancel))))
          (like (loop for (nil from to) in outside thereis (armour-likeness rope "SIGNED MESSAGE" from to))))
      (values (check-signed-blocks rope blocks cancel)
              (append (and blocks outside
                           (list (format nil "text ~{~(~a~)~^, ~} NOT signed"
                                         (remove-duplicates (mapcar #'first outside) :from-end t))))
                      (and other (list "another kind of message NOT checked")))
              (format nil "~@[; ~a~]~:[~;; a message that begins -----BEGIN PGP MESSAGE----- is checked as a file, by ~
                           gpg-verify-file~]"
                      (armour-likeness-words rope "SIGNED MESSAGE" like) other)))))

(defun check-signed-block-around (rope point cancel)
  "Check the clear-signed message of ROPE that POINT is in, as CHECK-SIGNED-BLOCKS
does, a list of one; as further values NIL, and why nothing was checked, when
POINT is in none, or else NIL; and true when ROPE holds more than the message."
  (multiple-value-bind (block around why)
      (armoured-block-around rope "SIGNED MESSAGE" point (lambda () (car cancel)))
    (if block
        (values (check-signed-blocks rope (list block) cancel) nil nil (or (null (cdr block)) around))
        (values '() nil why))))

(defun signed-blocks-words (checked beside more)
  "What checking the signed messages of a selection found, in one message:
CHECKED, SIGNED-BLOCK-CHECKs, and BESIDE and MORE as CHECK-SIGNED-REGION gives
them. What is not good, not signed or not trusted comes first, then the words of
the one message there is, or how many came to what, with their lines."
  (flet ((state (check)
           (cons (format nil "line ~d" (user-count-number (signed-block-check-from check) :line))
                 (signed-block-check-state check))))
    (let ((check (first checked)))
      (concatenate 'string
                   (if (rest checked)
                       (troubles-first beside (verified-count-words (mapcar #'state checked)
                                                                    (format nil "~d signed messages" (length checked))
                                                                    (loop for check in checked
                                                                          when (eq (signed-block-check-state check)
                                                                                   :trusted)
                                                                            append (signed-block-check-signers check))))
                       (troubles-first (append (signed-block-check-troubles check) beside)
                                       (format nil "~:[~;Of the message: ~]~a"
                                               beside (signed-block-check-words check))))
                   more))))

(define-command gpg-verify-region ()
  "Check the signatures of the clear-signed messages (-----BEGIN PGP SIGNED
MESSAGE-----) in the text selected, every one: who signed each, when, and how far
that key is trusted, and whether there is anything in it that was not signed, as a
comment among its signature's lines. What is not good, not signed (as text
selected beside a message), not checked or signed by a key you do not trust is
said first. Of several, say how many came to what, and on which lines, and list
each in a window of its own. Without a selection, check the message point is in,
and say which lines that is when the buffer holds more; when point is in none,
nothing is checked, and that is said. In the background; \\[keyboard-quit] in the
same buffer stops it, and an answer that comes while another buffer is shown
begins with the name of its own. Text changed meanwhile gets no answer."
  (let* ((buffer (current-buffer)) (version (tuatara.buffer:buffer-version buffer))
         (rope (tuatara.text:version-rope version))
         (point (tuatara.buffer:buffer-point buffer))
         (region (and (region-active-p buffer)
                      (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer) (cons start end)))))
    (gpg-in-background
     (if region "verifying the selection" "verifying the message")
     (lambda (cancel)
       (if region
           (check-signed-region rope (car region) (cdr region) cancel)
           (check-signed-block-around rope point cancel)))
     (lambda (&optional checked beside more alone)
       (cond ((not (and (live-buffer-p buffer) (eq version (tuatara.buffer:buffer-version buffer))))
              (message "NOT checked: the text changed meanwhile (~a)" (tuatara.buffer:buffer-name buffer)))
             ((null checked)
              (message "NOT checked: ~a"
                       (if region
                           (format nil "no signed message (-----BEGIN PGP SIGNED MESSAGE-----) selected~a" more)
                           more)))
             (t
              ;; the window of several shown makes another buffer the current one
              (let ((there (and (not (eq buffer (current-buffer)))
                                (tuatara.display:shorten-told (tuatara.buffer:buffer-name buffer) 16))))
                (when (rest checked)
                  (show-help (escape-key-marks
                              (format nil "Signatures checked~%~%~@[~a~%~%~]~:{Line ~d: ~a~%~}"
                                      (and beside (troubles-first beside (string-left-trim "; " more)))
                                      (loop for check in checked
                                            collect (list (user-count-number (signed-block-check-from check) :line)
                                                          (tuatara.display:escape-controls
                                                           (troubles-first (signed-block-check-troubles check)
                                                                           (signed-block-check-words check)))))))))
                (message "~@[In ~a: ~]~a" there
                         (if alone
                             (let ((check (first checked)))
                               (troubles-first (signed-block-check-troubles check)
                                               (format nil "Lines ~d to ~d alone: ~a"
                                                       (user-count-number (signed-block-check-from check) :line)
                                                       (user-count-number (signed-block-check-to check) :line)
                                                       (signed-block-check-words check))))
                             (signed-blocks-words checked beside more)))))))
     :asker :agent :quiet t :left "the signatures not checked")))

;;; The keys

(define-major-mode gpg-keys-mode sectioned-list-mode
  "Your GnuPG keys and those you have of others, in two sections, one a line:
ID, validity, what it can do (e encrypt, s sign, c certify), expiry, name.
\\<gpg-keys-mode>\\[list-visit] shows the details of the key at the cursor, on
a heading folds or unfolds its section, \\[list-fold-heading] folds it.
\\[list-mark-entry] marks the key at the cursor and moves down,
\\[list-unmark-entry] unmarks it, \\[list-unmark-all] unmarks them all,
\\[list-toggle-marks] swaps marked and unmarked. \\[gpg-keys-import] imports
keys from a file, \\[gpg-keys-export] exports the keys marked (or the one at
the cursor) to a file, \\[gpg-keys-insert] puts them in the buffer you came
from, \\[list-delete-marked] deletes them, after asking. \\[revert-buffer]
lists them again."
  :lighter "Keys" :interactive nil)

(defvar *gpg-keys-keymap* (make-keymap :name "The list of GnuPG keys, before the modal keys")
  "Keys of the list of GnuPG keys (\\[gpg-keys-manager]), before the modal
keys.")

(defparameter *gpg-keys-columns* '((" M" :width 2) ("ID" :width 16) ("Validity" :width 9) ("Can" :width 4)
                                   ("Expires" :width 10) ("Name"))
  "The columns of the list of keys, as TABLE-HEADING-PIECES takes them: the
mark, the key's ID, how far it is trusted, what it can do (e encrypt, s sign,
c certify), when it expires, and its name.")

(defun gpg-keys-show (buffer &optional (point :keep))
  "Fill BUFFER, the list of keys, as gpg has them now, listed in the
background, point on line POINT or kept."
  (gpg-in-background "listing keys" (lambda (cancel) (gpg-keys :all t :cancel cancel))
                     (lambda (keys) (when (live-buffer-p buffer) (gpg-keys-draw buffer keys point)))
                     :asker :agent :buffer buffer :quiet t))

(defun gpg-keys-draw (buffer keys &optional (point :keep))
  "Make BUFFER, the list of keys, show KEYS (GPG-KEYS), yours in a section
before those of others, point on line POINT or kept."
  (render-table-list
   buffer *gpg-keys-columns*
   (group-sections keys (lambda (key) (if (getf key :secret) :yours :others)) :first :yours)
   (lambda (key mark section)
     (declare (ignore section))
     (list (list-mark-sign mark)
           (cons (getf key :id) (list-mark-face mark))
           (getf key :validity)
           (or (getf key :capabilities) "")
           (let ((e (getf key :expires))) (if e (format-time "%F" e) ""))
           (or (getf key :name) "")))
   :sections t :section-title (lambda (section) (if (eq section :yours) "Yours" "Others'"))
   :marked-by (lambda (key section) (declare (ignore section)) (getf key :id))
   :after (list (format nil "~%   ~[No keys~;1 key~:;~:*~d keys~], ~d yours~%" (length keys)
                        (count-if (lambda (key) (getf key :secret)) keys)))
   :point point
   :refill (lambda (b) (gpg-keys-show b :keep))
   :redraw (lambda (b) (gpg-keys-draw b keys :keep))))

(define-command gpg-keys-manager (:cursors :once)
  "List your GnuPG keys and those you have of others, in a section each: there
\\<gpg-keys-mode>\\[list-mark-entry] marks one, \\[list-visit] shows its
details, \\[gpg-keys-import] imports keys from a file, \\[gpg-keys-export]
exports, \\[gpg-keys-insert] inserts and \\[list-delete-marked] deletes those
marked."
  (let ((from (current-buffer))
        (buffer (buffer-in-mode "*GnuPG keys*" 'gpg-keys-mode)))
    (unless (eq from buffer) (setf (tuatara.buffer:buffer-local buffer 'gpg-keys-from) from))
    (setf (buffer-owned-keymap buffer 'gpg-keys) *gpg-keys-keymap*)
    (gpg-keys-show buffer 3)
    (show-buffer buffer)))

(defun gpg-keys-chosen ()
  "The keys the list's command works on: those marked, else the one at the cursor."
  (list-entries-of (current-buffer) (list-acted-on (current-buffer))))

(defun key-details-text (octets)
  "gpg's details of a key, OCTETS, as text to show, the control characters in
each line written as the editor shows them (ESCAPE-CONTROLS)."
  (format nil "~{~a~%~}" (mapcar #'escape-controls
                                 (uiop:split-string (string-right-trim '(#\Newline)
                                                                       (tuatara.text:lenient-string octets))
                                                    :separator '(#\Newline)))))

(defmethod visit-entry ((mode gpg-keys-mode) list key other)
  "Show the details of KEY (GPG-SHOW-KEY-DETAILS)."
  (declare (ignore list other))
  (gpg-show-key-details key))

(defun gpg-show-key-details (key)
  "Show the details of KEY, one of GPG-KEYS, as help: its fingerprint, its
names, its subkeys and what they can do, when they expire; gpg asked in the
background."
  (run-gpg-work (format nil "showing the details of ~a" (getf key :id))
                (list "--list-keys" "--with-subkey-fingerprints" "--fingerprint" (gpg-key-name key))
                (lambda (output statuses ok said)
                  (declare (ignore ok))
                  (if (plusp (length output))
                      (show-help (format-with-keys nil "Key ~a~%~%~a" (getf key :id) (key-details-text output)))
                      (message "No details of ~a: ~a" (getf key :id) (gpg-failure-words statuses said))))
                :asker :agent :quiet t))

(defparameter *import-left-words* "the keys gpg had taken in by then stay in your keyring"
  "What is said an import of keys leaves when it is stopped.")

(define-command gpg-keys-import (:cursors :once)
  "Import the keys in a file asked for (armoured or not) into your keyring; say what was imported."
  (let ((path (read-native-path "Import keys from: " :kind :file)))
    (when path
      (run-gpg-work (format nil "importing keys from ~a" (tuatara.io:native-file-name path)) (list "--import")
                    #'after-key-import :input-path path :left *import-left-words*))))

(define-command gpg-keys-import-region ()
  "Import the keys in the text selected (an armoured -----BEGIN PGP PUBLIC KEY BLOCK-----) into your keyring."
  (let ((buffer (current-buffer)))
    (multiple-value-bind (start end) (region-or-error buffer)
      (run-gpg-work "importing keys from the selection" (list "--import")
                    #'after-key-import :left *import-left-words*
                    :input (tuatara.text:rope-octets (tuatara.buffer:buffer-text buffer) :start start :end end)))))

(defun after-key-import (output statuses ok said)
  "Say what an import of keys did (IMPORT-WORDS), from what gpg gave, OUTPUT,
STATUSES, OK and SAID, and list the keys again where they are shown."
  (declare (ignore output ok))
  (message "~a" (import-words statuses said))
  (refill-open-list "*GnuPG keys*" 'gpg-keys-mode))

(defun import-words (statuses said)
  "What an import did, as words, from gpg's STATUSES: the keys new,
unchanged, changed (held already, more came with them) and not imported."
  (let ((result (gpg-status-p statuses "IMPORT_RES")))
    (if result
        (let ((n (mapcar (lambda (w) (or (whole-number w) 0)) (rest (uiop:split-string result :separator '(#\Space))))))
          (flet ((field (k) (or (nth k n) 0)))
            ;; IMPORT_RES count no-user-id imported imported-rsa unchanged uids subkeys signatures revocations
            ;; secrets-read secrets-imported secrets-unchanged skipped-new not-imported skipped-v3; a key held
            ;; already that came with more is neither new, unchanged nor left out
            (let* ((left-out (+ (field 1) (field 12) (field 13) (field 14)))
                   (changed (max 0 (- (field 0) (field 2) (field 4) left-out)))
                   (added (loop for (k word) in '((5 "name") (6 "subkey") (7 "signature") (8 "revocation"))
                                for count = (field k)
                                when (plusp count) collect (format nil "~d ~a~:[s~;~]" count word (= count 1)))))
              (format nil "Keys imported: ~d new, ~d unchanged~@[, ~a~]~@[, ~d not imported~]~@[, ~d secret~]"
                      (field 2) (field 4)
                      (and (plusp changed) (format nil "~d changed~@[ (~{~a~^, ~} added)~]" changed added))
                      (and (plusp left-out) left-out)
                      (and (plusp (field 10)) (field 10))))))
        (format nil "Nothing imported: ~a" (gpg-failure-words statuses said)))))

(defun gpg-key-name (key)
  "What gpg is given to name KEY, one of GPG-KEYS: its fingerprint, or its ID
when gpg listed no fingerprint for it."
  (or (getf key :fingerprint) (getf key :id)))

(defun with-exported-keys (keys then)
  "Call THEN with the public KEYS armoured, as octets, gpg run in the background."
  (run-gpg-work (format nil "exporting ~d key~:p" (length keys))
                (append (list "--armor" "--export") (mapcar #'gpg-key-name keys))
                (lambda (output statuses ok said)
                  (if (and ok (plusp (length output)))
                      (funcall then output)
                      (message "No keys exported: ~a" (gpg-failure-words statuses said))))
                :asker :agent))

(define-command gpg-keys-export (:cursors :once)
  "Export the public part of the keys marked (or the one at the cursor), armoured, to a file asked for."
  (let ((keys (gpg-keys-chosen)))
    (if (null keys)
        (refuse "No key on this line")
        (let ((path (read-native-path "Export the keys to: " :kind :any :writing t)))
          (when (and path (gpg-target-free-p path))
            (with-exported-keys keys
              (lambda (octets)
                (write-gpg-output path octets)
                (message "~d key~:p exported to ~a" (length keys) (abbreviated-path path)))))))))

(define-command gpg-keys-insert ()
  "Put the public part of the keys marked (or the one at the cursor), armoured,
at point in the buffer the list was opened from."
  (let ((keys (gpg-keys-chosen))
        (target (tuatara.buffer:buffer-local (current-buffer) 'gpg-keys-from)))
    (cond ((null keys) (refuse "No key on this line"))
          ((not (live-buffer-p target)) (refuse "The buffer the list was opened from is gone"))
          (t (check-writable target)
             (with-exported-keys keys (lambda (octets) (insert-exported-keys target keys octets)))))))

(defun insert-exported-keys (target keys octets)
  "Put OCTETS, KEYS exported, at point in TARGET, a buffer, and show it; said
instead when TARGET is gone or was made read-only meanwhile."
  (cond ((not (live-buffer-p target))
         (message "The buffer the list was opened from is gone"))
        ;; made read-only meanwhile, or opened safely
        ((handler-case (progn (check-writable target) nil)
           (tuatara.runtime:refusal (refusal) (message "~a" refusal) t)))
        (t (tuatara.buffer:buffer-insert target (tuatara.buffer:buffer-point target) octets)
           (show-buffer target)
           (message "~d key~:p inserted" (length keys)))))

(defmethod list-entry-noun ((mode gpg-keys-mode))
  "A key."
  "key")

(defmethod delete-entries ((mode gpg-keys-mode) list ids mark)
  "Delete the keys whose IDs are IDS from your keyring, after asking; a key of
yours with its secret part, asked twice."
  (declare (ignore mark))
  (let ((keys (list-entries-of list ids)))
    (cond ((null keys) (refuse "No key on this line"))
          ((not (yes-or-no-p* (format nil "Delete ~d key~:p from your keyring?" (length keys))
                              ;; whoever made a key chose its name
                              :details (mapcar (lambda (k) (or (getf k :name) (getf k :id))) keys)))
           (message "Nothing deleted"))
          ((and (some (lambda (k) (getf k :secret)) keys)
                (not (yes-or-no-p* "Delete your own keys too?"
                                   :details (format nil "Some are your own keys: their secret parts go too, and ~
                                                         what was encrypted to them cannot be read again."))))
           (message "Nothing deleted"))
          (t (gpg-in-background (format nil "deleting ~d key~:p" (length keys))
                                (lambda (cancel) (delete-gpg-keys keys cancel))
                                (lambda (deleted failure)
                                  (when (live-buffer-p list) (gpg-keys-show list))
                                  (if failure
                                      (message "~d of ~d keys deleted: ~a" deleted (length keys) failure)
                                      (message "~d key~:p deleted" deleted)))
                                ;; stopped, it says how many are gone
                                :finished-p (constantly t) :asker :agent :buffer list)))))

(defun delete-gpg-keys (keys cancel)
  "Delete KEYS, of GPG-KEYS, from your keyring one after another, a key of
yours with its secret part, until gpg fails or CANCEL, a cons, has a true car.
Two values: how many were deleted, and NIL or why the first not deleted was
not, in words."
  (let ((deleted 0))
    (dolist (key keys (values deleted nil))
      (when (car cancel) (return (values deleted "stopped")))
      ;; gpg deletes in batch only by fingerprint
      (unless (getf key :fingerprint)
        (return (values deleted (format nil "~a: gpg listed no fingerprint for it"
                                        (or (getf key :name) (getf key :id))))))
      (multiple-value-bind (output statuses ok said)
          (gpg-run (list "--batch" (if (getf key :secret) "--delete-secret-and-public-key" "--delete-keys")
                         (getf key :fingerprint))
                   :asker :agent :cancel cancel)
        (declare (ignore output))
        (unless ok
          (return (values deleted (format nil "~a: ~a" (or (getf key :name) (getf key :id))
                                          (gpg-failure-words statuses said)))))
        (incf deleted)))))

(defun install-gpg-commands ()
  "Bind the keys of the list of GnuPG keys; its keys have no mark for deletion,
and so \\`d' and \\`x' do nothing there.
Have \\[keyboard-quit] stop what gpg only looks at (STOP-GPG-LOOKS)."
  (pushnew 'stop-gpg-looks *keyboard-quit-functions*)
  (entry-list-keys 'gpg-keys-mode "the list of GnuPG keys (\\[gpg-keys-manager])")
  (define-keys (mode-keymap 'gpg-keys-mode) '(("d" :undefined) ("x" :undefined)))
  ;; they take the keys of the list's lines, which no other list has
  (commands-for-mode 'gpg-keys-mode "the list of GnuPG keys (\\[gpg-keys-manager])" 'gpg-keys-export 'gpg-keys-insert)
  (define-keys *gpg-keys-keymap* '(("i" gpg-keys-import) ("e" gpg-keys-export)
                                   ("I" gpg-keys-insert) ("D" list-delete-marked)
                                   ("C-c i" gpg-keys-import) ("C-c e" gpg-keys-export)
                                   ("C-c I" gpg-keys-insert))))
