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

(define-record (gpg-job (:include tuatara.runtime:job) (:constructor make-gpg-job (buffer words then quiet after))
                        (:copier nil))
  "gpg at work on WORDS (decrypting report.pdf.gpg), a job; THEN, called on the
editor's thread with the RESULTS of its work, a list of values (what gpg gave:
its output, status lines, whether it ended well and what it said; or the keys
listed). QUIET, true for work that only shows something (the keys listed),
stopped without asking when its buffer is killed. AFTER, when given, is
called once the job is taken in, however it ended."
  (words nil :documentation "The words describing the work of GPG-JOB, as in \"decrypting report.pdf.gpg\".")
  (then nil :documentation "The function called on the editor's thread with the results of GPG-JOB.")
  (after nil
         :documentation "NIL, or a function called on the editor's thread once GPG-JOB is taken in, with true
when its work was done, NIL when it was stopped or failed.")
  (quiet nil
         :documentation "True when GPG-JOB only shows something, so it is stopped without asking when its buffer is
killed.")
  (results nil
           :documentation "The list of values gpg gave for GPG-JOB: its output, status lines, whether it ended well
and what it said, or the keys listed."))

(tuatara.runtime:define-job-words gpg-job
  :doing (gpg-job-words job)
  :description (format nil "gpg: ~a" (gpg-job-words job))
  :verb (gpg-job-words job)
  :left-words "nothing done")

(defmethod tuatara.runtime:job-at-exit ((job gpg-job))
  "Stop work that only shows something without asking; ask before stopping any other."
  (if (gpg-job-quiet job) :quiet :stop))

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
               (message "gpg: ~a: ~a" (gpg-job-words job) (tuatara.runtime:job-ending-words job))))
      (when (gpg-job-after job) (funcall (gpg-job-after job) done)))))

(defun gpg-in-background (words work then &key (asker (gpg-asker)) (buffer (current-buffer)) quiet after)
  "Call WORK, a function of a cancel cell running gpg, on WORDS's behalf (words
for the job, as decrypting FILE), and THEN on the editor's thread with the values
it returns, in the background, a job of BUFFER's (QUIET and AFTER as GPG-JOB
has them), or at once with the terminal lent to gpg-agent's pinentry when
ASKER is :TERMINAL (GPG-ASKER), AFTER then called with NIL when the terminal
could not be lent or the work failed."
  (if (eq asker :terminal)
      (let ((done nil))
        (unwind-protect
             (let ((results (multiple-value-list (with-gpg-terminal words (lambda () (funcall work nil))))))
               (setf done t)
               (apply then results))
          (when after (funcall after done))))
      (tuatara.runtime:start-job-thread
       (make-gpg-job buffer words then quiet after)
       (lambda (job)
         (setf (gpg-job-results job) (multiple-value-list (funcall work (tuatara.runtime:job-cancel job)))))
       :name "tuatara gpg")))

(define-condition gpg-output-not-kept (error) ()
  (:documentation "Signalled to leave the file gpg was writing to as it was
\(GPG-RUN-TO-FILE), what gpg gave being no file to keep."))

(defun gpg-run-to-file (target keep private arguments &rest keys)
  "Run gpg as GPG-RUN does with ARGUMENTS and KEYS, what it writes going a
block at a time into a new file beside TARGET, never whole in memory; that
file is renamed over TARGET (TUATARA.IO:REPLACE-FILE, for you alone with
PRIVATE) when KEEP, a function of gpg's status lines, whether it ended well
and the octets it wrote, says to keep it, else taken away, TARGET left as
it was. GPG-RUN's four values, the first how many octets gpg wrote."
  (let ((results '()))
    (handler-case
        (tuatara.io:replace-file target
                                 (lambda (fd)
                                   (setf results (multiple-value-list (apply #'gpg-run arguments :output-fd fd keys)))
                                   (destructuring-bind (count statuses ok &rest more) results
                                     (declare (ignore more))
                                     (unless (funcall keep statuses ok count)
                                       (error 'gpg-output-not-kept))))
                                 :private private)
      (gpg-output-not-kept () nil))
    (values-list results)))

(defun run-gpg-work (words arguments then &key input-path input passphrase second-path (asker (gpg-asker))
                                               (buffer (current-buffer)) quiet after output-to read-whole)
  "Run gpg with ARGUMENTS on WORDS's behalf (words for the job, decrypting
FILE), its input the file at INPUT-PATH or the octets INPUT, a detached
signature at SECOND-PATH given as its second input; THEN called with what it
gave (its output, status lines, whether it ended well and what it said). With
OUTPUT-TO, a list of a path, a function and PRIVATE as GPG-RUN-TO-FILE takes its
first three arguments, what gpg writes goes into that file, and the output given
THEN is how many octets it wrote. READ-WHOLE is called as GPG-RUN calls it, on
the thread of the work, before THEN. In the background, or at once with the
terminal lent to gpg-agent's pinentry when ASKER (GPG-ASKER) says it asks there
\(GPG-IN-BACKGROUND, BUFFER, QUIET and AFTER as it takes them). INPUT, a copy
made for gpg, and PASSPHRASE, for the minibuffer's loopback, are wiped once gpg
has them, and in any case once the job is taken in, as when no thread could be
had for it."
  (flet ((wipe ()
           (when input (fill input 0))
           (wipe-string passphrase)))
    (gpg-in-background words
                       (lambda (cancel)
                         ;; the files read by gpg's pipes a block at a time, never whole in memory
                         (unwind-protect
                              (if output-to
                                  (apply #'gpg-run-to-file
                                         (append output-to (list arguments :input-path input-path
                                                                           :passphrase passphrase :cancel cancel
                                                                           :second-path second-path :asker asker
                                                                           :read-whole read-whole)))
                                  (gpg-run arguments :input input :input-path (and (null input) input-path)
                                                     :passphrase passphrase :cancel cancel
                                                     :second-path second-path :asker asker
                                                     :read-whole read-whole))
                           (wipe)))
                       then :asker asker :buffer buffer :quiet quiet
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
             (from (left)
               (if (null left)
                   (end)
                   (let ((started nil))
                     (unwind-protect
                          (let ((*current-buffer* (if (live-buffer-p buffer) buffer (current-buffer))))
                            (funcall start (first left)
                                     (lambda (done) (if done (from (rest left)) (end))))
                            (setf started t))
                       (unless (or started said)
                         (setf said t)
                         (message "Not done: ~{~a~^, ~}" (mapcar #'tuatara.io:native-file-name left))
                         (end)))))))
      (from paths))))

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

(defun gpg-own-passphrase (what)
  "With the minibuffer asking for passphrases (GPG-MINIBUFFER-P), the passphrase
of your key for WHAT, asked for: NIL for RET alone (gpg-agent has it). NIL
when gpg-agent's pinentry asks."
  (when (gpg-minibuffer-p)
    (let ((typed (gpg-read-passphrase (format nil "Passphrase of your key for ~a (RET: gpg-agent has it): " what))))
      (if (zerop (length typed)) nil typed))))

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
                    :details (format nil "~a exists." (abbreviated-path path)))))

(defun confirm-decrypting-to-disk (what &optional details)
  "True when, asked, you say to decrypt WHAT (words naming a file, or files) to
disk, where its text can then be read; DETAILS, when given, are shown before
what the answer does."
  (yes-or-no-p* (format nil "Decrypt ~a to disk?" what)
                :details (format nil "~@[~a~%~%~]Its text is then on disk, where it can be read." details)))

(defun gpg-stripped-name (path endings)
  "PATH without the first of ENDINGS it ends in (.gpg), or NIL."
  (let ((ending (find-if (lambda (e) (uiop:string-suffix-p (string-downcase path) e)) endings)))
    (and ending (subseq path 0 (- (length path) (length ending))))))

(defun decrypted-name (path)
  "The name a decrypted copy of the file at PATH is given: PATH without its
.gpg, .pgp or .asc, else PATH with .decrypted after it."
  (or (gpg-stripped-name path '(".gpg" ".pgp" ".asc")) (concatenate 'string path ".decrypted")))

;;; Files

(defun gpg-file-to (path target verb arguments said &key status private passphrase then after)
  "Run gpg with ARGUMENTS to VERB (encrypt, decrypt, sign) the file at PATH,
PASSPHRASE, for the minibuffer's loopback, wiped once gpg has it (RUN-GPG-WORK,
AFTER as it takes it). What gpg gives goes a block at a time into a new file
beside TARGET, never whole in memory; when gpg ends well, and has said
STATUS when given (else given back anything), that file takes TARGET's
place, for you alone when PRIVATE, and is shown in the lists of its
directory, marked as come from outside when PATH was; say SAID (words) and
call THEN, when given, with the stamp of the file at PATH when gpg was given
all of it, unchanged meanwhile, else with NIL. Else TARGET is left as it was,
and the file is said not to be VERBed, and why."
  (let ((name (tuatara.io:native-file-name path)) (read nil))
    (flet ((keep-p (statuses ok count) (and ok (if status (gpg-status-p statuses status) (plusp count)))))
      (run-gpg-work (format nil "~aing ~a" verb name) arguments
                    (lambda (count statuses ok words)
                      (if (keep-p statuses ok count)
                          (progn (keeping-untrusted (path target))
                                 (paths-changed (list target))
                                 (message "~a" said)
                                 (when then (funcall then read)))
                          (message "~a was not ~aed: ~a" name verb (gpg-failure-words statuses words))))
                    :input-path path :passphrase passphrase :after after
                    :read-whole (lambda (stamp) (setf read stamp))
                    :output-to (list target #'keep-p private)))))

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
only after it, asked again, opens what was made."
  (multiple-value-bind (paths what details) (gpg-files-argument "Encrypt file: " "encrypt")
    (choose-encryption
     what '()
     (lambda (encryption)
       (let ((paths (gpg-free-targets paths (lambda (path) (concatenate 'string path ".gpg")))))
         (when paths
           (multiple-value-bind (passphrase wipe check)
               (gpg-encryption-answers what encryption
                                       (lambda ()
                                         (wipe-original-question "the originals once encrypted" encryption
                                                                 (wipe-caveat paths))))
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
     :details details)))

(defun decrypt-file-to (path target &key then after)
  "Decrypt the file at PATH into the file TARGET, for you alone; THEN called
once it is written, as GPG-FILE-TO calls it, AFTER as RUN-GPG-WORK takes it."
  (gpg-file-to path target "decrypt" (list "--decrypt" "--output" "-")
               (format nil "Decrypted as ~a, for you alone" (abbreviated-path target))
               :status "DECRYPTION_OKAY" :private t :then then :after after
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
          (let ((paths (gpg-free-targets paths #'target)))
            (when (and paths (confirm-decrypting-to-disk what details))
              (gpg-files-in-turn paths (lambda (path after) (decrypt-file-to path (target path) :after after))))))))))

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

(defun sign-file-as (path kind passphrase &key after)
  "Sign the file at PATH as KIND (an entry of *SIGNATURE-KINDS*) says, into
its SIGNATURE-NAME, written over when it exists; PASSPHRASE, for the
minibuffer's loopback, wiped once gpg has it; AFTER as RUN-GPG-WORK takes it."
  (let ((target (signature-name path kind)))
    (gpg-file-to path target "sign" (list (third kind) "--output" "-")
                 (format nil "Signed: ~a" (abbreviated-path target))
                 :status "SIG_CREATED" :passphrase passphrase :after after)))

(define-command gpg-sign-file (:cursors :once)
  "Sign the file shown (in a list of a directory, the files marked, or the one
on the line; with \\[universal-argument], or where there is none, one asked for)
with your key: a detached signature (FILE.sig, the file left as it is),
clear-signed text (FILE.asc) or a signed file (FILE.gpg), asked which, once."
  (multiple-value-bind (paths what details) (gpg-files-argument "Sign file: " "sign")
    (let* ((kind (read-signature-kind details))
           (paths (gpg-free-targets paths (lambda (path) (signature-name path kind))))
           (passphrase (and paths (gpg-own-passphrase (format nil "signing ~a" what)))))
      (gpg-files-in-turn paths
                         (lambda (path after)
                           (sign-file-as path kind (and passphrase (copy-seq passphrase)) :after after))
                         (lambda () (wipe-string passphrase))))))

(defun signature-words (statuses said ok)
  "What gpg's STATUSES of a verification say, in words, of every signature in
turn: who signed, when and how far the key is trusted, or why the signature
does not hold. OK, true when gpg ended well, and SAID, what it said besides,
tell of a failure the signatures do not account for. It begins \"Good
signature\" only for a single good signature on which gpg ended well."
  (flet ((words (signature)
           (destructuring-bind (&key status key-id name made trust &allow-other-keys) signature
             (let ((name (or name key-id)))
               (ecase status
                 (:good (format nil "good signature by ~a (key ~a)~@[, made ~a~], by ~a" name key-id
                                (and made (time-words made))
                                (case trust
                                  (:ultimate "a key you trust ultimately (yours)")
                                  (:fully "a key trusted fully")
                                  (:marginal "a key trusted marginally")
                                  (:never "a key you never trust")
                                  (t "a key whose owner nothing confirms (not certified)"))))
                 (:bad (format nil "BAD signature by ~a: the file was changed after it was signed, or the ~
                                    signature is not for it" name))
                 (:expired (format nil "signature by ~a, which has expired" name))
                 (:expired-key (format nil "signature by ~a, whose key has expired" name))
                 (:revoked (format nil "signature by ~a, whose key is revoked" name))
                 (:missing (format nil "signed by key ~a, which you do not have: import it (M-x gpg-keys-import) ~
                                        to check the signature" key-id))
                 (:error (format nil "a signature~@[ by key ~a~] that gpg could not check" key-id)))))))
    (let* ((signatures (gpg-signatures statuses))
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
file, else the signature within the file; say who signed it, when, and how far
that key is trusted. Of several, say how many have a good signature and which
have not, and list what was found of each in a window of its own, unless all
are good by keys trusted fully. Neither file's access time changes."
  (let ((paths (gpg-files-argument "Verify file: " "verify")) (found '()))
    (if (rest paths)
        (gpg-files-in-turn paths
                           (lambda (path after)
                             (verify-file-at path :after after
                                                  :then (lambda (words state) (push (list path words state) found))))
                           (lambda () (say-verified paths (reverse found))))
        (gpg-files-in-turn paths (lambda (path after) (verify-file-at path :after after))))))

(defun signature-state (statuses ok)
  "What gpg's STATUSES of a verification come to, OK true when gpg ended well:
:TRUSTED for good signatures alone, each by a key trusted fully or yours; :GOOD
for good ones alone; else NIL."
  (let ((signatures (gpg-signatures statuses)))
    (cond ((not (and ok signatures (every (lambda (signature) (eq (getf signature :status) :good)) signatures))) nil)
          ((every (lambda (signature) (member (getf signature :trust) '(:ultimate :fully))) signatures) :trusted)
          (t :good))))

(defun say-verified (paths found)
  "Say what checking the signatures of the files at PATHS found: FOUND holds
\(PATH WORDS STATE) for each one checked, STATE as SIGNATURE-STATE gives it. One
message says how many are good and names those that are not; the words of each
are listed in a help buffer unless all are :TRUSTED."
  (flet ((name (path) (tuatara.io:native-file-name path)))
    (let ((bad (loop for (path nil state) in found unless state collect (name path)))
          (unchecked (loop for path in paths
                           unless (find path found :key #'first :test #'string=)
                             collect (name path))))
      (unless (or (null found)
                  (and (null unchecked) (every (lambda (entry) (eq (third entry) :trusted)) found)))
        (show-help (escape-key-marks (format nil "Signatures checked~%~%~:{~a~%~}~@[Not checked: ~{~a~^, ~}~%~]"
                                             (mapcar (lambda (entry) (list (second entry))) found) unchecked))))
      (message "~d of ~d files ~:[have~;has~] a good signature~@[; not good: ~{~a~^, ~}~]~@[; not checked: ~{~a~^, ~}~]"
               (- (length found) (length bad)) (length paths) (= 1 (- (length found) (length bad))) bad unchecked))))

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
armoured (-----BEGIN PGP SIGNATURE-----), or a signature packet."
  (let ((head (signature-file-head path)))
    (or (search "-----BEGIN PGP SIGNATURE-----" (tuatara.text:lenient-string head))
        (eql 2 (tuatara.io:openpgp-packet-header head 0)))))

(defun verify-file-at (path &key after then)
  "Check the signature of the file at PATH, as \\[gpg-verify-file] does, and say
what was found, or with THEN, call it instead with the words and what they come
to (SIGNATURE-STATE). AFTER is as RUN-GPG-WORK takes it. A
detached signature (.sig, .asc) is checked against the file it is beside,
and a file with one beside it against that. Else the signature the file
holds itself is checked, as for clear-signed text, a signed file, or a .asc
beside a file that is no detached signature."
  (multiple-value-bind (signature data beside) (signature-to-verify path)
    (run-gpg-work (format nil "verifying ~a" (tuatara.io:native-file-name path))
                  (if data (list "--verify" "--" :second-input "-") (list "--verify" "--" "-"))
                  (lambda (output statuses ok said)
                    (declare (ignore output))
                    (let ((words (format nil "~a~@[ (by ~a)~]: ~a" (tuatara.io:native-file-name path)
                                         (and beside (tuatara.io:native-file-name beside))
                                         (signature-words statuses said ok))))
                      (if then (funcall then words (signature-state statuses ok)) (message "~a" words))))
                  :input-path (or data signature) :second-path (and data signature) :after after)))

(defun signature-to-verify (path)
  "What checking the signature of the file at PATH reads (VERIFY-FILE-AT),
as three values: the file holding the signature; the file it signs when that
is a detached signature (.sig, .asc, or one beside PATH), else NIL; and the
signature found beside PATH, else NIL."
  (let* ((stripped (gpg-stripped-name path '(".sig" ".asc")))
         (beside (and (null stripped) (not (clear-signed-file-p path))
                      (find-if (lambda (name) (and (tuatara.io:path-stamp name) (detached-signature-file-p name)))
                               (list (concatenate 'string path ".sig") (concatenate 'string path ".asc")))))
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

(defun replace-region-when-unchanged (buffer start end version text words &key before)
  "Replace BUFFER's text from START below END with TEXT (octets) as one edit, when
the buffer is still at VERSION, the selection ending with the text it held,
BEFORE, a function of no arguments, called first when given; else say that
WORDS was not put in, the text having changed. A buffer made read-only
meanwhile is refused before BEFORE is called. True when it was put in."
  (if (and (live-buffer-p buffer) (eq (tuatara.buffer:buffer-version buffer) version))
      (progn (check-writable buffer)
             (when before (funcall before))
             (tuatara.buffer:buffer-replace buffer start end text)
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

(defun armoured-block-at (rope kind begin limit stop)
  "The armoured block of KIND (MESSAGE, SIGNED MESSAGE) whose opening line is
at BEGIN in ROPE, as (START . END), the line end after it with it, its closing
line ending at or before LIMIT; NIL when there is none, or STOP, the search's
function asked whether to stop, said to."
  (multiple-value-bind (found after)
      (tuatara.syntax:search-forward rope (format nil "-----END PGP ~a-----"
                                                  (if (string= kind "SIGNED MESSAGE") "SIGNATURE" kind))
                                     :start begin :end limit :case-fold nil :stop stop)
    (when (and found (integerp after))
      (cons begin (if (and (< after (tuatara.text:rope-octet-length rope))
                           (= 10 (tuatara.text:rope-octet rope after)))
                      (1+ after)
                      after)))))

(defun armoured-block (rope kind point &key region stop)
  "The armoured block of KIND (MESSAGE, SIGNED MESSAGE) to work on in ROPE, as
two values, where it starts and ends; NIL when there is none, or STOP, a
function the search asks, said to stop. With REGION, a selection (START .
END), the first in it; else the one POINT is in, or else the one nearest to
POINT, before or after it. Looked for from POINT outward, only the block
found taken."
  (let* ((size (tuatara.text:rope-octet-length rope))
         (opening (format nil "-----BEGIN PGP ~a-----" kind)))
    (flet ((opening-after (from end) (tuatara.syntax:search-forward rope opening :start from :end end :case-fold nil
                                                                               :stop stop)))
      (let ((found
              (if region
                  (destructuring-bind (start . end) region
                    (let ((begin (opening-after start end)))
                      (and (integerp begin) (armoured-block-at rope kind begin end stop))))
                  (let* ((before (tuatara.syntax:search-backward rope opening :start (min size (1+ point))
                                                                              :case-fold nil :stop stop))
                         (behind (and (integerp before) (armoured-block-at rope kind before size stop)))
                         (after (and (not (and behind (<= point (cdr behind))))
                                     (opening-after (if behind (cdr behind) point) size)))
                         (ahead (and (integerp after) (armoured-block-at rope kind after size stop))))
                    (cond ((and behind (<= point (cdr behind))) behind)
                          ((and behind ahead) (if (<= (- point (cdr behind)) (- (car ahead) point)) behind ahead))
                          (t (or behind ahead)))))))
        (and found (values (car found) (cdr found)))))))

(defun armoured-block-then (buffer kind words then)
  "Look for the armoured block of KIND (MESSAGE, SIGNED MESSAGE) to work on in
BUFFER (ARMOURED-BLOCK, from its point or in its selection) in the
background, \\[keyboard-quit] stopping the search, WORDS naming it for the
job; then call THEN on the editor's thread, BUFFER current, with the
buffer's version searched and where the block starts and ends in it, or the
version alone when there is none."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (rope (tuatara.text:version-rope version))
         (point (tuatara.buffer:buffer-point buffer))
         (region (and (region-active-p buffer)
                      (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer) (cons start end)))))
    (start-viewer-search buffer words
                         (lambda (stop) (armoured-block rope kind point :region region :stop stop))
                         (lambda (&optional start end) (funcall then version start end)))))

(define-command gpg-decrypt-region ()
  "Decrypt in place the armoured block (-----BEGIN PGP MESSAGE-----) in the text
selected, or without a selection the one point is in, else the one nearest to
point, looked for in the background. The buffer's text is then kept from the
disk as an encrypted file's is (no auto-save, no clipboard but on request),
and a save asks before writing the decrypted text to the file unencrypted."
  (let ((buffer (current-buffer)))
    (check-writable buffer)
    (armoured-block-then
     buffer "MESSAGE" "an encrypted block"
     (lambda (version &optional start end)
       (if (null start)
           (message "No encrypted block (-----BEGIN PGP MESSAGE-----) here")
           (let ((cipher (tuatara.text:rope-octets (tuatara.text:version-rope version) :start start :end end)))
             (run-gpg-work "decrypting the block" (list "--decrypt" "--output" "-")
                           (lambda (output statuses ok said)
                             ;; wiped however the replacement ends, refused for a buffer made read only too
                             (unwind-protect
                                  (if (and ok (gpg-status-p statuses "DECRYPTION_OKAY"))
                                      ;; kept from the disk before the decrypted text goes in
                                      (when (replace-region-when-unchanged buffer start end version output
                                                                           "Decrypting"
                                                                           :before (lambda () (keep-from-disk buffer)))
                                        (message "Decrypted in place: not auto-saved, and a save asks before ~
                                                  writing it unencrypted"))
                                      (message "Not decrypted: ~a" (gpg-failure-words statuses said)))
                               (fill output 0)))
                           :input cipher
                           :passphrase (gpg-message-passphrase cipher "the block"))))))))

(define-command gpg-sign-region ()
  "Clear-sign the text selected in place (-----BEGIN PGP SIGNED MESSAGE-----), with your key."
  (let ((buffer (current-buffer)))
    (check-writable buffer)
    (multiple-value-bind (start end) (region-or-error buffer)
      (let* ((version (tuatara.buffer:buffer-version buffer))
             (plain (tuatara.text:rope-octets (tuatara.text:version-rope version) :start start :end end)))
        (run-gpg-work "signing the selection" (list "--clearsign" "--output" "-")
                      (lambda (output statuses ok said)
                        (if (and ok (gpg-status-p statuses "SIG_CREATED"))
                            (when (replace-region-when-unchanged buffer start end version output "Signing")
                              (message "The selection is signed in place"))
                            (message "Not signed: ~a" (gpg-failure-words statuses said))))
                      :input plain :passphrase (gpg-own-passphrase "signing the selection"))))))

(define-command gpg-verify-region ()
  "Check the signature of the clear-signed block (-----BEGIN PGP SIGNED
MESSAGE-----) in the text selected, or without a selection the one point is
in, else the one nearest to point, looked for in the background: who signed
it, when, and how far that key is trusted."
  (armoured-block-then
   (current-buffer) "SIGNED MESSAGE" "a signed block"
   (lambda (version &optional start end)
     (if (null start)
         (message "No signed block (-----BEGIN PGP SIGNED MESSAGE-----) here")
         (run-gpg-work "verifying the block" (list "--verify" "-")
                       (lambda (output statuses ok said)
                         (declare (ignore output))
                         (message "~a" (signature-words statuses said ok)))
                       :input (tuatara.text:rope-octets (tuatara.text:version-rope version) :start start :end end))))))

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

(define-command gpg-keys-import (:cursors :once)
  "Import the keys in a file asked for (armoured or not) into your keyring; say what was imported."
  (let ((path (read-native-path "Import keys from: " :kind :file)))
    (when path
      (run-gpg-work (format nil "importing keys from ~a" (tuatara.io:native-file-name path)) (list "--import")
                    #'after-key-import :input-path path))))

(define-command gpg-keys-import-region ()
  "Import the keys in the text selected (an armoured -----BEGIN PGP PUBLIC KEY BLOCK-----) into your keyring."
  (let ((buffer (current-buffer)))
    (multiple-value-bind (start end) (region-or-error buffer)
      (run-gpg-work "importing keys from the selection" (list "--import")
                    #'after-key-import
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
        (message "No key on this line")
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
    (cond ((null keys) (message "No key on this line"))
          ((not (live-buffer-p target)) (message "The buffer the list was opened from is gone"))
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
    (cond ((null keys) (message "No key on this line"))
          ((not (yes-or-no-p* (format nil "Delete ~d key~:p from your keyring?" (length keys))
                              :details (format nil "~{~a~^~%~}"
                                               (mapcar (lambda (k) (or (getf k :name) (getf k :id)))
                                                       keys))))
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
                                :asker :agent :buffer list)))))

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
  "Bind the keys of the list of GnuPG keys; its keys have no mark for deletion."
  (entry-list-keys 'gpg-keys-mode "the list of GnuPG keys (\\[gpg-keys-manager])")
  (define-key (mode-keymap 'gpg-keys-mode) "d" :undefined)
  (define-keys *gpg-keys-keymap* '(("i" gpg-keys-import) ("x" gpg-keys-export)
                                   ("I" gpg-keys-insert) ("D" list-delete-marked))))
