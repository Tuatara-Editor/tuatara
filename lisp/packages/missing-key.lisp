;;;; lisp/packages/missing-key.lisp --- A package refused because the keyring lacks the key that signed it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What to do is said, in short in the echo area and in full in *Messages*. For
;;;; the key Tuatara carries (signing-key.lisp) one question offers to import it,
;;;; for all the packages refused at one start, which are then fetched again.

(in-package #:tuatara.packages)

(defvar *carried-key-offer* nil
  "Where the offer to import the key Tuatara carries stands (OFFER-CARRIED-KEY).
NIL: not made yet. :MADE: made, and not made again for the packages refused at the
same start. A string: a command of yours fetches packages from the buffer of that
name (ALLOW-CARRIED-KEY-OFFER), so it may be made once more.")

(defun allow-carried-key-offer ()
  "Let the key Tuatara carries be offered once more, as a command of yours fetches
packages: it is asked about even with a file opened safely before you, when you
gave the command there."
  (setf *carried-key-offer* (tuatara.buffer:buffer-name (current-buffer))))

(defun log-lines (text)
  "Keep TEXT in *Messages*, a line for each of its own."
  (dolist (line (uiop:split-string text :separator '(#\Newline))) (log-message line)))

(defun tell-missing-key (name where fingerprint text)
  "Say that a version of the package NAME, from WHERE, is refused as your keyring
lacks the key FINGERPRINT: a short sentence, and TEXT, why in full, kept in
*Messages*. What to do follows there (MISSING-KEY-STEPS), unless Tuatara
carries that key and offers to import it (OFFER-CARRIED-KEY). Of a package about
to be fetched again anyhow only TEXT is kept."
  (push (list name where fingerprint) *packages-lacking-key*)
  (log-message text)
  (cond ((assoc name *package-fetches-waiting* :test #'string=))
        ((key-import-helps-p where fingerprint)
         (message "The package ~a is refused: it is signed by a key which your keyring lacks~:[~;; ~
                   \\[view-echo-area-messages] says what to do~]"
                  name (eq *carried-key-offer* :made))
         (offer-carried-key))
        (t
         (log-lines (missing-key-steps where fingerprint))
         (message "The package ~a is refused: it is signed by a key ~:[which your keyring lacks~;that is not the one ~
                   of the Tuatara-Editor packages~]; \\[view-echo-area-messages] says what to do"
                  name (and (tuatara-editor-source-p where) (not (tuatara-editor-key-p fingerprint)))))))

(defun packages-carried-key-helps ()
  "The names of the packages refused for want of the key Tuatara carries, the first refused first."
  (reverse (loop for (name where fingerprint) in *packages-lacking-key*
                 when (key-import-helps-p where fingerprint) collect name)))

(defun offer-carried-key ()
  "Offer to import the key Tuatara carries into your keyring, for the packages
refused for want of it, unless it was offered already (*CARRIED-KEY-OFFER*).
Your keyring and the key are looked at in the background first. A key that is
there already, and one that cannot be imported, as an expired one, is told of and
no question asked."
  (unless (eq *carried-key-offer* :made)
    (let ((asked-from (shiftf *carried-key-offer* :made)))
      (carried-key-in-background
       "looking at the key of the Tuatara-Editor packages"
       (lambda (cancel)
         (let ((held (key-in-keyring-p *tuatara-editor-key-fingerprint* cancel)))
           (values held (and (not held) (carried-key-refusal cancel)))))
       (lambda (held refusal)
         (cond (held (tell-key-git-does-not-find))
               (refusal (tell-carried-key-not-imported refusal))
               (t (defer-action (lambda () (ask-carried-key asked-from))))))
       :quiet t))))

(defun carried-key-in-background (words work then &rest keys)
  "Have gpg do WORK about the key Tuatara carries, and THEN take in what it gave, as
GPG-IN-BACKGROUND does with WORDS and KEYS. When it fails, why is said, with how to
import the key yourself."
  (let ((job nil))
    (setf job (apply #'gpg-in-background words work then
                     :asker :agent
                     :after (lambda (done)
                              (declare (ignore done))
                              (when (and job (eq (tuatara.runtime:job-status job) :failed))
                                (tell-carried-key-not-imported (tuatara.runtime:job-error job))))
                     keys))))

(defun tell-key-git-does-not-find ()
  "Say that your keyring holds the key of the Tuatara-Editor packages though git,
which checks who signed a version, did not find it, and what that comes from."
  (log-lines (format nil "Your keyring, in ~a, holds the key ~a, but git did not find it when it checked who signed ~
                          the package.~%~
                          If the key came there only now, M-x package-update fetches the package again.~%~
                          Else git checks with another gpg than Tuatara, or another keyring. In a terminal,~%~
                          ~3@tgit config --show-origin gpg.program~%~
                          shows which program that is: import the key with it, or take the setting away."
                     (abbreviated-path (gpg-home)) *tuatara-editor-key-fingerprint*))
  (message "Your keyring holds the key of the Tuatara-Editor packages, but git does not find it; ~
            \\[view-echo-area-messages] says what to do"))

(defun tell-carried-key-not-imported (&optional why)
  "Say that the key Tuatara carries is not imported, WHY when given, how to import
it yourself kept in *Messages*."
  (log-lines (carried-key-steps))
  (message "The key of the Tuatara-Editor packages is not imported~@[: ~a~]; \\[view-echo-area-messages] says how to ~
            do it yourself"
           why))

(defun carried-key-question-details ()
  "What is shown beside the question whether to import the key Tuatara carries.
In the frame of a client on another machine it names the machine the editor runs
on, whose keyring is written."
  (let ((client (current-client)))
    (list (format nil "The packages of github.com/Tuatara-Editor are signed with a key which your keyring lacks, so ~
                       who signed them cannot be checked. Tuatara carries a copy of that public key.")
          ""
          (format nil "Fingerprint:   ~a" *tuatara-editor-key-fingerprint*)
          (format nil "Published at:  ~a" *tuatara-editor-key-address*)
          ""
          "Compare the two if you want to be sure."
          ""
          (list :answer "y" (format nil "adds the key to your own GnuPG keyring, in ~a~@[ on ~a~], and fetches the ~
                                         packages again"
                                    (abbreviated-path (gpg-home))
                                    (and client (client-far-p client) (machine-instance))))
          '(:answer "n" "changes nothing"))))

(defun ask-carried-key (asked-from)
  "Ask whether to import the key Tuatara carries, for all the packages refused for
want of it by now, and do so after y (START-CARRIED-KEY-IMPORT); after n or
\\`C-g' how to do it yourself is told. So it is, and nothing asked, while a file
opened safely is before you, unless ASKED-FROM, a buffer's name or NIL, is that
buffer: the one a command of yours was given in (ALLOW-CARRIED-KEY-OFFER)."
  (cond ((null (packages-carried-key-helps)))
        ((and (or (not (tuatara.io:safe-visit-p (current-buffer)))
                  (equal asked-from (tuatara.buffer:buffer-name (current-buffer))))
              (handler-case (y-or-n-p* "Import the key that signs the Tuatara-Editor packages?"
                                       :fresh t :details (carried-key-question-details))
                (quit () nil)))
         (start-carried-key-import))
        (t (tell-carried-key-not-imported))))

(defun start-carried-key-import ()
  "Import the key Tuatara carries into your keyring in the background
\(IMPORT-CARRIED-KEY), then fetch again the packages refused for want of it, and
those of the same sources whose fetch began before the key was there."
  (carried-key-in-background
   "importing the key of the Tuatara-Editor packages" #'import-carried-key
   (lambda (output statuses ok said)
     (after-key-import output statuses ok said)
     ;; after the refusals taken in before this
     (defer-action (lambda ()
                     (allow-carried-key-offer)
                     (update-packages
                      (append (packages-carried-key-helps)
                              (loop for (name source) in *declared-packages*
                                    when (and source (tuatara-editor-source-p (package-where source))
                                              (member name *fetching-packages* :test #'string=))
                                      collect name))))))
   ;; it returns only once the key is in: a stop that comes later is too late
   :finished-p (constantly t)
   :left "your keyring may hold the key; M-x package-update fetches the packages again"))

(defun look-for-missing-key (name)
  "Look in your keyring, in the background, for the key the package NAME was refused
for want of (*PACKAGES-LACKING-KEY*). Once it is there the package is fetched
again; while it is not, trusting its source anew does not help: that is said, with
what does, and the key is offered when Tuatara carries it (OFFER-CARRIED-KEY)."
  (destructuring-bind (where fingerprint) (rest (assoc name *packages-lacking-key* :test #'string=))
    (allow-carried-key-offer)
    (gpg-in-background
     (format nil "looking for the key that signed ~a" name)
     (lambda (cancel) (key-in-keyring-p fingerprint cancel))
     (lambda (held)
       (if held
           (progn
             (message "Your keyring has the key that signed ~a by now: it is fetched again, and who signs its source ~
                       is remembered as before"
                      name)
             (update-packages (list name)))
           (let ((offered (key-import-helps-p where fingerprint)))
             (unless offered (log-lines (missing-key-steps where fingerprint)))
             (message "Trusting the source of ~a anew does not help: your keyring lacks the key that signed it~:[; ~
                       \\[view-echo-area-messages] says what to do~;~]"
                      name offered)
             (when offered (offer-carried-key)))))
     :asker :agent :quiet t)))
