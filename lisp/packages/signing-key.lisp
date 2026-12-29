;;;; lisp/packages/signing-key.lisp --- The key that signs the Tuatara-Editor packages, and importing it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Tuatara carries the public key the packages under github.com/Tuatara-Editor
;;;; are signed with, and can add it to your keyring when you say so. Having the
;;;; key lets git check a signature and no more: who may sign a source's versions
;;;; is decided in signing.lisp, as for any other key.

(in-package #:tuatara.packages)

(defparameter *tuatara-editor-key-fingerprint* "9938B239826B86238AF8FCD8174D492DDF3F6B9D"
  "The fingerprint of the key the Tuatara-Editor packages are signed with.")

(defparameter *tuatara-editor-key-address* "https://github.com/YardQuit.gpg"
  "Where the key the Tuatara-Editor packages are signed with is published.")

(defparameter *tuatara-editor-key* (data-file-text "tuatara-editor-key.asc")
  "The public key the Tuatara-Editor packages are signed with, armoured, as it
is published at *TUATARA-EDITOR-KEY-ADDRESS*.")

(defun tuatara-editor-source-p (where)
  "True when WHERE is the address of a repository of github.com/Tuatara-Editor,
over https and written as GitHub writes it. Any other address is not, one with an
account, a port or more directories in it too."
  (and (cl-ppcre:scan "\\Ahttps://github\\.com/Tuatara-Editor/[A-Za-z0-9][A-Za-z0-9._-]*/?\\z" where) t))

(defun tuatara-editor-key-p (fingerprint)
  "True when FINGERPRINT, or NIL, is that of the key the Tuatara-Editor packages are signed with."
  (equal fingerprint *tuatara-editor-key-fingerprint*))

(defun key-import-helps-p (where fingerprint)
  "True when Tuatara carries the key FINGERPRINT, which signed a version of the
source WHERE and which your keyring lacks: the key of the Tuatara-Editor packages,
for a source of theirs."
  (and (tuatara-editor-source-p where) (tuatara-editor-key-p fingerprint)))

(defun key-import-steps (first file fingerprint &optional option)
  "The steps of importing the key FINGERPRINT by hand, as text, each command,
file and fingerprint on a line to copy: FIRST, how the FILE with the key is had,
then looking at it, with OPTION given to gpg, and importing it."
  (format nil "1. ~a~%~
               2. Look at the fingerprint of the key in it, in a terminal:~%~
               ~3@tgpg --show-keys ~@[~a ~]~a~%~
               ~3@tIt must show the fingerprint below. If it does not, stop.~%~
               ~3@t~a~%~
               3. Import it: M-x gpg-keys-import, then the file ~a, or in a terminal:~%~
               ~3@tgpg --import ~a~%~
               4. Fetch the package again: M-x package-update~%~
               ~3@tIf it is refused still, git may check with another gpg: git config gpg.program"
          first option file fingerprint file file))

(defun carried-key-steps ()
  "How to import the key Tuatara carries, or have Tuatara do it, as text."
  (format nil "The key ~a signs the Tuatara-Editor packages. M-x package-update offers to import the copy of it that ~
               Tuatara carries. To do it yourself:~%~a"
          *tuatara-editor-key-fingerprint*
          (key-import-steps (format nil "Fetch the file with the key, in a terminal:~%~
                                         ~3@tcurl -fsS ~a -o ~~/yardquit.asc" *tuatara-editor-key-address*)
                            "~/yardquit.asc" *tuatara-editor-key-fingerprint*)))

(defun missing-key-steps (where fingerprint)
  "What to do about a version of the source WHERE signed by the GNU Privacy
Guard (GPG) key FINGERPRINT, which your keyring lacks, as text of several lines."
  (cond ((not (tuatara-editor-source-p where))
         (format nil "The file with the key comes from the package's author.~%~a"
                 (key-import-steps (format nil "Get the key from the author, and save it as ~~/author.asc~%~
                                                ~3@tAsk for its fingerprint too, some other way than from the package.")
                                   "~/author.asc" fingerprint
                                   ;; the key that signed may be a subkey, which gpg shows only when asked
                                   "--with-subkey-fingerprint")))
        ((tuatara-editor-key-p fingerprint) (carried-key-steps))
        (t (format nil "This is not the key of the Tuatara-Editor packages, so do not import it: someone else signed ~
                        this version.~%~
                        The key of the Tuatara-Editor packages is~%~
                        ~3@t~a~%~
                        M-x package-update looks for another version later."
                   *tuatara-editor-key-fingerprint*))))

(defun key-in-keyring-p (fingerprint cancel)
  "True when your keyring holds the key FINGERPRINT, a key's own or a subkey's.
Runs gpg; CANCEL, a cancel cell, stops it."
  (let ((listed (gpg-run (list "--no-auto-check-trustdb" "--with-colons" "--with-subkey-fingerprint" "--list-keys" "--"
                               fingerprint)
                         :asker :agent :seconds *gpg-listing-seconds* :cancel cancel)))
    (and (search (format nil "~%fpr:::::::::~a:" fingerprint) (tuatara.text:lenient-string listed)) t)))

(defun carried-key-octets ()
  "The key Tuatara carries (*TUATARA-EDITOR-KEY*), as gpg is given it."
  (tuatara.text:string-octets *tuatara-editor-key*))

(defun carried-key-refusal (&optional cancel)
  "Why the key Tuatara carries is not to be imported, in words, or NIL when it
may be: what gpg reads in it is one public key and nothing more, of the
fingerprint *TUATARA-EDITOR-KEY-FINGERPRINT*, neither revoked nor expired. Runs
gpg, which changes nothing; CANCEL, a cancel cell, stops it."
  (multiple-value-bind (output statuses ended-well said)
      (gpg-run (list "--with-colons" "--show-keys") :input (carried-key-octets) :asker :agent
                                                    :seconds *gpg-listing-seconds* :cancel cancel)
    ;; gpg ends badly for a fault in your keyring too, which says nothing of the key read
    (declare (ignore ended-well))
    (let* ((rows (mapcar (lambda (line) (uiop:split-string line :separator '(#\:)))
                         (uiop:split-string (tuatara.text:lenient-string output) :separator '(#\Newline))))
           (keys (remove-if-not (lambda (row) (member (first row) '("pub" "sec") :test #'string=)) rows))
           (key (first keys))
           (seconds (tuatara.text:whole-number (or (seventh key) "")))
           (expires (and seconds (+ seconds +unix-epoch+))))
      (cond ((null keys)
             (format nil "gpg could not read the key Tuatara carries: ~a" (gpg-failure-words statuses said)))
            ((not (and (null (rest keys))
                       (equal (first key) "pub")
                       (tuatara-editor-key-p (tenth (find "fpr" rows :key #'first :test #'string=)))))
             (format nil "what Tuatara carries is not the key ~a alone" *tuatara-editor-key-fingerprint*))
            ((uiop:string-prefix-p "r" (second key))
             (format nil "the key Tuatara carries is revoked: see ~a for the one in its place"
                     *tuatara-editor-key-address*))
            ((and expires (<= expires (get-universal-time)))
             (format nil "the copy of the key Tuatara carries expired on ~a: a newer Tuatara may carry a newer one, ~
                          and the newest is at ~a"
                     (format-time "%F" expires) *tuatara-editor-key-address*))))))

(defun import-carried-key (cancel)
  "Import the key Tuatara carries into your keyring, once it is seen to be the
one it should be (CARRIED-KEY-REFUSAL), and see that gpg took in that key and no
other; an error saying why not otherwise. Gives what gpg gave, as GPG-RUN does.
CANCEL, a cancel cell, stops it."
  (let ((why (carried-key-refusal cancel)))
    (when why (refuse "~a" why)))
  (multiple-value-bind (output statuses ok said)
      (gpg-run (list "--no-auto-check-trustdb" "--import") :input (carried-key-octets) :asker :agent
                                                           :seconds *gpg-listing-seconds* :cancel cancel)
    (let ((taken (loop for status in statuses
                       when (uiop:string-prefix-p "IMPORT_OK " status)
                         collect (third (uiop:split-string status :separator '(#\Space))))))
      (unless (and (tuatara-editor-key-p (first taken)) (null (rest taken)))
        (refuse "your keyring did not take the key: ~a" (gpg-failure-words statuses said))))
    (values output statuses ok said)))
