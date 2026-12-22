;;;; test/encrypted.lisp --- Files encrypted with GnuPG: opened decrypted, saved encrypted, their text never on disk.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test encrypted
  :description "A .gpg file opens decrypted (to a key, or with a passphrase asked in the minibuffer and
shown as stars) in its text's mode, and saves encrypted to the same, only the encrypted octets on disk.
A new one asks whom to encrypt it to in the list of keys (m marks, RET saves, nothing marked does
nothing). A safe visit never decrypts. Its text is never auto-saved, kept in the session, written to a
scratch file, given to the clipboard unasked, nor exported unasked. No core dump while one is open.")

(defun gpg-test-key ()
  "The ID of the tests' own key, made the first time in the tests' own keyring (GNUPGHOME), with no passphrase."
  (let ((keys (tuatara.defaults::gpg-keys)))
    (unless keys
      (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
        (tuatara.defaults::gpg-run (list "--quick-gen-key" "Kea Taranaki <kea@example.org>" "default" "default" "never")
                                   :passphrase ""))
      (setf keys (tuatara.defaults::gpg-keys)))
    (getf (first keys) :id)))

(defun gpg-test-file (path text &key key passphrase)
  "Write TEXT encrypted to KEY, or with PASSPHRASE, as the file at PATH; return PATH as a string."
  (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
    (let ((octets (tuatara.defaults::gpg-run (tuatara.defaults::gpg-encrypt-arguments (list :keys (and key (list key)) :symmetric (and passphrase t)))
                                             :input (tuatara.text:string-octets text) :passphrase passphrase)))
      (alexandria:write-byte-vector-into-file octets path :if-exists :supersede)))
  (namestring path))

(defun gpg-test-plain (path &key passphrase)
  "The text of the encrypted file at PATH, decrypted with the tests' key or PASSPHRASE."
  (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
    (let ((octets (tuatara.defaults::gpg-decrypt (alexandria:read-file-into-byte-vector path)
                                                 :passphrase (and passphrase (copy-seq passphrase)))))
      (and octets (sb-ext:octets-to-string octets :external-format :utf-8)))))

(defun dumpable-p ()
  "True when the system would keep a core dump of this process (PR_GET_DUMPABLE)."
  (= 1 (sb-alien:alien-funcall (sb-alien:extern-alien "prctl" (function sb-alien:int sb-alien:int sb-alien:unsigned-long
                                                                        sb-alien:unsigned-long
                                                                        sb-alien:unsigned-long
                                                                        sb-alien:unsigned-long))
                               3 0 0 0 0)))

(defun decrypting-p ()
  "True while a file is being decrypted or a buffer saved."
  (some (lambda (job) (or (tuatara.defaults::decrypt-job-p job) (tuatara.io::save-job-p job))) tuatara.runtime:*jobs*))

(define-test (encrypted armoured-passphrase-seen)
  ;; a passphrase's message armoured (gpg -c -a), even one named .gpg, is seen as one a passphrase opens, as the
  ;; same message unarmoured is
  (with-test-directory (dir)
    (let* ((body "ww0ECQMIAQIDBAUGBwhg0gUBqrvM3Q==")
           (armoured (namestring (put-file (merge-pathnames "note.gpg" dir)
                                           (format nil "-----BEGIN PGP MESSAGE-----~%~%~a~%-----END PGP MESSAGE-----~%"
                                                   body))))
           (raw (tuatara.text:base64-octets (tuatara.text:string-octets body))))
      (true (tuatara.defaults::openpgp-passphrase-opens-p (tuatara.io:file-head armoured)))
      (true (tuatara.defaults::openpgp-passphrase-opens-p raw))
      (false (tuatara.defaults::openpgp-passphrase-opens-p (subseq raw 15))))))

(define-test (encrypted to-a-key)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (gpg-test-file (merge-pathnames "notes.org.gpg" dir)
                                    (format nil "* Secret plans~%secret words~%")
                                    :key key))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*auto-save* t)
               (tuatara-user:*auto-save-idle* 0.1)
               (tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" dir)))
               (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (true key)
          (false (search "secret words" (alexandria:read-file-into-string file :external-format :latin-1)))
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                       (list :until (lambda () (not (decrypting-p))))
                                       "M-> m o r e SPC w o r d s" (list :wait 0.4)
                                       "C-x C-s" (list :until (lambda () (not (decrypting-p))))))
            (declare (ignore editor))
            (let ((buffer (tuatara.buffer:find-buffer "notes.org.gpg")))
              (true buffer)
              (when buffer
                (true (search "secret words" (tuatara.buffer:buffer-string buffer)))
                (true (tuatara.command::buffer-mode-named-p buffer 'tuatara.defaults::org-mode))
                ;; encrypted to the tests' key, by its encryption subkey
                (true (getf (tuatara.buffer:buffer-local buffer :encrypted) :keys))
                (false (tuatara.buffer:buffer-modified-p buffer))
                ;; kept from the disk: no auto-saved copy, no session entry, no scratch file, no core dump
                (false (and (probe-file (merge-pathnames "copies/" dir))
                            (uiop:directory-files (merge-pathnames "copies/" dir))))
                (false (tuatara.defaults::session-entry buffer))
                (false (tuatara.io:buffer-scratch-directory buffer))
                (fail (tuatara.io:open-scratch-file nil))
                (false (dumpable-p))
                (tuatara.buffer:kill-buffer buffer)))
            (true (tuatara.frontend.fake:fake-frame-showing f "notes.org.gpg decrypted; a save encrypts it to Kea Taranaki <kea@example.org>")))
          ;; saved encrypted to the same key: only encrypted octets on disk
          (let ((raw (alexandria:read-file-into-string file :external-format :latin-1)))
            (false (search "words" raw)))
          (is string= (format nil "* Secret plans~%secret words~%more words") (gpg-test-plain file))
          (true (dumpable-p))))))

(define-test (encrypted with-a-passphrase)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((file (gpg-test-file (merge-pathnames "diary.txt.gpg" dir) "dear diary" :passphrase "kea pass"))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :minibuffer))
          ;; asked before it is opened, shown as stars; saved asks twice
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "k e a SPC p a s s"
                                       (list :wait 0.2) "RET" (list :until (lambda () (not (decrypting-p))))
                                       "M-> SPC t w o" "C-x C-s n e w SPC p a s s RET n e w SPC p a s s RET"
                                       (list :until (lambda () (not (decrypting-p))))))
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "Passphrase for diary.txt.gpg: ********"))
            (false (tuatara.frontend.fake:fake-frame-showing f "kea pass"))
            (true (tuatara.frontend.fake:fake-frame-showing f "diary.txt.gpg decrypted; a save encrypts it with a passphrase"))
            (false (tuatara.frontend.fake:fake-frame-showing f "Changed on disk"))
            (let ((buffer (tuatara.buffer:find-buffer "diary.txt.gpg")))
              (true buffer)
              (when buffer
                (true (getf (tuatara.buffer:buffer-local buffer :encrypted) :symmetric))
                (tuatara.buffer:kill-buffer buffer))))
          (is string= "dear diary two" (gpg-test-plain file :passphrase "new pass"))
          (false (gpg-test-plain file :passphrase "kea pass"))
          ;; a wrong passphrase: said, nothing shown
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "w r o n g RET"
                                       (list :until (lambda () (not (decrypting-p))))))
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "the passphrase was not right"))
            (let ((buffer (tuatara.buffer:find-buffer "diary.txt.gpg")))
              (when buffer (tuatara.buffer:kill-buffer buffer))))))))

(define-test (encrypted new-file-and-safe-visit)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (namestring (merge-pathnames "fresh.md.gpg" dir)))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :minibuffer))
          ;; a new one: asked in the minibuffer how to encrypt it; nothing chosen does not save it, a key chosen does
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                       "f i r s t SPC n o t e"
                                       "C-x C-s"
                                       (list :until (lambda () (not (some #'tuatara.defaults::gpg-job-p
                                                                          tuatara.runtime:*jobs*))))
                                       "RET"
                                       "C-x C-s"
                                       (list :until (lambda () (not (some #'tuatara.defaults::gpg-job-p
                                                                          tuatara.runtime:*jobs*))))
                                       "C-n C-n RET RET"
                                       (list :until (lambda () (not (decrypting-p)))))
                                 :width 140)
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "Encrypt fresh.md.gpg to:"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Keys, a passphrase, or both; commas between."))
            (true (tuatara.frontend.fake:fake-frame-showing f "asked for as it is saved"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Kea Taranaki <kea@example.org>"))
            (true (tuatara.frontend.fake:fake-frame-showing f "nothing chosen to encrypt it to"))
            (false (tuatara.buffer:find-buffer "*Encryption keys*"))
            (let ((buffer (tuatara.buffer:find-buffer "fresh.md.gpg")))
              (when buffer (tuatara.buffer:kill-buffer buffer))))
          (true (probe-file file))
          (is string= "first note" (gpg-test-plain file))
          (true key)
          ;; opened safely: never decrypted, its octets shown
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-u C-x C-f C-a C-k ~a RET" (rimu-typed file))))
            (declare (ignore f editor))
            (let ((buffer (tuatara.buffer:find-buffer "fresh.md.gpg")))
              (true buffer)
              (when buffer
                (true (tuatara.io:safe-visit-p buffer))
                (false (search "first note" (tuatara.buffer:buffer-string buffer)))
                (false (tuatara.buffer:buffer-local buffer :encrypted))
                (tuatara.buffer:kill-buffer buffer))))))))

(define-test (encrypted minibuffer-secret)
  ;; a secret read in the minibuffer shows as stars and its keys go to no log
  (is string= "***" (let ((tuatara.command::*minibuffer-hidden* t))
                      (let ((editor (tuatara.command::make-editor (tuatara.frontend.fake:make-fake-frontend))))
                        (setf (tuatara.command:editor-minibuffer-text editor) "abc")
                        (tuatara.command::minibuffer-shown-text editor))))
  (let ((secret (copy-seq "secret")))
    (tuatara.command:wipe-string secret)
    (false (find #\s secret)))
  ;; each key typed or deleted wipes the text it replaces: no part of the passphrase stays behind
  (let* ((tuatara.command::*minibuffer-hidden* t)
         (tuatara.command:*editor* (tuatara.command::make-editor (tuatara.frontend.fake:make-fake-frontend)))
         (editor tuatara.command:*editor*))
    (setf (tuatara.command:editor-minibuffer-text editor) (copy-seq "")
          (tuatara.command::editor-minibuffer-point editor) 0)
    (let ((earlier '()))
      (loop for c across "hunter"
            do (push (tuatara.command:editor-minibuffer-text editor) earlier)
               (tuatara.command:minibuffer-insert (string c)))
      (push (tuatara.command:editor-minibuffer-text editor) earlier)
      (tuatara.command::minibuffer-backward-delete-char)
      (push (tuatara.command:editor-minibuffer-text editor) earlier)
      (tuatara.command::minibuffer-backward-kill-word)
      (is string= "" (tuatara.command:editor-minibuffer-text editor))
      (true (every (lambda (text) (every (lambda (c) (char= c #\Nul)) text)) earlier)))))

(define-test (encrypted who-asks)
  ;; gpg-agent's pinentry where it can ask (its window, the terminal lent it), the minibuffer only else
  (let ((tuatara.command:*editor* (tuatara.command::make-editor (tuatara.frontend.fake:make-fake-frontend))))
    (let ((tuatara-user:*gpg-passphrase-from* :agent)) (is eq :agent (tuatara.defaults::gpg-asker)))
    (let ((tuatara-user:*gpg-passphrase-from* :minibuffer)) (is eq :minibuffer (tuatara.defaults::gpg-asker)))
    ;; a frontend that is no terminal has none to lend
    (let ((tuatara-user:*gpg-passphrase-from* :terminal)) (is eq :minibuffer (tuatara.defaults::gpg-asker)))
    (let ((tuatara-user:*gpg-passphrase-from* :auto))
      (with-environment-variable ("DISPLAY" nil)
        (with-environment-variable ("WAYLAND_DISPLAY" nil)
          (is eq :minibuffer (tuatara.defaults::gpg-asker))
          (sb-posix:setenv "WAYLAND_DISPLAY" "wayland-0" 1)
          (is eq :agent (tuatara.defaults::gpg-asker)))))))

(define-test (encrypted files-regions-and-keys)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (plain (namestring (merge-pathnames "report.txt" dir)))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (true key)
          (alexandria:write-string-into-file "the findings" plain)
          (flet ((typed (command) (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string command)))
                 (settle ()
                   ;; gpg's work, and the search for a block before it
                   (list :until (lambda () (notany (lambda (job) (or (tuatara.defaults::gpg-job-p job)
                                                                     (tuatara.defaults::decoding-job-p job)))
                                                   tuatara.runtime:*jobs*)))))
            ;; a file encrypted (to the key marked), signed (detached) and verified; the original untouched
            (multiple-value-bind (f editor)
                (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed plain))
                                         (typed "gpg-encrypt-file") (settle) "C-n C-n RET RET" (settle) "n RET" (settle)
                                         (typed "gpg-sign-file") "RET RET" (settle)))
              (declare (ignore editor))
              (true (tuatara.frontend.fake:fake-frame-showing f "Encrypted as")))
            (is string= "the findings" (gpg-test-plain (concatenate 'string plain ".gpg")))
            (true (probe-file (concatenate 'string plain ".sig")))
            (let ((buffer (tuatara.buffer:find-buffer "report.txt"))) (when buffer (tuatara.buffer:kill-buffer buffer)))
            (let ((sig (namestring (concatenate 'string plain ".sig"))))
              (multiple-value-bind (f editor)
                  (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed sig))
                                           (typed "gpg-verify-file")
                                           (settle)))
                (declare (ignore editor))
                (true (tuatara.frontend.fake:fake-frame-showing f "Good signature by Kea Taranaki"))
                (let ((buffer (tuatara.buffer:find-buffer "report.txt.sig")))
                  (when buffer (tuatara.buffer:kill-buffer buffer))))
              ;; the file changed after it was signed: said
              (alexandria:write-string-into-file "the findings, changed" plain :if-exists :supersede)
              (multiple-value-bind (f editor)
                  (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed sig))
                                           (typed "gpg-verify-file")
                                           (settle)))
                (declare (ignore editor))
                (true (tuatara.frontend.fake:fake-frame-showing f "BAD signature"))
                (let ((buffer (tuatara.buffer:find-buffer "report.txt.sig")))
                  (when buffer (tuatara.buffer:kill-buffer buffer)))))
            ;; decrypted to a file of its own, for you alone, after asking
            (let ((back (namestring (merge-pathnames "back.txt" dir))))
              (auto-save-session (list (format nil
                                               "C-x C-f C-a C-k ~a RET"
                                               (rimu-typed (concatenate 'string plain ".gpg")))
                                       (list :until (lambda () (not (decrypting-p))))
                                       (typed "gpg-decrypt-file")
                                       ;; the last RET: no passphrase of the key's given, gpg-agent has it
                                       (format nil "C-a C-k ~a RET y RET RET" (rimu-typed back))
                                       (settle)))
              (is string= "the findings" (alexandria:read-file-into-string back))
              (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat back))))
              (let ((buffer (tuatara.buffer:find-buffer "report.txt.gpg")))
                (when buffer (tuatara.buffer:kill-buffer buffer))))
            ;; the region: encrypted in place as an armoured block, decrypted back, the buffer then kept from the disk
            (multiple-value-bind (f editor)
                (auto-save-session (list "C-x b s c r a t c h - r e g i o n RET" "s e c r e t SPC l i n e" "C-x h"
                                         (typed "gpg-encrypt-region") (settle) "C-n C-n RET RET" (settle)))
              (declare (ignore f editor))
              (let ((buffer (tuatara.buffer:find-buffer "scratch-region")))
                (true (and buffer (search "-----BEGIN PGP MESSAGE-----" (tuatara.buffer:buffer-string buffer))))
                (false (and buffer (search "secret line" (tuatara.buffer:buffer-string buffer))))))
            (auto-save-session (list "C-x b s c r a t c h - r e g i o n RET"
                                 (typed "gpg-decrypt-region")
                                 (settle)
                                 "RET"
                                 (settle)))
            (let ((buffer (tuatara.buffer:find-buffer "scratch-region")))
              (is string= "secret line" (and buffer (tuatara.buffer:buffer-string buffer)))
              (true (and buffer (tuatara.buffer:buffer-local buffer :plaintext)))
              (when buffer (tuatara.buffer:kill-buffer buffer)))
            ;; a line among others: the selection ends with the text it held, and the
            ;; block is decrypted from a line away from it
            (let ((tuatara.defaults::*modal-editing* t))
              (tuatara.buffer:make-buffer "scratch-region" :text (format nil "before~%secret~%after~%"))
              (auto-save-session (list "C-x b s c r a t c h - r e g i o n RET"
                                       "g e k V" (typed "gpg-encrypt-region") (settle) "C-n C-n RET RET" (settle)))
              (let ((buffer (tuatara.buffer:find-buffer "scratch-region")))
                (false (tuatara.buffer:buffer-mark-active-p buffer))
                (false (search "after" (tuatara.buffer:buffer-string buffer))))
              (auto-save-session (list "C-x b s c r a t c h - r e g i o n RET"
                                       "g g"
                                       (typed "gpg-decrypt-region")
                                       (settle)
                                       "RET"
                                       (settle)))
              (let ((buffer (tuatara.buffer:find-buffer "scratch-region")))
                (is string= (format nil "before~%secret~%after~%") (and buffer (tuatara.buffer:buffer-string buffer)))
                (when buffer (tuatara.buffer:kill-buffer buffer))))
            ;; the keys listed, yours marked as such; exported to a file
            (let ((exported (namestring (merge-pathnames "kea.asc" dir))))
              (multiple-value-bind (f editor)
                  (auto-save-session (list (typed "gpg-keys-manager")
                                           (settle)
                                           "x"
                                           (format nil "C-a C-k ~a C-j" (rimu-typed exported))
                                           (settle)) :width 140)
                (declare (ignore editor))
                (true (tuatara.frontend.fake:fake-frame-showing f "Kea Taranaki <kea@example.org>"))
                (true (tuatara.frontend.fake:fake-frame-showing f "▾ Yours (1)")))
              (true (search "-----BEGIN PGP PUBLIC KEY BLOCK-----" (alexandria:read-file-into-string exported)))
              ;; m marks the key on the line, u takes the mark off
              (true (find-if (lambda (line) (uiop:string-prefix-p ">" (string-left-trim " " line)))
                                             (uiop:split-string (tuatara.buffer:buffer-string
                                                                 (progn
                                                                   (auto-save-session (list (typed "gpg-keys-manager")
                                                                                            (settle)
                                                                                            "m") :width 140)
                                                                   (tuatara.buffer:find-buffer "*GnuPG keys*")))
                                                                :separator '(#\Newline))))
              (auto-save-session (list (typed "gpg-keys-manager") (settle) "u") :width 140)
              (false (find-if (lambda (line) (uiop:string-prefix-p ">" (string-left-trim " " line)))
                                              (uiop:split-string (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*GnuPG keys*"))
                                                                 :separator '(#\Newline))))
              ;; RET shows the key's details as help
              (auto-save-session (list (typed "gpg-keys-manager") (settle) "RET" (settle)) :width 140)
              (let ((help (tuatara.buffer:find-buffer "*Help*")))
                (true (and help (search (format nil "Key ~a" key) (tuatara.buffer:buffer-string help))))
                (true (and help (search "Kea Taranaki" (tuatara.buffer:buffer-string help)))))
              (let ((buffer (tuatara.buffer:find-buffer "*GnuPG keys*")))
                (when buffer (tuatara.buffer:kill-buffer buffer)))))))))

(define-test (encrypted decrypted-in-place-saved-after-asking)
  ;; a file holding text decrypted in place is written in clear only when the question is
  ;; answered yes; no keeps the file as it was
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "mail.txt" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "on disk" file)
      (flet ((save (answer)
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until (lambda () (tuatara.buffer:find-buffer "mail.txt")))
                                        "C-e SPC c l e a r"
                                        (list :until (lambda () (tuatara.defaults::keep-from-disk (tuatara.buffer:find-buffer "mail.txt")) t))
                                        "C-x C-s" (list :until (lambda () (asking-p "Save mail.txt")))
                                        (format nil "~a RET" answer)
                                        (list :until
                                              (lambda () (notany #'tuatara.io::save-job-p tuatara.runtime:*jobs*))))
                                  :width 140)))
        (let ((f (save "n")))
          (true (tuatara.frontend.fake:fake-frame-showing f "Save mail.txt unencrypted?"))
          (true (tuatara.frontend.fake:fake-frame-showing f "It holds text decrypted in place."))
          (true (tuatara.frontend.fake:fake-frame-showing f "not saved: it holds text decrypted in place"))
          (is string= "on disk" (alexandria:read-file-into-string file)))
        (save "y")
        (is string= "on disk clear clear" (alexandria:read-file-into-string file))
        (let ((buffer (tuatara.buffer:find-buffer "mail.txt"))) (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (encrypted passphrase-asked-only-when-waited-for)
  ;; M-x gpg-decrypt-with-passphrase in a decrypted buffer with edits not saved leaves them be; the file is
  ;; given to gpg by its path, a block at a time, never read whole first
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (gpg-test-file (merge-pathnames "notes.txt.gpg" dir) (format nil "on disk~%") :key key))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :agent)
               (inputs '()))
          (sb-int:encapsulate 'tuatara.defaults::gpg-run 'inputs
                              (lambda (function arguments &rest keys &key input input-path &allow-other-keys)
                                (push (list (and input t) (and input-path t)) inputs)
                                (apply function arguments keys)))
          (unwind-protect
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                        (list :until (lambda () (not (decrypting-p))))
                                        "M-> e d i t"
                                        (typed "gpg-decrypt-with-passphrase")
                                        (list :until (lambda () (not (decrypting-p))))))
            (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'inputs))
          (let ((buffer (tuatara.buffer:find-buffer "notes.txt.gpg")))
            (unwind-protect
                 (progn (is string= (format nil "on disk~%edit") (tuatara.buffer:buffer-string buffer))
                        (true (tuatara.buffer:buffer-modified-p buffer))
                        (true (member '(nil t) inputs :test #'equal))
                        (false (member '(t nil) inputs :test #'equal)))
              (tuatara.buffer:kill-buffer buffer)))))))

(define-test (encrypted file-output-streamed-to-its-file)
  ;; what gpg gives for a file goes to the file a block at a time, never gathered in memory; kept only when
  ;; asked to be, else the file there left as it was and nothing left beside it
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (gpg-test-file (merge-pathnames "notes.txt.gpg" dir) (format nil "the plain text~%") :key key))
               (target (namestring (merge-pathnames "notes.txt" dir)))
               (tuatara-user:*gpg-passphrase-from* :agent)
               (gathered 0))
          (sb-int:encapsulate 'tuatara.io:read-stream-octets 'gathered (lambda (function &rest arguments)
                                                                          (incf gathered)
                                                                          (apply function arguments)))
          (unwind-protect
               (progn
                 (multiple-value-bind (count statuses ok)
                     (tuatara.defaults::gpg-run-to-file target (lambda (statuses ok count)
                                                                 (declare (ignore statuses))
                                                                 (and ok (plusp count)))
                                                        t (list "--decrypt" "--output" "-") :input-path file)
                   (declare (ignore statuses))
                   (true ok)
                   (is = 15 count))
                 (is string= (format nil "the plain text~%") (alexandria:read-file-into-string target))
                 (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat target))))
                 (tuatara.defaults::gpg-run-to-file target (constantly nil) t (list "--decrypt" "--output" "-")
                                                    :input-path file)
                 (is string= (format nil "the plain text~%") (alexandria:read-file-into-string target))
                 (is = 2 (length (directory (merge-pathnames "*.*" dir)))))
            (sb-int:unencapsulate 'tuatara.io:read-stream-octets 'gathered))
          (is = 0 gathered)))))

(define-test (encrypted gpg-words-as-written)
  ;; a key's name read without gpg's escapes; a key held already that came with more said changed, one gpg
  ;; did not import said so, never changed; a file with its signature beside it checked against that
  ;; signature, but its own when it is clear-signed or what is beside it is no signature
  (is string= "Tui: Rotorua \\ <tui@example.org>"
      (tuatara.defaults::gpg-colons-text "Tui\\x3a Rotorua \\x5c <tui@example.org>"))
  (true (search "1 changed (1 name, 1 signature added)"
                (tuatara.defaults::import-words (list "IMPORT_RES 1 0 0 0 0 1 0 1 0 0 0 0 0 0 0") "")))
  (let ((words (tuatara.defaults::import-words (list "IMPORT_RES 2 1 0 0 0 0 0 0 0 0 0 0 0 1 0") "")))
    (is string= "Keys imported: 0 new, 0 unchanged, 2 not imported" words))
  (with-test-directory (dir)
    (let ((given nil) (signature (format nil "-----BEGIN PGP SIGNATURE-----~%~%iQ~%-----END PGP SIGNATURE-----~%")))
      (flet ((verified (name &rest files)
               ;; the file verify-file-at gives gpg and the signature beside it, when any
               (loop for (file text) on files by #'cddr do (put-file (merge-pathnames file dir) text))
               (setf given nil)
               (let ((data (namestring (merge-pathnames name dir))))
                 (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'given
                                     (lambda (function words arguments then &rest keys)
                                       (declare (ignore function words arguments then))
                                       (setf given keys)))
                 (unwind-protect (tuatara.defaults::verify-file-at data)
                   (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'given))
                 (list (file-namestring (getf given :input-path))
                       (and (getf given :second-path) (file-namestring (getf given :second-path)))))))
        (is equal '("report.txt" "report.txt.sig")
            (verified "report.txt" "report.txt" "the report"
                      "report.txt.sig" signature))
        (is equal '("notes.txt" nil)
            (verified "notes.txt" "notes.txt" (format nil "-----BEGIN PGP SIGNED MESSAGE-----~%Hash: SHA256~%~%notes~%")
                      "notes.txt.asc" signature))
        (is equal '("plan.txt" nil)
            (verified "plan.txt" "plan.txt" "the plan"
                      "plan.txt.asc" (format nil "-----BEGIN PGP PUBLIC KEY BLOCK-----~%~%mQ~%")))))))

(define-test (encrypted key-names-shown-without-controls)
  ;; a key's name from a file from outside, its control characters written by gpg as \xNN, never puts them
  ;; in a message: read written as the editor shows them
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%~
                                      case \"$*\" in *--list-secret-keys*) exit 0;; *--list-keys*)~%~
                                      echo 'pub:f:255:22:AB12CD34EF56AB78:1700000000::::::scESC:'~%~
                                      printf '%s\\n' ~
                                             'uid:f::::1700000000::X::Kea\\x0aOK\\x1b[2J <kea@example.org>::::::::::0:'~%~
                                      ;;~%esac~%"))))
      (let ((name (getf (first (tuatara.defaults::gpg-keys)) :name)))
        (true (search "Kea" name) "~s" name)
        (false (find-if (lambda (c) (< (char-code c) 32)) name) "~s" name)))))

(define-test (encrypted block-near-point)
  ;; with nothing selected, the armoured block point is in, else the nearest one
  (let* ((one (format nil "-----BEGIN PGP MESSAGE-----~%x~%-----END PGP MESSAGE-----~%"))
         (two (format nil "-----BEGIN PGP MESSAGE-----~%y~%-----END PGP MESSAGE-----~%"))
         (text (format nil "A~%~aB~%C~%D~%~aE" one two))
         (buffer (tuatara.buffer:make-buffer "armoured-blocks" :text text)))
    (unwind-protect
         (flet ((found-at (point)
                  (multiple-value-bind (start end)
                      (tuatara.defaults::armoured-block (tuatara.buffer:buffer-text buffer) "MESSAGE" point)
                    (and start (subseq text start end)))))
           (is string= one (found-at 0))
           (is string= two (found-at (+ (search two text) 5)))
           (is string= two (found-at (1+ (search (format nil "~%D~%") text))))
           (is string= one (found-at (1+ (search (format nil "~%B~%") text))))
           (is string= two (found-at (length text))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (encrypted block-looked-for-in-background)
  ;; the armoured block is looked for on a job, never on the editor's thread
  (let ((threads '()) (here sb-thread:*current-thread*))
    (sb-int:encapsulate 'tuatara.defaults::armoured-block 'thread
                        (lambda (function &rest arguments)
                          (push sb-thread:*current-thread* threads)
                          (apply function arguments)))
    (unwind-protect (run-keys (list* (typed "gpg-verify-region") (after-jobs)) :text "no block here")
      (sb-int:unencapsulate 'tuatara.defaults::armoured-block 'thread))
    (true threads)
    (false (member here threads))))

(define-test (encrypted region-read-only-said-first)
  ;; a read-only buffer is refused before gpg runs, and is not made one kept from the disk; hex-set-byte asks
  ;; nothing in one
  (let ((ran nil) (asked nil))
    (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'ran (lambda (function &rest arguments)
                                                                 (declare (ignore function arguments))
                                                                 (setf ran t)))
    (sb-int:encapsulate 'tuatara.command:read-string 'asked (lambda (function prompt &rest arguments)
                                                                (when (search "Octet at" prompt) (setf asked t))
                                                                (apply function prompt arguments)))
    (unwind-protect
         (dolist (command '("gpg-decrypt-region" "gpg-sign-region" "gpg-encrypt-region"))
           (run-keys (list (lambda () (setf (tuatara.buffer:buffer-read-only-p (tuatara.buffer:find-buffer "*scratch*"))
                                            t))
                           "C-x h" (typed command) (first (after-jobs)) :tick)
                     :text (format nil "-----BEGIN PGP MESSAGE-----~%hQ~%-----END PGP MESSAGE-----~%"))
           (false (tuatara.io:buffer-plaintext-p (tuatara.buffer:find-buffer "*scratch*")) "~a" command))
      (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'ran))
    (false ran)
    (unwind-protect
         (run-keys (list (lambda () (setf (tuatara.buffer:buffer-read-only-p (tuatara.buffer:find-buffer "*scratch*"))
                                          t))
                         (typed "hex-mode") (typed "hex-set-byte") "4 1 RET")
                   :text "abc")
      (sb-int:unencapsulate 'tuatara.command:read-string 'asked))
    (false asked)))

(define-test (encrypted region-kept-when-gpg-gives-nothing)
  ;; gpg ending well with no output, or without saying it finished encrypting, leaves the selection as it was
  (dolist (output (list (make-array 0 :element-type '(unsigned-byte 8))
                        (make-array 3 :element-type '(unsigned-byte 8) :initial-element 65)))
    (sb-int:encapsulate 'tuatara.defaults::choose-encryption 'chosen
                        (lambda (function what encryption then &rest keys)
                          (declare (ignore function what encryption keys))
                          (funcall then (list :symmetric t))))
    (sb-int:encapsulate 'tuatara.defaults::gpg-passphrase-for 'none
                        (lambda (function &rest arguments) (declare (ignore function arguments)) nil))
    (sb-int:encapsulate 'tuatara.defaults::gpg-run 'nothing
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (values (copy-seq output) '() t "")))
    (unwind-protect
         (multiple-value-bind (f editor)
             (run-keys (list* "C-x h" (typed "gpg-encrypt-region") (after-jobs)) :text "secret line" :width 100)
           (is string= "secret line" (session-text editor))
           (true (tuatara.frontend.fake:fake-frame-showing f "Not encrypted")))
      (sb-int:unencapsulate 'tuatara.defaults::choose-encryption 'chosen)
      (sb-int:unencapsulate 'tuatara.defaults::gpg-passphrase-for 'none)
      (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'nothing))))

(define-test (encrypted block-found-without-copying-the-text)
  ;; the block near point is found in a time that does not grow with the rest of the buffer
  (flet ((seconds (size)
           (let* ((block (format nil "-----BEGIN PGP MESSAGE-----~%x~%-----END PGP MESSAGE-----~%"))
                  (buffer (tuatara.buffer:make-buffer "armoured-in-a-log"
                                                      :text (concatenate 'string block
                                                                         (make-string size :initial-element #\a))))
                  (start (monotonic-seconds)))
             (unwind-protect
                  (progn (dotimes (k 4) (tuatara.defaults::armoured-block (tuatara.buffer:buffer-text buffer) "MESSAGE" 0))
                         (- (monotonic-seconds) start))
               (tuatara.buffer:kill-buffer buffer)))))
    (let ((small (seconds (* 1024 1024))) (large (seconds (* 32 1024 1024))))
      (true (< large (+ 0.2 (* 4 small))) "1 MB in ~,3f s, 32 MB in ~,3f s" small large))))

(define-test (encrypted in-rimu)
  ;; : e on a file of a list asks how to encrypt it; : v on one says what its signature is
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-rimu-tree (dir)
        (gpg-test-key)
        (let ((f (rimu-session dir (format nil "g f ~a RET : e" (rimu-typed "text.txt")) :width 120)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Encrypt text.txt to")))
        (let ((f (rimu-session dir (format nil "g f ~a RET : v" (rimu-typed "text.txt")) :width 160)))
          (true (tuatara.frontend.fake:fake-frame-showing f "text.txt: No signature checked")))
        (rimu-forget))))

(define-test (encrypted loopback-warned)
  ;; the minibuffer asking for gpg's loopback: the risks said in a window above it, gone once it has asked
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((file (gpg-test-file (merge-pathnames "w.txt.gpg" dir) "warned" :passphrase "w pass"))
              (tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (multiple-value-bind (f editor)
              (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "w SPC p a s s"
                                       (list :wait 0.2) "RET" (list :until (lambda () (not (decrypting-p)))))
                                 :height 40)
            (true (tuatara.frontend.fake:fake-frame-showing f "Warning: this passphrase goes through Tuatara"))
            (true (tuatara.frontend.fake:fake-frame-showing f "the garbage collector may have copied it"))
            (true (tuatara.frontend.fake:fake-frame-showing f "you chose it (*gpg-passphrase-from* :minibuffer)"))
            (false (tuatara.buffer:find-buffer "*Question*"))
            (is = 1 (length (tuatara.command:editor-windows editor)))
            (let ((buffer (tuatara.buffer:find-buffer "w.txt.gpg")))
              (true (and buffer (search "warned" (tuatara.buffer:buffer-string buffer))))
              (when buffer (tuatara.buffer:kill-buffer buffer))))
          ;; turned off: the question alone
          (let ((tuatara-user:*gpg-loopback-warning* nil))
            (multiple-value-bind (f editor)
                (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "w SPC p a s s"
                                         (list :wait 0.2) "RET" (list :until (lambda () (not (decrypting-p)))))
                                   :height 40)
              (declare (ignore editor))
              (true (tuatara.frontend.fake:fake-frame-showing f "Passphrase for w.txt.gpg: "))
              (false (tuatara.frontend.fake:fake-frame-showing f "Warning: this passphrase goes through Tuatara"))
              (let ((buffer (tuatara.buffer:find-buffer "w.txt.gpg")))
                (true (and buffer (search "warned" (tuatara.buffer:buffer-string buffer))))
                (when buffer (tuatara.buffer:kill-buffer buffer)))))))))

(define-test (encrypted bounded-output)
  ;; a small file that decompresses to far more than it could hold is stopped, not read whole
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (let* ((stored (tuatara.defaults::gpg-run (list "--store" "--compress-algo" "zlib" "--output" "-")
                                                :input (make-array (* 4 1024 1024)
                                                                   :element-type '(unsigned-byte 8)
                                                                   :initial-element 0)
                                                :asker :agent))
             (tuatara.defaults::*gpg-least-output-limit* (* 1024 1024)))
        (true (< (length stored) (* 64 1024)))
        (multiple-value-bind (output statuses ok said)
            (tuatara.defaults::gpg-run (list "--decrypt" "--output" "-") :input stored :asker :agent)
          (declare (ignore statuses said))
          (false ok)
          (true (< (length output) (* 2 1024 1024)))))))

(define-test (encrypted safe-directories-never-decrypt)
  ;; a .gpg file in one of *untrusted-directories*, opened however, shows its encrypted octets: nothing is decrypted
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((file (gpg-test-file (merge-pathnames "evidence.txt.gpg" dir) "kept closed" :passphrase "e pass"))
              (tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*untrusted-directories* (list (namestring dir)))
              (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) (list :wait 0.3)))
          (let ((buffer (tuatara.buffer:find-buffer "evidence.txt.gpg")))
            (true buffer)
            (when buffer
              (true (tuatara.io:safe-visit-p buffer))
              (false (search "kept closed" (tuatara.buffer:buffer-string buffer)))
              (tuatara.buffer:kill-buffer buffer)))))))

(define-test (encrypted keys-asked-in-the-minibuffer)
  ;; how to encrypt is asked in the minibuffer, several at once: no buffer is left behind, C-g does nothing
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((plain (namestring (merge-pathnames "list.txt" dir)))
              (tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (gpg-test-key)
          (alexandria:write-string-into-file "words" plain)
          (auto-save-session (list (format nil
                                           "M-x g p g - e n c r y p t - f i l e RET C-a C-k ~a C-j"
                                           (rimu-typed plain)) (list :until (lambda () (asking-p "Encrypt"))) "C-g"))
          (false (tuatara.buffer:find-buffer "*Encryption keys*"))
          (false (probe-file (concatenate 'string plain ".gpg")))
          ;; a passphrase and the key together
          (auto-save-session (list (format nil
                                           "M-x g p g - e n c r y p t - f i l e RET C-a C-k ~a C-j"
                                           (rimu-typed plain)) (list :until (lambda () (asking-p "Encrypt")))
                                   "C-n TAB , SPC C-n RET RET" "b o t h RET b o t h RET"
                                   (list :until
                                         (lambda () (not (some #'tuatara.defaults::gpg-job-p tuatara.runtime:*jobs*))))
                                   "n RET")
                             :width 140)
          (false (tuatara.buffer:find-buffer "*Encryption keys*"))
          (is string= "words" (gpg-test-plain (concatenate 'string plain ".gpg") :passphrase "both"))
          ;; to the key too
          (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
            (true (getf (nth-value 1 (tuatara.defaults::gpg-decrypt (alexandria:read-file-into-byte-vector (concatenate 'string plain ".gpg"))
                                                                     :passphrase (copy-seq "both")))
                        :keys)))))))

(define-test (encrypted octets-and-wiping)
  ;; every octet value goes through gpg and back as it was; text decrypted for a buffer killed meanwhile is wiped
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (let* ((all (coerce (loop for i below 512 collect (mod i 256)) '(simple-array (unsigned-byte 8) (*))))
             (stored (tuatara.defaults::gpg-run (list "--store" "--output" "-") :input all :asker :agent)))
        (true (plusp (length stored)))
        (is equalp all (tuatara.defaults::gpg-run (list "--decrypt" "--output" "-") :input stored :asker :agent))
        (let ((buffer (tuatara.buffer:make-buffer "gone.txt.gpg"))
              (text (tuatara.text:string-octets "secret words")))
          (tuatara.buffer:kill-buffer buffer)
          (tuatara.defaults::decrypted-in buffer "/nowhere/gone.txt.gpg" text (list :keys '()) nil)
          (true (every #'zerop text))))))

(define-test (encrypted files-given-in-blocks)
  ;; a file given to gpg goes through its pipe a block at a time, never read whole into memory
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((file (namestring (merge-pathnames "large.bin" dir)))
              (size (* 32 1024 1024)))
          (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
            (let ((block (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 7)))
              (dotimes (i (/ size 65536)) (write-sequence block out))))
          (let ((consed (loop repeat 3
                              minimize (let ((before (bytes-consed)))
                                         (multiple-value-bind (output statuses ok)
                                             (tuatara.defaults::gpg-run (list "--print-md" "SHA256")
                                                                        :input-path file
                                                                        :asker :agent)
                                           (declare (ignore statuses))
                                           (true ok)
                                           (true (plusp (length output))))
                                         (- (bytes-consed) before)))))
            (true (< consed (/ size 4)) "~:d octets made for a file of ~:d" consed size))))))

(define-test (encrypted secrets-kept-from-the-debug-log)
  ;; an error inside a decrypt with a passphrase: the debug log says that it failed, never the
  ;; passphrase or the text, in its words or in the calls under way; nor does a job on such a text
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((file (gpg-test-file (merge-pathnames "secret.txt.gpg" dir)
                                    "plain kiwi words"
                                    :passphrase "kea secret pass"))
               (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (octets (alexandria:read-file-into-byte-vector file)))
          (flet ((reported ()
                   (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                         while report collect (princ-to-string (fourth report)))))
            (drain-debug-reports)
            (tuatara.runtime:set-debug t)
            (sb-int:encapsulate 'tuatara.defaults::gpg-status-p 'test-failing
                                (lambda (function &rest arguments)
                                  (declare (ignore function arguments))
                                  (error 'type-error
                                         :datum "kea secret pass plain kiwi words"
                                         :expected-type 'integer)))
            (unwind-protect
                 (progn
                   (false (ignore-errors
                           (tuatara.runtime:reporting-errors ("decrypting in a test")
                             (tuatara.defaults::decrypt-naming-keys octets :passphrase (copy-seq "kea secret pass")))))
                   (let ((texts (reported)))
                     (true (find-if (lambda (text) (search "decrypting in a test failed: a type-error" text)) texts)
                           "~s" texts)
                     (false (find-if (lambda (text) (or (search "kea secret" text) (search "kiwi" text))) texts)
                            "~s" texts)))
              (sb-int:unencapsulate 'tuatara.defaults::gpg-status-p 'test-failing))
            ;; a job on a buffer whose text is secret
            (let ((buffer (tuatara.buffer:make-buffer "*secret test*")))
              (setf (tuatara.io:buffer-plaintext-p buffer) t)
              (unwind-protect
                   (let ((job (tuatara.defaults::make-decrypt-job buffer "/tmp/x.txt.gpg" nil)))
                     (tuatara.runtime:start-job-thread job (lambda (job) (declare (ignore job))
                                                             (error "plain kiwi words")))
                     (loop repeat 500 while (tuatara.runtime:job-running-p job) do (sleep 0.01))
                     (let ((texts (reported)))
                       (true (find-if (lambda (text) (search "failed" text)) texts) "~s" texts)
                       (false (find-if (lambda (text) (search "kiwi" text)) texts) "~s" texts)))
                (tuatara.buffer:kill-buffer buffer)))
            ;; a decrypt job prints by its file's name alone
            (let ((job (tuatara.defaults::make-decrypt-job nil "/tmp/x.txt.gpg" "kea secret pass")))
              (false (search "kea" (prin1-to-string job))))
            (drain-debug-reports))))))

(define-test (encrypted decrypted-buffer-failures-kept-secret)
  ;; failures while a decrypted Org text is worked on away from the editor's thread (its outline),
  ;; taken in, and drawn (a header line, in a window not selected): said in the debug log by their
  ;; kind alone, never with the text or the calls under way
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (gpg-test-file (merge-pathnames "kiwi.org.gpg" dir)
                                    (format nil "* Heading~%plain kiwi words~%")
                                    :key key))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (kiwi (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error 'type-error :datum "plain kiwi words" :expected-type 'integer))))
          (drain-debug-reports)
          (clrhash tuatara.runtime::*error-report-places*)
          ;; debug mode on in the editors the test starts
          (setf tuatara-user:*debug-mode* t)
          (tuatara.runtime:set-debug t)
          (sb-int:encapsulate 'tuatara.defaults::outline-entries 'test-failing (lambda (f &rest a) (apply kiwi f a)))
          (sb-int:encapsulate 'tuatara.defaults::decrypted-in 'test-failing
                              (lambda (f &rest arguments) (apply f arguments) (funcall kiwi)))
          (unwind-protect
               (progn
                 (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                          (list :until (lambda () (not (decrypting-p))))
                                          (list :wait 0.2)
                                          "M-g o" (list :wait 0.5) "C-g"
                                          (list :wait 0.2)))
                 (let ((buffer (tuatara.buffer:find-buffer "kiwi.org.gpg")))
                   (true buffer)
                   (when buffer
                     (setf (tuatara.display:buffer-header-line buffer) (lambda (window) (declare (ignore window))
                                                                          (funcall kiwi)))
                     ;; drawn in the window not selected
                     (auto-save-session (list "C-x 2 C-x o" (format nil "C-x b ~a RET" (rimu-typed "kiwi.org.gpg"))
                                              "C-x o" (list :wait 0.3) "C-n" (list :wait 0.2)))
                     (tuatara.buffer:kill-buffer buffer)))
                 ;; the editor shows its reports in *Debug* as they come: read from the debug log
                 (let ((texts (list (if (probe-file *test-debug-log*)
                                        (alexandria:read-file-into-string *test-debug-log*)
                                        ""))))
                   (true (find-if (lambda (text) (search "finding the headings failed: a type-error" text)) texts)
                         "~s" texts)
                   (true (find-if (lambda (text) (search "was left out: a type-error" text)) texts)
                         "~s" texts)
                   (false (find-if (lambda (text) (search "kiwi words" text)) texts) "~s" texts)
                   ;; no calls under way after either
                   (dolist (said '("finding the headings failed" "was left out: a type-error"))
                     (let* ((text (first texts)) (at (search said text))
                            (next (and at (position #\Newline text :start at))))
                       (false (and next
                                   (search (format nil
                                                   "~%    (") text :start2 next :end2 (min (length text) (+ next 6))))
                              "~a: ~s" said text)))))
            (sb-int:unencapsulate 'tuatara.defaults::outline-entries 'test-failing)
            (sb-int:unencapsulate 'tuatara.defaults::decrypted-in 'test-failing)
            (drain-debug-reports))))))

(define-test (encrypted secret-kept-from-what-is-said-and-kept)
  ;; with a decrypted Org text: a window that cannot be drawn, a command failing with
  ;; *Backtrace* asked for, its parse failing and a job on it failing say the kind of failure
  ;; alone, on the screen, in *Backtrace*, the debug log and the job's words; and what is said
  ;; meanwhile is not kept in *Messages*
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (gpg-test-file (merge-pathnames "kea.org.gpg" dir)
                                    (format nil "* Heading~%plain kiwi words~%")
                                    :key key))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (tuatara.command:*backtrace-on-error* t)
               (kiwi (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error 'type-error :datum "plain kiwi words" :expected-type 'integer)))
               (drawn-wrong nil))
          (drain-debug-reports)
          (clrhash tuatara.runtime::*error-report-places*)
          (setf tuatara-user:*debug-mode* t)
          (tuatara.runtime:set-debug t)
          (setf (gethash 'secret-test-failing tuatara.command::*commands*) (lambda () (funcall kiwi)))
          (sb-int:encapsulate 'tuatara.defaults::org-parse 'test-failing (lambda (f &rest a) (apply kiwi f a)))
          (sb-int:encapsulate 'tuatara.command::window-pieces 'test-failing
                              (lambda (f editor window &rest more)
                                (if (and drawn-wrong
                                         (tuatara.io:buffer-plaintext-p (tuatara.display:window-buffer window)))
                                    (funcall kiwi)
                                    (apply f editor window more))))
          (unwind-protect
               (multiple-value-bind (f editor)
                   (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                            (list :until (lambda () (not (decrypting-p))))
                                            (list :wait 0.3)
                                            "M-x s e c r e t - t e s t - f a i l i n g RET" (list :wait 0.2)
                                            "C-x o" (list :wait 0.1)))
                 (declare (ignore editor))
                 (let ((buffer (tuatara.buffer:find-buffer "kea.org.gpg"))
                       (backtrace (tuatara.buffer:find-buffer "*Backtrace*")))
                   (true buffer)
                   (true backtrace)
                   (when backtrace
                     (let ((text (tuatara.buffer:buffer-string backtrace)))
                       (true (search "a type-error" text) "~a" text)
                       (false (search "kiwi words" text) "~a" text)))
                   (true (tuatara.frontend.fake:fake-frame-showing f "a type-error"))
                   (false (tuatara.frontend.fake:fake-frame-showing f "kiwi words"))
                   ;; a job on it failing: its words for the person say the kind alone
                   (when buffer
                     (let ((job (tuatara.defaults::make-decrypt-job buffer "/tmp/x.txt.gpg" nil)))
                       (tuatara.runtime:start-job-thread job (lambda (job) (declare (ignore job)) (funcall kiwi)))
                       (loop repeat 500 while (tuatara.runtime:job-running-p job) do (sleep 0.01))
                       (false (search "kiwi" (tuatara.runtime:job-ending-words job)))
                       (true (search "a type-error" (tuatara.runtime:job-ending-words job)))))
                   ;; drawn: the window that cannot be shown says the kind alone
                   (setf drawn-wrong t)
                   (when buffer
                     (multiple-value-bind (f2 editor2)
                         (auto-save-session (list (format nil "C-x b ~a RET" (rimu-typed "kea.org.gpg"))
                                                  (list :wait 0.2)))
                       (declare (ignore editor2))
                       (true (tuatara.frontend.fake:fake-frame-showing f2 "This window cannot be shown: a type-error"))
                       (false (tuatara.frontend.fake:fake-frame-showing f2 "kiwi words"))))
                   (setf drawn-wrong nil)
                   (let ((messages (tuatara.buffer:find-buffer "*Messages*")))
                     (when messages
                       (false (search "kiwi words" (tuatara.buffer:buffer-string messages)))))
                   (let ((log (if (probe-file *test-debug-log*) (alexandria:read-file-into-string *test-debug-log*)
                                "")))
                     (true (search "a type-error" log))
                     (false (search "kiwi words" log) "~a" log))
                   (when buffer (tuatara.buffer:kill-buffer buffer))))
            (sb-int:unencapsulate 'tuatara.defaults::org-parse 'test-failing)
            (sb-int:unencapsulate 'tuatara.command::window-pieces 'test-failing)
            (remhash 'secret-test-failing tuatara.command::*commands*)
            (drain-debug-reports))))))

(defun fake-gpg (dir &key (name "gpg") knows)
  "A program in DIR standing in for gpg, or for another program of GnuPG's by
NAME, by its full path: it writes the arguments it was given, a line each,
to DIR's arguments, and its environment to DIR's environment; asked for the
options it knows (--dump-options), it lists KNOWS, a line each, and does
nothing more."
  (let ((program (namestring (merge-pathnames name dir))))
    (put-program program (format nil "#!/bin/sh~%if [ \"$1\" = --dump-options ]; then~%~{  echo '~a'~%~}  exit 0~%fi~%~
                                      printf '%s\\n' \"$@\" > '~aarguments'~%env > '~aenvironment'~%"
                                 knows (namestring dir) (namestring dir)))
    program))

(define-test (encrypted gpg-found-only-in-system-directories)
  ;; a gpg in a directory of the PATH that is no system directory of programs is not the one run
  (with-test-directory (dir)
    (fake-gpg dir)
    (with-environment-variable ("PATH" (format nil "~a:~a" (string-right-trim "/" (namestring dir))
                                               (or (sb-posix:getenv "PATH") "/usr/bin")))
      (let ((tuatara.defaults::*gpg-program* "gpg"))
        (false (search (namestring dir) (or (tuatara.defaults::gpg-path) "")))))))

(define-test (encrypted signatures-each-said)
  ;; every signature in turn, when it was made, and never "Good" with one that fails or gpg failing
  (let* ((fingerprint "D647C771761F736B31ED8A2E42C0A0291C34DD19")
         (good (list "NEWSIG ana@example.org" "GOODSIG 42C0A0291C34DD19 Ana Kowhai <ana@example.org>"
                     (format nil "VALIDSIG ~a 2026-11-20 1795651200 0 4 0 22 10 01 ~a" fingerprint fingerprint)
                     "TRUST_FULLY 0 pgp"))
         (bad '("NEWSIG" "BADSIG 1C34DD1942C0A029 Bo Tawa <bo@example.org>"))
         (signatures (tuatara.defaults::gpg-signatures (append good bad))))
    (is equal '(:good :bad) (mapcar (lambda (s) (getf s :status)) signatures))
    (is eq :fully (getf (first signatures) :trust))
    (is string= "Bo Tawa <bo@example.org>" (getf (second signatures) :name))
    (let ((words (tuatara.defaults::signature-words (append good bad) "" nil)))
      (true (uiop:string-prefix-p "2 signatures: good signature by Ana Kowhai" words) "~a" words)
      (true (search "; BAD signature by Bo Tawa" words) "~a" words))
    (let ((words (tuatara.defaults::signature-words good "" t)))
      (true (uiop:string-prefix-p "Good signature by Ana Kowhai" words) "~a" words)
      (true (search (format nil ", made ~a," (tuatara.dates:time-words (+ 1795651200 tuatara.dates:+unix-epoch+)))
                    words)
            "~a" words)
      (true (search "by a key trusted fully" words) "~a" words))
    (let ((words (tuatara.defaults::signature-words good "gpg: invalid packet" nil)))
      (true (uiop:string-prefix-p "Not verified, gpg failed (gpg: invalid packet)" words) "~a" words))
    ;; a signature gpg began on and said nothing more of is no good one
    (is equal '(:good :error)
        (mapcar (lambda (s) (getf s :status)) (tuatara.defaults::gpg-signatures (append good '("NEWSIG")))))))

(define-test (encrypted signature-failing-wins)
  ;; gpg, standing in, finds the first signature good, the second bad, and ends with 1: no "Good" is said
  (with-test-directory (dir)
    (let ((program (namestring (merge-pathnames "gpg" dir)))
          (post (namestring (merge-pathnames "post-signed-twice.asc" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (put-program program (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%fd=~%while [ $# -gt 0 ]; do~%  ~
                                          [ \"$1\" = --status-fd ] && fd=$2~%  shift~%done~%cat > /dev/null~%~
                                          printf '%s\\n' '[GNUPG:] NEWSIG' ~
                                          '[GNUPG:] GOODSIG 42C0A0291C34DD19 Ana Kowhai' ~
                                          '[GNUPG:] NEWSIG' '[GNUPG:] BADSIG 1C34DD1942C0A029 Bo Tawa' > /dev/fd/$fd~%~
                                          exit 1~%"))
      (put-file post "text")
      ;; set, not bound, for the job's thread to see it
      (let ((before tuatara.defaults::*gpg-program*))
        (setf tuatara.defaults::*gpg-program* program)
        (unwind-protect
             (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed post))
                                      (format nil "M-x ~a RET" (key-string "gpg-verify-file"))
                                      (list :until (lambda () (search "post-signed-twice.asc: " (messages-text))))))
          (setf tuatara.defaults::*gpg-program* before)))
      (let* ((text (messages-text))
             (said (subseq text (search "post-signed-twice.asc: " text))))
        (false (search "Good" said :end2 (or (position #\Newline said) (length said))) "~a" said)
        (true (search "2 signatures: good signature by Ana Kowhai" said) "~a" said)
        (true (search "BAD signature by Bo Tawa" said) "~a" said))
      (let ((buffer (tuatara.buffer:find-buffer "post-signed-twice.asc")))
        (when buffer (tuatara.buffer:kill-buffer buffer))))))

(define-test (encrypted signed-block-then-forged-block)
  ;; a block truly signed, then a second whose text was changed: gpg stops with an error, said before any signature
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (post (namestring (merge-pathnames "post-forged.asc" dir)))
               (tuatara.defaults::*modal-editing* nil)
               (tuatara-user:*gpg-passphrase-from* :minibuffer))
          (flet ((signed (text)
                   (tuatara.text:octets-string
                    (tuatara.defaults::gpg-run (list "--clearsign" "--local-user" key)
                                               :input (tuatara.text:string-octets text) :passphrase ""))))
            (let ((forged (signed (format nil "the second claim~%"))))
              (put-file post (concatenate 'string (signed (format nil "the first claim~%"))
                                          (cl-ppcre:regex-replace "second" forged "forged")))))
          (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed post))
                                   (format nil "M-x ~a RET" (key-string "gpg-verify-file"))
                                   (list :until (lambda () (search "post-forged.asc: " (messages-text))))))
          (let* ((text (messages-text))
                 (said (subseq text (search "post-forged.asc: " text))))
            (true (uiop:string-prefix-p "post-forged.asc: Not verified, gpg failed" said) "~a" said)
            (true (search "good signature by Kea Taranaki" said) "~a" said))
          (let ((buffer (tuatara.buffer:find-buffer "post-forged.asc")))
            (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (encrypted clipboard-copy-kept-secret)
  ;; text killed in a decrypted buffer is handed to the system clipboard with the secret at hand, from any
  ;; buffer; other text is not
  (let ((seen '())
        (buffer nil)
        (tuatara.defaults::*modal-editing* nil))
    (sb-int:encapsulate 'tuatara.frontend:frontend-set-clipboard 'test-secret
                        (lambda (function frontend text)
                          (push (cons text tuatara.runtime:*secret-at-hand*) seen)
                          (funcall function frontend text)))
    (unwind-protect
         (auto-save-session (list "C-x b s e c r e t - c o p y RET"
                                  (list :until (lambda ()
                                                 (setf buffer (tuatara:current-buffer)
                                                       (tuatara.io:buffer-plaintext-p buffer) t)))
                                  "k o r o r a C-a C-k" "C-x b p l a i n - c o p y RET"
                                  "M-x g p g - c o p y - t o - c l i p b o a r d RET" "t u i C-a C-k"
                                  "M-x g p g - c o p y - t o - c l i p b o a r d RET"))
      (sb-int:unencapsulate 'tuatara.frontend:frontend-set-clipboard 'test-secret)
      (when buffer (tuatara.buffer:kill-buffer buffer))
      (let ((plain (tuatara.buffer:find-buffer "plain-copy"))) (when plain (tuatara.buffer:kill-buffer plain))))
    (is eq t (cdr (assoc "korora" seen :test #'equal)) "~s" seen)
    (false (cdr (assoc "tui" seen :test #'equal)) "~s" seen)))

(define-test (encrypted gpg-run-kept-to-itself)
  ;; gpg runs with the environment it needs alone, the system's PATH, and nothing fetched or shown by a program
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program* (fake-gpg dir)))
      (with-environment-variable ("TUATARA_TEST_CANARY" "kea")
        (tuatara.defaults::gpg-run (list "--list-keys") :asker :agent))
      (let ((arguments (uiop:read-file-lines (merge-pathnames "arguments" dir)))
            (environment (uiop:read-file-lines (merge-pathnames "environment" dir))))
        (dolist (option '("--disable-dirmngr" "--no-auto-key-retrieve" "--no-auto-key-locate"))
          (true (member option arguments :test #'string=) "~a" option))
        (is = 2 (count "no-show-photos" arguments :test #'string=))
        (true (member (format nil "PATH=~a" tuatara.io:*sandbox-path*) environment :test #'string=))
        (true (find-if (lambda (line) (uiop:string-prefix-p "GNUPGHOME=" line)) environment))
        (false (find-if (lambda (line) (search "TUATARA_TEST_CANARY" line)) environment))))))

(define-test (encrypted gpg-home-of-yours-alone)
  ;; GnuPG's directory, where gpg reads options that can run programs, is used only when no one else may write in it
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program* (fake-gpg dir))
          (open (merge-pathnames "open/" dir)))
      (ensure-directories-exist open)
      (sb-posix:chmod (namestring open) #o777)
      (dolist (home (list (namestring open) "gnupg"))
        (with-environment-variable ("GNUPGHOME" home)
          (let ((words (handler-case (progn (tuatara.defaults::gpg-run (list "--list-keys") :asker :agent) nil)
                         (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
            (true (search "GNUPGHOME" (or words "")) "~a: ~a" home words))))
      (false (probe-file (merge-pathnames "arguments" dir)) "gpg never ran"))))

(defun gpg-refusal ()
  "What gpg's refusal to run says, or NIL when it runs."
  (handler-case (progn (tuatara.defaults::gpg-run (list "--list-keys") :asker :agent) nil)
    (tuatara.runtime:refusal (condition) (princ-to-string condition))))

(define-test (encrypted gpg-home-directories-on-the-way)
  ;; GnuPG's directory is no link, and no directory on the way to it may be written in by others, but for a sticky one
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program* (fake-gpg dir)))
      (flet ((make-dir (name &optional (mode #o700))
               (let ((path (namestring (merge-pathnames name dir))))
                 (ensure-directories-exist path)
                 (sb-posix:chmod path mode)
                 path))
             (link (name target)
               (sb-posix:symlink (string-right-trim "/" target) (namestring (merge-pathnames name dir)))))
        (let ((home (make-dir "home/")))
          (make-dir "open/" #o777) (make-dir "open/home/")
          (make-dir "group/" #o770) (make-dir "group/home/")
          (make-dir "sticky/" #o1777) (make-dir "sticky/home/")
          (link "home-link" home)
          (link "way" (namestring dir))
          (link "open-way" (namestring (merge-pathnames "open/" dir)))
          (dolist (case `((,home nil) (,(namestring (merge-pathnames "home-link" dir)) "a link")
                          (,(make-dir "open/home/") "may be used by others")
                          (,(make-dir "group/home/") "may be used by others")
                          (,(make-dir "sticky/home/") nil) (,(format nil "~away/home" dir) nil)
                          (,(format nil "~aopen-way/home" dir) "may be used by others")))
            (destructuring-bind (gnupg-home words) case
              (with-environment-variable ("GNUPGHOME" gnupg-home)
                (let ((said (gpg-refusal)))
                  (if words
                      (true (search words (or said "")) "~a: ~a" gnupg-home said)
                      (false said "~a" gnupg-home))))))
          ;; with no GNUPGHOME, ~/.gnupg is held to the same, and your home while it is not made yet
          (make-dir "open/me/.gnupg/") (make-dir "linked/") (link "linked/.gnupg" home) (make-dir "bare/")
          (make-dir "mine/.gnupg/")
          (with-environment-variable ("GNUPGHOME" nil)
            (dolist (case '(("open/me/" "may be used by others") ("linked/" "a link") ("bare/" nil) ("mine/" nil)))
              (destructuring-bind (name words) case
                (with-environment-variable ("HOME" (namestring (merge-pathnames name dir)))
                  (let ((said (gpg-refusal)))
                    (if words
                        (true (search words (or said "")) "~a: ~a" name said)
                        (false said "~a" name))))))))))))

(define-test (encrypted gpg-newer-options-where-known)
  ;; --no-auto-key-import is given to a gpg that lists it, and not to an older one, which would refuse to run
  (dolist (knows '(t nil))
    (with-test-directory (dir)
      (let ((tuatara.defaults::*gpg-program* (fake-gpg dir :knows (and knows '("--no-auto-key-import")))))
        (tuatara.defaults::gpg-run (list "--list-keys") :asker :agent)
        (is eq knows (and (member "--no-auto-key-import" (uiop:read-file-lines (merge-pathnames "arguments" dir))
                                  :test #'string=)
                          t))))))

(define-test (encrypted keys-never-taken-from-signed-files)
  ;; with auto-key-import in gpg.conf, verifying a file signed with its key in it leaves the keyring as it was
  (with-test-directory (dir)
    (let ((signer (namestring (merge-pathnames "signer/" dir)))
          (home (namestring (merge-pathnames "home/" dir)))
          (signed nil))
      (dolist (directory (list signer home))
        (ensure-directories-exist directory)
        (sb-posix:chmod directory #o700))
      (put-file (merge-pathnames "gpg.conf" home) (format nil "auto-key-import~%"))
      (unwind-protect
           (progn
             (with-environment-variable ("GNUPGHOME" signer)
               (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
                 (tuatara.defaults::gpg-run (list "--quick-gen-key" "Moa Kaikoura <moa@example.org>" "default" "default"
                                                  "never")
                                            :passphrase "")
                 (setf signed (tuatara.defaults::gpg-run (list "--sign" "--include-key-block" "--output" "-")
                                                         :input (tuatara.text:string-octets "kea") :passphrase ""))))
             (true (plusp (length signed)))
             (with-environment-variable ("GNUPGHOME" home)
               (let ((statuses (nth-value 1 (tuatara.defaults::gpg-run (list "--verify" "--" "-") :input signed
                                                                                                    :asker :agent))))
                 (false (find-if (lambda (status) (uiop:string-prefix-p "GOODSIG" status)) statuses) "~a" statuses))
               (false (tuatara.defaults::gpg-keys :all t))))
        (dolist (directory (list signer home))
          (with-environment-variable ("GNUPGHOME" directory)
            (uiop:run-program (list (tuatara.defaults::gpgconf-path) "--kill" "all") :ignore-error-status t)))))))

(define-test (encrypted gpg-path-from-the-root)
  ;; a gpg named by a path not from the root is not looked for in the directory the editor is in
  (with-test-directory (dir)
    (fake-gpg dir)
    (let ((before (sb-posix:getcwd)))
      (sb-posix:chdir (namestring dir))
      (unwind-protect
           (dolist (name '("./gpg" "../gpg"))
             (let ((tuatara.defaults::*gpg-program* name))
               (false (tuatara.defaults::gpg-path) "~a" name)))
        (sb-posix:chdir before)))))

(define-test (encrypted keys-gpg-will-not-encrypt-to)
  (let ((said "gpg: C008B5A496AD5646: There is no assurance this key belongs to the named user"))
    (true (search "gpg --check-trustdb"
                  (tuatara.defaults::gpg-failure-words '("INV_RECP 10 C008B5A496AD5646" "FAILURE encrypt 53") said)))
    (true (search "C008B5A496AD5646 has expired"
                  (tuatara.defaults::gpg-failure-words '("INV_RECP 5 C008B5A496AD5646") said)))
    (true (search "no key ABCD"
                  (tuatara.defaults::gpg-failure-words '("INV_RECP 1 ABCD") "")))
    (is string= said (tuatara.defaults::gpg-failure-words '("FAILURE encrypt 53") said))))

(define-test (encrypted gpg-lock-kept-to-itself)
  ;; gpgconf is found beside gpg or in the system's directories only, and runs with gpg's environment, in the
  ;; background
  (with-test-directory (dir)
    (let ((gpgconf (fake-gpg dir :name "gpgconf")))
      (with-environment-variable ("PATH" (format nil "~a:~a" (string-right-trim "/" (namestring dir))
                                                 (or (sb-posix:getenv "PATH") "/usr/bin")))
        (let ((tuatara.defaults::*gpg-program* "gpg"))
          (false (search (namestring dir) (or (tuatara.defaults::gpgconf-path) "")))))
      (let ((tuatara.defaults::*gpg-program* (fake-gpg dir)))
        (is string= gpgconf (tuatara.defaults::gpgconf-path))
        (with-environment-variable ("TUATARA_TEST_CANARY" "kea")
          (let ((threads '()) (editor-thread nil))
            (sb-int:encapsulate 'tuatara.io:program-output 'thread
                                (lambda (function command &rest more)
                                  (when (equal (rest command) '("--reload" "gpg-agent"))
                                    (push sb-thread:*current-thread* threads))
                                  (apply function command more)))
            (unwind-protect
                 (let ((f (auto-save-session
                           (list (lambda () (setf editor-thread sb-thread:*current-thread*))
                                 "M-x g p g - l o c k RET"
                                 (list :until (lambda () (notany #'tuatara.defaults::gpg-job-p
                                                                 tuatara.runtime:*jobs*)))))))
                   (true (tuatara.frontend.fake:fake-frame-showing
                          f "gpg-agent has forgotten the passphrases it kept")))
              (sb-int:unencapsulate 'tuatara.io:program-output 'thread))
            (is = 1 (length threads))
            (false (member editor-thread threads))))
        (let ((environment (uiop:read-file-lines (merge-pathnames "environment" dir))))
          (is equal '("--reload" "gpg-agent") (uiop:read-file-lines (merge-pathnames "arguments" dir)))
          (true (member (format nil "PATH=~a" tuatara.io:*sandbox-path*) environment :test #'string=))
          (true (find-if (lambda (line) (uiop:string-prefix-p "GNUPGHOME=" line)) environment))
          (false (find-if (lambda (line) (search "TUATARA_TEST_CANARY" line)) environment)))
        ;; nor at all with a GNUPGHOME others may write in
        (delete-file (merge-pathnames "arguments" dir))
        (let ((open (namestring (merge-pathnames "open/" dir))))
          (ensure-directories-exist open)
          (sb-posix:chmod open #o777)
          (with-environment-variable ("GNUPGHOME" open)
            (run-keys "M-x g p g - l o c k RET"))
          (false (probe-file (merge-pathnames "arguments" dir)) "gpgconf never ran"))))))

(define-test (encrypted passphrase-taken-whatever-asks)
  ;; a passphrase given goes to gpg's loopback, which gpg would otherwise leave unread for its pinentry
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program* (fake-gpg dir)))
      (tuatara.defaults::gpg-run (list "--decrypt") :passphrase (copy-seq "kea pass") :asker :agent)
      (let ((arguments (uiop:read-file-lines (merge-pathnames "arguments" dir))))
        (is equal "loopback" (second (member "--pinentry-mode" arguments :test #'string=)))))))

(define-test (encrypted gpg-run-held-to-seconds)
  ;; a gpg that never answers (a keyring locked, an agent stuck) is stopped once its seconds are up
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%exec sleep 60~%")))
          (start (get-internal-real-time)))
      (let ((words (handler-case (progn (tuatara.defaults::gpg-run (list "--list-keys") :asker :agent :seconds 1) nil)
                     (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
        (true (search "no answer within 1 second:" (or words "")) "~a" words))
      ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
      (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))))))

(define-test (encrypted status-names-read-as-utf-8)
  ;; a signer's name gpg writes in UTF-8 on its status pipe is read as written, an octet not UTF-8 as ?
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%fd=~%~
                                      while [ $# -gt 0 ]; do [ \"$1\" = --status-fd ] && fd=$2; shift; done~%~
                                      printf '[GNUPG:] GOODSIG 42C0A0291C34DD19 \\303\\205sa Berg\\n~
                                      [GNUPG:] BADSIG 1C34DD1942C0A029 Bo \\377\\n' > /dev/fd/$fd~%"))))
      (let ((statuses (nth-value 1 (tuatara.defaults::gpg-run (list "--verify") :asker :agent :seconds 10))))
        (is equal '("GOODSIG 42C0A0291C34DD19 Åsa Berg" "BADSIG 1C34DD1942C0A029 Bo ?") statuses)))))

(define-test (encrypted placeholder-never-saved)
  ;; while an encrypted file's buffer shows only what stands in for its text, no save writes those words
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "kiwi.txt.gpg" dir)))
           (buffer (tuatara.buffer:make-buffer "kiwi.txt.gpg" :file path))
           (tuatara.runtime:*host* (make-instance 'tuatara.defaults::defaults-host)))
      (put-file path "encrypted octets")
      (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :keys '("42C0A0291C34DD19")))
      (tuatara.defaults::encrypted-placeholder buffer (format nil "kiwi.txt.gpg needs its passphrase.~%"))
      (flet ((refused (function)
               (handler-case (progn (funcall function) nil)
                 (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
        (is string= "kiwi.txt.gpg is not decrypted: nothing to save"
            (refused (lambda () (tuatara.io:host-save-transform tuatara.runtime:*host* buffer path))))
        (is string= "kiwi.txt.gpg is not decrypted: nothing to save"
            (refused (lambda () (tuatara.defaults::encryption-before-save buffer)))))
      (is string= "encrypted octets" (alexandria:read-file-into-string path))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (encrypted save-passphrase-let-go)
  ;; the passphrase a save's transform holds is wiped when the save stops before the text is encrypted
  (let* ((passphrase (copy-seq "kiwi passphrase"))
         (buffer (tuatara.buffer:make-buffer "kiwi.txt.gpg"))
         (tuatara.runtime:*host* (make-instance 'tuatara.defaults::defaults-host)))
    (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t))
    (sb-int:encapsulate 'tuatara.defaults::gpg-passphrase-for 'given (lambda (f &rest arguments)
                                                                     (declare (ignore f arguments))
                                                                     passphrase))
    (unwind-protect
         (let ((transform (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
                            (tuatara.io:host-save-transform tuatara.runtime:*host* buffer "/nowhere/kiwi.txt.gpg"))))
           (false (every (lambda (c) (char= c #\Nul)) passphrase))
           (funcall transform nil)
           (true (every (lambda (c) (char= c #\Nul)) passphrase)))
      (sb-int:unencapsulate 'tuatara.defaults::gpg-passphrase-for 'given)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (encrypted key-deletion-failure-said)
  ;; keys gpg would not delete are not said to be deleted
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%~
                                      echo 'gpg: key is in use' >&2~%exit 2~%"))))
      (multiple-value-bind (deleted why)
          (tuatara.defaults::delete-gpg-keys (list (list :id "ABCD" :name "Kea" :fingerprint "ABCD")
                                                   (list :id "EF01" :fingerprint "EF01"))
                                             (list nil))
        (is = 0 deleted)
        (true (search "Kea: gpg: key is in use" (or why "")) "~a" why)))))

(define-test (encrypted keys-named-without-fingerprint)
  ;; a key gpg listed no fingerprint for: named by its ID, never NIL; not deleted, gpg not run, and said why
  (is string= "EF01" (tuatara.defaults::gpg-key-name '(:id "EF01")))
  (is string= "D647" (tuatara.defaults::gpg-key-name '(:id "EF01" :fingerprint "D647")))
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program* (fake-gpg dir)))
      (multiple-value-bind (deleted why)
          (tuatara.defaults::delete-gpg-keys (list (list :id "EF01" :name "Tui")) (list nil))
        (is = 0 deleted)
        (is string= "Tui: gpg listed no fingerprint for it" why)
        (false (probe-file (merge-pathnames "arguments" dir)))))))

(define-test (encrypted keys-inserted-only-where-writable)
  ;; keys exported in the background are not put in a buffer made read-only meanwhile
  (let ((target (tuatara.buffer:make-buffer "keys-target")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-read-only-p target) t)
           (tuatara.defaults::insert-exported-keys target '((:id "EF01")) (tuatara.text:string-octets "KEY"))
           (is = 0 (tuatara.buffer:buffer-size target)))
      (tuatara.buffer:kill-buffer target))))

(define-test (encrypted signature-file-checked-as-it-is)
  ;; FILE.asc beside FILE is checked against it only when it is a detached signature: a signed message or a
  ;; key armoured under that name is checked by its own
  (with-test-directory (dir)
    (let ((data (namestring (merge-pathnames "notes" dir)))
          (asc (namestring (merge-pathnames "notes.asc" dir))))
      (put-file data "text")
      (put-file asc (format nil "-----BEGIN PGP MESSAGE-----~%~%owGbwMvMwCE~%-----END PGP MESSAGE-----~%"))
      (multiple-value-bind (signature signed) (tuatara.defaults::signature-to-verify asc)
        (is string= asc signature)
        (false signed))
      (put-file asc (format nil "-----BEGIN PGP SIGNATURE-----~%~%iQEz~%-----END PGP SIGNATURE-----~%"))
      (multiple-value-bind (signature signed) (tuatara.defaults::signature-to-verify asc)
        (is string= asc signature)
        (is string= data signed)))))

(define-test (encrypted decrypted-targets-never-shared)
  ;; two files decrypted to one name: the first alone is decrypted, the other left out and said
  (with-test-directory (dir)
    (let ((a (namestring (merge-pathnames "a.gpg" dir)))
          (b (namestring (merge-pathnames "a.asc" dir))))
      (is equal (list a) (tuatara.defaults::gpg-free-targets (list a b) #'tuatara.defaults::decrypted-name)))))

(define-test (encrypted symmetric-block-asks-its-passphrase)
  ;; a block made with a passphrase asks for that passphrase, not your key's
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (let* ((tuatara-user:*gpg-passphrase-from* :minibuffer)
             (cipher (tuatara.defaults::gpg-run (list "--armor" "--symmetric" "--output" "-")
                                                :input (tuatara.text:string-octets "kea") :passphrase "kea pass"))
             (asked nil))
        (sb-int:encapsulate 'tuatara.defaults::gpg-read-passphrase 'asked
                            (lambda (function prompt &rest more)
                              (declare (ignore function more))
                              (setf asked prompt)
                              nil))
        (unwind-protect (tuatara.defaults::gpg-message-passphrase cipher "the block")
          (sb-int:unencapsulate 'tuatara.defaults::gpg-read-passphrase 'asked))
        (is equal "Passphrase for the block: " asked))))

(define-test (encrypted keys-listed-in-the-background)
  ;; how to encrypt is asked once gpg has listed the keys, in the background: a gpg slow to list them
  ;; (a keyring locked, an agent stuck) never holds up the keys typed meanwhile
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%exec sleep 20~%")))
          (tuatara.defaults::*gpg-listing-seconds* 30)
          (tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*gpg-passphrase-from* :minibuffer)
          (start (get-internal-real-time)))
      (multiple-value-bind (f editor)
          (run-keys "C-x h M-x g p g - e n c r y p t - r e g i o n RET C-g C-e x y z" :text "abc")
        (declare (ignore f))
        (is string= "abcxyz" (session-text editor))
        (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))))))

(define-test (encrypted keys-asked-once-for-a-live-buffer)
  ;; how a buffer is encrypted is asked once at a time, and never once the buffer is killed while its
  ;; keys were listed
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%sleep 1~%")))
          (tuatara-user:*gpg-passphrase-from* :minibuffer)
          (buffer (tuatara.buffer:make-buffer "*keys asked test*"))
          (chosen nil))
      (flet ((listings ()
               (remove-if-not (lambda (job) (and (tuatara.defaults::gpg-job-p job)
                                                 (eq (tuatara.runtime:job-buffer job) buffer)))
                              tuatara.runtime:*jobs*)))
        (tuatara.defaults::choose-encryption "it" '() (lambda (e) (setf chosen e)) :buffer buffer)
        (true (tuatara.defaults::choosing-encryption-p buffer))
        (tuatara.defaults::choose-encryption "it" '() (lambda (e) (setf chosen e)) :buffer buffer)
        (is = 1 (length (listings)))
        (let ((job (first (listings))))
          (tuatara.buffer:kill-buffer buffer)
          (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
          (when (eq (tuatara.runtime:job-status job) :done)
            (tuatara.runtime:job-take-in job))
          (false chosen)
          (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*)))))))

(defmacro with-gpg-run-giving ((output &rest values) &body body)
  "Run BODY with GPG-RUN giving back OUTPUT, octets, and VALUES (its status lines, whether it ended well,
what it said) without running gpg."
  `(progn
     (sb-int:encapsulate 'tuatara.defaults::gpg-run 'given
                         (lambda (function &rest arguments)
                           (declare (ignore function arguments))
                           (values ,output ,@values)))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'given))))

(define-test (encrypted failed-decryption-wiped)
  ;; what gpg gave before it failed may be part of the plaintext: it is wiped, not left for the collector
  (let ((given (tuatara.text:string-octets "half of the secret")))
    (with-gpg-run-giving (given (list "DECRYPTION_FAILED") nil "decryption failed")
      (multiple-value-bind (text info) (tuatara.defaults::gpg-decrypt (tuatara.text:string-octets "cipher"))
        (false text)
        (true (getf info :error))))
    (true (every #'zerop given))))

(define-test (encrypted input-wiped-once-gpg-has-it)
  ;; the octets handed to gpg (a selection to encrypt) are wiped once it has them, whether or not the job
  ;; is taken in; what a job stopped or failed gave is wiped when it is taken in, and AFTER then hears of it
  (let ((buffer (tuatara.buffer:make-buffer "*gpg input test*"))
        (plain (tuatara.text:string-octets "the selection"))
        (heard :nothing))
    (unwind-protect
         (with-gpg-run-giving ((tuatara.text:string-octets "cipher") '() t "")
           (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
             (let ((job (tuatara.defaults::run-gpg-work "encrypting the test" '() (lambda (&rest values) values)
                                                        :input plain :buffer buffer)))
               (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
               (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
               (true (every #'zerop plain)))))
      (tuatara.buffer:kill-buffer buffer))
    (let* ((given (tuatara.text:string-octets "part of a decryption"))
           (job (tuatara.defaults::make-gpg-job nil "decrypting the test" (lambda (&rest values) values) t
                                                (lambda (done) (setf heard done)))))
      (setf (tuatara.defaults::gpg-job-results job) (list given '() nil "")
            (tuatara.runtime:job-status job) :stopped)
      (tuatara.runtime:job-take-in job)
      (true (every #'zerop given))
      (false heard))))

(define-test (encrypted passphrase-pipe-closed-on-failure)
  ;; a passphrase pipe whose write fails leaves no descriptor open behind it
  (flet ((open-descriptors () (length (directory "/proc/self/fd/*" :resolve-symlinks nil))))
    (sb-int:encapsulate 'tuatara.io:write-octets 'failing
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (error "the pipe is broken")))
    (let ((before (open-descriptors)))
      (unwind-protect (ignore-errors (tuatara.defaults::gpg-passphrase-pipe "kea"))
        (sb-int:unencapsulate 'tuatara.io:write-octets 'failing))
      (is = before (open-descriptors)))))

(define-test (encrypted marked-files-one-at-a-time)
  ;; gpg works on the files marked in a list one at a time, the next started once the one before is taken
  ;; in; stopping one stops the rest, and the last step runs either way
  (let ((started '()) (afters '()) (finished 0))
    (tuatara.defaults::gpg-files-in-turn '("a" "b" "c")
                                         (lambda (path after) (push path started) (push after afters))
                                         (lambda () (incf finished)))
    (is equal '("a") started)
    (funcall (pop afters) t)
    (is equal '("b" "a") started)
    (funcall (pop afters) nil)
    (is equal '("b" "a") started)
    (is = 1 finished)
    (setf started '() afters '())
    (tuatara.defaults::gpg-files-in-turn '("a" "b")
                                         (lambda (path after) (push path started) (funcall after t))
                                         (lambda () (incf finished)))
    (is equal '("b" "a") started)
    (is = 2 finished)))

(define-test (encrypted files-in-turn-kept-to-their-buffer)
  ;; the files of a run are jobs of the buffer it began in, whichever buffer is current as the next starts; a
  ;; question left with C-g stops the rest, the last step run once
  (let ((list (tuatara.buffer:make-buffer "*in turn list*"))
        (other (tuatara.buffer:make-buffer "*in turn other*"))
        (seen '()) (afters '()) (finished 0))
    (unwind-protect
         (progn
           (let ((tuatara.command::*current-buffer* list))
             (tuatara.defaults::gpg-files-in-turn
              '("a" "b") (lambda (path after) (declare (ignore path)) (push (tuatara.command:current-buffer) seen) (push after afters))))
           (let ((tuatara.command::*current-buffer* other))
             (funcall (pop afters) t))
           (is eq list (first seen))
           (let ((tuatara.command::*current-buffer* list))
             (ignore-errors
              (tuatara.defaults::gpg-files-in-turn
               '("c" "d") (lambda (path after) (declare (ignore after)) (when (string= path "c") (error "quit")))
               (lambda () (incf finished)))))
           (is = 1 finished))
      (tuatara.buffer:kill-buffer list)
      (tuatara.buffer:kill-buffer other))))

(define-test (encrypted input-wiped-with-no-thread)
  ;; the octets handed to gpg are wiped even when the job never runs, as when no thread can be had for it
  (let ((buffer (tuatara.buffer:make-buffer "*gpg no thread*"))
        (plain (tuatara.text:string-octets "the selection")))
    (sb-int:encapsulate 'tuatara.runtime:start-job-thread 'no-thread
                        (lambda (function job &rest more)
                          (declare (ignore function more))
                          (setf (tuatara.runtime:job-status job) :failed)
                          (tuatara.runtime:job-take-in job)
                          job))
    (unwind-protect
         (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
           (tuatara.defaults::run-gpg-work "encrypting the test" '() (lambda (&rest values) values)
                                           :input plain :buffer buffer)
           (true (every #'zerop plain)))
      (sb-int:unencapsulate 'tuatara.runtime:start-job-thread 'no-thread)
      (tuatara.buffer:kill-buffer buffer))))

(defun gpg-file-work-done (job)
  "Wait for JOB, gpg's work on a file, to end, and take in what it gave as the editor does."
  (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 30)
  (when (member job tuatara.runtime:*jobs*)
    (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
    (tuatara.runtime:job-take-in job)))

(define-test (encrypted output-from-outside-stays-untrusted)
  ;; what gpg makes of a file from outside, written into a trusted directory over a file there, is untrusted
  ;; too, and for you alone; keys exported are not marked
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (with-test-directory (trusted)
          (let* ((tuatara-user:*untrusted-directories* (list (namestring dir)))
                 (tuatara-user:*gpg-passphrase-from* :agent)
                 (key (gpg-test-key))
                 (source (gpg-test-file (merge-pathnames "letter.txt.gpg" dir) "plain" :key key))
                 (made (namestring (merge-pathnames "letter.txt" trusted)))
                 (keys (namestring (merge-pathnames "keys.asc" trusted))))
            (put-file made "there before")
            (sb-posix:chmod made #o644)
            (gpg-file-work-done (tuatara.defaults::decrypt-file-to source made))
            (is string= "plain" (alexandria:read-file-into-string made))
            (true (tuatara.defaults::untrusted-path-p made))
            (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat made))))
            (tuatara.defaults::write-gpg-output keys (octets-of "keys"))
            (false (tuatara.defaults::untrusted-path-p keys)))))))

(define-test (encrypted gpg-output-never-through-a-link)
  ;; a link planted at the name gpg writes, decrypting, encrypting or signing a file, leads to a file of
  ;; yours elsewhere: that file is never written
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (with-test-directory (elsewhere)
          (let* ((tuatara-user:*gpg-passphrase-from* :agent)
                 (key (gpg-test-key))
                 (mine (namestring (put-file (merge-pathnames "start-file" elsewhere) "mine")))
                 (plain (namestring (put-file (merge-pathnames "notes.txt" dir) "notes"))))
            (flet ((planted (target) (sb-posix:symlink mine target))
                   (untouched (what) (is string= "mine" (alexandria:read-file-into-string mine) "~a" what)))
              (let ((file (gpg-test-file (merge-pathnames "report.txt.gpg" dir) "text the sender chose" :key key))
                    (target (namestring (merge-pathnames "report.txt" dir))))
                (planted target)
                (ignore-errors (gpg-file-work-done (tuatara.defaults::decrypt-file-to file target)))
                (untouched "decrypting"))
              (planted (concatenate 'string plain ".gpg"))
              (ignore-errors
               (gpg-file-work-done (tuatara.defaults::encrypt-file-to plain (list :keys (list key)) :passphrase nil)))
              (untouched "encrypting")
              (planted (concatenate 'string plain ".sig"))
              (ignore-errors
               (gpg-file-work-done (tuatara.defaults::sign-file-as plain (first tuatara.defaults::*signature-kinds*)
                                                                   nil)))
              (untouched "signing")))))))

(define-test (encrypted input-not-read-whole-never-passes)
  ;; a file whose third read fails, as on a failing disk: gpg takes the end of what it was given for the end of
  ;; the file, so nothing it made is kept and the original is never handed on to be wiped; the same for a
  ;; signature, for text decrypted, and for the second input of a verification
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((tuatara-user:*gpg-passphrase-from* :agent)
               (key (gpg-test-key))
               (plain (namestring (put-file (merge-pathnames "large.txt" dir)
                                            (make-string 1000000 :initial-element #\a))))
               (signed (first tuatara.defaults::*signature-kinds*))
               (then '()) (allowed 2))
          (flet ((encrypt ()
                   (gpg-file-work-done
                    (tuatara.defaults::encrypt-file-to plain (list :keys (list key)) :passphrase nil
                                                       :then (lambda (&rest read) (push read then))))))
            (sb-int:encapsulate 'tuatara.defaults::file-source 'failing
                                (lambda (function &rest arguments)
                                  (let ((source (apply function arguments)) (reads 0))
                                    (lambda (buffer)
                                      (if (and buffer (> (incf reads) allowed))
                                          (error 'tuatara.io:file-system-error :operation "read" :path plain
                                                                               :errno sb-posix:eio)
                                          (funcall source buffer))))))
            (unwind-protect
                 (progn
                   (encrypt)
                   (false (probe-file (concatenate 'string plain ".gpg")))
                   (is equal '() then)
                   (gpg-file-work-done (tuatara.defaults::sign-file-as plain signed nil))
                   (false (probe-file (tuatara.defaults::signature-name plain signed)))
                   ;; gpg ends at once on a signature that is none: the first read fails already
                   (setf allowed 0)
                   (fail (tuatara.defaults::gpg-run (list "--verify" :second-input "-")
                                                    :input (octets-of "words") :second-path plain :asker :agent)
                         'tuatara.io:file-system-error))
              (sb-int:unencapsulate 'tuatara.defaults::file-source 'failing))
            ;; read whole: kept, and the stamp of what was read handed on
            (encrypt)
            (is = 1000000 (length (gpg-test-plain (concatenate 'string plain ".gpg"))))
            (true (tuatara.io:same-state-p (first (first then)) (tuatara.io:path-stamp plain))))))))

(define-test (encrypted decrypted-again-after-a-failure)
  ;; a file that could not be decrypted for a reason other than its passphrase (gpg-agent gave no answer
  ;; in time) is decrypted again on asking, as one waiting for its passphrase is; one being decrypted is not
  (with-test-directory (dir)
    (let* ((path (namestring (put-file (merge-pathnames "notes.txt.gpg" dir) "cipher")))
           (buffer (tuatara.buffer:make-buffer "notes.txt.gpg"))
           (tuatara.command::*current-buffer* buffer)
           (tuatara-user:*gpg-passphrase-from* :agent)
           (started 0))
      (setf (tuatara.buffer:buffer-file buffer) path)
      (tuatara.defaults::note-encrypted buffer (list :keys '() :symmetric nil))
      (sb-int:encapsulate 'tuatara.defaults::start-decrypting 'started
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (incf started)))
      (unwind-protect
           (progn
             (tuatara.defaults::decrypted-in buffer path nil (list :error "gpg-agent gave no answer") nil)
             (tuatara.defaults::gpg-decrypt-with-passphrase)
             (is = 1 started)
             (tuatara.defaults::decrypted-in buffer path (octets-of "the text") '() nil)
             (tuatara.defaults::gpg-decrypt-with-passphrase)
             (is = 1 started "a buffer holding its text"))
        (sb-int:unencapsulate 'tuatara.defaults::start-decrypting 'started)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (encrypted decrypted-output-wiped-on-every-path)
  ;; the block gpg's output to a file goes through is wiped, and the decrypted block given back for a buffer
  ;; made read only meanwhile, the replacement refused
  (let ((blocks '()))
    (sb-int:encapsulate 'tuatara.io::read-fd-into 'kept (lambda (function input block &rest more)
                                                          (pushnew block blocks)
                                                          (apply function input block more)))
    (unwind-protect
         (multiple-value-bind (read write) (sb-posix:pipe)
           (with-test-directory (dir)
             (let ((out (sb-posix:open (namestring (merge-pathnames "out" dir))
                                       (logior sb-posix:o-wronly sb-posix:o-creat) #o600)))
               (tuatara.io:write-octets write (octets-of "the plain text") :path "test")
               (sb-posix:close write)
               (unwind-protect (is = 14 (tuatara.io:copy-descriptor read out :wipe t))
                 (sb-posix:close read)
                 (sb-posix:close out)))))
      (sb-int:unencapsulate 'tuatara.io::read-fd-into 'kept))
    (true blocks)
    (true (every (lambda (block) (every #'zerop block)) blocks)))
  (let ((then nil) (output (octets-of "plain")) (tuatara-user:*gpg-passphrase-from* :agent))
    (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'taken
                        (lambda (function words arguments next &rest more)
                          (declare (ignore function words arguments more))
                          (setf then next)
                          nil))
    (unwind-protect
         (run-keys (list* (typed "gpg-decrypt-region")
                          (append (after-jobs)
                                  (list (lambda ()
                                          (let ((buffer (tuatara.buffer:find-buffer "*scratch*")))
                                            (setf (tuatara.buffer:buffer-read-only-p buffer) t)
                                            (when then
                                              (ignore-errors
                                               (funcall then output (list "DECRYPTION_OKAY") t ""))))))))
                   :text (format nil "-----BEGIN PGP MESSAGE-----~%hQ~%-----END PGP MESSAGE-----~%"))
      (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'taken))
    (true then)
    (true (every #'zerop output))))

(define-test (encrypted gpg-keys-failure-said)
  ;; gpg failing with nothing listed is said, with why, never taken for no keys; a listing given with warnings
  ;; and a failing end is kept
  (with-test-directory (dir)
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%~
                                      echo 'gpg: keyblock resource: General error' >&2~%exit 2~%"))))
      (let ((words (handler-case (progn (tuatara.defaults::gpg-keys) nil)
                     (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
        (true (search "keyblock resource: General error" (or words "")) "~a" words)))
    (let ((tuatara.defaults::*gpg-program*
            (put-program (merge-pathnames "gpg" dir)
                         (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%~
                                      case \"$*\" in *--list-secret-keys*) exit 0;; *--list-keys*)~%~
                                      echo 'pub:f:255:22:AB12CD34EF56AB78:1700000000::::::scESC:'~%~
                                      echo 'uid:f::::1700000000::X::Kea <kea@example.org>::::::::::0:'~%;;~%esac~%~
                                      echo 'gpg: a warning' >&2~%exit 2~%"))))
      (is equal '("AB12CD34EF56AB78") (mapcar (lambda (key) (getf key :id)) (tuatara.defaults::gpg-keys))))))

(define-test (encrypted keys-listing-stoppable)
  ;; the list of keys is listed with the job's cancel cell, so that stopping the job stops gpg
  (let ((work nil) (given :none))
    (sb-int:encapsulate 'tuatara.defaults::gpg-in-background 'taken
                        (lambda (function words next then &rest more)
                          (declare (ignore function words then more))
                          (setf work next)
                          nil))
    (sb-int:encapsulate 'tuatara.defaults::gpg-keys 'taken
                        (lambda (function &rest arguments)
                          (declare (ignore function))
                          (setf given (getf arguments :cancel))
                          '()))
    (unwind-protect
         (let ((cancel (list nil)))
           (tuatara.defaults::gpg-keys-show (tuatara.buffer:make-buffer "*gpg keys stoppable*"))
           (funcall work cancel)
           (is eq cancel given))
      (sb-int:unencapsulate 'tuatara.defaults::gpg-in-background 'taken)
      (sb-int:unencapsulate 'tuatara.defaults::gpg-keys 'taken)
      (let ((buffer (tuatara.buffer:find-buffer "*gpg keys stoppable*")))
        (when buffer (tuatara.buffer:kill-buffer buffer))))))

(define-test (encrypted decrypt-region-changed-meanwhile)
  ;; the block's text changed while gpg decrypted it: nothing is put in, and the buffer is not kept from the disk
  (let ((then nil) (tuatara-user:*gpg-passphrase-from* :agent))
    (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'taken
                        (lambda (function words arguments next &rest more)
                          (declare (ignore function words arguments more))
                          (setf then next)
                          nil))
    (unwind-protect
         (run-keys (list* (typed "gpg-decrypt-region")
                          (append (after-jobs)
                                  (list (lambda ()
                                          (let ((buffer (tuatara.buffer:find-buffer "*scratch*")))
                                            (tuatara.buffer:buffer-insert buffer 0 "changed ")
                                            (when then
                                              (funcall then (octets-of "plain") (list "DECRYPTION_OKAY") t "")))))))
                   :text (format nil "-----BEGIN PGP MESSAGE-----~%hQ~%-----END PGP MESSAGE-----~%"))
      (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'taken))
    (let ((buffer (tuatara.buffer:find-buffer "*scratch*")))
      (true then)
      (false (search "plain" (tuatara.buffer:buffer-string buffer)))
      (false (tuatara.io:buffer-plaintext-p buffer)))))

(define-test (encrypted questions-short-details-beside)
  ;; a question asks what it asks in a line; the names, the path and the why are shown beside it
  (let ((asked '()))
    (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'asked
                        (lambda (function prompt &key details)
                          (declare (ignore function))
                          (push (cons prompt details) asked)
                          nil))
    (unwind-protect
         (with-test-directory (dir)
           (let ((list (tuatara.defaults::buffer-in-mode "*GnuPG keys questions*" 'tuatara.defaults::gpg-keys-mode))
                 (keys (loop for i below 10
                             collect (list :id (format nil "AB12CD34EF56AB~2,'0d" i)
                                           :name (format nil "Kea Taranaki the ~:r <kea~d@example.org>" (1+ i) i)
                                           :validity "full" :fingerprint (format nil "~40,'0d" i))))
                 (deep (namestring (merge-pathnames (format nil "~a/kept.txt" (make-string 90 :initial-element #\d))
                                                    dir))))
             (unwind-protect
                  (progn
                    (tuatara.defaults::gpg-keys-draw list keys :start)
                    (tuatara.defaults::delete-entries (tuatara.defaults::buffer-major-mode list) list
                                                      (mapcar (lambda (key) (getf key :id)) keys) :marked)
                    (destructuring-bind (prompt . details) (first asked)
                      (is string= "Delete 10 keys from your keyring?" prompt)
                      (true (search "Kea Taranaki the tenth" details) "~a" details))
                    (tuatara.defaults::confirm-decrypting-to-disk "plans.txt.gpg")
                    (destructuring-bind (prompt . details) (first asked)
                      (is string= "Decrypt plans.txt.gpg to disk?" prompt)
                      (true (search "where it can be read" details)))
                    (ensure-directories-exist deep)
                    (alexandria:write-string-into-file "kept" deep)
                    (tuatara.defaults::gpg-target-free-p deep)
                    (destructuring-bind (prompt . details) (first asked)
                      (is string= "Write over kept.txt?" prompt)
                      (true (search "dddd/kept.txt exists" details) "~a" details))
                    (dolist (question asked)
                      (true (< (length (car question)) 80) "~a" (car question))))
               (tuatara.buffer:kill-buffer list))))
      (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'asked))))

;; what gpg gives for a file replaces a symbolic link at the file's name, the file it led to left as it was,
;; nothing made where a link to no file led
(define-test (encrypted file-output-never-through-a-link)
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (file (gpg-test-file (merge-pathnames "notes.txt.gpg" dir) (format nil "the plain text~%") :key key))
               (elsewhere (namestring (put-file (merge-pathnames "elsewhere.txt" dir) "mine")))
               (gone (namestring (merge-pathnames "gone.txt" dir)))
               (tuatara-user:*gpg-passphrase-from* :agent))
          (loop for (name . to) in (list (cons "notes.txt" elsewhere) (cons "other.txt" gone))
                for target = (namestring (merge-pathnames name dir))
                do (sb-posix:symlink to target)
                   (true (nth-value 2 (tuatara.defaults::gpg-run-to-file target (lambda (statuses ok count)
                                                                                  (declare (ignore statuses))
                                                                                  (and ok (plusp count)))
                                                                         t (list "--decrypt" "--output" "-")
                                                                         :input-path file)))
                   (is eq :regular (tuatara.io:path-kind target :follow nil))
                   (is string= (format nil "the plain text~%") (file-text target)))
          (is string= "mine" (file-text elsewhere))
          (false (probe-file gone))))))

(define-test (encrypted own-key-that-failed-said-so)
  ;; gpg names a key of yours it could not use as one it has no key for: why it could not is told, not that none
  ;; of the keys is yours
  (flet ((words (&rest statuses) (tuatara.defaults::gpg-failure-words statuses "gpg: it did not work")))
    (true (search "cancelled" (words "NO_SECKEY 42C0A0291C34DD19" "ERROR pkdecrypt_failed 67108963")))
    (true (search "not right" (words "ERROR pkdecrypt_failed 67108875" "NO_SECKEY 42C0A0291C34DD19")))
    (true (search "could not be used: gpg: it did not work" (words "NO_SECKEY 42C0" "ERROR pkdecrypt_failed 67108950")))
    (is string= "none of the keys it is encrypted to is yours" (words "NO_SECKEY 42C0A0291C34DD19"))
    (is string= "none of the keys it is encrypted to is yours"
        (words "NO_SECKEY 42C0A0291C34DD19" "ERROR pkdecrypt_failed 67108881"))))

(define-test (encrypted file-for-your-key-asks-its-passphrase)
  ;; with the minibuffer asking, a file encrypted to a key of yours asks for that key's passphrase
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((tuatara-user:*gpg-passphrase-from* :minibuffer)
               (asked '())
               (files (list (gpg-test-file (merge-pathnames "a.gpg" dir) "kea" :key (gpg-test-key))
                            (gpg-test-file (merge-pathnames "b.gpg" dir) "tui" :passphrase "tui pass"))))
          (sb-int:encapsulate 'tuatara.defaults::gpg-read-passphrase 'asked
                              (lambda (function prompt &rest more)
                                (declare (ignore function more))
                                (push prompt asked)
                                ""))
          (sb-int:encapsulate 'tuatara.defaults::gpg-file-to 'asked
                              (lambda (function &rest more) (declare (ignore function more)) nil))
          (unwind-protect (dolist (file files) (tuatara.defaults::decrypt-file-to file (concatenate 'string file ".out")))
            (sb-int:unencapsulate 'tuatara.defaults::gpg-read-passphrase 'asked)
            (sb-int:unencapsulate 'tuatara.defaults::gpg-file-to 'asked))
          (is equal '("Passphrase of your key for a.gpg (RET: gpg-agent has it): " "Passphrase for b.gpg: ")
              (reverse asked))))))

(define-test (encrypted terminal-refusal-said-in-the-buffer)
  ;; with the terminal lent, gpg refused before it ran: the buffer says why, not that it is being decrypted, and
  ;; what follows a piece of work is called, the work not done
  (let ((buffer (tuatara.buffer:make-buffer "notes.txt.gpg")) (after '()))
    (sb-int:encapsulate 'tuatara.defaults::gpg-asker 'terminal (lambda (function) (declare (ignore function)) :terminal))
    (sb-int:encapsulate 'tuatara.defaults::with-gpg-terminal 'terminal
                        (lambda (function words work)
                          (declare (ignore function words work))
                          (tuatara.runtime:refuse "gpg is not installed")))
    (unwind-protect
         (progn
           (ignore-errors (tuatara.defaults::start-decrypting buffer "/nowhere/notes.txt.gpg"))
           (true (search "could not be decrypted: gpg is not installed" (tuatara.buffer:buffer-string buffer)))
           (fail (tuatara.defaults::gpg-in-background "trying" (constantly nil) (constantly nil)
                                                      :after (lambda (done) (push done after))))
           (is equal '(nil) after)
           (with-messages-said (said)
             (ignore-errors
              (tuatara.defaults::gpg-files-in-turn
               '("/a" "/b") (lambda (path after)
                              (declare (ignore path))
                              (tuatara.defaults::gpg-in-background "trying" (constantly nil) (constantly nil)
                                                                   :after after))))
             (true (search "Not done: a, b" (said)))))
      (sb-int:unencapsulate 'tuatara.defaults::gpg-asker 'terminal)
      (sb-int:unencapsulate 'tuatara.defaults::with-gpg-terminal 'terminal)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (encrypted passphrase-wiped-when-the-second-question-is-left)
  ;; a passphrase typed, then the question after it left with C-g: nothing of it stays
  (let ((typed (copy-seq "kea pass")) (questions 0)
        (tuatara-user:*gpg-passphrase-from* :minibuffer)
        (tuatara.command::*current-buffer* (tuatara.buffer:make-buffer "*passphrase left*")))
    (flet ((stub (name function) (sb-int:encapsulate name 'left function)))
      (stub 'tuatara.defaults::gpg-files-argument
            (lambda (function &rest more) (declare (ignore function more)) (values (list "/nowhere/kea.txt") "kea.txt" nil)))
      (stub 'tuatara.defaults::choose-encryption
            (lambda (function what chosen then &rest more)
              (declare (ignore function what chosen more))
              (funcall then (list :symmetric t))))
      (stub 'tuatara.defaults::gpg-free-targets (lambda (function paths target) (declare (ignore function target)) paths))
      (stub 'tuatara.defaults::wipe-original-question
            (lambda (function &rest more) (declare (ignore function more)) t))
      (stub 'tuatara.defaults::gpg-read-passphrase
            (lambda (function &rest more)
              (declare (ignore function more))
              (if (= 1 (incf questions)) typed (error "left")))))
    (unwind-protect
         (progn (fail (tuatara.defaults::gpg-encrypt-file))
                (is = 2 questions)
                (true (every (lambda (c) (char= c #\Nul)) typed)))
      (dolist (name '(tuatara.defaults::gpg-files-argument tuatara.defaults::choose-encryption
                      tuatara.defaults::gpg-free-targets tuatara.defaults::wipe-original-question
                      tuatara.defaults::gpg-read-passphrase))
        (sb-int:unencapsulate name 'left))
      (tuatara.buffer:kill-buffer tuatara.command::*current-buffer*))))

(define-test (encrypted bad-signature-among-several-said)
  ;; of several files checked, the last words name the one whose signature is bad, and a list tells of each; none
  ;; is shown when all are good by keys trusted
  (let ((shown '()) (bad nil))
    (flet ((stub (name function) (sb-int:encapsulate name 'several function)))
      (stub 'tuatara.defaults::gpg-files-argument
            (lambda (function &rest more) (declare (ignore function more)) (values '("/x/a" "/x/b" "/x/c") "3 files" nil)))
      (stub 'tuatara.defaults::show-help (lambda (function text &rest more) (declare (ignore function more)) (push text shown)))
      (stub 'tuatara.defaults::run-gpg-work
            (lambda (function words arguments then &key after &allow-other-keys)
              (declare (ignore function arguments))
              (if (and bad (search "b" words :start2 (length "verifying ")))
                  (funcall then (octets-of "") '("BADSIG 42C0A0291C34DD19 Kea") nil "")
                  (funcall then (octets-of "") '("GOODSIG 42C0A0291C34DD19 Kea" "TRUST_ULTIMATE 0 pgp") t ""))
              (funcall after t))))
    (unwind-protect
         (progn
           (with-messages-said (said)
             (tuatara.defaults::gpg-verify-file)
             (true (search "3 of 3 files have a good signature" (said)))
             (is equal '() shown))
           (setf bad t)
           (with-messages-said (said)
             (tuatara.defaults::gpg-verify-file)
             (true (search "2 of 3 files have a good signature; not good: b" (said)))
             (is = 1 (length shown))
             (true (search "b: BAD signature by Kea" (first shown)))))
      (dolist (name '(tuatara.defaults::gpg-files-argument tuatara.defaults::show-help tuatara.defaults::run-gpg-work))
        (sb-int:unencapsulate name 'several)))))

(define-test (encrypted output-wiped-when-its-reading-fails)
  ;; an error part way through a program's output leaves none of what was read in memory
  (let ((buffer nil) (pieces '()))
    (sb-int:encapsulate 'tuatara.io::wipe-octet-pieces 'kept (lambda (function into)
                                                              (push into pieces) (funcall function into)))
    (unwind-protect
         (multiple-value-bind (read write) (sb-posix:pipe)
           (tuatara.io:write-octets write (octets-of "the plain text") :path "test")
           (sb-posix:close write)
           (fail (tuatara.io::read-outputs (list read) '(nil) '(nil) :wipe t
                                                                     :each (lambda (index octets got)
                                                                             (declare (ignore index got))
                                                                             (setf buffer octets)
                                                                             (error "no room for it"))))
           (sb-posix:close read))
      (sb-int:unencapsulate 'tuatara.io::wipe-octet-pieces 'kept))
    (true (and buffer (every #'zerop buffer)))
    (is = 1 (length pieces))))
