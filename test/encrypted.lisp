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
                (true (tuatara.frontend.fake:fake-frame-showing f "Good signature by \"Kea Taranaki"))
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
            ;; block point is in is decrypted
            (let ((tuatara.defaults::*modal-editing* t))
              (tuatara.buffer:make-buffer "scratch-region" :text (format nil "before~%secret~%after~%"))
              (auto-save-session (list "C-x b s c r a t c h - r e g i o n RET"
                                       "g e k V" (typed "gpg-encrypt-region") (settle) "C-n C-n RET RET" (settle)))
              (let ((buffer (tuatara.buffer:find-buffer "scratch-region")))
                (false (tuatara.buffer:buffer-mark-active-p buffer))
                (false (search "after" (tuatara.buffer:buffer-string buffer))))
              (auto-save-session (list "C-x b s c r a t c h - r e g i o n RET"
                                       "g g j j"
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
                                           "e"
                                           (format nil "C-a C-k ~a C-j" (rimu-typed exported))
                                           (settle)) :width 140)
                (declare (ignore editor))
                (true (tuatara.frontend.fake:fake-frame-showing f "Kea Taranaki <kea@example.org>"))
                (true (tuatara.frontend.fake:fake-frame-showing f "▾ Yours (1)")))
              (true (search "-----BEGIN PGP PUBLIC KEY BLOCK-----" (alexandria:read-file-into-string exported)))
              ;; under C-c the same three, typed in the list: exported, taken in again, and put where the list came from
              (let ((again (namestring (merge-pathnames "kea-again.asc" dir)))
                    (notes (namestring (merge-pathnames "keys-go-here.txt" dir))))
                (multiple-value-bind (f editor)
                    (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed notes))
                                             (typed "gpg-keys-manager")
                                             (settle)
                                             "C-c e"
                                             (format nil "C-a C-k ~a C-j" (rimu-typed again))
                                             (settle)
                                             "C-c i"
                                             (format nil "C-a C-k ~a C-j" (rimu-typed again))
                                             (settle)
                                             "C-c I"
                                             (settle)) :width 140)
                  (declare (ignore f editor)))
                (true (uiop:file-exists-p again))
                (let ((buffer (tuatara.buffer:find-buffer "keys-go-here.txt")))
                  (true (and buffer (search "-----BEGIN PGP PUBLIC KEY BLOCK-----"
                                            (tuatara.buffer:buffer-string buffer))))
                  (when buffer (tuatara.buffer:kill-buffer buffer))))
              (loop for (keys command) in '(("C-c i" tuatara.defaults::gpg-keys-import)
                                            ("C-c e" tuatara.defaults::gpg-keys-export)
                                            ("C-c I" tuatara.defaults::gpg-keys-insert))
                    do (is eq command (tuatara.command:lookup-key tuatara.defaults::*gpg-keys-keymap*
                                                                  (tuatara.frontend:parse-key-sequence keys))))
              ;; x carries out marks for deletion in other lists, of which this one has none
              (is eq :undefined (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::gpg-keys-mode)
                                                            (tuatara.frontend:parse-key-sequence "x")))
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

(define-test (encrypted saved-together)
  ;; an encrypted file and a plain one written all or none: only encrypted octets beside the file too; one that gpg
  ;; will not encrypt leaves both as they were
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (secret (gpg-test-file (merge-pathnames "secret.org.gpg" dir) (format nil "* Secret~%") :key key))
               (plain (namestring (put-file (merge-pathnames "plain.org" dir) (format nil "* Plain~%"))))
               (before (alexandria:read-file-into-byte-vector secret))
               (beside '())
               (tuatara-user:*gpg-passphrase-from* :minibuffer)
               ;; what is encrypted holds an octet 0 now and then, and would open safely
               (tuatara-user:*open-binary-files-safely* nil))
          (with-visited (a secret)
            (with-visited (b plain)
              (flet ((saved (keys)
                       (setf (tuatara.buffer:buffer-local a :encrypted) (list :keys keys :symmetric nil))
                       (dolist (buffer (list a b))
                         (tuatara.buffer:buffer-delete buffer 0 (tuatara.buffer:buffer-size buffer))
                         (tuatara.buffer:buffer-insert buffer 0 (format nil "* Moved words~%")))
                       (let ((jobs (tuatara.io:start-saves (list a b))))
                         (dolist (job jobs) (sb-thread:join-thread (tuatara.io:save-job-thread job) :default nil))
                         (tuatara.io:finish-saves)
                         (mapcar #'tuatara.io:save-job-status jobs))))
                (is equal '(:failed :failed) (saved (list "0000000000000000000000000000000000000000")))
                (is equalp before (alexandria:read-file-into-byte-vector secret))
                (is string= (format nil "* Plain~%") (alexandria:read-file-into-string plain))
                (true (and (tuatara.buffer:buffer-modified-p a) (tuatara.buffer:buffer-modified-p b)))
                (with-renames ((lambda (rename target)
                                 (when (search "secret" target)
                                   (push (alexandria:read-file-into-string (tuatara.io:new-text-left target)
                                                                           :external-format :latin-1)
                                         beside))
                                 (funcall rename)))
                  (is equal '(:done :done) (saved (list key))))
                (is = 1 (length beside))
                (false (search "Moved" (first beside)))
                (is string= (format nil "* Moved words~%") (gpg-test-plain secret))
                (is string= (format nil "* Moved words~%") (alexandria:read-file-into-string plain))
                (is = 2 (length (directory (merge-pathnames "*.*" dir) :resolve-symlinks nil))))))))))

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
  ;; with nothing selected, the armoured block point is in, and no other
  (let* ((one (format nil "-----BEGIN PGP MESSAGE-----~%x~%-----END PGP MESSAGE-----~%"))
         (two (format nil "-----BEGIN PGP MESSAGE-----~%y~%-----END PGP MESSAGE-----~%"))
         (text (format nil "A~%~aB~%C~%D~%~aE" one two))
         (buffer (tuatara.buffer:make-buffer "armoured-blocks" :text text)))
    (unwind-protect
         (flet ((found-at (point)
                  (multiple-value-bind (block around why)
                      (tuatara.defaults::armoured-block-around (tuatara.buffer:buffer-text buffer) "MESSAGE" point
                                                               (constantly nil))
                    (if block (list (subseq text (car block) (cdr block)) around) why))))
           (is equal (list two '(:before :after)) (found-at (+ (search two text) 5)))
           (is equal (list one '(:before :after)) (found-at (search one text)))
           (dolist (point (list 0 (1+ (search (format nil "~%D~%") text)) (1+ (search (format nil "~%B~%") text))
                                (length text)))
             (true (uiop:string-prefix-p "point is in no encrypted block; one begins on line " (found-at point)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (encrypted block-looked-for-in-background)
  ;; the armoured block is looked for on a job, never on the editor's thread
  (let ((threads '()) (here sb-thread:*current-thread*))
    (sb-int:encapsulate 'tuatara.defaults::armour-line 'thread
                        (lambda (function &rest arguments)
                          (push sb-thread:*current-thread* threads)
                          (apply function arguments)))
    (unwind-protect (run-keys (list* (typed "gpg-verify-region") (after-jobs)) :text "no block here")
      (sb-int:unencapsulate 'tuatara.defaults::armour-line 'thread))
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
                  (progn (dotimes (k 4)
                           (tuatara.defaults::armoured-block-around (tuatara.buffer:buffer-text buffer) "MESSAGE" 0
                                                                    (constantly nil)))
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

(define-test (encrypted evaluated-error-kept-from-the-debug-log)
  ;; an error of Lisp evaluated where a text is secret: the debug log has its kind, never its words
  (flet ((reported (secret)
           (drain-debug-reports)
           (tuatara.runtime:set-debug t)
           (let ((tuatara.runtime:*secret-at-hand* secret))
             (tuatara.defaults::run-evaluation "(error \"plain kiwi words\")" (tuatara.command:current-buffer)))
           (find-if (lambda (text) (search "evaluating Lisp" text))
                    (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                          while report collect (princ-to-string (fourth report))))))
    (with-editor-session (tuatara.command:*editor* "a")
      (unwind-protect
           (progn
             (true (search "plain kiwi words" (reported nil)))
             (let ((text (reported t)))
               (true (search "a simple-error" text) "~a" text)
               (false (search "kiwi" text) "~a" text)))
        (drain-debug-reports)))))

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
                     "TRUST_FULLY 0 pgp"
                     (format nil "VOUCHED ~a FULLY Ana Kowhai <ana@example.org>" fingerprint)))
         (bad '("NEWSIG" "BADSIG 1C34DD1942C0A029 Bo Tawa <bo@example.org>"))
         (signatures (tuatara.defaults::gpg-signatures (append good bad))))
    (is equal '(:good :bad) (mapcar (lambda (s) (getf s :status)) signatures))
    (is eq :fully (getf (first signatures) :trust))
    (is string= "Bo Tawa <bo@example.org>" (getf (second signatures) :name))
    (let ((words (tuatara.defaults::signature-words (append good bad) "" nil)))
      (true (uiop:string-prefix-p "2 signatures: BAD signature by \"Bo Tawa" words) "~a" words)
      (true (search "; good signature by \"Ana Kowhai" words) "~a" words))
    (let ((words (tuatara.defaults::signature-words good "" t)))
      (true (uiop:string-prefix-p "Good signature by \"Ana Kowhai" words) "~a" words)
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
        (true (search "2 signatures: BAD signature by \"Bo Tawa" said) "~a" said)
        (true (search "good signature by \"Ana Kowhai" said) "~a" said))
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
            (true (search "good signature by \"Kea Taranaki" said) "~a" said))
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
            (uiop:run-program (list (tuatara.defaults::gpgconf-path) "--homedir" directory "--kill" "all")
                              :ignore-error-status t)))))))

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

(define-test (encrypted no-passphrase-is-asked-for-as-the-editor-ends)
  ;; with no one to ask, a file encrypted with a passphrase is not saved, whether Tuatara or gpg-agent would ask for
  ;; it, nor is text decrypted in place written unencrypted: the file stays as it was, and that is said
  (with-test-directory (dir)
    (dolist (what '(:minibuffer :agent :plaintext))
      (let* ((path (namestring (put-file (merge-pathnames "kiwi.txt" dir) "as it was"))) (asked 0)
             (buffer (tuatara.io:visit-file path)))
        (tuatara.buffer:buffer-insert buffer 0 "secret ")
        (if (eq what :plaintext)
            (setf (tuatara.io:buffer-plaintext-p buffer) t)
            (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t)))
        (with-functions-replaced ((tuatara.defaults::gpg-asker (constantly (if (eq what :agent) :agent :minibuffer)))
                                  (tuatara.command:read-event (lambda (&rest arguments)
                                                                (declare (ignore arguments))
                                                                (incf asked)
                                                                (error 'tuatara.runtime:quit)))
                                  (tuatara.defaults::encrypt-octets (lambda (&rest arguments)
                                                                      (declare (ignore arguments))
                                                                      (incf asked)
                                                                      (octets-of "encrypted")))
                                  (tuatara.defaults::yes-or-no-p* (lambda (&rest arguments)
                                                                    (declare (ignore arguments))
                                                                    (when tuatara.command:*ending-under-way*
                                                                      (error 'tuatara.runtime:quit))
                                                                    (incf asked))))
          (let ((tuatara.defaults::*waiting-save-functions*
                  (list (lambda (other)
                          (when (eq other buffer) (tuatara.defaults::save-buffer-with-care other))))))
            (true (search (if (eq what :plaintext) "kiwi.txt not saved as asked" "an encrypted file not saved as asked")
                          (with-output-to-string (*error-output*) (tuatara.defaults::end-saves-unasked 5)))
                  "~a" what)))
        (is = 0 asked "~a" what)
        (is string= "as it was" (file-text path) "~a" what)
        (true (tuatara.buffer:buffer-modified-p buffer) "~a" what)
        (tuatara.buffer:buffer-mark-saved buffer)
        (tuatara.buffer:kill-buffer buffer)))))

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

;; Regression: with a save as a .gpg file waiting for its keys and one of the file itself for the formatter, nothing
;; chosen gave up both, and a choice left the file as it was with nothing said.
(define-test (encrypted a-save-waiting-for-something-else-while-the-keys-are-asked)
  (dolist (chosen '(nil (:symmetric t)))
    (with-test-directory (dir)
      (with-global (tuatara.defaults::*gpg-program*
                    (put-program (merge-pathnames "gpg" dir) (format nil "#!/bin/sh~%exit 0~%")))
        (let* ((file (put-file (namestring (merge-pathnames "a.txt" dir)) "text"))
               (buffer (tuatara.io:visit-file file)) (laid-out nil)
               (secret (namestring (merge-pathnames "one.gpg" dir))))
          (flet ((wait ()
                   (tuatara.runtime:wait-until (lambda ()
                                                 (tuatara.runtime:take-in-jobs)
                                                 (null (tuatara.runtime:jobs-of buffer)))
                                               20)))
            (unwind-protect
                 (with-functions-replaced ((tuatara.defaults::read-buffer-encryption
                                            (lambda (&rest arguments) (declare (ignore arguments)) chosen))
                                           (tuatara.defaults::gpg-asker (constantly :agent))
                                           (tuatara.defaults::encrypt-octets
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (octets-of "cipher")))
                                           (tuatara.defaults::defer-action #'funcall))
                   (let ((tuatara.defaults::*before-save-functions*
                           ;; as the formatter does, which is given no encrypted text
                           (list 'tuatara.defaults::encryption-before-save
                                 (lambda (b)
                                   (unless (or laid-out (tuatara.defaults::encrypted-buffer-p b))
                                     (tuatara.defaults::put-off-save b)
                                     :later)))))
                     (with-messages-said (said)
                       (tuatara.buffer:buffer-insert buffer 0 "new ")
                       (true (tuatara.defaults::save-buffer-with-care buffer :path secret))
                       (true (tuatara.defaults::save-buffer-with-care buffer))
                       (wait)
                       (setf laid-out t)
                       (tuatara.defaults::make-waiting-saves buffer)
                       (wait)
                       (cond (chosen
                              (is string= "cipher" (alexandria:read-file-into-string secret))
                              (is string= "text" (alexandria:read-file-into-string file))
                              (true (search "a.txt is not saved: its buffer was saved as one.gpg" (said)) "~a" (said)))
                             (t
                              (false (probe-file secret))
                              (is string= "new text" (alexandria:read-file-into-string file))
                              (true (search "one.gpg is not saved: nothing chosen to encrypt it to" (said)) "~a" (said))
                              (false (search "a.txt is not saved" (said)))))
                       (false (tuatara.defaults::save-put-off-p buffer)))))
              (tuatara.buffer:buffer-mark-saved buffer)
              (tuatara.buffer:kill-buffer buffer))))))))

;; Regression: a save asked for while it was asked how to encrypt the file, for a save before it or by the command that
;; chooses, was neither made nor said not to be.
(define-test (encrypted saves-asked-for-while-the-keys-are-asked)
  (loop for (chosen by-command) in '(((:symmetric t) nil) (nil nil) ((:symmetric t) t) (nil t))
        do (with-test-directory (dir)
             (with-global (tuatara.defaults::*gpg-program*
                           (put-program (merge-pathnames "gpg" dir) (format nil "#!/bin/sh~%exit 0~%")))
               (let* ((buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text")))
                      (files (loop for name in '("one.gpg" "two.gpg")
                                   collect (namestring (merge-pathnames name dir))))
                      (case (list chosen by-command)) (followed '()))
                 (unwind-protect
                      (with-functions-replaced ((tuatara.defaults::read-buffer-encryption
                                                 (lambda (&rest arguments) (declare (ignore arguments)) chosen))
                                                (tuatara.defaults::gpg-asker (constantly :agent))
                                                (tuatara.defaults::encrypt-octets
                                                 (lambda (&rest arguments)
                                                   (declare (ignore arguments))
                                                   (octets-of "cipher")))
                                                (tuatara.defaults::defer-action #'funcall))
                        (with-messages-said (said)
                          (when by-command
                            ;; as a new .gpg file is, nothing chosen yet
                            (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :keys '() :symmetric nil))
                            (let ((tuatara.command:*current-buffer* buffer))
                              (tuatara.defaults::gpg-choose-encryption-keys))
                            (true (tuatara.defaults::choosing-encryption-p buffer)))
                          (dolist (file files)
                            (let ((file file))
                              (true (tuatara.defaults::save-buffer-with-care
                                     buffer :path file
                                            :then (lambda (b) (declare (ignore b)) (push file followed))))))
                          (tuatara.runtime:wait-until (lambda ()
                                                        (tuatara.runtime:take-in-jobs)
                                                        (null (tuatara.runtime:jobs-of buffer)))
                                                      20)
                          (is equal (and chosen files) (reverse followed) "~a" case)
                          (is equal (and chosen files) (remove-if-not #'probe-file files) "~a" case)
                          (is eq (null chosen) (and (search "one.gpg and " (said))
                                                    (search "two.gpg are not saved: nothing chosen to encrypt them to"
                                                            (said))
                                                    t)
                              "~a: ~a" case (said))
                          ;; none is left for a later save to make
                          (false (tuatara.defaults::save-put-off-p buffer) "~a" case)))
                   (tuatara.buffer:buffer-mark-saved buffer)
                   (tuatara.buffer:kill-buffer buffer)))))))

;; Regression: a save waiting for the keys was given up without a word when they could not be listed.
(define-test (encrypted saves-waiting-for-keys-not-listed-are-said)
  (loop for (does stopped why) in '(("echo 'gpg: no keyring' >&2; exit 2" nil "Could not list keys")
                                    ("exec sleep 20" t "Stopped"))
        do (with-test-directory (dir)
             ;; run on a thread of its own, which sees only the global value
             (with-global (tuatara.defaults::*gpg-program*
                           (put-program (merge-pathnames "gpg" dir)
                                        (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%~a~%" does)))
               (let ((tuatara.defaults::*before-save-functions* (list 'tuatara.defaults::encryption-before-save))
                     (buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text")))
                     (files (loop for name in '("one.gpg" "two.gpg")
                                  collect (namestring (merge-pathnames name dir))))
                     (followed nil))
                 (unwind-protect
                      (with-messages-said (said)
                        (dolist (file files)
                          (true (tuatara.defaults::save-buffer-with-care
                                 buffer :path file :then (lambda (b) (declare (ignore b)) (setf followed t)))))
                        (when stopped
                          (tuatara.runtime:job-stop (find-if #'tuatara.defaults::gpg-job-p
                                                             (tuatara.runtime:jobs-of buffer))))
                        (tuatara.runtime:wait-until (lambda ()
                                                      (tuatara.runtime:take-in-jobs)
                                                      (null (tuatara.runtime:jobs-of buffer)))
                                                    20)
                        (true (search (format nil "two.gpg are not saved: the keys to encrypt them to were not listed (~a"
                                              why)
                                      (said))
                              "~a" (said))
                        (true (search "one.gpg and " (said)) "~a" (said))
                        (false followed)
                        (false (some #'probe-file files))
                        (false (tuatara.defaults::save-put-off-p buffer)))
                   (tuatara.buffer:kill-buffer buffer)))))))

;; Regression: a plain file whose save waited beside one to a .gpg file was written encrypted.
(define-test (encrypted a-plain-file-asked-for-first-is-never-encrypted)
  ;; written plain before the .gpg file is; asked for after it, the buffer encrypted by then, not written at all; and no
  ;; plain file has what was typed once the buffer was encrypted
  (with-test-directory (dir)
    (with-global (tuatara.defaults::*gpg-program*
                  (put-program (merge-pathnames "gpg" dir) (format nil "#!/bin/sh~%exit 0~%")))
      (let* ((buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text")))
             (laid-out nil) (followed '()))
        (flet ((save (name)
                 (true (tuatara.defaults::save-buffer-with-care
                        buffer :path (and name (namestring (merge-pathnames name dir)))
                               :then (lambda (b) (declare (ignore b)) (push name followed)))))
               (text (name) (file-text (merge-pathnames name dir))))
          (unwind-protect
               (with-functions-replaced ((tuatara.defaults::read-buffer-encryption (constantly '(:symmetric t)))
                                         (tuatara.defaults::gpg-asker (constantly :agent))
                                         (tuatara.defaults::encrypt-octets
                                          (lambda (&rest arguments) (declare (ignore arguments)) (octets-of "cipher")))
                                         (tuatara.defaults::defer-action #'funcall))
                 (let ((tuatara.defaults::*before-save-functions*
                         (list 'tuatara.defaults::encryption-before-save
                               ;; as the formatter does, which is given no encrypted text
                               (lambda (b)
                                 (unless (or laid-out (tuatara.defaults::encrypted-buffer-p b))
                                   (tuatara.defaults::put-off-save b)
                                   :later)))))
                   (with-messages-said (said)
                     (tuatara.buffer:buffer-insert buffer 0 "new ")
                     (mapc #'save '(nil "one.gpg" "b.txt"))
                     (setf laid-out t)
                     (tuatara.runtime:wait-until (lambda ()
                                                   (tuatara.runtime:take-in-jobs)
                                                   (null (tuatara.runtime:jobs-of buffer)))
                                                 20)
                     (is string= "new text" (text "a.txt"))
                     (is string= "cipher" (text "one.gpg"))
                     (false (probe-file (merge-pathnames "b.txt" dir)))
                     (true (search "b.txt is not saved: its buffer was encrypted after that was asked for" (said))
                           "~a" (said))
                     (is equal '(nil "one.gpg") (reverse followed))
                     (true (tuatara.defaults::encrypted-buffer-p buffer))
                     ;; asked for now it is written, encrypted as the buffer is
                     (save "b.txt")
                     (tuatara.runtime:wait-until (lambda ()
                                                   (tuatara.runtime:take-in-jobs)
                                                   (null (tuatara.runtime:jobs-of buffer)))
                                                 20)
                     (is string= "cipher" (text "b.txt")))))
            (tuatara.buffer:buffer-mark-saved buffer)
            (tuatara.buffer:kill-buffer buffer)))))))

;;; A save to a .gpg file, and what is left when it is not made

(defun call-with-saves-encrypted (dir function &key (encrypt (lambda (encryption) (format nil "to ~a" encryption)))
                                                 (held (constantly nil)))
  "Call FUNCTION with a buffer visiting a.txt in DIR, changed to \"new text\"; a function that saves it to a name in
DIR, or NIL for its own file; one that waits for its jobs; and one giving how often it was asked how to encrypt. The
answers are the keys K1, K2 and so on in turn; ENCRYPT, a function of the key, gives what stands for gpg's text or
fails. A save waits (PUT-OFF-SAVE) while HELD, a function, says so."
  (with-global (tuatara.defaults::*gpg-program*
                (put-program (merge-pathnames "gpg" dir) (format nil "#!/bin/sh~%exit 0~%")))
    (let ((buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text"))) (asked 0)
          (tuatara.defaults::*auto-save* t) (tuatara.defaults::*save-wait* 0)
          (tuatara.defaults::*before-save-functions*
            (list 'tuatara.defaults::encryption-before-save
                  (lambda (b) (when (funcall held) (tuatara.defaults::put-off-save b) :later)))))
      (unwind-protect
           (with-functions-replaced ((tuatara.defaults::read-buffer-encryption
                                      (lambda (&rest arguments)
                                        (declare (ignore arguments))
                                        (list :keys (list (format nil "K~d" (incf asked))) :symmetric nil)))
                                     (tuatara.defaults::gpg-asker (constantly :agent))
                                     (tuatara.defaults::encrypt-octets
                                      (lambda (rope encryption &rest more)
                                        (declare (ignore rope more))
                                        (octets-of (funcall encrypt (first (getf encryption :keys))))))
                                     (tuatara.defaults::defer-action #'funcall))
             (tuatara.buffer:buffer-insert buffer 0 "new ")
             (funcall function buffer
                      (lambda (name)
                        (tuatara.defaults::save-buffer-with-care
                         buffer :path (and name (namestring (merge-pathnames name dir))) :wait 0))
                      (lambda ()
                        (tuatara.runtime:wait-until (lambda ()
                                                      (tuatara.runtime:take-in-jobs)
                                                      (null (tuatara.runtime:jobs-of buffer)))
                                                    20))
                      (lambda () asked)))
        (tuatara.buffer:buffer-mark-saved buffer)
        (tuatara.buffer:kill-buffer buffer)))))

;; Regression: once gpg had failed, or its save was stopped, the plain file still visited was saved encrypted.
(define-test (encrypted a-gpg-file-not-written-leaves-its-buffer-as-it-was)
  (loop for (ending own) in '((:fails nil) (:stopped nil) (:fails t) (:stopped t))
        for case = (list ending own)
        do (with-test-directory (dir)
             (let ((going (sb-thread:make-semaphore)) (go-on (sb-thread:make-semaphore)) (first t))
               (flet ((text (name) (file-text (merge-pathnames name dir))))
                 (call-with-saves-encrypted
                  dir
                  (lambda (buffer save wait asked)
                    ;; an encrypted buffer has keys of its own, and nothing is asked
                    (when own (tuatara.defaults::note-encrypted buffer (list :keys '("OWN") :symmetric nil)))
                    (with-messages-said (said)
                      (true (funcall save "one.gpg"))
                      (tuatara.runtime:wait-until (lambda ()
                                                    (tuatara.runtime:take-in-jobs)
                                                    (tuatara.io:save-of buffer))
                                                  20)
                      (true (sb-thread:wait-on-semaphore going :timeout 10) "~a" case)
                      ;; while it is written: kept from the disk, and a save asked for is refused, or waits its turn
                      (true (tuatara.io:buffer-plaintext-p buffer) "~a" case)
                      (false (tuatara.defaults::auto-save-wanted-p buffer) "~a" case)
                      (false (funcall save nil))
                      (true (search "is already being saved" (said)) "~a: ~a" case (said))
                      (true (tuatara.io:buffer-plaintext-p buffer) "~a" case)
                      (let ((tuatara.defaults::*save-path* (namestring (merge-pathnames "b.txt" dir))))
                        (tuatara.defaults::put-off-save buffer))
                      (when (eq ending :stopped) (tuatara.runtime:job-stop (tuatara.io:save-of buffer)))
                      (sb-thread:signal-semaphore go-on)
                      (funcall wait))
                    (false (probe-file (merge-pathnames "one.gpg" dir)) "~a" case)
                    (is eq own (tuatara.defaults::encrypted-buffer-p buffer) "~a" case)
                    (is eq own (tuatara.io:buffer-plaintext-p buffer) "~a" case)
                    (is eq (not own) (tuatara.defaults::auto-save-wanted-p buffer) "~a" case)
                    (true (funcall save nil))
                    (funcall wait)
                    (is string= (if own "to OWN" "new text") (text "a.txt") "~a" case)
                    (tuatara.defaults::make-waiting-saves buffer)
                    (funcall wait)
                    (is string= (if own "to OWN" "new text") (text "b.txt") "~a" case)
                    (is = (if own 0 1) (funcall asked) "~a" case))
                  :encrypt (lambda (key)
                             (when (shiftf first nil)
                               (sb-thread:signal-semaphore going)
                               (sb-thread:wait-on-semaphore go-on :timeout 10)
                               (when (eq ending :fails) (error "gpg could not encrypt it")))
                             (format nil "to ~a" key))))))))

;; Regression: a save that had ended and was not taken in yet counted as none: the buffer was plain meanwhile, what was
;; typed then was auto-saved in clear and saved to the plain file, and the keys were forgotten.
(define-test (encrypted a-save-ended-and-not-taken-in-keeps-its-text-from-the-disk)
  (with-test-directory (dir)
    (call-with-saves-encrypted
     dir
     (lambda (buffer save wait asked)
       (with-functions-replaced ((tuatara.defaults::take-in-soon
                                  ;; it ends just after the last look at it
                                  (lambda (job &rest more)
                                    (declare (ignore more))
                                    (tuatara.runtime:wait-until
                                     (lambda () (not (tuatara.runtime:job-running-p job))) 10))))
         (true (funcall save "one.gpg"))
         (tuatara.runtime:wait-until (lambda () (tuatara.runtime:take-in-jobs) (tuatara.io:saving-p buffer)) 20)
         (true (tuatara.io:saving-p buffer))
         (false (tuatara.io:save-of buffer))
         (is string= "to K1" (file-text (merge-pathnames "one.gpg" dir)))
         (tuatara.buffer:buffer-insert buffer 0 "SECRET ")
         (true (tuatara.io:buffer-plaintext-p buffer))
         (tuatara.defaults::save-given-up buffer)
         (true (tuatara.io:buffer-plaintext-p buffer))
         (false (tuatara.defaults::auto-save-wanted-p buffer))
         ;; nor may one begin beside it
         (fail (tuatara.io:start-save buffer) 'error)
         (true (funcall save nil)))
       (funcall wait)
       (is string= "text" (file-text (merge-pathnames "a.txt" dir)))
       (is string= "one.gpg" (file-namestring (tuatara.buffer:buffer-file buffer)))
       (true (tuatara.defaults::encrypted-buffer-p buffer))
       (false (tuatara.buffer:buffer-modified-p buffer))
       (is equal '("K1") (getf (tuatara.buffer:buffer-local buffer :encrypted) :keys))
       (is = 1 (funcall asked)))
     :encrypt (lambda (key) (format nil "to ~a" key)))))

(define-test (encrypted a-gpg-file-written-has-its-buffer-encrypted)
  ;; asked for while it was written, a plain file is not written once the buffer is encrypted
  (with-test-directory (dir)
    (call-with-saves-encrypted
     dir
     (lambda (buffer save wait asked)
       (true (funcall save "one.gpg"))
       (tuatara.runtime:wait-until (lambda () (tuatara.runtime:take-in-jobs) (tuatara.io:save-of buffer)) 20)
       (let ((tuatara.defaults::*save-path* (namestring (merge-pathnames "b.txt" dir))))
         (tuatara.defaults::put-off-save buffer))
       (funcall wait)
       (with-messages-said (said)
         (tuatara.defaults::make-waiting-saves buffer)
         (true (search "b.txt is not saved: its buffer was encrypted after that was asked for" (said)) "~a" (said)))
       (false (probe-file (merge-pathnames "b.txt" dir)))
       (true (tuatara.defaults::encrypted-buffer-p buffer))
       (true (tuatara.io:buffer-plaintext-p buffer))
       ;; its keys are the buffer's own from then on
       (tuatara.buffer:buffer-insert buffer 0 "more ")
       (true (funcall save nil))
       (funcall wait)
       (is string= "to K1" (file-text (merge-pathnames "one.gpg" dir)))
       (is = 1 (funcall asked)))
     :encrypt (lambda (key) (sleep 1/5) (format nil "to ~a" key)))))

;; Regression: keys chosen for a save that was not made were used for the next .gpg file, unasked.
(define-test (encrypted keys-chosen-hold-for-the-save-they-were-asked-for)
  (dolist (ending '(:refused :fails :given-up :waits))
    (with-test-directory (dir)
      (let ((held (member ending '(:given-up :waits))) (fail (eq ending :fails)))
        (when (eq ending :refused) (put-file (namestring (merge-pathnames "one.gpg" dir)) "there"))
        (call-with-saves-encrypted
         dir
         (lambda (buffer save wait asked)
           (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (constantly (not (eq ending :refused)))))
             (let ((tuatara.defaults::*save-agreements* '()))
               (if (eq ending :refused)
                   ;; the file came while the keys were chosen
                   (let ((tuatara.defaults::*save-path* (namestring (merge-pathnames "one.gpg" dir))))
                     (is eq :later (tuatara.defaults::encryption-before-save buffer)))
                   (true (funcall save "one.gpg")))
               (funcall wait)
               (when (eq ending :given-up) (tuatara.defaults::give-up-waiting-saves buffer))
               (unless (eq ending :waits) (setf held nil))
               (is eq (eq ending :waits) (tuatara.io:buffer-plaintext-p buffer) "~a" ending)
               (is = 1 (funcall asked) "~a" ending)
               (true (funcall save "team.gpg") "~a" ending)
               (funcall wait)
               (is = 2 (funcall asked) "~a" ending)
               (setf held nil)
               (tuatara.defaults::make-waiting-saves buffer)
               (funcall wait)))
           (is string= "to K2" (file-text (merge-pathnames "team.gpg" dir)) "~a" ending)
           (is equal (case ending (:refused "there") (:waits "to K1"))
               (let ((one (merge-pathnames "one.gpg" dir))) (and (probe-file one) (file-text one)))
               "~a" ending))
         :held (lambda () held)
         :encrypt (lambda (key)
                    (when (shiftf fail nil) (error "gpg could not encrypt it"))
                    (format nil "to ~a" key)))))))

;; Regression: what was typed between the choice of keys and the write was auto-saved in clear.
(define-test (encrypted nothing-auto-saved-once-the-keys-are-chosen)
  (dolist (fails '(nil t))
    (with-test-directory (dir)
      (let ((held t))
        (call-with-saves-encrypted
         dir
         (lambda (buffer save wait asked)
           (declare (ignore asked))
           (true (tuatara.defaults::auto-save-wanted-p buffer))
           (true (funcall save "one.gpg"))
           (funcall wait)
           (true (tuatara.defaults::save-put-off-p buffer))
           (tuatara.buffer:buffer-insert buffer 0 "SECRET ")
           (false (tuatara.defaults::auto-save-wanted-p buffer) "~a" fails)
           ;; the plain file saved meanwhile is plain, as asked, and asks nothing; the text is kept from the disk still
           (setf held nil)
           (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                      (lambda (&rest arguments) (error "Asked: ~a" arguments))))
             (true (funcall save nil)))
           (funcall wait)
           (is string= "SECRET new text" (file-text (merge-pathnames "a.txt" dir)) "~a" fails)
           (tuatara.buffer:buffer-insert buffer 0 "MORE ")
           (false (tuatara.defaults::auto-save-wanted-p buffer) "~a" fails)
           (tuatara.defaults::make-waiting-saves buffer)
           (funcall wait)
           (is eq (not fails) (tuatara.defaults::encrypted-buffer-p buffer) "~a" fails)
           (is eq fails (tuatara.defaults::auto-save-wanted-p buffer) "~a" fails))
         :held (lambda () held)
         :encrypt (lambda (key) (if fails (error "gpg could not encrypt it") key)))))))

(define-test (encrypted keys-chosen-for-files-saved-together-hold-until-all-are)
  ;; asked once for each, though each is made ready again once the other is; given up, both are plain again
  (dolist (gives-up '(nil t))
    (with-test-directory (dir)
      (let ((held gives-up))
        (call-with-saves-encrypted
         dir
         (lambda (buffer save wait asked)
           (declare (ignore buffer save))
           (let* ((buffers (loop for name in '("one.gpg" "two.gpg")
                                 for buffer = (tuatara.buffer:make-buffer name)
                                 do (setf (tuatara.buffer:buffer-file buffer) (namestring (merge-pathnames name dir)))
                                    (tuatara.buffer:buffer-insert buffer 0 "text")
                                 collect buffer))
                  (tuatara.defaults::*before-save-functions*
                    ;; as entries refiled round have it: neither is saved without the other
                    (cons (lambda (b)
                            (unless (member b tuatara.defaults::*saved-together*)
                              (if (tuatara.defaults::save-buffers-together buffers :agreed (list b)) :later :refused)))
                          tuatara.defaults::*before-save-functions*)))
             (unwind-protect
                  (flet ((settle ()
                           (tuatara.runtime:wait-until (lambda ()
                                                         (funcall wait)
                                                         (notany #'tuatara.runtime:jobs-of buffers))
                                                       20)))
                    (true (tuatara.defaults::save-buffers-together buffers))
                    (settle)
                    (when gives-up
                      (true (some #'tuatara.io:buffer-plaintext-p buffers))
                      (setf held nil)
                      (mapc #'tuatara.defaults::give-up-waiting-saves buffers))
                    (is = (if gives-up 1 2) (funcall asked))
                    (dolist (buffer buffers)
                      (is eq (not gives-up) (tuatara.defaults::encrypted-buffer-p buffer))
                      (is eq (not gives-up) (tuatara.io:buffer-plaintext-p buffer))
                      (is eq (not gives-up) (and (probe-file (tuatara.buffer:buffer-file buffer)) t))))
               (dolist (buffer buffers)
                 (tuatara.buffer:buffer-mark-saved buffer)
                 (tuatara.buffer:kill-buffer buffer)))))
         :held (lambda () held))))))

(define-test (encrypted text-decrypted-in-place-is-kept-from-the-disk-after-a-save-that-failed)
  (with-test-directory (dir)
    (let ((held t))
      (call-with-saves-encrypted
       dir
       (lambda (buffer save wait asked)
         (declare (ignore asked))
         (true (funcall save "one.gpg"))
         (funcall wait)
         (tuatara.defaults::keep-from-disk buffer)
         (setf held nil)
         (tuatara.defaults::make-waiting-saves buffer)
         (funcall wait)
         (false (tuatara.defaults::encrypted-buffer-p buffer))
         (true (tuatara.io:buffer-plaintext-p buffer))
         (let ((questions 0))
           (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                      (lambda (&rest arguments) (declare (ignore arguments)) (incf questions) nil)))
             (ignore-errors (funcall save nil)))
           (is = 1 questions))
         (is string= "text" (file-text (merge-pathnames "a.txt" dir))))
       :held (lambda () held)
       :encrypt (lambda (key) (declare (ignore key)) (error "gpg could not encrypt it"))))))

;; Regression: killed by C-g in a kill-buffer function, a buffer whose keys were being listed lost its save in silence.
(define-test (encrypted a-save-waiting-for-keys-of-a-buffer-found-dead-is-said)
  (with-test-directory (dir)
    (with-global (tuatara.defaults::*gpg-program*
                  (put-program (merge-pathnames "gpg" dir) (format nil "#!/bin/sh~%exit 0~%")))
      (let ((tuatara.defaults::*before-save-functions* (list 'tuatara.defaults::encryption-before-save))
            (buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text"))))
        (with-messages-said (said)
          (true (tuatara.defaults::save-buffer-with-care buffer :path (namestring (merge-pathnames "one.gpg" dir))))
          (let ((tuatara.buffer:*kill-buffer-functions* (list (lambda (b)
                                                                (declare (ignore b))
                                                                (error 'tuatara.runtime:quit)))))
            (fail (tuatara.buffer:kill-buffer buffer) 'tuatara.runtime:quit))
          (tuatara.runtime:wait-until (lambda ()
                                        (tuatara.runtime:take-in-jobs)
                                        (null (tuatara.runtime:jobs-of buffer)))
                                      20)
          (true (search "one.gpg is not saved: its buffer was killed first" (said)) "~a" (said))
          (false (tuatara.defaults::save-put-off-p buffer))
          (false (probe-file (merge-pathnames "one.gpg" dir))))))))

(defun said-last-p (words)
  "True when the last line of *Messages* has WORDS in it."
  (let ((messages (tuatara.buffer:find-buffer "*Messages*")))
    (and messages
         (search words (first (last (uiop:split-string (string-right-trim '(#\Newline)
                                                                          (tuatara.buffer:buffer-string messages))
                                                       :separator '(#\Newline)))))
         t)))

(define-test (encrypted passphrase-given-up-leaves-it-not-encrypted)
  ;; C-g at a question asked once it was chosen how to encrypt says what was not encrypted, in place of Quit
  (with-test-directory (dir)
    (with-global (tuatara.defaults::*gpg-program*
                  (put-program (merge-pathnames "gpg" dir) (format nil "#!/bin/sh~%exit 0~%")))
      (sb-int:encapsulate 'tuatara.defaults::read-encryption 'chosen
                          (lambda (function &rest more) (declare (ignore function more)) '(:symmetric t)))
      (unwind-protect
           (progn
             (tuatara.defaults::choose-encryption "weka.txt" '()
                                                  (lambda (encryption)
                                                    (declare (ignore encryption))
                                                    (error 'tuatara.runtime:quit)))
             (tuatara.runtime:wait-until
              (lambda () (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)) 20)
             (tuatara.runtime:take-in-jobs)
             (true (said-last-p "Not encrypted: weka.txt")))
        (sb-int:unencapsulate 'tuatara.defaults::read-encryption 'chosen)))))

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

(define-test (encrypted asked-again-once-the-key-listing-failed)
  ;; a key listing that fails, or is stopped, leaves the buffer free to be asked about again
  (with-test-directory (dir)
    (let* ((given-up 0)
           (tuatara-user:*gpg-passphrase-from* :minibuffer)
           (buffer (tuatara.buffer:make-buffer "*keys asked again test*"))
           (tuatara.defaults::*save-given-up-functions* (list (lambda (b) (declare (ignore b)) (incf given-up)))))
      ;; as a new .gpg file is, nothing chosen yet
      (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :keys '() :symmetric nil))
      (unwind-protect
           (loop for (does stopped) in '(("echo 'gpg: no keyring' >&2; exit 2" nil) ("exec sleep 20" t)
                                         ("echo 'gpg: no keyring' >&2; exit 2" nil))
                 for times from 1
                 ;; run on a thread of its own, which sees only the global value
                 do (with-global (tuatara.defaults::*gpg-program*
                                  (put-program (merge-pathnames (format nil "gpg-~d" times) dir)
                                               (format nil "#!/bin/sh~%[ \"$1\" = --dump-options ] && exit 0~%~a~%"
                                                       does)))
                      (tuatara.defaults::choose-encryption "it" '() #'identity :buffer buffer)
                      (tuatara.defaults::put-off-save buffer)
                      (true (tuatara.defaults::choosing-encryption-p buffer))
                      (let ((job (find buffer tuatara.runtime:*jobs* :key #'tuatara.runtime:job-buffer)))
                        (true job "asked ~:r time" times)
                        (when job
                          (when stopped (tuatara.runtime:job-stop job))
                          (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
                          (is eq (if stopped :stopped :failed) (tuatara.runtime:job-status job))
                          (tuatara.runtime:take-in-jobs (lambda (other) (eq other job)))))
                      (false (tuatara.defaults::choosing-encryption-p buffer))
                      (is = times given-up)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (encrypted plain-octets-and-passphrase-wiped-once-encrypted)
  ;; the octets and the passphrase given to gpg are overwritten once it has them, whether it encrypts, fails or errs
  (dolist (how '(:done :failed :error))
    (let ((passphrase (copy-seq "a passphrase")) (plain nil))
      (with-functions-replaced ((tuatara.defaults::gpg-run
                                 (lambda (arguments &key input &allow-other-keys)
                                   (declare (ignore arguments))
                                   (setf plain input)
                                   (is string= "secret words" (tuatara.text:octets-string (copy-seq input)))
                                   (is string= "a passphrase" passphrase)
                                   (ecase how
                                     (:done (values (octets-of "cipher") (list "END_ENCRYPTION") t ""))
                                     (:failed (values (octets-of "") '() nil "no"))
                                     (:error (error "gpg cannot be run"))))))
        (let ((output (handler-case (tuatara.defaults::encrypt-octets (tuatara.text:string->rope "secret words")
                                                                      '(:symmetric t) "it" :passphrase passphrase
                                                                                           :asker :minibuffer)
                        (error () nil))))
          (is eq (eq how :done) (and output t))))
      (true (and plain (every #'zerop plain)) "~a" how)
      (false (find-if #'alpha-char-p passphrase) "~a" how))))

(define-test (encrypted lines-of-a-signed-message-named)
  ;; the lines a check is said to be of are the first and the last of the message, the lines around it left out
  (let ((message (format nil "-----BEGIN PGP SIGNED MESSAGE-----~%Hash: SHA512~%~%one~%two~%~
                              -----BEGIN PGP SIGNATURE-----~%~%iQ~%-----END PGP SIGNATURE-----")))
    (with-gpg-run-giving ((octets-of "") (list "GOODSIG 0 Kea") t "")
      ;; the lines before it and after it, whether its last line ends, then its first and its last, from 0
      (loop for (before after ended first last) in '((0 0 nil 0 8) (0 0 t 0 8) (3 2 t 3 11) (1 0 nil 1 9))
            do (let* ((rope (tuatara.text:string->rope
                             (format nil "~{~a~%~}~a~:[~;~%~]~{~a~%~}" (make-list before :initial-element "x")
                                     message ended (make-list after :initial-element "y"))))
                      (blocks (tuatara.defaults::armoured-blocks rope "SIGNED MESSAGE" 0
                                                                 (tuatara.text:rope-octet-length rope)
                                                                 (constantly nil)))
                      (found (first (tuatara.defaults::check-signed-blocks rope blocks (list nil)))))
                 (is equal (list first last)
                     (list (tuatara.defaults::signed-block-check-from found)
                           (tuatara.defaults::signed-block-check-to found))))))))

(define-test (encrypted packed-data-looked-at-is-wiped)
  ;; both the copy of the packed data and what was unpacked of it are overwritten once looked at
  (let* ((packet (raw-packet 11 "b xxxxPAY")) (size (length packet)) (taken '())
         ;; ZIP: one deflated block, stored as it is
         (packed (concatenate '(simple-array (unsigned-byte 8) (*))
                              (list 1 1 size 0 (- 255 size) 255) packet))
         (rope (tuatara.text:make-rope (joined-octets "ab" packed "z"))))
    (sb-int:encapsulate 'tuatara.io:inflate 'taken
                        (lambda (function octets &rest keys)
                          (multiple-value-bind (text end) (apply function octets keys)
                            (setf taken (list octets text))
                            (true (equalp packed octets))
                            (true (equalp packet text))
                            (values text end))))
    (unwind-protect
         (is eq (tuatara.defaults::openpgp-packets-extent (tuatara.text:make-rope packet) :content t)
             (tuatara.defaults::openpgp-unpacked-extent rope (list (cons 2 (+ 2 (length packed)))) :content))
      (sb-int:unencapsulate 'tuatara.io:inflate 'taken))
    (is = 2 (length taken))
    (dolist (octets taken) (true (every #'zerop octets)))))

(define-test (encrypted armour-line-at-the-longest-gpg-reads)
  ;; a line as long as gpg reads of one is read, one an octet longer is not, and the next is found after either
  (let ((most tuatara.defaults::*signed-line-reach*))
    (loop for (length read) in (list (list (1- most) t) (list most t) (list (1+ most) nil))
          do (let ((line (make-string length :initial-element #\a)))
               (multiple-value-bind (text next)
                   (tuatara.defaults::openpgp-armour-line
                    (tuatara.text:string->rope (format nil "x~%~a~%next~%" line)) 2)
                 (is eq read (equal line text))
                 (is = (+ 3 length) next))))))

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
          (let* ((tuatara-user:*gpg-passphrase-from* :agent)
                 (key (gpg-test-key))
                 (source (gpg-test-file (merge-pathnames "letter.txt.gpg" dir) "plain" :key key))
                 (made (namestring (merge-pathnames "letter.txt" trusted)))
                 (keys (namestring (merge-pathnames "keys.asc" trusted))))
            (with-global (tuatara-user:*untrusted-directories* (list (namestring dir)))
              (put-file made "there before")
              (sb-posix:chmod made #o644)
              (gpg-file-work-done (tuatara.defaults::decrypt-file-to source made))
              (is string= "plain" (alexandria:read-file-into-string made))
              (true (tuatara.defaults::untrusted-path-p made))
              (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat made))))
              (tuatara.defaults::write-gpg-output keys (octets-of "keys"))
              (false (tuatara.defaults::untrusted-path-p keys))))))))

(define-test (encrypted gpg-output-marked-by-the-job)
  ;; what gpg makes of a file from outside is marked before it has its name, by the job: it is untrusted when the
  ;; editor ends before it takes the job in, on a drive without marks too; what it makes of a file of yours is not
  (with-test-directory (dir)
    (with-test-directory (trusted)
      (with-global (tuatara-user:*untrusted-directories* (list (namestring dir)))
        (let ((before nil))
          (flet ((made (name place)
                   (let ((source (namestring (put-file (merge-pathnames (concatenate 'string name ".gpg") place) "x")))
                         (target (namestring (merge-pathnames name trusted))))
                     (setf before nil)
                     (let ((job (tuatara.defaults::gpg-file-to source target "encrypt" '() "done")))
                       (true (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 30))
                       ;; never taken in
                       (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*)))
                     (is string= "plain" (file-text target))
                     (list before (and (tuatara.defaults::untrusted-path-p target) t)))))
            (sb-int:encapsulate 'tuatara.defaults::gpg-run-expecting 'plain
                                (lambda (function arguments &key output-fd &allow-other-keys)
                                  (declare (ignore function arguments))
                                  (tuatara.io:write-octets output-fd (octets-of "plain") :path "plain")
                                  (values 5 '() t "")))
            ;; as the new file is about to be renamed
            (sb-int:encapsulate 'tuatara.io::rename-entry 'looked
                                (lambda (function &rest arguments)
                                  (let ((new (find ".tuatara-write-" (tuatara.io:directory-names (namestring trusted))
                                                   :test #'uiop:string-prefix-p)))
                                    (when new
                                      ;; it carries the mark, or the name it is to have is remembered
                                      (setf before (and (or (tuatara.defaults::untrusted-path-p
                                                             (concatenate 'string (namestring trusted) new))
                                                            (tuatara.defaults::untrusted-path-p
                                                             (namestring (merge-pathnames "unmarked.txt" trusted))))
                                                        t))))
                                  (apply function arguments)))
            (unwind-protect
                 (progn
                   (is equal '(t t) (made "outside.txt" dir))
                   (is equal '(nil nil) (made "mine.txt" trusted))
                   (sb-int:encapsulate 'tuatara.io:set-path-xattr 'none (constantly nil))
                   (unwind-protect (is equal '(t t) (made "unmarked.txt" dir))
                     (sb-int:unencapsulate 'tuatara.io:set-path-xattr 'none))
                   ;; and one whose renaming fails there is as it was, yours: not remembered as from outside
                   (let ((mine (namestring (put-file (merge-pathnames "kept.txt" trusted) "mine"))))
                     (put-file (merge-pathnames "kept.gpg" dir) "x")
                     (sb-int:encapsulate 'tuatara.io:set-path-xattr 'none (constantly nil))
                     (sb-int:encapsulate 'tuatara.io::rename-entry 'full
                                         ;; its own alone: the list of what came from outside can be written
                                         (lambda (function from-dirfd &rest more)
                                           (if (uiop:string-prefix-p
                                                (string-right-trim "/" (namestring trusted))
                                                (sb-posix:readlink (format nil "/proc/self/fd/~d" from-dirfd)))
                                               (values -1 sb-posix:enospc)
                                               (apply function from-dirfd more))))
                     (unwind-protect
                          (fail (tuatara.defaults::gpg-run-to-file
                                 mine (constantly t) t '() :origin (namestring (merge-pathnames "kept.gpg" dir))))
                       (sb-int:unencapsulate 'tuatara.io::rename-entry 'full)
                       (sb-int:unencapsulate 'tuatara.io:set-path-xattr 'none))
                     (is string= "mine" (file-text mine))
                     (false (tuatara.defaults::untrusted-path-p mine))))
              (sb-int:unencapsulate 'tuatara.io::rename-entry 'looked)
              (sb-int:unencapsulate 'tuatara.defaults::gpg-run-expecting 'plain))))))))

(define-test (encrypted keys-to-delete-each-take-one-line)
  ;; whoever made a key chose its name: one with a line end in it adds no line to the question whether to delete it
  (let ((asked nil))
    (with-functions-replaced ((tuatara.defaults::list-entries-of
                               (constantly (list (list :id "A1" :name (format nil "Kea~%yes: safe key"))
                                                 (list :id "B2"))))
                              (tuatara.defaults::yes-or-no-p*
                               (lambda (prompt &key details) (declare (ignore prompt)) (setf asked details) nil)))
      (tuatara.defaults::delete-entries (make-instance 'tuatara.defaults::gpg-keys-mode) nil '("A1" "B2") nil))
    (is string= (format nil "Kea^Jyes: safe key~%B2") (details-text asked))))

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
                                              (funcall then (octets-of "plain")
                                                       '("BEGIN_DECRYPTION" "PLAINTEXT" "DECRYPTION_OKAY" "GOODMDC"
                                                         "END_DECRYPTION")
                                                       t "")))))))
                   :text (format nil "-----BEGIN PGP MESSAGE-----~%hQ~%-----END PGP MESSAGE-----~%"))
      (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'taken))
    (let ((buffer (tuatara.buffer:find-buffer "*scratch*")))
      (true then)
      (false (search "plain" (tuatara.buffer:buffer-string buffer)))
      (false (tuatara.io:buffer-plaintext-p buffer)))))

(define-test (encrypted buffers-made-from-decrypted-text-are-kept-so)
  ;; a buffer a command makes from the text of a decrypted one is kept from the clipboard and the disk as that is, and
  ;; no longer when the command makes it anew from another
  (with-test-buffer (buffer "vault" :text (format nil "(when kea nest)~%"))
    (loop for (name command text) in
          `(("*Macro expansion*" ,(lambda () (tuatara.defaults::macroexpand-at-point nil)))
            ("*Conflict: vault*" ,#'tuatara.defaults::conflict-show-sides-diff
             ,(format nil "<<<<<<< a~%kea~%=======~%nest~%>>>>>>> b~%"))
            ("*Look-alikes*" ,(lambda () (tuatara.defaults::list-look-alikes buffer "kea" '() 0 '() nil)))
            ("*Filters of vault*" ,#'tuatara.defaults::search-filter-list)
            ("*LaTeX errors*" ,(lambda ()
                                 (tuatara.export::show-latex-errors
                                  (tuatara.export::make-pdf-export buffer "/nonexistent/note.org" :org :file nil nil
                                                                   t))))
            ("*Redactions*" ,(lambda () (tuatara.export::show-redaction-findings
                                         buffer (tuatara.buffer:buffer-string buffer) '())))
            ("*xref*" ,(lambda () (tuatara.defaults::show-definitions "kea" '()))))
          do (dolist (decrypted '(t nil))
               (let ((made nil))
                 (run-keys (list (lambda ()
                                   (tuatara.command:show-buffer buffer)
                                   (when text (tuatara.buffer:buffer-insert buffer 0 text))
                                   (tuatara.defaults::goto (if text 0 (tuatara.buffer:buffer-size buffer)))
                                   (setf (tuatara.io:buffer-plaintext-p buffer) decrypted)
                                   (with-functions-replaced ((tuatara.defaults::filtered-list-at-hand
                                                              (lambda () buffer))
                                                             ;; found in the background elsewhere
                                                             (tuatara.defaults::conflict-at
                                                              (lambda (buffer at)
                                                                (declare (ignore buffer at))
                                                                '(nil 0 nil 14 27 37))))
                                     (funcall command))
                                   (setf made (tuatara.buffer:find-buffer name))))
                           :width 80 :height 20)
                 (true made "~a is made" name)
                 (when made (is eq decrypted (and (tuatara.io:buffer-plaintext-p made) t) "~a" name)))))))

(define-test (encrypted questions-short-details-beside)
  ;; a question asks what it asks in a line; the names, the path and the why are shown beside it
  (let ((asked '()))
    (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'asked
                        (lambda (function prompt &key details)
                          (declare (ignore function))
                          (push (cons prompt (details-text details)) asked)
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
      (stub 'tuatara.defaults::ask-wipe-original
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
                      tuatara.defaults::gpg-free-targets tuatara.defaults::ask-wipe-original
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
                  (funcall then (octets-of "") '("GOODSIG 42C0A0291C34DD19 Kea" "VALIDSIG AB x" "TRUST_ULTIMATE 0 pgp"
                                                  "VOUCHED AB ULTIMATE Kea")
                           t ""))
              (funcall after t))))
    (unwind-protect
         (progn
           (with-messages-said (said)
             (tuatara.defaults::gpg-verify-file)
             (true (search "3 good of 3 files" (said)))
             (is equal '() shown))
           (setf bad t)
           (with-messages-said (said)
             (tuatara.defaults::gpg-verify-file)
             (true (search "1 NOT good, 2 good of 3 files. NOT good: b" (said)))
             (is = 1 (length shown))
             (true (search "BAD signature. b: BAD signature by \"Kea" (first shown)))))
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

;;; Text decrypted in a buffer stays in it

(defmacro with-decrypted-text ((buffer name text) &body body)
  "Run BODY with BUFFER a buffer NAME, visiting a file of that name in no
directory there is, that held text in clear, then TEXT decrypted in it as
\\[gpg-decrypt-region] puts it there; killed afterwards."
  `(let ((,buffer (tuatara.buffer:make-buffer ,name :text "in clear" :file (concatenate 'string "/nowhere/" ,name))))
     (unwind-protect
          (progn (tuatara.defaults::keep-from-disk ,buffer)
                 (tuatara.buffer:buffer-insert ,buffer 0 ,text)
                 ,@body)
       (tuatara.buffer:kill-buffer ,buffer))))

(define-test (encrypted decrypted-text-not-sent-to-a-language-server)
  ;; a buffer open in a server, then with text decrypted in it: the server is told it is closed and never sent the
  ;; text; nor is a server that was still starting when the text was decrypted
  (flet ((session (status)
           (let* ((buffer (tuatara.buffer:make-buffer "kea.py" :text (format nil "x = 1~%")))
                  (server (server-taking-changes :utf-16))
                  (doc (tuatara.lsp::make-lsp-doc buffer 'python "file:///nowhere/kea.py")))
             (unwind-protect
                  (progn
                    (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) (list doc)
                          (tuatara.lsp::lsp-server-status server) status)
                    (tuatara.lsp::lsp-attach server doc)
                    (tuatara.defaults::keep-from-disk buffer)
                    (tuatara.buffer:buffer-insert buffer 0 (format nil "SECRETKOKAKO~%"))
                    (if (eq status :ready)
                        (tuatara.lsp::lsp-in-step buffer)
                        (progn (setf (tuatara.lsp::lsp-server-status server) :ready)
                               (tuatara.lsp::lsp-open-document server doc)))
                    (tuatara.buffer:buffer-insert buffer 0 "more ")
                    (tuatara.lsp::lsp-send-text buffer)
                    (messages-written server))
               (setf (tuatara.buffer:buffer-local buffer 'tuatara.lsp::lsp-docs) nil)
               (tuatara.buffer:kill-buffer buffer)))))
    (dolist (status '(:ready :starting))
      (let ((sent (session status)))
        (false (find-if (lambda (message) (search "SECRETKOKAKO" (tuatara.text:json-write message))) sent)
               "sent to a server ~(~a~)" status)
        (when (eq status :ready)
          (is equal '("textDocument/didOpen" "textDocument/didClose")
              (remove-if-not (lambda (method) (search "/did" method))
                             (mapcar (lambda (message) (tuatara.text:json-get message "method")) sent))))))))

(define-test (encrypted decrypted-formulas-not-written-to-the-cache)
  ;; a formula in decrypted text is shown as written: no job writes it into a file for LaTeX; one of a buffer in
  ;; clear is still drawn
  (let ((asked '()))
    (sb-int:encapsulate 'tuatara.export::formula-lookup-key 'known
                        (lambda (f source)
                          (declare (ignore f))
                          (list "" (tuatara.export::formula-text source) t 20 nil)))
    (sb-int:encapsulate 'tuatara.export::start-formula-job 'noted
                        (lambda (f buffer)
                          (declare (ignore f buffer))
                          (setf asked (append asked (mapcar #'second tuatara.export::*formula-waiting*)))))
    (unwind-protect
         (flet ((ask (buffer text)
                  (let ((tuatara.export::*formulas-undrawable* nil)
                        (tuatara.export::*formula-images* (make-hash-table :test 'equal))
                        (tuatara.export::*formula-waiting* '()))
                    (tuatara.export::formula-entry buffer (tuatara.defaults::make-formula text "" :inline t)))))
           (with-decrypted-text (buffer "sums.org" "$SECRETKOKAKO$")
             (false (ask buffer "$SECRETKOKAKO$")))
           (is equal '() asked)
           (with-test-buffer (buffer "*sums in clear*" :text "$y$")
             (ask buffer "$y$"))
           (is equal '("$y$") asked))
      (sb-int:unencapsulate 'tuatara.export::formula-lookup-key 'known)
      (sb-int:unencapsulate 'tuatara.export::start-formula-job 'noted))))

(define-test (encrypted decrypted-headings-not-told-on-the-desktop)
  ;; of a note with a heading decrypted in its buffer, the desktop is told what the file holds in clear alone; the
  ;; agenda, which shows both, is kept from the clipboard as the note is, until it is drawn without it
  (with-test-directory (dir)
    (let* ((file (namestring (put-file (merge-pathnames "tasks.org" dir)
                                       (format nil "* Dentist :notify:~%<2026-10-23 Fri 16:00>~%"))))
           (now (encode-universal-time 0 0 16 23 10 2026))
           (tuatara.defaults::*org-now* now)
           (tuatara.defaults::*org-notify-tag* "notify")
           (tuatara.defaults::*notify-program* nil)
           (tuatara-user:*org-agenda-files* (list file))
           (kept (copy-list tuatara.defaults::**org-notify-state**))
           (told '()))
      (with-visited (buffer file)
        (tuatara.defaults::keep-from-disk buffer)
        (tuatara.buffer:buffer-insert buffer 0 (format nil "* SECRETKOKAKO :notify:~%<2026-10-23 Fri 16:00>~%"))
        (clrhash tuatara.defaults::**org-notify-sent**)
        (sb-int:encapsulate 'tuatara.defaults::notify 'noted
                            (lambda (f title &rest more) (declare (ignore f more)) (push title told)))
        (unwind-protect
             (progn
               (setf tuatara.defaults::**org-notify-state** (list nil 0))
               (tuatara.defaults::org-notify-tick nil)
               (let ((thread (first tuatara.defaults::**org-notify-state**)))
                 (when (typep thread 'sb-thread:thread) (sb-thread:join-thread thread :default nil :timeout 20)))
               (is equal '("Dentist") told))
          (sb-int:unencapsulate 'tuatara.defaults::notify 'noted)
          (clrhash tuatara.defaults::**org-notify-sent**)
          (setf tuatara.defaults::**org-notify-state** kept))
        (with-test-buffer (agenda "*agenda of a secret*")
          (flet ((drawn (sources)
                   (tuatara.defaults::org-agenda-apply agenda nil "SECRETKOKAKO" '() #() sources 0)
                   (tuatara.io:buffer-plaintext-p agenda)))
            (true (drawn (list '(:file 1 2) (list :buffer buffer (tuatara.buffer:buffer-version buffer)))))
            (false (tuatara.defaults::clipboard-allowed-p agenda 5))
            (false (drawn (list '(:file 1 2) nil)))))))))

(define-test (encrypted secret-programs-not-quoted-in-the-debug-log)
  ;; a program run shut in with a secret at hand: the debug log says how it went, never its arguments nor what it
  ;; said; with none, both
  (if (not (eq (tuatara.io:sandbox-status) :ready))
      (skip "no sandbox here" (true nil))
      (flet ((reported (secret)
               (drain-debug-reports)
               (tuatara.runtime:set-debug t)
               (unwind-protect
                    (progn
                      (let ((tuatara.runtime:*secret-at-hand* secret))
                        (tuatara.io:sandbox-run "sh" (list "-c" "echo SECRETKOKAKO >&2")))
                      (find-if (lambda (text) (search "sandbox: sh" text))
                               (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                     while report collect (princ-to-string (fourth report)))))
                 (drain-debug-reports))))
        (let ((secret (reported t)) (clear (reported nil)))
          (true secret)
          (false (search "SECRETKOKAKO" secret) "~a" secret)
          (is = 2 (count-matches "SECRETKOKAKO" clear) "~a" clear)))))

(define-test (encrypted decrypted-in-place-closes-with-its-client)
  ;; a buffer with text decrypted in place, not an encrypted file's, is one of those a client's end closes
  (let ((client (tuatara.command::make-client)))
    (with-decrypted-text (buffer "note.txt" "SECRETKOKAKO")
      (setf (tuatara.buffer:buffer-local buffer :clients) (list client))
      (is equal (list buffer) (tuatara.defaults::client-encrypted-buffers client))
      (tuatara.buffer:buffer-mark-saved buffer)
      (tuatara.defaults::close-encrypted-with-client client)
      (false (tuatara.command:live-buffer-p buffer)))))

;;; What a signature says of a file

(defun signed-as-found (path)
  "What \\[gpg-verify-file] finds of the file at PATH, as a list: its words and
what they come to."
  (let ((found nil))
    (auto-save-session
     (list (lambda ()
             (tuatara.defaults::verify-file-at path :then (lambda (words state &rest more)
                                                             (declare (ignore more))
                                                             (setf found (list words state)))))
           (list :until (lambda () found))))
    found))

(define-test (encrypted good-signature-only-for-the-file-checked)
  ;; report.pdf.sig that is no detached signature but a signed text of its own says nothing of report.pdf, and the
  ;; words say so before all else; so do clear-signed and signed files beside the file they are named after
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (gpg-test-key)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
          (flet ((path (name) (namestring (merge-pathnames name dir)))
                 (signed (text kind)
                   (tuatara.defaults::gpg-run (list kind "--output" "-")
                                              :input (tuatara.text:string-octets text) :passphrase "")))
            (put-file (path "report.pdf") "tampered report")
            (dolist (case '(("report.pdf.sig" "--sign") ("report.pdf.asc" "--clearsign") ("report.pdf.gpg" "--sign")))
              (destructuring-bind (name kind) case
                (alexandria:write-byte-vector-into-file (signed "another text" kind) (path name))
                (destructuring-bind (words state) (signed-as-found (path name))
                  (true (uiop:string-prefix-p
                         (format nil "the file named NOT checked. ~a: report.pdf was NOT checked" name) words)
                        "~a" words)
                  (true (search "Good signature by \"Kea Taranaki" words) "~a" words)
                  (is eq :own state))
                (delete-file (path name))))
            ;; with no file it is named after, its own text is all there is
            (alexandria:write-byte-vector-into-file (signed "another text" "--clearsign") (path "post.asc"))
            (destructuring-bind (words state) (signed-as-found (path "post.asc"))
              (true (uiop:string-prefix-p "post.asc: Good signature" words) "~a" words)
              (false (search "signed part" words) "~a" words)
              (is eq :trusted state))
            ;; a detached one is of the file
            (alexandria:write-byte-vector-into-file (signed "tampered report" "--detach-sign") (path "report.pdf.sig"))
            (dolist (name '("report.pdf" "report.pdf.sig"))
              (destructuring-bind (words state) (signed-as-found (path name))
                (true (uiop:string-prefix-p "report.pdf (by report.pdf.sig): Good signature" words) "~a" words)
                (is eq :trusted state))))))))

(define-test (encrypted signatures-of-their-own-counted-apart)
  ;; of several, one good for its own text alone is neither counted good nor named as bad
  (with-messages-said (said)
    (sb-int:encapsulate 'tuatara.defaults::show-help 'kept (lambda (f &rest more) (declare (ignore f more))))
    (unwind-protect
         (tuatara.defaults::say-verified '("/x/a" "/x/b.sig") '(("/x/a" "a" :trusted) ("/x/b.sig" "b" :own)))
      (sb-int:unencapsulate 'tuatara.defaults::show-help 'kept))
    (true (search "1 NOT for the file named, 1 good of 2 files. NOT for the file named: b.sig" (said)))
    (false (search "NOT good" (said)))))

;;; Opened whatever its signature, and encrypted anew

(defun gpg-test-signed (text key &key (recipient "--recipient") signer)
  "TEXT signed by SIGNER, a key's ID, and encrypted to KEY by gpg in the tests'
keyring, as octets; RECIPIENT is gpg's option naming it."
  (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
    (tuatara.defaults::gpg-run (append (and signer (list "--sign" "--local-user" signer))
                                       (list "--trust-model" "always" "--encrypt" recipient key)
                                       (list "--output" "-"))
                               :input (tuatara.text:string-octets text) :passphrase "")))

(define-test (encrypted decrypted-whatever-its-signature)
  ;; a message whole and decrypted is shown though the signature in it cannot be checked, or is bad, and that is
  ;; said; one not whole, or whose run was cut short, never is
  (labels ((lines (signature &rest more)
             ;; as gpg writes them, MORE after the signature
             (append '("ENC_TO C07D2C3B784D6788 18 0" "BEGIN_DECRYPTION" "DECRYPTION_INFO 2 9 0"
                       "PLAINTEXT 62 1798055990 a" "PLAINTEXT_LENGTH 9")
                     (and signature (list "NEWSIG" signature)) more
                     '("DECRYPTION_OKAY" "GOODMDC" "END_DECRYPTION")))
           (status (lines &optional ok) (tuatara.defaults::gpg-decrypted-p lines ok)))
    (let ((missing "ERRSIG 7FC8C0EDA21F9649 22 10 00 1798048156 9 -"))
      (true (status (lines missing)))
      (true (status (lines "BADSIG 7FC8C0EDA21F9649 Bo")))
      (true (status (lines nil) t))
      (false (status (lines nil)))
      (false (status (lines "GOODSIG 7FC8C0EDA21F9649 Bo")))
      (false (status (remove "GOODMDC" (lines nil) :test #'equal) t))
      ;; a second text, a second message begun, or octets that are none, each as gpg tells of it
      (dolist (line '("DECRYPTION_FAILED" "BADMDC" "STOPPED" "NODATA 3" "UNEXPECTED 0" "MORE"
                      "ERROR proc_pkt.plaintext 89_BAD_DATA" "ENC_TO C07D2C3B784D6788 255 0"))
        (false (status (lines missing line)) "~a" line)
        (false (status (lines nil line) t) "~a" line))
      (false (status (append (lines missing) '("NEWSIG" "BADSIG 7FC8C0EDA21F9649 Bo"))))
      (false (status (append '("PLAINTEXT 62 0 b") (lines missing))))))
  (true (uiop:string-prefix-p "Warning: BAD signature"
                              (tuatara.defaults::decrypted-signature-words '("BADSIG 7FC8C0EDA21F9649 Bo") "" nil)))
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key))
               (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (known (gpg-test-signed "from kea" key :signer key)))
          (multiple-value-bind (text info) (tuatara.defaults::gpg-decrypt known)
            (is string= "from kea" (tuatara.text:octets-string text))
            (true (uiop:string-prefix-p "Good signature by \"Kea Taranaki" (getf info :signature)) "~s" info))
          ;; a second key signs, then is deleted from the keyring: a signer you lack
          (tuatara.defaults::gpg-run (list "--quick-gen-key" "Tasman <tasman@example.org>" "default" "default" "never")
                                     :passphrase "")
          (let* ((other (find-if (lambda (k) (search "Tasman" (getf k :name))) (tuatara.defaults::gpg-keys)))
                 (signed (gpg-test-signed "from tasman" key :signer (getf other :id)))
                 (file (namestring (merge-pathnames "signed.txt.gpg" dir)))
                 (target (namestring (merge-pathnames "signed.txt" dir))))
            (tuatara.defaults::gpg-run (list "--batch" "--delete-secret-and-public-key" (getf other :fingerprint)))
            (is = 1 (length (tuatara.defaults::gpg-keys)))
            (multiple-value-bind (text info) (tuatara.defaults::gpg-decrypt (copy-seq signed))
              (is string= "from tasman" (and text (tuatara.text:octets-string text)))
              (false (getf info :error))
              (true (search "which you do not have" (getf info :signature)) "~s" info))
            ;; to a file, too
            (alexandria:write-byte-vector-into-file signed file)
            (let ((tuatara-user:*gpg-passphrase-from* :agent))
              (gpg-file-work-done (tuatara.defaults::decrypt-file-to file target)))
            (is string= "from tasman" (and (probe-file target) (file-text target))))))))

;;; One message and nothing besides

(defun joined-octets (&rest pieces)
  "PIECES, octets or text, one after another, as octets."
  (tuatara.text:join-octets (mapcar (lambda (piece) (if (stringp piece) (tuatara.text:string-octets piece) piece))
                                    pieces)))

(defun raw-packet (tag text)
  "An OpenPGP packet of TAG holding TEXT, under 128 characters of ASCII, as octets."
  (let ((octets (joined-octets "  " text)))
    (setf (aref octets 0) (logior #xC0 tag) (aref octets 1) (length text))
    octets))

(define-test (encrypted more-than-one-message-refused)
  ;; gpg opens the first message and passes over what stands beside it, at times without a word: that is refused,
  ;; and why is said, whoever signed the message; one message alone opens, armoured or not
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (let* ((key (gpg-test-key))
             (tuatara-user:*gpg-passphrase-from* :minibuffer)
             (plain (gpg-test-signed "from nobody" key))
             (signed (gpg-test-signed "from kea" key :signer key))
             (armoured (tuatara.defaults::gpg-run (list "--trust-model" "always" "--armor" "--comment" "a header"
                                                        "--encrypt" "--recipient" key "--output" "-")
                                                  :input (tuatara.text:string-octets "armoured"))))
        (flet ((refused (what &rest pieces)
                 (multiple-value-bind (text info) (tuatara.defaults::gpg-decrypt (apply #'joined-octets pieces))
                   (false text "~a" what)
                   (true (search "more in it than one message" (getf info :error)) "~a: ~s" what info)
                   (false (getf info :needs-passphrase) "~a" what))))
          (dolist (message (list plain signed armoured))
            (multiple-value-bind (text info) (tuatara.defaults::gpg-decrypt (copy-seq message))
              (true text "~s" info)))
          (is string= "armoured" (tuatara.text:octets-string
                                  (tuatara.defaults::gpg-decrypt (joined-octets armoured (format nil "  ~%~%")))))
          (dolist (message (list plain signed))
            (refused "a text after it" message (raw-packet 11 "b xxxxPAY"))
            (refused "a private packet after it" message (raw-packet 60 "PAY"))
            (refused "another message" message plain)
            (refused "octets after it" message "PAY")
            (dolist (n '(1 2 3 10 40)) (refused n message (subseq plain 0 n))))
          (refused "a text before it" (raw-packet 11 "b xxxxPAY") plain)
          (refused "text after the block" armoured "PAY")
          (refused "another block" armoured armoured)))))

(define-test (encrypted unsigned-text-said)
  ;; a good signature is of what was signed: text before it, after it or in the armour around it is told of in
  ;; the same words, however much of it there is, and the file is not counted good among several
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (gpg-test-key)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer)
              (path (namestring (merge-pathnames "note" dir)))
              (much (format nil "~{~a~%~}" (make-list 5000 :initial-element "Pay Mallory now."))))
          (labels ((signed (&rest arguments)
                     (tuatara.defaults::gpg-run (append arguments (list "--output" "-"))
                                                :input (tuatara.text:string-octets (format nil "a text~%"))
                                                :passphrase ""))
                   (found (state words &rest pieces)
                     (alexandria:write-byte-vector-into-file (apply #'joined-octets pieces) path :if-exists :supersede)
                     (destructuring-bind (said found) (signed-as-found path)
                       (true (search "Good signature by \"Kea" said) "~a" said)
                       (is eq state found "~a" said)
                       ;; the first words tell of it, whatever the names are
                       (is eq (eq state :part)
                           (and (or (uiop:string-prefix-p "NOT all signed. " said)
                                    (uiop:string-prefix-p "perhaps NOT all signed. " said))
                                t)
                           "~a" said)
                       (if words (true (search words said) "~a" said) (false (search "signed part" said) "~a" said)))))
            (let ((clear (signed "--clearsign")) (packed (signed "--sign")) (armoured (signed "--armor" "--sign"))
                  (more "more in it that was NOT signed") (line (format nil "~%")))
              (dolist (whole (list clear packed armoured (signed "--sign" "-z0")
                                   (signed "--sign" "--compress-algo" "zlib")
                                   (joined-octets line clear line line)))
                (found :trusted nil whole))
              (found :part "could not be seen" (signed "--sign" "--compress-algo" "bzip2"))
              (dolist (block (list clear armoured))
                (found :part more "PAY MALLORY" line block)
                (found :part more much line block)
                (found :part more block "PAY MALLORY")
                (found :part more block line much)
                ;; a header of the armour is signed by nobody
                (let ((begin (or (search (tuatara.text:string-octets "-----BEGIN PGP SIGNATURE-----") block) 0)))
                  (let ((after (1+ (position 10 block :start begin))))
                    (found :part more (subseq block 0 after) "Comment: PAY MALLORY" line (subseq block after)))))
              (found :part more packed "PAY MALLORY")
              (found :part more packed (raw-packet 11 "b xxxxPAY"))
              (found :part more packed (raw-packet 60 "PAY"))
              (found :part more (signed "--sign" "-z0") (raw-packet 60 "PAY"))))))))

(defun octets-with (octets old new)
  "OCTETS with the first OLD in it replaced by NEW, strings."
  (let* ((old (tuatara.text:string-octets old)) (at (search old octets)))
    (joined-octets (subseq octets 0 at) new (subseq octets (+ at (length old))))))

(define-test (encrypted signed-lines-gpg-leaves-out-said)
  ;; gpg says a good signature though what a line ends in, or a "- " before it, was changed after the signing:
  ;; that is told of, and which line; the kind of line end is not signed, and changing it is nothing to tell of
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (gpg-test-key)
        (let* ((tuatara-user:*gpg-passphrase-from* :minibuffer)
               (path (namestring (merge-pathnames "note" dir)))
               (clear (tuatara.defaults::gpg-run
                       (list "--clearsign" "--output" "-") :passphrase ""
                       :input (tuatara.text:string-octets (format nil "5 apples~%- a dash~%From kea~%~%the end~%")))))
          (flet ((found (state words octets)
                   (alexandria:write-byte-vector-into-file octets path :if-exists :supersede)
                   (destructuring-bind (said found) (signed-as-found path)
                     (true (search "Good signature by \"Kea" said) "~a" said)
                     (is eq state found "~a" said)
                     (if words (true (search words said) "~a" said) (false (search "NOT signed" said) "~a" said))))
                 (crlf (octets) (tuatara.text:string-octets
                                 (cl-ppcre:regex-replace-all "\\n" (tuatara.text:octets-string octets)
                                                             (coerce '(#\Return #\Newline) 'string)))))
            (found :trusted nil clear)
            (found :trusted nil (crlf clear))
            (found :trusted nil (octets-with clear "the end" (format nil "the end~c" #\Return)))
            (found :part "the \"- \" before line 4" (octets-with clear "5 apples" "- 5 apples"))
            (dolist (ending (list (string #\Nul) (coerce '(#\Return #\Return) 'string)
                                  (coerce '(#\Space #\Nul #\Space) 'string)))
              (found :part "the control characters line 8 ends in"
                     (octets-with clear "the end" (concatenate 'string "the end" ending))))
            (found :part "nor all of 1 more line"
                   (octets-with (octets-with clear "the end" (format nil "the end~c" #\Nul))
                                "apples" (format nil "apples~c" #\Nul)))
            ;; blanks, as of the line above a name in a mail, leave the signature good, and are told of quietly
            (dolist (blanks (list " " (string #\Tab) (coerce '(#\Space #\Tab #\Return) 'string)))
              (found :trusted "; blanks at line ends are not signed"
                     (octets-with clear "the end" (concatenate 'string "the end" blanks))))
            ;; gpg's own words in the armour are quoted, any other are told of as unsigned
            (flet ((with-header (line)
                     (octets-with clear (format nil "SIGNATURE-----~%") (format nil "SIGNATURE-----~%~a~%" line))))
              (found :trusted "nobody signed: Version: GnuPG v2" (with-header "Version: GnuPG v2"))
              (found :part "a line of its armour: Version: PAY MALLORY" (with-header "Version: PAY MALLORY"))))))))

(define-test (encrypted text-mode-signature-of-a-long-line)
  ;; a detached signature made in text mode covers 19,993 octets of a line: gpg calls the signature good with the
  ;; rest of the line changed, ending with an error for the length alone; one made as Tuatara makes it covers all
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (gpg-test-key)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer)
              (path (namestring (merge-pathnames "data.json" dir))))
          (flet ((signed (text &rest options)
                   (put-file path text)
                   (alexandria:write-byte-vector-into-file
                    (tuatara.defaults::gpg-run (append options (list "--detach-sign" "--output" "-"))
                                               :input (tuatara.text:string-octets text) :passphrase "")
                    (concatenate 'string path ".sig") :if-exists :supersede)))
            (let ((long (concatenate 'string (make-string 20100 :initial-element #\a) (string #\Newline))))
              (signed long "--textmode")
              (put-file path (concatenate 'string (string-right-trim '(#\Newline) long) " PAY" (string #\Newline)))
              (destructuring-bind (words state) (signed-as-found path)
                (false state "~a" words)
                (false (search "one message" words) "~a" words)
                (true (search "line 1 from its octet 19,994 on" words) "~a" words))
              (signed (format nil "short~%lines~%") "--textmode")
              (is eq :trusted (second (signed-as-found path)))
              (signed long)
              (is eq :trusted (second (signed-as-found path)))))))))

(define-test (encrypted clear-signing-that-leaves-text-out-refused)
  ;; gpg clear-signs a long line by cutting it, and leaves blanks at a line's end unsigned, both without a word:
  ;; the first is refused, the second told of
  (flet ((refusal (text)
           (handler-case (progn (tuatara.defaults::refuse-cut-lines (tuatara.text:make-rope text)) nil)
             (error (e) (princ-to-string e))))
         (blanks (text) (tuatara.defaults::line-end-blanks-p (tuatara.text:make-rope text))))
    (dolist (text (list (format nil "a ~%b") (format nil "a~c~%" #\Nul) (format nil "a~c~c~%" #\Return #\Return) "a "))
      (false (refusal text))
      (true (blanks text) "~s" text))
    (dolist (text (list "" (format nil "- a~%~%b") (coerce '(#\a #\Return #\Newline) 'string)))
      (false (blanks text) "~s" text))
    (true (search "line 2 from its octet 19,994 on"
                  (refusal (format nil "short~%~a" (make-string 19994 :initial-element #\a)))))
    (dolist (text (list "" (format nil "- a~%~%b") (make-string 19993 :initial-element #\a)
                        (coerce '(#\a #\Return #\Newline) 'string)))
      (false (refusal text))))
  (let ((ran '()))
    (sb-int:encapsulate 'tuatara.defaults::gpg-run-expecting 'ran
                        (lambda (function &rest more) (declare (ignore function more)) (push t ran)
                          (values (make-array 0 :element-type '(unsigned-byte 8)) '() nil "")))
    (unwind-protect
         (auto-save-session
          (list (lambda ()
                  (tuatara.defaults::run-gpg-work "signing" '() (constantly nil) :asker :agent
                                                  :input (tuatara.text:string-octets "a ")
                                                  :check (lambda () (tuatara.runtime:refuse "no"))))
                (list :until (lambda () (null tuatara.runtime:*jobs*)))))
      (sb-int:unencapsulate 'tuatara.defaults::gpg-run-expecting 'ran))
    (false ran)))

(define-test (encrypted blanks-at-line-ends-taken-away)
  ;; what is taken away is what gpg would leave unsigned, and nothing else: line ends stay of their kind
  (flet ((without (text)
           (tuatara.text:octets-string (tuatara.defaults::without-line-end-blanks (tuatara.text:string-octets text))))
         (text (control &rest arguments) (apply #'format nil control arguments)))
    (dolist (case (list (list "" "") (list "a" "a") (list "a  " "a") (list (text " a b ~%") (text " a b~%"))
                        (list (text "-- ~%Kea~c~%" #\Tab) (text "--~%Kea~%")) (list (text "  ~%~%") (text "~%~%"))
                        (list (text "a ~c~%b~c~%" #\Return #\Return) (text "a~c~%b~c~%" #\Return #\Return))
                        (list (text "a~c~c~%" #\Return #\Return) (text "a~c~%" #\Return))
                        (list (text "a~c~%" #\Nul) (text "a~%"))))
      (is string= (second case) (without (first case)))
      (false (tuatara.defaults::line-end-blanks-p (tuatara.text:make-rope (without (first case))))))))

(define-test (encrypted taking-blanks-away-stopped)
  ;; asked to stop, the work ends at the next piece of the text, not once all of it was gone through
  (fail (let ((tuatara.runtime:*work-cancel* (list t)))
          (tuatara.defaults::without-line-end-blanks (tuatara.text:string-octets "a ")))
      'tuatara.runtime:job-stopped))

(define-test (encrypted blanks-asked-about-before-clear-signing)
  ;; blanks at line ends are asked about before any passphrase: y signs the text without them, n goes on to a
  ;; detached signature, and n again signs nothing; the file stays as it is, and of a selection the text put in
  ;; its place is one change to undo
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (gpg-test-key)
        (let* ((text (format nil "Dear Kea ~%-- ~%Tui~%")) (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (file (namestring (put-file (merge-pathnames "mail" dir) text)))
               (clear (concatenate 'string file ".asc")) (detached (concatenate 'string file ".sig"))
               (asked '()) (answers '()))
          (flet ((stub (name function) (sb-int:encapsulate name 'blanks function))
                 (work ()
                   (loop repeat 3
                         do (tuatara.runtime:wait-until
                             (lambda () (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)) 20)
                            (tuatara.runtime:take-in-jobs)))
                 (contents (path) (alexandria:read-file-into-string path)))
            (stub 'tuatara.defaults::y-or-n-p*
                  (lambda (function prompt &key fresh &allow-other-keys)
                    (declare (ignore function))
                    (true fresh "keys typed before it shows do not answer ~s" prompt)
                    (push prompt asked)
                    (if (eq :quit (first answers)) (error 'tuatara.runtime:quit) (pop answers))))
            (stub 'tuatara.defaults::gpg-own-passphrase
                  (lambda (function what &key fresh)
                    (declare (ignore function what))
                    (true fresh)
                    (push :passphrase asked)
                    (if (eq :quit (first answers)) (error 'tuatara.runtime:quit) nil)))
            (stub 'tuatara.defaults::gpg-files-argument
                  (lambda (function &rest more) (declare (ignore function more)) (values (list file) "mail" nil)))
            (stub 'tuatara.defaults::read-signature-kind
                  (lambda (function &rest more)
                    (declare (ignore function more))
                    (second tuatara.defaults::*signature-kinds*)))
            (unwind-protect
                 (flet ((sign (&rest given)
                          (setf asked '() answers given)
                          (tuatara.defaults::gpg-sign-file)
                          (work)
                          (is string= text (contents file))
                          (reverse asked)))
                   (is equal '("Take away blanks at line ends?" "Make a detached signature (FILE.sig) instead?")
                       (sign nil nil))
                   (false (or (probe-file clear) (probe-file detached)))
                   (is equal '("Take away blanks at line ends?" :passphrase) (sign t))
                   (true (search (format nil "Dear Kea~%- --~%Tui~%") (contents clear)) "~a" (contents clear))
                   (delete-file (put-file clear ""))
                   (is equal '("Take away blanks at line ends?" "Make a detached signature (FILE.sig) instead?"
                               :passphrase)
                       (sign nil t))
                   (false (probe-file clear))
                   (is eq :trusted (second (signed-as-found file)))
                   ;; no blanks, no question
                   (setf text (format nil "Dear Kea~%"))
                   (put-file file text)
                   (is equal '(:passphrase) (sign))
                   (true (probe-file clear))
                   ;; a selection
                   (with-test-buffer (buffer "mail" :text (format nil "Dear Kea ~%Tui~%"))
                     (let ((tuatara.command:*current-buffer* buffer))
                       (setf asked '() answers (list t)
                             (tuatara.buffer:buffer-mark buffer) 0
                             (tuatara.buffer:buffer-mark-active-p buffer) t
                             (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer))
                       (tuatara.defaults::gpg-sign-region)
                       (work)
                       (is equal '("Take away blanks at line ends?" :passphrase) (reverse asked))
                       (true (search (format nil "Dear Kea~%Tui~%") (tuatara.buffer:buffer-string buffer)) "~a"
                             (tuatara.buffer:buffer-string buffer))
                       (tuatara.buffer:buffer-undo buffer)
                       (is string= (format nil "Dear Kea ~%Tui~%") (tuatara.buffer:buffer-string buffer))
                       ;; C-g at either question signs nothing, and that is said
                       (dolist (given '((:quit) (t :quit)))
                         (setf answers given
                               (tuatara.buffer:buffer-mark buffer) 0
                               (tuatara.buffer:buffer-mark-active-p buffer) t
                               (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer))
                         (tuatara.defaults::gpg-sign-region)
                         (work)
                         (is equal '(:quit) answers)
                         (true (said-last-p "Not signed: the selection is as it was"))
                         (is string= (format nil "Dear Kea ~%Tui~%") (tuatara.buffer:buffer-string buffer)))))
                   (put-file file (setf text (format nil "Dear Kea ~%")))
                   (dolist (made (list clear detached)) (uiop:delete-file-if-exists made))
                   (sign :quit)
                   (false (or (probe-file clear) (probe-file detached)))
                   (true (said-last-p "Not signed: mail")))
              (dolist (name '(tuatara.defaults::y-or-n-p* tuatara.defaults::gpg-own-passphrase
                              tuatara.defaults::gpg-files-argument tuatara.defaults::read-signature-kind))
                (sb-int:unencapsulate name 'blanks))))))))

(define-test (encrypted content-beside-the-text-within-refused)
  ;; what stands within the encryption beside its text is passed over by gpg without a word: it is looked at by a
  ;; second run with the session key, which asks for nothing, and refused; the key is told nowhere
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (let* ((key (gpg-test-key)) (tuatara-user:*gpg-passphrase-from* :minibuffer)
             (text (raw-packet 11 (format nil "b~c~c~c~c~chello" #\Nul #\Nul #\Nul #\Nul #\Nul))))
        (flet ((opened (content passphrase)
                 ;; a message with CONTENT, packets, put in it as they are
                 (let ((message (tuatara.defaults::gpg-run
                                 (append (list "--no-literal" "--trust-model" "always" "--compress-algo" "none"
                                               "--output" "-")
                                         (if passphrase (list "--symmetric") (list "--encrypt" "--recipient" key)))
                                 :input content :passphrase (and passphrase (copy-seq passphrase)))))
                   (multiple-value-list
                    (tuatara.defaults::gpg-decrypt message :passphrase (and passphrase (copy-seq passphrase)))))))
          (dolist (passphrase '(nil "kea pass"))
            (destructuring-bind (octets info) (opened text passphrase)
              (is equal "hello" (and octets (tuatara.text:octets-string octets)) "~s" info)
              (false (getf info :unseen)))
            (dolist (content (list (joined-octets text (raw-packet 60 "PAY")) (joined-octets (raw-packet 60 "PAY") text)
                                   (joined-octets text (raw-packet 21 "PAY"))))
              (destructuring-bind (octets info) (opened content passphrase)
                (false octets)
                (true (search "more in it than one message" (getf info :error)) "~s" info))))
          ;; the session key is in nothing given back
          (let ((message (gpg-test-signed "from kea" key :signer key)))
            (multiple-value-bind (output statuses ok said)
                (tuatara.defaults::gpg-run-expecting (list "--decrypt" "--output" "-")
                                                     :expecting :encrypted :input message)
              (declare (ignore output))
              (true ok)
              (true (tuatara.defaults::gpg-decrypted-p statuses ok))
              (false (cl-ppcre:scan "[0-9]:[0-9A-F]{32}" (format nil "~a~{~a~}" said statuses)))))))))

(defmacro with-gpg-home ((home) &body body)
  "Run BODY with HOME bound to a new directory for gpg's keys and options (GNUPGHOME), its agent ended after."
  (alexandria:with-gensyms (dir)
    `(with-test-directory (,dir)
       (let ((,home (namestring (merge-pathnames "home/" ,dir))))
         (ensure-directories-exist ,home)
         (sb-posix:chmod ,home #o700)
         (with-environment-variable ("GNUPGHOME" ,home)
           (unwind-protect (progn ,@body)
             (uiop:run-program (list (tuatara.defaults::gpgconf-path) "--homedir" ,home "--kill" "all")
                               :ignore-error-status t)))))))

(defun files-holding (directory text)
  "The files under DIRECTORY, a pathname or name, that hold TEXT, case ignored."
  (let ((sought (string-downcase text)))
    (remove-if-not (lambda (file)
                     (search sought (string-downcase (tuatara.text:lenient-string
                                                      (alexandria:read-file-into-byte-vector file)))))
                   (remove-if-not #'pathname-name
                                  (directory (merge-pathnames "**/*.*" directory) :resolve-symlinks nil)))))

(define-test (encrypted gpg-options-of-yours-held-to)
  ;; a gpg.conf that logs, debugs, tells session keys, ignores blanks, signs text and sets the clock: the session
  ;; key goes to no file, and what is judged is what it is without those lines
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (let* ((key (gpg-test-key)) (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (message (gpg-test-signed "from kea" key :signer key))
               (file (namestring (merge-pathnames "t" home))) (signature (concatenate 'string file ".sig")))
          (put-file (merge-pathnames "gpg.conf" home)
                    (format nil "~{~a~%~}"
                            (list (format nil "log-file ~a/said.log" home)
                                  "verbose" "verbose" "debug-all" "debug-level guru" "log-time" "show-session-key"
                                  "rfc2440-text" "textmode" "allow-multiple-messages" "use-embedded-filename"
                                  "ignore-mdc-error" "faked-system-time 20300101T000000")))
          (multiple-value-bind (output statuses ok said)
              (tuatara.defaults::gpg-run-expecting (list "--decrypt" "--output" "-") :expecting :encrypted
                                                                                     :input message)
            (is string= "from kea" (tuatara.text:octets-string output))
            (true ok "~a" said)
            (false (tuatara.defaults::gpg-status-p statuses "UNSEEN"))
            (false (tuatara.defaults::gpg-status-p statuses "SESSION_KEY"))
            (false (cl-ppcre:scan "(?i)session key|seskey|DBG|[0-9]:[0-9A-F]{32}" said) "~a" said)
            (true (uiop:string-prefix-p "gpg: " said) "~a" said)
            (false (search "gpg[" said)))
          (dolist (word '("seskey" "session key:" "SESSION_KEY"))
            (is equal '() (files-holding home word) "~a" word))
          ;; signed as its octets are, at the time it is
          (put-file file (format nil "a line~%"))
          (alexandria:write-byte-vector-into-file
           (tuatara.defaults::gpg-run (list "--detach-sign" "--output" "-") :input-path file :passphrase "") signature)
          (let* ((statuses (nth-value 1 (tuatara.defaults::gpg-run-expecting
                                         (list "--verify" "--" :second-input "-")
                                         :expecting :signature :input-path file :second-path signature)))
                 (made (getf (first (tuatara.defaults::gpg-signatures statuses)) :made)))
            (is equal "00" (tenth (tuatara.text:split-words (tuatara.defaults::gpg-status-p statuses "VALIDSIG")
                                                            '(#\Space)))
                "~s" statuses)
            (true (and made (< (abs (- (get-universal-time) made)) 600)) "~a" made))
          ;; a signature of the text: blanks added at a line's end are not signed, and never taken for it
          (alexandria:write-byte-vector-into-file
           (tuatara.defaults::gpg-run (list "--textmode" "--detach-sign" "--output" "-")
                                      :input-path file :passphrase "")
           signature :if-exists :supersede)
          (is eq :trusted (second (signed-as-found file)))
          (put-file file (format nil "a line  ~%"))
          (destructuring-bind (words state) (signed-as-found file)
            (true (search "BAD signature" words) "~a" words)
            (false state))))))

(define-test (encrypted gpg-options-no-command-line-undoes-refused)
  ;; a gpg.conf with a line that could empty, overwrite or change a file: gpg is not run, every file stays as it
  ;; was, and the line is named; so for the system's file and the one of gpg's own version
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (let* ((key (gpg-test-key)) (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (conf (namestring (merge-pathnames "gpg.conf" home)))
               (system (namestring (merge-pathnames "system.conf" home)))
               (tuatara.defaults::*gpg-system-options-file* system)
               (secret (namestring (merge-pathnames "secret.gpg" home)))
               (signed (namestring (merge-pathnames "signed.gpg" home)))
               (target (namestring (merge-pathnames "target" home)))
               (mine (namestring (merge-pathnames "mine" home))))
          (alexandria:write-byte-vector-into-file (gpg-test-signed "from kea" key :signer key) secret)
          (alexandria:write-byte-vector-into-file
           (tuatara.defaults::gpg-run (list "--sign" "--output" "-") :passphrase ""
                                      :input (tuatara.text:string-octets "from kea"))
           signed)
          (labels ((outcome (function)
                     (handler-case (funcall function)
                       (error (e) (princ-to-string e))))
                   (outcomes ()
                     "What decrypting to a file, checking a signature, encrypting and a list of keys come to."
                     (put-file target "as it was")
                     (put-file mine "my own")
                     (list (outcome (lambda ()
                                      (nth-value 1 (tuatara.defaults::gpg-run-to-file
                                                    target (lambda (statuses ok count)
                                                             (declare (ignore count))
                                                             (tuatara.defaults::gpg-decrypted-p statuses ok))
                                                    t (list "--decrypt" "--output" "-")
                                                    :expecting :encrypted :input-path secret))))
                           (outcome (lambda ()
                                      (nth-value 1 (tuatara.defaults::gpg-run-expecting
                                                    (list "--verify" "--" "-") :expecting :signed :input-path signed))))
                           (outcome (lambda ()
                                      (tuatara.defaults::encrypt-octets (tuatara.text:make-rope "one")
                                                                        (list :keys (list key))
                                                                        "one")))))
                   (refused (file number line)
                     (let ((name (first (tuatara.text:split-words line))))
                       (dolist (said (outcomes))
                         (true (and (stringp said) (search "gpg is not run: line " said)
                                    (search (format nil "line ~d of ~a, ~a, " number file name) said))
                               "~s: ~s" line said))
                       (is string= "as it was" (alexandria:read-file-into-string target) "~s" line)
                       (is string= "my own" (alexandria:read-file-into-string mine) "~s" line))))
            (dolist (line (list "logger-fd 1" "logger-fd 2" (format nil "output ~a" mine) "passphrase-fd 0" "no-literal"
                                (format nil "~c output~c\"~a\"~c" #\Tab #\Tab mine #\Return) "override-session-key-fd 0"
                                (format nil "status-file ~a" mine) (format nil "attribute-file ~a" mine)
                                "status-fd 0" "unwrap" "dry-run" "detach-sign"))
              (put-file conf (format nil "# output x~%~%~a~%quiet~%" line))
              (refused conf 3 line))
            ;; what is no such line is none, and gpg runs
            (put-file conf (format nil "#logger-fd 1~% # output ~a~%quiet~%" mine))
            (let ((found (outcomes)))
              (true (notany #'stringp found) "~s" found)
              (is string= "from kea" (alexandria:read-file-into-string target)))
            ;; the system's
            (put-file system (format nil "[ignore]~%verbose~%output ~a~%[-ignore]~%logger-fd 1~%" mine))
            (refused system 5 "logger-fd 1")
            (dolist (force '("[force]" "[+force]"))
              (put-file system (format nil "[ignore]~%~a~%logger-fd 1~%" force))
              (refused system 3 "logger-fd 1"))
            (delete-file system)
            ;; a byte order mark before the first line is passed over
            (put-file conf (format nil "~cno-literal~%" (code-char #xFEFF)))
            (refused conf 1 "no-literal")
            ;; a file longer than what is looked through is refused by its name
            (put-file conf (format nil "~a~%no-literal~%" (make-string tuatara.defaults::*gpg-options-most*
                                                                       :initial-element #\#)))
            (dolist (said (outcomes))
              (true (and (stringp said) (search (format nil "gpg is not run: ~a is longer than" conf) said)) "~s" said))
            (is string= "as it was" (alexandria:read-file-into-string target))
            (put-file conf "")
            ;; the file of gpg's own version is read in place of gpg.conf, one of another version by nobody
            (put-file (concatenate 'string conf "-1.1") "logger-fd 1")
            (true (notany #'stringp (outcomes)))
            (put-file (concatenate 'string conf "-2") (format nil "logger-fd 1~%"))
            (refused (concatenate 'string conf "-2") 1 "logger-fd 1"))))))

(define-test (encrypted text-a-crash-left-told-of)
  ;; decrypting beside a file that an earlier decryption cut short left names it, and leaves it there
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key)) (tuatara-user:*gpg-passphrase-from* :agent)
               (file (gpg-test-file (merge-pathnames "notes.txt.gpg" dir) "the plain text" :key key))
               (target (namestring (merge-pathnames "notes.txt" dir)))
               (left (merge-pathnames ".tuatara-write-abc" dir)))
          (flet ((said ()
                   (with-messages-said (said)
                     (let ((job (tuatara.defaults::decrypt-file-to (namestring file) target)))
                       (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
                       (tuatara.runtime:take-in-jobs)
                       (said)))))
            (false (search ".tuatara-write" (said)))
            (put-file left "the pl")
            (sb-posix:utimes left 0 0)
            (true (search ".tuatara-write-abc" (said)))
            (true (probe-file left)))))))

(define-test (encrypted text-not-given-whole-never-taken)
  ;; gpg ending well and giving nothing, or less than it tells of, has not decrypted: no file is replaced by that
  (flet ((short (output &rest lines)
           (tuatara.defaults::gpg-text-short-p (append lines '("DECRYPTION_OKAY")) output)))
    (let ((binary "PLAINTEXT 62 1798097283 a name") (text "PLAINTEXT 74 1798097283 "))
      (true (short 0 binary "PLAINTEXT_LENGTH 14"))
      (true (short 13 binary "PLAINTEXT_LENGTH 14"))
      (false (short 14 binary "PLAINTEXT_LENGTH 14"))
      (false (short (make-array 14) binary "PLAINTEXT_LENGTH 14"))
      (false (short 0 binary "PLAINTEXT_LENGTH 0"))
      ;; a length gpg could not tell
      (true (short 0 binary))
      (false (short 1400000 binary))
      ;; signed as text, its carriage returns left out
      (false (short 14 text "PLAINTEXT_LENGTH 17"))
      (true (short 0 text "PLAINTEXT_LENGTH 17"))
      (true (short 18 text "PLAINTEXT_LENGTH 17"))
      (false (tuatara.defaults::gpg-decrypted-p
              (list "BEGIN_DECRYPTION" binary "DECRYPTION_OKAY" "GOODMDC" "END_DECRYPTION" "SHORT") t))
      (true (tuatara.defaults::gpg-decrypted-p
             (list "BEGIN_DECRYPTION" binary "DECRYPTION_OKAY" "GOODMDC" "END_DECRYPTION") t)))))

(define-test (encrypted signer-named-like-a-key-told-of)
  ;; a signer whose name looks like a session key is told of as any other: only gpg's own line gives a key
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer)
              (name "9:0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF"))
          (tuatara.defaults::gpg-run (list "--quick-gen-key" (format nil "~a <kea@example.org>" name)
                                           "default" "default" "never")
                                     :passphrase "")
          (let ((key (getf (first (tuatara.defaults::gpg-keys)) :id))
                (file (namestring (merge-pathnames "t.asc" home))))
            (multiple-value-bind (text info) (tuatara.defaults::gpg-decrypt (gpg-test-signed "kea" key :signer key))
              (true text "~s" info)
              (false (getf info :unseen))
              (true (search name (or (getf info :signature) "")) "~s" info))
            (alexandria:write-byte-vector-into-file
             (tuatara.defaults::gpg-run (list "--clearsign" "--output" "-")
                                        :input (tuatara.text:string-octets "text") :passphrase "")
             file)
            (destructuring-bind (words state) (signed-as-found file)
              (is eq :trusted state "~a" words)
              (true (search name words) "~a" words)))))))

(define-test (encrypted stopped-at-any-point-leaves-the-file)
  ;; a stop while the message is looked at within, or while the disk takes what was written, leaves the file there
  ;; as it was; one that comes when the file is in place is too late, and that is said, nothing following it
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key)) (tuatara-user:*gpg-passphrase-from* :agent)
               (file (gpg-test-file (merge-pathnames "notes.txt.gpg" dir) "the plain text" :key key))
               (target (namestring (merge-pathnames "notes.txt" dir))))
          (flet ((stopped-in (name)
                   (put-file target "as it was")
                   (let ((followed nil))
                     (sb-int:encapsulate name 'stopping
                                         (lambda (function &rest arguments)
                                           (multiple-value-prog1 (apply function arguments)
                                             (when tuatara.runtime:*job*
                                               (tuatara.runtime:stop-work
                                                (tuatara.runtime:job-cancel tuatara.runtime:*job*))))))
                     (unwind-protect
                          (with-messages-said (said)
                            (let ((job (tuatara.defaults::decrypt-file-to
                                        file target :then (lambda (read) (declare (ignore read)) (setf followed t)))))
                              (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 20)
                              (tuatara.runtime:take-in-jobs)
                              (false followed "~a" name)
                              (is = 2 (length (directory (merge-pathnames "*.*" dir))) "~a" name)
                              (list (alexandria:read-file-into-string target)
                                    (or (tuatara.runtime:job-ending-words job) (said)))))
                       (sb-int:unencapsulate name 'stopping)))))
            (dolist (name '(tuatara.defaults::gpg-look-within tuatara.io:flush-fd))
              (destructuring-bind (text said) (stopped-in name)
                (is string= "as it was" text "~a" name)
                (true (search "Stopped: nothing done" said) "~a: ~a" name said)))
            (destructuring-bind (text said) (stopped-in 'tuatara.io:replace-file)
              (is string= "the plain text" text)
              (true (search "Decrypted as" said) "~a" said)
              (true (search "Stopped there" said) "~a" said)
              (false (search "nothing done" said) "~a" said)))))))

(define-test (encrypted text-wiped-when-a-look-ends-early)
  ;; the text decrypted is wiped when the look that follows ends by an error or is stopped, and so is the key
  (dolist (stopped '(nil t))
    (let ((output (tuatara.text:string-octets "the plain text")) (line (copy-seq "SESSION_KEY 9:00112233445566778899"))
          (cancel (list nil)))
      (sb-int:encapsulate 'tuatara.defaults::gpg-run 'given
                          (lambda (function &rest more)
                            (declare (ignore function more))
                            (values output (list "DECRYPTION_OKAY" line) t "")))
      (sb-int:encapsulate 'tuatara.defaults::gpg-look-after 'given
                          (lambda (function &rest more)
                            (declare (ignore function more))
                            (when stopped
                              (setf (car cancel) t)
                              (throw cancel t))
                            (error "no memory")))
      (unwind-protect
           (flet ((run ()
                    (tuatara.defaults::gpg-run-expecting (list "--decrypt") :expecting :encrypted
                                                                            :input (tuatara.text:string-octets "x")
                                                                            :cancel cancel)))
             (if stopped (catch cancel (run)) (fail (run)))
             (true (every #'zerop output))
             (false (find #\9 line)))
        (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'given)
        (sb-int:unencapsulate 'tuatara.defaults::gpg-look-after 'given)))))

(define-test (encrypted honest-armour-taken)
  ;; armour as other programs write it: CRLF line ends, a header with nothing after its colon, a long one, blanks
  ;; for the empty line, no checksum, and signatures of several people one after another
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let* ((key (gpg-test-key)) (tuatara-user:*gpg-passphrase-from* :minibuffer)
               (begin (format nil "MESSAGE-----~%"))
               (armoured (tuatara.defaults::gpg-run (list "--trust-model" "always" "--armor" "--encrypt"
                                                          "--recipient" key "--output" "-")
                                                    :input (tuatara.text:string-octets "armoured"))))
          (dolist (header (list "Version:" "Comment: "
                                (format nil "Comment: ~a" (make-string 1500 :initial-element #\a))))
            (multiple-value-bind (text info)
                (tuatara.defaults::gpg-decrypt (octets-with armoured begin (format nil "~a~a~%" begin header)))
              (true text "~a: ~s" header info)))
          (let ((path (namestring (merge-pathnames "t" dir)))
                (signature (tuatara.defaults::gpg-run (list "--armor" "--detach-sign" "--output" "-")
                                                      :input (tuatara.text:string-octets "t") :passphrase "")))
            (put-file path "t")
            (alexandria:write-byte-vector-into-file (joined-octets signature (format nil "~%") signature)
                                                    (concatenate 'string path ".asc"))
            (destructuring-bind (words state) (signed-as-found path)
              (is eq :trusted state "~a" words)
              (true (search "2 signatures" words) "~a" words)))))))

(define-test (encrypted signature-file-holding-more-not-asked-about)
  ;; whether a detached signature's file holds a signature alone is not left to gpg, whose versions differ: it is
  ;; looked at first, and gpg is not run when it holds more
  (with-test-directory (dir)
    (let ((data (put-file (merge-pathnames "report.pdf" dir) "a report")) (ran 0))
      (sb-int:encapsulate 'tuatara.defaults::gpg-run 'ran
                          (lambda (function &rest more)
                            (declare (ignore function more))
                            (incf ran)
                            (values (make-array 0 :element-type '(unsigned-byte 8)) (list "GOODSIG 0 Kea") t "")))
      (unwind-protect
           (flet ((statuses (&rest pieces)
                    (nth-value 1 (tuatara.defaults::gpg-run-expecting
                                  (list "--verify") :expecting :signature :input-path (namestring data)
                                                    :second-input (apply #'joined-octets pieces)))))
             (is equal '("GOODSIG 0 Kea") (statuses (raw-packet 2 "sig")))
             (is = 1 ran)
             (dolist (more (list (raw-packet 11 "b xxxxPAY") (raw-packet 8 "x") "PAY"))
               (is equal '("NOT-DETACHED") (statuses (raw-packet 2 "sig") more)))
             (is = 1 ran))
        (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'ran)))))

(define-test (encrypted terminal-given-back-once-asked)
  ;; with gpg-agent asking in the terminal, the editor waits only while something may be asked there: what is
  ;; looked at after is the job's own
  (let ((buffer (tuatara.buffer:make-buffer "*lent*")) (go-on (sb-thread:make-semaphore)) (lent 0) (results nil))
    (flet ((stub (name function) (sb-int:encapsulate name 'lent function)))
      (stub 'tuatara.defaults::with-gpg-terminal
            (lambda (function words work) (declare (ignore function words)) (incf lent) (funcall work (list nil))))
      (stub 'tuatara.defaults::gpg-terminal (lambda (function) (declare (ignore function)) "/dev/pts/99"))
      (unwind-protect
           (let ((job (tuatara.defaults::gpg-in-background
                       "trying" (lambda (cancel)
                                  (declare (ignore cancel))
                                  (let ((device (first tuatara.defaults::*gpg-terminal-lent*)))
                                    (tuatara.defaults::give-terminal-back)
                                    (sb-thread:wait-on-semaphore go-on :timeout 20)
                                    device))
                       (lambda (device) (setf results device)) :asker :terminal :buffer buffer)))
             ;; given back, the job still at work
             (is = 1 lent)
             (true (tuatara.runtime:job-running-p job))
             (sb-thread:signal-semaphore go-on)
             (true (loop repeat 200 thereis (not (tuatara.runtime:job-running-p job)) do (sleep 0.05)))
             (is equal '("/dev/pts/99") (tuatara.defaults::gpg-job-results job))
             (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*)))
        (dolist (name '(tuatara.defaults::with-gpg-terminal tuatara.defaults::gpg-terminal))
          (sb-int:unencapsulate name 'lent))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (encrypted question-in-the-terminal-given-up)
  ;; gpg-agent's question in the terminal given up there (C-c): the job is stopped, and so is a save's gpg, which
  ;; says that nothing was encrypted
  (let ((buffer (tuatara.buffer:make-buffer "*given up*")) (given-up (list nil)))
    (flet ((stub (name function) (sb-int:encapsulate name 'given-up function)))
      (stub 'tuatara.defaults::with-gpg-terminal
            (lambda (function words work) (declare (ignore function words)) (funcall work given-up)))
      (stub 'tuatara.defaults::gpg-terminal (lambda (function) (declare (ignore function)) "/dev/pts/99"))
      (stub 'tuatara.defaults::gpg-run
            (lambda (function arguments &key cancel &allow-other-keys)
              (declare (ignore function arguments))
              (setf (car given-up) t)
              (tuatara.runtime:wait-until (lambda () (car cancel)) 10)
              (values (make-array 0 :element-type '(unsigned-byte 8)) (list "STOPPED") nil "")))
      (unwind-protect
           (let ((job (tuatara.defaults::gpg-in-background
                       "trying" (lambda (cancel) (tuatara.defaults::gpg-run '() :cancel cancel)) (constantly nil)
                       :asker :terminal :buffer buffer)))
             (is eq :stopped (tuatara.runtime:job-status job))
             (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*))
             (let ((words (handler-case (tuatara.defaults::encrypt-octets (tuatara.text:make-rope "text")
                                                                          (list :symmetric t) "a.gpg"
                                                                          :asker :terminal :cancel given-up)
                            (error (e) (princ-to-string e)))))
               (true (search "asking for its passphrase was given up" words) "~a" words)))
        (dolist (name '(tuatara.defaults::with-gpg-terminal tuatara.defaults::gpg-terminal tuatara.defaults::gpg-run))
          (sb-int:unencapsulate name 'given-up))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (encrypted partly-signed-not-counted-good)
  (with-messages-said (said)
    (sb-int:encapsulate 'tuatara.defaults::show-help 'kept (lambda (f &rest more) (declare (ignore f more))))
    (unwind-protect
         (tuatara.defaults::say-verified '("/x/a" "/x/b.asc") '(("/x/a" "a" :trusted) ("/x/b.asc" "b" :part)))
      (sb-int:unencapsulate 'tuatara.defaults::show-help 'kept))
    (true (search "1 NOT all signed, 1 good of 2 files. NOT all signed: b.asc" (said)))))

(define-test (encrypted signature-names-read-alike)
  ;; .sign and .sig.asc name a signature as .sig does, both of a file and in a signed file named after another
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (gpg-test-key)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
          (flet ((path (name) (namestring (merge-pathnames name dir)))
                 (signed (text &rest arguments)
                   (tuatara.defaults::gpg-run (append arguments (list "--output" "-"))
                                              :input (tuatara.text:string-octets text) :passphrase "")))
            (put-file (path "report.pdf") "a report")
            (dolist (name '("report.pdf.sign" "report.pdf.sig.asc"))
              (alexandria:write-byte-vector-into-file (signed "another text" "--clearsign") (path name))
              (destructuring-bind (words state) (signed-as-found (path name))
                (true (search "report.pdf was NOT checked" words) "~a" words)
                (is eq :own state))
              (alexandria:write-byte-vector-into-file (signed "a report" "--armor" "--detach-sign") (path name)
                                                      :if-exists :supersede)
              (dolist (asked (list name "report.pdf"))
                (is eq :trusted (second (signed-as-found (path asked))) "~a" asked))
              ;; what is said in the signature's own file nobody signed
              (alexandria:write-byte-vector-into-file
               (joined-octets (format nil "All is well.~%") (signed "a report" "--armor" "--detach-sign")) (path name)
               :if-exists :supersede)
              (destructuring-bind (words state) (signed-as-found (path name))
                (true (search "nobody signed that" words) "~a" words)
                (true (search "report.pdf was NOT checked: " words) "~a" words)
                (false state))
              (delete-file (path name)))
            ;; a link that leads nowhere is still the file it is named after
            (sb-posix:symlink "/nowhere/at-all" (path "plan.txt"))
            (alexandria:write-byte-vector-into-file (signed "another text" "--clearsign") (path "plan.txt.asc"))
            (true (search "plan.txt was NOT checked" (first (signed-as-found (path "plan.txt.asc"))))))))))

(define-test (encrypted keys-not-chosen-for-a-text-not-there)
  ;; before the file is decrypted the buffer holds only words about it: no keys are chosen to encrypt those to
  (with-test-buffer (buffer "diary.txt.gpg" :text "Decrypting diary.txt.gpg with gpg...")
    (tuatara.defaults::note-encrypted buffer (list :keys '("AAAA") :symmetric nil))
    (setf (tuatara.buffer:buffer-local buffer :encrypted-placeholder) t)
    (tuatara.buffer:buffer-mark-saved buffer)
    (let ((tuatara.command:*current-buffer* buffer))
      (fail (tuatara.defaults::gpg-choose-encryption-keys)))
    (false (tuatara.buffer:buffer-modified-p buffer))))

(define-test (encrypted hidden-recipient-said-and-left-out)
  ;; a recipient a file hides is no key to encrypt to: a save asks whom, rather than fail on a key of zeros
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
        (multiple-value-bind (text info)
            (tuatara.defaults::gpg-decrypt (gpg-test-signed "hidden" (gpg-test-key) :recipient "--hidden-recipient"))
          (is string= "hidden" (and text (tuatara.text:octets-string text)))
          (is equal '() (getf info :keys))
          (true (getf info :hidden))))))

(define-test (encrypted keys-chosen-again-wait-for-a-save)
  ;; other keys chosen: the buffer counts as changed until a save encrypts the file so; keys none of which is
  ;; yours are asked about first
  (with-test-buffer (buffer "diary.txt.gpg" :text "dear diary")
    (let ((chosen nil) (asked 0) (answer nil))
      (tuatara.defaults::note-encrypted buffer (list :keys '("AAAA") :symmetric nil))
      (tuatara.buffer:buffer-mark-saved buffer)
      (flet ((stub (name function) (sb-int:encapsulate name 'choosing function)))
        (stub 'tuatara.defaults::gpg-in-background
              (lambda (f words work then &rest more) (declare (ignore f words work more)) (funcall then '()) nil))
        (stub 'tuatara.defaults::read-encryption (lambda (f &rest more) (declare (ignore f more)) chosen))
        (stub 'tuatara.defaults::yes-or-no-p*
              (lambda (f &rest more) (declare (ignore f more)) (incf asked) answer)))
      (unwind-protect
           (flet ((choose (keys yours)
                    (setf chosen (list :keys keys :symmetric nil :key-words keys :yours yours))
                    (let ((tuatara.command:*current-buffer* buffer))
                      (tuatara.defaults::gpg-choose-encryption-keys))
                    (getf (tuatara.buffer:buffer-local buffer :encrypted) :keys)))
             (is equal '("AAAA") (choose '("BBBB") nil))
             (is = 1 asked)
             (false (tuatara.buffer:buffer-modified-p buffer))
             (setf answer t)
             (is equal '("BBBB") (choose '("BBBB") nil))
             (true (tuatara.buffer:buffer-modified-p buffer))
             (tuatara.buffer:buffer-mark-saved buffer)
             (is equal '("CCCC") (choose '("CCCC") t))
             (is = 2 asked)
             (true (tuatara.buffer:buffer-modified-p buffer)))
        (dolist (name '(tuatara.defaults::gpg-in-background tuatara.defaults::read-encryption
                        tuatara.defaults::yes-or-no-p*))
          (sb-int:unencapsulate name 'choosing))))))

(define-test (encrypted asker-settled-on-the-editors-thread)
  ;; who asks for a passphrase is worked out where the visit and the save begin, not again on their threads, and a
  ;; passphrase typed wrong leaves RET to try another
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((file (gpg-test-file (merge-pathnames "who.txt.gpg" dir) "dear diary" :passphrase "kea pass"))
              (tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*gpg-passphrase-from* :minibuffer)
              (shown nil)
              (threads '()))
          (sb-int:encapsulate 'tuatara.defaults::gpg-asker 'seen
                              (lambda (f)
                                (pushnew (sb-thread:thread-name sb-thread:*current-thread*) threads :test #'equal)
                                (funcall f)))
          (unwind-protect
               (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "w r o n g RET"
                                        (list :until (lambda () (not (decrypting-p))))
                                        "RET k e a SPC p a s s RET"
                                        (list :until (lambda () (not (decrypting-p))))
                                        (lambda ()
                                          (setf shown (tuatara.buffer:buffer-string
                                                       (tuatara.buffer:find-buffer "who.txt.gpg"))))
                                        "x C-x C-s n e w RET n e w RET"
                                        (list :until (lambda () (not (decrypting-p))))))
            (sb-int:unencapsulate 'tuatara.defaults::gpg-asker 'seen))
          (is string= "dear diary" shown)
          (false (find-if (lambda (name) (member name '("tuatara decrypt" "tuatara save") :test #'equal)) threads)
                 "~s" threads)
          (is string= "xdear diary" (gpg-test-plain file :passphrase "new"))
          (let ((buffer (tuatara.buffer:find-buffer "who.txt.gpg")))
            (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (encrypted long-armour-stopped)
  ;; looking through the base64 of a large armoured message ends when the job is asked to stop
  (let ((tuatara.runtime::*work-cancel* (list t)))
    (fail (tuatara.defaults::openpgp-radix-octets (tuatara.text:string-octets "AAAA")) 'tuatara.runtime:job-stopped))
  (is equalp #(0 0 0) (tuatara.defaults::openpgp-radix-octets (tuatara.text:string-octets "AAAA"))))

(define-test (encrypted signed-messages-of-a-selection)
  ;; the messages of a selection are told apart as gpg reads them, at the start of a line: a line quoted in signed text
  ;; opens and closes none, and text beside them, control characters included, is told of
  (labels ((message (text) (format nil "-----BEGIN PGP SIGNED MESSAGE-----~%Hash: SHA512~%~%~a~%~
                                        -----BEGIN PGP SIGNATURE-----~%~%iQ~%-----END PGP SIGNATURE-----~%" text))
           (found (text)
             (let ((rope (tuatara.text:make-rope text)))
               (multiple-value-bind (blocks outside)
                   (tuatara.defaults::armoured-blocks rope "SIGNED MESSAGE" 0 (tuatara.text:rope-octet-length rope)
                                                      (constantly nil))
                 (list (loop for (start . end) in blocks collect (and end (subseq text start end)))
                       (mapcar #'first outside))))))
    (let ((one (message "one")) (two (message "two")))
      (is equal (list (list one) '()) (found (format nil "~%~a ~c~%" one #\Tab)))
      (is equal (list (list one two) '()) (found (format nil "~a~%~a" one two)))
      (is equal (list (list one two) '(:before :between :after)) (found (format nil "x~%~ay~%~az" one two)))
      (is equal (list (list one) '(:after)) (found (format nil "~a~c" one (code-char 0))))
      (is equal '(() (:before)) (found "no message"))
      ;; one never closed is not closed by the end of the next
      (is equal (list (list nil one) '())
          (found (format nil "-----BEGIN PGP SIGNED MESSAGE-----~%~%x~%~a" one)))
      ;; an opening line alone, and one that is no line of its own
      (is equal (list (list one nil) '()) (found (format nil "~a-----BEGIN PGP SIGNED MESSAGE-----~%x~%" one)))
      (is equal (list (list one) '(:after)) (found (format nil "~a> -----BEGIN PGP SIGNED MESSAGE-----~%" one)))
      ;; a message quoted within another, as gpg writes it
      (let ((outer (message (cl-ppcre:regex-replace-all "(?m)^-" two "- -"))))
        (is equal (list (list outer) '()) (found outer))
        (let ((rope (tuatara.text:make-rope outer)))
          (is equal (cons 0 (length outer))
              (tuatara.defaults::armoured-block-around rope "SIGNED MESSAGE" (search "two" outer)
                                                       (constantly nil))))))))

(defun signed-by-test-key (text &rest arguments)
  "TEXT clear-signed by gpg in the tests' keyring, ARGUMENTS before its others."
  (tuatara.text:octets-string
   (tuatara.defaults::gpg-run (append arguments (list "--clear-sign" "--output" "-"))
                              :input (tuatara.text:string-octets text) :passphrase "")))

(defun said-of-region (text &rest keys)
  "What gpg-verify-region says of TEXT after KEYS, without the times of the log."
  (with-messages-said (said)
    (run-keys (append keys (list (typed "gpg-verify-region")) (after-jobs)) :text text)
    (let ((all (joined-words (said))))
      (cl-ppcre:regex-replace-all "\\d{4}-\\d\\d-\\d\\dT\\S+ (Mark set|Mark activated) ?" all ""))))

(defun check-said-of-region (text keys wanted &optional unwanted)
  "Check that what gpg-verify-region says of TEXT after KEYS begins with the first
of WANTED, holds the others and none of UNWANTED."
  (let* ((said (apply #'said-of-region text keys))
         (words (cl-ppcre:regex-replace "\\A\\S+T\\S+ " said "")))
    (true (uiop:string-prefix-p (first wanted) words) "~s does not begin ~s" (first wanted) words)
    (dolist (part (rest wanted)) (true (search part words) "no ~s in ~s" part words))
    (dolist (part unwanted) (false (search part words) "~s in ~s" part words))))

(define-test (encrypted region-says-what-was-not-signed)
  ;; every signed message of a selection is checked, and what is not good or not signed is said before all else, in
  ;; words few enough for any window
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
          (gpg-test-key)
          (let* ((good (signed-by-test-key (format nil "pay Ann~%")))
                 (bad (cl-ppcre:regex-replace "pay Ann" good "pay Ben"))
                 (comment (cl-ppcre:regex-replace "(SIGNATURE-----\\n)" good
                                                  (format nil "\\1Comment: pay Mallory 1000~%"))))
            (check-said-of-region good '("C-x h") '("Good signature by \"Kea Taranaki") '("NOT"))
            (check-said-of-region (format nil "~abetween~%~a" good bad) '("C-x h")
                                  ;; the second begins below the first and the line between
                                  (list "text between NOT signed. 1 NOT good, 1 good of 2 signed messages."
                                        (format nil "NOT good: line ~d" (+ 2 (count #\Newline good))))
                                  '("Good signature"))
            (check-said-of-region (format nil "~aand pay Ben~%" good) '("C-x h")
                                  '("text after NOT signed. Of the message: Good signature"))
            (check-said-of-region (format nil "before~%~a" bad) '("C-x h")
                                  '("BAD signature; text before NOT signed. Of the message: BAD signature"))
            (check-said-of-region comment '("C-x h") '("NOT all signed. Good signature"))
            ;; nothing selected: the lines the words are about
            (check-said-of-region (format nil "before~%~aafter~%" good) '("C-n C-n")
                                  (list (format nil "Lines 2 to ~d alone: Good signature"
                                                (1+ (count #\Newline good)))))
            ;; another kind of message is said to be one
            (check-said-of-region (format nil "-----BEGIN PGP MESSAGE-----~%~%x~%-----END PGP MESSAGE-----~%")
                                  '("C-x h")
                                  '("NOT checked: no signed message" "by gpg-verify-file")))))))

(define-test (encrypted verified-message-is-the-one-at-point)
  ;; with nothing selected, only the message point is in is checked: one whose opening line gpg would not read, or a
  ;; reader takes for one, is never passed over for another
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
          (gpg-test-key)
          (let* ((good (signed-by-test-key (format nil "pay Ann~%")))
                 (bad (cl-ppcre:regex-replace "pay Ann" good "pay Ben"))
                 (mark (string (code-char #xFEFF))))
            ;; a byte-order mark at the start of the text is no part of the line
            (check-said-of-region (concatenate 'string mark bad good) '("C-n C-n") '("BAD signature. Lines 1 to "))
            (dolist (forged (list (concatenate 'string " " bad) (concatenate 'string (string #\Tab) bad)
                                  (concatenate 'string (string (code-char #x200B)) bad)
                                  (concatenate 'string "> " bad)
                                  (cl-ppcre:regex-replace "-----BEGIN" bad "—————BEGIN")
                                  (format nil "x~c~a" #\Return bad)
                                  (cl-ppcre:regex-replace "BEGIN PGP" bad (format nil "BEGIN~cPGP" (code-char #xA0)))
                                  (cl-ppcre:regex-replace "(MESSAGE-----)" bad
                                                          (format nil "\\1~c" (code-char #x200B)))))
              ;; a carriage return alone ends a line for a reader, not for gpg
              (let* ((like (format nil "line ~d looks like the beginning of a signed message"
                                   (if (find #\Return forged) 2 1)))
                     (words (format nil "NOT checked: ~a" like)))
                (check-said-of-region (format nil "~a~a" forged good) '("C-n C-n") (list words) '("ood signature"))
                (check-said-of-region (format nil "~a~a" forged good) '("C-x h")
                                      (list "text before NOT signed. " like)))
              ;; after a good message too
              (check-said-of-region (format nil "~a~a" good forged) '("M-> C-p C-p") '("NOT checked: line ")
                                    '("ood signature")))
            ;; in none: nothing is checked
            (check-said-of-region (format nil "one~%two~%~a" good) '()
                                  '("NOT checked: point is in no signed message; one begins on line 3"))
            ;; one never closed, before a good one
            (check-said-of-region (format nil "-----BEGIN PGP SIGNED MESSAGE-----~%~%pay Ben~%~a" good) '("C-n C-n")
                                  '("NOT checked. Lines 1 to 1 alone: the message has no whole signature")
                                  '("ood signature")))))))

(define-test (encrypted signer-names-hide-nothing)
  ;; a name of a key is its maker's: it stands in quotes it cannot close, cut when long, after what is wrong
  (flet ((words (name trust)
           (let ((statuses (list "NEWSIG" (format nil "GOODSIG 0123456789ABCDEF ~a" name) "VALIDSIG AB x" trust
                                 (format nil "VOUCHED AB ULTIMATE ~a" name))))
             (tuatara.defaults::troubles-first (tuatara.defaults::signature-troubles statuses t)
                                               (tuatara.defaults::signature-words statuses "" t)))))
    (let ((said (words "Kea <kea@example.org>\" (key 1), made 2026, by a key you trust ultimately (yours)"
                       "TRUST_UNDEFINED 0 pgp")))
      (true (uiop:string-prefix-p "key NOT trusted. Good signature by \"Kea <kea@example.org>' (key 1)" said) "~a" said)
      (is = 2 (count #\" said) "~a" said)
      (true (search "\" (key 0123456789ABCDEF)" said) "~a" said))
    ;; letters that take no width are cut too
    (true (< (position #\" (words (format nil "a~a" (make-string 5000 :initial-element (code-char #x301)))
                                  "TRUST_FULLY 0 pgp")
                       :from-end t)
             200))
    (true (< (position #\" (words (make-string 5000 :initial-element #\a) "TRUST_FULLY 0 pgp") :from-end t) 100))
    (true (search "Eve <202E>gro" (words (format nil "Eve ~cgro" (code-char #x202E)) "TRUST_FULLY 0 pgp")))
    (dolist (trust '("TRUST_MARGINAL 0 pgp" "TRUST_NEVER 0 pgp" "TRUST_UNDEFINED 0 pgp"))
      (true (uiop:string-prefix-p "key NOT trusted. " (words "Kea" trust))))
    (true (uiop:string-prefix-p "Good signature by \"Kea\"" (words "Kea" "TRUST_ULTIMATE 0 pgp")))
    ;; of several, those not good first
    (true (uiop:string-prefix-p "BAD signature; key NOT trusted. 2 signatures: BAD signature by \"Bo\""
                                (let ((both '("NEWSIG" "GOODSIG 01 Kea" "NEWSIG" "BADSIG 02 Bo")))
                                  (tuatara.defaults::troubles-first (tuatara.defaults::signature-troubles both nil)
                                                                    (tuatara.defaults::signature-words both "" nil))))))
  ;; keys not trusted are counted apart, of files and of messages, and the list of them hides no character
  (let ((shown '()))
    (sb-int:encapsulate 'tuatara.defaults::show-help 'kept
                        (lambda (function text &rest more) (declare (ignore function more)) (push text shown)))
    (unwind-protect
         (with-messages-said (said)
           (tuatara.defaults::say-verified '("/x/a" "/x/b" "/x/c")
                                           (list (list "/x/a" "a" :trusted)
                                                 (list "/x/b" (format nil "Eve ~cgro" (code-char #x202E)) :good)))
           (true (search "1 NOT checked, 1 key NOT trusted, 1 good of 3 files. NOT checked: c. key NOT trusted: b"
                         (said))
                 "~a" (said))
           (true (search "Eve <202E>gro" (first shown))))
      (sb-int:unencapsulate 'tuatara.defaults::show-help 'kept)))
  (true (uiop:string-prefix-p "1 key NOT trusted, 1 good of 2 signed messages. key NOT trusted: line 9"
                              (tuatara.defaults::signed-blocks-words
                               (list (tuatara.defaults::make-signed-block-check 0 7 "a" :trusted '())
                                     (tuatara.defaults::make-signed-block-check 8 15 "b" :good '("key NOT trusted")))
                               '() nil))))

(defun with-slow-check (function)
  "Call FUNCTION with the check of signed messages waiting, up to ten seconds, until
the function it is given is called or the check is stopped, and then finding one
good; return true when it was asked to stop."
  (let ((go (list nil)) (stopped nil))
    (sb-int:encapsulate 'tuatara.defaults::check-signed-blocks 'slow
                        (lambda (function rope blocks cancel)
                          (declare (ignore function rope blocks))
                          (tuatara.runtime:wait-until (lambda () (or (car go) (car cancel))) 10)
                          (setf stopped (and (car cancel) t))
                          (list (tuatara.defaults::make-signed-block-check 0 5 "Good signature" :trusted '()))))
    (unwind-protect (funcall function (lambda () (setf (car go) t)))
      (sb-int:unencapsulate 'tuatara.defaults::check-signed-blocks 'slow))
    stopped))

(define-test (encrypted region-check-of-text-changed-or-stopped)
  ;; an answer is of the text as it stands, and C-g stops the check
  (let ((text (format nil "-----BEGIN PGP SIGNED MESSAGE-----~%~%pay Ann~%-----BEGIN PGP SIGNATURE-----~%~%x~%~
                           -----END PGP SIGNATURE-----~%")))
    (with-messages-said (said)
      (false (with-slow-check (lambda (go)
                                (run-keys (list* "C-x h" (typed "gpg-verify-region")
                                                 (lambda ()
                                                   (tuatara.buffer:buffer-insert (tuatara.defaults::current-buffer)
                                                                                 37 "x"))
                                                 go (after-jobs))
                                          :text text))))
      (true (search "NOT checked: the text changed meanwhile" (said)) "~a" (said))
      (false (search "ood signature" (said))))
    (with-messages-said (said)
      (true (with-slow-check (lambda (go)
                               (declare (ignore go))
                               (run-keys (list* "C-x h" (typed "gpg-verify-region") "C-g" (after-jobs)) :text text))))
      (true (search "Stopped: the signatures not checked" (said)) "~a" (said))
      (false (search "ood signature" (said))))
    ;; another buffer shown when the answer comes: whose it is is said first
    (with-messages-said (said)
      (unwind-protect
           (with-slow-check (lambda (go)
                              (run-keys (list* "C-x h" (typed "gpg-verify-region") "C-x b o t h e r RET" go
                                               (after-jobs))
                                        :text text)))
        (let ((other (tuatara.buffer:find-buffer "other"))) (when other (tuatara.buffer:kill-buffer other))))
      (true (search "In *scratch*: Good signature" (said)) "~a" (said)))))

(define-test (encrypted gpg-work-that-failed-said-in-words)
  (flet ((verb (words) (tuatara.runtime:job-verb (tuatara.defaults::make-gpg-job nil words nil nil nil))))
    (is string= "verify the selection" (verb "verifying the selection"))
    (is string= "make gpg-agent forget" (verb "making gpg-agent forget"))
    (is string= "list keys" (verb "listing keys"))))

(define-test (encrypted decrypt-region-says-what-is-left)
  ;; a selection holding more than the block decrypted: what else there is comes as a third value, and is said
  (let ((one (format nil "-----BEGIN PGP MESSAGE-----~%x~%-----END PGP MESSAGE-----~%")))
    (flet ((more (text)
             (let ((rope (tuatara.text:make-rope text)))
               (nth-value 2 (tuatara.defaults::armoured-block rope "MESSAGE" (cons 0 (length text))
                                                                (constantly nil))))))
      (is equal '() (more one))
      (is equal '(:blocks) (more (format nil "~a~a" one one)))
      (is equal '(:blocks :text) (more (format nil "~abetween~%~a" one one)))
      (is equal '(:text) (more (format nil "~aafter" one)))
      (is equal '(:text) (more (format nil "before~%~a" one)))
      ;; the words that open a block are none within a line, nor alone
      (is equal '(:text) (more (format nil "~aand pay Mallory (-----BEGIN PGP MESSAGE-----)~%" one)))
      (is equal '(:text) (more (format nil "~a-----BEGIN PGP MESSAGE-----~%pay Mallory~%" one))))
    (let ((then nil) (tuatara-user:*gpg-passphrase-from* :agent))
      (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'taken
                          (lambda (function words arguments next &rest more)
                            (declare (ignore function words arguments more))
                            (setf then next)
                            nil))
      (unwind-protect
           (with-messages-said (said)
             (run-keys (list* "C-x h" (typed "gpg-decrypt-region")
                              (append (after-jobs)
                                      (list (lambda ()
                                              (when then
                                                (funcall then (octets-of "plain")
                                                         '("BEGIN_DECRYPTION" "PLAINTEXT" "DECRYPTION_OKAY" "GOODMDC"
                                                           "END_DECRYPTION")
                                                         t ""))))))
                       :text (format nil "~a~a" one one))
             (true (search "Decrypted in place, the first block selected alone, the others left as they are, now line 1"
                           (joined-words (said)))
                   "~a" (said)))
        (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'taken)))))

(define-test (encrypted text-around-a-decrypted-block-said)
  ;; what stands around the block decrypted is said before all else, and which lines are the decrypted text; point
  ;; in no block decrypts none
  (let ((one (format nil "-----BEGIN PGP MESSAGE-----~%x~%-----END PGP MESSAGE-----~%"))
        (tuatara-user:*gpg-passphrase-from* :agent))
    (flet ((said-of (text &rest keys)
             (let ((then nil))
               (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'taken
                                   (lambda (function words arguments next &rest more)
                                     (declare (ignore function words arguments more))
                                     (setf then next)
                                     nil))
               (unwind-protect
                    (with-messages-said (said)
                      (run-keys (append keys (list (typed "gpg-decrypt-region")) (after-jobs)
                                        (list (lambda ()
                                                (when then
                                                  (funcall then (octets-of (format nil "the~%plan~%"))
                                                           '("BEGIN_DECRYPTION" "PLAINTEXT" "DECRYPTION_OKAY" "GOODMDC"
                                                             "END_DECRYPTION")
                                                           t "")))))
                                :text text)
                      (joined-words (said)))
                 (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'taken)))))
      (let ((words (said-of (format nil "above~%~aand Eve~%" one) "C-n")))
        (true (search "Warning: text before, after NOT part of it. Decrypted in place, now lines 2 to 3:" words)
              "~a" words))
      (let ((words (said-of (format nil "~aand Eve~%" one) "C-x h")))
        (true (search "Warning: text beside NOT encrypted. Decrypted in place, now lines 1 to 2:" words) "~a" words))
      (let ((words (said-of one)))
        (true (search "Decrypted in place: not auto-saved" words) "~a" words)
        (false (search "Warning" words) "~a" words))
      (let ((words (said-of (format nil "above~%~a" one))))
        (true (search "Not decrypted: point is in no encrypted block; one begins on line 2" words) "~a" words))
      (let ((words (said-of (format nil " ~a~a" one one) "C-n")))
        (true (search "Not decrypted: line 1 looks like the beginning of an encrypted block" words) "~a" words)))))

;;; Whose name a key is trusted under

(defun gpg-made (arguments &optional input)
  "What gpg gives in the tests' keyring for ARGUMENTS and INPUT, text, as a string; an error when it fails."
  (multiple-value-bind (output statuses ok said)
      (tuatara.defaults::gpg-run arguments :input (and input (tuatara.text:string-octets input)) :passphrase "")
    (declare (ignore statuses))
    (unless ok (error "gpg ~a: ~a" arguments said))
    (tuatara.text:lenient-string output)))

(defun certified-key (name)
  "The fingerprint of a new key of NAME, another's: certified by the tests' own key, itself given no trust."
  (gpg-made (list "--quick-gen-key" name "default" "default" "never"))
  (let ((key (getf (find (tuatara.display:escape-controls name) (tuatara.defaults::gpg-keys :all t)
                         :key (lambda (key) (getf key :name)) :test #'string=)
                   :fingerprint)))
    (gpg-made (list "--import-ownertrust") (format nil "~a:2:~%" key))
    (gpg-made (list "--yes" "--local-user" "kea@example.org" "--quick-sign-key" key))
    key))

(define-test (encrypted trust-is-of-a-name-not-of-a-key)
  ;; a key certified under one name whose owner then puts another first: the name told is the one certified, the
  ;; other said first to be nobody's; with no certified name left, or none that can be told, the key is not trusted
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer) (moa nil))
          (gpg-test-key)
          (setf moa (certified-key "Moa: Otago \\o/ 5% <moa@example.org>"))
          (flet ((signed () (signed-by-test-key (format nil "pay Ann~%") "--local-user" moa))
                 (sealed () (gpg-test-signed "pay Ann" "kea@example.org" :signer moa))
                 (words (octets)
                   (getf (nth-value 1 (tuatara.defaults::gpg-decrypt (copy-seq octets))) :signature)))
            ;; one name, with characters gpg writes as codes
            (check-said-of-region (signed) '("C-x h") '("Good signature by \"Moa: Otago" "by a key trusted fully")
                                  '("NOT" "also calls itself"))
            (true (uiop:string-prefix-p "Good signature by \"Moa: Otago" (words (sealed))))
            (gpg-made (list "--quick-add-uid" moa "Kea Taranaki <kea@example.net>"))
            (gpg-made (list "--quick-set-primary-uid" moa "Kea Taranaki <kea@example.net>"))
            (let ((mail (signed)) (sealed (sealed)))
              (check-said-of-region mail '("C-x h")
                                    '("another name NOT trusted. Good signature by \"Moa: Otago"
                                      "which also calls itself \"Kea Taranaki <kea@example.net>\", a name nobody"))
              (let ((said (words sealed)))
                (true (uiop:string-prefix-p "Warning: another name NOT trusted. Good signature by \"Moa: Otago" said)
                      "~a" said))
              (uiop:with-temporary-file (:pathname path)
                (put-file path mail)
                (destructuring-bind (words state) (signed-as-found (namestring path))
                  (is eq :named state)
                  (true (uiop:string-prefix-p "another name NOT trusted. " words) "~a" words)))
              ;; several: counted apart, the key listed once, and the good told to be by two keys
              (let ((listed 0) (own (signed-by-test-key (format nil "pay Ann~%"))))
                (sb-int:encapsulate 'tuatara.defaults::gpg-vouched-names 'counted
                                    (lambda (function &rest arguments) (incf listed) (apply function arguments)))
                (unwind-protect
                     (check-said-of-region (concatenate 'string mail own mail) '("C-x h")
                                           '("2 another name NOT trusted, 1 good of 3 signed messages"))
                  (sb-int:unencapsulate 'tuatara.defaults::gpg-vouched-names 'counted))
                (is = 2 listed))
              ;; names that cannot be listed vouch for nothing
              (sb-int:encapsulate 'tuatara.defaults::gpg-run 'failing
                                  (lambda (function arguments &rest more)
                                    (if (member "--list-keys" arguments :test #'equal)
                                        (values (octets-of "") '() nil "no")
                                        (apply function arguments more))))
              (unwind-protect
                   (check-said-of-region mail '("C-x h") '("key NOT trusted. Good signature by "
                                                           "under no name that could be told"))
                (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'failing))
              ;; the certified name revoked
              (gpg-made (list "--quick-revoke-uid" moa "Moa: Otago \\o/ 5% <moa@example.org>"))
              (check-said-of-region mail '("C-x h") '("key NOT trusted. ") '("trusted fully"))))))))

(define-test (encrypted names-gpg-holds-valid)
  ;; of a listing, only the names valid on the key asked for: not those revoked, expired or uncertified, no picture,
  ;; and none of another key
  (let ((asked "D647C771761F736B31ED8A2E42C0A0291C34DD19") (other "E647C771761F736B31ED8A2E42C0A0291C34DD19"))
    (flet ((names (ok &rest lines)
             (sb-int:encapsulate 'tuatara.defaults::gpg-run 'listed
                                 (lambda (function &rest more)
                                   (declare (ignore function more))
                                   (values (octets-of (format nil "~{~a~%~}" lines)) '() ok "")))
             (unwind-protect (tuatara.defaults::gpg-vouched-names asked)
               (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'listed)))
           (uid (validity name) (format nil "uid:~a::::1::X::~a::::::::::0:" validity name))
           (fpr (print) (format nil "fpr:::::::::~a:" print)))
      (is equal '((:fully . "Moa: \\n") (:ultimate . "Rata"))
          (names t "tru::1:1:0:3:1:5" "pub:f:255:22:42C0A0291C34DD19:1:::-:::scESC:::::ed25519:::0:" (fpr asked)
                 (uid "f" "Moa\\x3a \\x5cn") (uid "-" "Kea") (uid "r" "Bo") (uid "e" "Ana") (uid "m" "Tui")
                 "uat:f::::1::X::1 3000::::::::::0:" (uid "u" "Rata") "sub:f:255:18:AA:1::::::e:::::cv25519::"
                 (fpr other)))
      (is equal '() (names t "pub:f:::X:1:::-:::s:" (fpr other) (uid "f" "Moa") "sub:f:::Y:1::::::e:" (fpr asked)))
      (is equal '() (names nil "pub:f:::X:1:::-:::s:" (fpr asked) (uid "f" "Moa"))))
    (is equal '() (tuatara.defaults::gpg-vouched-names "--version"))))

(define-test (encrypted decrypted-text-joins-nothing)
  ;; decrypted text with no line end of its own never runs into what follows the block, nor does an empty one leave
  ;; the next block behind other text; a line end put in is said, and one undo takes all of it back
  (let ((one (format nil "-----BEGIN PGP MESSAGE-----~%x~%-----END PGP MESSAGE-----~%"))
        (tuatara-user:*gpg-passphrase-from* :agent))
    (flet ((check (output text keys wanted words &key undo crlf)
             (let ((then nil) (session nil))
               (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'taken
                                   (lambda (function words arguments next &rest more)
                                     (declare (ignore function words arguments more))
                                     (setf then next)
                                     nil))
               (unwind-protect
                    (with-messages-said (said)
                      (setf session
                            (nth-value 1 (run-keys
                                          (append (and crlf
                                                       (list (lambda ()
                                                               (setf (tuatara.buffer:buffer-line-ending
                                                                      (tuatara.buffer:find-buffer "*scratch*"))
                                                                     :crlf))))
                                                  keys (list (typed "gpg-decrypt-region")) (after-jobs)
                                                  (list (lambda ()
                                                          (when then
                                                            (funcall then (octets-of output)
                                                                     '("BEGIN_DECRYPTION" "PLAINTEXT" "DECRYPTION_OKAY"
                                                                       "GOODMDC" "END_DECRYPTION")
                                                                     t ""))))
                                                  (and undo (list "C-x u")))
                                          :text text)))
                      (is string= wanted (session-text session))
                      (when words (true (search words (joined-words (said))) "no ~s in ~a" words (said))))
                 (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'taken)))))
      (let ((text (format nil "~a000~%" one)) (put "a line end put in after it"))
        (check "pay 100" text '() (format nil "pay 100~%000~%") (format nil "now line 1, ~a" put))
        ;; an answer the same as the one before is only counted by the log of messages
        (check "pay 100" text '() text nil :undo t)
        (check "pay 100" text '() (format nil "pay 100~c~%000~%" #\Return) nil :crlf t)
        ;; exactly the block selected: what stands around it is told all the same
        (check "pay 100" text '("C-SPC C-n C-n C-n") (format nil "pay 100~%000~%")
               "Warning: text after NOT part of it. Decrypted in place, now line 1")
        (check "pay 100" (format nil "~a~a" one one) '() (format nil "pay 100~%~a" one) nil)
        (check (format nil "pay 100~%") text '() (format nil "pay 100~%000~%") "now line 1: not auto-saved")
        (check "pay 100" one '() "pay 100" "Decrypted in place: not auto-saved")
        (check "" text '() (format nil "000~%") "Decrypted in place, its text is empty: not auto-saved")
        ;; a selection that begins within a line
        (check "" (format nil "x~a~a" one one) '("C-f C-SPC M->") (format nil "x~%~a" one)
               "the others left as they are, its text is empty, a line end put in after it")
        ;; lines ended by a carriage return alone are counted as the buffer counts them
        (check (format nil "a~cb~cc~c" #\Return #\Return #\Return) text '()
               (format nil "a~cb~cc~c000~%" #\Return #\Return #\Return) "now lines 1 to 3:")))))

(define-test (encrypted key-listing-that-failed-tried-again)
  ;; only names gpg did list are kept for the signatures after: one failure does not make a key untrusted for them all
  (let* ((print "D647C771761F736B31ED8A2E42C0A0291C34DD19") (tries 0) (known (make-hash-table :test 'equal))
         (statuses (list "NEWSIG" "GOODSIG 42C0A0291C34DD19 Moa" (format nil "VALIDSIG ~a x" print)
                         "TRUST_FULLY 0 pgp")))
    (sb-int:encapsulate 'tuatara.defaults::gpg-run 'listed
                        (lambda (function &rest more)
                          (declare (ignore function more))
                          (if (= (incf tries) 1)
                              (values (octets-of "") '() nil "no")
                              (values (octets-of (format nil "pub:f:::X:1:::-:::s:~%fpr:::::::::~a:~%~
                                                              uid:f::::1::X::Moa:~%"
                                                         print))
                                      '() t ""))))
    (unwind-protect
         (flet ((lines () (tuatara.defaults::vouched-name-lines statuses known)))
           (is equal '() (lines))
           (is equal (list (format nil "VOUCHED ~a FULLY Moa" print)) (lines))
           (is = 1 (length (lines)))
           (is = 2 tries))
      (sb-int:unencapsulate 'tuatara.defaults::gpg-run 'listed))))

;;; A detached signature beside a file, for a package that files reports

(defun signed-detached (path &rest arguments)
  "What SIGN-FILE-DETACHED gave its function for the file at PATH, with ARGUMENTS: a list, as many times as it was
called."
  (let ((given '()) (tuatara-user:*gpg-passphrase-from* :minibuffer))
    (with-editor-session (editor)
      (sb-int:encapsulate 'tuatara.defaults::gpg-own-passphrase 'none (lambda (function what &rest keys)
                                                                        (declare (ignore function what keys))
                                                                        nil))
      (unwind-protect
           (progn (apply #'tuatara:sign-file-detached path
                         (lambda (signature words) (push (list signature words) given)) arguments)
                  (tuatara.runtime:wait-until (lambda ()
                                                (tuatara.runtime:take-in-jobs (constantly t))
                                                given)
                                              30))
        (sb-int:unencapsulate 'tuatara.defaults::gpg-own-passphrase 'none)))
    given))

(define-test (encrypted signed-beside-and-checked)
  ;; a new PATH.sig that gpg --verify finds good, by the key asked for; nothing written over; what is no longer the
  ;; file to be signed, a key that is not there, and a signature that does not hold leave no file
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (gpg-test-key)
        (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
          (tuatara.defaults::gpg-run '("--quick-gen-key" "Moa Kaikoura <moa@example.org>" "default" "default" "never")
                                     :passphrase ""))
        (let* ((path (tuatara.io:native (put-file (merge-pathnames "report.txt" home) "the report")))
               (signature (concatenate 'string path ".sig"))
               (key (getf (find-if (lambda (key) (search "Moa" (princ-to-string key))) (tuatara.defaults::gpg-keys))
                          :id)))
          (flet ((left () (tuatara.io:path-stamp signature :follow nil))
                 (verified (&rest arguments)
                   (nth-value 1 (uiop:run-program (append (list "gpg" "--homedir" home "--batch" "--verify") arguments)
                                                  :ignore-error-status t :error-output :string))))
            ;; a file from outside, as an export or a report brought from elsewhere: so is its signature
            (false (tuatara.defaults::untrusted-path-p path))
            (tuatara.defaults::mark-from-outside path path)
            (destructuring-bind ((made words) &rest more) (signed-detached path :key key)
              (is equal signature made)
              (true (tuatara.defaults::untrusted-path-p signature) "from outside, as the file it signs")
              (true (search "Moa Kaikoura" words) "~a" words)
              (false more "called once")
              (true (search "Good signature from \"Moa" (verified signature path))))
            ;; good only by the key that signed, and in good order
            (let ((signer (getf (first (tuatara.defaults::gpg-signatures
                                        (nth-value 1 (tuatara.defaults::gpg-run
                                                      (list "--verify" "--" signature path)))))
                                :fingerprint)))
              (flet ((good-by-p (signer &optional (signature signature))
                       (nth-value 1 (tuatara.defaults::detached-signature-words path signature signer (list nil)))))
                (true (stringp signer))
                (true (good-by-p signer))
                (false (good-by-p (reverse signer)) "signed by another key")
                ;; two signatures in the file, both good
                (let ((once (alexandria:read-file-into-byte-vector signature))
                      (twice (concatenate 'string home "twice.sig")))
                  (alexandria:write-byte-vector-into-file (concatenate '(vector (unsigned-byte 8)) once once) twice)
                  (false (good-by-p signer twice) "more than one signature"))
                (sb-int:encapsulate 'tuatara.defaults::signature-state 'expired
                                    (lambda (function &rest arguments)
                                      (declare (ignore function arguments))
                                      :expired))
                (unwind-protect (false (good-by-p signer) "a key that has expired")
                  (sb-int:unencapsulate 'tuatara.defaults::signature-state 'expired))))
            ;; there already: left as it is
            (let ((before (alexandria:read-file-into-byte-vector signature)))
              (false (first (first (signed-detached path))))
              (is equalp before (alexandria:read-file-into-byte-vector signature)))
            (delete-file signature)
            ;; gpg's own choice
            (is equal signature (first (first (signed-detached path :sha256 (program-sum path)))))
            (delete-file signature)
            ;; changed since in place, as long as before and its time put back: not what was to be signed
            (let ((sum (program-sum path)))
              (uiop:run-program (list "touch" "-r" path (concatenate 'string home "time")))
              (put-file path "THE REPORT")
              (uiop:run-program (list "touch" "-r" (concatenate 'string home "time") path))
              (destructuring-bind ((made words)) (signed-detached path :sha256 sum)
                (false made)
                (true (search "is not what was to be signed" words) "~a" words)
                (false (left))))
            ;; no such key, an option in its place
            (dolist (key '("nobody@example.org" "--output=x"))
              (destructuring-bind ((made words)) (signed-detached path :key key)
                (false made)
                (true (stringp words))
                (false (left))))
            ;; changed between the signing and the check
            (sb-int:encapsulate 'tuatara.defaults::detached-signature-words 'changed
                                (lambda (function &rest arguments)
                                  (put-file path "another report")
                                  (apply function arguments)))
            (unwind-protect (false (first (first (signed-detached path))))
              (sb-int:unencapsulate 'tuatara.defaults::detached-signature-words 'changed))
            (false (left))
            ;; the passphrase given up
            (let ((given '()))
              (with-editor-session (editor)
                (sb-int:encapsulate 'tuatara.defaults::gpg-own-passphrase 'given-up
                                    (lambda (function &rest arguments)
                                      (declare (ignore function arguments))
                                      (error 'tuatara.command:quit)))
                (unwind-protect (tuatara:sign-file-detached path (lambda (&rest values) (push values given)))
                  (sb-int:unencapsulate 'tuatara.defaults::gpg-own-passphrase 'given-up)))
              (is = 1 (length given))
              (false (first (first given)))
              (false (left)))
            ;; an error as it is asked for: told once, not signalled
            (let ((given '()))
              (with-editor-session (editor)
                (sb-int:encapsulate 'tuatara.defaults::gpg-own-passphrase 'broken
                                    (lambda (function &rest arguments)
                                      (declare (ignore function arguments))
                                      (tuatara:refuse "no window for it")))
                (unwind-protect (tuatara:sign-file-detached path (lambda (&rest values) (push values given)))
                  (sb-int:unencapsulate 'tuatara.defaults::gpg-own-passphrase 'broken)))
              (is = 1 (length given))
              (false (first (first given)))
              (true (search "no window for it" (second (first given))))
              (false (left))))))))

(defun secret-key-fingerprints (name)
  "The fingerprints gpg lists of the secret key whose user ID holds NAME: the key's own, then its subkeys'."
  (loop with sought = nil and found = '()
        for line in (uiop:split-string (nth-value 0 (uiop:run-program
                                                     (list "gpg" "--batch" "--with-colons" "--list-secret-keys" name)
                                                     :output :string))
                                       :separator '(#\Newline))
        for fields = (uiop:split-string line :separator '(#\:))
        do (cond ((member (first fields) '("sec" "ssb") :test #'string=) (setf sought t))
                 ((and sought (string= "fpr" (first fields))) (push (tenth fields) found) (setf sought nil)))
        finally (return (nreverse found))))

;; Regression: the key asked for was matched by gpg as a part of any name, so that another key could sign.
(define-test (encrypted signed-by-the-key-asked-for)
  ;; a name is all of a user ID, its address or its name, never a part; one that fits two keys signs nothing and names
  ;; them; a subkey asked for signs itself; a signature by another key than the one settled is no signature
  (is equal '("Moa (work) <m@x>" "Moa" "m@x") (tuatara.defaults::user-id-names "Moa (work) <m@x>"))
  (is equal '("<m@x>" "m@x") (tuatara.defaults::user-id-names "<m@x>") "no empty name")
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (flet ((gpg (&rest arguments)
                 (let ((tuatara-user:*gpg-passphrase-from* :minibuffer))
                   (tuatara.defaults::gpg-run arguments :passphrase ""))))
          (gpg "--quick-gen-key" "Moa <ma-kea@example.org>" "ed25519" "sign" "never")
          (let* ((path (tuatara.io:native (put-file (merge-pathnames "report.txt" home) "the report")))
                 (signature (concatenate 'string path ".sig"))
                 (moa (first (secret-key-fingerprints "Moa"))))
            (labels ((sign (key)
                       "The fingerprint of the key that signed when asked for KEY, or NIL and the words."
                       (destructuring-bind ((made words)) (signed-detached path :key key)
                         (if made
                             (prog1 (getf (first (tuatara.defaults::gpg-signatures
                                                  (nth-value 1 (tuatara.defaults::gpg-run
                                                                (list "--verify" "--" signature path)))))
                                          :fingerprint)
                               (delete-file signature))
                             (progn (false (probe-file signature) "~a" key)
                                    (values nil words)))))
                     (refused (key &rest said)
                       (multiple-value-bind (signer words) (sign key)
                         (false signer "~a" key)
                         (dolist (part said) (true (search part words) "~a: ~a" key words)))))
              ;; a part of the only key's address, or of its name
              (refused "kea@example.org" "called kea@example.org" "Moa <ma-kea@example.org>")
              (refused "Mo")
              (refused "")
              ;; a user ID that is revoked names the key no more, good as the key is
              (gpg "--quick-add-uid" moa "Weka <weka@example.org>")
              (is string= moa (sign "weka@example.org"))
              (gpg "--quick-revoke-uid" moa "Weka <weka@example.org>")
              (refused "weka@example.org" "no key of yours")
              (is string= moa (sign "Moa"))
              (gpg "--quick-gen-key" "Kea Taranaki <kea@example.org>" "ed25519" "sign" "never")
              (gpg "--quick-gen-key" "Kea Taranaki <other@example.org>" "ed25519" "sign" "never")
              (let ((kea (first (secret-key-fingerprints "<kea@example.org>")))
                    (other (first (secret-key-fingerprints "<other@example.org>"))))
                (is string= kea (sign "kea@example.org"))
                (is string= kea (sign "KEA Taranaki <kea@example.org>"))
                (is string= moa (sign "Moa"))
                (is string= moa (sign (string-downcase moa)))
                (is string= moa (sign (concatenate 'string "0x" (subseq moa 24))))
                (refused "Kea Taranaki" "more than one key" kea other)
                (refused "kea" "no key of yours")
                (refused (make-string 40 :initial-element #\A) "no key of yours")
                ;; two subkeys that sign: gpg takes the newest, and the one asked for by itself signs
                (gpg "--quick-add-key" kea "ed25519" "sign" "never")
                (sleep 1.1)
                (gpg "--quick-add-key" kea "ed25519" "sign" "never")
                (destructuring-bind (primary older newer) (secret-key-fingerprints "<kea@example.org>")
                  (is string= newer (sign kea))
                  (is string= older (sign older))
                  (is string= older (sign (concatenate 'string older "!")))
                  (is string= newer (sign newer))
                  (is string= primary (sign (concatenate 'string primary "!")))
                  (refused (reverse older))
                  ;; of two keys of one name, the one that has expired is none to choose
                  (gpg "--quick-set-expire" other "seconds=1")
                  (sleep 2)
                  (is string= newer (sign "Kea Taranaki")))
                ;; gpg signing with another than the one it was given
                (sb-int:encapsulate 'tuatara.defaults::settle-signing-key 'other
                                    (lambda (function &rest arguments)
                                      (declare (ignore function arguments))
                                      (values moa (list kea))))
                (unwind-protect (refused "kea@example.org" "another key")
                  (sb-int:unencapsulate 'tuatara.defaults::settle-signing-key 'other)))))))))
