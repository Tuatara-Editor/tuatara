;;;; src/command/host.lisp --- The command loop as the host the lower core asks.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The runtime knows no editor; what it asks of one (TUATARA.RUNTIME:HOST)
;;;; the command loop answers as EDITOR-HOST, made the host as soon as it is
;;;; loaded. Its answers are methods beside what they come from: the wake in
;;;; editor.lisp, a hook's failure said in editor.lisp, a job tied to its
;;;; frame in frames.lisp. The words commands show for how a program run shut
;;;; in went (SANDBOX-OUTCOME-WORDS) are here too, with what such a program is
;;;; shown of the paths it works on (SANDBOX-SHOWN-PATHS).

(in-package #:tuatara.command)

(defclass editor-host (tuatara.runtime:host) ()
  (:documentation "The core with its command loop, answering what the runtime asks of an editor
\(TUATARA.RUNTIME:HOST)."))

(setf tuatara.runtime:*host* (make-instance 'editor-host))

(defmethod tuatara.runtime:host-secret-buffer-p ((host editor-host) buffer)
  "True when BUFFER's text, decrypted, is kept from the disk (TUATARA.IO:BUFFER-PLAINTEXT-P)."
  (tuatara.io:buffer-plaintext-p buffer))

(defun sandbox-outcome-words (outcome said &key (label "the program")
                                                   (seconds-setting 'tuatara-user:*sandbox-seconds*)
                                                   (seconds (symbol-value seconds-setting)))
  "Why a program run shut in (SANDBOX-RUN) gave nothing, as a sentence
beginning with LABEL, from how it went, OUTCOME, and what it SAID, as
SANDBOX-RUN gives them. For :UNAVAILABLE, it cannot be shut in here as asked,
and SAID says why. For :TIMEOUT, it was stopped after SECONDS, the seconds
SECONDS-SETTING (a setting's symbol) holds unless given, the setting named
when they are its; for :CANCELLED, you stopped it. For :TOO-MUCH, it printed
more than it may; for :FILE-LIMIT, it wrote a file larger than it may; for
:FULL, a drive it writes on has too little room left, which SAID names. For
any other OUTCOME it failed, and the first line of SAID that is not blank is
given. NIL for :DONE."
  (case outcome
    (:done nil)
    (:unavailable (format nil "~a is not run here: ~a" label said))
    (:timeout (format nil "~a was stopped after ~d second~:p~@[ (~(~a~))~]"
                      label seconds (and (eql seconds (symbol-value seconds-setting)) seconds-setting)))
    (:cancelled (format nil "~a was stopped" label))
    (:too-much (format nil "~a printed more than it may" label))
    (:file-limit (format nil "~a was stopped: it wrote a file larger than it may" label))
    (:full (format nil "~a had too little room to write in~:[: ~a~;~]" label (string= said "") said))
    (t (let* ((blanks '(#\Space #\Tab #\Newline #\Return))
              (said (string-left-trim blanks (or said "")))
              (line (string-right-trim blanks (subseq said 0 (position #\Newline said)))))
         (format nil "~a failed~@[: ~a~]" label
                 (and (plusp (length line))
                      (escape-controls (subseq line 0 (min 300 (length line))))))))))

(defun sandbox-shown-paths (paths)
  "What a program shut in the sandbox comparing or merging the files or
directories PATHS is shown of them: each alone, read only, but /dev/null,
which the sandbox has of its own."
  (remove-duplicates (remove "/dev/null" paths :test #'string=) :test #'string=))
