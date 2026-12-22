;;;; lisp/files/wipe.lisp --- Files wiped: overwritten with random octets, then deleted, so that they are not found
;;;; again.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x wipe-file wipes the file shown (g w in a list of a directory, the
;;;; files marked), after asking: its contents overwritten with random
;;;; octets (*WIPE-PASSES* times), put on disk, the file emptied, renamed and
;;;; deleted (TUATARA.IO:WIPE-FILE), in the background. The question says
;;;; plainly where that cannot work: on a file system that writes changes
;;;; elsewhere (btrfs, zfs), and on a solid-state drive, which moves writes
;;;; about, the old blocks stay until reused; only the disk's own encryption
;;;; keeps them from being read. Encrypting a file (M-x gpg-encrypt-file) offers to
;;;; wipe the original once it is done; with a passphrase, only after the
;;;; passphrase, asked again, is seen to open the encrypted file to the same
;;;; octets, so that a passphrase mistyped or forgotten never loses the file;
;;;; and never when gpg did not read all of it, or it changed since.

(in-package #:tuatara.defaults)

(define-setting *wipe-passes* 1
  "How many times a file wiped is overwritten with random octets before it is
deleted.
Once is enough for a disk that writes in place; more do not help one that does
not (a copy-on-write file system, a solid-state drive).
- a whole number, 1 or more: the passes, 1 as standard."
  :values (integer 1 *))

(defun wipe-caveat (paths)
  "What wiping PATHS cannot promise, in a few words: a copy-on-write file
system keeps old copies of their blocks; a solid-state drive may. Each
directory of them is asked once."
  (if (some (lambda (path) (ignoring-errors-reported ("examining ~a" path) (tuatara.io:copy-on-write-p path)))
            (remove-duplicates paths :key #'tuatara.io:parent-path :test #'string=))
      "its file system keeps old copies (copy-on-write)"
      "an SSD may keep old copies"))

(define-record (wipe-job (:include tuatara.runtime:job) (:constructor make-wipe-job (buffer paths same-as))
                         (:copier nil))
  "PATHS being wiped, a job: TOTAL octets to overwrite, all passes counted;
DONE, so far; WIPED, those gone; REFUSED, why none was wiped, when one was
found not to hold what it had to, SAME-AS."
  (paths nil :documentation "The paths that WIPE-JOB wipes.")
  (same-as nil :documentation "The octets the one path of WIPE-JOB has to hold, or NIL; zeros once compared.")
  (total 0 :documentation "How many octets WIPE-JOB overwrites in all, every pass counted.")
  (done 0 :documentation "How many octets WIPE-JOB has overwritten so far.")
  (wiped '() :documentation "The paths WIPE-JOB has wiped and removed.")
  (refused nil :documentation "Why WIPE-JOB wiped nothing, when a path did not hold what it had to, or NIL."))

(tuatara.runtime:define-job-words wipe-job
  :doing "Wiping"
  :description (format nil "Wiping ~{~a~^, ~}" (mapcar #'tuatara.io:native-file-name (wipe-job-paths job)))
  :verb "wipe"
  :left-words "the files partly overwritten, still there")

(defmethod tuatara.runtime:job-percent ((job wipe-job))
  "How far the wiping has got."
  (tuatara.runtime:running-percent (wipe-job-done job) (max 1 (wipe-job-total job))))

(defmethod tuatara.runtime:job-take-in ((job wipe-job))
  "Say what was wiped, and show the lists of their directories again; what the
file had to hold is gone from memory, also when no thread could be had."
  (when (wipe-job-same-as job) (fill (wipe-job-same-as job) 0))
  (let ((wiped (wipe-job-wiped job)))
    (paths-changed wiped)
    (cond ((wipe-job-refused job) (message "~a" (wipe-job-refused job)))
          ((eq (tuatara.runtime:job-status job) :done)
           (message "Wiped: ~{~a~^, ~}" (mapcar #'tuatara.io:native-file-name (reverse wiped))))
          (t (message "~@[Wiped ~{~a~^, ~}; ~]~a" (and wiped (mapcar #'tuatara.io:native-file-name (reverse wiped)))
                      (tuatara.runtime:job-ending-words job))))))

(defun file-holds-p (path octets)
  "True when the file at PATH, a regular file, holds OCTETS and nothing else
\(FD-HOLDS-P); anything else at PATH, a named pipe or a device, is refused
without being opened."
  (let ((fd (tuatara.io:open-for-reading path t :accept '(:regular))))
    (unwind-protect (fd-holds-p fd octets path)
      (ignoring-errors-reported ("closing ~a" path) (sb-posix:close fd)))))

(defun fd-holds-p (fd octets path)
  "True when the file open as file descriptor (FD), PATH's, holds OCTETS and
nothing else, compared a piece at a time from its start, each piece read
overwritten after."
  (and (= (tuatara.io:stamp-size (tuatara.io:fd-stamp fd path)) (length octets))
       (let ((piece (make-array (* 1024 1024) :element-type '(unsigned-byte 8))) (at 0))
         (unwind-protect
              (and (loop for n = (tuatara.io:read-fd-at fd piece at :path path)
                         while (plusp n)
                         always (and (<= (+ at n) (length octets))
                                     (not (mismatch piece octets :end1 n :start2 at :end2 (+ at n))))
                         do (incf at n))
                   ;; all of it read: a file cut short while it was read holds less
                   (= at (length octets)))
           (fill piece 0)))))

(defun wiping-refusal (fd stamp path same-as read)
  "Why the file at PATH, open as file descriptor (FD) with STAMP, is not to be
wiped, in words, or NIL: it does not hold the octets SAME-AS, when given
\(FD-HOLDS-P), or is no longer as it was when its stamp READ, when given, was
taken."
  (cond ((and read (not (tuatara.io:same-state-p read stamp)))
         (format nil "~a is not wiped: it has changed since it was encrypted" (tuatara.io:native-file-name path)))
        ((and same-as (not (ignoring-errors-reported ("comparing ~a" path) (fd-holds-p fd same-as path))))
         (format nil "~a is not wiped: what was encrypted does not hold the same octets"
                 (tuatara.io:native-file-name path)))))

(defun start-wiping (paths &key same-as read)
  "Wipe PATHS in the background (TUATARA.IO:WIPE-FILE, *WIPE-PASSES* times).
With SAME-AS, octets, or READ, the stamp of a file, the one path only once the
file opened to be wiped is seen to hold those octets, and to be as it was when
the stamp was taken (WIPING-REFUSAL), none wiped else, and SAME-AS overwritten
with zeros after."
  (tuatara.runtime:start-job-thread
   (make-wipe-job (current-buffer) paths same-as)
   (let ((passes *wipe-passes*)
         (check (and (or same-as read)
                     (lambda (fd stamp) (wiping-refusal fd stamp (first paths) same-as read)))))
     (lambda (job)
       (unwind-protect
            (let ((before 0))
              ;; their sizes asked here, not on the editor's thread
              (setf (wipe-job-total job) (* passes (loop for path in paths sum (tuatara.io:path-size path))))
              (dolist (path (wipe-job-paths job))
                (let ((size (* passes (tuatara.io:path-size path))))
                  (multiple-value-bind (done words)
                      (tuatara.io:wipe-file path :passes passes :check (and (eq path (first paths)) check)
                                                 :cancel (tuatara.runtime:job-cancel job)
                                                 :progress (lambda (n) (setf (wipe-job-done job) (+ before n))))
                    (case done
                      (:refused (setf (wipe-job-refused job) words) (return))
                      (:stopped (tuatara.runtime:job-check-stop))))
                  (push path (wipe-job-wiped job))
                  (incf before size))))
         (when same-as (fill same-as 0)))))
   :name "tuatara wipe"))

(defun wipe-question (question caveat &optional details)
  "Ask QUESTION, whether to wipe, a typed answer (YES-OR-NO-P*), true for yes.
Its details are DETAILS, lines or NIL, then CAVEAT, what wiping cannot
promise (WIPE-CAVEAT)."
  (yes-or-no-p* question :details (format nil "~@[~a~]Wiping cannot promise all is gone: ~a." details caveat)))

(defun confirm-wipe (paths &optional what what-details)
  "True when, asked, you say to wipe PATHS for good, the names of the first 20
\(NAMES-SHOWN) and what it cannot promise in the question's details; WHAT,
words naming them (\"3 files\"), or the name of one or how many, and
WHAT-DETAILS, lines more about them, such as where they are (the two values of
LIST-QUESTION)."
  (multiple-value-bind (words details)
      (if what
          (values what what-details)
          (list-question nil "file" paths :the nil :name-of #'tuatara.io:native-file-name))
    (wipe-question (format nil "Wipe ~a for good?" words)
                   (wipe-caveat paths)
                   (format nil "~@[~a~%~%~]~@[~a~%~%~]"
                           details (and (rest paths) (names-shown paths :name-of #'abbreviated-path))))))

(define-command wipe-file (:cursors :once)
  "Wipe the file shown (in a list of a directory, the one on the line; with
\\[universal-argument], or where there is none, asked for) after asking: its contents
overwritten with random octets, put on disk, then the file renamed and deleted,
in the background, so that it is not found again where the disk writes in
place. Where it does not, the old blocks stay until reused, and only the
disk's own encryption keeps them from being read: a copy-on-write file system
(btrfs, zfs) keeps old copies, and a solid-state drive may, which the question
says. A link, a directory, and a file with other names are refused."
  (let ((path (shown-file-argument "Wipe file: ")))
    (when (confirm-wipe (list path))
      (start-wiping (list path)))))

;;; After encrypting

(defun encryption-yours-p (encryption)
  "True when ENCRYPTION, as READ-ENCRYPTION chose it, can be opened by you
again: with a passphrase, or to one of your own keys (its :YOURS)."
  (or (getf encryption :symmetric) (getf encryption :yours)))

(defun wipe-original-question (what encryption caveat)
  "Ask whether to wipe WHAT once encrypted as ENCRYPTION says, a typed answer
\(YES-OR-NO-P*), true for yes. Its details say that the passphrase is asked
again first, that to keys none of which is yours it cannot be opened again,
and CAVEAT."
  (wipe-question (format nil "Wipe ~a?" what) caveat
                 (format nil "~:[~;The passphrase is asked again first.~%~]~
                              ~:[None of the keys is yours: it cannot be opened again.~%~;~]"
                         (getf encryption :symmetric) (encryption-yours-p encryption))))

(defun wipe-original (path target encryption read &key (passphrase nil passphrase-p))
  "Wipe the file at PATH, now encrypted as TARGET with ENCRYPTION: at once
when it is encrypted to keys only; with a passphrase, once the passphrase,
asked again (gpg-agent's cache passed by), opens TARGET to the very octets of
PATH, so that a passphrase mistyped or forgotten never loses the file. READ is
the stamp of the file gpg was given whole: without it, as when the file was
written to while gpg read it, or when the file has changed since, nothing is
wiped. PASSPHRASE, for the minibuffer's loopback, is asked for when not given, and
wiped once gpg has it."
  (cond
    ((null read)
     (wipe-string passphrase)
     (message "~a is not wiped: it was not all read, or changed, while it was encrypted"
              (tuatara.io:native-file-name path)))
    ((not (getf encryption :symmetric)) (start-wiping (list path) :read read))
    (t (run-gpg-work (format nil "checking the passphrase opens ~a" (tuatara.io:native-file-name target))
                     (list "--no-symkey-cache" "--decrypt" "--output" "-")
                     (lambda (output statuses ok said)
                       (if (and ok output (gpg-status-p statuses "DECRYPTION_OKAY"))
                           ;; compared with the file on the wiping's thread, never here
                           (start-wiping (list path) :same-as output :read read)
                           (progn
                             (message "~a is not wiped: the passphrase given does not open ~a (~a)"
                                      (tuatara.io:native-file-name path) (tuatara.io:native-file-name target)
                                      (gpg-failure-words statuses said))
                             (when output (fill output 0)))))
                     :input-path target
                     :passphrase (if passphrase-p
                                     passphrase
                                     (and (gpg-minibuffer-p)
                                          (gpg-read-passphrase (format nil
                                                                       "The passphrase again, to check it opens ~a: "
                                                                       (tuatara.io:native-file-name target)))))))))
