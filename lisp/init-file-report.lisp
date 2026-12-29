;;;; lisp/init-file-report.lisp --- What went wrong with the init file, in a buffer shown as the editor starts.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defvar *init-file-report* '()
  "What went wrong with the init file as the editor started, pieces as
RENDER-PIECES takes them (INIT-FILE-REPORT); NIL when nothing did.")

(defvar *init-file-report-due* nil
  "True until the buffer telling what went wrong with the init file has been
shown (SHOW-INIT-FILE-REPORT).")

(defun report-words (text)
  "TEXT, from the init file, its name or the system, as the report shows it: each
control character, and each that hides or turns text, as its code
\(ESCAPE-CONTROLS), a tab as a space, and nothing in it read as a key."
  (escape-key-marks (escape-controls (substitute #\Space #\Tab text))))

(defun evidence-missed-words ()
  "What the report says of the evidence directories named in the part of the init
file that was not read; NIL when it was read to its end."
  (case (and (consp *init-file-outcome*) (car *init-file-outcome*))
    (:unread "Directories it names as evidence are NOT treated as evidence: files in them can be changed.")
    (:stopped (format nil "Directories named as evidence from line ~d on are NOT treated as evidence: files in them ~
                           can be changed."
                      (init-file-line)))))

(defun directories-report-words ()
  "What the report says of the directories that hold evidence and those not
trusted, a paragraph each: which are known (DIRECTORIES-KNOWN-P), and what that
means for the session."
  (let* ((unread (evidence-problems-words))
         (count (length (alexandria:ensure-list *evidence-directories*)))
         (evidence (directories-known-p '*evidence-directories*))
         (untrusted (directories-known-p '*untrusted-directories*)))
    (append
     (cond (unread
            (list (format nil "An entry of *evidence-directories* cannot be read. Until it is mended EVERY file counts ~
                               as evidence and is read-only, but for Tuatara's own (its configuration, where the init ~
                               file is mended, state, cache and packages).~:[ Other evidence directories the file ~
                               sets may not be known. Proceed with caution.~;~]"
                          evidence)))
           (evidence
            (list (format nil "Your evidence directories are known: ~:[the init file names none~;~:*~d entr~:@p of ~
                               *evidence-directories*~]."
                          (and (plusp count) count))))
           ((plusp count)
            (list (format nil "Your evidence directories may not all be known: ONLY those of the ~d entr~:@p in ~
                               force are treated as evidence in this session. Proceed with caution.~@[ ~a~]"
                          count (evidence-missed-words))))
           (t (list (format nil "Your evidence directories are not known: NOTHING is treated as evidence in this ~
                                 session. Proceed with caution.~@[ ~a~]"
                            (evidence-missed-words)))))
     (cond (untrusted '())
           ((subsetp (tuatara.runtime:setting-standard-value '*untrusted-directories*) *untrusted-directories*
                     :test #'equal)
            (list "Untrusted directories you added are not known; the standard ones still hold."))
           (t (list "Untrusted directories you added may not be known."))))))

(defun form-shown (form)
  "The lines of FORM, what failed in the init file, as the report shows them: a
text's own, or a form printed, cut short when it is long."
  (let ((text (if (stringp form)
                  form
                  (or (ignoring-errors-reported ("printing a form of the init file")
                        (let ((*package* (find-package :tuatara-user)))
                          (write-to-string form :case :downcase :pretty t :right-margin (- *help-column* 4) :lines 6
                                                :length 12 :level 6 :circle t :readably nil :escape t)))
                      ""))))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          repeat 6
          collect (report-words (if (> (length line) 200) (concatenate 'string (subseq line 0 200) "...") line)))))

(defun unreadable-part (path)
  "What keeps the file at PATH, a native name, from being read for want of leave,
links followed: the file itself, or the directory on the way to it that may not
be looked in; its STAMP as a second value, NIL when that cannot be told."
  (loop repeat 40
        for target = (ignore-errors (tuatara.io:symlink-target path))
        while target
        do (setf path (if (uiop:string-prefix-p "/" target)
                          target
                          (concatenate 'string (tuatara.io:parent-path path) target))))
  (loop repeat 200
        do (let ((stamp (tuatara.io:path-stamp path :failure nil)) (parent (tuatara.io:parent-path path)))
             (when (or stamp (string= parent path)) (return (values path stamp)))
             (setf path parent))))

(defun permission-advice (file)
  "What to do about the init file FILE that you have no leave to read,
paragraphs, and lists of commands: who owns it, or the directory that refuses,
and its mode, then the command that gives leave. Nothing is run."
  (multiple-value-bind (path stamp) (unreadable-part (tuatara.io:native file))
    (if (null stamp)
        (list (format nil "Look at who owns ~a and the directories it is in, and its mode." (report-words path)))
        (let* ((directory (eq (tuatara.io:stamp-kind stamp) :directory))
               (uid (tuatara.io:stamp-uid stamp))
               (mine (= uid (sb-posix:getuid)))
               (wanted (if directory #o100 #o400))
               (quoted (tuatara.text:shell-quoted path))
               (who (list (format nil "~a belongs to ~:[~a~;you~*~] and has the mode ~a."
                                  (report-words path) mine
                                  (report-words (or (tuatara.io:owner-name uid) (format nil "user ~d" uid)))
                                  (mode-words (tuatara.io:stamp-mode stamp)))))
               (command (cond ((and mine (zerop (logand wanted (tuatara.io:stamp-mode stamp))))
                               (format nil "chmod u+~:[r~;x~] ~a" directory quoted))
                              ((not mine)
                               (format nil "sudo chown ~d ~a" (sb-posix:getuid) quoted)))))
          (append who
                  (cond ((null command)
                         (list (format nil "Its mode lets you read it, so something else refuses: an access ~
                                            control list or a security rule (SELinux). These show them:")
                               (list (format nil "getfacl ~a" quoted) (format nil "ls -ldZ ~a" quoted))))
                        ;; a name with characters shown as codes would not be the same name typed
                        ((string/= command (report-words command))
                         (list (format nil "Give yourself leave to ~:[read it~;look in it~]." directory)))
                        (t (list (format nil "In a terminal, this gives you leave to ~:[read it~;look in it~]~:[ by ~
                                              making it yours; ask whoever looks after this computer first~;~]:"
                                         directory mine)
                                 (list command)))))))))

(defun init-file-advice (failure file)
  "What to do about FAILURE, an INIT-FILE-FAILURE of the init file FILE:
paragraphs, and lists of commands, a line each. Nothing is run."
  (ecase (init-file-failure-kind failure)
    (:permission (permission-advice file))
    (:drive (list "Its drive does not answer: look at the network, the server and whether the drive is mounted."))
    (:encoding
     (list (format nil "Line ~d is not UTF-8: octet ~:d of the file, counted from 1, is the first that is not. Save ~
                        the file as UTF-8, or write that character anew."
                   (line-said (init-file-failure-line failure)) (init-file-failure-detail failure))))
    (:unclosed
     (list (format nil "The form that begins on line ~d is never closed: put in the bracket or the double quote it ~
                        lacks. What is missing may be lines further down, just before the first line that is not ~
                        set in as it should be."
                   (line-said (init-file-failure-line failure)))))
    (:name
     (list (format nil "Line ~d uses a package, a function or a variable that is not there: look for a misspelt name, ~
                        or for one that belongs to a package loaded further down or not at all."
                   (line-said (init-file-failure-line failure)))))
    (:value
     (list (format nil "A setting on line ~d was given a value it does not take, or a list with an entry of the wrong ~
                        shape: the value is not taken, the entry left out. \\[describe-variable] tells which it takes."
                   (line-said (init-file-failure-line failure)))))
    (:setting
     (list (format nil "Line ~d gives a value to a name no setting has, and nothing reads it: look for a misspelt ~
                        name. \\[describe-variable] completes the names of the settings. A variable of your own is ~
                        made with defvar before it is given values."
                   (line-said (init-file-failure-line failure)))))
    (:given-up
     (list (format nil "The form on line ~d took long and you gave it up: look for a loop without end, or for ~
                        something it waits for."
                   (line-said (init-file-failure-line failure)))))
    (:package
     (list (format nil "The package on line ~d was not loaded, so its commands, keys and settings are missing; the ~
                        rest of Tuatara works without it. When its directory is not there, or is another one, mend ~
                        its :source. When it could not be fetched, look at the network. \\[package-manager] lists it ~
                        with what went wrong, and loads it again there without a new start."
                   (line-said (init-file-failure-line failure)))))
    ((nil)
     (list (if (eq :unread (init-file-failure-how failure))
               "Look at what stands at that name, and put a file you can read there."
               (format nil "Mend line ~d, or put a ; before each line of that form to leave it out."
                       (line-said (init-file-failure-line failure))))))))

(defun init-file-happened-words (failures)
  "What the report says first, going on from the init file's name: that it was
not read, or how far, and which lines failed, by FAILURES, in the order of their lines,
with how many more failed that are not among them (*INIT-FILE-FAILURES-NOT-KEPT*)."
  (let ((lines (remove-duplicates (loop for failure in failures
                                        when (eq :error (init-file-failure-how failure))
                                          collect (line-said (init-file-failure-line failure)))))
        (more (and (plusp *init-file-failures-not-kept*) *init-file-failures-not-kept*)))
    (flet ((failed (lines)
             (format nil "line~p ~{~d~^, ~} failed~@[, and there were ~d more failure~:p after those~]"
                     (length lines) lines more)))
      (case (and (consp *init-file-outcome*) (car *init-file-outcome*))
        (:unread "exists but could not be read. None of what it sets holds.")
        (:stopped (format nil "exists but was read only to line ~d: nothing from there on holds.~@[ Before that, ~a.~]"
                          (init-file-line) (and lines (failed lines))))
        (:error (format nil "was read, but ~a. ~:[The rest of it holds.~;What else does not hold is not known ~
                             from this list.~]"
                        (failed lines) more))
        (t "was read, but an entry of *evidence-directories* in it cannot be read.")))))

(defun init-file-report ()
  "What went wrong with the init file as it was read, pieces as RENDER-PIECES takes
them, words filled to *HELP-COLUMN*; NIL when nothing did, or there is none.
First what happened; then whether the directories that hold evidence are known;
the reason of each failure, with its line and form; and what to do. The file's
name and each line are buttons that open it there."
  (let* ((failures (stable-sort (reverse *init-file-failures*) #'< :key #'init-file-failure-line))
         (problems (evidence-problems-words))
         (file (config-file))
         (pieces '()))
    (when (or failures problems)
      (labels ((put (piece) (push piece pieces))
               (filled (text &key (keys t) (head ""))
                 (put (with-output-to-string (out) (write-filled out head text :keys keys))))
               (place (words line)
                 (put (list words :button (lambda () (show-file-line file (or line 1))))))
               (heading (words) (put (format nil "~%")) (put (cons words :heading)) (put (format nil "~2%")))
               (paragraphs (items)
                 (loop for (item . more) on items
                       do (if (listp item)
                              (dolist (line item) (put (format nil "    ~a~%" (escape-key-marks line))))
                              (filled item))
                          (when more (put (format nil "~%"))))))
        (put "Init file: ")
        (place (report-words (abbreviated-path file))
               (let ((first (or (find :stopped failures :key #'init-file-failure-how) (first failures))))
                 (and first (init-file-failure-line first))))
        (put (format nil "~2%"))
        (filled (format nil "Your init file ~a ~a" (report-words (abbreviated-path file))
                        (init-file-happened-words failures)))
        (put (format nil "~%"))
        (paragraphs (directories-report-words))
        (heading "Why")
        (dolist (words problems) (filled (report-words words) :keys nil))
        (loop for (failure . more) on failures
              do (if (eq :unread (init-file-failure-how failure))
                     (filled (report-words (init-file-failure-why failure)) :keys nil)
                     (let* ((number (init-file-failure-line failure))
                            (head (format nil "Line ~d:" (line-said number)))
                            (why (report-words (init-file-failure-why failure))))
                       (place head number)
                       ;; the words begin where the button ends
                       (put (subseq (with-output-to-string (out) (write-filled out head why :keys nil :indent 2))
                                    (length head)))))
                 (when (init-file-failure-form failure)
                   (put (format nil "~%~{    ~a~%~}" (form-shown (init-file-failure-form failure)))))
                 (when more (put (format nil "~%"))))
        (when (plusp *init-file-failures-not-kept*)
          (put (format nil "~%"))
          (filled (format nil "~d more failure~:p ~:*~[~;is~:;are~] not listed here. \\[view-echo-area-messages] ~
                               shows *Messages*, which has every one."
                          *init-file-failures-not-kept*)))
        (heading "What to do")
        (let ((advised (remove-duplicates failures :from-end t
                                                   :key (lambda (f) (cons (init-file-failure-kind f)
                                                                          (init-file-failure-line f)))
                                                   :test #'equal)))
          (dolist (failure advised)
            (paragraphs (init-file-advice failure file))
            (put (format nil "~%"))))
        (when problems
          (filled "Mend the entry named above; \\[describe-variable] *evidence-directories* tells how one is written.")
          (put (format nil "~%")))
        (filled (format nil "\\<help-mode>\\[push-button] on the file's name above opens it at the line, ~
                             \\[forward-button] goes to the next place, \\[quit-window] leaves this. Then start ~
                             Tuatara again: until then it goes on without what failed. tuatara -Q starts ~
                             without the file.")))
      (nreverse pieces))))

(defun init-file-report-text ()
  "The report of what went wrong with the init file as the editor started, as a
text for a terminal; NIL when nothing did."
  (and *init-file-report* (values (pieces-text *init-file-report* :keys t))))

(defun write-init-file-report (stream)
  "Write what went wrong with the init file as the editor started to STREAM;
nothing when nothing did."
  (let ((text (init-file-report-text)))
    (when text
      (write-string text stream)
      (finish-output stream))))

(defun show-init-file-report ()
  "Show what went wrong with the init file as the editor started in the buffer
*Init file*, in the selected window in front of what that shows, point on the
file's name; once a session, nothing when nothing did. \\<help-mode>\\[quit-window]
there brings back what was shown."
  (when (shiftf *init-file-report-due* nil)
    (let ((buffer (buffer-in-mode "*Init file*" 'help-mode)))
      (setf (buffer-kind buffer) :help
            (tuatara.buffer:buffer-local buffer :tells-of-init-file) t)
      (render-pieces buffer *init-file-report* :keys t :point :button)
      (display-buffer-at buffer :here))))

(defun init-file-report-tick (editor)
  "Tick function: show what went wrong with the init file (SHOW-INIT-FILE-REPORT)
once, when the start has shown all it shows."
  (declare (ignore editor))
  (setf *tick-functions* (remove 'init-file-report-tick *tick-functions*))
  (show-init-file-report)
  nil)

(defun make-init-file-report ()
  "Make the report of what went wrong with the init file (INIT-FILE-REPORT) anew."
  (setf *init-file-report* (ignoring-errors-reported ("telling what went wrong with the init file")
                             (init-file-report))))

(defun renew-init-file-report ()
  "Make the report of what went wrong with the init file again, when there is one,
as something of it is mended: what is still to be shown, and the buffer that
shows it, which says so when nothing is wrong any more."
  (when *init-file-report*
    (make-init-file-report)
    (unless *init-file-report* (setf *init-file-report-due* nil))
    (let ((buffer (tuatara.buffer:find-buffer "*Init file*")))
      (when (and buffer (tuatara.buffer:buffer-local buffer :tells-of-init-file))
        (render-pieces buffer (or *init-file-report*
                                  (list (format nil "What went wrong with your init file is mended: the packages it ~
                                                     names have loaded.~%")))
                       :keys t)))))

(defun prepare-init-file-report (editor)
  "Make the report of what went wrong with the init file, now read, and have it
shown once EDITOR has shown what it starts with; a daemon shows it to the first
client that comes (START-CLIENT)."
  (setf *init-file-report-due* (and (make-init-file-report) t)
        *tick-functions* (remove 'init-file-report-tick *tick-functions*))
  (when (and *init-file-report-due* (null (editor-idle-frontend editor)))
    ;; last, after the session's windows are laid out
    (setf *tick-functions* (append *tick-functions* (list 'init-file-report-tick)))))
