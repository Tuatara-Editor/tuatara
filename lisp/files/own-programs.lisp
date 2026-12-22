;;;; lisp/files/own-programs.lisp --- Programs of your own run shut in on copies of files, and what they report.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A program of your own that reads files a package hands it (a face
;;;; comparer, say) runs shut in the sandbox, unlike the desktop's programs
;;;; (external.lisp): on private copies of the files named by kind and
;;;; number, an AppImage unpacked once into the cache and run from there
;;;; read only (RUN-ON-COPIES).

(in-package #:tuatara.defaults)

(defun user-program-path (name &key setting)
  "The full path of the program NAME, a setting's value, or NIL when it is
not there. A path from the root, or from your home directory written with ~,
is taken as it is when it names a file that can be run. A path from anywhere
else (./tool, bin/tool) is never taken, for it would mean a file in whatever
directory the editor happens to be in. A name alone is looked for on your PATH
\(FIND-PROGRAM).
With SETTING, the symbol of the setting NAME is the value of, a path that is
not taken is refused rather than NIL, the words saying what is the matter and
naming SETTING: a relative path, no such file, a directory, or a file that
cannot be run. A name not on the PATH is still NIL, for the caller to say how
the program is installed (PROGRAM-MISSING)."
  (flet ((fault (control &rest arguments)
           (when setting (apply #'refuse control arguments))
           (return-from user-program-path nil)))
    (cond ((not (find #\/ name)) (tuatara.io:find-program name))
          ((not (or (uiop:string-prefix-p "/" name) (uiop:string-prefix-p "~" name)))
           (fault "~(~a~) is ~a, a relative path: set it to the program's full path" setting name))
          (t (let ((path (tuatara.io:native (tuatara.io:expand-path name))))
               (case (tuatara.io:path-kind path)
                 (:directory (fault "~a is a directory, not a program: set ~(~a~) to the program itself" path setting))
                 ((nil) (fault "Cannot find ~a: set ~(~a~)" path setting))
                 (t (or (tuatara.io:find-program path)
                        (fault "~a cannot be run: chmod +x it, or set ~(~a~) to one that can" path setting)))))))))

(defun appimage-p (path)
  "True when the file at PATH is an AppImage: an executable and linkable
format (ELF) program with the AppImage type 2 mark."
  (let ((head (ignoring-errors-reported ("reading ~a" path) (tuatara.io:file-head path 12))))
    (and head (>= (length head) 11)
         (tuatara.text:octets-at-p head '(#x7f 69 76 70))
         (= (aref head 8) 65) (= (aref head 9) 73) (= (aref head 10) 2))))

(defun unpacked-appimage (program cancel)
  "The directory, ending in /, where the AppImage PROGRAM is unpacked, unpacking
it the first time: run with --appimage-extract, outside the sandbox, as it is
your own program, into appimages/NAME/ in the cache, NAME its file's, once for
each version of it, the older ones deleted. It is unpacked under the lock of
unpacking.lock there, so that a second unpacking of it at the same time, in
this session or another, waits for the first and takes what it made, and it
counts as unpacked only once the file unpacked is written beside it, after
all of it. CANCEL, a cons, a job's, is heeded while the lock is waited for
and once the unpacking is done."
  (let* ((stamp (tuatara.io:path-stamp program))
         (root (private-cache-directory
                (format nil "appimages/~a/" (attachment-file-name (tuatara.io:native-file-name program) "program"))))
         (version (format nil "~d-~d" (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp)))
         (directory (tuatara.io:path-join root (format nil "~a/" version)))
         (unpacked (concatenate 'string directory "squashfs-root/"))
         (app-run (concatenate 'string unpacked "AppRun"))
         (done (concatenate 'string directory "unpacked")))
    (unless (eq :regular (tuatara.io:path-kind done :follow nil))
      (tuatara.io:ensure-private-directory root)
      (let ((lock (loop with lock-file = (tuatara.io:path-join root "unpacking.lock")
                        repeat 600
                        thereis (tuatara.io:open-lock-file lock-file :wait 1)
                        do (when (car cancel)
                             (tuatara.runtime:job-check-stop)
                             (refuse "Stopped before ~a was unpacked" (abbreviated-path program)))
                        finally (refuse "~a is being unpacked elsewhere still" (abbreviated-path program)))))
        (unwind-protect
             (unless (eq :regular (tuatara.io:path-kind done :follow nil))
               (dolist (old (ignoring-errors-reported ("listing ~a" root) (tuatara.io:directory-entries root)))
                 (unless (member (first old) (list version "unpacking.lock") :test #'string=)
                   (ignoring-errors-reported ("deleting ~a~a" root (first old))
                     (tuatara.io:delete-tree (tuatara.io:path-join root (first old))))))
               ;; what an unpacking that did not end left
               (when (tuatara.io:path-kind directory :follow nil)
                 (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory)))
               (tuatara.io:ensure-private-directory directory)
               (let ((ended-well (nth-value 1 (tuatara.io:program-output (list program "--appimage-extract")
                                                                         :capture nil :seconds 600
                                                                         :directory directory))))
                 (when (car cancel)
                   (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory))
                   (tuatara.runtime:job-check-stop))
                 (unless (and ended-well (eq :regular (tuatara.io:path-kind app-run)))
                   (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory))
                   (refuse "~a could not be unpacked" (abbreviated-path program)))
                 (tuatara.io:write-private-file done "")))
          (sb-posix:close lock))))
    unpacked))

(defun shut-in-program (program cancel)
  "The program at PROGRAM, a full path (USER-PROGRAM-PATH), made ready to run
shut in, as two values: the path to run, and what the sandbox is shown of it,
read only, as SANDBOX-RUN's DIRECTORIES take it. An AppImage runs from its
unpacked directory (UNPACKED-APPIMAGE, CANCEL heeded), that directory shown; a
program outside the system's own directories of programs has that file alone
shown; one in them, nothing."
  (cond ((appimage-p program)
         (let ((unpacked (unpacked-appimage program cancel)))
           (values (concatenate 'string unpacked "AppRun") (list (string-right-trim "/" unpacked)))))
        ((equal program (tuatara.io:sandbox-find-program (tuatara.io:native-file-name program)))
         (values program '()))
        (t (values program (list program)))))

(defvar *copies-place* "/tmp/files/"
  "Where a program run on copies of files (RUN-ON-COPIES) sees the copies.")

(defvar *copy-name-scanner*
  (cl-ppcre:create-scanner (format nil
                                   "~a[A-Za-z]+-[0-9]+(?:\\.[A-Za-z0-9]{1,5})?"
                                   (cl-ppcre:quote-meta-chars *copies-place*)))
  "What finds the name of a copy (COPY-FILE-NAME) in *COPIES-PLACE* in a
program's words.")

(defun copy-file-name (kind n path)
  "The name the copy of the file at PATH goes by: KIND, a word of letters,
and N, with PATH's ending when it is a short one of the letters A to Z and digits
\(master-1.jpg), so that nothing else of PATH reaches the program."
  (let ((ending (tuatara.io:native-file-type path)))
    (format nil "~a-~d~@[.~(~a~)~]" kind n
            (and ending (<= 1 (length ending) 5)
                 (every (lambda (c) (and (char< c (code-char 128)) (digit-char-p c 36))) ending)
                 ending))))

(defun copies-original-names (text names)
  "TEXT with each copy's name in it, as the program run on the copies saw it,
written as its file's own path, ~ for your home directory; NAMES is the table of
copies RUN-ON-COPIES gives back."
  (cl-ppcre:regex-replace-all
   *copy-name-scanner* text
   (lambda (match)
     (let ((path (gethash match names)))
       (if path
           (abbreviated-path path)
           ;; a copy with no ending, followed by a full stop and letters
           (let* ((dot (position #\. match :start (length *copies-place*)))
                  (path (and dot (gethash (subseq match 0 dot) names))))
             (if path (concatenate 'string (abbreviated-path path) (subseq match dot)) match)))))
   :simple-calls t))

(defun copies-output-json (output)
  "OUTPUT, the octets a program printed, read as JSON from its first {, as an
AppImage may print a line of its own before; NIL when there is none."
  (let* ((text (tuatara.text:lenient-string output))
         (start (position #\{ text)))
    (and start (ignoring-errors-reported ("reading a program's output as JSON")
                 (tuatara.text:json-read text :start start)))))

(defun run-on-copies (program groups arguments &rest keys &key cancel (memory tuatara-user:*sandbox-memory*) directories
                      &allow-other-keys)
  "Run PROGRAM, a full path (USER-PROGRAM-PATH), shut in on private copies of
files, as SANDBOX-RUN runs a program (KEYS are its own), and delete the copies
once it is done. GROUPS are the files, each (KIND . PATHS): each is copied into
a new directory of its own in sandbox-copies/ in the cache
\(NEW-PRIVATE-DIRECTORY), named by KIND and its place in PATHS from 1
\(COPY-FILE-NAME). One of PATHS may be (PATH . NAME), for the copy here of a file
on another machine: PATH is read, and NAME stands for it in the table returned
and in what is said. The program sees them in *COPIES-PLACE*, read only.
ARGUMENTS is a function given one argument for each group, the list of its
copies' names as the program sees them, returning the program's arguments.
PROGRAM is made ready as SHUT-IN-PROGRAM makes it, an AppImage unpacked first;
DIRECTORIES are shown to it besides. The memory all the sandbox's programs may
take together (*SANDBOX-TOTAL-MEMORY*) is raised to MEMORY for the run. Returns
four values: what it printed, how it went and what it said, as SANDBOX-RUN gives
them, and a table of each copy's name as the program sees it to its file's path
\(COPIES-ORIGINAL-NAMES). Call it from a job's thread, CANCEL being the job's."
  (multiple-value-bind (run shown) (shut-in-program program cancel)
    (tuatara.runtime:job-check-stop)
    (let ((directory (new-private-directory (private-cache-directory "sandbox-copies/")))
          (names (make-hash-table :test 'equal)))
      (unwind-protect
           (let ((seen (loop for (kind . paths) in groups
                             collect (loop for given in paths
                                           for (path . original) = (if (consp given) given (cons given given))
                                           for n from 1
                                           for name = (copy-file-name kind n path)
                                           for copy = (concatenate 'string *copies-place* name)
                                           do (unless (tuatara.io:copy-regular-file
                                                       path (concatenate 'string directory name) :cancel cancel)
                                                (tuatara.runtime:job-check-stop)
                                                (refuse "~a could not be copied for ~a" (abbreviated-path original)
                                                       (tuatara.io:native-file-name program)))
                                              (setf (gethash copy names) original)
                                           collect copy)))
                 (tuatara-user:*sandbox-total-memory* (tuatara.io:total-memory-for memory)))
             (multiple-value-bind (output outcome said)
                 (apply #'tuatara.io:sandbox-run run (apply arguments seen)
                        :directories
                        (append (list (cons (string-right-trim "/" directory) (string-right-trim "/" *copies-place*)))
                                shown directories)
                        :memory memory :cancel cancel
                        (alexandria:remove-from-plist keys :directories :memory :cancel))
               (values output outcome said names)))
        (delete-private-directory directory)))))

(defun run-on-copies-failure (label outcome said names seconds-setting)
  "Why a program run on copies (RUN-ON-COPIES) gave nothing to show, as a
sentence beginning with LABEL, the program's name: as SANDBOX-OUTCOME-WORDS
says it, but for a program that failed or gave no report, all it said
\(SAID), its copies' names written as their files' (NAMES); OUTCOME is how
the run went, SECONDS-SETTING the setting's symbol holding its seconds."
  (case outcome
    ((:unavailable :timeout :cancelled :too-much)
     (sandbox-outcome-words outcome said :label label :seconds-setting seconds-setting))
    (t (copies-original-names (string-trim '(#\Space #\Newline)
                                           (if (plusp (length said))
                                               said
                                               (format nil "~a ended without a report" label)))
                              names))))

(defun run-on-copies-for-report
    (program groups arguments &rest keys &key label missing seconds-setting &allow-other-keys)
  "Run the program PROGRAM names, a name or a path (USER-PROGRAM-PATH; an
error saying MISSING when it is not there), on private copies of files, as
RUN-ON-COPIES does with GROUPS, ARGUMENTS and the rest of KEYS, for at most
the seconds SECONDS-SETTING, a setting's symbol, holds; and read the JSON
report it prints (COPIES-OUTPUT-JSON). Returns three values: the report, or
NIL; the table of the copies' names to their files' paths; and with no
report, why, as a sentence beginning with LABEL (RUN-ON-COPIES-FAILURE).
Call it from a job's thread, the job's CANCEL given; the job stopping ends it."
  (let ((path (or (user-program-path program) (refuse "~a" missing))))
    (multiple-value-bind (output outcome said names)
        (apply #'run-on-copies path groups arguments :seconds (symbol-value seconds-setting)
               (alexandria:remove-from-plist keys :label :missing :seconds-setting))
      (tuatara.runtime:job-check-stop)
      (let ((report (and (eq outcome :done) (copies-output-json output))))
        (values report names (and (null report) (run-on-copies-failure label outcome said names seconds-setting)))))))
