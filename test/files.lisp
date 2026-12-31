;;;; test/files.lisp --- Visiting, saving and reverting files, on every kind of file system.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test visiting-and-saving
  :description "Files: visiting keeps the text safe from other programs' changes; saving never loses a file and keeps its permissions, links and owner; changes on disk are noticed without holding the editor up; reverting reads the file again.")

(defun kill-buffers-under (directory)
  "Kill the buffers visiting a file in DIRECTORY or below it, changed or not,
so that none is left for a later test to find."
  (let ((prefix (namestring directory)))
    (dolist (buffer (copy-list tuatara.buffer:*buffers*))
      (let ((file (tuatara.buffer:buffer-file buffer)))
        (when (and file (uiop:string-prefix-p prefix (namestring file)))
          (ignore-errors (tuatara.buffer:kill-buffer buffer)))))))

(defun forget-kept-indexes (directory)
  "Remove the indexes kept on disk for DIRECTORY and the directories in it
(those of a directory kept read in a test), so that no test leaves one in the
cache directory. One still being read, and written there, is waited for: its
thread would write on in the directory as it is removed."
  (tuatara.runtime:wait-until
   (lambda ()
     (notany (lambda (thread) (equal "tuatara reading an indexed directory" (sb-thread:thread-name thread)))
             (sb-thread:list-all-threads)))
   30)
  (let ((indexes (merge-pathnames "indexes/" (tuatara.io:cache-directory)))
        (prefix (tuatara.io:path-file-name (namestring directory))))
    (dolist (kept (ignore-errors (uiop:subdirectories indexes)))
      (let ((name (car (last (pathname-directory kept)))))
        (when (and (stringp name) (uiop:string-prefix-p prefix name))
          (uiop:delete-directory-tree kept :validate (lambda (p) (search "/indexes/" (namestring p)))))))))

(defun forget-committed-lines ()
  "Forget the line hashes the gutter keeps of the texts git has. They are kept
by the text, whichever repository holds it, so that a text one test committed
is found read already by another that commits the same."
  (sb-ext:with-locked-hash-table (tuatara.defaults::**committed-lines**)
    (clrhash tuatara.defaults::**committed-lines**)))

(defun thread-cpu-time ()
  "The processor time this thread has used, in internal time units, less the
time spent collecting garbage: what work in the thread costs however busy the
rest of the machine is and however full the heap the tests before it left,
for a bound on work that does not wait for another thread or program. The
garbage the work makes is bounded by counting it, not by this. Notes that the
test running measures time (MEASURES)."
  (measures :time)
  (multiple-value-bind (seconds nanoseconds) (sb-unix:clock-gettime sb-unix:clock-thread-cputime-id)
    (- (+ (* seconds internal-time-units-per-second)
          (floor (* nanoseconds internal-time-units-per-second) 1000000000))
       sb-ext:*gc-run-time*)))

(defvar *slowdown-sink* 0
  "Where MACHINE-SLOWDOWN leaves its sum, so that the work is not dropped.")

(defun machine-slowdown ()
  "How many times longer than its processor time a short piece of work takes
on this thread now: 1 when the machine has a processor to spare, more when
other programs share it. A bound on how long something that waits for another
thread may take is multiplied by it."
  (let ((real (get-internal-real-time))
        (cpu (thread-cpu-time))
        (sum 0))
    (declare (fixnum sum))
    (dotimes (i 20000000) (setf sum (logxor sum i)))
    (setf *slowdown-sink* sum)
    (max 1 (/ (- (get-internal-real-time) real) (max 1 (- (thread-cpu-time) cpu))))))

(defun forget-trusted-under (directory)
  "Take the projects within DIRECTORY out of those trusted when asked."
  (let ((top (string-right-trim "/"
                                (or (tuatara.defaults::real-directory (namestring directory)) (namestring directory)))))
    (tuatara.defaults::state-list-drop
     tuatara.defaults::*trusted*
     (remove-if-not (lambda (entry) (and (stringp entry) (tuatara.io:path-within-p entry top)))
                    (tuatara.defaults::state-list-entries tuatara.defaults::*trusted*)))))

(defmacro with-test-directory ((directory &key in-cache) &body body)
  "Run BODY with DIRECTORY bound to a new empty directory in the tests' made-up
home (*TEST-HOME-DIRECTORY*), removed afterwards with everything in it, the
buffers visiting its files killed, the projects within it trusted no more and
the gpg-agents of keyrings made in it stopped.
With IN-CACHE it is in the tests' cache instead, on the drive of your home and
in no temporary directory, for the tests of a file system that shares blocks
\(btrfs) and of files trusted as standard: a test that types its path to a
question passes through your home there."
  `(let ((,directory (ensure-directories-exist
                      (merge-pathnames (format nil "test-~d-~36r/" (sb-posix:getpid) (random (expt 36 8) (load-time-value (make-random-state t))))
                                       (if ,in-cache (tuatara.io:cache-directory) *test-home-directory*)))))
     (unwind-protect (progn ,@body)
       (kill-buffers-under ,directory)
       (forget-kept-indexes ,directory)
       (forget-committed-lines)
       (forget-trusted-under ,directory)
       (stop-gnupg-homes-under ,directory)
       (uiop:delete-directory-tree ,directory :validate #'tests-own-path-p))))

(defun let-go-of-state-under (directory)
  "Have the lists kept between sessions written, for a minute at most on a slow
disk, and what still waits to be written under DIRECTORY, about to be deleted,
forgotten. FINISH-STATE-WRITES alone gives up after TUATARA.RUNTIME:*STOP-WAIT*:
a change left behind so is tried again at every later one, and said in the echo
area of other tests."
  (let ((tuatara.runtime:*stop-wait* 60))
    (tuatara.defaults::finish-state-writes))
  (flet ((under-p (file) (and file (tuatara.io:path-within-p file directory))))
    (dolist (list tuatara.defaults::*state-lists*)
      (sb-thread:with-mutex ((tuatara.defaults::state-list-lock list))
        (setf (tuatara.defaults::state-list-pending list)
              (remove-if #'under-p (tuatara.defaults::state-list-pending list) :key #'car))
        (when (under-p (tuatara.defaults::state-list-failing list))
          (setf (tuatara.defaults::state-list-failing list) nil))))))

(defmacro with-fresh-state (&body body)
  "Run BODY with a state directory of its own, empty, removed afterwards,
what is still being written to it written first (LET-GO-OF-STATE-UNDER)."
  (let ((old (gensym)) (state (gensym)))
    `(with-test-directory (,state)
       (let ((,old (sb-posix:getenv "XDG_STATE_HOME")))
         (sb-posix:setenv "XDG_STATE_HOME" (namestring ,state) 1)
         (tuatara.defaults::forget-state-paths)
         (unwind-protect (progn ,@body)
           ;; put back first: a change a thread makes from here on goes to a directory that stays
           (if ,old (sb-posix:setenv "XDG_STATE_HOME" ,old 1) (sb-posix:unsetenv "XDG_STATE_HOME"))
           (tuatara.defaults::forget-state-paths)
           (let-go-of-state-under (namestring ,state)))))))

;;; What may end the process, tried in one of its own

(defparameter *survival-seconds* 120
  "The longest a process of SURVIVES-IN-CHILD may take before it is ended and its
test fails.")

(defun survives-in-child (case &key (script "test/emulator/survives.lisp") (heap "2GB") address-space directory
                                 within)
  "Run SCRIPT, a file of this repository run with sbcl --script and given CASE,
a file to write to and DIRECTORY (by default one of the test's own). It runs
in a process of its own, so that what could end that process fails a test
rather than ending the tests. By default it is the script that shows the
output CASE names in a terminal (test/emulator/survives.lisp). HEAP is SBCL's dynamic
space; ADDRESS-SPACE, when given, holds the process to that many octets of
address space (ulimit -v). WITHIN, a command as a list of strings, is what starts
it when given (unshare, for a namespace of its own).
Returns what the script wrote to the file, read as Lisp (for the terminal,
what it showed after, a property list); the process's exit code, or
:TIMEOUT when it was ended after *SURVIVAL-SECONDS*; and what it printed,
its errors among it."
  (with-test-directory (dir)
    (let* ((out (merge-pathnames "shown" dir))
           (printed (merge-pathnames "printed" dir))
           (sbcl (append within
                         (list (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" heap "--noinform"
                               "--disable-ldb" "--end-runtime-options" "--script"
                               (namestring (asdf:system-relative-pathname :tuatara script))
                               case (namestring out) (namestring (or directory dir)))))
           (process (sb-ext:run-program "/bin/sh"
                                        (if address-space
                                            (list* "-c" "ulimit -v \"$1\" && shift && exec \"$@\"" "sh"
                                                   (princ-to-string (floor address-space 1024)) sbcl)
                                            (list* "-c" "exec \"$@\"" "sh" sbcl))
                                        :wait nil
                                        :output (namestring printed)
                                        :if-output-exists :supersede
                                        :error :output))
           (deadline (tuatara.runtime:deadline-in *survival-seconds*)))
      (loop while (and (sb-ext:process-alive-p process) (plusp (tuatara.runtime:seconds-left deadline)))
            do (sleep 1/10))
      (let ((code (if (sb-ext:process-alive-p process)
                      (progn (sb-ext:process-kill process 9) (sb-ext:process-wait process) :timeout)
                      (sb-ext:process-exit-code process))))
        (sb-ext:process-close process)
        (values (ignore-errors (with-open-file (in out) (with-standard-io-syntax (let ((*read-eval* nil)) (read in)))))
                code
                (or (ignore-errors (uiop:read-file-string printed)) ""))))))

(defmacro surviving ((shown case &rest keys) &body body)
  "Run BODY with SHOWN what the terminal showed of the output CASE names, or
what another script wrote for CASE, run in a process of its own
(SURVIVES-IN-CHILD, given KEYS: the script, what the process is held to),
once that process ended well; the tests skipped when
they run in Tuatara's own program, which runs no scripts as SBCL does."
  (let ((code (gensym "CODE")) (printed (gensym "PRINTED")))
    `(if (string-equal "sbcl" (pathname-name sb-ext:*runtime-pathname*))
         (multiple-value-bind (,shown ,code ,printed) (survives-in-child ,case ,@keys)
           (is eql 0 ,code "the process ended with ~a; it printed:~%~a" ,code ,printed)
           ,@body)
         (skip "these tests run in Tuatara's own program, not SBCL, which they start a process of" (true t)))))

(defmacro with-file-in-tmp ((path ending) &body body)
  "Run BODY with PATH bound to a new name for a file lying directly in /tmp,
as a download or a copy made to look at does, ending in ENDING; whatever BODY
puts there is removed afterwards."
  `(let ((,path (format nil "/tmp/tuatara-test-~d-~36r~a" (sb-posix:getpid)
                        (random (expt 36 8) (load-time-value (make-random-state t))) ,ending)))
     (unwind-protect (progn ,@body)
       (when (probe-file ,path) (delete-file ,path)))))

(defmacro with-visited ((buffer path) &body body)
  "Run BODY with BUFFER visiting the file at PATH, killed afterwards."
  `(let ((,buffer (tuatara.io:visit-file ,path)))
     (unwind-protect (progn ,@body)
       (tuatara.buffer:kill-buffer ,buffer))))

(defmacro with-test-home ((home) &body body)
  "Run BODY with HOME bound to a home directory of the test's own, in a new
temporary directory, holding the directories Documents/ and notes/ and the file
todo.org: ~ leads there meanwhile, never to your own home, and HOME is as it
was afterwards (unset when it was)."
  (let ((old (gensym "OLD")) (dir (gensym "DIR")))
    `(with-test-directory (,dir)
       (let ((,home (merge-pathnames "home/" ,dir))
             (,old (uiop:getenv "HOME")))
         (ensure-directories-exist (merge-pathnames "Documents/" ,home))
         (ensure-directories-exist (merge-pathnames "notes/" ,home))
         (put-file (merge-pathnames "todo.org" ,home) "* one")
         (unwind-protect
              (progn (sb-posix:setenv "HOME" (string-right-trim "/" (namestring ,home)) 1)
                     ;; the directory ~ named a moment ago is looked up again
                     (tuatara.runtime:forget-kept-answer tuatara.io::*default-directory-kept*)
                     ,@body)
           (if ,old (sb-posix:setenv "HOME" ,old 1) (sb-posix:unsetenv "HOME"))
           (tuatara.runtime:forget-kept-answer tuatara.io::*default-directory-kept*))))))

(defun save-buffer-file (buffer &key (path (tuatara.buffer:buffer-file buffer)) force)
  "Save BUFFER as PATH (its file by default) now, safely (WRITE-TEXT-FILE),
checked first as every save is (BEGIN-SAVE): a file changed on disk since the
buffer read or saved it signals FILE-CHANGED-ON-DISK unless FORCE. Returns the
file written."
  (multiple-value-bind (path expected version content transform mappings) (tuatara.io::begin-save buffer path force)
    (let ((written (tuatara.io::transformed-text transform (tuatara.text:version-rope version))))
      (multiple-value-bind (stamp target in-place)
          (tuatara.io:write-text-file written path :expected expected :mappings mappings)
        (tuatara.io::record-save buffer path stamp content written in-place)
        target))))

(defun put-file (path text)
  "Make the file at PATH hold TEXT (a string), as a new file."
  (alexandria:write-byte-vector-into-file (to-octets text) path :if-exists :supersede)
  path)

(defun saved-places ()
  "The places kept for visited files: (PATH . OCTET), the latest first."
  (tuatara.defaults::state-list-entries tuatara.defaults::*saved-places*))

(defun chosen-paths-path ()
  "Where the files and directories chosen lately are kept."
  (tuatara.defaults::state-list-path tuatara.defaults::*chosen-paths*))

(defparameter *tiny-png*
  (coerce '(137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 2 0 0 0 2 2 3 0 0 0 15 216 229 183 0 0 0 12 80 76
            84 69 255 0 0 0 255 0 0 0 255 255 255 255 251 0 96 246 0 0 0 12 73 68 65 84 8 215 99 16 96 216 0 0 0 228 0
            193 246 139 247 8 0 0 0 0 73 69 78 68 174 66 96 130)
          '(vector (unsigned-byte 8)))
  "A PNG image of 2 by 2 pixels: red, green, then blue, white.")

(defun put-program (path text)
  "Write TEXT, a shell script, at PATH as PUT-FILE does, runnable by you alone; its native name."
  (put-file path text)
  (sb-posix:chmod (namestring path) #o700)
  (namestring path))

(defun file-text (path)
  "The text of the file at PATH."
  (sb-ext:octets-to-string (alexandria:read-file-into-byte-vector path) :external-format :utf-8))

(defun read-file-corpus (root)
  "The text files under the directory ROOT, but those its .gitignore files
leave out, read at once into one FILE-CORPUS, as the search of many files
reads them (TUATARA.DEFAULTS::GATHER-TEXT-FILE), up to *SEARCH-FILES-LIMIT*
octets; true as a second value when files were left out."
  (let* ((root (tuatara.defaults::directory-name root))
         (texts '()) (size 0) (left-out nil)
         (gatherer (tuatara.defaults::make-corpus-gatherer
                    tuatara.defaults::*search-files-limit* most-positive-fixnum
                    (lambda (piece octets) (setf texts piece size octets))
                    (lambda (relative path) (declare (ignore relative path)) (setf left-out t)))))
    (multiple-value-bind (files more) (tuatara.defaults::files-under root :gitignore t)
      (dolist (file files)
        (tuatara.defaults::gather-text-file gatherer (cdr file) (car file)))
      (tuatara.defaults::gather-piece gatherer)
      (values (tuatara.defaults::make-corpus (mapcar (lambda (text) (cons (first text) (second text))) texts) size root)
              (or left-out more)))))

(defvar *time-step* 0
  "Seconds added to the clock by each BUMP-TIME, so that no two changes share a time.")

(defun bump-time (path)
  "Give the file at PATH a modification time of its own, later than any before,
so that a change shows whatever the clock's granularity."
  (let ((time (+ (sb-posix:time) 60 (incf *time-step*))))
    (sb-posix:utimes (namestring path) time time)))

(defun rewrite-in-place (path text)
  "Overwrite the file at PATH with TEXT where it is, keeping its inode, as a
program writing in place does."
  (let ((fd (sb-posix:open (namestring path) (logior sb-posix:o-wronly sb-posix:o-trunc))))
    (unwind-protect (tuatara.io:write-octets fd (to-octets text)) (sb-posix:close fd)))
  (bump-time path))

(defun replace-by-rename (path text)
  "Replace the file at PATH with a new one holding TEXT, renamed over it, as a
program saving that way does."
  (let ((temp (concatenate 'string (namestring path) ".other")))
    (put-file temp text)
    (sb-posix:rename temp (namestring path))
    (bump-time path)))

(defun write-from-another-program (path text)
  "Overwrite the file at PATH with TEXT in place from another process, as a
program writing in place does, and wait for it. Returns the seconds it took."
  (let ((start (monotonic-seconds))
        (process (sb-ext:run-program "/bin/sh" (list "-c" "printf %s \"$2\" > \"$1\"" "sh" (namestring path) text)
                                     :wait nil)))
    (loop repeat 3000 while (sb-ext:process-alive-p process) do (sleep 0.01))
    (bump-time path)
    (- (monotonic-seconds) start)))

(defun directory-names (directory)
  "The names in DIRECTORY, hidden ones included, sorted."
  (let ((dir (sb-posix:opendir (namestring directory))))
    (unwind-protect
         (sort (loop for entry = (sb-posix:readdir dir)
                     until (sb-alien:null-alien entry)
                     for name = (sb-posix:dirent-name entry)
                     unless (member name '("." "..") :test #'string=) collect name)
               #'string<)
      (sb-posix:closedir dir))))

(defun wait-for-snapshots ()
  "Wait until no background snapshot is still copying, and take them in."
  (loop repeat 1000
        while (some #'tuatara.runtime:job-running-p (tuatara.io:snapshots))
        do (sleep 0.01))
  (tuatara.io:finish-snapshots))

(defun directory-magic (directory)
  "The magic number of the file system holding DIRECTORY."
  (let ((fd (sb-posix:open (namestring directory) sb-posix:o-rdonly)))
    (unwind-protect (tuatara.io:fd-file-system fd) (sb-posix:close fd))))

(defmacro as-if-blocks-shared ((directory) &body body)
  "Run BODY as though the file system holding DIRECTORY shared blocks between
files, whatever it is: nothing is cloned to find out."
  (let ((devices (gensym "DEVICES")))
    `(let* ((,devices (make-hash-table :synchronized t))
            (tuatara.io::*block-sharing-file-systems* (list (directory-magic ,directory)))
            (tuatara.io::*block-sharing-devices* ,devices))
       (setf (gethash (tuatara.io:stamp-dev (tuatara.io:path-stamp ,directory)) ,devices) t)
       ,@body)))

(defparameter *lines-text* (format nil "~{line ~d~%~}" (loop for i below 3000 collect i))
  "A text of some 30,000 octets for the tests of large files, with the size limits turned down.")

(define-test (visiting-and-saving pieces-waited-for-again-and-again)
  ;; the thread searching files waits for the pieces still being read a tenth of a second at a time,
  ;; the lock held again after each wait that runs out, until it is told to stop
  (let ((pieces (tuatara.defaults::make-file-pieces '() '() nil))
        (cancel (list nil)))
    (let ((stopper (sb-thread:make-thread (lambda () (sleep 0.45) (setf (car cancel) t)))))
      (is eq nil (handler-case (tuatara.defaults::file-pieces-wait pieces 0 cancel)
                   (error (e) (princ-to-string e))))
      (sb-thread:join-thread stopper)))
  ;; a piece that comes meanwhile is given
  (let ((pieces (tuatara.defaults::make-file-pieces '() '() nil))
        (corpus (tuatara.defaults::make-corpus (list (cons "a.txt" (tuatara.text:string-octets "kea"))) 4 "/tmp/")))
    (let ((reader (sb-thread:make-thread (lambda ()
                                           (sleep 0.25)
                                           (tuatara.defaults::file-pieces-add pieces (list corpus) nil)))))
      (is eq corpus (tuatara.defaults::file-pieces-wait pieces 0 (list nil)))
      (sb-thread:join-thread reader))))

(define-test (visiting-and-saving descriptor-on-a-name-through-a-link)
  ;; the session's log is known under the cache home's name though a link leads there, as /home to /var/home
  (with-test-directory (dir)
    (let* ((real (ensure-directories-exist (merge-pathnames "real/" dir)))
           (link (concatenate 'string (namestring dir) "link"))
           (file (namestring (put-file (merge-pathnames "stderr.log" real) "log"))))
      (sb-posix:symlink (namestring real) link)
      (let ((fd (sb-posix:open file sb-posix:o-rdonly)))
        (unwind-protect
             (progn
               (true (string/= (sb-posix:readlink (format nil "/proc/self/fd/~d" fd))
                               (concatenate 'string link "/stderr.log")))
               (true (tuatara.io::fd-on-path-p fd (concatenate 'string link "/stderr.log")))
               (false (tuatara.io::fd-on-path-p fd (namestring (put-file (merge-pathnames "other" real) "x"))))
               (false (tuatara.io::fd-on-path-p fd (concatenate 'string link "/none"))))
          (sb-posix:close fd))))))

(define-test (visiting-and-saving isolation)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (upper (string-upcase *lines-text*))
          (tuatara.io:*memory-read-limit* 1024)
          (tuatara.io:*snapshot-free-margin* 0))
      ;; a small file is read into memory
      (let ((tuatara.io:*memory-read-limit* (* 1024 1024)))
        (with-visited (b path)
          (is eq :memory (tuatara.io:file-isolation b))
          (is string= *lines-text* (tuatara.buffer:buffer-string b))))
      ;; a large local file is read itself, under a lease: another program about to
      ;; write it waits until it is copied and the buffer reads the copy
      (with-visited (b path)
        (is eq :leased (tuatara.io:file-isolation b))
        (let ((seconds (write-from-another-program path upper)))
          (true (>= seconds tuatara.io::*lease-grace*))
          (true (< seconds 10)))
        (is string= upper (file-text path))
        (is string= *lines-text* (tuatara.buffer:buffer-string b))
        (is eq :changed (tuatara.io:check-file b))
        (tuatara.io:finish-leases)
        (true (member (tuatara.io:file-isolation b) '(:clone :snapshot))))
      ;; killing the buffer gives its lease up: nobody waits on a file no buffer reads
      (put-file path *lines-text*)
      (with-visited (b path)
        (is eq :leased (tuatara.io:file-isolation b)))
      (false (find-if (lambda (lease) (and (eq (tuatara.io::lease-status lease) :held)
                                           (equal (tuatara.io::lease-path lease) path)))
                      tuatara.io::*leases*))
      (tuatara.io:finish-leases)
      ;; killed while its file is being copied for a writer: no wait, the copy goes on,
      ;; the mapping kept until nothing reads it
      (put-file path *lines-text*)
      (let* ((b (tuatara.io:visit-file path))
             (lease (find-if (lambda (lease) (and (eq (tuatara.io::lease-status lease) :held)
                                                  (equal (tuatara.io::lease-path lease) path)))
                             tuatara.io::*leases*)))
        (true lease)
        (setf (tuatara.io::lease-status lease) :moving)
        (let ((began (monotonic-seconds)))
          (tuatara.buffer:kill-buffer b)
          (true (< (- (monotonic-seconds) began) (* 1/2 (machine-slowdown)))))
        (true (tuatara.buffer:buffer-lent-p b))
        (false (tuatara.io::lease-buffer lease))
        (setf (tuatara.io::lease-status lease) :released))
      (tuatara.io:finish-leases)
      ;; a file open for writing already gets no lease
      (let ((writer (sb-posix:open (namestring path) sb-posix:o-wronly)))
        (unwind-protect
             (with-visited (b path)
               (isnt eq :leased (tuatara.io:file-isolation b))
               (wait-for-snapshots))
          (sb-posix:close writer)))
      ;; without a lease, a large file is cloned where the file system shares blocks, else
      ;; copied in the background; either way a rewrite in place does not reach the buffer
      (let ((tuatara.io:*lease-large-files* nil))
        (with-visited (b path)
          (true (member (tuatara.io:file-isolation b) '(:clone :pending)))
          (wait-for-snapshots)
          (true (member (tuatara.io:file-isolation b) '(:clone :snapshot)))
          (rewrite-in-place path upper)
          (is string= *lines-text* (tuatara.buffer:buffer-string b))
          (is eq :changed (tuatara.io:check-file b))))
      ;; where nothing clones: mapped at once, copied in the background, then safe
      (put-file path *lines-text*)
      (let ((tuatara.io:*lease-large-files* nil) (tuatara.io:*clone-large-files* nil))
        (with-visited (b path)
          (is eq :pending (tuatara.io:file-isolation b))
          (wait-for-snapshots)
          (is eq :snapshot (tuatara.io:file-isolation b))
          (rewrite-in-place path upper)
          (is string= *lines-text* (tuatara.buffer:buffer-string b))
          (is eq :changed (tuatara.io:check-file b))))
      ;; and with no copy at all, a rewrite in place is caught: the buffer is stale and read-only
      ;; until reverted, which forgets the history, the text having been no longer trustworthy
      (put-file path *lines-text*)
      (let ((tuatara.io:*lease-large-files* nil) (tuatara.io:*clone-large-files* nil)
            (tuatara.io:*snapshot-large-files* nil))
        (with-visited (b path)
          (is eq :direct (tuatara.io:file-isolation b))
          (tuatara.buffer:buffer-insert b 0 "edit ")
          (rewrite-in-place path upper)
          (is eq :stale (tuatara.io:check-file b))
          (true (tuatara.buffer:buffer-local b :read-only))
          (fail (tuatara.buffer:buffer-insert b 0 "x"))
          (fail (tuatara.buffer:buffer-undo b))
          (fail (save-buffer-file b))
          (fail (tuatara.io:start-save b))
          (is eq :stale (tuatara.io:check-file b))      ; stays stale until reverted
          (tuatara.io:revert-buffer-file b)
          (is string= upper (tuatara.buffer:buffer-string b))
          (false (tuatara.buffer:buffer-local b :read-only))
          (false (tuatara.buffer:buffer-modified-p b))
          (is eq nil (tuatara.io:file-disk-state b))
          (false (tuatara.buffer:buffer-undo-stack b))))
      ;; no scratch files left behind
      (is equal '("big.txt") (directory-names dir)))))

(defun kept-slice (path)
  "Visit PATH, keep a slice of its text as a large kill does, and kill the
buffer. Returns the slice."
  (with-visited (b path)
    (tuatara.buffer:buffer-slice b 5 (tuatara.buffer:buffer-size b))))

(define-test (visiting-and-saving rewrite-keeping-size-and-time-is-stale)
  ;; a file shown from its own octets, written in place at its size and given its old modification
  ;; time back, makes the buffer stale all the same: the change time (ctime) tells it, and the
  ;; watcher reports it
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "kept-time.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024)
          (tuatara.io:*lease-large-files* nil) (tuatara.io:*clone-large-files* nil)
          (tuatara.io:*snapshot-large-files* nil))
      ;; a time of whole seconds, which utimes can give back exactly
      (bump-time path)
      (with-visited (b path)
        (is eq :direct (tuatara.io:file-isolation b))
        (let* ((before (tuatara.io:path-stamp path))
               (mtime (tuatara.io::stamp-mtime before)))
          (sleep 0.02)
          (let ((fd (sb-posix:open (namestring path) sb-posix:o-wronly)))
            (unwind-protect (tuatara.io:write-octets fd (to-octets (string-upcase *lines-text*)))
              (sb-posix:close fd)))
          (sb-posix:utimes (namestring path) (floor mtime 1000000000) (floor mtime 1000000000))
          (let ((after (tuatara.io:path-stamp path)))
            (true (tuatara.io::same-content-p before after) "the time is put back")
            (is eq :stale (tuatara.io::disk-status b before after))
            (let ((item (tuatara.io::make-watch-item b (namestring path) before nil)))
              (setf (tuatara.io::watch-item-reported item) before
                    (tuatara.io::watch-item-due item) 0)
              (is = 1 (length (tuatara.io::look-at-due (list item) (get-internal-real-time)))))))))))

;; a file shown from its own octets and renamed by Tuatara, its contents untouched, is not stale: the change
;; time (ctime) the rename moved is noted again
(define-test (visiting-and-saving changed-on-disk-names-file-as-it-is)
  ;; a name with [, * and ? is said as the system knows it, without Lisp's escapes
  (is string= "/x/a[1]*b?.txt changed on disk since it was read or saved"
      (princ-to-string (make-condition 'tuatara.io::file-changed-on-disk
                                       :path (sb-ext:parse-native-namestring "/x/a[1]*b?.txt")))))

(define-test (visiting-and-saving renamed-file-not-stale)
  (dolist (lease '(nil t))
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
            (to (namestring (merge-pathnames "renamed.txt" dir)))
            (tuatara.io:*memory-read-limit* 1024)
            (tuatara.io:*lease-large-files* lease) (tuatara.io:*clone-large-files* nil)
            (tuatara.io:*snapshot-large-files* nil))
        (with-visited (b path)
          (true (tuatara.io::reads-own-file-p b))
          (sleep 0.02)
          (tuatara.defaults::rename-path-following (namestring path) to :tell nil)
          (is equal to (tuatara.io:native (tuatara.buffer:buffer-file b)))
          (is eq :same (tuatara.io:file-status b) "lease ~a" lease))))))

(define-test (visiting-and-saving lease-failing-leaves-nothing-open)
  ;; a large file whose lease cannot be kept, because where a copy would go cannot be found or
  ;; no thread can watch the lease, fails to open, leaving no descriptor, mapping or lease
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "lease-fails.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024))
      (flet ((open-on-it ()
               (count-if (lambda (link) (and link (search "lease-fails.txt" link)))
                         (mapcar (lambda (fd) (ignore-errors (sb-posix:readlink (namestring fd))))
                                 (directory "/proc/self/fd/*" :resolve-symlinks nil))))
             (failing (name)
               (sb-int:encapsulate name 'failing (lambda (original &rest arguments)
                                                   (declare (ignore original arguments))
                                                   (error "No room for it.")))))
        (dolist (name '(tuatara.io::snapshot-directory tuatara.runtime:make-guarded-thread))
          (let ((tuatara.io::*lease-keeper* nil) (leases (length tuatara.io::*leases*)))
            (failing name)
            (unwind-protect (fail (tuatara.io::open-file-text (namestring path)))
              (sb-int:unencapsulate name 'failing))
            (is = 0 (open-on-it) "~(~a~)" name)
            (is = leases (length tuatara.io::*leases*) "~(~a~)" name)))))))

(define-test (visiting-and-saving file-not-taken-is-let-go-of)
  ;; a large file opened whose buffer cannot be made, or cannot take it when read again, is let go of: no lease
  ;; is left serving nothing
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "not-taken.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024))
      (flet ((failing (name function)
               (sb-int:encapsulate name 'failing (lambda (original &rest arguments)
                                                   (declare (ignore original arguments))
                                                   (error "No room for it.")))
               (unwind-protect (fail (funcall function))
                 (sb-int:unencapsulate name 'failing)))
             (held (serving)
               ;; the leases on it held, by whether a mapping is still kept for them
               (count-if (lambda (lease)
                           (and (equal (namestring path) (namestring (tuatara.io::lease-path lease)))
                                (eq (tuatara.io::lease-status lease) :held)
                                (eq serving (not (sb-ext:weak-pointer-p (tuatara.io::lease-mapping lease))))))
                         tuatara.io::*leases*)))
        (failing 'tuatara.buffer:make-buffer (lambda () (tuatara.io:visit-file (namestring path))))
        (is = 0 (held t) "a visit")
        (with-visited (buffer path)
          (is = 1 (held t))
          (failing 'tuatara.buffer:buffer-swap-text (lambda () (tuatara.io:revert-buffer-file buffer)))
          (is = 1 (held t) "read again, the buffer keeping its own"))))))

(define-test (visiting-and-saving visit-left-half-way-leaves-no-buffer)
  ;; whatever step of a visit fails, or is where C-g comes, no buffer of the file is left, nor a lease on it, the
  ;; place in it and its auto-saved copy are kept, and the next visit makes a buffer of its own, safe when it is to be
  (with-test-directory (dir)
    (let* ((path (namestring (put-file (merge-pathnames "evidence.txt" dir) *lines-text*)))
           (tuatara.io:*memory-read-limit* 1024)
           (copy (tuatara.defaults::auto-save-path path)) (left '()))
      (ensure-directories-exist copy)
      (alexandria:write-string-into-file "not saved yet" copy :if-exists :supersede)
      (flet ((buffers ()
               (remove path tuatara.buffer:*buffers*
                       :key (lambda (b)
                              (and (tuatara.buffer:buffer-file b) (namestring (tuatara.buffer:buffer-file b))))
                       :test-not #'equal))
             (leases ()
               ;; those not merely waiting for text no buffer has to be collected
               (count-if (lambda (lease)
                           (and (eq (tuatara.io::lease-status lease) :held)
                                (not (sb-ext:weak-pointer-p (tuatara.io::lease-mapping lease)))
                                (equal path (namestring (tuatara.io::lease-path lease)))))
                         tuatara.io::*leases*)))
        (unwind-protect
             (dolist (step '((tuatara.io::open-file-text) (tuatara.buffer:make-buffer)
                             (tuatara.io::take-opened-file) (tuatara.buffer:detect-line-ending)
                             (tuatara.io::note-file-tail) (tuatara.defaults::show-binary-in-hex)
                             (tuatara.io::file-writable-p . :usual)))
               ;; nothing comes between a file opened, or a buffer made, and its being known here
               (dolist (how (if (member (first step) '(tuatara.io::open-file-text tuatara.buffer:make-buffer))
                                '(:before)
                                '(:before :after)))
                 (dolist (leaving '(:error :quit))
                   (destructuring-bind (name . usual) step
                     (let ((reached nil) (safe (not usual)))
                       (sb-int:encapsulate name 'failing
                                           (lambda (original &rest arguments)
                                             (when (eq how :after) (apply original arguments))
                                             (push (mapcar #'tuatara.buffer:buffer-read-only-p (buffers)) reached)
                                             (if (eq leaving :error) (error "No room for it.") (throw 'left :left))))
                       (unwind-protect
                            (catch 'left
                              (handler-case (tuatara.defaults::visit-path-as-text path safe #'identity)
                                (error () :failed)))
                         (sb-int:unencapsulate name 'failing))
                       (true reached "~(~a~) is a step of a visit" name)
                       (when safe
                         (true (every (lambda (read-only) (every #'identity read-only)) reached)
                               "read-only from the first: ~(~a~)" name))
                       (is equal '() (buffers) "~(~a ~a ~a~)" name how leaving)
                       (is = 0 (leases) "~(~a ~a ~a~)" name how leaving)
                       (true (tuatara.io:path-kind copy) "~(~a ~a ~a~)" name how leaving)
                       (multiple-value-bind (buffer existing) (tuatara.io:visit-file path :safe safe)
                         (push buffer left)
                         (false existing)
                         (is eq safe (tuatara.io:safe-visit-p buffer))
                         (is eq safe (and (tuatara.buffer:buffer-read-only-p buffer) t))
                         (setf (tuatara.buffer:buffer-file buffer) nil)
                         (tuatara.buffer:kill-buffer buffer)
                         (tuatara.io:finish-leases)))))))
          (dolist (buffer (append left (buffers)))
            (when (tuatara.buffer:live-buffer-p buffer) (tuatara.buffer:kill-buffer buffer)))
          (tuatara.io:remove-file-if-there copy))))))

(define-test (visiting-and-saving file-taken-is-kept-whatever-fails-after)
  ;; an error once a buffer reads a large file's mapping, read again, lets go of nothing: the lease serves the buffer
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "taken.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024))
      (flet ((failing-tail (function)
               (sb-int:encapsulate 'tuatara.io::note-file-tail 'failing
                                   (lambda (original &rest arguments)
                                     (declare (ignore original arguments))
                                     (error "No room for it.")))
               (unwind-protect (fail (funcall function))
                 (sb-int:unencapsulate 'tuatara.io::note-file-tail 'failing)))
             (leases (buffer)
               (remove buffer tuatara.io::*leases* :key #'tuatara.io::lease-buffer :test-not #'eq)))
        (let ((buffer (tuatara.io:visit-file (namestring path))))
          (unwind-protect
               (progn
                 (is = 1 (length (leases buffer)) "a visit")
                 (let ((before (first (leases buffer))))
                   (failing-tail (lambda () (tuatara.io:revert-buffer-file buffer)))
                   (is = 1 (length (leases buffer)) "read again")
                   (isnt eq before (first (leases buffer)) "the lease on what was read last")
                   (is eq (first (leases buffer)) (tuatara.buffer:buffer-local buffer :file-lease))))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (visiting-and-saving kept-text)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (upper (string-upcase *lines-text*))
          (tail (subseq *lines-text* 5))
          (tuatara.io:*memory-read-limit* 1024))
      ;; text kept from a killed buffer stays good: its file stays mapped and leased,
      ;; and another program about to write the file waits until the text reads a copy
      (let ((slice (kept-slice path)))
        (is string= tail (tuatara.text:rope-string slice))
        (true (>= (write-from-another-program path upper) tuatara.io::*lease-grace*))
        (is string= upper (file-text path))
        (is string= tail (tuatara.text:rope-string slice)))
      (tuatara.io:finish-leases)
      ;; once nothing holds the text, the lease is given up
      (put-file path *lines-text*)
      (kept-slice path)
      (let ((lease (find-if (lambda (lease) (and (eq (tuatara.io::lease-status lease) :held)
                                                 (equal (tuatara.io::lease-path lease) path)))
                            tuatara.io::*leases*)))
        (true lease)
        (loop repeat 100 while (and lease (eq (tuatara.io::lease-status lease) :held))
              do (sb-ext:gc :full t) (sleep 0.02))
        (is eq :released (and lease (tuatara.io::lease-status lease))))
      (tuatara.io:finish-leases)
      ;; a buffer whose text was not kept closes its file at once
      (let ((mapping (with-visited (b path) (tuatara.buffer:buffer-mapping b))))
        (false (tuatara.text::mapping-live mapping)))
      ;; copying a large file's text, killing its buffer and pasting elsewhere
      (let ((tuatara-user:*clipboard-size-limit* 8))
        (dolist (splice (list nil 10))
          (let ((tuatara.buffer:*large-edit-octets* (or splice tuatara.buffer:*large-edit-octets*)))
            (multiple-value-bind (f editor) (run-keys "C-x h M-w C-x k C-x b k e p t RET C-y" :file (namestring path))
              (declare (ignore f))
              (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                (is string= "kept" (tuatara.buffer:buffer-name b))
                (is string= *lines-text* (tuatara.buffer:buffer-string b))
                (tuatara.buffer:kill-buffer b)))))
        (kill-buffers-visiting dir))
      (is equal '("big.txt") (directory-names dir)))))

(define-test (visiting-and-saving stamp-on-another-device-changed)
  ;; each check of whether a file is as it was takes a stamp alike in all but the device for a change
  (with-test-directory (dir)
    (let* ((directory (namestring dir))
           (path (put-file (concatenate 'string directory "a.txt") "as looked at"))
           (stamp (tuatara.io:path-stamp path :follow nil))
           (moved (tuatara.io:make-stamp (1+ (tuatara.io:stamp-dev stamp)) (tuatara.io:stamp-ino stamp)
                                         (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp)
                                         (tuatara.io:stamp-nlink stamp) (tuatara.io:stamp-mode stamp)
                                         (tuatara.io:stamp-uid stamp) (tuatara.io:stamp-gid stamp)
                                         (tuatara.io:stamp-ctime stamp))))
      (flet ((known (stamp)
               (list :dev (tuatara.io:stamp-dev stamp) :ino (tuatara.io:stamp-ino stamp)
                     :copy-size (tuatara.io:stamp-size stamp) :copy-mtime (tuatara.io:stamp-mtime stamp)
                     :copy-ctime (tuatara.io:stamp-ctime stamp))))
        (true (tuatara.io:same-state-p stamp (tuatara.io:path-stamp path)))
        (false (tuatara.io:same-state-p stamp moved))
        (true (search "changed after it was looked at"
                      (tuatara.defaults::open-in-place-externally path "a.txt" nil "text" "/bin/true" :stamp moved))
              "not opened outside")
        (true (tuatara.defaults::index-piece-kept-p (tuatara.defaults::make-index-piece nil nil "a.txt" stamp)
                                                    directory))
        (false (tuatara.defaults::index-piece-kept-p (tuatara.defaults::make-index-piece nil nil "a.txt" moved)
                                                     directory)
               "an index's piece not kept")
        (true (tuatara.defaults::remote-copy-intact-p path (known stamp)))
        (false (tuatara.defaults::remote-copy-intact-p path (known moved)) "a remote file's copy not intact")))))

(define-test (visiting-and-saving scratch-places)
  (with-test-directory (dir :in-cache t)
    (let ((path (put-file (merge-pathnames "a.txt" dir) "x")))
      ;; beside the file where its file system shares blocks, for a save to share them
      (as-if-blocks-shared (dir)
        (is equal dir (tuatara.io:scratch-directory path)))
      ;; elsewhere (exFAT on a USB stick) in the cache directory, when it has the room
      (let ((tuatara.io::*block-sharing-file-systems* '()))
        (is equal (tuatara.io:cache-directory) (tuatara.io:scratch-directory path))
        (is equal dir (tuatara.io:scratch-directory path :room (expt 2 62)))))))

(defun unnamed-copies (buffer)
  "The directories, as native names, of the unnamed files (snapshots, copies)
that BUFFER's mapping holds."
  (loop for (nil nil fd) in (car (tuatara.text::mapping-resources (tuatara.buffer:buffer-mapping buffer)))
        for link = (ignore-errors (sb-posix:readlink (format nil "/proc/self/fd/~d" fd)))
        when (and link (search " (deleted)" link))
          collect (namestring (uiop:pathname-directory-pathname
                               (uiop:parse-native-namestring (subseq link 0 (search " (deleted)" link)))))))

(define-test (visiting-and-saving copies-places)
  (with-test-directory (dir :in-cache t)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (upper (string-upcase *lines-text*))
          (cache (namestring (truename (tuatara.io:cache-directory))))
          (tuatara.io:*memory-read-limit* 1024)
          (tuatara.io:*snapshot-free-margin* 0))
      ;; a copy of the file goes beside it where blocks are shared (a clone), else to the cache
      (as-if-blocks-shared (dir)
        (is equal dir (tuatara.io::snapshot-directory path :local)))
      (let ((tuatara.io::*block-sharing-file-systems* '()))
        (is equal (tuatara.io:cache-directory) (tuatara.io::snapshot-directory path :local))
        (is equal dir (tuatara.io::snapshot-directory path :local :room (expt 2 62)))
        (is equal (tuatara.io:cache-directory) (tuatara.io::snapshot-directory path :remote))
        ;; there no clone is tried: the file is copied in the background, to the cache
        (let ((tuatara.io:*lease-large-files* nil))
          (with-visited (b path)
            (is eq :pending (tuatara.io:file-isolation b))
            (wait-for-snapshots)
            (is eq :snapshot (tuatara.io:file-isolation b))
            (is equal (list cache) (unnamed-copies b))
            (rewrite-in-place path upper)
            (is string= *lines-text* (tuatara.buffer:buffer-string b))))
        ;; and a leased file is copied there when another program is about to write it
        (put-file path *lines-text*)
        (with-visited (b path)
          (is eq :leased (tuatara.io:file-isolation b))
          (write-from-another-program path upper)
          (is string= *lines-text* (tuatara.buffer:buffer-string b))
          (tuatara.io:finish-leases)
          (is equal (list cache) (unnamed-copies b))))
      (tuatara.io:finish-leases)
      (is equal '("big.txt") (directory-names dir)))))

(define-test (visiting-and-saving remote-file-systems)
  ;; a file system counted as remote: nothing is cloned or copied beside the
  ;; file; the copy goes to the cache directory, and saving works as anywhere
  (with-test-directory (dir)
    (let* ((path (put-file (merge-pathnames "shared.txt" dir) *lines-text*))
           (tuatara.io::*remote-file-systems* (cons (list (directory-magic dir)) tuatara.io::*remote-file-systems*))
           (tuatara.io:*memory-read-limit* 1024)
           (tuatara.io:*snapshot-free-margin* 0))
      (with-visited (b path)
        (is eq :pending (tuatara.io:file-isolation b))
        (wait-for-snapshots)
        (is eq :snapshot (tuatara.io:file-isolation b))
        (tuatara.buffer:buffer-insert b 0 "remote ")
        (save-buffer-file b)
        (is string= (concatenate 'string "remote " *lines-text*) (file-text path)))
      (is equal '("shared.txt") (directory-names dir)))))

(define-test (visiting-and-saving remote-told-without-looking)
  ;; a path is told remote from the drives mounted and the links on its way, nothing on the remote drive looked at
  (with-test-directory (dir)
    (let* ((top (string-right-trim "/" (sb-ext:native-namestring (truename dir))))
           (remote (concatenate 'string top "/remote"))
           (mounts (list (cons "/" :local) (cons remote :remote)))
           (looked '()))
      (ensure-directories-exist (concatenate 'string remote "/"))
      (ensure-directories-exist (concatenate 'string top "/x/"))
      (sb-posix:symlink (concatenate 'string remote "/pic.png") (concatenate 'string top "/link.png"))
      (sb-posix:symlink "remote" (concatenate 'string top "/near"))
      (sb-int:encapsulate 'tuatara.io:path-stamp 'remote-told
                          (lambda (function path &rest more)
                            (push (tuatara.io:native path) looked)
                            (apply function path more)))
      (unwind-protect
           (progn
             (is eq :remote (tuatara.io:path-class-from-mounts (concatenate 'string remote "/pic.png") mounts))
             (is eq :remote (tuatara.io:path-class-from-mounts (concatenate 'string top "/link.png") mounts))
             (is eq :remote (tuatara.io:path-class-from-mounts
                             (uiop:parse-native-namestring (concatenate 'string top "/link.png")) mounts))
             (is eq :remote (tuatara.io:path-class-from-mounts (concatenate 'string top "/near/pic.png") mounts))
             (is eq :remote (tuatara.io:path-class-from-mounts (concatenate 'string top "/x/../remote") mounts))
             (is eq :local (tuatara.io:path-class-from-mounts (concatenate 'string top "/remote-not/pic.png") mounts)))
        (sb-int:unencapsulate 'tuatara.io:path-stamp 'remote-told))
      (false (find-if (lambda (path) (uiop:string-prefix-p (concatenate 'string remote "/") path)) looked))
      ;; with no remote drive, the link leads to a local file
      (is eq :local (tuatara.io:path-class-from-mounts (concatenate 'string top "/link.png") (list (cons "/" :local))))
      (is equal '(:remote :remote :remote :local :pseudo :local)
          (mapcar #'tuatara.io:mount-type-class '("nfs4" "fuse.sshfs" "cifs" "ext4" "proc" "fuse-not")))
      ;; the type read from the mount table, after its optional fields
      (let ((info (put-file (merge-pathnames "mountinfo" dir)
                            (format nil "1 0 0:900 / / rw shared:1 - ext4 /dev/x rw~%2 1 0:901 / ~a rw - nfs4 h:/ rw~%"
                                    remote))))
        (let ((tuatara.defaults::*mounts-info-file* (namestring info))
              (tuatara.defaults::*mount-classes* (cons 0 '())))
          (is equal (list "ext4" "nfs4") (mapcar #'fourth (tuatara.defaults::mounts-shown)))
          (is eq :remote (tuatara.defaults::path-mount-class (concatenate 'string top "/link.png")))
          (is eq :local (tuatara.defaults::path-mount-class (concatenate 'string top "/near-not"))))))))

(define-test (visiting-and-saving pseudo-and-special)
  ;; the files of /proc are read to their end, whatever size they report
  (with-visited (b "/proc/self/status")
    (is eq :memory (tuatara.io:file-isolation b))
    (true (search "Name:" (tuatara.buffer:buffer-string b)))
    (is eq :same (tuatara.io:file-status b)))
  ;; but no further than what is read into memory: one that gives more, never ending, is refused
  (let ((tuatara.io:*memory-read-limit* 64))
    (fail (tuatara.io:open-file-text "/proc/self/status") tuatara.io:file-system-error))
  ;; devices, named pipes and directories are refused, without waiting on the pipe
  (fail (tuatara.io:visit-file "/dev/null") tuatara.io:file-system-error)
  (fail (tuatara.io:visit-file (tuatara.io:cache-directory)) tuatara.io:file-system-error)
  (with-test-directory (dir)
    (let ((fifo (namestring (merge-pathnames "pipe" dir))))
      (sb-posix:mkfifo fifo #o600)
      (fail (tuatara.io:visit-file fifo) tuatara.io:file-system-error)))
  ;; a pseudo file is written in place, in one write, with no guard or backup
  ;; (the process's name: the kernel keeps what is written, and adds a newline when read)
  (let ((old (string-right-trim '(#\Newline) (uiop:read-file-string "/proc/self/comm"))))
    (with-visited (b "/proc/self/comm")
      (unwind-protect
           (progn (tuatara.buffer:buffer-replace b 0 (tuatara.buffer:buffer-size b) "tuatara-test")
                  (save-buffer-file b)
                  (is string= (format nil "tuatara-test~%") (uiop:read-file-string "/proc/self/comm")))
        (with-open-file (out "/proc/self/comm" :direction :output :if-exists :overwrite)
          (write-string old out))))))

(defun inotify-to-be-had-p ()
  "True when the system gives this account an inotify instance, asked of the system itself and not of what is tested;
NIL when it has as many as it may have, or no file descriptor is left. Any other answer is an error."
  (let ((fd (sb-alien:alien-funcall (sb-alien:extern-alien "inotify_init1" (function sb-alien:int sb-alien:int)) 0)))
    (cond ((>= fd 0) (sb-posix:close fd) t)
          ((member (sb-alien:get-errno) (list sb-posix:emfile sb-posix:enfile)) nil)
          (t (error "inotify_init1: ~a" (sb-int:strerror (sb-alien:get-errno)))))))

(defmacro with-inotify ((inotify) &body body)
  "Run BODY with INOTIFY an inotify instance of its own, closed afterwards. An account may hold only so many, those of
every program and test run counted: when the system has none left (INOTIFY-TO-BE-HAD-P), the tests of BODY are skipped,
and it is said why. An error when it has one and TUATARA.IO::INOTIFY-OPEN gives none."
  `(let ((,inotify (or (tuatara.io::inotify-open)
                       (and (inotify-to-be-had-p)
                            (or (tuatara.io::inotify-open) (error "INOTIFY-OPEN gives no instance, and there is one"))))))
     (if (null ,inotify)
         (skip "no inotify instance is left for this account" (true nil))
         (unwind-protect (progn ,@body)
           (tuatara.runtime:close-fd-quietly ,inotify)))))

(defun count-opens (inotify path function)
  "Call FUNCTION, of no arguments, its errors taken as its value, and return
how many times the file at PATH was opened meanwhile, as the system's file
events say (opened, not only named or examined), and FUNCTION's value as a
second value. INOTIFY is the inotify instance asked."
  (let* ((watch (tuatara.io::inotify-watch inotify (namestring path) #x20)) ; IN_OPEN
         (value (handler-case (funcall function) (error (e) e)))
         (opens (count-if (lambda (event) (logtest #x20 (second event)))
                          (tuatara.io::inotify-events inotify (make-array 65536 :element-type '(unsigned-byte 8))))))
    (tuatara.io::inotify-unwatch inotify watch)
    (values opens value)))

(define-test (visiting-and-saving devices-never-opened)
  ;; a named pipe or a device, reached by a link, is refused before it is opened: opening a serial
  ;; line or a tape does something to it, a safe visit included. A named pipe stands for a device
  ;; here, whose opens the system's file events count.
  (with-test-directory (dir)
    (let ((fifo (namestring (merge-pathnames "pipe" dir)))
          (link (namestring (merge-pathnames "evidence.txt" dir)))
          (null-link (namestring (merge-pathnames "device.txt" dir))))
      (sb-posix:mkfifo fifo #o600)
      (sb-posix:symlink fifo link)
      (sb-posix:symlink "/dev/null" null-link)
      (with-inotify (inotify)
        ;; the count sees a real open
        (is = 1
            (count-opens inotify fifo
                         (lambda ()
                           (sb-posix:close (sb-posix:open fifo (logior sb-posix:o-rdonly sb-posix:o-nonblock))))))
        (dolist (try (list (lambda () (tuatara.io:visit-file link :safe t))
                           (lambda () (tuatara.io:visit-file link))
                           (lambda () (tuatara.io:open-for-reading link t))
                           (lambda () (tuatara.io:call-with-file link (constantly t)))
                           (lambda () (tuatara.io:file-text link :limit 100))
                           (lambda () (tuatara.io:file-head link))
                           (lambda () (tuatara.io:read-entry-start dir (tuatara.text:string-octets "evidence.txt") 10))
                           (lambda () (tuatara.io:copy-regular-file link (namestring (merge-pathnames "copy" dir))))))
          (multiple-value-bind (opens value) (count-opens inotify fifo try)
            (is = 0 opens)
            (true (or (null value) (typep value 'tuatara.io:file-system-error))))))
      (let ((refusal (handler-case (tuatara.io:visit-file null-link :safe t)
                       (tuatara.io:file-system-error (e) (tuatara.io:file-system-error-reason e)))))
        (true (search "a device" refusal)))
      ;; a file is still read, its access time kept
      (let ((file (namestring (merge-pathnames "plain.txt" dir))))
        (put-file file "plain")
        (sb-posix:utimes file 946681200 946681200)
        (is string= "plain" (tuatara.io:file-text file))
        (is = 946681200 (sb-posix:stat-atime (sb-posix:stat file)))
        ;; a file larger than a limit: refused, or what TOO-LARGE gives
        (fail (tuatara.io:file-text file :limit 3) tuatara.io:file-system-error)
        (is eq :large
            (tuatara.io:file-text file :limit 3 :too-large (lambda (name size) (declare (ignore name size)) :large)))
        (is eq :none (tuatara.io:file-text (namestring (merge-pathnames "absent" dir)) :missing :none))
        (is eq :none (tuatara.io:file-text (namestring (merge-pathnames "plain.txt/under" dir)) :missing :none))
        ;; a file there is opened at once, not looked at first, so that one taken away meanwhile is missing
        (let ((looks 0))
          (sb-int:encapsulate 'tuatara.io:path-stamp 'counted
                              (lambda (function &rest arguments) (incf looks) (apply function arguments)))
          (unwind-protect (is string= "plain" (tuatara.io:file-text file :missing :none))
            (sb-int:unencapsulate 'tuatara.io:path-stamp 'counted))
          (is = 0 looks)))))
  ;; foreign memory: zeroed when asked, copied out by length or to its zero octet
  (tuatara.io:with-foreign-memory (sap 8 :zero t)
    (is equalp #(0 0 0 0) (tuatara.io:sap-octets sap 4))
    (setf (sb-sys:sap-ref-8 sap 0) 104 (sb-sys:sap-ref-8 sap 1) 105)
    (is equalp #(104 105) (tuatara.io:sap-octets sap))
    (true (tuatara.runtime:null-pointer-p (tuatara.runtime:null-pointer)))))

(defun mounted-read-only-p (file)
  "True when /proc/self/mounts says FILE, a native name from the root, lies
on a drive mounted read-only: the last mounted at the longest place holding
it has ro among its options."
  (let ((best nil) (longest -1))
    (dolist (line (tuatara.defaults::mount-table-lines "/proc/self/mounts") best)
      (let* ((fields (tuatara.text:split-words line '(#\Space)))
             (place (and (third fields) (tuatara.defaults::mount-field (second fields))))
             (n (length place)))
        (when (and place (>= n longest)
                   (or (string= place "/")
                       (and (< n (length file)) (string= place file :end2 n) (char= (char file n) #\/))))
          (setf longest n
                best (and (member "ro" (tuatara.text:split-words (fourth fields) '(#\,)) :test #'string=) t)))))))

(define-test (visiting-and-saving read-only-mount)
  ;; in the toolbox on Fedora Atomic the host's /usr is mounted read-only: nothing can change a
  ;; file there, so a large one is mapped without a copy, and saving there fails cleanly
  (let ((file (find-if (lambda (file) (and (probe-file file) (mounted-read-only-p file)))
                       '("/run/host/usr/bin/bash" "/run/host/usr/bin/ls"))))
    (if (null file)
        (skip "No read-only mount to try" (true t))
        (let ((fd (sb-posix:open file sb-posix:o-rdonly)))
          (unwind-protect (true (tuatara.io:read-only-mount-p fd)) (sb-posix:close fd))
          (let ((tuatara.io:*memory-read-limit* 1024))
            (with-visited (b file)
              (is eq :direct (tuatara.io:file-isolation b))
              (false (tuatara.io:snapshots))))
          (fail (tuatara.io:write-text-file (tuatara.text:string->rope "x")
                                            (merge-pathnames "tuatara-test-file"
                                                             (uiop:pathname-directory-pathname file)))
                tuatara.io:file-system-error)))))

(define-test (visiting-and-saving arguments-handed-on-as-octets)
  ;; a program run again gets each argument as the system gets a name: a raw byte's
  ;; character as its octet, the rest as UTF-8
  (let ((argv (tuatara.io::argument-vector (list "tuatara"
                                                 (format nil "bad~cn~cme" (code-char #xDCFF) (code-char #xE9))))))
    (unwind-protect
         (progn
           (is equalp (tuatara.text:string-octets "tuatara")
               (tuatara.io:sap-octets (sb-alien:alien-sap (sb-alien:deref argv 0))))
           (is equalp #(98 97 100 255 110 195 169 109 101)
               (tuatara.io:sap-octets (sb-alien:alien-sap (sb-alien:deref argv 1))))
           (true (tuatara.runtime:null-pointer-p (sb-alien:alien-sap (sb-alien:deref argv 2)))))
      (tuatara.io::free-argument-vector argv))))

(define-test (visiting-and-saving snapshots-have-one-name)
  ;; the background snapshots not yet taken in are asked for by one name
  (is eq :external (nth-value 1 (find-symbol "SNAPSHOTS" :tuatara.io)))
  (false (find-symbol "SNAPSHOTS-RUNNING" :tuatara.io)))

(define-test (visiting-and-saving stamp-failure-reported)
  ;; a file in a directory that may not be looked into: an error, unless any failure is asked to
  ;; give NIL, when debug mode keeps it in its log; a file not there is NIL either way
  (with-test-directory (dir)
    (let* ((directory (ensure-directories-exist (merge-pathnames "closed/" dir)))
           (path (tuatara.io:native (put-file (merge-pathnames "inside.txt" directory) "text"))))
      (drain-debug-reports)
      (sb-posix:chmod (namestring directory) 0)
      (unwind-protect
           (progn
             (fail (tuatara.io:path-stamp path) 'tuatara.io:file-system-error)
             (false (tuatara.io:path-stamp path :failure nil))
             (false (tuatara.io:path-kind path))
             (true (sb-concurrency:queue-empty-p tuatara.runtime:*debug-reports*))
             (tuatara.runtime:set-debug t)
             (false (tuatara.io:path-stamp path :failure nil))
             (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                while report collect (princ-to-string (fourth report)))))
               (true (find-if (lambda (text) (search (format nil "examining ~a failed" path) text)) texts)
                     "~s" texts)))
        (sb-posix:chmod (namestring directory) #o700)
        (drain-debug-reports))
      (false (tuatara.io:path-stamp (format nil "~amissing" (tuatara.io:native directory))))
      (false (tuatara.io:path-stamp (format nil "~amissing" (tuatara.io:native directory)) :failure nil))
      (true (tuatara.io:path-stamp path :failure nil)))))

(define-test (visiting-and-saving file-status-failure-reported)
  ;; a visited file whose directory may no longer be looked into: its state on disk is not known,
  ;; and debug mode keeps why in its log
  (with-test-directory (dir)
    (let* ((directory (ensure-directories-exist (merge-pathnames "shut/" dir)))
           (path (tuatara.io:native (put-file (merge-pathnames "kept.txt" directory) "text"))))
      (with-visited (b path)
        (drain-debug-reports)
        (sb-posix:chmod (namestring directory) 0)
        (unwind-protect
             (progn
               (is eq :unknown (tuatara.io:file-status b))
               (tuatara.runtime:set-debug t)
               (is eq :unknown (tuatara.io:file-status b))
               (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                  while report collect (princ-to-string (fourth report)))))
                 (true (find-if (lambda (text) (search (format nil "examining ~a failed" path) text)) texts)
                       "~s" texts)))
          (sb-posix:chmod (namestring directory) #o700)
          (drain-debug-reports))))))

(define-test (visiting-and-saving writing-told-failure-reported)
  ;; a failing teller of files written fails nothing else, and is in the debug log; a directory
  ;; that is not there cannot be written, and that is no failure
  (drain-debug-reports)
  (unwind-protect
       (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-say-writing
                                                          (lambda (words) (error "cannot tell of ~a" words)))))
         (tuatara.runtime:set-debug t)
         (false (tuatara.io:tell-writing "a file"))
         (false (tuatara.io:writable-p "/nonexistent-tuatara-directory/file"))
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (princ-to-string (fourth report)))))
           (true (find-if (lambda (text) (search "telling of a file written failed: cannot tell of a file" text)) texts)
                 "~s" texts)
           (false (find-if (lambda (text) (search "nonexistent-tuatara-directory" text)) texts) "~s" texts)))
    (drain-debug-reports)))

(defmacro gathering-messages ((said) &body body)
  "Run BODY with every message pushed on SAID, a variable, too."
  (alexandria:with-gensyms (put)
    `(flet ((,put (f control &rest arguments)
              (push (apply #'format nil control arguments) ,said)
              (apply f control arguments)))
       (sb-int:encapsulate 'tuatara.defaults::message 'said #',put)
       (unwind-protect (progn ,@body)
         (sb-int:unencapsulate 'tuatara.defaults::message 'said)))))

(defun call-with-writes-met (function meet)
  "Call FUNCTION, MEET called with the name of each file a save writes, on the thread that writes it, before it does."
  (sb-int:encapsulate 'tuatara.io:write-text-file 'met
                      (lambda (original rope path &rest options)
                        (funcall meet (file-namestring path))
                        (apply original rope path options)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'tuatara.io:write-text-file 'met)))

(defmacro with-renames ((function) &body body)
  "Run BODY with FUNCTION, a function form, called round each renaming of a new text over its file by a save: with a
function doing it, and the file's name."
  (alexandria:with-gensyms (round)
    `(flet ((,round (f dirfd temp own target)
              (funcall ,function (lambda () (funcall f dirfd temp own target)) (namestring target))))
       (sb-int:encapsulate 'tuatara.io::rename-new-copy 'round #',round)
       (unwind-protect (progn ,@body)
         (sb-int:unencapsulate 'tuatara.io::rename-new-copy 'round)))))

(define-test (visiting-and-saving files-written-together)
  ;; files written all or none: each whole beside its own before the first takes its file's place
  (with-test-directory (dir)
    (flet ((path (name) (namestring (merge-pathnames name dir)))
           (left () (remove-if-not (lambda (file) (search ".tuatara-" (file-namestring file)))
                                   (directory (merge-pathnames "*.*" dir) :resolve-symlinks nil))))
      (let ((a (path "a.txt")) (b (path "b.txt")))
        (labels ((texts () (mapcar #'alexandria:read-file-into-string (list a b)))
                 (anew () (dolist (file (list a b)) (put-file file "old")))
                 (saved (&key text cancel)
                   (handler-case
                       (tuatara.io:write-text-files
                        (list (list a :any (lambda () (tuatara.text:string->rope "new")))
                              (list b :any (or text (lambda () (tuatara.text:string->rope "new")))))
                        :cancel cancel)
                     (error (e) (princ-to-string e)))))
          (anew)
          (sb-posix:chmod a #o640)
          (true (tuatara.io:set-path-xattr b "user.tuatara-test" "kept"))
          (let ((seen '()))
            (with-renames ((lambda (rename target)
                             (declare (ignore target))
                             (push (list (length (left)) (texts)) seen)
                             (funcall rename)))
              (is equal (list a b) (mapcar (lambda (file) (namestring (second file))) (saved))))
            ;; both new texts on disk before the first is renamed
            (is equal '((2 ("old" "old")) (1 ("new" "old"))) (reverse seen)))
          (is equal '("new" "new") (texts))
          (is equal '() (left))
          (is = #o640 (logand #o777 (sb-posix:stat-mode (sb-posix:stat a))))
          (true (tuatara.io:path-xattr-p b "user.tuatara-test"))
          (anew)
          ;; a text that cannot be made (not encrypted, say), one asked to stop, one changed meanwhile: none is written
          (true (search "no key" (saved :text (lambda () (error "no key")))))
          (let ((cancel (list nil)))
            (is eq :stopped (saved :cancel cancel
                                   :text (lambda () (setf (car cancel) t) (tuatara.text:string->rope "new")))))
          (true (search "b.txt changed on disk" (saved :text (lambda ()
                                                               (put-file b "theirs, longer")
                                                               (tuatara.text:string->rope "new")))))
          (is equal '("old" "theirs, longer") (texts))
          (is equal '() (left))
          ;; one that cannot take its place once the other has: its new text stays, named
          (anew)
          (let ((result (with-renames ((lambda (rename target) (unless (string= target b) (funcall rename))))
                          (saved))))
            (is equal '("new" "old") (texts))
            (is equal (list nil b) (list (first (second result)) b))
            (is string= (tuatara.io:new-text-left b) (third (second result)))
            (true (search ".b.txt.tuatara-new" (second (second result))) "~a" result)
            (is string= "new" (alexandria:read-file-into-string (third (second result)))))
          ;; the thread ended between the two, by no error: the second's new text stays
          (delete-file (tuatara.io:new-text-left b))
          (anew)
          (is eq :ended (catch 'ended
                          (with-renames ((lambda (rename target)
                                           (if (string= target b) (throw 'ended :ended) (funcall rename))))
                            (saved))))
          (is equal '("new" "old") (texts))
          (is string= "new" (alexandria:read-file-into-string (tuatara.io:new-text-left b)))
          (delete-file (tuatara.io:new-text-left b))
          ;; asked to stop there: said as one that could not take its place
          (anew)
          (let ((result (with-renames ((lambda (rename target)
                                         (if (string= target b)
                                             (error 'tuatara.runtime:job-stopped)
                                             (funcall rename))))
                          (saved))))
            (is equal '("new" "old") (texts))
            (is string= (tuatara.io:new-text-left b) (third (second result))))
          ;; what was left there is not written over by the next
          (put-file (tuatara.io:new-text-left b) "left")
          (saved)
          (is equal '("new" "new") (texts))
          (is string= "left" (alexandria:read-file-into-string (tuatara.io:new-text-left b)))
          (delete-file (tuatara.io:new-text-left b))
          ;; a file with a second name, and one file under two
          (anew)
          (sb-posix:link b (path "c.txt"))
          (true (search "second name" (saved)))
          (sb-posix:unlink (path "c.txt"))
          (sb-posix:unlink b)
          (sb-posix:symlink a b)
          (true (search "of one file" (saved)))
          (is string= "old" (alexandria:read-file-into-string a))
          (is equal '() (left)))))))

(define-test (visiting-and-saving files-written-together-one-refused)
  ;; of three files saved together the first cannot take its place: none is written; a later one cannot: the others are,
  ;; it keeps its old text, and where its new one is is said
  (loop for refused in '("a" "b" "c")
        for texts in '(("old" "old" "old") ("new" "old" "new") ("new" "new" "old"))
        do (with-test-directory (dir)
             (flet ((path (name) (namestring (merge-pathnames name dir))))
               (dolist (name '("a" "b" "c")) (put-file (path name) "old"))
               (let ((results (with-renames ((lambda (rename target)
                                               (unless (string= target (path refused)) (funcall rename))))
                                (handler-case
                                    (tuatara.io:write-text-files
                                     (loop for name in '("a" "b" "c")
                                           collect (list (path name) :any
                                                         (lambda () (tuatara.text:string->rope "new")))))
                                  (tuatara.io:file-system-error (e) (princ-to-string e)))))
                     (left (tuatara.io:new-text-left (path refused))))
                 (is equal texts (mapcar (lambda (name) (file-text (path name))) '("a" "b" "c")) "~a refused" refused)
                 (cond ((string= refused "a")
                        (true (stringp results))
                        (is equal '("a" "b" "c") (directory-names dir)))
                       (t (is equal (list refused)
                              (loop for (stamp) in results
                                    for name in '("a" "b" "c") unless stamp collect name))
                          (true (search left (second (find nil results :key #'first))))
                          (is string= "new" (file-text left))
                          (is = 4 (length (directory-names dir))))))))))

(define-test (visiting-and-saving files-written-together-looked-at-again)
  ;; one killed, or its file given another name, while a question about the other is waited for: none is written
  (with-test-directory (dir)
    (let ((a (namestring (put-file (merge-pathnames "a.txt" dir) "old")))
          (b (namestring (put-file (merge-pathnames "b.txt" dir) "old"))))
      (dolist (meanwhile (list #'tuatara.buffer:kill-buffer
                               (lambda (buffer) (setf (tuatara.buffer:buffer-file buffer)
                                                      (namestring (merge-pathnames "c.txt" dir))))))
        (with-visited (one a)
          (with-visited (two b)
            (dolist (buffer (list one two)) (tuatara.buffer:buffer-insert buffer 0 "new "))
            (sb-int:encapsulate 'tuatara.io:host-save-transform 'asked
                                (lambda (f host buffer path)
                                  (when (eq buffer two) (funcall meanwhile one))
                                  (funcall f host buffer path)))
            (true (search "a.txt was killed, or its file given another name"
                          (unwind-protect (handler-case (progn (tuatara.io:start-saves (list one two)) "saved")
                                            (error (e) (princ-to-string e)))
                            (sb-int:unencapsulate 'tuatara.io:host-save-transform 'asked))))
            (is string= "old" (file-text a))
            (is string= "old" (file-text b))))))))

(define-modal-test (visiting-and-saving new-text-left-beside-told)
  ;; a file with a new text of it beside it that a crash kept from its place: said when the file is visited, once
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "notes.txt" dir) "old"))) (said '()))
      (flet ((visited ()
               (setf said '())
               (gathering-messages (said)
                 (tuatara.buffer:kill-buffer (tuatara.io:visit-file file)))
               (count-if (lambda (line) (search ".notes.txt.tuatara-new beside this file holds a new text" line))
                         said)))
        (is = 0 (visited))
        (put-file (tuatara.io::new-text-path file) "new")
        (run-keys (list (lambda () (is = 1 (visited)) (is = 0 (visited)))) :width 80 :height 12)))))

(define-test (visiting-and-saving saving-keeps-what-the-file-was)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "data.txt" dir) "one")))
      ;; a new copy is renamed into place, with the old permissions
      (sb-posix:chmod (namestring path) #o640)
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 3 " two")
        (let ((before (tuatara.io:path-stamp path)))
          (save-buffer-file b)
          (let ((after (tuatara.io:path-stamp path)))
            (is = #o640 (logand (tuatara.io:stamp-mode after) #o7777))
            (isnt = (tuatara.io:stamp-ino before) (tuatara.io:stamp-ino after))
            (is string= "one two" (file-text path))
            (false (tuatara.buffer:buffer-modified-p b))
            (is eq nil (tuatara.io:check-file b)))))
      ;; an executable stays executable
      (sb-posix:chmod (namestring path) #o755)
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "#")
        (save-buffer-file b)
        (is = #o755 (logand (tuatara.io:stamp-mode (tuatara.io:path-stamp path)) #o7777)))
      (sb-posix:chmod (namestring path) #o644)
      ;; a symbolic link stays a link, and the file it names gets the text
      (let ((link (merge-pathnames "link.txt" dir)))
        (sb-posix:symlink "data.txt" (namestring link))
        (with-visited (b link)
          (tuatara.buffer:buffer-insert b 0 "via link: ")
          (save-buffer-file b))
        (is eq :symlink (tuatara.io:stamp-kind (tuatara.io:path-stamp link :follow nil)))
        (is string= "via link: #one two" (file-text path)))
      ;; a file with two names is written in place, so both names see the new text
      (let ((other (merge-pathnames "other-name.txt" dir))
            (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
        (sb-posix:link (namestring path) (namestring other))
        (with-visited (b path)
          (tuatara.buffer:buffer-insert b 0 "both ")
          (save-buffer-file b))
        (is = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
        (is string= "both via link: #one two" (file-text other)))
      ;; a new file gets the permissions the umask allows
      (let ((new (merge-pathnames "new.txt" dir))
            (umask (let ((u (sb-posix:umask 0))) (sb-posix:umask u) u)))
        (with-visited (b new)
          (tuatara.buffer:buffer-insert b 0 "fresh")
          (save-buffer-file b))
        (is = (logand #o666 (lognot umask)) (logand (tuatara.io:stamp-mode (tuatara.io:path-stamp new)) #o777))
        (is string= "fresh" (file-text new)))
      ;; a save told to stop leaves the file as it was
      (is eq :stopped (tuatara.io:write-text-file (tuatara.text:string->rope "never") path :cancel (list t)))
      (is string= "both via link: #one two" (file-text path))
      ;; files this user owns can be given their owner; others' cannot, and are written in place
      (true (tuatara.io:can-give-owner-p (tuatara.io:path-stamp path)))
      (when (/= 0 (sb-posix:geteuid))
        (false (tuatara.io:can-give-owner-p (tuatara.io:path-stamp "/etc/passwd"))))
      ;; nothing left behind: no scratch files, no backups
      (is equal '("data.txt" "link.txt" "new.txt" "other-name.txt") (directory-names dir)))))

(define-test (visiting-and-saving guard-against-overwriting)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "shared.txt" dir) "original")))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "mine: ")
        ;; another program replaced it: a save must be told to overwrite
        (replace-by-rename path "theirs")
        (is eq :changed (tuatara.io:check-file b))
        (is string= "Changed on disk" (tuatara.defaults::files-mode-line nil b))
        (fail (save-buffer-file b) tuatara.io:file-changed-on-disk)
        (fail (tuatara.io:start-save b) tuatara.io:file-changed-on-disk)
        (is string= "theirs" (file-text path))
        (save-buffer-file b :force t)
        (is string= "mine: original" (file-text path))
        (is eq nil (tuatara.io:check-file b))
        ;; deleted on disk: saving writes it again without asking
        (delete-file path)
        (is eq :deleted (tuatara.io:check-file b))
        (tuatara.buffer:buffer-insert b 0 "again ")
        (save-buffer-file b)
        (is string= "again mine: original" (file-text path))
        (is eq nil (tuatara.io:check-file b))))))

(define-test (visiting-and-saving changed-while-saving-refused)
  ;; a program changing the file while a save is under way has its change kept: the file is looked at again
  ;; just before the new text takes its place, by rename and in place alike
  (with-test-directory (dir)
    (dolist (in-place '(nil t))
      (let* ((path (put-file (merge-pathnames (if in-place "linked.txt" "renamed.txt") dir) "original"))
             (other (and in-place (namestring (merge-pathnames "other-name.txt" dir))))
             (stamp (tuatara.io:path-stamp path))
             (changed nil))
        (when other (sb-posix:link (namestring path) other))
        (flet ((change-it (&rest progress)
                 (declare (ignore progress))
                 (unless changed
                   (setf changed t)
                   (put-file path "changed meanwhile, by someone else"))))
          ;; in place: changed once the backup is made, before the file is opened to be written
          (sb-int:encapsulate 'tuatara.io::backup-copy 'changed-meanwhile
                              (lambda (function &rest arguments)
                                (multiple-value-prog1 (apply function arguments) (change-it))))
          (unwind-protect
               (fail (tuatara.io:write-text-file (tuatara.text:string->rope "mine") (namestring path)
                                                 :expected stamp :progress (and (not in-place) #'change-it))
                   tuatara.io:file-changed-on-disk "~:[by rename~;in place~]" in-place)
            (sb-int:unencapsulate 'tuatara.io::backup-copy 'changed-meanwhile)))
        (is string= "changed meanwhile, by someone else" (file-text path))))
    (is equal '("linked.txt" "other-name.txt" "renamed.txt") (directory-names dir))))

(define-test (visiting-and-saving free-file-cut-short-leaves-nothing)
  ;; a file written under a free name that fails or is stopped part way is taken away, the names before it kept
  (with-test-directory (dir)
    (let ((directory (tuatara.io:native dir)))
      (put-file (merge-pathnames "report.txt" dir) "already here")
      (flet ((fails (function)
               (handler-case (progn (funcall function) nil)
                 (serious-condition () t))))
        (true (fails (lambda ()
                       (tuatara.defaults::copy-out (tuatara.io:path-join directory "report.txt")
                                                   (lambda (put) (funcall put "first piece") (error "a bad piece"))
                                                   :pieces t))))
        (true (fails (lambda () (tuatara.defaults::copy-out (tuatara.io:path-join directory "empty.txt")
                                                            (lambda () (error "nothing made"))))))
        (true (fails (lambda ()
                       (tuatara.io:call-with-free-file directory "own.txt"
                                                       (lambda (fd path)
                                                         (tuatara.io:write-octets
                                                          fd (tuatara.text:string-octets "part") :path path)
                                                         (error 'tuatara.runtime:job-stopped))))))
        (is equal '("report.txt") (directory-names dir))
        (is string= "already here" (file-text (merge-pathnames "report.txt" dir)))
        ;; one that ends well stays
        (true (search "Written to" (tuatara.defaults::copy-out (tuatara.io:path-join directory "report.txt")
                                                               (lambda (put) (funcall put "whole"))
                                                               :pieces t)))
        (is string= "whole" (file-text (merge-pathnames "report (2).txt" dir)))))))

(define-test (visiting-and-saving made-names-within-255-octets)
  ;; a name numbered, or an attachment's own name, never takes more than a name may on disk: what
  ;; comes before the number, or before the ending, is shortened, never within a character
  (let* ((long (format nil "~a.pdf" (make-string 200 :initial-element (code-char #xe9))))
         (numbered (tuatara.io:numbered-name long 12))
         (attachment (tuatara.defaults::attachment-file-name long)))
    (true (<= (tuatara.text:string-octet-length numbered) 255))
    (true (uiop:string-suffix-p numbered " (12).pdf"))
    (true (<= (tuatara.text:string-octet-length (tuatara.io:numbered-name long 3 :dash)) 255))
    ;; an ending as long as a name may be is shortened too, the number kept
    (dolist (char (list #\b (code-char #xe9) (code-char #x1f600)))
      (let* ((ending (make-string (floor 253 (tuatara.text:char-octet-length char)) :initial-element char))
             (made (tuatara.io:numbered-name (format nil "a.~a" ending) 1000)))
        (true (<= (tuatara.text:string-octet-length made) 255) "~d octets" (tuatara.text:string-octet-length made))
        (true (uiop:string-prefix-p (format nil "a (1000).~a" char) made))))
    ;; nor with a full stop late in what comes before a long ending
    (true (<= (length (tuatara.io:numbered-name
                       (format nil "v.abcdefghijklm.~a" (make-string 238 :initial-element #\b)) 2))
              255))
    (true (<= (tuatara.text:string-octet-length attachment) 255))
    (true (uiop:string-suffix-p attachment ".pdf"))
    (is string= "short.pdf" (tuatara.defaults::attachment-file-name "a/b\\short.pdf"))
    ;; control characters past 127 left out too (CSI, NEL)
    (is string= "ab.txt" (tuatara.defaults::attachment-file-name
                          (format nil "a~cb~c.txt" (code-char #x9b) (code-char #x85))))))

(define-test (visiting-and-saving new-file-whole-before-it-has-its-name)
  ;; with WHOLE, nothing stands under the name until all is written, never over a file there, and nothing is left of
  ;; one that fails
  (with-test-directory (dir)
    (let ((directory (tuatara.io:native dir)))
      (flet ((names () (sort (mapcar #'first (tuatara.io:directory-entries directory)) #'string<))
             (make (function) (tuatara.io:call-with-free-file directory "list.txt" function :mode #o400 :whole t)))
        (loop for expected in '("list.txt" "list (2).txt")
              do (multiple-value-bind (result path)
                     (make (lambda (fd path)
                             (false (member expected (names) :test #'string=))
                             (true (search ".part" path))
                             (tuatara.io:write-octets fd (tuatara.text:string-octets "all") :path path)
                             :result))
                   (is eq :result result)
                   (is string= (concatenate 'string directory expected) path)
                   (is string= "all" (file-text path))
                   (is = #o400 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp path))))))
        (fail (make (lambda (fd path) (declare (ignore fd path)) (error "stopped"))))
        (is equal '("list (2).txt" "list.txt") (names))
        ;; on the disk before it has its name, all of it: else a power cut could leave the name on a part
        (let ((synced '()))
          (sb-int:encapsulate 'tuatara.io::flush-fd 'noted
                              (lambda (function fd path)
                                (push (list (names) (tuatara.io:stamp-size (tuatara.io:fd-stamp fd path))) synced)
                                (funcall function fd path)))
          (unwind-protect
               (make (lambda (fd path) (tuatara.io:write-octets fd (tuatara.text:string-octets "all") :path path)))
            (sb-int:unencapsulate 'tuatara.io::flush-fd 'noted))
          (destructuring-bind ((present size)) synced
            (false (member "list (3).txt" present :test #'string=))
            (is = 3 size)))))))

(define-test (visiting-and-saving directory-listed-is-the-one-met)
  ;; with a stamp, another directory in its place, or a link to one, is not listed but told
  (with-test-directory (dir)
    (let* ((directory (tuatara.io:native dir)) (one (concatenate 'string directory "one/")))
      (dolist (name '("one" "two")) (sb-posix:mkdir (concatenate 'string directory name) #o700))
      (put-file (concatenate 'string one "a") "a")
      (let ((stamp (tuatara.io:path-stamp one :follow nil)))
        (is equal '("a") (mapcar #'first (tuatara.io:directory-entries one :same-as stamp)))
        (sb-posix:rename (concatenate 'string directory "one") (concatenate 'string directory "aside"))
        (loop for put in (list (lambda () (sb-posix:rename (concatenate 'string directory "two")
                                                           (concatenate 'string directory "one")))
                               (lambda ()
                                 (sb-posix:rmdir (concatenate 'string directory "one"))
                                 (sb-posix:symlink (concatenate 'string directory "copy")
                                                   (concatenate 'string directory "one"))))
              do (ignore-errors (sb-posix:mkdir (concatenate 'string directory "copy") #o700))
                 (funcall put)
                 (multiple-value-bind (entries why) (tuatara.io:directory-entries one :same-as stamp)
                   (false entries)
                   (true (search "another directory now" why))))))))

(define-test (visiting-and-saving copied-to-a-free-name)
  ;; a copy never goes over a file: the name asked for, else (2) and so on before its ending
  (is string= "report.eml" (tuatara.io:numbered-name "report.eml" 1))
  (is string= "report (2).eml" (tuatara.io:numbered-name "report.eml" 2))
  (is string= "notes (3)" (tuatara.io:numbered-name "notes" 3))
  ;; or -2 and so on, for a name with no space, as a file dropped from another machine is given
  (is string= "report.eml" (tuatara.io:numbered-name "report.eml" 1 :dash))
  (is string= "report-2.eml" (tuatara.io:numbered-name "report.eml" 2 :dash))
  (is string= "notes-3" (tuatara.io:numbered-name "notes" 3 :dash))
  (is string= "kea.tar-2.gz" (tuatara.io:numbered-name "kea.tar.gz" 2 :dash))
  (with-test-directory (dir)
    (let ((directory (tuatara.io:native dir))
          (from (namestring (put-file (merge-pathnames "source.bin" dir) "contents"))))
      (put-file (merge-pathnames "report.eml" dir) "already here")
      (let ((copy (tuatara.io:copy-to-free-name from directory "report.eml")))
        (is string= (tuatara.io:path-join directory "report (2).eml") copy)
        (is string= "contents" (file-text copy))
        (is string= "already here" (file-text (merge-pathnames "report.eml" dir))))
      (is string= (tuatara.io:path-join directory "report (3).eml")
          (tuatara.io:copy-to-free-name from directory "report.eml"))
      ;; a link is a name taken too, never written through
      (sb-posix:symlink "/nonexistent/tuatara-test-target" (namestring (merge-pathnames "link.txt" dir)))
      (is string= (tuatara.io:path-join directory "link (2).txt")
          (tuatara.io:copy-to-free-name from directory "link.txt"))
      ;; a new file written through its descriptor, under a name free, as a copy is named
      (is string= (tuatara.io:path-join directory "report (4).eml")
          (tuatara.io:call-with-free-file directory "report.eml"
                                          (lambda (fd path)
                                            (tuatara.io:write-octets fd (tuatara.text:string-octets "written") :path path)
                                            path)))
      (is string= "written" (file-text (merge-pathnames "report (4).eml" dir)))
      ;; a piece taken back: the file cut where it began, the next piece written there
      (tuatara.io:call-with-free-file directory "pieces.bin"
                                      (lambda (fd path)
                                        (tuatara.io:write-octets fd (tuatara.text:string-octets "kept") :path path)
                                        (tuatara.io:write-octets fd (tuatara.text:string-octets "too large") :path path)
                                        (is = 4 (tuatara:truncate-fd fd 4 :path path))
                                        (tuatara.io:write-octets fd (tuatara.text:string-octets "+next") :path path)))
      (is string= "kept+next" (file-text (merge-pathnames "pieces.bin" dir)))
      (true (search "pieces.bin" (handler-case (progn (tuatara:truncate-fd -1 0 :path "pieces.bin") "")
                                   (tuatara.io:file-system-error (condition) (princ-to-string condition))))
            "a descriptor not open: said, naming the file")
      ;; read whole while not stopped; stopped, read no further
      (let ((fd (sb-posix:open (namestring (merge-pathnames "pieces.bin" dir)) sb-posix:o-rdonly)))
        (unwind-protect
             (progn
               (is equalp (tuatara.text:string-octets "kept+next") (tuatara:read-fd-octets fd :cancel (list nil)))
               (sb-posix:lseek fd 0 sb-posix:seek-set)
               (fail (tuatara:read-fd-octets fd :cancel (list t)) 'tuatara.runtime:job-stopped)
               ;; given an offset, read from there whatever the descriptor's own place is
               (sb-posix:lseek fd 4 sb-posix:seek-set)
               (is equalp (tuatara.text:string-octets "kept+next") (tuatara:read-fd-octets fd :offset 0))
               (is equalp (tuatara.text:string-octets "next") (tuatara:read-fd-octets fd :offset 5))
               ;; a size said of a file, which may lie, makes no vector larger than MOST allows (what other
               ;; threads make meanwhile counted too, far less than the gigabyte asked)
               (sb-posix:lseek fd 0 sb-posix:seek-set)
               (let ((before (bytes-consed)))
                 (is equalp (tuatara.text:string-octets "kept+next")
                     (tuatara:read-fd-octets fd :size-hint (* 1024 1024 1024) :most 100))
                 (true (< (- (bytes-consed) before) (* 64 1024 1024)))))
          (sb-posix:close fd)))
      ;; lines added at the end, the file made when it is not there
      (let ((journal (tuatara.io:path-join directory "journal")))
        (tuatara.io:append-to-file journal (format nil "one~%"))
        (tuatara.io:append-to-file journal (format nil "two~%"))
        (is string= (format nil "one~%two~%") (file-text journal)))
      ;; a name taken only where USABLE says it may be, its number given back
      (multiple-value-bind (fd path n)
          (tuatara.io:create-free-file directory (lambda (n) (format nil "slot-~d" n)) :usable (lambda (n) (> n 2)))
        (sb-posix:close fd)
        (is = 3 n)
        (is string= (tuatara.io:path-join directory "slot-3") path))
      ;; a directory that is not there: said, not tried again and again
      (fail (tuatara.io:create-free-file (tuatara.io:path-join directory "gone/") (lambda (n) (format nil "x-~d" n)))
          tuatara.io:file-system-error))))

(define-test (visiting-and-saving copy-to-free-name-unfinished-taken-away)
  ;; a copy to a free name stopped, or failing part way, takes its own unfinished copy away again, never what was
  ;; at the name before, nor a file put at its name meanwhile; an empty file is copied as one
  (with-test-directory (dir)
    (let* ((directory (tuatara.io:native dir))
           (from (namestring (put-file (merge-pathnames "source.bin" dir) "contents")))
           (empty (namestring (put-file (merge-pathnames "empty.bin" dir) "")))
           (copy (tuatara.io:path-join directory "report (2).eml")))
      (put-file (merge-pathnames "report.eml" dir) "already here")
      (flet ((names () (sort (mapcar (lambda (p) (tuatara.io:native-file-name (namestring p)))
                                     (directory (merge-pathnames "*.*" dir)))
                             #'string<)))
        ;; no clone, as a file system that shares no blocks has it: copied in pieces, the stop looked at
        (sb-int:encapsulate 'tuatara.io::clone-fd 'no-clone (lambda (function &rest arguments)
                                                              (declare (ignore function arguments))
                                                              nil))
        (unwind-protect
             (progn
               (false (tuatara.io:copy-to-free-name from directory "report.eml" :cancel (list t)))
               (is equal '("empty.bin" "report.eml" "source.bin") (names))
               ;; failing part way
               (sb-int:encapsulate 'tuatara.io::copy-xattrs 'fail (lambda (function &rest arguments)
                                                                    (declare (ignore function arguments))
                                                                    (error "no attributes")))
               (fail (tuatara.io:copy-to-free-name from directory "report.eml"))
               (is equal '("empty.bin" "report.eml" "source.bin") (names))
               ;; another file put at the copy's name meanwhile stays
               (sb-int:encapsulate 'tuatara.io::copy-xattrs 'fail
                                   (lambda (function &rest arguments)
                                     (declare (ignore function arguments))
                                     (rename-file copy (merge-pathnames "moved.eml" dir))
                                     (put-file copy "someone else's")
                                     (error "no attributes")))
               (fail (tuatara.io:copy-to-free-name from directory "report.eml"))
               (is string= "someone else's" (file-text copy))
               (is string= "already here" (file-text (merge-pathnames "report.eml" dir)))
               ;; nor one renamed onto its name between the copy being looked at and taken away
               (delete-file copy)
               (sb-int:encapsulate 'tuatara.io::copy-xattrs 'fail (lambda (function &rest arguments)
                                                                    (declare (ignore function arguments))
                                                                    (error "no attributes")))
               (let ((swapped nil))
                 (sb-int:encapsulate 'tuatara.io:path-stamp 'swap
                                     (lambda (function path &rest more)
                                       (prog1 (apply function path more)
                                         (when (and (not swapped) (equal (tuatara.io:native path) copy) (probe-file copy))
                                           (setf swapped t)
                                           (rename-file copy (merge-pathnames "partial.eml" dir))
                                           (put-file (merge-pathnames "theirs.eml" dir) "renamed onto it")
                                           (rename-file (merge-pathnames "theirs.eml" dir) copy)))))
                 (unwind-protect (fail (tuatara.io:copy-to-free-name from directory "report.eml"))
                   (sb-int:unencapsulate 'tuatara.io:path-stamp 'swap))
                 (when swapped
                   (is string= "renamed onto it" (file-text copy)))))
          (sb-int:unencapsulate 'tuatara.io::copy-xattrs 'fail)
          (sb-int:unencapsulate 'tuatara.io::clone-fd 'no-clone))
        ;; an empty file
        (let ((made (tuatara.io:copy-to-free-name empty directory "nothing.txt")))
          (is string= (tuatara.io:path-join directory "nothing.txt") made)
          (is string= "" (file-text made)))))))

(define-test (visiting-and-saving revert)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "notes.txt" dir) "first")))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 5 " edit")
        (replace-by-rename path "second version")
        (tuatara.io:revert-buffer-file b)
        (is string= "second version" (tuatara.buffer:buffer-string b))
        (false (tuatara.buffer:buffer-modified-p b))
        (is eq nil (tuatara.io:check-file b))
        ;; one undo takes the revert back
        (tuatara.buffer:buffer-undo b)
        (is string= "first edit" (tuatara.buffer:buffer-string b))))))

(define-test (visiting-and-saving background-save)
  (with-test-directory (dir)
    (let* ((text (random-text 50000))
           (path (put-file (merge-pathnames "big.txt" dir) text)))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "A")
        (let ((job (tuatara.io:start-save b)))
          ;; the buffer stays usable; an edit made meanwhile is not in this save
          (tuatara.buffer:buffer-insert b 0 "B")
          (fail (tuatara.io:start-save b))              ; one save of a buffer at a time
          (sb-thread:join-thread (tuatara.io:save-job-thread job) :default nil)
          (is equal (list job) (tuatara.io:finish-saves))
          (is eq :done (tuatara.io:save-job-status job))
          (is string= (concatenate 'string "A" text) (file-text path))
          (true (tuatara.buffer:buffer-modified-p b))
          (is string= (concatenate 'string "BA" text) (tuatara.buffer:buffer-string b))))
      (is equal '("big.txt") (directory-names dir)))))

(define-test (visiting-and-saving background-save-without-a-thread-lets-the-transform-go)
  ;; a save that gets no thread to write on calls its transform once with NIL, for it to wipe what it holds
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "kept.txt" dir) "text"))
          (calls '()))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "x")
        (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-save-transform
                                                           (lambda (buffer path)
                                                             (declare (ignore buffer path))
                                                             (lambda (rope) (push rope calls) rope)))))
          (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'none
                              (lambda (original &rest arguments)
                                (declare (ignore original arguments))
                                (error "Could not create new OS thread.")))
          (let ((job (unwind-protect (tuatara.io:start-save b)
                       (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'none))))
            (is eq :failed (tuatara.io:save-job-status job))
            (tuatara.io:finish-saves)))
        (is equal '(nil) calls)
        (is string= "text" (file-text path))))))

(define-modal-test (visiting-and-saving save-answers-the-next-key-at-once)
  ;; a save that takes long is waited for only until a key comes: the key after C-x C-s is answered at once
  (with-test-directory (dir)
    (let ((path (namestring (put-file (merge-pathnames "slow.txt" dir) "text")))
          (started nil)
          (answered nil)
          (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 8)))
      (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
      (queue-test-keys f (list "i x C-x C-s" (lambda () (setf answered (monotonic-seconds))) "y"))
      ;; the save's writing takes a second
      (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-save-transform
                                                         (lambda (buffer path)
                                                           (declare (ignore buffer path))
                                                           (lambda (rope)
                                                             (setf started (monotonic-seconds))
                                                             (sleep 1)
                                                             rope)))))
        (without-grammar-questions
          (tuatara.command:run-editor f :files (list path) :setup #'tuatara.defaults:install-defaults)))
      (true (and started answered))
      (when (and started answered)
        (let ((waited (- answered started)))
          (true (< waited 0.2) "the key after the save was answered ~,2f s after it began" waited)))
      (is string= "xtext" (file-text path)))))

(define-test (visiting-and-saving save-waited-for-while-keys-play)
  ;; keys played from a recording never cut the wait for a save short, however soon they come, so
  ;; that what they do is the same however fast the save; a key typed does, once quick work had its time
  (with-test-directory (dir)
    (let ((path (namestring (put-file (merge-pathnames "slow.txt" dir) "text")))
          (results '())
          (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 8)))
      (setf (tuatara.frontend.fake:fake-pending f) t)
      (flet ((save-and-wait (playing)
               (let ((b (tuatara.command:current-buffer)))
                 (tuatara.buffer:buffer-insert b 0 "x")
                 (let ((job (tuatara.io:start-save b))
                       (began (monotonic-seconds)))
                   (setf (tuatara.command::editor-keys-playing tuatara.command:*editor*) playing)
                   (unwind-protect (tuatara.defaults::take-in-soon job 5)
                     (setf (tuatara.command::editor-keys-playing tuatara.command:*editor*) nil))
                   (push (list playing (tuatara.runtime:job-running-p job)
                               (- (monotonic-seconds) began))
                         results)
                   (sb-thread:join-thread (tuatara.io:save-job-thread job) :default nil)
                   (tuatara.io:finish-saves)))))
        (queue-test-keys f (list (lambda () (save-and-wait t)) (lambda () (save-and-wait nil))))
        (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-save-transform
                                                           (lambda (buffer path)
                                                             (declare (ignore buffer path))
                                                             (lambda (rope) (sleep 0.5) rope)))))
          (call-without-grammar-questions
           (lambda () (tuatara.command:run-editor f :files (list path) :setup #'tuatara.defaults:install-defaults)))))
      (destructuring-bind ((typed typed-running typed-waited) (played played-running played-waited)) results
        (false typed)
        (true typed-running "a typed key is answered before the save ends")
        (true (< typed-waited 0.3) "~,2f s" typed-waited)
        (true played)
        (false played-running "played keys wait for the save")
        (true (>= played-waited 0.4) "~,2f s" played-waited)))))

(define-test (visiting-and-saving save-buffer-says-every-save-runs-apart)
  ;; every save runs on a thread of its own, however small the buffer: its help says so
  (let ((words (documentation 'tuatara.defaults::save-buffer 'function)))
    (true (search "written on a thread of its own" words))
    (false (search "a large buffer is saved in the background" words))))

(define-modal-test (visiting-and-saving saved-files-counted-once-saved)
  ;; saving several files says how many once they are on disk, saved in the background or not
  (with-test-directory (dir)
    (with-messages-said (said)
      (let ((one (namestring (put-file (merge-pathnames "one.txt" dir) "one")))
            (two (namestring (put-file (merge-pathnames "two.txt" dir) "two")))
            (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 8)))
        (setf (tuatara.frontend.fake:fake-pending f) t)
        (queue-test-keys f (list (format nil "C-x C-f C-a C-k ~a RET i x C-g" (rimu-typed one))
                                 (format nil "C-x C-f C-a C-k ~a RET i x C-g" (rimu-typed two))
                                 "C-x s y"))
        (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-save-transform
                                                           (lambda (buffer path)
                                                             (declare (ignore buffer path))
                                                             (lambda (rope) (sleep 0.3) rope)))))
          (call-without-grammar-questions
           (lambda () (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults))))
        (is string= "xone" (file-text one))
        (is string= "xtwo" (file-text two))
        (true (search "Saved 2 files" (said)))
        (false (search "Saved 0 files" (said)))))))

(define-test (visiting-and-saving watcher)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "watched.txt" dir) "original")))
      (with-visited (b path)
        (unwind-protect
             (progn
               (tuatara.io:watch-files (list b))
               (sleep 0.1)
               (replace-by-rename path "changed")
               (let ((changed (loop repeat 500
                                    for found = (tuatara.io:take-file-looks)
                                    when found return found
                                    do (sleep 0.01))))
                 (is equal (list b) changed))
               (is eq :changed (tuatara.io:file-disk-state b))
               ;; saved over: what the watcher saw of the file before is not taken
               (save-buffer-file b :force t)
               (tuatara.io:watch-files (list b))
               (loop repeat 50 do (tuatara.io:take-file-looks) (sleep 0.01))
               (is eq nil (tuatara.io:file-disk-state b)))
          (tuatara.io:watch-files '()))))))

(defmacro with-failing-looks ((looks &optional only) &body body)
  "Run BODY with LOOKS bound to the count of the watcher's looks at files, each
of which fails, and the poll interval ten minutes long, so that a failed look
is not tried again while BODY runs. ONLY, when given, is evaluated to a buffer:
then only looks for that buffer fail and are counted, others go through.
Afterwards the watcher is ended and stops watching any file, so that the next
one starts afresh."
  (let ((interval (gensym "INTERVAL")) (failing (gensym "FAILING")))
    `(let ((,looks 0)
           (,interval tuatara.io:*poll-interval*)
           (,failing ,only))
       (setf tuatara.io:*poll-interval* 600)
       (sb-int:encapsulate 'tuatara.io::look-at 'failing (lambda (function buffer &rest arguments)
                                                          (if (or (null ,failing) (eq buffer ,failing))
                                                              (progn (incf ,looks) (error "a look that fails"))
                                                              (apply function buffer arguments))))
       (unwind-protect (progn ,@body)
         (sb-int:unencapsulate 'tuatara.io::look-at 'failing)
         (setf tuatara.io:*poll-interval* ,interval)
         (tuatara.io:watch-files '())
         (let ((watcher tuatara.io::*watcher*))
           (when watcher
             (sb-thread:terminate-thread watcher)
             (sb-thread:join-thread watcher :default nil :timeout 5)))))))

(define-test (visiting-and-saving watcher-failing-look-waits)
  ;; a look at a file that fails every time is tried again after the poll interval, not over and over at once
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "watched.txt" dir) "original")))
      (with-visited (b path)
        (with-failing-looks (looks)
          (tuatara.io:watch-files (list b))
          (sleep 0.1)
          (replace-by-rename path "changed")
          (loop repeat 250 until (plusp looks) do (sleep 0.02))
          (sleep 0.5)
          (is = 1 looks))))))

(define-test (visiting-and-saving watcher-failing-look-not-woken)
  ;; while a failed look waits out the poll interval, neither wakes nor changes to the file bring another
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "watched.txt" dir) "original"))
          (turns 0))
      (with-visited (b path)
        (sb-int:encapsulate 'tuatara.io:drain-wake-pipe 'counting
                            (lambda (function pipe)
                              (when (eq pipe tuatara.io::*watcher-wake*) (incf turns))
                              (funcall function pipe)))
        (unwind-protect
             (with-failing-looks (looks)
               (tuatara.io:watch-files (list b))
               (loop repeat 250 until (plusp looks) do (sleep 0.02))
               (is = 1 looks)
               (dotimes (i 5)
                 (let ((before turns))
                   (tuatara.io:wake tuatara.io::*watcher-wake*)
                   (loop repeat 250 until (> turns before) do (sleep 0.02))))
               (sleep 0.1)
               (true (= 1 looks) "~d looks after wakes" looks)
               (dotimes (i 5)
                 (write-from-another-program path (format nil "change ~d" i))
                 (sleep 0.1))
               (true (= 1 looks) "~d looks after changes" looks))
          (sb-int:unencapsulate 'tuatara.io:drain-wake-pipe 'counting))))))

(define-test (visiting-and-saving watcher-failing-look-spares-the-others)
  ;; a look that fails costs that file alone: another file looked at in the same turn, before or after it, is
  ;; still reported changed
  (with-test-directory (dir)
    (flet ((try (name failing-first)
             (let ((failing (put-file (merge-pathnames (format nil "~a-failing.txt" name) dir) "original"))
                   (other (put-file (merge-pathnames (format nil "~a-other.txt" name) dir) "original")))
               (with-visited (bad failing)
                 (with-visited (good other)
                   (write-from-another-program other "changed")
                   (with-failing-looks (looks bad)
                     (tuatara.io:watch-files (if failing-first (list bad good) (list good bad)))
                     (let ((changed (loop repeat 150
                                          for found = (tuatara.io:take-file-looks)
                                          when found return found
                                          do (sleep 0.02))))
                       (true (equal (list good) changed) "~a: ~s changed" name changed))
                     (is = 1 looks)))))))
      (try "before" t)
      (try "after" nil))))

(tuatara.command:define-command test-replace-file-on-disk ()
  "Replace the current buffer's file on disk as another program would, for the tests."
  (replace-by-rename (tuatara.buffer:buffer-file (tuatara.command:current-buffer)) "theirs"))

(define-test (visiting-and-saving written-name-as-shown)
  ;; a file whose name holds a line break is named in "Wrote" as the mode line and lists name it
  (with-test-directory (dir)
    (let ((path (format nil "~anew~cline.txt" (tuatara.io:native dir) #\Newline)))
      (tuatara.io:write-private-file path "x")
      (multiple-value-bind (f editor) (run-keys "i X C-g C-x C-s" :file path :width 120)
        (let ((wrote (loop for row below (length (tuatara.frontend.fake:fake-screen f))
                           for line = (tuatara.frontend.fake:fake-screen-line f row)
                           when (search "Wrote" line) return line)))
          (true (and wrote (search "new^Jline.txt" wrote)) "~s" wrote))
        (tuatara.buffer:kill-buffer (session-buffer editor))))))

(define-modal-test (visiting-and-saving new-file-in-a-new-directory)
  ;; a new file whose directory is not there: editable, said so, and saving makes the directory after asking
  (with-test-directory (dir)
    (let ((path (format nil "~anodir/deeper/new.txt" (tuatara.io:native dir))))
      (multiple-value-bind (f editor)
          (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed path)) "i x C-g") :width 160)
        (true (tuatara.frontend.fake:fake-frame-showing f "saving asks to make it"))
        (false (tuatara.buffer:buffer-local (session-buffer editor) :read-only))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; no: nothing made
      (multiple-value-bind (f editor)
          (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed path)) "i x C-g C-x C-s n RET") :width 160)
        (true (tuatara.frontend.fake:fake-frame-showing f "Not saved"))
        (false (tuatara.io:path-stamp (format nil "~anodir/" (tuatara.io:native dir))))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; yes: the directories made, the file written
      (multiple-value-bind (f editor)
          (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed path)) "i x C-g C-x C-s y RET") :width 160)
        (declare (ignore f))
        (loop repeat 250 until (tuatara.io:path-stamp path) do (sleep 0.02))
        (is string= "x" (file-text path))
        (tuatara.buffer:kill-buffer (session-buffer editor))))))

(define-modal-test (visiting-and-saving save-command)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "doc.txt" dir) "original")))
      ;; C-x C-s writes the file and says so; a second one has nothing to do
      (multiple-value-bind (f editor) (run-keys "i X C-g C-x C-s C-x C-s" :file path :width 120)
        (is string= "Xoriginal" (file-text path))
        (true (tuatara.frontend.fake:fake-frame-showing f "Wrote"))
        (true (tuatara.frontend.fake:fake-frame-showing f "(No changes need to be saved)"))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; another program replaced the file: saving asks; n keeps theirs
      (multiple-value-bind (f editor)
          (run-keys "i Y C-g M-x t e s t - r e p l a c e - f i l e - o n - d i s k RET C-x C-s n RET"
                    :file path
                    :width 120)
        (true (tuatara.frontend.fake:fake-frame-showing f "with this buffer? (y or n, then RET)"))
        (true (tuatara.frontend.fake:fake-frame-showing f "doc.txt is not saved: its file changed on disk;"))
        (is string= "theirs" (file-text path))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; y overwrites it
      (multiple-value-bind (f editor)
          (run-keys "i Y C-g M-x t e s t - r e p l a c e - f i l e - o n - d i s k RET C-x C-s y RET"
                    :file path
                    :width 120)
        (declare (ignore f))
        (is string= "Ytheirs" (file-text path))
        (false (tuatara.buffer:buffer-modified-p (session-buffer editor)))
        (tuatara.buffer:kill-buffer (session-buffer editor)))
      ;; revert-buffer reads it again, asking first about changes not saved
      (multiple-value-bind (f editor)
          (run-keys "i Z C-g M-x t e s t - r e p l a c e - f i l e - o n - d i s k RET M-x r e v e r t - b u f f e r RET y RET"
                    :file path :width 120)
        (true (tuatara.frontend.fake:fake-frame-showing f "Discard the changes"))
        (is string= "theirs" (session-text editor))
        (tuatara.buffer:kill-buffer (session-buffer editor))))))

(define-modal-test (visiting-and-saving write-protected)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "ro.txt" dir) "original"))
          (locked (ensure-directories-exist (merge-pathnames "locked/" dir))))
      (sb-posix:chmod (namestring path) #o444)
      (sb-posix:chmod (namestring locked) #o555)
      (unwind-protect
           (progn
             ;; a file one may not write opens read-only, and so does a new file where
             ;; none can be made, its directories included; a new one where it can does not
             (flet ((read-only-p (file)
                      (let ((b (tuatara.io:visit-file file)))
                        (prog1 (and (tuatara.buffer:buffer-local b :read-only) t)
                          (tuatara.buffer:kill-buffer b)))))
               (true (read-only-p path))
               (true (read-only-p (merge-pathnames "new.txt" locked)))
               (true (read-only-p (merge-pathnames "missing/new.txt" locked)))
               (false (read-only-p (merge-pathnames "missing/deeper/new.txt" dir)))
               (false (read-only-p (merge-pathnames "new.txt" dir))))
             ;; [%] in the mode line; C-x C-q makes it editable; saving asks, and no keeps the file
             (multiple-value-bind (f editor) (run-keys "C-x C-q i X C-g C-x C-s n RET" :file path :width 120)
               (true (tuatara.frontend.fake:fake-frame-showing f "[%]"))
               (true (tuatara.frontend.fake:fake-frame-showing f "Save write-protected ro.txt?"))
               (true (tuatara.frontend.fake:fake-frame-showing f "Not saved: ro.txt is write-protected"))
               (is string= "original" (file-text path))
               (tuatara.buffer:kill-buffer (session-buffer editor)))
             ;; yes saves it, and it stays write-protected
             (multiple-value-bind (f editor) (run-keys "C-x C-q i X C-g C-x C-s y RET" :file path :width 120)
               (declare (ignore f))
               (is string= "Xoriginal" (file-text path))
               (is = #o444 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring path)))))
               (tuatara.buffer:kill-buffer (session-buffer editor))))
        (sb-posix:chmod (namestring locked) #o755)
        (sb-posix:chmod (namestring path) #o644)))))

(define-modal-test (visiting-and-saving save-after-background-replacement)
  ;; the text a background replacement leaves reads its own scratch files; saving writes it all
  (with-test-directory (dir)
    (let* ((text (format nil "~{row ~d abc~%~}" (loop for i below 400 collect i)))
           (path (put-file (merge-pathnames "rows.txt" dir) text)))
      (with-background ()
        (multiple-value-bind (f editor)
            (run-keys (format nil "% r r ~a RET" (key-string "abc/xyz")) :file path :width 120)
          (declare (ignore f))
          (let ((b (session-buffer editor)))
            (is string= (cl-ppcre:regex-replace-all "abc" text "xyz") (tuatara.buffer:buffer-string b))
            (save-buffer-file b)
            (is string= (cl-ppcre:regex-replace-all "abc" text "xyz") (file-text path))
            (tuatara.buffer:kill-buffer b))))
      (is equal '("rows.txt") (directory-names dir)))))

(define-test (visiting-and-saving names-taken-literally)
  ;; [, *, ?, \ and spaces are only characters in a file's name; ~ is the home directory
  (with-test-directory (dir)
    (let* ((name "report [final] *?\\.csv")
           ;; the file's path, and with ~ for the home directory when it is under it: ~ is
           ;; the home directory by the file system's own name for it (/var/home, not /home)
           (path (concatenate 'string (tuatara.io:native dir) name))
           (tilde (tuatara.defaults::abbreviated-path path)))
      (with-visited (b tilde)
        (is string= name (tuatara.buffer:buffer-name b))
        (is string= path (tuatara.io:native (tuatara.buffer:buffer-file b)))
        (tuatara.buffer:buffer-insert b 0 "a,b")
        (save-buffer-file b))
      (is string= "a,b" (file-text (sb-ext:parse-native-namestring path)))
      (sb-posix:mkfifo (concatenate 'string (tuatara.io:native dir) "pipe") #o600)
      (ensure-directories-exist (merge-pathnames "sub/" dir))
      ;; listing a directory opens nothing in it: the named pipe is listed, not waited on
      (is equal (list (list "pipe" :fifo 0 :fifo) (list name :regular 3 :regular) (list "sub" :directory))
          (mapcar (lambda (entry) (if (eq (second entry) :directory) (subseq entry 0 2) entry))
                  (tuatara.io:directory-entries dir)))
      (let ((entry (find name (tuatara.io:directory-entries dir :stamps t) :key #'first :test #'string=)))
        (is = 3 (tuatara.io:stamp-size (fifth entry))))
      (is equal (list "sub/" "pipe" name)
          (map 'list #'tuatara.command::candidate-string
               (tuatara.defaults::directory-candidates
                (tuatara.defaults::input-directory-path (concatenate 'string (tuatara.io:native dir))) nil)))
      ;; nor in a directory's: one called [Gmail] is listed, walked, searched and completed in
      (let ((odd (concatenate 'string (tuatara.io:native dir) "sub/[Gmail] *?")))
        (sb-posix:mkdir odd #o700)
        (with-open-file (s (sb-ext:parse-native-namestring (concatenate 'string odd "/inbox [1].txt"))
                           :direction :output)
          (write-line "a needle here" s))
        (is equal '("inbox [1].txt") (mapcar #'first (tuatara.io:directory-entries odd)))
        (is equal '("inbox [1].txt") (mapcar #'first (tuatara.io:directory-entries (concatenate 'string odd "/"))))
        (is string= (concatenate 'string odd "/inbox [1].txt")
            (tuatara.io:native (tuatara.io:expand-path "inbox [1].txt" :directory odd)))
        (is equal '("sub/[Gmail] *?/inbox [1].txt")
            (remove-if-not (lambda (relative) (search "inbox" relative))
                           (mapcar #'cdr (tuatara.defaults::files-under dir))))
        (is equal '("a needle here")
            (mapcar #'fourth (tuatara.defaults::corpus-lines (read-file-corpus dir) "needle")))
        (is equal '("inbox [1].txt")
            (map 'list
                 #'tuatara.command::candidate-string
                 (tuatara.defaults::directory-candidates
                  (tuatara.defaults::input-directory-path (concatenate 'string odd "/")) nil)))))))

(define-test (visiting-and-saving default-directory)
  ;; a buffer with no file is in *no-file-directory*, ~/ unless set: a file
  ;; named there is taken from it, and the mode line shows it
  (with-test-directory (dir)
    (let ((root (tuatara.io:native dir)))
      (let ((tuatara-user:*no-file-directory* root))
        (is string= root (tuatara.io:native (tuatara.io:default-directory)))
        (is string= (concatenate 'string root "x.txt") (tuatara.io:native (tuatara.io:expand-path "x.txt")))
        (is string= (concatenate 'string root "x.txt")
            (tuatara.io:native (tuatara.defaults::save-target (tuatara.buffer:make-buffer "*no file*") "x.txt"))))
      ;; NIL, or a directory that is not there: where Tuatara was started
      (dolist (setting (list nil (concatenate 'string root "no-such-directory/")))
        (let ((tuatara-user:*no-file-directory* setting))
          (is string= (tuatara.io:native (uiop:getcwd)) (tuatara.io:native (tuatara.io:default-directory)))))
      (let ((tuatara-user:*no-file-directory* "~/"))
        (is string= (tuatara.io:home-directory) (tuatara.io:native (tuatara.io:default-directory)))
        (is string= "~/" (tuatara.command::buffer-directory-name (tuatara.buffer:make-buffer "*no file either*")))))))

(define-test (visiting-and-saving saving-a-buffer-with-no-file)
  ;; C-x C-s in a buffer with no file (the scratch buffers) asks as C-x C-f asks:
  ;; from its directory, the names there offered, a directory gone into, a new name taken
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (shown (tuatara.defaults::abbreviated-path dir))
           (tuatara-user:*no-file-directory* root))
      (ensure-directories-exist (merge-pathnames "notes/" dir))
      (put-file (merge-pathnames "notes/old.org" dir) (format nil "old~%"))
      (flet ((saved (keys)
               (multiple-value-bind (f editor) (run-keys keys :text "kept text" :width (width-for dir) :height 20)
                 (declare (ignore editor))
                 f)))
        (let ((f (saved "C-x C-s n o t e s / n e w . o r g RET")))
          (true (tuatara.frontend.fake:fake-frame-showing f (concatenate 'string "Save as: " shown)))
          ;; the directory's entries offered as candidates, as finding a file offers them
          (true (tuatara.frontend.fake:fake-frame-showing f "old.org"))
          (is string= "kept text" (alexandria:read-file-into-string (merge-pathnames "notes/new.org" dir))))
        ;; a directory alone is no file to save in; C-g saves nothing
        (true (tuatara.frontend.fake:fake-frame-showing (saved "C-x C-s n o t e s / C-j") "is a directory: not saved"))
        (saved "C-x C-s n o t e s / g o n e . o r g C-g")
        (is equal '("new.org" "old.org")
            (sort (mapcar (lambda (p) (file-namestring p))
                          (uiop:directory-files (merge-pathnames "notes/" dir))) #'string<))
        ;; the scratch buffer saved is the file's buffer now: not left for the tests after
        (kill-buffers-visiting dir)))))

(define-test (visiting-and-saving renaming-the-visited-file)
  ;; M-x rename-visited-file renames the file itself, the buffer following it,
  ;; changes not saved kept; into another directory by a path; refused onto a name
  ;; there, for a file visited safely; a buffer with no file saved as asked
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (tuatara-user:*no-file-directory* root)
           (old (merge-pathnames "old.txt" dir)))
      (ensure-directories-exist (merge-pathnames "sub/" dir))
      (put-file old (format nil "* first~%"))
      (put-file (merge-pathnames "taken.txt" dir) "taken")
      (unwind-protect
           (progn
             (let* ((inode (tuatara.io:stamp-ino (tuatara.io:path-stamp (namestring old))))
                    (editor (nth-value 1 (run-keys "i X C-g M-x r e n a m e - v i s i t e d - f i l e RET C-a C-k n e w . o r g RET"
                                                   :file (namestring old) :width 200 :height 20)))
                    (b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
               (false (probe-file old))
               ;; the same file, not written again: its text as it was, the change still to save
               (is = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp (concatenate 'string root "new.org"))))
               (is string= (format nil "* first~%") (alexandria:read-file-into-string (merge-pathnames "new.org" dir)))
               (is string= "new.org" (tuatara.buffer:buffer-name b))
               (is string= (concatenate 'string root "new.org") (tuatara.io:native (tuatara.buffer:buffer-file b)))
               (true (tuatara.buffer:buffer-modified-p b))
               (is eq 'tuatara.defaults::org-mode (type-of (tuatara.modes:buffer-major-mode b)))
               ;; the list of recent files follows it
               (let ((recent (mapcar #'car (tuatara.defaults::read-recent-files))))
                 (true (member (concatenate 'string root "new.org") recent :test #'equal))
                 (false (member (concatenate 'string root "old.txt") recent :test #'equal))))
             (kill-buffers-visiting dir)
             ;; a file not written yet: only its buffer renamed, and said so
             (let ((f (run-keys "M-x r e n a m e - v i s i t e d - f i l e RET C-a C-k l a t e r . t x t RET"
                                :file (namestring (merge-pathnames "not-yet.txt" dir)) :width 200 :height 20)))
               (true (tuatara.frontend.fake:fake-frame-showing f "not written yet: C-x C-s writes it"))
               (false (probe-file (merge-pathnames "later.txt" dir))))
             (kill-buffers-visiting dir)
             ;; a path: moved into that directory
             (run-keys "M-x r e n a m e - v i s i t e d - f i l e RET C-a C-k s u b / m o v e d . o r g RET"
                       :file (namestring (merge-pathnames "new.org" dir)) :width 200 :height 20)
             (true (probe-file (merge-pathnames "sub/moved.org" dir)))
             (kill-buffers-visiting dir)
             ;; a name there already: refused, both left as they were
             (let ((f (run-keys "M-x r e n a m e - v i s i t e d - f i l e RET C-a C-k . . / t a k e n . t x t RET"
                                :file (namestring (merge-pathnames "sub/moved.org" dir)) :width 200 :height 20)))
               (true (tuatara.frontend.fake:fake-frame-showing f "taken.txt is there already: not renamed"))
               (true (probe-file (merge-pathnames "sub/moved.org" dir))))
             (kill-buffers-visiting dir)
             ;; a file visited safely is left as it is
             (let ((f (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET M-x r e n a m e - v i s i t e d - f i l e RET"
                                        (key-string (namestring (merge-pathnames "taken.txt" dir))))
                                :width 200 :height 20)))
               (true (tuatara.frontend.fake:fake-frame-showing f "taken.txt is visited safely: its file is left as it is")))
             (kill-buffers-visiting dir)
             ;; a buffer with no file: saved under the name asked for
             (run-keys "M-x r e n a m e - v i s i t e d - f i l e RET f r e s h . t x t RET"
                       :text "words"
                       :width 200
                       :height 20)
             (is string= "words" (alexandria:read-file-into-string (merge-pathnames "fresh.txt" dir))))
        (kill-buffers-visiting dir)))))

(define-test (visiting-and-saving one-buffer-per-file)
  ;; written as a file another buffer visits: that buffer killed after asking, or refused while it has changes;
  ;; renamed to a name another buffer visits: refused
  (with-test-directory (dir)
    (let* ((tuatara-user:*no-file-directory* (tuatara.io:native dir))
           (mine (merge-pathnames "mine.txt" dir))
           (taken (merge-pathnames "taken.txt" dir))
           (visit-taken (format nil "C-x C-f C-a C-k ~a RET" (key-string (namestring taken))))
           (write-taken (format nil "C-x C-w C-a C-k ~a RET" (key-string (namestring taken)))))
      (put-file mine "mine")
      (put-file taken "other")
      (unwind-protect
           (progn
             (let ((f (run-keys (format nil "~a C-x b m i n e . t x t RET ~a y RET" visit-taken write-taken)
                                :file (namestring mine) :width (width-for dir) :height 20)))
               (true (tuatara.frontend.fake:fake-frame-showing f "Kill taken.txt and write over its file?"))
               (is string= "mine" (alexandria:read-file-into-string taken))
               (is = 1 (count (tuatara.io:expand-path (namestring taken)) tuatara.buffer:*buffers*
                              :key #'tuatara.buffer:buffer-file :test #'equal)))
             (kill-buffers-visiting dir)
             (put-file taken "other")
             (let ((f (run-keys (format nil "~a i X C-g C-x b m i n e . t x t RET ~a" visit-taken write-taken)
                                :file (namestring mine) :width (width-for dir) :height 20)))
               (true (tuatara.frontend.fake:fake-frame-showing f "is open in taken.txt with changes not saved: not saved"))
               (is string= "other" (alexandria:read-file-into-string taken)))
             (kill-buffers-visiting dir)
             (let ((f (run-keys (format nil "C-x C-f C-a C-k ~a RET C-x b m i n e . t x t RET M-x r e n a m e - v i s i t e d - f i l e RET C-a C-k g h o s t . t x t RET"
                                        (key-string (namestring (merge-pathnames "ghost.txt" dir))))
                                :file (namestring mine) :width (width-for dir) :height 20)))
               (true (tuatara.frontend.fake:fake-frame-showing f "ghost.txt is open in ghost.txt: not renamed"))
               (true (probe-file mine))))
        (kill-buffers-visiting dir)))))

(define-modal-test (visiting-and-saving writing-to-another-file)
  ;; C-x C-w writes the buffer to another file, asked for as C-x C-f asks: the
  ;; buffer visits it after, named after it; the file it visited is left as it was
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (tuatara-user:*no-file-directory* root)
           (old (merge-pathnames "old.txt" dir)))
      (ensure-directories-exist (merge-pathnames "copies/" dir))
      (put-file old (format nil "first~%"))
      (unwind-protect
           (progn
             (multiple-value-bind (f editor)
                 (run-keys "i X C-g C-x C-w n e w . t x t RET" :file (namestring old) :width 400 :height 20)
               (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                 (true (tuatara.frontend.fake:fake-frame-showing f (concatenate 'string "Write file: " (tuatara.defaults::abbreviated-path dir))))
                 (is string= "new.txt" (tuatara.buffer:buffer-name b))
                 (is string= (concatenate 'string root "new.txt") (tuatara.io:native (tuatara.buffer:buffer-file b)))
                 (false (tuatara.buffer:buffer-modified-p b))))
             (is string= (format nil "Xfirst~%") (alexandria:read-file-into-string (merge-pathnames "new.txt" dir)))
             (is string= (format nil "first~%") (alexandria:read-file-into-string old))
             (kill-buffers-visiting dir)
             ;; a directory alone: the file's own name in it
             (run-keys "C-x C-w c o p i e s / C-j" :file (namestring old) :width 160 :height 20)
             (is string= (format nil "first~%")
                 (alexandria:read-file-into-string (merge-pathnames "copies/old.txt" dir)))
             (kill-buffers-visiting dir)
             ;; a buffer with no file written to x.org (or saved so): in Org mode after
             (dolist (keys '("C-x C-w n o t e s . o r g RET" "C-x C-s m o r e . o r g RET"))
               (let ((editor (nth-value 1 (run-keys keys :text "* Heading" :width 160 :height 20))))
                 (is eq 'tuatara.defaults::org-mode
                     (type-of (tuatara.modes:buffer-major-mode (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))))
             ;; a name calling for no mode keeps the buffer's
             (let ((editor (nth-value 1
                                      (run-keys "M-x o r g - m o d e RET C-x C-w p l a i n RET"
                                                :text "* Heading"
                                                :width 160
                                                :height 20))))
               (is eq 'tuatara.defaults::org-mode
                   (type-of (tuatara.modes:buffer-major-mode (tuatara.display:window-buffer (tuatara.command:editor-window editor))))))
             ;; a file opened safely, written as x.org and kept safe: still shown as it is, in no mode, still safe
             (kill-buffers-visiting dir)
             (put-file (merge-pathnames "evidence.txt" dir) (format nil "* Heading~%#+STARTUP: overview~%"))
             (let* ((editor (nth-value 1 (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET C-x C-w e v i d e n c e . o r g RET y"
                                                           (key-string (namestring (merge-pathnames "evidence.txt" dir))))
                                                   :width 160 :height 20)))
                    (b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
               (true (tuatara.io:safe-visit-p b))
               (is eq 'tuatara.modes:fundamental-mode (type-of (tuatara.modes:buffer-major-mode b)))
               (is string= "evidence.org" (tuatara.buffer:buffer-name b))))
        (kill-buffers-visiting dir)))))

(define-test (visiting-and-saving finding-from-the-default-directory)
  ;; C-x C-f offers the directory to start from, *no-file-directory* in a
  ;; buffer with no file, and a / or ~/ typed after it starts again
  (is string= "/etc/hosts" (tuatara.defaults::substitute-file-input "~/notes//etc/hosts"))
  (is string= "~/notes" (tuatara.defaults::substitute-file-input "/etc/~/notes"))
  (is string= "~/a/b" (tuatara.defaults::substitute-file-input "~/a/b"))
  (is string= "/c" (tuatara.defaults::substitute-file-input "/a//b//c"))
  (is string= "/etc" (tuatara.defaults::substitute-file-input "//etc"))
  (is string= "~/c" (tuatara.defaults::substitute-file-input "/a//b/~/c"))
  (is string= "/c" (tuatara.defaults::substitute-file-input "/a/~/b//c"))
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (shown (tuatara.defaults::abbreviated-path dir))
           (tuatara-user:*no-file-directory* root))
      (put-file (merge-pathnames "here.txt" dir) (format nil "here~%"))
      (ensure-directories-exist (merge-pathnames "sub/" dir))
      (put-file (merge-pathnames "sub/there.txt" dir) (format nil "there~%"))
      (flet ((visited (keys)
               (multiple-value-bind (f editor) (run-keys keys :text "abc" :width (width-for dir) :height 20)
                 (values (let ((file (tuatara.buffer:buffer-file (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
                           (and file (tuatara.io:native file)))
                         f))))
        (multiple-value-bind (file f) (visited "C-x C-f h e r e . t x t RET")
          (is string= (concatenate 'string root "here.txt") file)
          (true (tuatara.frontend.fake:fake-frame-showing f (concatenate 'string "Find file: " shown))))
        ;; a whole path typed after the directory offered
        (is string= (concatenate 'string root "sub/there.txt")
            (visited (format nil "C-x C-f ~a RET" (key-string (concatenate 'string root "sub/there.txt")))))
        (is string= (concatenate 'string root "sub/there.txt")
            (visited (format nil "C-x C-f ~a RET" (key-string (concatenate 'string shown "sub/there.txt")))))))))

(define-test (visiting-and-saving private-files)
  ;; written whole, readable by its owner alone, and nothing left beside it
  (with-test-directory (dir)
    (let ((path (merge-pathnames "state" dir)))
      (tuatara.io:write-private-file path "first")
      (tuatara.io:write-private-file path (format nil "second ~a~%" (code-char #x2500)))
      (is string= (format nil "second ~a~%" (code-char #x2500)) (file-text path))
      (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring path)))))
      (is equal '("state") (mapcar #'first (tuatara.io:directory-entries dir)))
      ;; one others could read before too
      (sb-posix:chmod (namestring path) #o644)
      (tuatara.io:write-private-file path "third")
      (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring path)))))
      (let ((link (merge-pathnames "link" dir)))
        (sb-posix:chmod (namestring path) #o644)
        (sb-posix:symlink (namestring path) (namestring link))
        (tuatara.io:write-private-file link "fourth" :follow-links t)
        (is string= "fourth" (file-text path))
        (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring path)))))))))

(define-test (visiting-and-saving root-directory-opened-to-write-in)
  ;; the root directory, whose name is nothing but the slash another name is taken without
  (is string= "/" (tuatara.io::call-with-directory "/" #'tuatara.io::fd-real-path "write"))
  (true (uiop:string-prefix-p "/.tuatara-" (tuatara.io::scratch-name "/" "write"))))

(define-test (visiting-and-saving name-ending-as-one-deleted)
  ;; the system names an open file that is gone with " (deleted)" after its name: a file really named so has
  ;; its name still, and one gone has none, even when another now has the name the system gives it
  (with-test-directory (dir)
    (let ((marked (sb-ext:native-namestring (merge-pathnames "x (deleted)" dir)))
          (plain (sb-ext:native-namestring (merge-pathnames "x" dir))))
      (dolist (path (list marked plain)) (tuatara.io:write-private-file path "x"))
      (let ((open (sb-posix:open marked sb-posix:o-rdonly)) (gone (sb-posix:open plain sb-posix:o-rdonly)))
        (unwind-protect
             (progn
               (is string= (tuatara.io:real-path marked) (tuatara.io::fd-real-path open))
               (sb-posix:unlink plain)
               (false (tuatara.io::fd-real-path gone))
               (sb-posix:unlink marked)
               (false (tuatara.io::fd-real-path open)))
          (sb-posix:close open)
          (sb-posix:close gone))))))

(define-test (visiting-and-saving tree-refused-a-place-in-itself)
  ;; refused at once, whether the name is within it as written or by way of a link, and nothing made; a
  ;; directory beside it whose name begins as its own does is copied to
  (with-test-directory (dir)
    (let* ((from (sb-ext:native-namestring (merge-pathnames "kea" dir)))
           (link (sb-ext:native-namestring (merge-pathnames "link" dir))))
      (tuatara.io:ensure-directories (concatenate 'string from "/sub/"))
      (sb-posix:symlink from link)
      (dolist (to (list (concatenate 'string from "/copy") (concatenate 'string from "/sub/copy")
                        (concatenate 'string link "/copy")))
        (is string= "it cannot be copied into itself"
            (handler-case (progn (tuatara.io:copy-path-tree from to) "copied")
              (tuatara.io:file-system-error (condition) (tuatara.io:file-system-error-reason condition)))))
      (is equal '("sub") (mapcar #'first (tuatara.io:directory-entries (concatenate 'string from "/"))))
      (true (tuatara.io:copy-path-tree from (concatenate 'string from "2")))
      (is equal '("sub") (mapcar #'first (tuatara.io:directory-entries (concatenate 'string from "2/")))))))

(define-test (visiting-and-saving home-asked-for-a-tilde-alone)
  ;; the home directory is found for a path that begins with ~, not for each path made absolute
  (let ((asked 0))
    (sb-int:encapsulate 'tuatara.io:home-directory 'counted
                        (lambda (function &rest arguments) (incf asked) (apply function arguments)))
    (unwind-protect
         (progn
           (is string= "/data/x" (namestring (tuatara.io:expand-path "/data/x")))
           (is string= "/data/~/x" (namestring (tuatara.io:expand-path "~/x" :directory "/data" :tilde nil)))
           (is = 0 asked)
           (is string= (concatenate 'string (tuatara.io:home-directory) "x")
               (namestring (tuatara.io:expand-path "~/x"))))
      (sb-int:unencapsulate 'tuatara.io:home-directory 'counted))))

(define-test (visiting-and-saving pipe-that-does-not-open-taken-away)
  ;; a named pipe made but not opened is not left behind, and the error says why it could not be opened
  (with-test-directory (dir)
    (let ((path (sb-ext:native-namestring (merge-pathnames "pipe" dir))))
      (sb-int:encapsulate 'sb-posix:open 'refused
                          (lambda (function name &rest arguments)
                            (if (equal name path)
                                (error 'sb-posix:syscall-error :name 'open :errno sb-posix:emfile)
                                (apply function name arguments))))
      (unwind-protect
           (is eql sb-posix:emfile
               (handler-case (progn (tuatara.io::open-named-pipe path) nil)
                 (tuatara.io:file-system-error (condition) (tuatara.io:file-system-error-errno condition))))
        (sb-int:unencapsulate 'sb-posix:open 'refused))
      (false (tuatara.io:path-stamp path :follow nil))
      (sb-posix:close (tuatara.io::open-named-pipe path)))))

(define-test (visiting-and-saving show-file-name)
  (with-test-directory (dir)
    (let ((path (namestring (put-file (merge-pathnames "shown.txt" dir) (format nil "one~%")))))
      ;; the full name of the buffer's file in the echo area, kept in *Messages*
      (multiple-value-bind (f editor) (run-keys "M-x s h o w - f i l e - n a m e RET" :file path :width 150)
        (declare (ignore f))
        (is string= path (tuatara.command:editor-message editor))
        (true (search path (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*")))))
      ;; with a prefix argument, at point too
      (multiple-value-bind (f editor) (run-keys "C-u M-x s h o w - f i l e - n a m e RET" :file path :width 150)
        (declare (ignore f))
        (true (uiop:string-prefix-p path (session-text editor))))
      (let ((b (find (tuatara.io:expand-path path)
                     tuatara.buffer:*buffers*
                     :key #'tuatara.buffer:buffer-file
                     :test #'equal)))
        (when b (tuatara.buffer:kill-buffer b)))))
  ;; a buffer with no file: the directory it stands in
  (multiple-value-bind (f editor) (run-keys "M-x s h o w - f i l e - n a m e RET" :width 150)
    (declare (ignore f))
    (true (search "*scratch* has no file; it stands in " (tuatara.command:editor-message editor)))))

(define-modal-test (visiting-and-saving new-empty-buffer)
  ;; SPC N: an empty buffer, untitled, then untitled<2>; saved where asked
  (with-test-directory (dir)
    (let ((tuatara-user:*no-file-directory* (tuatara.io:native dir)))
      (dolist (b (copy-list tuatara.buffer:*buffers*))
        (when (uiop:string-prefix-p "untitled" (tuatara.buffer:buffer-name b)) (tuatara.buffer:kill-buffer b)))
      (multiple-value-bind (f editor) (run-keys "SPC N i h i C-g" :width 120 :height 10)
        (declare (ignore f))
        (is string= "untitled" (current-name editor))
        (is string= "hi" (session-text editor))
        ;; leaving would lose it: asked about, as a file's buffer is
        (true (tuatara.defaults::leaving-loses-p (tuatara.buffer:find-buffer "untitled")))
        (false (tuatara.defaults::leaving-loses-p (tuatara.buffer:find-buffer "*scratch*"))))
      (multiple-value-bind (f editor) (run-keys "SPC N" :width 120 :height 10)
        (declare (ignore f))
        (is string= "untitled<2>" (current-name editor)))
      (multiple-value-bind (f editor) (run-keys "SPC N i n o t e C-g C-x C-s n o t e . o r g RET" :width 120 :height 10)
        (declare (ignore f))
        (is string= "note" (alexandria:read-file-into-string (merge-pathnames "note.org" dir)))
        (is string= "note.org" (current-name editor)))
      (kill-buffers-visiting dir)
      (dolist (b (copy-list tuatara.buffer:*buffers*))
        (when (uiop:string-prefix-p "untitled" (tuatara.buffer:buffer-name b)) (tuatara.buffer:kill-buffer b))))))

(define-test (visiting-and-saving unreadable-empty-directory-deleted)
  ;; a directory left with no permissions at all, empty (as the kernel leaves an overlay's work
  ;; directory), goes with the tree it is in
  (with-test-directory (dir)
    (let ((top (namestring (merge-pathnames "tree/" dir)))
          (locked (namestring (merge-pathnames "tree/work/work/" dir))))
      (ensure-directories-exist locked)
      (sb-posix:chmod locked 0)
      (true (tuatara.io:delete-tree top))
      (false (probe-file top)))))

(define-test (visiting-and-saving delete-tree-stops-at-another-drive)
  ;; a drive mounted inside a tree being deleted is not gone into: what is on it stays
  (with-test-directory (dir)
    (let ((top (namestring (merge-pathnames "tree/" dir)))
          (kept (namestring (merge-pathnames "tree/mnt/kept" dir))))
      (ensure-directories-exist kept)
      (put-file kept "on the other drive")
      (sb-int:encapsulate 'tuatara.io::entry-stamp 'other-drive
                          (lambda (original dirfd name path)
                            (let ((stamp (funcall original dirfd name path)))
                              (if (uiop:string-suffix-p (string-right-trim "/" path) "/mnt")
                                  (tuatara.io::make-stamp (1+ (tuatara.io:stamp-dev stamp)) (tuatara.io:stamp-ino stamp)
                                                          (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp)
                                                          (tuatara.io:stamp-nlink stamp) (tuatara.io:stamp-mode stamp)
                                                          (tuatara.io:stamp-uid stamp) (tuatara.io:stamp-gid stamp))
                                  stamp))))
      (unwind-protect
           (fail (tuatara.io:delete-tree top) 'tuatara.io:file-system-error)
        (sb-int:unencapsulate 'tuatara.io::entry-stamp 'other-drive))
      (true (probe-file kept)))))

(define-test (visiting-and-saving read-whole-within-limit)
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "ten" dir))))
      (put-file path "0123456789")
      (is string= "0123456789" (tuatara.io:file-text path :limit 10))
      (is equalp (tuatara.text:string-octets "0123456789") (tuatara.io:file-octets path :limit 10))
      ;; one octet over: refused, or what TOO-LARGE says of the file's name and size
      (fail (tuatara.io:file-text path :limit 9) 'tuatara.io:file-system-error)
      (fail (tuatara.io:file-octets path :limit 9) 'tuatara.io:file-system-error)
      (is = 10 (second (tuatara.io:file-text path :limit 9 :too-large #'list)))
      (is equal '(:big 10)
          (tuatara.io:call-with-file path (lambda (fd name size)
                                            (tuatara.io:fd-octets fd name size 9 (lambda (size) (list :big size)))))))))

(defun revert-leased (buffer)
  "Revert BUFFER, visiting a leased file, change it, and forget its history,
so that nothing holds its text before: the lease of that text, which then
serves it alone."
  (let ((old (tuatara.io::buffer-lease buffer)))
    (tuatara.io:revert-buffer-file buffer)
    (tuatara.buffer:buffer-insert buffer 0 "x")
    (setf (tuatara.buffer:buffer-undo-stack buffer) '() (tuatara.buffer:buffer-redo-stack buffer) '())
    old))

(define-test (visiting-and-saving revert-gives-up-old-lease)
  ;; reverting a leased file: the old text's lease serves that text alone,
  ;; and is given up once nothing reads it, so that a writer waits for one copy
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024))
      (flet ((held ()
               (count-if (lambda (lease) (and (eq (tuatara.io::lease-status lease) :held)
                                              (equal (tuatara.io::lease-path lease) path)))
                         tuatara.io::*leases*)))
        (with-visited (b path)
          (is eq :leased (tuatara.io:file-isolation b))
          (let ((old (revert-leased b)))
            (true old)
            (is eq :leased (tuatara.io:file-isolation b))
            (isnt eq old (tuatara.io::buffer-lease b))
            (false (tuatara.io::lease-buffer old))
            (loop repeat 100 while (eq (tuatara.io::lease-status old) :held)
                  do (sb-ext:gc :full t) (sleep 0.02))
            (is eq :released (tuatara.io::lease-status old))
            (is = 1 (held)))))
      (tuatara.io:finish-leases))))

(define-test (visiting-and-saving lease-given-up-is-not-copied)
  ;; a lease given up (its buffer killed) just as a writer comes is let go, not
  ;; copied for a buffer that is gone
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024)
          (lease nil))
      (with-visited (b path)
        (setf lease (tuatara.io::buffer-lease b))
        (true lease)
        (sb-int:encapsulate 'tuatara.io:lease-breaking-p 'given-up-meanwhile
                            (lambda (original fd)
                              (if (eql fd (tuatara.io::lease-fd lease))
                                  (progn (tuatara.io::give-up-leases (lambda (other) (eq other lease))) t)
                                  (funcall original fd))))
        (unwind-protect
             (progn (tuatara.io:wake tuatara.io::*lease-break-pipe*)
                    (loop repeat 100 while (eq (tuatara.io::lease-status lease) :held) do (sleep 0.02)))
          (sb-int:unencapsulate 'tuatara.io:lease-breaking-p 'given-up-meanwhile))
        (sleep 0.2)
        (is eq :released (tuatara.io::lease-status lease)))
      (tuatara.io:finish-leases))))

(define-test (visiting-and-saving lease-keeper-sleeps-until-a-writer-comes)
  ;; with a large file open and nothing writing it, the lease keeper does not
  ;; look at the lease again and again; a writer is still noticed at once
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024)
          (looks 0))
      (with-visited (b path)
        (is eq :leased (tuatara.io:file-isolation b))
        (sleep 0.2)
        (sb-int:encapsulate 'tuatara.io:lease-breaking-p 'counted
                            (lambda (original fd) (incf looks) (funcall original fd)))
        (unwind-protect (sleep 1)
          (sb-int:unencapsulate 'tuatara.io:lease-breaking-p 'counted))
        (is = 0 looks)
        (let ((seconds (write-from-another-program path (string-upcase *lines-text*))))
          (true (< seconds (/ tuatara.io::*lease-check-interval* 2)) "~,2f s" seconds))
        (tuatara.io:finish-leases)
        (true (member (tuatara.io:file-isolation b) '(:clone :snapshot)))))))

(define-test (visiting-and-saving backups-of-one-name-apart)
  ;; two files of one name saved at once from directories that cannot hold a backup:
  ;; each has its own in the cache, neither taken away by the other
  (with-test-directory (dir)
    (let* ((a (put-file (merge-pathnames "notes.org" (ensure-directories-exist (merge-pathnames "a/" dir))) "first"))
           (b (put-file (merge-pathnames "notes.org" (ensure-directories-exist (merge-pathnames "b/" dir))) "second"))
           (kept '()))
      (dolist (directory '("a/" "b/")) (sb-posix:chmod (namestring (merge-pathnames directory dir)) #o500))
      (unwind-protect
           (dolist (target (list a b))
             (multiple-value-bind (fd path)
                 (tuatara.io::backup-copy (namestring target) (tuatara.io:path-stamp (namestring target)))
               (push (cons fd path) kept)))
        (dolist (directory '("a/" "b/")) (sb-posix:chmod (namestring (merge-pathnames directory dir)) #o700)))
      (unwind-protect
           (destructuring-bind ((fd-b . path-b) (fd-a . path-a)) kept
             (declare (ignore fd-a fd-b))
             (isnt string= path-a path-b)
             (is string= "first" (file-text path-a))
             (is string= "second" (file-text path-b)))
        (loop for (fd . path) in kept do (ignore-errors (sb-posix:close fd)) (ignore-errors (sb-posix:unlink path)))))))

(define-test (visiting-and-saving private-files-put-on-disk)
  ;; a file written whole is put on disk before it is renamed over the old one,
  ;; and the rename after it, so that a power cut leaves the old or the new
  (with-test-directory (dir)
    (let ((path (merge-pathnames "state" dir)) (calls '()))
      (sb-int:encapsulate 'tuatara.io::flush-fd 'counted (lambda (f &rest args) (push :file calls) (apply f args)))
      (sb-int:encapsulate 'tuatara.io::sync-directory 'counted (lambda (f &rest args)
                                                                 (push :directory calls)
                                                                 (apply f args)))
      (unwind-protect (tuatara.io:write-private-file path "first")
        (sb-int:unencapsulate 'tuatara.io::flush-fd 'counted)
        (sb-int:unencapsulate 'tuatara.io::sync-directory 'counted))
      (is equal '(:file :directory) (reverse calls))
      (is string= "first" (file-text path)))))

(define-test (visiting-and-saving written-out-in-wide-windows)
  ;; a large save or copy asks the device to write out a wide window at a time,
  ;; 128 MB or more: a file system that compresses what it writes (btrfs) writes
  ;; 32 MB windows at about half the speed; yet no more than two windows are
  ;; ever left in memory not yet on the device
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "out" dir)))
           (fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat) #o600))
           (piece (* 16 1024 1024))
           (sent '()) (waited '()) (behind 0))
      (sb-int:encapsulate 'tuatara.io::sync-range 'noted
                          (lambda (original fd offset length &key wait)
                            (declare (ignore original fd))
                            (if wait
                                (push (cons offset length) waited)
                                (push (cons offset length) sent))
                            t))
      (unwind-protect
           (let ((out (tuatara.io::make-write-out fd 0)))
             (loop for done from piece to (* 600 1024 1024) by piece
                   do (setf behind (max behind (- done (tuatara.io::write-out-step out done))))))
        (sb-int:unencapsulate 'tuatara.io::sync-range 'noted)
        (sb-posix:close fd))
      (true sent)
      (true waited)
      (true (every (lambda (s) (>= (cdr s) (* 128 1024 1024))) sent))
      (true (<= behind (+ (* 2 tuatara.io::*write-out-window*) piece))))))

(define-test (visiting-and-saving copy-taken-on-where-the-kernel-stopped)
  ;; where the kernel copies part of a file and then cannot go on, the rest is
  ;; copied here from where it stopped: the copy is the file, nothing twice
  (with-test-directory (dir)
    (let* ((text (format nil "~{~d ~}" (loop for i below 20000 collect i)))
           (from (put-file (merge-pathnames "from.txt" dir) text))
           (to (merge-pathnames "to.txt" dir)))
      (sb-int:encapsulate 'tuatara.io:copy-fd-range 'half
                          (lambda (original source offset dest length &rest options)
                            (let ((copied (apply original source offset dest (floor length 2) options)))
                              (and (integerp copied) copied))))
      (unwind-protect
           (let ((in (sb-posix:open (namestring from) sb-posix:o-rdonly))
                 (out (sb-posix:open (namestring to) (logior sb-posix:o-wronly sb-posix:o-creat) #o600)))
             (unwind-protect (true (tuatara.io:copy-fd-contents in out (length text)))
               (sb-posix:close in)
               (sb-posix:close out)))
        (sb-int:unencapsulate 'tuatara.io:copy-fd-range 'half))
      (is string= text (file-text to)))))

(define-test (visiting-and-saving renamed-where-names-cannot-be-kept-whole)
  ;; on a file system that cannot rename "never over another" in one step (NFS,
  ;; SMB), files and directories are renamed all the same, and never over another
  (with-test-directory (dir)
    (let ((refused 0))
     (flet ((at (name) (namestring (merge-pathnames name dir))))
      (put-file (at "a.txt") "a")
      (put-file (at "taken.txt") "taken")
      (put-file (at "other.txt") "other")
      (ensure-directories-exist (at "directory/"))
      (ensure-directories-exist (at "full/"))
      (sb-int:encapsulate 'tuatara.io::rename-entry 'no-noreplace
                          (lambda (original from-dirfd old to-dirfd new flags)
                            (if (logtest flags 1)
                                (progn (incf refused) (values -1 sb-posix:einval))
                                (funcall original from-dirfd old to-dirfd new flags))))
      (unwind-protect
           (progn
             (tuatara.io:rename-path (at "a.txt") (at "b.txt"))
             (is string= "a" (file-text (at "b.txt")))
             (false (probe-file (at "a.txt")))
             (fail (tuatara.io:rename-path (at "other.txt") (at "taken.txt")) 'tuatara.io:file-system-error)
             (is string= "other" (file-text (at "other.txt")))
             (is string= "taken" (file-text (at "taken.txt")))
             (tuatara.io:rename-path (at "directory") (at "moved"))
             (true (uiop:directory-exists-p (at "moved/")))
             (fail (tuatara.io:rename-path (at "moved") (at "full")) 'tuatara.io:file-system-error)
             (true (uiop:directory-exists-p (at "moved/")))
             ;; each rename was first refused, as such a file system refuses it
             (is = 4 refused))
        (sb-int:unencapsulate 'tuatara.io::rename-entry 'no-noreplace))))))

(define-test (visiting-and-saving renamed-over-nothing-that-cannot-be-examined)
  ;; where a rename "never over another" is not to be had in one step, what has the name and cannot be examined is taken
  ;; to be there, not to be nothing
  (with-test-directory (dir)
    (let ((from (namestring (ensure-directories-exist (merge-pathnames "from/" dir))))
          (to (namestring (ensure-directories-exist (merge-pathnames "to/" dir))))
          (entry (fdefinition 'tuatara.io::rename-entry)) (examine (fdefinition 'tuatara.io::statx-fields)))
      (put-file (concatenate 'string from "x") "x")
      (with-functions-replaced ((tuatara.io::rename-entry
                                 (lambda (from-dirfd old to-dirfd new flags)
                                   (if (logtest flags 1)
                                       (values -1 sb-posix:einval)
                                       (funcall entry from-dirfd old to-dirfd new flags))))
                                (tuatara.io::statx-fields
                                 (lambda (dirfd name &rest more)
                                   (if (equalp name (octets-of "to"))
                                       (values nil sb-posix:eio)
                                       (apply examine dirfd name more)))))
        (is eql sb-posix:eio
            (handler-case (progn (tuatara.io:rename-path from to) nil)
              (tuatara.io:file-system-error (e) (tuatara.io:file-system-error-errno e)))))
      (is equal '("from" "to") (directory-names dir))
      (is string= "x" (file-text (concatenate 'string from "x"))))))

(define-test (visiting-and-saving files-read-into-memory-once)
  ;; a file read into memory is read into one vector of its size: what one more
  ;; octet of it makes is about one octet (four before: grown, then copied)
  (with-test-directory (dir)
    (flet ((made (octets)
             (let ((path (namestring (merge-pathnames (format nil "f~d" octets) dir))))
               (alexandria:write-byte-vector-into-file (make-array octets
                                                                   :element-type '(unsigned-byte 8)
                                                                   :initial-element 65) path)
               (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                 (unwind-protect
                      (multiple-value-bind (read seconds consed)
                          (measuring (tuatara.io:read-fd-octets fd :size-hint octets))
                        (declare (ignore seconds))
                        (is = octets (length read))
                        consed)
                   (sb-posix:close fd))))))
      (let ((each (/ (- (made (* 4 1024 1024)) (made (* 1024 1024))) (* 3 1024 1024))))
        (true (< each 1.5) "~,2f octets made for each octet read" each)))))

(define-test (visiting-and-saving default-directory-found-once)
  ;; the directory of buffers with no file is found once for a while, not at
  ;; every frame; a new setting is taken at once
  (with-test-directory (dir)
    (let ((tuatara-user:*no-file-directory* (namestring dir)) (looks 0))
      (tuatara.runtime:forget-kept-answer tuatara.io::*default-directory-kept*)
      (sb-int:encapsulate 'tuatara.io:path-kind 'counted (lambda (f &rest args) (incf looks) (apply f args)))
      (unwind-protect
           (progn
             (dotimes (i 200) (tuatara.io:default-directory))
             (true (<= looks 2) "~d looks" looks)
             (is equal (namestring dir) (namestring (tuatara.io:default-directory)))
             (let ((tuatara-user:*no-file-directory*
                     (namestring (ensure-directories-exist (merge-pathnames "other/" dir)))))
               (is equal (namestring (merge-pathnames "other/" dir)) (namestring (tuatara.io:default-directory)))))
        (sb-int:unencapsulate 'tuatara.io:path-kind 'counted)))))

;; a setting naming a directory not there (a drive not mounted) is looked at once for a while too
(define-test (visiting-and-saving default-directory-missing-found-once)
  (with-test-directory (dir)
    (let ((tuatara-user:*no-file-directory* (namestring (merge-pathnames "not-there/" dir))) (looks 0))
      (tuatara.runtime:forget-kept-answer tuatara.io::*default-directory-kept*)
      (sb-int:encapsulate 'tuatara.io:path-kind 'counted (lambda (f &rest args) (incf looks) (apply f args)))
      (unwind-protect
           (progn
             (dotimes (i 200) (tuatara.io:default-directory))
             (true (<= looks 2) "~d looks" looks)
             (is equal (namestring (uiop:getcwd)) (namestring (tuatara.io:default-directory))))
        (sb-int:unencapsulate 'tuatara.io:path-kind 'counted)
        (tuatara.runtime:forget-kept-answer tuatara.io::*default-directory-kept*)))))

;; an answer let go of while it is being looked for is not kept: what was looked at may have changed
(define-test (visiting-and-saving kept-answer-forgotten-while-looked-for)
  (let ((kept (tuatara.runtime:make-kept-answer)) (looks 0))
    (flet ((ask ()
             (tuatara.runtime:kept-answer kept :key 60
                                          (lambda (key)
                                            (declare (ignore key))
                                            (when (= 1 (incf looks)) (tuatara.runtime:forget-kept-answer kept))
                                            looks))))
      (is = 1 (ask))
      (false (rest (tuatara.runtime::kept-answer-found kept)))
      (is = 2 (ask))
      (is = 2 (ask))
      (is = 2 looks)))
  ;; let go of at the last moment, as the answer is about to be put in, the clock asked for its time
  (let ((kept (tuatara.runtime:make-kept-answer)) (caller sb-thread:*current-thread*) (forget nil))
    (sb-ext:without-package-locks
      (sb-int:encapsulate 'get-internal-real-time 'forgetting
                          (lambda (function)
                            (when (and forget (eq sb-thread:*current-thread* caller))
                              (setf forget nil)
                              (tuatara.runtime:forget-kept-answer kept))
                            (funcall function))))
    (unwind-protect
         (is eq :old (tuatara.runtime:kept-answer kept :key 60 (lambda (key) (declare (ignore key))
                                                                 (setf forget t)
                                                                 :old)))
      (sb-ext:without-package-locks (sb-int:unencapsulate 'get-internal-real-time 'forgetting)))
    (is eq :new (tuatara.runtime:kept-answer kept :key 60 (constantly :new)))))

;; the directory found a second ago is looked for again on a thread of its own, the one found before given meanwhile
(define-test (visiting-and-saving default-directory-looked-for-aside)
  (with-test-directory (dir)
    (let ((tuatara-user:*no-file-directory* (namestring dir)) (here 0) (caller sb-thread:*current-thread*)
          (old (merge-pathnames "before/" dir)))
      (setf (tuatara.runtime::kept-answer-found tuatara.io::*default-directory-kept*)
            (list* (namestring dir) (- (get-internal-real-time) (* 2 internal-time-units-per-second)) old))
      (sb-int:encapsulate 'tuatara.io:path-kind 'counted
                          (lambda (f &rest args)
                            (when (eq sb-thread:*current-thread* caller) (incf here))
                            (apply f args)))
      (unwind-protect
           (progn
             (is equal (namestring old) (namestring (tuatara.io:default-directory)))
             (is = 0 here)
             (true (tuatara.runtime:wait-until
                    (lambda ()
                      (equal (namestring dir)
                             (namestring (cddr (tuatara.runtime::kept-answer-found
                                                tuatara.io::*default-directory-kept*)))))
                    5))
             (is equal (namestring dir) (namestring (tuatara.io:default-directory)))
             (is = 0 here))
        (sb-int:unencapsulate 'tuatara.io:path-kind 'counted)
        (tuatara.runtime:wait-until
         (lambda () (not (tuatara.runtime::kept-answer-looking tuatara.io::*default-directory-kept*))) 5)
        (tuatara.runtime:forget-kept-answer tuatara.io::*default-directory-kept*)))))

;; a file written whole in one step replaces a symbolic link at its name, what the link led to untouched and
;; nothing made where a link to no file led; asked to follow links, it writes the file one leads to, the link kept
(define-test (visiting-and-saving replaced-over-a-link)
  (with-test-directory (dir)
    (let ((target (namestring (put-file (ensure-directories-exist (merge-pathnames "kept/state.txt" dir)) "old")))
          (gone (namestring (merge-pathnames "kept/gone.txt" dir)))
          (link (namestring (merge-pathnames "state.txt" dir)))
          (dangling (namestring (merge-pathnames "made.txt" dir))))
      (sb-posix:chmod target #o755)
      (sb-posix:symlink target link)
      (sb-posix:symlink gone dangling)
      (tuatara.io:replace-file link "new")
      (tuatara.io:write-private-file dangling "new")
      (is eq :regular (tuatara.io:path-kind link :follow nil))
      (is eq :regular (tuatara.io:path-kind dangling :follow nil))
      (is string= "old" (file-text target))
      (false (probe-file gone))
      (is = (logandc2 #o666 (tuatara.io::umask-bits)) (logand (sb-posix:stat-mode (sb-posix:stat link)) #o777))
      (delete-file link)
      (delete-file dangling)
      (sb-posix:symlink target link)
      (sb-posix:symlink gone dangling)
      (tuatara.io:replace-file link "new" :follow-links t)
      (tuatara.io:write-private-file dangling "made" :follow-links t)
      (is eq :symlink (tuatara.io:path-kind link :follow nil))
      (is eq :symlink (tuatara.io:path-kind dangling :follow nil))
      (is string= "new" (file-text target))
      (is string= "made" (file-text gone)))))

;; a file written whole in one step and stopped part way (a job stopped) leaves nothing beside its name
(define-test (visiting-and-saving replaced-file-stopped-leaves-nothing)
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "out.txt" dir))))
      (handler-case (tuatara.io:replace-file path (lambda (fd)
                                                    (tuatara.io:write-octets fd (to-octets "part") :path path)
                                                    (error 'tuatara.runtime:job-stopped)))
        (tuatara.runtime:job-stopped () nil))
      (is equal '() (tuatara.io:directory-entries (namestring dir))))))

;; a name holding a null (NUL) is refused before the system sees it, which would take the shorter name before
;; the NUL: by the editor's own calls and by those of the Lisp's system interface alike
(define-test (visiting-and-saving names-with-a-null-refused)
  (with-test-directory (dir)
    (let* ((there (namestring (put-file (merge-pathnames "a" dir) "kept")))
           (cut (format nil "~a~cb" there #\Nul)))
      (fail (tuatara.io:path-stamp cut) 'tuatara.io:file-system-error)
      (fail (tuatara.io:path-stamp cut :follow nil) 'tuatara.io:file-system-error)
      (fail (tuatara.io:native cut) 'tuatara.io:file-system-error)
      (fail (sb-posix:unlink cut) 'tuatara.io:file-system-error)
      (fail (tuatara.io::terminated-octets (to-octets cut)) 'tuatara.io:file-system-error)
      (is string= "kept" (file-text there)))))

;; a program given a stream to read runs: the Lisp copies the stream to a file mkstemp names, and hands the
;; system that name with the null (NUL) that ends it, which is no name holding a null
(define-test (visiting-and-saving program-reading-a-stream-runs)
  (is string= "hello"
      (with-input-from-string (in "hello")
        (with-output-to-string (out)
          (sb-ext:run-program "/bin/cat" '() :input in :output out)))))

;; a file examined makes as much garbage whatever its name's length
(define-test (visiting-and-saving path-stamp-garbage-flat)
  (with-test-directory (dir)
    (flet ((octets (length)
             ;; directories not there, so that the long name is no error but a file not found
             (let ((path (with-output-to-string (out)
                           (format out "~amissing/" (namestring dir))
                           (dotimes (i (floor length 2)) (write-string "x/" out)))))
               (tuatara.io:path-stamp path :failure nil)
               (nth-value 2 (tuatara.bench::measuring (dotimes (i 100) (tuatara.io:path-stamp path :failure nil)))))))
      (let ((short (octets 8)) (long (octets 3000)))
        (true (< (/ (- long short) 100) 64) "~,1f octets each for 8 characters, ~,1f for 3000"
              (/ short 100) (/ long 100))))))

;; a socket path refused before it is tried leaves no descriptor open
(define-test (visiting-and-saving refused-socket-path-closed)
  (flet ((open-count () (length (tuatara.io:directory-entries "/proc/self/fd/"))))
    (let ((before (open-count))
          (long (format nil "/tmp/~a" (make-string 200 :initial-element #\x))))
      (dotimes (i 20) (ignore-errors (tuatara.io::connect-to long)))
      (is = before (open-count)))))

(define-test (visiting-and-saving parent-and-name-parted-alike)
  ;; a path's directory and its own name are parted one way, whether a change is
  ;; made by its directory's descriptor or the two are only named
  (with-test-directory (dir)
    (let ((top (string-right-trim "/" (namestring dir))))
      (dolist (path (list (concatenate 'string top "/x.txt") (concatenate 'string top "/sub/")))
        (let ((given nil))
          (ensure-directories-exist (concatenate 'string top "/sub/"))
          (tuatara.io::call-with-parent path
                                        (lambda (fd name)
                                          (declare (ignore fd))
                                          (setf given (tuatara.text:octets-string name))))
          (is string= (nth-value 1 (tuatara.io:path-directory-and-name (string-right-trim "/" path))) given)))
      (fail (tuatara.io::call-with-parent (concatenate 'string top "/..") (lambda (fd name) (list fd name)))))))

;;; Saving only what changed, in place, where blocks are not shared

(defparameter *long-lines-text* (format nil "~{line ~6d~%~}" (loop for i below 250000 collect i))
  "A text of 3,000,000 octets for the tests of saving in place.")

(defmacro without-shared-blocks (&body body)
  "Run BODY as on a file system that cannot share blocks between files (ext4),
large files mapped from 1,024 octets on, with saving in place turned on."
  `(let ((tuatara.io::*block-sharing-file-systems* '())
         (tuatara.io:*memory-read-limit* 1024)
         (tuatara-user:*ext4-save-in-place* t))
     ,@body))

(defun journal-there-p (path)
  "True when the journal of a save in place of PATH is beside it."
  (and (tuatara.io:path-stamp (tuatara.io::journal-path path) :follow nil) t))

(defun edit-far-apart (buffer)
  "Change BUFFER's text in two places far apart: a line replaced, the same
length, and a line inserted near the end. Returns the text it has then."
  (let ((size (tuatara.buffer:buffer-size buffer)))
    (tuatara.buffer:buffer-replace buffer 120000 120012 "CHANGED LINE")
    (tuatara.buffer:buffer-insert buffer (- size 2000) (format nil "inserted line~%"))
    (tuatara.buffer:buffer-string buffer)))

(define-test (visiting-and-saving saved-in-place-where-blocks-are-not-shared)
  (with-test-directory (dir :in-cache t)
    (without-shared-blocks
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
        (with-visited (b path)
          (is eq :leased (tuatara.io:file-isolation b))
          (let ((new (edit-far-apart b)))
            (save-buffer-file b)
            ;; the same file, only the changes written; the buffer still reads it, leased again
            (is = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
            (is string= new (file-text path))
            (is string= new (tuatara.buffer:buffer-string b))
            (false (tuatara.buffer:buffer-modified-p b))
            (is eq nil (tuatara.io:check-file b))
            (tuatara.io:finish-leases)
            (is eq :leased (tuatara.io:file-isolation b))
            (is eq :held (tuatara.io::lease-status (tuatara.io::buffer-lease b)))
            ;; the history reads what the file held before, kept in the journal's octets
            (tuatara.buffer:buffer-undo b)
            (tuatara.buffer:buffer-undo b)
            (is string= *long-lines-text* (tuatara.buffer:buffer-string b))
            (tuatara.buffer:buffer-redo b)
            (tuatara.buffer:buffer-redo b)
            (is string= new (tuatara.buffer:buffer-string b))
            ;; another program about to write the file waits for a copy of what the text reads
            (write-from-another-program path "theirs")
            (is string= new (tuatara.buffer:buffer-string b))
            (tuatara.buffer:buffer-undo b)
            (tuatara.buffer:buffer-undo b)
            (is string= *long-lines-text* (tuatara.buffer:buffer-string b))))
        (tuatara.io:finish-leases)
        ;; a change at the start costs a whole file either way: a new file, renamed over
        (put-file path *long-lines-text*)
        (let ((inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
          (with-visited (b path)
            (tuatara.buffer:buffer-insert b 0 "first ")
            (save-buffer-file b)
            (isnt = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
            (is string= (concatenate 'string "first " *long-lines-text*) (file-text path))))
        ;; where blocks are shared, a new file as before (a file system that really shares them)
        (put-file path *long-lines-text*)
        (let ((inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
              (tuatara.io::*block-sharing-file-systems* (list (directory-magic dir))))
          (when (tuatara.io::shares-blocks-p dir)
            (with-visited (b path)
              (let ((new (edit-far-apart b)))
                (save-buffer-file b)
                (isnt = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
                (is string= new (file-text path))))))
        (tuatara.io:finish-leases)
        ;; in the background as well, where the save's own thread sees no shared blocks
        (put-file path *long-lines-text*)
        (let ((inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
              (shared (sb-ext:symbol-global-value 'tuatara.io::*block-sharing-file-systems*))
              (in-place (sb-ext:symbol-global-value 'tuatara-user:*ext4-save-in-place*)))
          (setf (sb-ext:symbol-global-value 'tuatara.io::*block-sharing-file-systems*) '()
                (sb-ext:symbol-global-value 'tuatara-user:*ext4-save-in-place*) t)
          (unwind-protect
               (with-visited (b path)
                 (let* ((new (edit-far-apart b))
                        (job (tuatara.io:start-save b)))
                   (sb-thread:join-thread (tuatara.io:save-job-thread job) :default nil)
                   (tuatara.io:finish-saves)
                   (is eq :done (tuatara.io:save-job-status job))
                   (is = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
                   (is string= new (file-text path))
                   (false (tuatara.buffer:buffer-modified-p b))))
            (setf (sb-ext:symbol-global-value 'tuatara.io::*block-sharing-file-systems*) shared
                  (sb-ext:symbol-global-value 'tuatara-user:*ext4-save-in-place*) in-place)))
        (tuatara.io:finish-leases)
        (is equal '("big.txt") (directory-names dir))))))

;; a file system of a kind that can share blocks may not (an XFS made without reflink):
;; it is tried, once, and there a save writes only the changes as on ext4
(define-test (visiting-and-saving saved-in-place-where-cloning-is-refused)
  (with-test-directory (dir)
    (let ((tuatara.io::*block-sharing-file-systems* (list (directory-magic dir)))
          (tuatara.io::*block-sharing-devices* (make-hash-table :synchronized t))
          (tuatara.io:*memory-read-limit* 1024)
          (tuatara-user:*ext4-save-in-place* t)
          (tries 0))
      (sb-int:encapsulate 'tuatara.io:clone-fd 'refused
                          (lambda (function source dest)
                            (declare (ignore function source dest))
                            (incf tries)
                            nil))
      (unwind-protect
           (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
                  (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
             (false (tuatara.io::shares-blocks-p dir))
             (is = 1 tries)
             (is equal (tuatara.io:cache-directory) (tuatara.io:scratch-directory path))
             (with-visited (b path)
               (let ((new (edit-far-apart b)))
                 (save-buffer-file b)
                 (is = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
                 (is string= new (file-text path))))
             (tuatara.io:finish-leases)
             ;; the answer is kept for the file system, and the try left nothing behind
             (is = 1 tries)
             (is equal '("big.txt") (directory-names dir)))
        (sb-int:unencapsulate 'tuatara.io:clone-fd 'refused)))))

(define-test (visiting-and-saving saved-whole-unless-saving-in-place-is-on)
  ;; saving in place is turned on in the init file: as standard, a save is a new file put in place
  (with-test-directory (dir)
    (let ((tuatara.io::*block-sharing-file-systems* '())
          (tuatara.io:*memory-read-limit* 1024))
      (false tuatara-user:*ext4-save-in-place*)
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
        (with-visited (b path)
          (let ((new (edit-far-apart b)))
            (save-buffer-file b)
            (isnt = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
            (is string= new (file-text path))
            (is string= new (tuatara.buffer:buffer-string b))))
        (tuatara.io:finish-leases)
        (is equal '("big.txt") (directory-names dir))))))

(defparameter *saving-steps*
  '(:journal-written :journal-flushed :journal-named :directory-flushed :text-moved :writing
    :file-written :file-flushed :journal-removed :directory-flushed)
  "The steps of a save in place, in order, each :WRITING step but the first left out.")

(defun steps-of-a-save (path &optional stop)
  "Visit PATH, edit it far apart and save it in place, noting each step the
save reaches, until STOP, a number, of them have been reached: the save is
then cut short there, as by a crash. Returns the steps and the text saved."
  (let ((steps '()) (new nil))
    (with-visited (b path)
      (setf new (edit-far-apart b))
      (let ((tuatara.io::*saving-step* (lambda (step)
                                         (push step steps)
                                         (when (and stop (= stop (length steps)))
                                           (throw 'crash nil)))))
        (catch 'crash
          (save-buffer-file b))))
    (tuatara.io:finish-leases)
    (values (nreverse steps) new)))

(define-test (visiting-and-saving in-place-saves-flush-in-order)
  ;; nothing is written into the file before its journal and the journal's name are on disk,
  ;; and the journal goes only once the file is
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*)))
        (is equal *saving-steps* (loop for (step . rest) on (steps-of-a-save path)
                                       unless (and (eq step :writing) (eq (first rest) :writing)) collect step))
        (false (journal-there-p path))))))

(define-test (visiting-and-saving in-place-save-cut-short-at-every-step)
  ;; a crash at any step leaves a file that the next visit makes the old one or the new
  ;; one, never a mix; from the journal's name to its removal, a journal is there
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (all (steps-of-a-save path))
             (mixed 0))
        (true (> (count :writing all) 1))
        (loop for stop from 1 to (length all)
              do (put-file path *long-lines-text*)
                 (multiple-value-bind (steps new) (steps-of-a-save path stop)
                   (is equal (subseq all 0 stop) steps)
                   (let ((on-disk (file-text path)))
                     (unless (or (string= on-disk *long-lines-text*) (string= on-disk new))
                       (incf mixed)))
                   (is eq (and (member :journal-named steps) (not (member :journal-removed steps)) t)
                       (journal-there-p path))
                   ;; the next visit puts the old file back where a journal says so
                   (with-visited (b path)
                     (true (or (string= *long-lines-text* (tuatara.buffer:buffer-string b))
                               (string= new (tuatara.buffer:buffer-string b))))
                     (is string= (tuatara.buffer:buffer-string b) (file-text path)))
                   (tuatara.io:finish-leases)
                   (false (journal-there-p path))
                   (is equal '("big.txt") (directory-names dir))))
        ;; cut short while the file was written, it was left mixed, for the journal to mend
        (true (plusp mixed))))))

(define-test (visiting-and-saving in-place-save-failing-or-stopped-puts-the-file-back)
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*)))
        ;; a failure while the file is written: the old file back at once, and said
        (with-visited (b path)
          (let ((new (edit-far-apart b)))
            (let ((tuatara.io::*saving-step* (lambda (step)
                                               (when (eq step :file-written)
                                                 (error "The disk is full.")))))
              (fail (save-buffer-file b)))
            (is string= *long-lines-text* (file-text path))
            (false (journal-there-p path))
            (true (tuatara.buffer:buffer-modified-p b))
            (is string= new (tuatara.buffer:buffer-string b))
            ;; and a second try saves it
            (save-buffer-file b)
            (is string= new (file-text path))))
        (tuatara.io:finish-leases)
        ;; stopped while the file is written: as it was
        (put-file path *long-lines-text*)
        (with-visited (b path)
          (edit-far-apart b)
          (let* ((cancel (list nil))
                 (tuatara.io::*saving-step* (lambda (step) (when (eq step :text-moved) (setf (car cancel) t)))))
            (is eq :stopped
                (tuatara.io:write-text-file (tuatara.text:version-rope (tuatara.buffer:buffer-version b)) path
                                            :mappings (tuatara.io::protected-mappings b) :cancel cancel)))
          (is string= *long-lines-text* (file-text path))
          (false (journal-there-p path)))
        (tuatara.io:finish-leases)
        (is equal '("big.txt") (directory-names dir))))))

(define-test (visiting-and-saving save-cut-short-left-alone-on-a-safe-visit)
  ;; a file opened safely is never written: a journal beside it is said, not used
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*)))
        (with-visited (b path)
          (edit-far-apart b)
          (let ((tuatara.io::*saving-step* (lambda (step) (when (eq step :file-written) (throw 'crash nil)))))
            (catch 'crash (save-buffer-file b))))
        (tuatara.io:finish-leases)
        (let ((mixed (file-text path)))
          (true (journal-there-p path))
          (let ((b (tuatara.io:visit-file path :safe t)))
            (unwind-protect (is string= mixed (tuatara.buffer:buffer-string b))
              (tuatara.buffer:kill-buffer b)))
          (is string= mixed (file-text path))
          (true (journal-there-p path)))
        ;; opened as usual, it is put back
        (with-visited (b path)
          (is string= *long-lines-text* (tuatara.buffer:buffer-string b)))
        (tuatara.io:finish-leases)
        (false (journal-there-p path))))))

(defun cut-short-save (buffer)
  "Save BUFFER in place, cut short once the file is written but before it is
flushed, as by a crash: the file is then part old and part new, its journal
beside it."
  (let ((tuatara.io::*saving-step* (lambda (step) (when (eq step :file-written) (throw 'crash nil)))))
    (catch 'crash (save-buffer-file buffer))))

(define-test (visiting-and-saving save-cut-short-put-back-with-saving-in-place-off)
  ;; a journal left while saving in place was on is used when it is off again: by a visit, a revert and a save
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*)))
        ;; visited
        (with-visited (b path)
          (edit-far-apart b)
          (cut-short-save b))
        (tuatara.io:finish-leases)
        (true (journal-there-p path))
        (let ((tuatara-user:*ext4-save-in-place* nil))
          (with-visited (b path)
            (is string= *long-lines-text* (tuatara.buffer:buffer-string b))))
        (tuatara.io:finish-leases)
        (false (journal-there-p path))
        (is string= *long-lines-text* (file-text path))
        ;; reverted
        (with-visited (b path)
          (edit-far-apart b)
          (cut-short-save b)
          (true (journal-there-p path))
          (let ((tuatara-user:*ext4-save-in-place* nil))
            (tuatara.io:revert-buffer-file b))
          (is string= *long-lines-text* (tuatara.buffer:buffer-string b))
          (false (journal-there-p path))
          (is string= *long-lines-text* (file-text path)))
        (tuatara.io:finish-leases)
        ;; saved: the old file put back, then the new one written whole beside it and put in its place
        (with-visited (b path)
          (let ((new (edit-far-apart b)))
            (cut-short-save b)
            (true (journal-there-p path))
            (let ((tuatara-user:*ext4-save-in-place* nil)
                  (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
              (save-buffer-file b)
              (isnt = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path))))
            (false (journal-there-p path))
            (is string= new (file-text path))
            (false (tuatara.buffer:buffer-modified-p b))))
        (tuatara.io:finish-leases)
        (is equal '("big.txt") (directory-names dir))))))

(defun cut-short-file (path)
  "Make the file at PATH hold *LONG-LINES-TEXT*, then visit it, edit it far
apart and save it in place cut short (CUT-SHORT-SAVE), as by a crash: the
file is left part old and part new, its journal beside it."
  (put-file path *long-lines-text*)
  (with-visited (b path)
    (edit-far-apart b)
    (cut-short-save b))
  (tuatara.io:finish-leases)
  (true (journal-there-p path))
  (file-text path))

(defun visited-text (path)
  "The text a visit of PATH shows, the buffer killed after."
  (with-visited (b path)
    (prog1 (tuatara.buffer:buffer-string b) (tuatara.io:finish-leases))))

(define-test (visiting-and-saving cut-short-save-put-back-in-the-background)
  ;; putting a file back is a job of its own thread, which the visit waits for
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir))
            (seen '()))
        (cut-short-file path)
        (setf (sb-ext:symbol-global-value 'tuatara.io::*saving-step*)
              (lambda (step)
                (when (eq step :journal-removed)
                  (push (list sb-thread:*current-thread*
                              (and tuatara.runtime:*job* (tuatara.runtime:job-description tuatara.runtime:*job*)))
                        seen))))
        (unwind-protect (is string= *long-lines-text* (visited-text path))
          (setf (sb-ext:symbol-global-value 'tuatara.io::*saving-step*) nil))
        (is = 1 (length seen))
        (isnt eq sb-thread:*current-thread* (first (first seen)))
        (true (search "Putting back" (or (second (first seen)) "")))
        (false (find-if (lambda (job) (typep job 'tuatara.io::recovery)) tuatara.runtime:*jobs*))))))

(define-test (visiting-and-saving journal-not-a-plain-file-left-alone)
  ;; a named pipe in the journal's place is never waited on, never used, and the file is not saved past it
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*)))
        (sb-posix:mkfifo (tuatara.io::journal-path (namestring path)) #o600)
        (let ((thread (sb-thread:make-thread
                       (lambda ()
                         (with-visited (b path)
                           (list (tuatara.buffer:buffer-string b)
                                 (progn (edit-far-apart b)
                                        (handler-case (progn (save-buffer-file b) :saved)
                                          (tuatara.io:file-system-error () :refused)))))))))
          (is equal (list *long-lines-text* :refused) (sb-thread:join-thread thread :timeout 30 :default :hung)))
        (tuatara.io:finish-leases)
        (true (journal-there-p path))
        (is string= *long-lines-text* (file-text path))))))

(define-test (visiting-and-saving journal-of-another-user-left-alone)
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (merge-pathnames "big.txt" dir))
             (mixed (cut-short-file path)))
        ;; the putting back is a job of its own thread
        (setf (sb-ext:symbol-global-value 'tuatara.io::*journal-owner*) (1+ (sb-posix:geteuid)))
        (unwind-protect
             (progn (is string= mixed (visited-text path))
                    (is string= mixed (file-text path))
                    (true (journal-there-p path)))
          (setf (sb-ext:symbol-global-value 'tuatara.io::*journal-owner*) nil))
        ;; the journal and the file this user's: put back
        (is string= *long-lines-text* (visited-text path))
        (false (journal-there-p path))))))

(define-test (visiting-and-saving journal-left-alone-once-the-file-is-written-again)
  ;; another program wrote the file after the save was cut short: its writing is kept, the journal left
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir)))
        (cut-short-file path)
        (write-from-another-program path "theirs")
        (is string= "theirs" (visited-text path))
        (is string= "theirs" (file-text path))
        (true (journal-there-p path))
        ;; the same length, a day later
        (delete-file (tuatara.io::journal-path (namestring path)))
        (let ((same (make-string (length (cut-short-file path)) :initial-element #\x)))
          (with-open-file (out path :direction :output :if-exists :overwrite)
            (write-string same out))
          (let ((later (+ (sb-posix:time) 86400)))
            (sb-posix:utimes (namestring path) later later))
          (is string= same (visited-text path))
          (is string= same (file-text path))
          (true (journal-there-p path)))))))

(define-test (visiting-and-saving journal-of-a-file-gone-left-alone)
  ;; a new file under the name, even one the system gave the old one's inode number, is not the journal's
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (merge-pathnames "big.txt" dir))
             (journal (tuatara.io::journal-path (namestring path))))
        (cut-short-file path)
        (delete-file path)
        (put-file path *lines-text*)
        (let ((fd (sb-posix:open (namestring path) sb-posix:o-rdonly)))
          (unwind-protect (true (tuatara.io::fd-birth-time fd))
            (sb-posix:close fd)))
        (let* ((octets (alexandria:read-file-into-byte-vector journal))
               (header (sb-ext:octets-to-string octets :end 4096 :external-format :latin-1))
               (stamp (tuatara.io:path-stamp path))
               (old (subseq header (search "file " header) (position #\Newline header :start (search "file " header))))
               (new (format nil "file ~d ~d" (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)))
               (changed (sb-ext:string-to-octets (concatenate 'string (subseq header 0 (search old header)) new
                                                              (subseq header (+ (search old header) (length old))))
                                                 :external-format :latin-1)))
          (with-open-file (out journal :direction :output :if-exists :overwrite :element-type '(unsigned-byte 8))
            (write-sequence changed out)))
        (is string= *lines-text* (visited-text path))
        (is string= *lines-text* (file-text path))
        (true (journal-there-p path))))))

(define-test (visiting-and-saving not-saved-while-a-journal-stays)
  ;; a journal that cannot be used stops a save: the file keeps what it has until the journal is removed
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir)))
        (cut-short-file path)
        (write-from-another-program path "theirs")
        (with-visited (b path)
          (tuatara.buffer:buffer-insert b 0 "mine, ")
          (dolist (tuatara-user:*ext4-save-in-place* '(t nil))
            (fail (save-buffer-file b) 'tuatara.io:file-system-error)
            (is string= "theirs" (file-text path))
            (true (journal-there-p path)))
          (delete-file (tuatara.io::journal-path (namestring path)))
          (save-buffer-file b)
          (is string= "mine, theirs" (file-text path)))
        (tuatara.io:finish-leases)))))

(defun hold-journal (path)
  "Have another process hold the lock on the journal of PATH, as a save going
on or a putting back does, until it is ended; returns that process once the
lock is held."
  (let* ((journal (tuatara.io::journal-path (namestring path)))
         (holder (sb-ext:run-program "/bin/sh" (list "-c" "exec 9<\"$1\" && flock 9 && exec sleep 60" "sh" journal)
                                     :wait nil)))
    ;; held once a lock of this process's own is refused
    (loop repeat 1000
          while (let ((fd (sb-posix:open journal sb-posix:o-rdonly)))
                  (unwind-protect (tuatara.runtime:lock-fd fd) (sb-posix:close fd)))
          do (sleep 0.01))
    holder))

(defun end-holder (holder)
  "End HOLDER, from HOLD-JOURNAL, letting the journal go."
  (sb-ext:process-kill holder 15)
  (sb-ext:process-wait holder))

(define-test (visiting-and-saving journal-in-use-waited-for-or-refused)
  ;; a journal another save or putting back holds: the file is never opened meanwhile; once it is let go,
  ;; the visit goes on, and while it is held too long the visit is refused, the journal not to be removed
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir)))
        (cut-short-file path)
        (let ((holder (hold-journal path)))
          (unwind-protect
               (with-global (tuatara.io::*journal-busy-wait* 1)
                 (let ((refusal (handler-case (progn (visited-text path) nil)
                                  (tuatara.io::journal-busy (e) e))))
                   (true refusal)
                   (when refusal
                     (let ((words (princ-to-string refusal)))
                       (true (search "try again shortly" words) "~a" words)
                       (false (search "remove" words) "~a" words))))
                 (false (tuatara.io:buffer-for-file path))
                 (true (journal-there-p path)))
            (end-holder holder)))
        ;; let go while the visit waits: put back then
        (let ((holder (hold-journal path)))
          (with-global (tuatara.io::*journal-busy-wait* 30)
            (sb-thread:make-thread (lambda () (sleep 1) (end-holder holder)))
            (is string= *long-lines-text* (visited-text path))))
        (false (journal-there-p path))))))

(defun call-with-locks-as (lock function)
  "Call FUNCTION while each lock is taken by LOCK, a function of what takes it otherwise and its arguments."
  (sb-int:encapsulate 'tuatara.runtime:lock-fd 'as-elsewhere lock)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'tuatara.runtime:lock-fd 'as-elsewhere)))

(defun lock-as-nfs (function fd &rest arguments &key shared &allow-other-keys)
  "Take the lock on FD by FUNCTION as a network file system gives it: one held alone only to a descriptor open for
writing, a shared one only to one open for reading."
  (let ((access (logand 3 (sb-posix:fcntl fd sb-posix:f-getfl))))
    (when (= access (if shared sb-posix:o-wronly sb-posix:o-rdonly))
      (error "Cannot lock file descriptor ~d: Bad file descriptor" fd))
    (apply function fd arguments)))

(define-test (visiting-and-saving journal-put-back-on-a-network-file-system)
  ;; the lock on a journal is given there only to a descriptor open for writing: a save cut short is still put back
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir)))
        (cut-short-file path)
        (call-with-locks-as #'lock-as-nfs
                            (lambda () (is string= *long-lines-text* (visited-text path))))
        (false (journal-there-p path))))))

(define-test (visiting-and-saving journal-left-alone-after-its-last-mark)
  ;; a change to the file seconds after the save last marked its journal is another program's
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (merge-pathnames "big.txt" dir))
             (journal (tuatara.io::journal-path (namestring path)))
             (same (make-string (length (cut-short-file path)) :initial-element #\x))
             (told '()))
        (with-open-file (out path :direction :output :if-exists :overwrite)
          (write-string same out))
        (let ((later (+ 10 (floor (tuatara.io:stamp-mtime (tuatara.io:path-stamp journal)) 1000000000))))
          (sb-posix:utimes (namestring path) later later))
        (with-global (tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-say-writing
                                                                  (lambda (words) (push words told))))
          (is string= same (visited-text path)))
        (true (find-if (lambda (words) (search "changed or replaced since" words)) told) "~s" told)
        (is string= same (file-text path))
        (true (journal-there-p path))))))

(defun journal-notes ()
  "The names of the notes of saves in place begun here, in journals/ in the
state directory, sorted."
  (let ((directory (merge-pathnames "journals/" (tuatara.io:state-directory))))
    (sort (mapcar #'file-namestring (uiop:directory-files directory)) #'string<)))

(defun visited-text-told (path)
  "The text a visit of PATH shows, as VISITED-TEXT, and the list of what was
said of writing meanwhile."
  (let ((told '()))
    (with-global (tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-say-writing
                                                              (lambda (words) (push words told))))
      (values (visited-text path) told))))

(define-test (visiting-and-saving journal-kept-after-put-back-said-so)
  ;; a file put back whose journal then cannot be removed is said to be put back, never part saved
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir)))
        (cut-short-file path)
        (sb-int:encapsulate 'tuatara.io::remove-journal 'refused
                            (lambda (original directory target)
                              (declare (ignore original directory))
                              (tuatara.io::fail "remove the journal of" target sb-posix:eacces)))
        (multiple-value-bind (text told) (unwind-protect (visited-text-told path)
                                           (sb-int:unencapsulate 'tuatara.io::remove-journal 'refused))
          (is string= *long-lines-text* text)
          (is string= *long-lines-text* (file-text path))
          (false (find-if (lambda (words) (search "part saved" words)) told) "~s" told)
          (true (find-if (lambda (words) (search "journal could not be removed" words)) told) "~s" told))
        (true (journal-there-p path))))))

(define-test (visiting-and-saving journal-not-begun-here-left-alone)
  ;; a journal that fits the file in every other way but that no save begun here made is never used
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (merge-pathnames "big.txt" dir))
             (notes (journal-notes))
             (mixed (cut-short-file path))
             (stamp (tuatara.io:path-stamp path)))
        (dolist (note (set-difference (journal-notes) notes :test #'string=))
          (delete-file (merge-pathnames (concatenate 'string "journals/" note) (tuatara.io:state-directory))))
        (multiple-value-bind (text told) (visited-text-told path)
          (is string= mixed text)
          (true (find-if (lambda (words) (search "no save begun here" words)) told) "~s" told))
        (is string= mixed (file-text path))
        (is = (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-mtime (tuatara.io:path-stamp path)))
        (true (journal-there-p path))))))

(define-test (visiting-and-saving journal-put-beside-a-file-left-alone)
  ;; a journal made for a file by whoever made its drive, naming its own stamp, is never used
  (with-test-directory (dir)
    (let* ((path (put-file (merge-pathnames "statement.txt" dir) "Paid in full on 3 March.          "))
           (journal (tuatara.io::journal-path (namestring path)))
           (kept "Nothing has been paid, see below. ")
           (stamp (tuatara.io:path-stamp path))
           (born (let ((fd (sb-posix:open (namestring path) sb-posix:o-rdonly)))
                   (unwind-protect (tuatara.io::fd-birth-time fd) (sb-posix:close fd))))
           (header (tuatara.io::journal-header stamp born 0 (tuatara.io:stamp-size stamp)
                                               (list (cons 0 (length kept))) 4096 "ABC")))
      (with-open-file (out journal :direction :output :element-type '(unsigned-byte 8))
        (write-sequence header out)
        (loop repeat (- 4096 (length header)) do (write-byte 32 out))
        (write-sequence (sb-ext:string-to-octets kept) out))
      (multiple-value-bind (text told) (visited-text-told path)
        (is string= "Paid in full on 3 March.          " text)
        (true (find-if (lambda (words) (search "no save begun here" words)) told) "~s" told))
      (is string= "Paid in full on 3 March.          " (file-text path))
      (is = (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-mtime (tuatara.io:path-stamp path)))
      (true (journal-there-p path)))))

(define-test (visiting-and-saving journal-of-no-save-here-says-no-save)
  ;; a journal beside a file that no save begun here is known to have made is never said to be of a save cut
  ;; short, read or not
  (with-test-directory (dir)
    (let* ((path (put-file (merge-pathnames "minutes.txt" dir) "Agreed.            "))
           (journal (tuatara.io::journal-path (namestring path))))
      (alexandria:write-string-into-file "not a journal at all" journal)
      (multiple-value-bind (text told) (visited-text-told path)
        (is string= "Agreed.            " text)
        (true (find-if (lambda (words) (search "has a journal beside it" words)) told) "~s" told)
        (false (find-if (lambda (words) (search "cut short" words)) told) "~s" told))
      (true (journal-there-p path)))))

(define-test (visiting-and-saving journal-note-goes-with-its-journal)
  ;; a save in place notes itself in the state directory while its journal may be beside the file
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (merge-pathnames "big.txt" dir))
             (notes (journal-notes)))
        (cut-short-file path)
        (is = (1+ (length notes)) (length (journal-notes)))
        (is string= *long-lines-text* (visited-text path))
        (false (journal-there-p path))
        (is equal notes (journal-notes))
        (put-file path *long-lines-text*)
        (with-visited (b path)
          (let ((new (edit-far-apart b)))
            (save-buffer-file b)
            (is string= new (file-text path))))
        (tuatara.io:finish-leases)
        (is equal notes (journal-notes))))))

(define-test (visiting-and-saving journal-used-under-another-device-number)
  ;; a save cut short on a drive that has another device number when it is plugged in again: put back as before
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (merge-pathnames "big.txt" dir)))
        (flet ((elsewhere (stamp)
                 (let ((moved (copy-structure stamp)))
                   (setf (slot-value moved 'tuatara.io::dev) (1+ (tuatara.io:stamp-dev stamp)))
                   moved)))
          ;; the save sees another number than the visit after it
          (sb-int:encapsulate 'tuatara.io::journal-header 'moved
                              (lambda (function existing &rest more) (apply function (elsewhere existing) more)))
          (sb-int:encapsulate 'tuatara.io::record-journal-token 'moved
                              (lambda (function real existing) (funcall function real (elsewhere existing))))
          (unwind-protect (cut-short-file path)
            (sb-int:unencapsulate 'tuatara.io::journal-header 'moved)
            (sb-int:unencapsulate 'tuatara.io::record-journal-token 'moved)))
        (is string= *long-lines-text* (visited-text path))
        (false (journal-there-p path)))))
  ;; where the file system keeps no birth time, the device is asked too
  (let* ((stamp (tuatara.io:path-stamp "/")) (time (tuatara.io:stamp-mtime stamp)) (size (tuatara.io:stamp-size stamp)))
    (flet ((fits (dev born)
             (tuatara.io::journal-fits-p (list :made time :dev dev :ino (tuatara.io:stamp-ino stamp) :born born
                                               :size size :new size :mtime time)
                                         (tuatara.io:make-stamp 0 0 0 time 1 0 0 0) stamp (and (plusp born) born))))
      (true (fits (tuatara.io:stamp-dev stamp) 0))
      (false (fits (1+ (tuatara.io:stamp-dev stamp)) 0))
      (true (fits (1+ (tuatara.io:stamp-dev stamp)) 7)))))

(define-test (visiting-and-saving journal-made-at-no-time-not-fitting)
  ;; a header with no time it was made, or one after the journal's last mark, is no save's
  (let* ((stamp (tuatara.io:path-stamp "/"))
         (second 1000000000)
         (header (list :dev (tuatara.io:stamp-dev stamp) :ino (tuatara.io:stamp-ino stamp) :born 0
                       :size (tuatara.io:stamp-size stamp) :new (tuatara.io:stamp-size stamp)
                       :mtime (tuatara.io:stamp-mtime stamp))))
    (flet ((fits (made marked)
             (tuatara.io::journal-fits-p (list* :made made header)
                                         (tuatara.io:make-stamp 0 0 0 marked 1 0 0 0) stamp 0)))
      (true (fits (tuatara.io:stamp-mtime stamp) (+ (tuatara.io:stamp-mtime stamp) second)))
      (false (fits 0 (tuatara.io:stamp-mtime stamp)))
      (false (fits (+ (tuatara.io:stamp-mtime stamp) (* 5 second)) (tuatara.io:stamp-mtime stamp))))))

(define-test (visiting-and-saving journal-damaged-header-not-read)
  ;; numbers past a file offset, octets begun inside the header or past the journal's end, ranges out of
  ;; order: not read, and said to be damaged, never a Lisp error when the file is put back
  (with-test-directory (dir)
    (flet ((header-read (data size ranges &key (length (+ data 8192)))
             (let ((path (namestring (merge-pathnames "journal" dir))))
               (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
                 (write-sequence
                  (tuatara.text:string-octets
                   (format nil "~a ~d~%data ~d~%token AB12~%file 1 2~%born 0~%made 5~%size ~d~%new ~d~%time 7~%~
                                ~:{range ~d ~d~%~}end~%"
                           tuatara.io::*journal-heading* tuatara.io::+journal-version+ data size size ranges))
                   out)
                 (file-position out (1- length))
                 (write-byte 0 out))
               (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                 (unwind-protect
                      (list (and (tuatara.io::read-journal-header fd path) t) (tuatara.io::journal-unread-why fd path))
                   (sb-posix:close fd))))))
      (true (first (header-read 4096 8192 '((0 4096) (4096 8192)))))
      (is equal '(nil "it is damaged") (header-read 4096 (expt 10 25) '((0 4096))))
      (is equal '(nil "it is damaged") (header-read (expt 10 20) 8192 '((0 4096)) :length 8192))
      (is equal '(nil "it is damaged") (header-read 16 8192 '((0 4096))))
      (is equal '(nil "it is damaged") (header-read 4096 8192 '((0 4096) (4096 8192)) :length 8192))
      (is equal '(nil "it is damaged") (header-read 4096 8192 '((4096 8192) (0 4096))))
      (is equal '(nil "it is damaged") (header-read 4096 8192 '((0 12288)))))))

(define-test (visiting-and-saving journal-marks-with-no-thread)
  ;; with no thread to be had the journal is marked once, and stopping the marks is no error
  (with-test-directory (dir)
    (let* ((path (namestring (put-file (merge-pathnames "journal" dir) "x")))
           (fd (sb-posix:open path sb-posix:o-wronly)))
      (sb-posix:utimes path 1000 1000)
      (unwind-protect
           (with-functions-replaced ((tuatara.runtime:make-guarded-thread (constantly nil)))
             (let ((stop (tuatara.io::start-heartbeat fd path)))
               (true (> (sb-posix:stat-mtime (sb-posix:stat path)) 1000))
               (false (funcall stop))))
        (sb-posix:close fd)))))

(define-test (visiting-and-saving journal-marked-while-the-save-writes)
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (journal (tuatara.io::journal-path (namestring path)))
             (marked nil) (slept nil))
        (with-visited (b path)
          (edit-far-apart b)
          (let ((tuatara.io::*saving-step*
                  (lambda (step)
                    (case step
                      (:writing (unless slept (setf slept t) (sleep 2.5)))
                      (:file-written
                       (let ((fd (sb-posix:open journal sb-posix:o-rdonly)))
                         (unwind-protect
                              (setf marked (- (tuatara.io:stamp-mtime (tuatara.io:fd-stamp fd journal))
                                              (getf (tuatara.io::read-journal-header fd journal) :made)))
                           (sb-posix:close fd))))))))
            (save-buffer-file b)))
        (tuatara.io:finish-leases)
        (true (and marked (> marked 1500000000)) "~a" marked)))))

(define-test (visiting-and-saving saved-whole-where-no-unnamed-file-is-made)
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
             (tuatara.io::*proc-fd-available* nil))
        (with-visited (b path)
          (let ((new (edit-far-apart b)))
            (save-buffer-file b)
            (isnt = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
            (is string= new (file-text path))))
        (tuatara.io:finish-leases)
        (is equal '("big.txt") (directory-names dir))))))

(define-test (visiting-and-saving file-replaced-during-a-save-in-place-untouched)
  ;; another file put in its place while the journal is made is never written into
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (other (put-file (merge-pathnames "other.txt" dir) *long-lines-text*))
             (kept (merge-pathnames "kept.txt" dir)))
        (sb-posix:link (namestring other) (namestring kept))
        (with-visited (b path)
          (edit-far-apart b)
          (let ((tuatara.io::*saving-step* (lambda (step)
                                             (when (eq step :text-moved)
                                               (sb-posix:rename (namestring other) (namestring path))))))
            (handler-case (save-buffer-file b)
              (tuatara.io:file-changed-on-disk () nil))))
        (tuatara.io:finish-leases)
        (is string= *long-lines-text* (file-text kept))
        (false (journal-there-p path))))))

(define-test (visiting-and-saving saved-whole-while-other-text-reads-the-file)
  ;; text read from the file outside the buffer (a mapping of its own) would change under a save in place
  (with-test-directory (dir)
    (without-shared-blocks
      (let* ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*))
             (inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
             (mapping (tuatara.text:map-file (namestring path))))
        (unwind-protect
             (with-visited (b path)
               (let ((new (edit-far-apart b)))
                 (save-buffer-file b)
                 (isnt = inode (tuatara.io:stamp-ino (tuatara.io:path-stamp path)))
                 (is string= new (file-text path))))
          (tuatara.text:close-mapping mapping))
        (tuatara.io:finish-leases)))))

(define-test (visiting-and-saving moved-stretches-not-unmapped-twice)
  ;; stretches moved onto a journal lie within the region mapped whole: only that region is unmapped
  (with-test-directory (dir)
    (without-shared-blocks
      (let ((path (put-file (merge-pathnames "big.txt" dir) *long-lines-text*)))
        (with-visited (b path)
          (edit-far-apart b)
          (save-buffer-file b)
          (let ((regions (car (tuatara.text::mapping-resources (tuatara.buffer:buffer-mapping b)))))
            (true (> (length regions) 1))
            (is = 1 (count-if #'first regions))))
        (tuatara.io:finish-leases)))))

(define-test (visiting-and-saving scratch-copy-closed-when-it-cannot-be-mapped)
  ;; standard input's copy is closed, not left open, when it cannot be mapped
  (with-test-directory (dir)
    (let* ((path (namestring (put-file (merge-pathnames "copy" dir) *lines-text*)))
           (fd (sb-posix:open path sb-posix:o-wronly))
           (tuatara.io:*memory-read-limit* 1024))
      (fail (tuatara.io:scratch-file-text fd (length *lines-text*) "standard input"))
      (isnt equal path (ignore-errors (sb-posix:readlink (format nil "/proc/self/fd/~d" fd)))))))

(define-test (visiting-and-saving size-of-a-path)
  (with-test-directory (dir)
    (let ((file (put-file (merge-pathnames "five.txt" dir) "12345")))
      (is = 5 (tuatara.io:path-size file))
      (is = 0 (tuatara.io:path-size (merge-pathnames "none.txt" dir)))
      (is = 7 (tuatara.io:path-size (merge-pathnames "none.txt" dir) 7)))))

(define-test (visiting-and-saving path-question-starts-again-on-slash)
  ;; a ~/ or a / typed after a directory starts the path again: the line holds just that
  (let ((f (run-keys "C-x C-f C-a C-k ~ / s r c / ~ /" :width 80 :height 12)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Find file"))
    (false (tuatara.frontend.fake:fake-frame-showing f "~/src/~/"))
    (false (tuatara.frontend.fake:fake-frame-showing f "~/~/")))
  (let ((f (run-keys "C-x C-f C-a C-k / e t c / /" :width 80 :height 12)))
    (false (tuatara.frontend.fake:fake-frame-showing f "/etc//"))))

(define-test (visiting-and-saving path-question-deleting-keeps-the-line)
  ;; only what is typed starts the path again: deleting back to a // leaves the line as it is
  (let ((text nil))
    (run-keys (list "C-k C-x C-f C-a C-y C-k"
                    (lambda ()
                      (setf text (copy-seq (tuatara.command:editor-minibuffer-text tuatara.command:*editor*)))))
              :text "/a//" :width 80 :height 12)
    (is string= "/a//" text)))

(define-test (visiting-and-saving failure-words-written-as-given)
  ;; a reading that failed is shown in the words its caller makes of why, names with ~ in them as they are
  (let* ((b (tuatara.buffer:make-buffer "*failed reading*"))
         (job (tuatara.defaults::make-differences-job b "/tmp/a~1" "/tmp/b~2")))
    (unwind-protect
         (progn
           (setf (tuatara.runtime:job-status job) :failed (tuatara.runtime:job-error job) "no room")
           (tuatara.runtime:job-take-in job)
           (let ((text (tuatara.buffer:buffer-string b)))
             (true (search "/tmp/a~1 and /tmp/b~2 could not be compared: " text) "~a" text)))
      (tuatara.buffer:kill-buffer b))))

(define-test (visiting-and-saving opened-without-following-a-link)
  ;; asked not to follow one, a link at the name itself is refused, what it leads to never opened;
  ;; a file there is opened, and a link is followed as before when not asked
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "plain.so" dir)))
          (link (namestring (merge-pathnames "link.so" dir))))
      (alexandria:write-string-into-file "x" file)
      (sb-posix:symlink file link)
      (true (typep (handler-case (tuatara.io:open-for-reading link nil :accept '(:regular) :follow nil)
                     (tuatara.io:file-system-error (e) e))
                   'tuatara.io:file-system-error))
      (dolist (path (list file link))
        (let ((fd (tuatara.io:open-for-reading path nil :accept '(:regular) :follow (string= path link))))
          (true fd)
          (sb-posix:close fd))))))

(define-test (visiting-and-saving descriptor-closed-when-mapping-fails)
  ;; a large file whose clone or copy cannot be mapped leaves no descriptor open
  (with-test-directory (dir)
    (let ((path (namestring (put-file (merge-pathnames "large.txt" dir) (make-string 9000 :initial-element #\a))))
          (tuatara.io::*memory-read-limit* 4096)
          (tuatara.io::*lease-large-files* nil)
          (tuatara.io::*snapshot-large-files* t))
      (flet ((open-count () (length (tuatara.io:directory-entries "/proc/self/fd/"))))
        (sb-int:encapsulate 'tuatara.text:map-fd 'failing
                            (lambda (function &rest arguments)
                              (declare (ignore function arguments))
                              (error "No mapping in this test")))
        (let ((before (open-count)))
          (unwind-protect
               (dotimes (i 10) (ignore-errors (tuatara.io:open-file-text path)))
            (sb-int:unencapsulate 'tuatara.text:map-fd 'failing))
          (true (< (- (open-count) before) 5) "~d more open" (- (open-count) before)))))))

(define-test (visiting-and-saving writable-alike-for-a-new-file)
  ;; a new file whose directory is not there yet may be written, by a visit and once a safe visit ends alike
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "missing/below/new.txt" dir)))
           (b (tuatara.io:visit-file path)))
      (unwind-protect
           (progn
             (false (tuatara.buffer:buffer-read-only-p b) "visited")
             (setf (tuatara.io:safe-visit-p b) t)
             (tuatara.io:end-safe-visit b)
             (false (tuatara.buffer:buffer-read-only-p b) "safe visit ended"))
        (tuatara.buffer:kill-buffer b)))))

(define-test (visiting-and-saving picture-octets-opened-as-usual)
  ;; where pictures are not shown, a picture's octets opened as usual stay its octets, and that alone is said
  (with-test-directory (dir)
    (let ((file (merge-pathnames "photo.png" dir)))
      (alexandria:write-byte-vector-into-file *tiny-png* file)
      (image-forget)
      (multiple-value-bind (f editor) (image-session file "M-x e n d - s a f e - v i s i t RET")
        (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.display:hex-view-p buffer))
          (false (tuatara.io:safe-visit-p buffer))
          (true (tuatara.frontend.fake:fake-frame-showing f "as its octets: pictures are not shown here"))
          (false (tuatara.frontend.fake:fake-frame-showing f "shown as its picture"))
          (tuatara.buffer:kill-buffer buffer)))
      (image-forget))))

(define-test (visiting-and-saving owner-name-failure-not-kept)
  ;; an account's name that could not be looked up (the directory service away) is looked up again
  ;; next time, not kept as having none
  (let ((uid (sb-posix:getuid)) (self sb-thread:*current-thread*))
    (sb-thread:with-mutex (tuatara.io::*owner-names-lock*)
      (remhash (cons :user uid) tuatara.io::*owner-names*))
    (sb-int:encapsulate 'tuatara.io::system-owner-name 'failing
                        (lambda (look kind number)
                          (if (eq sb-thread:*current-thread* self)
                              (values nil nil)
                              (funcall look kind number))))
    (unwind-protect (false (tuatara.io:owner-name uid))
      (sb-int:unencapsulate 'tuatara.io::system-owner-name 'failing))
    (is equal (sb-posix:passwd-name (sb-posix:getpwuid uid)) (tuatara.io:owner-name uid))))

(define-test (visiting-and-saving owner-name-kept-given-while-another-is-looked-up)
  ;; a name known is given at once while the system is slow to say another
  (let* ((uid (sb-posix:getuid)) (asked (sb-thread:make-semaphore)) (go (sb-thread:make-semaphore)) (slow nil))
    (tuatara.io:owner-name uid)
    (sb-int:encapsulate 'tuatara.io::system-owner-name 'slow
                        (lambda (original kind number)
                          (declare (ignore original kind number))
                          (sb-thread:signal-semaphore asked)
                          (sb-thread:wait-on-semaphore go :timeout 60)
                          (values "slow" nil)))
    (unwind-protect
         (progn
           (setf slow (sb-thread:make-thread (lambda () (tuatara.io:owner-name 4294967000)) :name "tuatara test owner"))
           (true (sb-thread:wait-on-semaphore asked :timeout 60))
           (is equal (sb-posix:passwd-name (sb-posix:getpwuid uid))
               (sb-thread:join-thread (sb-thread:make-thread (lambda () (tuatara.io:owner-name uid))
                                                             :name "tuatara test owner known")
                                      :timeout (* 5 (machine-slowdown)) :default :held-up)))
      (sb-thread:signal-semaphore go)
      (when slow (sb-thread:join-thread slow :timeout 60 :default nil))
      (sb-int:unencapsulate 'tuatara.io::system-owner-name 'slow))))

(define-test (visiting-and-saving backup-of-a-pipe-not-held-up)
  ;; a file put aside for a named pipe just before its backup is made: the backup fails at once,
  ;; never waiting in the open for a program to write to the pipe
  (with-test-directory (dir)
    (let ((path (tuatara.io:native (merge-pathnames "file.txt" dir))))
      (put-file path "some text")
      (let ((existing (tuatara.io:path-stamp path)))
        (delete-file path)
        (sb-posix:mkfifo path #o600)
        (let* ((thread (sb-thread:make-thread (lambda ()
                                                (handler-case (progn (tuatara.io::backup-copy path existing) :made)
                                                  ((or tuatara.io:file-system-error tuatara.io:file-changed-on-disk) ()
                                                    :refused)))
                                              :name "tuatara test backup"))
               (outcome (sb-thread:join-thread thread :timeout (* 5 (machine-slowdown)) :default :held-up)))
          (when (eq outcome :held-up)
            ;; a writer comes and goes, so that the open waiting for one returns
            (sb-posix:close (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-nonblock)))
            (sb-thread:join-thread thread :timeout 5 :default nil))
          (is eq :refused outcome))))))

(define-test (visiting-and-saving backup-of-a-swapped-file-refused)
  ;; another file of the same size put at the path just before its backup is made is never
  ;; copied as the backup: the save is refused as changed on disk, and no backup is left
  (with-test-directory (dir)
    (let ((path (tuatara.io:native (merge-pathnames "file.txt" dir)))
          (other (tuatara.io:native (merge-pathnames "other.txt" dir))))
      (put-file path "the old text")
      (let ((existing (tuatara.io:path-stamp path)))
        ;; the old file kept under another name, so that the new one cannot have its inode
        (sb-posix:link path (tuatara.io:native (merge-pathnames "kept.txt" dir)))
        (put-file other "the new text")
        (sb-posix:rename other path)
        (fail (tuatara.io::backup-copy path existing) tuatara.io:file-changed-on-disk)
        (is equal '("file.txt" "kept.txt") (directory-names dir))))))

(define-test (visiting-and-saving examining-mounts-nothing)
  ;; listing a directory and examining a path ask statx never to mount a file system on the way
  (with-test-directory (dir)
    (let ((path (tuatara.io:native (merge-pathnames "file.txt" dir)))
          (flags '()))
      (put-file path "kiwi")
      (sb-posix:symlink path (tuatara.io:native (merge-pathnames "link" dir)))
      (sb-int:encapsulate 'tuatara.io::statx-flags 'noting
                          (lambda (function &rest arguments)
                            (let ((given (apply function arguments)))
                              (push given flags)
                              given)))
      (unwind-protect
           (progn (tuatara.io:list-directory (namestring dir))
                  (tuatara.io:path-stamp path)
                  (tuatara.io:path-stamp path :follow nil))
        (sb-int:unencapsulate 'tuatara.io::statx-flags 'noting))
      (true (> (length flags) 3))
      (true (every (lambda (given) (logtest given #x800)) flags)))))

(define-test (visiting-and-saving one-way-to-begin-a-save)
  ;; a save now and a save in the background begin alike: a file changed on disk refuses both, checked
  ;; by the one beginning
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "shared.txt" dir) "original"))
          (begun 0))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "mine: ")
        (replace-by-rename path "theirs")
        (sb-int:encapsulate 'tuatara.io::begin-save 'counting
                            (lambda (function &rest arguments) (incf begun) (apply function arguments)))
        (unwind-protect
             (progn (fail (save-buffer-file b) tuatara.io:file-changed-on-disk)
                    (fail (tuatara.io:start-save b) tuatara.io:file-changed-on-disk))
          (sb-int:unencapsulate 'tuatara.io::begin-save 'counting))
        (is = 2 begun)
        (is string= "theirs" (file-text path))))))

(define-test (visiting-and-saving edit-during-a-save-s-question)
  ;; work taken in while the question before a save waits is in what is saved, now or in the background
  (with-test-directory (dir)
    (dolist (save (list #'save-buffer-file
                        (lambda (buffer)
                          (let ((job (tuatara.io:start-save buffer)))
                            (tuatara.runtime:join-within (tuatara.runtime:job-thread job) 10)
                            (tuatara.io:finish-saves)))))
      (let ((path (put-file (merge-pathnames "asked.txt" dir) "one")))
        (with-visited (b path)
          (tuatara.buffer:buffer-insert b 0 "typed ")
          (with-functions-replaced ((tuatara.io::host-save-transform
                                     (lambda (host buffer path)
                                       (declare (ignore host path))
                                       (tuatara.buffer:buffer-insert buffer 0 "meanwhile ")
                                       nil)))
            (funcall save b))
          (is string= "meanwhile typed one" (file-text path))
          (false (tuatara.buffer:buffer-modified-p b)))))))

(define-test (visiting-and-saving renamed-during-a-save-s-question)
  ;; the buffer's file given another name while the question before its save waits, another program's file at the old
  ;; one: nothing is saved, and that file stays
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "asked.txt" dir) "one"))
          (other (namestring (merge-pathnames "named.txt" dir))) (given '()))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "typed ")
        (with-functions-replaced ((tuatara.io::host-save-transform
                                   (lambda (host buffer path)
                                     (declare (ignore host))
                                     (rename-file path other)
                                     (setf (tuatara.buffer:buffer-file buffer) (pathname other))
                                     (put-file path "another program's")
                                     (lambda (rope) (push rope given) rope))))
          (fail (save-buffer-file b)))
        (is equal '(nil) given)
        (true (tuatara.buffer:buffer-modified-p b))
        (is string= "another program's" (file-text path))
        (is string= "one" (file-text other))))))

(define-test (visiting-and-saving killed-during-a-save-s-question)
  ;; a buffer killed while the question before its save waits is not written, and what the question gave is let go of
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "asked.txt" dir) "one")) (given '()))
      (with-visited (b path)
        (tuatara.buffer:buffer-insert b 0 "typed ")
        (with-functions-replaced ((tuatara.io::host-save-transform
                                   (lambda (host buffer path)
                                     (declare (ignore host path))
                                     (tuatara.buffer:kill-buffer buffer)
                                     (lambda (rope) (push rope given) rope))))
          (fail (save-buffer-file b)))
        (is equal '(nil) given)
        (is string= "one" (file-text path))))))

(define-test (visiting-and-saving safe-visit-never-saved)
  ;; a file opened safely is not saved, even once made editable: only saved as another file
  (with-test-directory (dir)
    (let* ((file (put-file (merge-pathnames "kept.txt" dir) (format nil "as it was~%")))
           (other (namestring (merge-pathnames "copy.txt" dir)))
           (buffer (tuatara.io:visit-file (tuatara.io:native file) :safe t)))
      (unwind-protect
           (progn
             (setf (tuatara.buffer:buffer-local buffer :read-only) nil)
             (tuatara.buffer:buffer-insert buffer 0 "x")
             (false (tuatara.defaults::save-buffer-with-care buffer :quiet t))
             (tuatara.io:finish-leases)
             (is string= (format nil "as it was~%") (file-text file))
             (true (tuatara.buffer:buffer-modified-p buffer))
             (true (tuatara.defaults::save-buffer-with-care buffer :path other :quiet t))
             (true (tuatara.runtime:wait-until (lambda () (probe-file other)) 10) "saved as another file"))
        (tuatara.buffer:kill-buffer buffer)))))

(defun safe-copy-keys (original copy &optional (answer ""))
  "The keys that open ORIGINAL safely and write it as COPY with C-x C-w, then type ANSWER."
  (format nil "C-u C-x C-f C-a C-k ~a RET C-x C-w C-a C-k ~a RET ~a" (key-string original) (key-string copy) answer))

(define-test (visiting-and-saving safe-visit-copy-kept-safe-and-saved)
  ;; a file opened safely, written as a copy kept safe: the buffer visits the copy, safely still and editable;
  ;; C-x C-s saves the copy, and the file it came from is never written, under any name
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (original (concatenate 'string root "kept.txt"))
           (hard (concatenate 'string root "hard.txt"))
           (copy (concatenate 'string root "copy.txt")))
      (put-file original (format nil "as it was~%"))
      (sb-posix:link original hard)
      (multiple-value-bind (f editor) (run-keys (safe-copy-keys original copy "y") :width 400 :height 20)
        (let ((b (shown-buffer editor)))
          (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file b)))
          (true (tuatara.io:safe-visit-p b))
          (false (tuatara.buffer:buffer-local b :read-only))
          (true (tuatara.frontend.fake:fake-frame-showing f "copy.txt; a copy kept safe"))
          (tuatara.buffer:buffer-insert b 0 "x")
          (true (tuatara.defaults::save-buffer-with-care b :quiet t) "the copy saved")
          (true (tuatara.runtime:wait-until (lambda () (string= (format nil "xas it was~%") (file-text copy))) 10))
          (dolist (path (list original hard))
            (false (tuatara.defaults::save-buffer-with-care b :path path :quiet t) "saved as ~a" path))
          (tuatara.io:finish-leases)
          (is string= (format nil "as it was~%") (file-text original)))))))

(define-test (visiting-and-saving safe-visit-copy-opened-as-usual)
  ;; a file opened safely, written as a copy answered n: an ordinary file, in the mode its name calls for
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (original (concatenate 'string root "kept.txt"))
           (copy (concatenate 'string root "copy.org")))
      (put-file original (format nil "* Heading~%"))
      (multiple-value-bind (f editor) (run-keys (safe-copy-keys original copy "n") :width 400 :height 20)
        (let ((b (shown-buffer editor)))
          (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file b)))
          (false (tuatara.io:safe-visit-p b))
          (is eq 'tuatara.defaults::org-mode (type-of (tuatara.modes:buffer-major-mode b)))
          (true (tuatara.frontend.fake:fake-frame-showing f "copy.org; an ordinary file now"))
          (false (tuatara.defaults::save-buffer-with-care b :path original :quiet t) "the original written over")
          (tuatara.io:finish-leases)
          (is string= (format nil "* Heading~%") (file-text original)))))))

(define-test (visiting-and-saving safe-visit-copy-of-octets-stays-safe)
  ;; a binary file opened safely and written as a copy: nothing asked, kept safe, said to hold the file's octets
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (original (concatenate 'string root "kept.bin"))
           (copy (concatenate 'string root "copy.bin"))
           (asked 0))
      (put-file original (format nil "MZ~c~cmacro" (code-char 0) (code-char 0)))
      (sb-int:encapsulate 'tuatara.command:read-key-choice 'counted
                          (lambda (function &rest arguments) (incf asked) (apply function arguments)))
      (unwind-protect
           (multiple-value-bind (f editor) (run-keys (safe-copy-keys original copy) :width 400 :height 20)
             (let ((b (shown-buffer editor)))
               (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file b)))
               (true (tuatara.io:safe-visit-p b))
               (is = 0 asked)
               (true (tuatara.frontend.fake:fake-frame-showing f "copy.bin; a copy of the file's own octets"))))
        (sb-int:unencapsulate 'tuatara.command:read-key-choice 'counted)))))

(define-test (visiting-and-saving text-read-out-never-written-over-its-file)
  ;; a buffer showing a file's text read out (an Office document read as text) is never saved over that file,
  ;; whatever is answered, and saved as another file asks whether to keep the copy safe
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (document (concatenate 'string root "report.docx"))
           (hard (concatenate 'string root "same.docx"))
           (b (tuatara.buffer:make-buffer "report.docx (text)" :text (format nil "* Text~%")))
           (asked 0))
      (put-file document "PK document")
      (sb-posix:link document hard)
      (setf (tuatara.buffer:buffer-local b :viewed-file) document)
      (unwind-protect
           (with-functions-replaced ((tuatara.command:yes-or-no-p* (constantly t))
                                     (tuatara.command:read-key-choice (lambda (&rest arguments)
                                                                        (declare (ignore arguments))
                                                                        (incf asked)
                                                                        "y")))
             (dolist (path (list document hard))
               (false (tuatara.defaults::save-buffer-with-care b :path path) "saved as ~a" path))
             (is = 0 asked)
             (tuatara.io:finish-leases)
             (is string= "PK document" (file-text document))
             (true (tuatara.defaults::save-buffer-with-care b :path (concatenate 'string root "report.org")))
             (is = 1 asked))
        (tuatara.buffer:kill-buffer b)))))

(define-test (visiting-and-saving safe-visit-not-written-over-by-another-name)
  ;; a file opened safely is not written over through another spelling of its own name, whatever is answered: a
  ;; link to it, another name of it (a hard link), a path through a link to its directory, a path with .. in it
  (with-test-directory (dir)
    (let* ((file (put-file (merge-pathnames "kept.txt" dir) (format nil "as it was~%")))
           (native (tuatara.io:native file))
           (root (tuatara.io:native dir))
           (link (concatenate 'string root "link.txt"))
           (hard (concatenate 'string root "hard.txt"))
           (buffer nil))
      (sb-posix:symlink "kept.txt" link)
      (sb-posix:link native hard)
      (sb-posix:symlink "." (concatenate 'string root "way"))
      (ensure-directories-exist (concatenate 'string root "sub/"))
      (setf buffer (tuatara.io:visit-file native :safe t))
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'yes (constantly t))
      (unwind-protect
           (let ((visited (tuatara.buffer:buffer-file buffer)))
             (setf (tuatara.buffer:buffer-local buffer :read-only) nil)
             (tuatara.buffer:buffer-insert buffer 0 "x")
             (dolist (path (list link hard (concatenate 'string root "way/kept.txt")
                                 (concatenate 'string root "sub/../kept.txt")))
               (false (tuatara.defaults::save-buffer-with-care buffer :path path) "saved as ~a" path)
               (tuatara.runtime:wait-until (lambda () (null (tuatara.io:save-of buffer))) 10)
               (tuatara.io:finish-leases)
               (is string= (format nil "as it was~%") (file-text file) "written through ~a" path)
               (is equal visited (tuatara.buffer:buffer-file buffer)))
             (true (tuatara.io:safe-visit-p buffer))
             (true (tuatara.buffer:buffer-modified-p buffer)))
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'yes)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (visiting-and-saving other-buffer-let-go-before-the-save)
  ;; saved as a file another buffer visits: that buffer, killed after asking, has let go of the file before
  ;; the save starts, so that the save breaks no hold of its on the file
  (with-test-directory (dir)
    (let* ((taken (namestring (merge-pathnames "taken.txt" dir)))
           (other (progn (put-file taken "other") (tuatara.io:visit-file taken)))
           (mine (tuatara.buffer:make-buffer "mine" :text "mine"))
           (live-at-start :not-started))
      (sb-int:encapsulate 'tuatara.io:start-save 'noted
                          (lambda (function &rest arguments)
                            (setf live-at-start (tuatara.buffer:live-buffer-p other))
                            (apply function arguments)))
      (unwind-protect
           (with-functions-replaced ((tuatara.command:yes-or-no-p* (lambda (&rest arguments)
                                                                     (declare (ignore arguments))
                                                                     t)))
             (true (tuatara.defaults::save-buffer-with-care mine :path taken))
             (false live-at-start)
             (loop repeat 500 until (string= "mine" (file-text taken)) do (sleep 0.01))
             (is string= "mine" (file-text taken)))
        (sb-int:unencapsulate 'tuatara.io:start-save 'noted)
        (tuatara.buffer:kill-buffer mine)
        (kill-buffers-visiting dir)))))

(define-test (visiting-and-saving delete-tree-of-a-link-written-with-a-slash)
  ;; a symbolic link to a directory, its name ending in /, is taken away as a link: what it leads to stays
  (with-test-directory (dir)
    (let* ((top (namestring dir))
           (real (concatenate 'string top "real/"))
           (link (concatenate 'string top "link")))
      (ensure-directories-exist real)
      (alexandria:write-string-into-file "kept" (concatenate 'string real "file.txt"))
      (sb-posix:symlink real link)
      (ignore-errors (tuatara.io:delete-tree (concatenate 'string link "/")))
      (true (probe-file (concatenate 'string real "file.txt")) "the file the link leads to is still there")
      (true (tuatara.io:path-kind real :follow nil)))))

(define-test (visiting-and-saving copying-what-never-ends-is-stopped)
  ;; an input that always has more to give (a program writing without end) is never waited for: asking the copy to
  ;; stop still ends it at the next block
  (with-open-file (zeros "/dev/zero" :element-type '(unsigned-byte 8))
    (with-open-file (out "/dev/null" :direction :output :if-exists :append :element-type '(unsigned-byte 8))
      (let ((from (sb-sys:fd-stream-fd zeros)) (to (sb-sys:fd-stream-fd out)) (most (* 64 1024 1024)))
        (is equal '(0 nil t) (multiple-value-list (tuatara.io:copy-descriptor from to :limit most :cancel (list t))))
        (let ((tuatara.runtime::*work-cancel* (list t)))
          (fail (tuatara.io:copy-descriptor from to :limit most) 'tuatara.runtime:job-stopped))))))

(define-test (visiting-and-saving stale-text-stays-read-only-past-its-safe-visit)
  ;; a file rewritten in place under its safe visit leaves a text not to be trusted: ending the safe visit does
  ;; not make it editable, and reading the file again does
  (with-temp-file (path (to-octets (format nil "hello~%")))
    (let ((b (tuatara.io:visit-file path :safe t)))
      (unwind-protect
           (progn
             (tuatara.io::note-disk-status b :stale)
             (tuatara.io:end-safe-visit b)
             (true (tuatara.buffer:buffer-read-only-p b))
             (is eq :stale (tuatara.io:file-disk-state b))
             (tuatara.io:revert-buffer-file b)
             (false (tuatara.io:file-disk-state b))
             (false (tuatara.buffer:buffer-read-only-p b)))
        (tuatara.buffer:kill-buffer b)))))

(define-test (visiting-and-saving buffer-name-kept-when-the-name-stays)
  ;; a file moved to another directory, or whose directory is renamed, has the name it had: so has its buffer;
  ;; one given another name is named after it
  (with-test-directory (dir)
    (flet ((under (name) (concatenate 'string (tuatara.io:native dir) name)))
      (ensure-directories-exist (under "a/"))
      (ensure-directories-exist (under "b/"))
      (put-file (under "a/hihi.txt") "text")
      (with-visited (buffer (under "a/hihi.txt"))
        (tuatara.defaults::rename-path-following (under "a/hihi.txt") (under "b/hihi.txt") :tell nil)
        (is string= "hihi.txt" (tuatara.buffer:buffer-name buffer))
        (tuatara.defaults::rename-path-following (under "b") (under "c") :tell nil)
        (is string= "hihi.txt" (tuatara.buffer:buffer-name buffer))
        (is string= (under "c/hihi.txt") (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
        (tuatara.defaults::rename-path-following (under "c/hihi.txt") (under "c/kea.txt") :tell nil)
        (is string= "kea.txt" (tuatara.buffer:buffer-name buffer))))))

(define-test (visiting-and-saving comparison-shown-again-in-its-buffer)
  ;; a second pair of files of the same names has a buffer of its own, and has that one again when compared again
  (with-test-directory (dir)
    (flet ((under (name) (concatenate 'string (tuatara.io:native dir) name))
           (compared () (remove-if-not (lambda (buffer) (uiop:string-prefix-p "*Diff: x.txt and y.txt*"
                                                                              (tuatara.buffer:buffer-name buffer)))
                                       tuatara.buffer:*buffers*)))
      (dolist (name '("a/x.txt" "a/y.txt" "b/x.txt" "b/y.txt"))
        (ensure-directories-exist (under name))
        (put-file (under name) name))
      (unwind-protect
           (let ((tuatara.defaults::*modal-editing* nil))
             (run-keys (loop for directory in '("a/" "b/" "b/" "a/" "b/")
                             collect (let ((directory directory))
                                       (lambda ()
                                         (tuatara.defaults::show-differences (under (concatenate 'string directory "x.txt"))
                                                                             (under (concatenate 'string directory "y.txt"))))))
                       :width 100)
             (is = 2 (length (compared))))
        (mapc #'tuatara.buffer:kill-buffer (compared))))))

(define-test (visiting-and-saving why-files-saved-together-failed-names-no-encrypted-one)
  ;; the reason is said to every client: with an encrypted file among them it names none, whichever of them the error
  ;; is of, and says as much as it can; with none, all of it is said
  (loop for (broken encrypted words named)
          in '((:gone nil "its directory does not exist" "kea-nest.gpg")
               (:gone t "its directory does not exist" nil)
               (:changed nil "kea-nest.gpg changed on disk since" "kea-nest.gpg")
               (:changed t "it changed on disk since" nil)
               (:evidence t "it could not be written" nil))
        do (with-test-directory (dir)
             (let* ((paths (loop for name in '("notes.txt" "cases/kea-nest.gpg")
                                 collect (put-file (namestring (ensure-directories-exist (merge-pathnames name dir)))
                                                   "one")))
                    (buffers (mapcar #'tuatara.io:visit-file paths))
                    (evidence tuatara-user:*evidence-directories*))
               (unwind-protect
                    (progn
                      (dolist (buffer buffers) (tuatara.buffer:buffer-insert buffer 0 "mine "))
                      (when encrypted (setf (tuatara.buffer:buffer-local (second buffers) :encrypted) (list :keys '())))
                      (let ((jobs (with-functions-replaced
                                      ((tuatara.io:host-save-transform
                                        (lambda (host buffer path)
                                          (declare (ignore host buffer))
                                          ;; after what is asked before a save, before its job looks
                                          (when (search "kea" (tuatara.io:native path))
                                            (ecase broken
                                              (:gone (uiop:delete-directory-tree (merge-pathnames "cases/" dir)
                                                                                 :validate #'tests-own-path-p))
                                              (:changed (put-file path "another program's"))
                                              (:evidence (setf tuatara-user:*evidence-directories*
                                                               (list (namestring (merge-pathnames "cases/" dir)))))))
                                          nil)))
                                    (tuatara.io:start-saves buffers))))
                        (dolist (job jobs) (sb-thread:join-thread (tuatara.io:save-job-thread job) :default nil))
                        (is equal '(:failed :failed) (mapcar #'tuatara.io:save-job-status jobs) "~a" broken)
                        (let ((said (tuatara.defaults::joint-save-words jobs)))
                          (true (search words said) "~a: ~a" broken said)
                          (is eq (and named t) (and (search "kea-nest" said) t) "~a: ~a" broken said))
                        ;; one that failed by itself after the other was written
                        (when encrypted
                          (setf (tuatara.io:save-job-status (first jobs)) :done)
                          (let ((said (tuatara.defaults::joint-save-words jobs)))
                            (true (search (format nil "but not an encrypted file: ~a" words) said) "~a" said)
                            (false (search "kea-nest" said) "~a" said)))))
                 (setf tuatara-user:*evidence-directories* evidence)
                 (dolist (buffer buffers)
                   (setf (tuatara.buffer:buffer-local buffer :encrypted) nil)
                   (tuatara.buffer:kill-buffer buffer)))))))

(define-test (visiting-and-saving saved-again-once-the-save-under-way-is-done)
  ;; asked for with :again while a save is under way: one more save once that one is done, when there are changes then,
  ;; however often it was asked for; nothing when the one under way fails; without it the save is refused
  (loop for (change fails writes text) in '((t nil 2 "two one text") (nil nil 1 "one text") (t t 1 "text"))
        do (with-test-directory (dir)
             (let* ((path (put-file (namestring (merge-pathnames "a.txt" dir)) "text"))
                    (buffer (tuatara.io:visit-file path)) (gate (sb-thread:make-semaphore)) (written 0)
                    (case (list change fails)))
               (flet ((save (&rest options)
                        (apply #'tuatara.defaults::save-buffer-with-care buffer :wait 0 options)))
                 ;; what follows a save is the editor's next command: with no editor here, done at once
                 (with-functions-replaced ((tuatara.defaults::defer-action #'funcall))
                   (call-with-writes-met
                    (lambda ()
                      (tuatara.buffer:buffer-insert buffer 0 "one ")
                      (true (save :again t))
                      (when change (tuatara.buffer:buffer-insert buffer 0 "two "))
                      (false (save))
                      (true (search "already being saved" (last-message)) "~a" (last-message))
                      (true (save :again t))
                      (sb-thread:signal-semaphore gate 10)
                      (tuatara.runtime:wait-until (lambda ()
                                                    (tuatara.runtime:take-in-jobs)
                                                    (null (tuatara.io:saves-running)))
                                                  10))
                    (lambda (name)
                      (declare (ignore name))
                      (sb-thread:wait-on-semaphore gate :timeout 10)
                      (incf written)
                      (when fails (error "no room on the drive"))))))
               (is = writes written "~a" case)
               (is string= text (alexandria:read-file-into-string path) "~a" case)
               (is eq fails (tuatara.buffer:buffer-modified-p buffer) "~a" case)))
           (forget-file-buffers)))

(defun call-with-save-held (dir function)
  "Call FUNCTION with a buffer visiting a.txt in DIR, a save of it writing \"one text\" held until GO is called, a
function that saves it with options, asking nothing, and GO, which lets it go on, waits for it to end, calls the
function given, if any, and then takes in every save."
  (let ((buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text")))
        (gate (sb-thread:make-semaphore)))
    (flet ((save (&rest options)
             (apply #'tuatara.defaults::save-buffer-with-care buffer :wait 0 :quiet t options))
           (go-on (&optional ended)
             (sb-thread:signal-semaphore gate 10)
             (tuatara.runtime:wait-until (lambda () (null (tuatara.io:save-of buffer))) 10)
             (when ended (funcall ended))
             (tuatara.runtime:wait-until (lambda ()
                                           (tuatara.runtime:take-in-jobs)
                                           (not (tuatara.io:saving-p buffer)))
                                         10)))
      (with-functions-replaced ((tuatara.defaults::defer-action #'funcall))
        (call-with-writes-met (lambda ()
                                (tuatara.buffer:buffer-insert buffer 0 "one ")
                                (true (save))
                                (funcall function buffer #'save #'go-on))
                              (lambda (name)
                                (declare (ignore name))
                                (sb-thread:wait-on-semaphore gate :timeout 10)))))
    (forget-file-buffers)))

;; Regression: a save put off and given up left those asked for with :again waiting for good, or for the next plain
;; save, which then moved the buffer to another file.
(define-test (visiting-and-saving saved-again-whatever-became-of-a-save-put-off)
  ;; a save put off by a function that makes it with no more than its path and what follows, that gives it up, at once
  ;; or later, or that is of several buffers together: a later one is made, and with :again once more, to the buffer's
  ;; own file
  (dolist (end '(:made :given-up :given-up-at-once :given-up-together :copy-given-up))
    (with-test-directory (dir)
      (let ((copy (namestring (merge-pathnames "b.txt" dir))) (put-off nil)
            (mate (tuatara.io:visit-file (put-file (namestring (merge-pathnames "mate.txt" dir)) "mate"))))
        (call-with-save-held
         dir (lambda (buffer save go-on)
               (funcall go-on)
               (let ((tuatara.defaults::*before-save-functions*
                       (list (lambda (saved)
                               (cond ((eq saved mate) :later)
                                     ((not (shiftf put-off t))
                                      (case end
                                        (:copy-given-up (tuatara.defaults::put-off-save buffer))
                                        (:given-up-at-once (tuatara.defaults::save-given-up buffer))
                                        ;; as Org has files saved that entries went round between
                                        (:given-up-together
                                         (true (tuatara.defaults::save-buffers-together (list buffer mate)))))
                                      :later))))))
                 (tuatara.buffer:buffer-insert buffer 0 "two ")
                 (tuatara.buffer:buffer-insert mate 0 "new ")
                 (true (if (eq end :copy-given-up) (funcall save :path copy) (funcall save)))
                 (true put-off "~a" end)
                 (case end
                   (:made (true (funcall save)))
                   (:given-up (tuatara.defaults::save-given-up buffer))
                   (:given-up-together (tuatara.defaults::save-given-up mate))
                   (:copy-given-up (true (tuatara.defaults::give-up-waiting-saves buffer))))
                 (funcall go-on)
                 (tuatara.buffer:buffer-insert buffer 0 "three ")
                 (true (funcall save) "~a" end)
                 (true (funcall save :again t) "~a" end)
                 (tuatara.buffer:buffer-insert buffer 0 "four ")
                 (funcall go-on)
                 (false (tuatara.buffer:buffer-modified-p buffer) "~a" end)
                 (is equal "a.txt" (file-namestring (tuatara.buffer:buffer-file buffer)) "~a" end))))
        (is equal "four three two one text" (file-text (merge-pathnames "a.txt" dir)) "~a" end)
        (false (probe-file copy) "~a" end)))))

(define-test (visiting-and-saving saved-again-to-its-own-file-alone)
  ;; neither another file nor what is to follow goes with :again; a buffer killed meanwhile is not saved again
  (with-test-directory (dir)
    (call-with-save-held
     dir (lambda (buffer save go-on)
           (fail (funcall save :again t :path (namestring (merge-pathnames "b.txt" dir))) 'error)
           (fail (funcall save :again t :then #'identity) 'error)
           (true (funcall save :again t))
           (tuatara.buffer:buffer-insert buffer 0 "two ")
           (funcall go-on (lambda () (tuatara.buffer:kill-buffer buffer)))))
    (is equal "one text" (file-text (merge-pathnames "a.txt" dir)))))

(defun call-with-saves-put-off (dir names function)
  "Call FUNCTION with a buffer visiting a.txt in DIR, changed to \"new text\", its saves put off, one for each of NAMES,
a file in DIR or NIL for its own; a function that makes them, taking in what they come to and running what follows as
commands, one after another, with what it is given called once the first save has ended and is not taken in; and one
giving what followed: the places in NAMES of the saves done, in turn."
  (let ((buffer (tuatara.io:visit-file (put-file (namestring (merge-pathnames "a.txt" dir)) "text")))
        (commands '()) (followed '()) (tuatara.defaults::*save-wait* 0))
    (unwind-protect
         (with-functions-replaced ((tuatara.defaults::defer-action
                                    (lambda (action &key &allow-other-keys)
                                      (setf commands (append commands (list action))))))
           (tuatara.buffer:buffer-insert buffer 0 "new ")
           (loop for name in names
                 for place from 0
                 do (let ((tuatara.defaults::*save-path* (and name (namestring (merge-pathnames name dir))))
                          (tuatara.defaults::*save-then* (let ((place place))
                                                           (lambda (b) (declare (ignore b)) (push place followed)))))
                      (tuatara.defaults::put-off-save buffer)))
           (funcall function buffer
                    (lambda (&optional ended)
                      (tuatara.defaults::make-waiting-saves buffer)
                      (when ended
                        (let ((job (tuatara.io:save-of buffer)))
                          (true job)
                          (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10)
                          (funcall ended)))
                      (tuatara.runtime:wait-until (lambda ()
                                                    (tuatara.runtime:take-in-jobs)
                                                    (when commands (funcall (pop commands)))
                                                    (and (null commands) (null (tuatara.io::saves))))
                                                  10))
                    (lambda () (reverse followed))))
      (forget-file-buffers))))

;; Regression: the saves put off of a buffer killed before they were made were dropped without a word.
(define-test (visiting-and-saving saves-put-off-of-a-killed-buffer-are-said)
  (loop for (begun names said-so) in '((nil ("b.txt") "b.txt is not saved: its buffer was killed first")
                                       (nil (nil "b.txt") "b.txt are not saved: their buffer was killed first")
                                       (t (nil "b.txt") "b.txt is not saved: its buffer was killed first"))
        do (with-test-directory (dir)
             (let* ((given-up 0) (case (list begun names))
                    (tuatara.defaults::*save-given-up-functions*
                      (list (lambda (buffer) (declare (ignore buffer)) (incf given-up)))))
               (call-with-saves-put-off
                dir names
                (lambda (buffer make followed)
                  (with-messages-said (said)
                    (flet ((kill ()
                             (true (tuatara.defaults::save-put-off-p buffer) "~a" case)
                             (tuatara.buffer:kill-buffer buffer)))
                      (if begun (funcall make #'kill) (progn (kill) (funcall make))))
                    (true (search said-so (said)) "~a: ~a" case (said))
                    (false (tuatara.defaults::save-put-off-p buffer) "~a" case)
                    (is equal '() (funcall followed) "~a" case))))
               (is = 1 given-up "~a" case)
               (is equal (if begun "new text" "text") (file-text (merge-pathnames "a.txt" dir)) "~a" case)
               (false (probe-file (merge-pathnames "b.txt" dir)) "~a" case)))))

;; Regression: with the first save refused, the last one was made as a save of the copy, and counted as one of the file.
(define-test (visiting-and-saving saves-put-off-after-a-copy-count-only-when-their-file-was-written)
  (dolist (refused '(nil t))
    (with-test-directory (dir)
      (call-with-saves-put-off
       dir '(nil "b.txt" nil)
       (lambda (buffer make followed)
         (declare (ignore buffer))
         (when refused (put-file (namestring (merge-pathnames "a.txt" dir)) "written by another"))
         (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (constantly nil)))
           (with-messages-said (said)
             (funcall make)
             (is eq refused (and (search "a.txt is not saved: its buffer was saved as b.txt before it" (said)) t)
                 "~a" (said))))
         (is equal (if refused '(1) '(0 1 2)) (funcall followed))))
      (is equal (if refused "written by another" "new text") (file-text (merge-pathnames "a.txt" dir)))
      (is equal "new text" (file-text (merge-pathnames "b.txt" dir))))))

(define-test (visiting-and-saving a-save-put-off-twice-is-of-the-file-it-was-asked-for)
  ;; put off again as it is made, and the buffer saved as another file meanwhile: it is no save of that file
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '(nil "b.txt")
     (lambda (buffer make followed)
       (let* ((again nil)
              (tuatara.defaults::*before-save-functions*
                (list (lambda (b)
                        (unless (shiftf again t)
                          (tuatara.defaults::put-off-save b)
                          :later)))))
         (with-messages-said (said)
           (funcall make)
           (is equal '(1) (funcall followed))
           (true (tuatara.defaults::save-put-off-p buffer))
           (funcall make)
           (true (search "a.txt is not saved: its buffer was saved as b.txt before it" (said)) "~a" (said))
           (is equal '(1) (funcall followed))))))
    (is equal "text" (file-text (merge-pathnames "a.txt" dir)))
    (is equal "new text" (file-text (merge-pathnames "b.txt" dir)))))

;; Regression: a name without its directory was read from that of the copy saved before it.
(define-test (visiting-and-saving saves-put-off-land-where-they-were-asked-for)
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "sub/" dir))
    (call-with-saves-put-off
     dir '("sub/b.txt")
     (lambda (buffer make followed)
       (let ((tuatara.defaults::*save-path* "c.txt")) (tuatara.defaults::put-off-save buffer))
       (funcall make)
       (is equal '(0) (funcall followed))))
    (is equal "new text" (file-text (merge-pathnames "sub/b.txt" dir)))
    (is equal "new text" (file-text (merge-pathnames "c.txt" dir)))
    (false (probe-file (merge-pathnames "sub/c.txt" dir)))))

(define-test (visiting-and-saving an-earlier-save-of-the-file-is-none-of-those-put-off)
  ;; one running as they are begun has the text of before: the file is not written as asked for then
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '("b.txt" nil)
     (lambda (buffer make followed)
       (true (tuatara.defaults::save-buffer-with-care buffer))
       (tuatara.buffer:buffer-insert buffer 0 "more ")
       (with-messages-said (said)
         (funcall make)
         (true (search "a.txt is not saved: its buffer was saved as b.txt before it" (said)) "~a" (said)))
       (is equal '(0) (funcall followed))))
    (is equal "new text" (file-text (merge-pathnames "a.txt" dir)))
    (is equal "more new text" (file-text (merge-pathnames "b.txt" dir)))))

(define-test (visiting-and-saving a-file-that-needed-no-saving-counts-as-written)
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '(nil "b.txt" nil)
     (lambda (buffer make followed)
       (true (tuatara.defaults::save-buffer-with-care buffer :wait 10))
       (false (tuatara.buffer:buffer-modified-p buffer))
       (with-messages-said (said)
         (funcall make)
         (false (search "not saved" (said)) "~a" (said)))
       (is equal '(0 1 2) (funcall followed))))))

(define-test (visiting-and-saving saves-put-off-of-a-buffer-found-dead-are-said)
  ;; C-g in a kill-buffer function ends those after it, the one that says so among them
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '("b.txt")
     (lambda (buffer make followed)
       (with-messages-said (said)
         (let ((tuatara.buffer:*kill-buffer-functions* (list (lambda (b)
                                                               (declare (ignore b))
                                                               (error 'tuatara.runtime:quit)))))
           (fail (tuatara.buffer:kill-buffer buffer) 'tuatara.runtime:quit))
         (true (tuatara.defaults::save-put-off-p buffer))
         (funcall make)
         (true (search "b.txt is not saved: its buffer was killed first" (said)) "~a" (said)))
       (false (tuatara.defaults::save-put-off-p buffer))
       (is equal '() (funcall followed))))
    (false (probe-file (merge-pathnames "b.txt" dir)))))

;; Regression: a function after a save that C-g ended kept the file from being noted as written.
(define-test (visiting-and-saving a-file-counts-as-written-though-what-follows-its-save-is-left)
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '(nil "b.txt" nil)
     (lambda (buffer make followed)
       (declare (ignore buffer))
       (let* ((left nil)
              ;; waited for, so that the last is come to before what follows the first
              (tuatara.defaults::*save-wait* 10)
              (tuatara.defaults::*after-save-functions*
                (cons (lambda (b) (declare (ignore b)) (unless (shiftf left t) (error 'tuatara.runtime:quit)))
                      tuatara.defaults::*after-save-functions*)))
         (with-messages-said (said)
           (funcall make)
           (true left)
           (false (search "its buffer was saved as" (said)) "~a" (said))))
       (is equal '(0 1 2) (funcall followed))))))

(defun renaming-as-saved (dir name from to)
  "A function of *AFTER-SAVE-FUNCTIONS* that renames FROM in DIR to TO, the buffers following, once NAME there is saved."
  (lambda (buffer)
    (when (and (string= name (file-namestring (tuatara.buffer:buffer-file buffer)))
               (probe-file (merge-pathnames from dir)))
      (tuatara.defaults::rename-path-following (namestring (merge-pathnames from dir))
                                               (namestring (merge-pathnames to dir))))))

;; Regression: a file written and then renamed did not count as written, but another given its old name did.
(define-test (visiting-and-saving saves-being-made-go-with-their-files-renamed)
  (with-test-directory (dir)
    ;; written already
    (call-with-saves-put-off
     dir '(nil "b.txt" "c.txt" nil)
     (lambda (buffer make followed)
       (declare (ignore buffer))
       (let ((tuatara.defaults::*after-save-functions*
               (append tuatara.defaults::*after-save-functions* (list (renaming-as-saved dir "b.txt" "a.txt" "z.txt")))))
         (with-messages-said (said)
           (funcall make)
           (false (search "not saved" (said)) "~a" (said))))
       (is equal '(0 1 2 3) (funcall followed))))
    (is equal "new text" (file-text (merge-pathnames "z.txt" dir)))
    (false (probe-file (merge-pathnames "a.txt" dir))))
  (with-test-directory (dir)
    ;; still to be written, as an earlier save ends
    (call-with-saves-put-off
     dir '(nil)
     (lambda (buffer make followed)
       (true (tuatara.defaults::save-buffer-with-care buffer))
       (tuatara.buffer:buffer-insert buffer 0 "more ")
       (let ((tuatara.defaults::*after-save-functions*
               (append tuatara.defaults::*after-save-functions* (list (renaming-as-saved dir "a.txt" "a.txt" "z.txt")))))
         (funcall make))
       (is equal '(0) (funcall followed))))
    (is equal "more new text" (file-text (merge-pathnames "z.txt" dir)))
    (false (probe-file (merge-pathnames "a.txt" dir)))))

;; Regression: asked for by its own name, the file was made again under the old one.
(define-test (visiting-and-saving a-save-put-off-by-the-files-own-name-goes-with-it-renamed)
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '("a.txt")
     (lambda (buffer make followed)
       (declare (ignore buffer))
       (tuatara.defaults::rename-path-following (namestring (merge-pathnames "a.txt" dir))
                                                (namestring (merge-pathnames "c.txt" dir)))
       (funcall make)
       (is equal '(0) (funcall followed))))
    (false (probe-file (merge-pathnames "a.txt" dir)))
    (is equal "new text" (file-text (merge-pathnames "c.txt" dir)))))

(define-test (visiting-and-saving a-save-put-off-goes-with-its-file-renamed)
  (with-test-directory (dir)
    (call-with-saves-put-off
     dir '(nil)
     (lambda (buffer make followed)
       (declare (ignore buffer))
       (tuatara.defaults::rename-path-following (namestring (merge-pathnames "a.txt" dir))
                                                (namestring (merge-pathnames "c.txt" dir)))
       (funcall make)
       (is equal '(0) (funcall followed))))
    (false (probe-file (merge-pathnames "a.txt" dir)))
    (is equal "new text" (file-text (merge-pathnames "c.txt" dir)))))

(define-test (visiting-and-saving saves-put-off-as-the-editor-ends-are-said)
  ;; what they wait for does not come any more: said in the log, the ones of several together too
  (dolist (together '(nil t))
    (with-test-directory (dir)
      (let* ((buffers (loop for name in '("a.txt" "b.txt")
                            collect (tuatara.io:visit-file (put-file (namestring (merge-pathnames name dir)) "text"))))
             (tuatara.buffer:*buffers* (if together buffers (list (first buffers))))
             (tuatara.defaults::*waiting-save-functions* '())
             (tuatara.defaults::*before-save-functions*
               (list (lambda (buffer) (tuatara.defaults::put-off-save buffer) :later))))
        (dolist (buffer buffers) (tuatara.buffer:buffer-insert buffer 0 "new "))
        (true (if together
                  (tuatara.defaults::save-buffers-together buffers)
                  (tuatara.defaults::save-buffer-with-care (first buffers))))
        (let ((said (with-functions-replaced ((tuatara.defaults::wait-for-copies-deleted (constantly nil)))
                      (said-at-the-end (lambda () (tuatara.defaults::end-saves-unasked 0))))))
          (is = 1 (length said) "~s" said)
          (dolist (words (list "a.txt" "not saved as asked")) (true (search words (or (first said) "")) "~s" said))
          (is eq together (and (search "b.txt" (or (first said) "")) t) "~s" said)))
      (forget-file-buffers))))

(define-test (visiting-and-saving saved-again-after-a-save-not-yet-taken-in)
  ;; the save before has ended but is not taken in: the file it wrote is not taken for a change by another program
  (with-test-directory (dir)
    (call-with-save-held
     dir (lambda (buffer save go-on)
           (tuatara.buffer:buffer-insert buffer 0 "two ")
           (funcall go-on (lambda ()
                            (true (tuatara.io:saving-p buffer))
                            (true (funcall save :again t))))))
    (is equal "two one text" (file-text (merge-pathnames "a.txt" dir)))))

(define-test (visiting-and-saving a-file-changed-while-asked-about-is-asked-about-again)
  ;; other programs write the file while a question about it stands: a yes is for the file as it was asked about, each
  ;; later text is asked about, and one written all the time is left as it is, which is said, and not asked about for
  ;; ever; of one file saved alone, or of two saved together
  (dolist (together '(nil t))
    (loop for (writes questions saved) in '((0 1 t) (1 2 t) (2 3 t) (3 4 t) (100 4 nil))
          do (with-test-directory (dir)
               (let* ((paths (loop for name in (if together '("a.txt" "b.txt") '("a.txt"))
                                   collect (put-file (namestring (merge-pathnames name dir)) "one")))
                      (buffers (mapcar #'tuatara.io:visit-file paths)) (asked 0) (said '())
                      (case (list together writes)))
                 (flet ((other-program (n) (put-file (first paths) (format nil "other ~d~a" n (make-string n)))))
                   (dolist (buffer buffers) (tuatara.buffer:buffer-insert buffer 0 "mine "))
                   (other-program 0)
                   (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                              (lambda (&rest arguments)
                                                (declare (ignore arguments))
                                                (when (<= (incf asked) writes) (other-program asked))
                                                t)))
                     (gathering-messages (said)
                       (if together
                           (when (tuatara.defaults::write-over-change-p
                                  (first buffers) (tuatara.buffer:buffer-file (first buffers)) nil)
                             (tuatara.defaults::begin-joint-save buffers))
                           (tuatara.defaults::save-buffer-with-care (first buffers)))
                       (tuatara.runtime:wait-until (lambda ()
                                                     (tuatara.runtime:take-in-jobs)
                                                     (null (tuatara.io:saves-running)))
                                                   10)))
                   (is = questions asked "~a ~s" case said)
                   (dolist (path (if saved paths (rest paths)))
                     (is string= (if saved "mine one" "one") (alexandria:read-file-into-string path) "~a" case))
                   (unless saved
                     (true (search "other 4" (alexandria:read-file-into-string (first paths))) "~a" case)
                     (true (find-if (lambda (words) (search "is being written all the time" words)) said) "~s" said)
                     (true (tuatara.buffer:buffer-modified-p (first buffers)) "~a" case))))
               (forget-file-buffers)))))

(define-test (visiting-and-saving what-a-changed-file-means-is-said-with-not-saved)
  ;; one message has both, that nothing was saved and what the change on disk means: no notice of the change comes
  ;; after it and takes its place, whether the answer was no or the file is written all the time
  (loop for (together always names) in '((nil nil "a.txt is not saved") (nil t "a.txt is not saved")
                                         (t nil "a.txt and b.txt are not saved") (t t "a.txt and b.txt are not saved"))
        do (with-test-directory (dir)
             (let* ((paths (loop for name in (if together '("a.txt" "b.txt") '("a.txt"))
                                 collect (put-file (namestring (merge-pathnames name dir)) "one")))
                    (buffers (mapcar #'tuatara.io:visit-file paths)) (writes 0) (said '()))
               (flet ((other-program () (put-file (first paths) (make-string (incf writes) :initial-element #\o))))
                 (dolist (buffer buffers) (tuatara.buffer:buffer-insert buffer 0 "mine "))
                 (unless together (other-program))
                 (with-functions-replaced ((tuatara.defaults::before-save-answer
                                            ;; two together: changed after their own questions
                                            (lambda (buffer)
                                              (declare (ignore buffer))
                                              (when together (other-program))
                                              nil))
                                           (tuatara.defaults::yes-or-no-p*
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (other-program)
                                              always)))
                   (gathering-messages (said)
                     (false (if together
                                (tuatara.defaults::save-buffers-together buffers)
                                (tuatara.defaults::save-buffer-with-care (first buffers))))
                     (tuatara.io:check-file (first buffers))
                     (tuatara.defaults::say-disk-state (first buffers))
                     (tuatara.defaults::react-to-disk (list (first buffers)))))
                 (true (search names (first said)) "~s" said)
                 (true (search "revert-buffer] reads it again" (first said)) "~s" said)
                 (is eq always (and (search "written all the time" (first said)) t) "~s" said)))
             (forget-file-buffers))))

(define-test (visiting-and-saving nothing-is-asked-as-the-editor-ends)
  ;; ended with no one to ask: a file changed on disk is left alone, saved alone or with another, and nothing is asked
  (dolist (together '(nil t))
    (with-test-directory (dir)
      (let* ((paths (loop for name in '("a.txt" "b.txt") collect (put-file (merge-pathnames name dir) "one")))
             (buffers (mapcar #'tuatara.io:visit-file paths)) (asked 0))
        (dolist (buffer buffers) (tuatara.buffer:buffer-insert buffer 0 "mine "))
        (put-file (first paths) "by another program")
        (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (lambda (&rest arguments)
                                                                    (declare (ignore arguments))
                                                                    (incf asked))))
          (let ((tuatara.command:*ending-under-way* t))
            (false (if together
                       (tuatara.defaults::save-buffers-together buffers)
                       (tuatara.defaults::save-buffer-with-care (first buffers))))))
        (is = 0 asked)
        (is string= "by another program" (file-text (first paths)))
        (is string= "one" (file-text (second paths)))
        (true (every #'tuatara.buffer:buffer-modified-p buffers)))
      (forget-file-buffers))))

(define-test (visiting-and-saving nothing-is-asked-of-files-saved-together-as-the-editor-ends)
  ;; one of two saved together changes on disk once both were looked at, as the editor ends with no one to ask: the
  ;; question that comes then is not asked either, and neither is written
  (with-test-directory (dir)
    (let* ((paths (loop for name in '("a.txt" "b.txt") collect (put-file (merge-pathnames name dir) "one")))
           (buffers (mapcar #'tuatara.io:visit-file paths)) (asked 0))
      (dolist (buffer buffers) (tuatara.buffer:buffer-insert buffer 0 "mine "))
      (with-functions-replaced ((tuatara.defaults::before-save-answer
                                 (lambda (buffer)
                                   (declare (ignore buffer))
                                   (put-file (second paths) "by another program")
                                   nil))
                                (tuatara.defaults::yes-or-no-p* (lambda (&rest arguments)
                                                                  (declare (ignore arguments))
                                                                  (incf asked))))
        (let ((tuatara.command:*ending-under-way* t))
          (false (tuatara.defaults::save-buffers-together buffers))))
      (is = 0 asked)
      (is string= "one" (file-text (first paths)))
      (is string= "by another program" (file-text (second paths)))
      (true (every #'tuatara.buffer:buffer-modified-p buffers)))
    (forget-file-buffers)))

(define-test (visiting-and-saving a-file-changed-after-the-yes-is-not-written-over)
  ;; written once more after the last question, as the writing begins: the save fails and says so, the other text stays
  (with-test-directory (dir)
    (let* ((path (put-file (namestring (merge-pathnames "a.txt" dir)) "one"))
           (buffer (tuatara.io:visit-file path)) (asked 0))
      (tuatara.buffer:buffer-insert buffer 0 "mine ")
      (put-file path "other")
      (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (lambda (&rest arguments)
                                                                  (declare (ignore arguments))
                                                                  (incf asked))))
        (call-with-writes-met (lambda ()
                                (tuatara.defaults::save-buffer-with-care buffer)
                                (tuatara.runtime:wait-until (lambda ()
                                                              (tuatara.runtime:take-in-jobs)
                                                              (null (tuatara.io:saves-running)))
                                                            10))
                              (lambda (name) (declare (ignore name)) (put-file path "the other's last"))))
      (is = 1 asked)
      (is string= "the other's last" (alexandria:read-file-into-string path))
      (true (tuatara.buffer:buffer-modified-p buffer))
      (true (search "changed on disk" (last-message)) "~a" (last-message)))
    (forget-file-buffers)))
