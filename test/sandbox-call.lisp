;;;; test/sandbox-call.lisp --- A package's function run in a Tuatara of its own, shut in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test sandbox-call
  :description "TUATARA:SANDBOX-CALL runs a package's function in a Tuatara of its own shut in by the
sandbox: it reads the files it is given, where they are, their access times untouched, and writes in
one directory alone; it sees no other file, no home directory and no network. Its result comes back
as JSON, its reports as they come; links it left are taken away. A run that fails, runs out of time
or memory, or is stopped says so, and stopping it ends that Tuatara at once.")

(defparameter *sandbox-call-package*
  "(defpackage #:sbxcall (:use #:cl #:tuatara))
(in-package #:sbxcall)

(defun look-around (inputs directory &key outside outside-directory)
  (dotimes (i 3) (sandbox-call-report i) (sleep 0.15))
  (with-open-file (out (merge-pathnames \"out.txt\" directory) :direction :output)
    (write-line \"written\" out))
  (sb-posix:symlink \"/etc/passwd\" (namestring (merge-pathnames \"link\" directory)))
  (list (with-open-file (in (first inputs)) (read-line in))
        (if (probe-file outside) \"seen\" \"unseen\")
        (handler-case (with-open-file (out (merge-pathnames \"x\" outside-directory) :direction :output)
                        (write-line \"x\" out) \"wrote\")
          (error () \"refused\"))
        (with-open-file (in \"/proc/net/dev\")
          (loop for line = (read-line in nil) while line count (find #\\: line)))))

(defun write-nowhere (inputs directory &key places)
  (list (if directory \"given\" \"none\")
        (with-open-file (in (first inputs)) (read-line in))
        (loop for place in places
              collect (handler-case (with-open-file (out place :direction :output :if-exists :supersede)
                                      (write-line \"x\" out) \"wrote\")
                        (error () \"refused\")))))

(defun spin (inputs directory) (declare (ignore inputs directory)) (loop))

(defun hog (inputs directory)
  (declare (ignore inputs directory))
  (let ((kept '())) (loop (push (make-array 1000000 :element-type '(unsigned-byte 8) :initial-element 1) kept))))

(defun nap (inputs directory)
  (declare (ignore inputs))
  (with-open-file (out (merge-pathnames \"napping\" directory) :direction :output) (write-line \"z\" out))
  (sleep 600))

(defun break-down (inputs directory) (declare (ignore inputs directory)) (error \"broken on purpose\"))

(defun deep-tree (inputs directory)
  (declare (ignore inputs))
  (let ((deep (format nil \"~a~{~a/~}\" directory (make-list 70 :initial-element \"d\"))))
    (ensure-directories-exist deep)
    (with-open-file (out (concatenate 'string deep \"kept.txt\") :direction :output) (write-line \"deep\" out))
    (sb-posix:symlink \"/etc/passwd\" (concatenate 'string deep \"link\")))
  (sb-posix:chdir directory)
  (dotimes (i 20)
    (sb-posix:mkdir (make-string 250 :initial-element #\\l) #o755)
    (sb-posix:chdir (make-string 250 :initial-element #\\l)))
  (sb-posix:symlink \"/etc/passwd\" \"far-link\")
  (sb-posix:close (sb-posix:open \"far.txt\" (logior sb-posix:o-creat sb-posix:o-wronly) #o644))
  \"written\")

(defun read-opening-line (inputs directory &key wait)
  (when wait
    (with-open-file (out (merge-pathnames \"reading\" directory) :direction :output) (write-line \"r\" out))
    (sleep wait))
  (with-open-file (in (first inputs)) (read-line in)))

(defun draw-picture (inputs directory)
  (declare (ignore directory))
  (let ((octets (with-open-file (in (first inputs) :element-type '(unsigned-byte 8))
                  (let ((all (make-array (file-length in) :element-type '(unsigned-byte 8))))
                    (read-sequence all in)
                    all))))
    (multiple-value-bind (image notes) (decode-picture octets :png 8 6)
      (if image
          (list (image-width image) (image-height image) (coerce (subseq (image-pixels image) 0 3) 'list)
                (if (probe-file \"/etc/tuatara/ImageMagick/policy.xml\") \"left\" \"gone\"))
          (format nil \"~a\" notes)))))

(defun run-inside (inputs directory)
  (declare (ignore inputs directory))
  (flet ((run (seconds memory &rest command)
           (multiple-value-bind (output outcome said) (sandbox-run (first command) (rest command)
                                                                   :seconds seconds :memory memory)
             (list (string-downcase outcome) (map 'string #'code-char output) said))))
    (list (string-downcase (tuatara.io:sandbox-status))
          (run 10 (* 64 1024 1024) \"env\")
          (run 1 nil \"sleep\" \"30\")
          (run 1 nil \"sh\" \"-c\" \"while :; do :; done\")
          (run 20 (* 64 1024 1024) \"sh\" \"-c\" \"x=$(head -c 150000000 /dev/zero | base64); echo kept\")
          (run nil nil \"echo\" \"untimed\"))))

(defun open-policy ()
  (format nil \"<policymap><policy domain=~s rights=~s pattern=~s/></policymap>\" \"coder\" \"read|write\" \"*\"))

(defun magick-xc (overlays)
  (handler-case
      (string-downcase (nth-value 1 (apply #'sandbox-run (first (getf (tuatara.defaults::find-image-decoder) :program))
                                           (list \"xc:red\" \"PAM:-\")
                                           (tuatara.defaults::magick-sandbox :overlays overlays))))
    (error () \"refused\")))

(defun plant-policy (inputs directory)
  (declare (ignore inputs directory))
  (let ((overlays (tuatara.defaults::magick-policy-overlays (tuatara.defaults::find-image-decoder))))
    (multiple-value-bind (output outcome)
        (sandbox-run \"sh\" (list \"-c\" (concatenate 'string
                                                  \"mkdir -p $HOME/.config/ImageMagick /tmp/.config/ImageMagick \"
                                                  \"/etc/ImageMagick-7; tee $HOME/.config/ImageMagick/policy.xml \"
                                                  \"/tmp/.config/ImageMagick/policy.xml /etc/ImageMagick-7/policy.xml \"
                                                  \">/dev/null; echo $HOME\"))
                     :secret (open-policy))
      (let ((home (string-trim '(#\\Newline) (map 'string #'code-char output))))
        (list (string-downcase outcome)
              (if (or (probe-file \"/etc/ImageMagick-7/policy.xml\")
                      (probe-file \"/tmp/.config/ImageMagick/policy.xml\"))
                  \"planted\"
                  \"refused\")
              (if (and (string/= home \"/tmp\") (probe-file (concatenate 'string home \"/\"))) \"left\" \"gone\")
              (magick-xc overlays))))))

(defun guard-policy (inputs directory)
  (declare (ignore inputs directory))
  (let* ((overlays (tuatara.defaults::magick-policy-overlays (tuatara.defaults::find-image-decoder)))
         (clean (magick-xc overlays))
         (left (or (probe-file \"/etc/tuatara/\") (probe-file \"/etc/ImageMagick-7/\"))))
    (ensure-directories-exist \"/etc/ImageMagick-7/\")
    (with-open-file (out \"/etc/ImageMagick-7/policy.xml\" :direction :output :if-exists :supersede)
      (write-string (open-policy) out))
    (let ((planted (magick-xc overlays)))
      (delete-file \"/etc/ImageMagick-7/policy.xml\")
      (sb-posix:rmdir \"/etc/ImageMagick-7\")
      (ensure-directories-exist \"/etc/tuatara/ImageMagick/\")
      (list clean (if left \"left\" \"gone\") planted (magick-xc overlays)))))

(defun running-named (name)
  ;; ended but not yet waited for by bwrap is not running; a first thread ended while others run is
  (loop for pid in (tuatara.io::process-numbers)
        count (and (search name (tuatara.io::process-name pid))
                   (or (not (equal \"Z\" (first (tuatara.io::process-stat pid))))
                       (rest (uiop:subdirectories (format nil \"/proc/~d/task/\" pid)))))))

(defun leave-behind (inputs directory)
  (declare (ignore inputs directory))
  (sandbox-run \"sh\" (list \"-c\" \"setsid -f sleep 300 </dev/null >/dev/null 2>&1; sleep 0.5\"))
  (sandbox-run \"sh\" (list \"-c\" \"exec python3 - >/dev/null 2>&1\")
               :secret \"import os, threading, time, ctypes
if os.fork() == 0:
    try:
        os.setsid()
    except OSError:
        pass
    threading.Thread(target=time.sleep, args=(300,)).start()
    time.sleep(0.1)
    ctypes.CDLL(None).syscall(60, 0)
time.sleep(0.5)\")
  (list (running-named \"sleep\") (running-named \"python\")))

(defun change-what-landlock-leaves (inputs directory)
  (declare (ignore inputs directory))
  (map 'string #'code-char
       (sandbox-run \"sh\" (list \"-c\" (concatenate 'string \"chmod 500 $HOME && echo chmod; \"
                                                 \"touch -d 2000-01-01 $HOME && echo touch; \"
                                                 \"setsid -w true && echo setsid\")))))

(defun write-alone (inputs directory)
  (declare (ignore inputs))
  (let ((full (concatenate 'string directory \"full/\")) (empty (concatenate 'string directory \"empty/\")))
    (ensure-directories-exist full)
    (ensure-directories-exist empty)
    (with-open-file (out (concatenate 'string full \"x\") :direction :output) (write-line \"x\" out))
    (flet ((run (place)
             (handler-case (string-downcase (nth-value 1 (sandbox-run \"sh\" (list \"-c\" \"echo y > $0/y\" place)
                                                                      :writable (list place))))
               (error () \"refused\"))))
      (list (run full) (run empty) (if (probe-file (concatenate 'string empty \"y\")) \"written\" \"none\")))))

(defun many-files (inputs directory)
  (declare (ignore inputs))
  (dotimes (i 100)
    (with-open-file (out (format nil \"~a~d.txt\" directory i) :direction :output) (write-line \"x\" out)))
  (let ((deep (format nil \"~azz/deep/\" directory)))
    (ensure-directories-exist deep)
    (dolist (place (list directory deep))
      (sb-posix:symlink \"/etc/passwd\" (format nil \"~azzlink\" place))))
  \"written\")
"
  "The package whose functions the tests of SANDBOX-CALL run shut in.")

(defmacro with-sandbox-call-package ((dir) &body body)
  "Run BODY with DIR a new directory holding the package sbxcall, loaded as a
package repository's tests load theirs."
  `(with-test-directory (,dir)
     (let ((package-directory (ensure-directories-exist (merge-pathnames "sbxcall/" ,dir))))
       (alexandria:write-string-into-file *sandbox-call-package* (merge-pathnames "sbxcall.lisp" package-directory))
       (unwind-protect (progn (is eq nil (tuatara.packages:load-package-for-test "sbxcall" package-directory))
                              ,@body)
         (setf tuatara.packages::*loaded-package-directories*
               (remove "sbxcall" tuatara.packages::*loaded-package-directories* :key #'first :test #'string=))))))

(defun sbxcall (name)
  "The function NAME of the package sbxcall."
  (find-symbol (string-upcase name) "SBXCALL"))

(define-test (sandbox-call sees-only-what-it-is-given)
  (with-sandbox-call-package (dir)
    (let* ((input (merge-pathnames "evidence.txt" dir))
           (outside (merge-pathnames "beside.txt" dir))
           (output (ensure-directories-exist (merge-pathnames "out/" dir)))
           (elsewhere (ensure-directories-exist (merge-pathnames "elsewhere/" dir)))
           (reports '()))
      (alexandria:write-string-into-file (format nil "the first line~%") input)
      (alexandria:write-string-into-file "not to be seen" outside)
      ;; an access time long past, which reading it shut in leaves as it is
      (sb-posix:utimes (namestring input) 946684800 946684800)
      (multiple-value-bind (result failure outcome)
          (tuatara:sandbox-call (sbxcall "look-around") (list (namestring input)) (namestring output)
                                :arguments (list :outside (namestring outside)
                                                 :outside-directory (namestring elsewhere))
                                :seconds 120 :memory (* 1024 1024 1024)
                                :progress (lambda (value) (push value reports)))
        (is eq :done outcome "~a" failure)
        (false failure)
        ;; the input read where it is; the file beside it unseen; nothing written outside its directory;
        ;; no network but its own loopback
        (is equalp #("the first line" "unseen" "refused" 1) result))
      (is = 946684800 (sb-posix:stat-atime (sb-posix:stat (namestring input))))
      (false (probe-file (merge-pathnames "x" elsewhere)))
      ;; what it wrote is there, the link it left taken away
      (is string= (format nil "written~%") (alexandria:read-file-into-string (merge-pathnames "out.txt" output)))
      ;; and untrusted, wherever it is
      (let ((tuatara-user:*untrusted-directories* '()))
        (true (tuatara.defaults::untrusted-path-p (namestring (merge-pathnames "out.txt" output)))))
      (false (tuatara.io:path-kind (namestring (merge-pathnames "link" output)) :follow nil))
      (true (member 0 reports) "~a" reports))))

(define-test (sandbox-call with-no-directory)
  ;; a function given no directory reads its input and gives its result; it cannot write over its input, and what it
  ;; writes beside it, in another directory or in /tmp is not on the machine
  (with-sandbox-call-package (dir)
    (let* ((input (merge-pathnames "evidence.txt" dir))
           (beside (merge-pathnames "beside.txt" dir))
           (elsewhere (merge-pathnames "x" (ensure-directories-exist (merge-pathnames "elsewhere/" dir))))
           (scratch (format nil "/tmp/tuatara-nowhere-~d" (random (expt 2 60) (make-random-state t)))))
      (alexandria:write-string-into-file (format nil "the first line~%") input)
      (multiple-value-bind (result failure outcome removed)
          (tuatara:sandbox-call (sbxcall "write-nowhere") (list (namestring input)) nil
                                :arguments (list :places (append (mapcar #'namestring (list input beside elsewhere))
                                                                 (list scratch)))
                                :seconds 120)
        (is eq :done outcome "~a" failure)
        (is equalp #("none" "the first line") (subseq result 0 2))
        (is equal "refused" (aref (aref result 2) 0) "~s" result)
        (is equal "wrote" (aref (aref result 2) 3) "~s" result)
        (is eql 0 removed))
      (is string= (format nil "the first line~%") (alexandria:read-file-into-string input))
      (dolist (place (list beside elsewhere scratch))
        (false (probe-file place) "~a written" place))
      ;; how it went is told as for any other
      (multiple-value-bind (result failure outcome) (tuatara:sandbox-call (sbxcall "break-down") '() nil)
        (false result)
        (is eq :failed outcome)
        (true (search "broken on purpose" failure) "~a" failure))
      ;; a directory that is not there is still refused
      (fail (tuatara:sandbox-call (sbxcall "break-down") '() (namestring (merge-pathnames "not-there/" dir)))
          'tuatara.runtime:refusal))))

(define-test (sandbox-call package-built-on-another)
  ;; a package loaded after another (:after), built on it, runs shut in with that one loaded first
  (with-test-directory (dir)
    (let ((base (ensure-directories-exist (merge-pathnames "sbxbase/" dir)))
          (top (ensure-directories-exist (merge-pathnames "sbxtop/" dir)))
          (output (namestring (ensure-directories-exist (merge-pathnames "out/" dir)))))
      (alexandria:write-string-into-file
       (format nil "(defpackage #:sbxbase (:use #:cl) (:export #:greeting))~%(in-package #:sbxbase)~%~
                    (defun greeting () \"kia ora\")~%")
       (merge-pathnames "sbxbase.lisp" base))
      (alexandria:write-string-into-file
       (format nil "(defpackage #:sbxtop (:use #:cl #:tuatara))~%(in-package #:sbxtop)~%~
                    (defun greet (inputs directory) (declare (ignore inputs directory)) (sbxbase:greeting))~%")
       (merge-pathnames "sbxtop.lisp" top))
      (unwind-protect
           (let ((tuatara.packages::*package-after* '(("sbxtop" . "sbxbase"))))
             (is eq nil (tuatara.packages:load-package-for-test "sbxbase" base))
             (is eq nil (tuatara.packages:load-package-for-test "sbxtop" top))
             (multiple-value-bind (result failure outcome)
                 (tuatara:sandbox-call (find-symbol "GREET" "SBXTOP") '() output :seconds 120)
               (is eq :done outcome "~a" failure)
               (is equal "kia ora" result)))
        (setf tuatara.packages::*loaded-package-directories*
              (remove-if (lambda (name) (member name '("sbxbase" "sbxtop") :test #'string=))
                         tuatara.packages::*loaded-package-directories* :key #'first))))))

(define-test (sandbox-call lines-heard-in-runs)
  ;; what the shut-in Tuatara says is taken a run of octets at a time: lines across pieces, a line past the
  ;; bound let go, and a result of megabytes heard in a few milliseconds
  (multiple-value-bind (take heard) (tuatara.packages::sandbox-call-listener nil)
    (flet ((say (text)
             (let ((octets (tuatara.text:string-octets text))) (funcall take octets (length octets)))))
      (say "fail") (say (format nil "ed \"no\"~%"))
      (let ((tuatara.packages::*sandbox-call-line-limit* 20))
        (say (format nil "result \"~a\"~%res" (make-string 40 :initial-element #\a)))
        (say (format nil "ult 7~%")))
      (multiple-value-bind (result reported) (funcall heard)
        (is equal '(7) result)
        (is equal '(:failed . "no") reported))))
  (multiple-value-bind (take heard) (tuatara.packages::sandbox-call-listener nil)
    (let* ((line (tuatara.text:string-octets (format nil "result \"~a\"" (make-string (* 3 1024 1024)
                                                                               :initial-element #\b))))
           (piece (tuatara.text:make-octets 65536))
           (start (monotonic-seconds)))
      ;; the line's octets taken in, timed apart from reading it as JSON at its end
      (loop for at from 0 below (length line) by 65536
            do (let ((count (min 65536 (- (length line) at))))
                 (replace piece line :start2 at :end2 (+ at count))
                 (funcall take piece count)))
      (let ((seconds (- (monotonic-seconds) start)))
        (setf (aref piece 0) 10)
        (funcall take piece 1)
        (is = (* 3 1024 1024) (length (first (funcall heard))))
        (true (< seconds 0.015) "~,3f seconds" seconds)))))

(define-test (sandbox-call function-of-tuatara-own)
  ;; a function of Tuatara's own runs shut in with no package loaded: an Office file's account of itself
  (with-test-directory (dir)
    (let ((xlsx (write-office-test-file (merge-pathnames "birds.xlsx" dir) *xlsx-test-parts*)))
      (tuatara.io:call-with-file
       xlsx
       (lambda (fd path size)
         (declare (ignore path size))
         (multiple-value-bind (result failure outcome)
             (tuatara:sandbox-call 'tuatara.defaults::office-about-shut-in (list fd) nil
                                   :arguments '(:xlsx) :seconds 120)
           (is eq :done outcome "~a" failure)
           (true (search "- Made by :: Bo Kaikoura" (or result "")) "~a" result)))))))

(define-test (sandbox-call failures-said)
  (with-sandbox-call-package (dir)
    (let ((output (namestring (ensure-directories-exist (merge-pathnames "out/" dir)))))
      ;; an error, in its words
      (multiple-value-bind (result failure outcome) (tuatara:sandbox-call (sbxcall "break-down") '() output)
        (false result)
        (is eq :failed outcome)
        (true (search "broken on purpose" failure) "~a" failure))
      ;; time up: stopped, said, and soon
      (let ((start (get-internal-real-time)))
        (multiple-value-bind (result failure outcome) (tuatara:sandbox-call (sbxcall "spin") '() output :seconds 3)
          (false result)
          (is eq :timeout outcome)
          (true (search "stopped after 3 seconds" failure) "~a" failure))
        ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
        (true (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second))))
      ;; out of memory: said so
      (multiple-value-bind (result failure outcome)
          (tuatara:sandbox-call (sbxcall "hog") '() output :memory (* 768 1024 1024) :seconds 60)
        (false result)
        (is eq :memory outcome "~a" failure)
        (true (search "ran out of memory" failure) "~a" failure))
      ;; no sandbox: not run, and why
      (let ((tuatara-user:*sandbox* nil))
        (is eq :unavailable (nth-value 2 (tuatara:sandbox-call (sbxcall "spin") '() output))))
      ;; a function of no package loaded is refused
      (fail (tuatara:sandbox-call 'car '() output) 'tuatara.runtime:refusal))))

(define-test (sandbox-call drive-kept-from-filling)
  ;; a function is stopped once the drive it writes on has less than a gigabyte free, and that is said
  (with-test-directory (dir)
    (with-room-left ((1- (expt 2 30)))
      (multiple-value-bind (value words outcome)
          (tuatara:sandbox-call 'tuatara.defaults::office-about-shut-in '() (namestring dir)
                                :arguments (list :docx) :label "The reader")
        (is eq nil value)
        (is eq :full outcome)
        (true (search "has less than 1" words) "~a" words)))))

(define-test (sandbox-call memory-told-by-its-own-words)
  ;; a failure whose words say something was exhausted is the failure it said, not a lack of memory; SBCL's own
  ;; words of a heap exhausted are a lack of memory when nothing else was said
  (false (tuatara.packages::sandbox-call-memory-p :failed "input exhausted" '(:failed . "input exhausted")))
  (false (tuatara.packages::sandbox-call-memory-p :failed "the file's records exhausted" nil))
  (true (tuatara.packages::sandbox-call-memory-p :failed "Heap exhausted during allocation: 0 bytes available" nil))
  (true (tuatara.packages::sandbox-call-memory-p :failed "" '(:memory . "out of memory"))))

(define-test (sandbox-call cancel-stops-it)
  ;; the run stopped from outside ends within moments, its sandbox gone; sandboxes others started (the syntax
  ;; helpers an editor session keeps for the Lisp's life) are not this run's
  (with-sandbox-call-package (dir)
    (let* ((output (namestring (ensure-directories-exist (merge-pathnames "out/" dir))))
           (others (mapcar #'car tuatara.io::**sandboxes**))
           (cancel (list nil))
           (start nil)
           (thread (sb-thread:make-thread
                    (lambda () (multiple-value-list (tuatara:sandbox-call (sbxcall "nap") '() output :cancel cancel
                                                                                                    :seconds 600))))))
      ;; once it runs, stopped from outside
      (loop repeat 1200 until (probe-file (merge-pathnames "napping" output)) do (sleep 0.1))
      (true (set-difference (mapcar #'car tuatara.io::**sandboxes**) others))
      (setf start (get-internal-real-time) (car cancel) t)
      (destructuring-bind (result failure outcome &rest rest) (sb-thread:join-thread thread)
        (declare (ignore rest))
        (false result)
        (is eq :cancelled outcome)
        (true (search "stopped" failure)))
      (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)))
      (false (set-difference (mapcar #'car tuatara.io::**sandboxes**) others)))))

(define-test (sandbox-call output-kept-as-written)
  ;; plain files and directories stay however deep they lie, past the length a path may have too; the
  ;; links among them are taken away, and how many is said
  (with-sandbox-call-package (dir)
    (let ((output (namestring (ensure-directories-exist (merge-pathnames "out/" dir)))))
      (unwind-protect
           (multiple-value-bind (result failure outcome removed)
               (tuatara:sandbox-call (sbxcall "deep-tree") '() output :seconds 120)
             (is eq :done outcome "~a" failure)
             (is equal "written" result)
             (is eql 2 removed)
             (let ((deep (format nil "~a~{~a/~}" output (make-list 70 :initial-element "d"))))
               (is string= (format nil "deep~%")
                   (alexandria:read-file-into-string (concatenate 'string deep "kept.txt")))
               (false (tuatara.io:path-kind (concatenate 'string deep "link") :follow nil))))
        (tuatara.io:delete-tree (concatenate 'string output (make-string 250 :initial-element #\l)))))))

(define-test (sandbox-call input-given-open)
  ;; a file given open is the one read, whatever is put at its path meanwhile; one that changes while it
  ;; is read is said to have changed, and nothing it gave is taken
  (with-sandbox-call-package (dir)
    (let ((output (namestring (ensure-directories-exist (merge-pathnames "out/" dir))))
          (judged (namestring (merge-pathnames "case/evidence.txt" dir))))
      (alexandria:write-string-into-file (format nil "the evidence~%") (ensure-directories-exist judged))
      (tuatara.io:call-with-file
       judged
       (lambda (fd path size)
         (declare (ignore path size))
         ;; the directory it is in swapped for another holding a file of the same name
         (rename-file (merge-pathnames "case/" dir) (merge-pathnames "moved/" dir))
         (alexandria:write-string-into-file (format nil "put in its place~%") (ensure-directories-exist judged))
         (multiple-value-bind (result failure outcome)
             (tuatara:sandbox-call (sbxcall "read-opening-line") (list fd) output)
           (is eq :done outcome "~a" failure)
           (is equal "the evidence" result))))
      (tuatara.io:call-with-file
       judged
       (lambda (fd path size)
         (declare (ignore size))
         (let ((thread (sb-thread:make-thread
                        (lambda () (multiple-value-list
                                    (tuatara:sandbox-call (sbxcall "read-opening-line") (list fd) output
                                                          :arguments '(:wait 2) :seconds 60))))))
           (loop repeat 600 until (probe-file (merge-pathnames "reading" output)) do (sleep 0.1))
           (tuatara.io:append-to-file path (format nil "more~%"))
           (destructuring-bind (result failure outcome &rest rest) (sb-thread:join-thread thread)
             (declare (ignore rest))
             (false result)
             (is eq :changed outcome "~a" failure)
             (true (search "changed" failure) "~a" failure))))))))

(define-test (sandbox-call output-looked-through-within-limits)
  ;; more entries written than it may: said, and nothing it gave is taken; the links in it are gone all the same,
  ;; those past the limit too
  (with-sandbox-call-package (dir)
    (let ((output (namestring (ensure-directories-exist (merge-pathnames "out/" dir))))
          (tuatara.packages::*sandbox-call-most-entries* 50))
      (multiple-value-bind (result failure outcome) (tuatara:sandbox-call (sbxcall "many-files") '() output)
        (false result)
        (is eq :too-much outcome "~a" failure)
        (true (search "more than 50" failure) "~a" failure))
      (true (probe-file (concatenate 'string output "zz/deep/")))
      (dolist (link '("zzlink" "zz/deep/zzlink"))
        (false (tuatara.io:path-kind (concatenate 'string output link) :follow nil) "~a" link)))))

(define-test (sandbox-call links-gone-behind-locked-directories)
  ;; a directory left with permissions that keep its owner from listing or going through it hides no link in it, and
  ;; none in those after it
  (dolist (mode '(#o000 #o111 #o222 #o444 #o600))
    (with-test-directory (dir)
      (let ((root (tuatara.io:native dir)))
        (flet ((at (name) (concatenate 'string root name)))
          (dolist (name '("a" "m" "z"))
            (ensure-directories-exist (at (format nil "~a/sub/" name)))
            (sb-posix:symlink "/etc/passwd" (at (format nil "~a/link" name)))
            (sb-posix:symlink "/etc/passwd" (at (format nil "~a/sub/link" name))))
          (sb-posix:chmod (at "m/sub") mode)
          (sb-posix:chmod (at "m") mode)
          (is equal '(6 t) (multiple-value-list (tuatara.io:remove-special-entries root)) "~o" mode)
          (dolist (name '("a" "m" "z"))
            (is equal '("sub") (directory-names (at (format nil "~a/" name))) "~a, ~o" name mode)
            (is equal '() (directory-names (at (format nil "~a/sub/" name))) "~a, ~o" name mode)))))))

(define-test (sandbox-call progress-told-now-and-then)
  ;; lines saying how far it has got, coming as fast as they can be written, are passed on twenty times a second
  ;; at most, the first at once
  (let* ((told '())
         (line (tuatara.text:string-octets (format nil "progress 1~%")))
         (heard (tuatara.packages::sandbox-call-listener (lambda (value) (push value told))))
         (start (get-internal-real-time)))
    (loop repeat 2000 do (funcall heard line (length line)))
    (true (<= 1 (length told) (+ 2 (ceiling (* 20 (tuatara.runtime:seconds-since start))))) "~d" (length told))))

(define-test (sandbox-call picture-drawn-inside)
  ;; a function run shut in has a picture turned into pixels, by a program started in its own shut-in place;
  ;; the files that program was given are gone once it is done
  (with-sandbox-call-package (dir)
    (let ((picture (namestring (merge-pathnames "patch.png" dir)))
          (output (namestring (ensure-directories-exist (merge-pathnames "out/" dir)))))
      (uiop:run-program (list "magick" "-size" "8x6" "xc:#336699" picture))
      (multiple-value-bind (result failure outcome)
          (tuatara:sandbox-call (sbxcall "draw-picture") (list picture) output
                                :seconds 120 :memory (* 1024 1024 1024))
        (is eq :done outcome "~a" failure)
        (is equalp #(8 6 #(51 102 153) "gone") result)))))

(define-test (sandbox-call programs-run-inside)
  ;; inside, the sandbox is ready; a program started there sees nothing of the environment but its own,
  ;; and is stopped past its time, its processor time or its memory, as outside, or runs on given no time
  (with-sandbox-call-package (dir)
    (let ((output (namestring (ensure-directories-exist (merge-pathnames "out/" dir))))
          (start (get-internal-real-time)))
      (multiple-value-bind (result failure outcome)
          (tuatara:sandbox-call (sbxcall "run-inside") '() output :seconds 120 :memory (* 1024 1024 1024))
        (is eq :done outcome "~a" failure)
        (when (eq outcome :done)
          (destructuring-bind (status env sleep spin hog untimed) (coerce result 'list)
            (is equal "ready" status)
            (is equal "done" (aref env 0))
            (true (search "HOME=/tmp" (aref env 1)) "~a" (aref env 1))
            (false (search "TUATARA" (aref env 1)) "~a" (aref env 1))
            (is equal "timeout" (aref sleep 0) "~a" sleep)
            (true (member (aref spin 0) '("timeout" "failed") :test #'equal) "~a" spin)
            (is equal "failed" (aref hog 0))
            (false (search "kept" (aref hog 1)) "~a" hog)
            (is equal "done" (aref untimed 0) "~a" untimed)
            (is equal (format nil "untimed~%") (aref untimed 1)))))
      (true (< (- (get-internal-real-time) start) (* 60 internal-time-units-per-second))))))

(defun sandbox-call-inside (name)
  "Run the function NAME of the package sbxcall shut in, as the tests do: what
it returned, or why it gave nothing."
  (with-sandbox-call-package (dir)
    (multiple-value-bind (result failure outcome)
        (tuatara:sandbox-call (sbxcall name) '() (namestring (ensure-directories-exist (merge-pathnames "out/" dir)))
                              :seconds 120 :memory (* 1024 1024 1024))
      (is eq :done outcome "~a" failure)
      (if (eq outcome :done) result failure))))

(define-test (sandbox-call program-writes-only-its-own-directory)
  ;; a program started inside writes nowhere but a directory of its own, gone once it ends: a policy it
  ;; plants for ImageMagick is refused, and the next ImageMagick still refuses what Tuatara's policy refuses
  (is equalp #("done" "refused" "gone" "failed") (sandbox-call-inside "plant-policy")))

(define-test (sandbox-call policy-planted-refused)
  ;; with a policy planted where ImageMagick reads one, or Tuatara's directory for it there already,
  ;; ImageMagick is not run; what was made for it is taken away whole
  (is equalp #("failed" "gone" "refused" "refused") (sandbox-call-inside "guard-policy")))

(define-test (sandbox-call programs-left-behind-ended)
  ;; a program that leaves its process group and session, or one whose first thread has ended while
  ;; another runs, is ended once the program that started it is
  (is equalp #(0 0) (sandbox-call-inside "leave-behind")))

(define-test (sandbox-call program-changes-no-permissions)
  ;; a program started inside changes no permissions or times, and keeps to its process group
  (is equal "" (sandbox-call-inside "change-what-landlock-leaves")))

(define-test (sandbox-call program-writes-alone)
  ;; a directory a program started inside writes in is an empty one of its own
  (is equalp #("refused" "done" "written") (sandbox-call-inside "write-alone")))

(define-test (sandbox-call heap-told)
  ;; the heap a function run shut in has is told for the memory it is given, and is what it gets
  (is eql nil (tuatara:sandbox-call-heap nil))
  (is = (* 1024 1024 1024)
      (tuatara:sandbox-call-heap (+ (* 1024 1024 1024) tuatara.packages::*sandbox-call-heap-room*)))
  (is = (* 256 1024 1024) (tuatara:sandbox-call-heap (* 300 1024 1024)))
  (is equal "1024MB" (second (member "--dynamic-space-size"
                                     (tuatara.packages::own-program-shut-in
                                      (+ (* 1024 1024 1024) tuatara.packages::*sandbox-call-heap-room*))
                                     :test #'equal))))
