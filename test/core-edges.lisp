;;;; test/core-edges.lisp --- The core's edge cases: files, programs, text, threads and buffers.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test core-edges
  :description "Edge cases of the core below the editor's commands: a file that cannot be opened,
a program that will not end, data damaged or cut short, text that is not what it claims, and the
threads that do the work in the background.")

(defun octets-given (&rest octets)
  "OCTETS as a simple vector of octets."
  (coerce octets 'tuatara.text:octets))

(defun within-seconds (seconds function)
  "Call FUNCTION on a thread of its own: two values, what it returned and true,
or NIL and NIL when it has not returned within SECONDS (the thread is then
ended)."
  (let ((thread (sb-thread:make-thread function :name "core-edges bounded call")))
    (multiple-value-bind (result ended) (tuatara.runtime:thread-result thread seconds)
      (unless ended (sb-thread:terminate-thread thread))
      (values result ended))))

(defun processor-float-traps-p ()
  "True when this processor can trap a floating-point overflow: the trap,
once set, is there (many ARM processors have none)."
  (let ((modes (sb-int:get-floating-point-modes)))
    (unwind-protect
         (progn (sb-int:set-floating-point-modes :traps '(:overflow))
                (and (member :overflow (getf (sb-int:get-floating-point-modes) :traps)) t))
      (apply #'sb-int:set-floating-point-modes modes))))

(define-test (core-edges editor-runs-with-lisp-float-traps)
  ;; the editor has the float traps Lisp code is written for, whatever the thread that starts it masked (a
  ;; window's thread masks them all), and the starting thread has its own back after
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 10)) (inside nil) (made nil))
    (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
      (tuatara.command:run-editor f :start (lambda (editor)
                                             (declare (ignore editor))
                                             (setf inside (getf (sb-int:get-floating-point-modes) :traps)
                                                   ;; and a thread it makes
                                                   made (sb-thread:join-thread
                                                         (sb-thread:make-thread
                                                          (lambda ()
                                                            (getf (sb-int:get-floating-point-modes) :traps)))))))
      (is eq nil (getf (sb-int:get-floating-point-modes) :traps)))
    (if (processor-float-traps-p)
        (progn (is equal '(:divide-by-zero :invalid :overflow) (sort (copy-list inside) #'string<))
               (is equal '(:divide-by-zero :invalid :overflow) (sort (copy-list made) #'string<)))
        (skip "This processor has no floating-point traps" (true inside) (true made)))))

(define-test (core-edges float-error-named-by-what-overflowed)
  ;; a division by zero noted while the traps were masked, by a library say, does not name the overflow after
  (let ((zero (read-from-string "0d0")) (big (read-from-string "1d308")))
    (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
      (is = sb-ext:double-float-positive-infinity (/ 1d0 zero))
      (if (processor-float-traps-p)
          (is eq 'floating-point-overflow
              (tuatara.runtime:with-lisp-float-traps
                (handler-case (* big 10d0) (arithmetic-error (e) (type-of e)))))
          (skip "This processor has no floating-point traps" (true nil))))))

(define-test (core-edges appending-through-a-link-refused)
  ;; a link where the file should be is refused as a file error, not a type error
  (with-test-directory (dir)
    (let ((target (namestring (merge-pathnames "target" dir)))
          (link (namestring (merge-pathnames "journal" dir))))
      (put-file target "")
      (sb-posix:symlink target link)
      (fail (tuatara.io:append-to-file link "line") tuatara.io:file-system-error)
      (is string= "" (file-text target)))))

(define-test (core-edges program-output-ends-a-stubborn-program)
  ;; a program that will not end when asked, timed out, is killed with what it started
  (let ((mark (format nil "32.~d" (+ 100000 (random 900000)))))
    (multiple-value-bind (output ok)
        (tuatara.io:program-output (list (tuatara.io:find-program "sh") "-c"
                                         (format nil "trap '' TERM; sleep ~a & wait" mark))
                                   :seconds 1/2)
      (false output)
      (false ok))
    (true (gone-within mark 6))))

(define-test (core-edges program-output-reads-while-it-writes)
  ;; input larger than a pipe holds, given to a program that answers as it reads, is all read back
  (let ((input (make-string (* 1024 1024) :initial-element #\k)))
    (multiple-value-bind (output ok)
        (tuatara.io:program-output (list (tuatara.io:find-program "cat")) :input input :seconds 10)
      (true ok)
      (is = (length input) (length output)))))

;; a program that ends and leaves another holding its input unread: the input goes nowhere else, neither into a file
;; opened after nor on a thread left writing
(define-test (core-edges program-input-never-written-to-another-file)
  (with-test-directory (dir)
    (let ((mark (format nil "34.~d" (+ 100000 (random 900000))))
          (seen (namestring (merge-pathnames "seen" dir)))
          (opened '()))
      (flet ((path (i) (namestring (merge-pathnames (format nil "file-~d" i) dir))))
        (unwind-protect
             (progn
               (tuatara.io:program-output
                (list (tuatara.io:find-program "sh") "-c"
                      (format nil "(exec >/dev/null 2>&1; sleep 2; head -c 70000 >/dev/null; : > '~a'; sleep ~a) ~
                                   <&0 & exit 0"
                              seen mark))
                :input (make-string 1000000 :initial-element #\Z) :seconds 10)
               (false (find "program input" (sb-thread:list-all-threads)
                            :key #'sb-thread:thread-name :test #'equal)
                      "nothing is left writing it")
               ;; files opened now take the lowest descriptors free
               (dotimes (i 12)
                 (push (open (path i) :direction :output :element-type '(unsigned-byte 8)) opened))
               ;; the program left, which had not read all of it, is ended, never to take a part for the whole
               (true (gone-within mark 6))
               (sleep 5/2)
               (false (probe-file seen))
               (mapc #'close opened)
               (is equal (make-list 12 :initial-element 0)
                   (loop for i below 12 collect (length (tuatara.io:file-octets (path i))))))
          (mapc #'close opened)
          (kill-marked mark))))))

;; a program that left its session holds the pipes of the one a job runs: the job stopped, or the time up, ends the
;; reading of them and the writing to them, that program ended when it was reading what was still being written
(define-test (core-edges stopped-job-lets-go-of-pipes-another-holds)
  (let ((mark (format nil "35.~d" (+ 100000 (random 900000))))
        (input (tuatara.text:make-octets 1000000)))
    (labels ((command (rest)
               ;; the program left behind says it is there before the one started ends
               (list (tuatara.io:find-program "sh") "-c"
                     (format nil "setsid sh -c 'echo there; ~a sleep ~a' <&0 & exit 0" rest mark)))
             (stopped-within (rest write)
               ;; the seconds a job running it is stopped in
               (let* ((job (tuatara.defaults::work-later
                            nil "filtering"
                            (lambda ()
                              (tuatara.io:filter-through-program (command rest) write :job tuatara.runtime:*job*))
                            #'identity)))
                 (true (tuatara.runtime:wait-until (lambda () (plusp (processes-running mark))) 10) "it is there")
                 (sleep 1/2)
                 (is eq :running (tuatara.runtime:job-status job))
                 (let ((asked (get-internal-real-time)))
                   (tuatara.runtime:job-stop job)
                   (is eq :stopped (wait-for-status (lambda () (tuatara.runtime:job-status job)) 10))
                   (tuatara.runtime:forget-job job)
                   (tuatara.runtime:seconds-since asked)))))
      (unwind-protect
           (progn
             (true (< (stopped-within "" nil) 5) "its output held")
             (kill-marked mark)
             (true (gone-within mark 6))
             (true (< (stopped-within "exec >/dev/null 2>&1;" (lambda (fd) (tuatara.io:write-octets fd input))) 5)
                   "its input held")
             (kill-marked mark)
             (true (gone-within mark 6))
             ;; the time up, WRITE taking the end
             (let ((asked (get-internal-real-time)))
               (false (nth-value 2 (tuatara.io:filter-through-program
                                    (command "")
                                    (lambda (fd)
                                      (handler-case (tuatara.io:write-octets fd input)
                                        (tuatara.io:file-system-error () nil)))
                                    :seconds 1)))
               (true (< (tuatara.runtime:seconds-since asked) 6) "its time up")))
        (kill-marked mark)
        (true (gone-within mark 6))))))

(define-test (core-edges filter-left-early-leaves-nothing-reading)
  ;; an error of the function giving the input leaves no thread reading pipes that are closed
  (fail (tuatara.io:filter-through-program (list (tuatara.io:find-program "cat"))
                                           (lambda (fd) (declare (ignore fd)) (error "an input that fails"))))
  (false (find "program output" (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test #'equal)))

;; a program the time ran out on before it had started is ended as it starts, not left running
(define-test (core-edges program-output-not-taken-leaves-input-unread)
  ;; what a program prints not taken: one that ends well having read none of its input, which one it left behind
  ;; holds, has ended well, and is not waited for as long as it may take
  (let ((start (get-internal-real-time))
        (input (make-string (* 1024 1024) :initial-element #\a)))
    (is equal '(nil t)
        (multiple-value-list
         (tuatara.io:program-output (list (tuatara.io:find-program "sh") "-c" "exec 3<&0; sleep 6 <&3 & exit 0")
                                    :input input :capture nil :seconds 5)))
    (true (< (tuatara.runtime:seconds-since start) 4))))

(define-test (core-edges git-given-input-while-it-prints)
  ;; a git that prints more than a pipe holds before it reads what it is given is read meanwhile; stopped while it
  ;; reads nothing, it is not waited for
  (let ((input (make-string (* 1024 1024) :initial-element #\a)))
    (multiple-value-bind (octets ok)
        (tuatara.git::run-git-process (list "/bin/sh" "-c" "head -c 300000 /dev/zero; wc -c") nil :input input
                                      :seconds 20)
      (true ok)
      (is string= "1048576" (string-trim '(#\Space #\Newline) (tuatara.text:octets-string (subseq octets 300000)))))
    (let ((cancel (list nil)) (start (get-internal-real-time)))
      (tuatara.runtime:make-guarded-thread (lambda () (sleep 0.3) (setf (car cancel) t)) :name "stops it")
      (false (nth-value 1 (tuatara.git::run-git-process (list "/bin/sh" "-c" "exec sleep 15") nil
                                                        :input input :cancel cancel :seconds 12)))
      (true (< (tuatara.runtime:seconds-since start) 6)))))

(define-test (core-edges writing-elsewhere-is-not-stopped)
  ;; while what goes to a pipe is to stop, a file written on the same thread is written whole
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "beside.txt" dir))))
      (multiple-value-bind (from to) (sb-posix:pipe)
        (unwind-protect
             (tuatara.io::call-with-stoppable-writing
              to (constantly t)
              (lambda ()
                (let ((fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat) #o600)))
                  (unwind-protect (tuatara.io:write-octets fd (tuatara.text:string-octets "kia ora"))
                    (sb-posix:close fd)))
                (fail (tuatara.io:write-octets to (tuatara.text:string-octets "x")))))
          (sb-posix:close from)
          (sb-posix:close to)))
      (is string= "kia ora" (alexandria:read-file-into-string path)))))

(define-test (core-edges program-output-ends-one-started-late)
  (let ((mark (format nil "33.~d" (+ 100000 (random 900000)))))
    (sb-int:encapsulate 'tuatara.io:start-program 'started-late
                        (lambda (function &rest arguments)
                          (sleep 1)
                          (apply function arguments)))
    (unwind-protect
         (multiple-value-bind (output ok)
             (tuatara.io:program-output (list (tuatara.io:find-program "sh") "-c"
                                              (format nil "trap '' TERM; sleep ~a & wait" mark))
                                        :seconds 1/4)
           (false output)
           (false ok)
           ;; the start it was waiting on comes after the time is up
           (sleep 3/2)
           (true (gone-within mark 6)))
      (sb-int:unencapsulate 'tuatara.io:start-program 'started-late)
      (kill-marked mark))))

(defun core-edges-environment-host ()
  "A host whose programs are given one variable, CORE_EDGES=yes, and nothing else."
  (make-instance 'core-edges-host))

(defclass core-edges-host (tuatara.runtime:host) ()
  (:documentation "A host giving its programs the one variable CORE_EDGES=yes."))

(defmethod tuatara.io:host-program-environment ((host core-edges-host))
  "CORE_EDGES=yes alone."
  (list "CORE_EDGES=yes"))

(define-test (core-edges program-tied-to-editor-takes-callers-environment)
  ;; the variables of whom a program is for are taken where it is asked for, not on the starter thread
  (let* ((tuatara.runtime:*host* (core-edges-environment-host))
         (process (tuatara.io:start-program (list (tuatara.io:find-program "env")) :output :stream :with-editor t)))
    (unwind-protect
         (let ((text (tuatara.text:octets-string (tuatara.io::read-stream-octets (sb-ext:process-output process)))))
           (true (search "CORE_EDGES=yes" text) "~s" text))
      (tuatara.io:done-with-program process))))

(define-test (core-edges threads-and-programs-started-one-at-a-time)
  ;; a program and a thread started at once stopped the whole editor when memory was collected just then
  (let* ((started (list 0))
         (starters (tuatara.runtime:starting-alone
                     (prog1 (list (sb-thread:make-thread
                                   (lambda ()
                                     (let ((thread (tuatara.runtime:make-guarded-thread (constantly 1))))
                                       (sb-ext:atomic-incf (car started))
                                       (sb-thread:join-thread thread))))
                                  (sb-thread:make-thread
                                   (lambda ()
                                     (let ((process (tuatara.io:start-program (list (tuatara.io:find-program "true")))))
                                       (sb-ext:atomic-incf (car started))
                                       (tuatara.io:done-with-program process)))))
                       (sleep 0.2)
                       (is = 0 (car started))))))
    (dolist (starter starters) (sb-thread:join-thread starter :timeout 10))
    (is = 2 (car started))))

(defmacro core-edges-seconds (&body body)
  "The seconds BODY takes."
  `(let ((begun (get-internal-real-time)))
     ,@body
     (tuatara.runtime:seconds-since begun)))

(define-test (core-edges a-start-that-hangs-holds-the-others-up-once)
  ;; a program in a directory on a drive that does not answer held up every thread started after it
  (let* ((go-on (sb-thread:make-semaphore)) (going (sb-thread:make-semaphore)) (alone nil)
         (hanging (sb-thread:make-thread
                   (lambda ()
                     (tuatara.runtime:starting-alone
                       (sb-thread:signal-semaphore going)
                       (sb-thread:wait-on-semaphore go-on :timeout 5))))))
    (sb-thread:wait-on-semaphore going :timeout 5)
    (flet ((start () (sb-thread:join-thread (tuatara.runtime:make-guarded-thread (constantly 1)) :timeout 5)))
      (true (< 0.3 (core-edges-seconds (start)) 2))
      (true (< (core-edges-seconds (loop repeat 20 do (start))) 0.3)))
    ;; ended while another start is under way, it does not let a third in beside that
    (tuatara.runtime:starting-alone
      (let ((third nil))
        (sb-thread:signal-semaphore go-on)
        (sb-thread:join-thread hanging :timeout 5)
        (setf third (sb-thread:make-thread (lambda () (tuatara.runtime:starting-alone (setf alone t)))))
        (sleep 0.1)
        (false alone)
        (setf hanging third)))
    (sb-thread:join-thread hanging :timeout 5)
    (true alone)))

(define-test (core-edges a-program-waiting-for-another-is-started-alone)
  ;; it waits for the program before it outside its own start, so that no thread is started beside its fork
  (let ((first t) (alone '()) (at-once '()) (count (list 0)))
    (flet ((start ()
             (sb-thread:make-thread
              (lambda ()
                (tuatara.io:done-with-program
                 (tuatara.io:start-program (list (tuatara.io:find-program "true"))))))))
      (sb-int:encapsulate 'sb-ext:run-program 'looked-at
                          (lambda (function &rest arguments)
                            (let ((start tuatara.runtime::**start**))
                              (push (and start (eq sb-thread:*current-thread* (tuatara.runtime::start-thread start)))
                                    alone))
                            (push (1+ (sb-ext:atomic-incf (car count))) at-once)
                            (when (shiftf first nil) (sleep 1.5))
                            (unwind-protect (apply function arguments)
                              (sb-ext:atomic-decf (car count)))))
      (unwind-protect
           (let ((starters (list (start) (progn (sleep 0.1) (start)))))
             (loop while (some #'sb-thread:thread-alive-p starters)
                   do (sb-thread:join-thread (tuatara.runtime:make-guarded-thread (constantly 1)) :timeout 5)))
        (sb-int:unencapsulate 'sb-ext:run-program 'looked-at))
      (is equal '(t t) alone)
      (is equal '(1 1) at-once))))

(define-test (core-edges calls-made-later)
  (let ((made '()) (lock (sb-thread:make-mutex)) (threads '()) (slow (sb-thread:make-semaphore)))
    (flet ((later (seconds what &rest more)
             (apply #'tuatara.runtime:call-later
                    seconds (lambda ()
                              (sb-thread:with-mutex (lock)
                                (pushnew sb-thread:*current-thread* threads)
                                (push what made)))
                    more))
           (made-p (what) (find what made)))
      ;; in the order they are due, but for one cancelled; one that takes long or fails is nothing to the others
      (tuatara.runtime:call-later 0.01 (lambda () (sb-thread:wait-on-semaphore slow :timeout 10) (push :slow made)))
      (tuatara.runtime:call-later 0.02 (lambda () (error "This call fails")))
      (later 0.3 :third)
      (later 0.1 :first)
      (later 0.2 :second)
      (tuatara.runtime:cancel-call (later 0.15 :cancelled))
      (tuatara.runtime:cancel-call nil)
      (true (tuatara.runtime:wait-until (lambda () (made-p :third)) 5))
      (is equal '(:third :second :first) made)
      (sb-thread:signal-semaphore slow)
      (true (tuatara.runtime:wait-until (lambda () (made-p :slow)) 5))
      ;; again and again, until cancelled
      (let ((call (later 0.01 :again :every 0.01)))
        (true (tuatara.runtime:wait-until (lambda () (< 20 (count :again made))) 10))
        (tuatara.runtime:cancel-call call)
        (sleep 0.1)
        (let ((count (count :again made)))
          (sleep 0.1)
          (is = count (count :again made))))
      ;; many made no thread each
      (true (<= (length threads) 4) "~d threads" (length threads))
      ;; the caller's secret is not the call's
      (let ((secret :unknown))
        (let ((tuatara.runtime:*secret-at-hand* t))
          (tuatara.runtime:call-later 0 (lambda () (setf secret tuatara.runtime:*secret-at-hand*))))
        (true (tuatara.runtime:wait-until (lambda () (not (eq secret :unknown))) 5))
        (false secret)))))

(define-test (core-edges calls-made-later-cost-nothing-at-rest)
  (let ((done nil))
    (tuatara.runtime:call-later 0 (lambda () (setf done t)))
    (tuatara.runtime:wait-until (lambda () done) 5)
    ;; what other tests left to be said is said
    (true (tuatara.runtime:wait-until (lambda () (null tuatara.runtime::**timed-calls**)) 5))
    (sleep 0.2)
    (flet ((woken ()
             (loop for thread in (sb-thread:list-all-threads)
                   when (equal "tuatara timed calls" (sb-thread:thread-name thread))
                     collect (with-open-file (in (format nil "/proc/self/task/~d/status"
                                                         (sb-thread:thread-os-tid thread)))
                               (loop for line = (read-line in nil) while line
                                     when (search "voluntary_ctxt_switches" line) collect line)))))
      (let ((before (woken)))
        (true before)
        (sleep 1)
        (is equal before (woken))))))

(define-test (core-edges xml-declarations-passed-over-whole)
  ;; a ] in a quoted value, a quote in a comment of the DTD or in an instruction, ends nothing early
  (dolist (head (list "<!DOCTYPE x [ <!ENTITY a \"]>x<fake>y\"> <!ELEMENT b ANY> ]>"
                      "<!DOCTYPE x [ <!-- don't --> <!ENTITY a ']>'> ]>"
                      "<?pi don't?><!DOCTYPE x SYSTEM \"a>b\">"))
    (let ((tree (tuatara.text:xml-parse (format nil "~a<r>t</r>" head))))
      (is equal '("r") (mapcar #'first (tuatara.text:xml-children tree)) "~a" head)
      (is string= "t" (tuatara.text:xml-all-text tree) "~a" head))))

(define-test (core-edges damaged-packed-data-refused)
  ;; a stored block whose length and its check differ is damaged
  (fail (tuatara.io:inflate (octets-given 1 3 0 0 0 97 98 99)) tuatara.io:zip-error)
  (is equalp (octets-given 97 98 99) (tuatara.io:inflate (octets-given 1 3 0 #xFC #xFF 97 98 99)))
  ;; where the data ends is told too, whatever stands after it, though octets were read ahead
  (is = 8 (nth-value 1 (tuatara.io:inflate (octets-given 1 3 0 #xFC #xFF 97 98 99 7 7))))
  (is = 3 (nth-value 1 (tuatara.io:inflate (octets-given #x4B #x04 #x00 7 7 7 7))))
  ;; a size of 0 said beforehand still grows to what the data holds, within the limit
  (is equalp (octets-given 97 98 99) (tuatara.io:inflate (octets-given 1 3 0 #xFC #xFF 97 98 99) :size 0 :limit 100))
  (fail (tuatara.io:inflate (octets-given 1 3 0 #xFC #xFF 97 98 99) :size 0 :limit 2) tuatara.io:zip-error))

(define-test (core-edges deflated-data-of-a-false-size)
  ;; no more room is made for data than it could fill, whatever size its file claims; a true one is taken as it is
  (let ((before (sb-ext:get-bytes-consed)))
    (is equalp (octets-given 97 98 99)
        (tuatara.io:inflate (octets-given 1 3 0 #xFC #xFF 97 98 99) :size (expt 2 28) :limit (expt 2 28)))
    (true (< (- (sb-ext:get-bytes-consed) before) (expt 2 24))))
  (let ((zeros (make-array 1000000 :element-type '(unsigned-byte 8) :initial-element 0)))
    (is equalp zeros (tuatara.io:inflate (tuatara.io::deflate zeros) :size 1000000))))

(define-test (core-edges too-much-to-deflate-said)
  (fail (tuatara.io::deflate (octets-given 1 2 3) :end (expt 2 31)) tuatara.io:zip-error))

(define-test (core-edges inflate-refuses-a-block-with-no-end)
  ;; a block whose codes give the end of the block no code is damaged, and says so rather than reading on
  (let ((writer (tuatara.io::make-bit-writer 64)))
    (flet ((bits (value count) (tuatara.io::write-bits writer value count)))
      (bits 1 1) (bits 2 2) (bits 0 5) (bits 0 5) (bits 14 4)
      ;; the code of the code lengths: 18 and 1 one bit each (1 is 0, 18 is 1)
      (dotimes (i 18) (bits (if (member i '(2 17)) 1 0) 3))
      ;; literals 0 and 1 one bit each, the other 256 lengths 0: the end of the block among them
      (bits 0 1) (bits 0 1) (bits 1 1) (bits 127 7) (bits 1 1) (bits 107 7)
      (dotimes (i 40) (bits 0 8)))
    (let ((words (handler-case (progn (tuatara.io:inflate (subseq (tuatara.io::bit-writer-octets writer)
                                                                  0 (tuatara.io::bit-writer-fill writer))
                                                          :limit 1000)
                                      "unpacked")
                   (tuatara.io:zip-error (condition) (princ-to-string condition)))))
      (true (search "no code ends the block" words) "said ~a" words))))

(define-test (core-edges lease-break-pipe-made-once)
  ;; threads taking their first leases at once make one wake pipe between them, the one the keeper waits on;
  ;; the system's signal wakes the pipe in place
  (with-test-directory (dir)
    (let* ((path (namestring (put-file (merge-pathnames "leased.txt" dir) "text")))
           (lock (sb-thread:make-mutex)) (made 0)
           (before (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                     (unwind-protect (when (tuatara.io:take-read-lease fd) (tuatara.io:release-lease fd))
                       (sb-posix:close fd))
                     tuatara.io::*lease-break-pipe*)))
      (sb-int:encapsulate 'tuatara.io:make-wake-pipe 'slow
                          (lambda (original)
                            (sb-thread:with-mutex (lock) (incf made))
                            (sleep 0.2)
                            (funcall original)))
      (unwind-protect
           (progn
             (setf tuatara.io::*lease-break-pipe* nil)
             (mapc #'sb-thread:join-thread
                   (loop repeat 2
                         collect (sb-thread:make-thread
                                  (lambda ()
                                    (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                                      (unwind-protect (when (tuatara.io:take-read-lease fd)
                                                        (tuatara.io:release-lease fd))
                                        (sb-posix:close fd)))))))
             (is = 1 made)
             (true tuatara.io::*lease-break-pipe*))
        (sb-int:unencapsulate 'tuatara.io:make-wake-pipe 'slow)
        ;; the session's own pipe put back, the one made here closed
        (let ((made-here tuatara.io::*lease-break-pipe*))
          (setf tuatara.io::*lease-break-pipe* before)
          (when (and made-here (not (eq made-here before)))
            (tuatara.io:close-wake-pipe made-here)))
        ;; the wake itself is looked for, not what is left in the pipe: a lease keeper still watching a file an
        ;; earlier test visited empties the pipe as soon as it is woken
        (let ((woken nil))
          (sb-int:encapsulate 'tuatara.io:wake 'seen
                              (lambda (original pipe)
                                (when (eq pipe before) (setf woken t))
                                (funcall original pipe)))
          (unwind-protect
               (progn (sb-posix:kill (sb-posix:getpid) sb-unix:sigio)
                      (true (tuatara.runtime:wait-until (lambda () woken) 2)))
            (sb-int:unencapsulate 'tuatara.io:wake 'seen)))))))

(define-test (core-edges delete-tree-stopped-says-so)
  ;; a delete stopped part way through a tree says it did not finish, and what is left stays
  (with-test-directory (dir)
    (let ((top (namestring (merge-pathnames "tree/" dir))) (cancel (list nil)))
      (ensure-directories-exist top)
      (dotimes (i 3) (put-file (merge-pathnames (format nil "tree/~d.txt" i) dir) "x"))
      (sb-int:encapsulate 'tuatara.io::remove-entry-at 'stop
                          (lambda (original &rest arguments)
                            (prog1 (apply original arguments) (setf (car cancel) t))))
      (unwind-protect (false (tuatara.io:delete-tree top :cancel cancel))
        (sb-int:unencapsulate 'tuatara.io::remove-entry-at 'stop))
      (true (tuatara.io:path-stamp top))
      (true (tuatara.io:delete-tree top))
      (false (tuatara.io:path-stamp top)))))

;; a directory shown a second time inside a tree (mount --bind) has the tree's own device number
(define-test (core-edges directory-shown-twice-left-alone)
  ;; nothing in it is deleted with the tree, or by the place it is shown at; a tree with evidence shown in it, or
  ;; part of some, or what holds some, or what is shown elsewhere as evidence, is refused before anything of it is
  ;; deleted; of two directories mounted at one place the last is written, and one hidden by a later mount above it
  ;; is not; a move to another drive copies nothing then; what a pattern marks is told where its drive is mounted a
  ;; second time too
  (let ((own '("unshare" "--user" "--map-root-user" "--mount")))
    (if (zerop (nth-value 2 (uiop:run-program (append own '("true")) :ignore-error-status t)))
        (surviving (shown "all" :script "test/core-edges/bind-mounts.lisp" :within own)
          (loop for (tried outcome) in '((:shown-in-tree :failed) (:shown-itself :failed)
                                         (:mounted-late :failed) (:put-there-late :failed)
                                         (:hidden-by-a-later-mount :refused) (:source-of-evidence-in-tree :refused)
                                         (:evidence-in-tree :refused) (:part-of-evidence-in-tree :refused)
                                         (:above-evidence-in-tree :refused) (:last-of-two-mounts :refused)
                                         (:pattern-in-tree :refused)
                                         (:marked-by-a-pattern :refused) (:inside-what-a-pattern-marks :refused)
                                         (:no-evidence-beside-it nil))
                do (is equal (list outcome t) (getf shown tried) "~a" tried))
          (dolist (tried '(:moved-to-another-drive :file-moved-to-another-drive))
            (is equal '(:failed t nil) (getf shown tried) "~a" tried)))
        (skip "this system gives no mount namespace to a program of yours" (true t)))))

(define-test (core-edges parent-path-parts-as-the-system-does)
  ;; the directory a name is in, a / at its end not counted; a name with no / is in the directory at hand
  (loop for (path parent) in '(("/" "/") ("/a" "/") ("/a/" "/") ("/a/b" "/a/") ("/a/b//" "/a/") ("a/b" "a/")
                               ("a" "./") ("./" "./"))
        do (is string= parent (tuatara.io:parent-path path) "~s" path)))

(define-test (core-edges climbing-from-a-relative-name-ends)
  ;; a name with no / at its start climbs to ./ and stops there, as one from the root stops at /
  (loop for path in '("/" "./" ".") do (true (tuatara.io:top-path-p path) "~s" path))
  (loop for path in '("/a" "a" "a/b/") do (false (tuatara.io:top-path-p path) "~s" path))
  (with-test-directory (directory)
    (let ((was (sb-posix:getcwd)))
      (sb-posix:chdir (tuatara.io:native directory))
      (unwind-protect
           (is eq nil (handler-case (sb-ext:with-timeout 10
                                      (tuatara.defaults::origin-marked-place "no-such-place/below/it"))
                        (sb-ext:timeout () :never-ended)))
        (sb-posix:chdir was)))))

(define-test (core-edges inflate-stored-block-after-short-codes)
  ;; zlib's streams for 33 to 40 letters a, Huffman codes only, flushed, then xyz: a Huffman block whose codes are a
  ;; bit long, ending at each of the eight places in an octet, followed by an empty stored block
  (loop for k from 33
        for hex in '("04c18100000000009056ff1300000000100000ffffaba8ac0200"
                     "04c18100000000009056ff130000000020000000ffffaba8ac0200"
                     "04c18100000000009056ff130000000040000000ffffaba8ac0200"
                     "04c18100000000009056ff130000000080000000ffffaba8ac0200"
                     "04c18100000000009056ff130000000000010000ffffaba8ac0200"
                     "04c18100000000009056ff130000000000020000ffffaba8ac0200"
                     "04c18100000000009056ff130000000000040000ffffaba8ac0200"
                     "04c18100000000009056ff130000000000080000ffffaba8ac0200")
        do (let ((packed (apply #'octets-given (loop for i from 0 below (length hex) by 2
                                                     collect (parse-integer hex :start i :end (+ i 2) :radix 16)))))
             (is equalp (map 'tuatara.text:octets #'char-code (concatenate 'string (make-string k :initial-element #\a) "xyz"))
                 (tuatara.io:inflate packed) "~d letters" k))))

(define-test (core-edges inflate-reads-codes-quickly)
  ;; packed text is unpacked at more than 27 MB a second, short codes looked up and long ones read bit by bit
  (let* ((n (* 4 1024 1024))
         (state (sb-ext:seed-random-state 20261130))
         (text (let ((v (tuatara.text:make-octets n)))
                 (dotimes (i n v) (setf (aref v i) (+ 97 (random 20 state))))))
         (packed (tuatara.io:deflate text))
         ;; a few octets very often, the rest seldom: codes longer than the table's
         (skewed (let ((v (tuatara.text:make-octets 200000)))
                   (dotimes (i (length v) v)
                     (setf (aref v i) (min 255 (loop for k from 0 while (zerop (random 2 state)) finally (return k))))))))
    (is equalp skewed (tuatara.io:inflate (tuatara.io:deflate skewed)))
    (is equalp text (tuatara.io:inflate packed :size n))
    (let ((fastest (loop repeat 3
                         minimize (let ((start (monotonic-seconds)))
                                    (tuatara.io:inflate packed :size n)
                                    (- (monotonic-seconds) start)))))
      (true (< fastest 0.15) "~,3f s for 4 MB" fastest))))

(define-test (core-edges old-bmp-header-read)
  ;; a BMP with the 12-octet header holds its width and height in two octets each
  (let ((o (make-array 26 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace o (octets-given 66 77))
    (setf (aref o 14) 12 (aref o 18) #x2C (aref o 19) 1 (aref o 20) #xC8 (aref o 22) 1 (aref o 24) 24)
    (is equal '(300 200) (multiple-value-list (tuatara.io::bmp-size o)))))

(define-test (core-edges unfinished-control-sequence-ends-at-control)
  (let ((e (string #\Escape)))
    (flet ((end (text) (multiple-value-list (tuatara.text:escape-sequence-end text 0))))
      ;; the line end after an unfinished sequence is not taken into it, nor anything after
      (is equal '(3 nil 2 3) (end (format nil "~a[1~%bold" e)))
      (is equal '(2 nil 2 2) (end (format nil "~a[" e)))
      (is equal '(4 #\m 2 3) (end (format nil "~a[1mx" e))))))

(define-test (core-edges markup-after-a-byte-order-mark)
  ;; XML, HTML and SVG are told after a byte order mark as before; plain text after one stays that
  (flet ((kind (text) (nth-value 1 (tuatara.io:octets-kind
                                    (concatenate '(vector (unsigned-byte 8)) '(#xEF #xBB #xBF) (to-octets text))))))
    (is eq :xml (kind "<?xml version=\"1.0\"?><a/>"))
    (is eq :html (kind "<!doctype html><p>"))
    (is eq :svg (kind (format nil "~%<svg xmlns=\"x\">")))
    (is eq :utf-8 (kind "text"))
    (is eq :utf-8 (kind ""))))

(define-test (core-edges strings-and-counts)
  ;; a string is not an array of JSON
  (false (tuatara.text:json-get "abc" 1))
  (is = 2 (tuatara.text:json-get (vector 1 2) 1))
  ;; an empty needle stands nowhere, and the count ends
  (multiple-value-bind (count ended) (within-seconds 2 (lambda () (tuatara.text:count-substring "" "abc")))
    (true ended)
    (is eql 0 count))
  (is = 2 (tuatara.text:count-substring "ab" "abcab")))

(define-test (core-edges html-fetches-counted)
  ;; what a page would fetch, from the internet and from beside it; what is written in it is neither
  (loop for (internet beside html)
          in '((0 0 "<p>src and url are words</p><a href=\"https://example.org/\">a link</a>")
               (2 0 "<img src=\"https://example.org/a.png\"><img src=//example.org/b>")
               (1 0 "<p style=\"background:url('http://x/')\">")
               (0 2 "<img src=\"files/a.png\"><link rel=stylesheet href='s.css'>")
               (0 1 "<style>@import \"t.css\";</style>")
               (0 0 "<img src=\"cid:one\"><img src=\"\"><use href=\"#a\">")
               ;; the comma in data written in the page parts no addresses
               (0 0 "<img src=\"data:image/png;base64,AAAA\"><img src='data:image/svg+xml,//x'>")
               (0 0 "<p style=\"background:url(data:image/png;base64,AAAA)\">")
               ;; a slash or a colon written as an entity is read as a browser reads it
               (2 0 "<img src=\"https&colon;&sol;&sol;example.org/a\"><img src=\"&#47;&#x2f;example.org/b\">")
               (2 0 "<img src=\"&#47&#47example.org/a\"><img src=\"https&#58//example.org/b\">")
               ;; a backslash is a slash, http: needs none after it, a line break within it is passed over
               (4 0 "<img src=\"\\\\e\\a\"><img src=\"https:/e/a\"><img src=\"https:\\\\e\\a\"><img src=\"ht
tps://e/a\">")
               (1 0 "<p style='background:image-set(\"https://example.org/a.png\" 1x)'>")
               ;; a base on the internet puts there what names no machine
               (2 0 "<base href=\"https://example.org/\"><img src=\"a.png\"><img src=\"b.png\">")
               (0 1 "<base href=\"sub/\"><img src=\"a.png\">")
               ;; several addresses in one attribute, each kind counted once
               (1 1 "<img srcset=\"//example.org/a.png 1x, b.png 2x\">"))
        do (is equal (list internet beside) (multiple-value-list (tuatara.text:html-fetches html)) "~a" html)))

(define-test (core-edges html-fetches-in-linear-time)
  ;; attributes never closed: ten times the text takes nowhere near a hundred times as long
  (flet ((seconds (count)
           (let ((html (with-output-to-string (out) (loop repeat count do (write-string "<link src=\"a, " out))))
                 (start (get-internal-real-time)))
             (tuatara.text:html-fetches html)
             (/ (- (get-internal-real-time) start) internal-time-units-per-second))))
    (seconds 1000)
    (true (< (seconds 100000) 5))))

(define-test (core-edges xml-read-exactly)
  ;; a character's number is digits alone, never 0
  (is string= "A" (tuatara.text:xml-entity "#65"))
  (is string= "A" (tuatara.text:xml-entity "#x41"))
  ;; a number may have any zeros before it, and is read however long that makes it
  (is string= "A &#0; &#x110000; &#" (tuatara.text:xml-text-value "&#x000000000000000041; &#0; &#x110000; &#"))
  (dolist (name '("#+65" "# 65" "#x 41" "#0" "#x0" "#" "#x"))
    (false (tuatara.text:xml-entity name) "~s" name))
  ;; a tag's name ends at any blank, a return or a form feed too
  (let ((xml (format nil "<w:body><w:p~cw:x=\"1\">one</w:p><w:p~a>two</w:p></w:body>" #\Return #\Page)))
    (is = 2 (length (tuatara.text:xml-elements xml "w:p")))
    (is equal '("w:p" "w:p") (mapcar #'first (tuatara.text:xml-top-elements xml 8 (- (length xml) 9))))))

(define-test (core-edges xml-closing-tag-with-blanks)
  ;; blanks before a closing tag's > close the element, as XML-PARSE reads it, and the elements after it are found
  (let ((xml "<a><w:p>one</w:p ><w:p>two</w:p></a>"))
    (is equal '((3 . 18) (18 . 32)) (tuatara.text:xml-elements xml "w:p"))
    (is = 2 (length (tuatara.text:xml-find-all (tuatara.text:xml-parse xml) "w:p")))
    (is string= "one" (tuatara.text:xml-element-inside xml (tuatara.text:xml-element xml "w:p")))))

(define-test (core-edges xml-value-not-in-comments)
  ;; an attribute is read from an element, never from one within a comment or a CDATA section
  (is string= "seen" (tuatara.text:xml-value "<a><!-- <w:b w:val=\"hidden\"/> --><w:b w:val=\"seen\"/></a>" "w:b"))
  (is string= "seen" (tuatara.text:xml-value "<a><![CDATA[<w:b w:val=\"hidden\"/>]]><w:b w:val=\"seen\"/></a>" "w:b"))
  (false (tuatara.text:xml-value "<a><!-- <w:b w:val=\"hidden\"/> --></a>" "w:b")))

(define-test (core-edges xml-first-text-without-blanks)
  ;; a title written on a line of its own keeps none of the line breaks and indentation around it
  (is string= "Report" (tuatara.text:xml-first-text
                        (tuatara.text:xml-parse (format nil "<r><dc:title>~%  Report~%</dc:title></r>")) "dc:title")))

(define-test (core-edges decimals-held-to-their-digits)
  ;; no more digits than allowed, with a point or without
  (is = 123456789012 (tuatara.text:parse-decimal "123456789012"))
  (false (tuatara.text:parse-decimal "1234567890123"))
  (false (tuatara.text:parse-decimal "123456789012.3"))
  (is = 1234567890123/10 (tuatara.text:parse-decimal "123456789012.3" :most-digits 13)))

(define-test (core-edges sizes-rounded-into-the-next-unit)
  ;; a size that rounds up to a whole unit is written in that unit
  (is string= "1.0 MB" (tuatara.text:octets-words 999990))
  (is string= "1.0 MiB" (tuatara.text:octets-words 1048575 :binary t))
  (is string= "999.9 kB" (tuatara.text:octets-words 999949))
  (is string= "950 B" (tuatara.text:octets-words 950))
  (is string= "12.3 MB" (tuatara.text:octets-words 12345678)))

(define-test (core-edges utf-16-charset-follows-its-mark)
  ;; text labelled utf-16 is read in the order its byte-order mark says, the mark left out
  (flet ((text (charset &rest octets)
           (tuatara.text:charset-text (coerce octets '(simple-array (unsigned-byte 8) (*))) charset)))
    (is string= "Hi" (text "utf-16" #xFE #xFF 0 72 0 105))
    (is string= "Hi" (text "utf-16" #xFF #xFE 72 0 105 0))
    (is string= "Hi" (text "utf-16" 72 0 105 0))
    (is string= "Hi" (text "utf-16be" 0 72 0 105))
    (is string= "Hi" (text "unicode" #xFE #xFF 0 72 0 105))))

(define-test (core-edges indentation-and-blank-lines)
  ;; a line's indentation ends at its first character that is no space or tab, a blank line's at its end
  (is = 3 (tuatara.text:indentation-end (format nil " ~c x" #\Tab)))
  (is = 2 (tuatara.text:indentation-end "  "))
  (is = 5 (tuatara.text:indentation-end "ab   cd" 2))
  (is = 4 (tuatara.text:indentation-end "ab   cd" 2 4))
  (true (tuatara.text:blank-text-p (format nil " ~c " #\Tab)))
  (false (tuatara.text:blank-text-p " x ")))

(define-test (core-edges bitcoin-address-leading-ones-counted)
  ;; an address has as many leading 1s as zero octets before the rest: without its 1 it is none
  (true (tuatara.syntax::base58check-address-p "13y9hye9KKLkLGEeov48RY79eMauWfpRCP" 34))
  (false (tuatara.syntax::base58check-address-p "3y9hye9KKLkLGEeov48RY79eMauWfpRCP" 33)))

(define-test (core-edges named-pattern-name-without-line-end)
  ;; a named pattern's name is small letters and digits alone, no line end after them
  (fail (tuatara-user:define-named-pattern (format nil "abc~%") "a" "a")))

(defun open-descriptors ()
  "How many file descriptors this process has open."
  (length (directory "/proc/self/fd/*" :resolve-symlinks nil)))

(define-test (core-edges save-new-file-closed-once)
  ;; a close of the new file that fails is not tried again: the number may be another's file by then
  (with-test-directory (dir)
    (let ((target (namestring (merge-pathnames "saved.txt" dir)))
          (closed nil)
          (again '()))
      (sb-int:encapsulate 'tuatara.io::close-written-fd 'failing
                          (lambda (original fd path)
                            (setf closed fd)
                            (funcall original fd path)
                            (tuatara.io::fail "close" path sb-posix:eio)))
      (sb-int:encapsulate 'tuatara.runtime:close-fd-quietly 'seen
                          (lambda (original fd &rest arguments) (push fd again) (apply original fd arguments)))
      (unwind-protect
           (fail (tuatara.io::write-by-rename (tuatara.text:string->rope "text") target nil)
                 tuatara.io:file-system-error)
        (sb-int:unencapsulate 'tuatara.io::close-written-fd 'failing)
        (sb-int:unencapsulate 'tuatara.runtime:close-fd-quietly 'seen))
      (true closed)
      (false (member closed again)))))

(define-test (core-edges save-let-go-on-any-condition)
  ;; a save ended by a condition that is no error (memory run out) leaves no descriptor open
  (with-test-directory (dir)
    (let ((target (namestring (merge-pathnames "saved.txt" dir)))
          (before (open-descriptors)))
      (sb-int:encapsulate 'tuatara.io::write-rope 'short
                          (lambda (original &rest arguments)
                            (declare (ignore original arguments))
                            (error 'storage-condition)))
      (unwind-protect
           (handler-case (tuatara.io::write-by-rename (tuatara.text:string->rope "text") target nil)
             (storage-condition () nil))
        (sb-int:unencapsulate 'tuatara.io::write-rope 'short))
      (is = before (open-descriptors))
      (is equal '() (directory (merge-pathnames "*.*" dir))))))

(define-test (core-edges xml-escape-double-quotes)
  ;; values are written between double quotes, so only the double quote becomes an entity
  (is string= "a'b &quot;c&quot; &amp; &lt;d&gt;" (tuatara.text:xml-escape "a'b \"c\" & <d>")))

(define-test (core-edges read-only-splice-refused-before-counting)
  ;; a splice of a read-only buffer is refused before its lines are counted
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "big.txt" dir))))
      (put-file path (format nil "one~%two~%three~%"))
      (let* ((tuatara.runtime:*host* (make-instance 'tuatara.runtime:host))
             (b (tuatara.buffer:make-buffer "core-edges splice" :text (tuatara.text:open-file-rope path))))
        (unwind-protect
             (progn
               (false (tuatara.buffer:buffer-indexed-p b))
               (setf (tuatara.buffer:buffer-read-only-p b) t)
               (fail (tuatara.buffer:buffer-splice b 0 3 nil))
               (fail (tuatara.buffer:buffer-splice-spans b '((0 . 3)) nil))
               (false (tuatara.buffer:buffer-indexed-p b) "the lines not counted for a refusal"))
          (tuatara.buffer:kill-buffer b))))))

(define-test (core-edges refused-undo-keeps-held-count)
  ;; an undo or redo of the only group refused leaves what the history holds as it was
  (let ((b (tuatara.buffer:make-buffer "core-edges held" :text "abc")))
    (unwind-protect
         (flet ((refusing (buffer edits)
                  (declare (ignore buffer edits))
                  (error "Not changed: refused")))
           (tuatara.buffer:buffer-insert b 0 "x")
           (let ((held (tuatara.buffer::buffer-undo-held b)))
             (true (plusp held))
             (let ((tuatara.buffer:*before-edit-functions* (list #'refusing)))
               (fail (tuatara.buffer:buffer-undo b)))
             (is = held (tuatara.buffer::buffer-undo-held b))
             (tuatara.buffer:buffer-undo b)
             (let ((redo-held (tuatara.buffer::buffer-redo-held b)))
               (true (plusp redo-held))
               (let ((tuatara.buffer:*before-edit-functions* (list #'refusing)))
                 (fail (tuatara.buffer:buffer-redo b)))
               (is = redo-held (tuatara.buffer::buffer-redo-held b)))))
      (tuatara.buffer:kill-buffer b))))

(define-test (core-edges revert-asks-before-edit-once)
  ;; reverting asks those who may refuse a change once, before the file is read
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "asked.txt" dir))) (asked 0))
      (put-file path "one")
      (with-visited (b path)
        (let ((tuatara.buffer:*before-edit-functions*
                (list (lambda (buffer edits) (declare (ignore edits)) (when (eq buffer b) (incf asked))))))
          (tuatara.io:revert-buffer-file b))
        (is = 1 asked)))))

(define-test (core-edges program-path-read-as-written)
  ;; a program standing in a directory whose name holds [ or * is found where it stands
  (let ((kept sb-ext:*runtime-pathname*))
    (unwind-protect
         (let ((beside (progn (setf sb-ext:*runtime-pathname* "/tmp/a[b]*/bin/tuatara")
                              (first (tuatara.runtime:resource-directories "share/" "data/")))))
           (false (wild-pathname-p beside))
           (is string= "/tmp/a[b]*/bin/share/" (sb-ext:native-namestring beside)))
      (setf sb-ext:*runtime-pathname* kept))))

(define-test (core-edges long-lived-threads-hold-no-secret)
  ;; a thread kept for all work does not keep the secret of whoever made it
  (let ((tuatara.runtime:*secret-at-hand* t))
    (is eq nil (sb-thread:join-thread
                (tuatara.runtime:make-guarded-thread (lambda () tuatara.runtime:*secret-at-hand*) :kept t)))
    (is eq t (sb-thread:join-thread
              (tuatara.runtime:make-guarded-thread (lambda () tuatara.runtime:*secret-at-hand*))))))

(define-test (core-edges thread-cut-short-has-ended)
  ;; a thread that ended without returning has ended, not still running
  (let ((thread (tuatara.runtime:make-guarded-thread (lambda () (sb-thread:abort-thread)))))
    (is equal '(nil t) (multiple-value-list (tuatara.runtime:thread-result thread 2))))
  (is equal '(7 t) (multiple-value-list
                    (tuatara.runtime:thread-result (tuatara.runtime:make-guarded-thread (lambda () 7)) 2))))

(define-test (core-edges zone-names-that-are-none-not-kept)
  ;; a name no zone has, as a hostile file may give any number of, is not kept
  (let ((name (format nil "Nowhere/Core_Edges_~d" (random 1000000))))
    (false (tuatara.dates:time-zone-named name))
    (false (nth-value 1 (gethash name tuatara.dates::*zones*)))
    ;; remembered as none among a few, so asked again it is not looked up again
    (true (gethash name tuatara.dates::*zone-misses*))
    (loop repeat 100 do (tuatara.dates:time-zone-named (format nil "Nowhere/Core_Edges_~d" (random 1000000))))
    (true (<= (hash-table-count tuatara.dates::*zone-misses*) tuatara.dates::*zone-misses-kept*)))
  (true (tuatara.dates:time-zone-named "UTC"))
  (true (nth-value 1 (gethash "UTC" tuatara.dates::*zones*))))

(define-test (core-edges sandbox-shows-places-where-they-really-are)
  ;; a link under /tmp leading to the directory of your programs' sockets is refused, as that directory is
  (let ((sockets (first (tuatara.io::session-socket-directories))))
    (when (and sockets (probe-file sockets))
      (with-file-in-tmp (link "-sockets")
        (sb-posix:symlink sockets link)
        (fail (tuatara.io::mount-arguments (list link) '() '()) tuatara.io:file-system-error)
        (fail (tuatara.io::mount-arguments (list (cons link "/data")) '() '()) tuatara.io:file-system-error))))
  ;; nor is a directory inside one of sockets, gpg-agent's or the X server's
  (dolist (place (list (format nil "/run/user/~d" (sb-posix:getuid)) (format nil "/run/user/~d/gnupg" (sb-posix:getuid))
                       (format nil "/run/user/~d/keyring" (sb-posix:getuid)) "/tmp/.X11-unix" "/tmp/.X11-unix/X0"
                       "/tmp/.ICE-unix"))
    (false (tuatara.io:shown-place-p place) "~a shown" place))
  ;; your home directory, and a directory holding it, are never shown whole; a directory in it may be
  (let ((home (string-right-trim "/" (sb-ext:native-namestring (user-homedir-pathname)))))
    (false (tuatara.io:shown-place-p home))
    (false (tuatara.io:shown-place-p (tuatara.io:real-place home)))
    (false (tuatara.io:shown-place-p (tuatara.io:parent-path home)))
    (fail (tuatara.io::mount-arguments (list home) '() '()) tuatara.io:file-system-error)
    (true (tuatara.io:shown-place-p (concatenate 'string home "/notes")))
    ;; nor is the root, and an export shows neither of them whole to LaTeX
    (false (tuatara.io:shown-place-p "/"))
    (false (tuatara.io:shown-place-p "//"))
    (false (tuatara.io:shown-place-p "/."))
    (with-file-in-tmp (link "-root")
      (sb-posix:symlink "/" link)
      (false (tuatara.io:shown-place-p link))
      (fail (tuatara.io::check-shown-place link) tuatara.io:file-system-error))
    (is equal '() (tuatara.io::mount-arguments (list "/") '() '()))))

(define-test (core-edges sandbox-never-shows-private-keys)
  ;; the directories of your private keys, one in them and one that holds them are shown to no program shut in, by
  ;; whatever name; a file there may be shown alone, and a directory beside them is shown as it was
  (uiop:with-temporary-file (:pathname file)
    (let* ((home (format nil "~a-home/" (uiop:native-namestring file)))
           (dotfiles (concatenate 'string home "dotfiles/"))
           (gpg (format nil "~a-gpg/" (uiop:native-namestring file))))
      (flet ((in-home (name) (concatenate 'string home name)))
        (unwind-protect
             (progn
               (dolist (directory (list dotfiles (in-home "dotfiles/ssh/") (in-home "dotfiles/gpg/private/")
                                        (in-home ".gnupg/private-keys-v1.d/")
                                        (in-home "code/") gpg))
                 (ensure-directories-exist directory))
               (sb-posix:symlink "dotfiles/ssh" (in-home ".ssh"))
               (alexandria:write-string-into-file "Host pinetree" (in-home "dotfiles/ssh/config"))
               (with-environment-variable ("HOME" home)
                 (with-environment-variable ("GNUPGHOME" gpg)
                   (dolist (place (list (in-home ".ssh") (in-home ".ssh/") (in-home "dotfiles/ssh") dotfiles
                                        (in-home ".gnupg") (in-home ".gnupg/private-keys-v1.d/") gpg))
                     (false (tuatara.io:shown-place-p place) "~a shown" place)
                     (fail (tuatara.io::mount-arguments (list place) '() '()) tuatara.io:file-system-error))
                   (dolist (place (list (in-home "code/") (in-home ".ssh/config") (in-home ".ssh/none")))
                     (true (tuatara.io:shown-place-p place) "~a not shown" place)))
                 ;; a GNUPGHOME not named from the root is taken from where Tuatara was started, or the home directory
                 (let ((here (uiop:getcwd)))
                   (unwind-protect
                        (progn
                          (uiop:chdir home)
                          (dolist (own '("dotfiles/gpg" "./dotfiles/gpg/" "~/dotfiles/gpg"))
                            (with-environment-variable ("GNUPGHOME" own)
                              (false (tuatara.io:shown-place-p (in-home "dotfiles/gpg/private/")) "~a" own)
                              (true (tuatara.io:shown-place-p (in-home "code/")) "~a" own))))
                     (uiop:chdir here)))
                 ;; a GNUPGHOME that holds the home directory shuts nothing else in it out
                 (with-environment-variable ("GNUPGHOME" "/")
                   (true (tuatara.io:shown-place-p (in-home "code/"))))))
          (uiop:delete-directory-tree (pathname home) :validate t :if-does-not-exist :ignore)
          (uiop:delete-directory-tree (pathname gpg) :validate t :if-does-not-exist :ignore))))))

(define-test (core-edges sandbox-shows-nothing-holding-private-keys)
  ;; a directory that holds one of your private keys, by a link or by $GNUPGHOME, is shown to no program shut in, but
  ;; to one given your keys on purpose; a directory beside it is, and so is one that holds none
  (with-test-home (home)
    (let ((home (namestring home)))
      (flet ((in-home (name) (concatenate 'string home name)))
        (dolist (name '("dotfiles/ssh/" "dotfiles/vim/" "code/app/" "work/gpg/"))
          (ensure-directories-exist (in-home name)))
        (sb-posix:symlink "dotfiles/ssh" (in-home ".ssh"))
        (with-environment-variable ("GNUPGHOME" (in-home "work/gpg"))
          (dolist (name '("dotfiles" "dotfiles/ssh" "work" "work/gpg" ".ssh"))
            (is equal "your private keys are kept there" (tuatara.io:place-unshown-why (in-home name)) "~a" name))
          (dolist (name '("dotfiles/vim" "code" "code/app"))
            (true (tuatara.io:shown-place-p (in-home name)) "~a" name))
          (true (search "home directory" (tuatara.io:place-unshown-why home)))
          (let ((tuatara.io:*private-keys-shown* t))
            (true (tuatara.io:shown-place-p (in-home "dotfiles")))
            (false (tuatara.io:shown-place-p home))))
        (with-environment-variable ("GNUPGHOME" nil)
          (true (tuatara.io:shown-place-p (in-home "work"))))))))

(define-test (core-edges query-regexes-read-as-searches)
  ;; a rule's #match? that repeats a repeated part is refused, as a search from a file is
  (false (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "(a+)+b") "aab"))
  (false (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "(a|a)*b") "aab"))
  (false (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "(a") "(a"))
  (true (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "^[A-Z]") "Foo"))
  ;; .* after a word's edge, tried wherever the edge is
  (true (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "\\b.*b") " ab"))
  (false (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "^[A-Z]") "foo")))

(define-test (core-edges mapped-file-kept-from-programs)
  ;; the descriptor a mapping keeps open is not given to programs started
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "mapped.txt" dir))))
      (put-file path "some text")
      (let ((mapping (tuatara.text:map-file path)))
        (unwind-protect
             (true (logtest 1 (sb-posix:fcntl (tuatara.text::mapping-source mapping 0) sb-posix:f-getfd)))
          (tuatara.text:close-mapping mapping))))))

(define-test (core-edges closed-mapping-keeps-its-addresses)
  ;; a mapping closed while a reader may still be at it keeps its addresses, unreadable, until it is
  ;; collected: the next file mapped is never read through them
  (with-test-directory (dir)
    (let ((a (namestring (merge-pathnames "a.txt" dir))) (b (namestring (merge-pathnames "b.txt" dir))))
      (put-file a (make-string 65536 :initial-element #\a))
      (put-file b (make-string 65536 :initial-element #\b))
      (let* ((first (tuatara.text:map-file a)) (address (sb-sys:sap-int (tuatara.text:mapping-sap first))))
        (tuatara.text:close-mapping first)
        (false (tuatara.text:mapping-live first))
        (let ((second (tuatara.text:map-file b)))
          (unwind-protect
               (true (/= address (sb-sys:sap-int (tuatara.text:mapping-sap second))) "~x taken again" address)
            (tuatara.text:close-mapping second)))))))

(defun octets-per-call (function &optional (calls 200))
  "The octets FUNCTION, of no arguments, makes for each call, the least of
three runs of CALLS calls."
  (funcall function)
  (loop repeat 3
        minimize (let ((before (bytes-consed)))
                   (loop repeat calls do (funcall function))
                   (floor (- (bytes-consed) before) calls))))

(define-test (core-edges screen-column-found-without-garbage)
  ;; going up or down a line finds the goal column on the screen making nothing
  (with-test-buffer (b "*slice*" :text (format nil "a~cbc日本~%next line~%" #\Tab))
    (is equal '(10 10 10 10) (multiple-value-list (tuatara.display:buffer-screen-slice b 0 9 9)))
    (is = 0 (octets-per-call (lambda () (tuatara.display:buffer-screen-slice b 0 9 9))))))

(define-test (core-edges journal-of-an-older-release-told)
  ;; a save's journal written by an older release is told from one this release cannot read at all
  (with-test-directory (dir)
    (dolist (case '(("Tuatara save journal 2" 2) ("Tuatara save journal x" nil) ("something else" nil)))
      (destructuring-bind (heading version) case
        (let* ((path (namestring (put-file (merge-pathnames "journal" dir) (format nil "~a~%data 60~%end~%" heading))))
               (fd (sb-posix:open path sb-posix:o-rdonly)))
          (unwind-protect
               (multiple-value-bind (header older) (tuatara.io::read-journal-header fd path)
                 (false header)
                 (is eql version older "~s" heading))
            (sb-posix:close fd)))))))

(define-test (core-edges journal-notes-without-journals-swept)
  ;; a note of a save in place whose journal is gone from beside its file is taken away once it is old; a fresh
  ;; one, one whose journal is still there, and one whose file cannot be found stay: its drive not mounted, another
  ;; one in its place. A year later those go too, but not the one whose journal is there
  (with-test-directory (dir)
    (flet ((file (name) (tuatara.io:native (merge-pathnames name dir)))
           (record (path dev-more ino-more)
             (let ((stamp (tuatara.io:path-stamp path :failure nil)))
               (tuatara.io::journal-token-record path
                                                 (+ dev-more (if stamp (tuatara.io:stamp-dev stamp) 1))
                                                 (+ ino-more (if stamp (tuatara.io:stamp-ino stamp) 2))))))
      (dolist (name '("gone.txt" "kept.txt")) (put-file (file name) "x"))
      (put-file (tuatara.io::journal-path (file "kept.txt")) "journal")
      (let ((notes (list (list "SWEPTOLDGONE" (record (file "gone.txt") 0 0) t nil)
                         (list "SWEPTOLDKEPT" (record (file "kept.txt") 0 0) t t)
                         (list "SWEPTNEWGONE" (record (file "gone.txt") 0 0) nil t)
                         (list "SWEPTUNPLUG" (record (file "usb/big.txt") 0 0) t t)
                         (list "SWEPTNOFILE" (record (file "none.txt") 0 0) t t)
                         (list "SWEPTOTHERDEV" (record (file "gone.txt") 1 0) t t)
                         (list "SWEPTOTHERINO" (record (file "gone.txt") 0 1) t t)))
            (now (sb-ext:get-time-of-day)))
        (unwind-protect
             (progn
               (dolist (days '(2 400))
                 (loop for (token record old) in notes
                       for path = (tuatara.io::journal-token-path token)
                       for time = (- now (* days 24 60 60))
                       do (ensure-directories-exist path)
                          (alexandria:write-byte-vector-into-file record path :if-exists :supersede)
                          (when old (sb-posix:utimes path time time)))
                 (let ((tuatara.io::*journal-notes-swept* nil))
                   (tuatara.io::sweep-journal-notes))
                 (loop for (token nil old stays) in notes
                       do (is eq (and stays (or (= days 2) (not old) (string= token "SWEPTOLDKEPT")))
                              (and (probe-file (tuatara.io::journal-token-path token)) t)
                              "note ~a, ~d days old" token days))))
          (dolist (note notes)
            (uiop:delete-file-if-exists (tuatara.io::journal-token-path (first note)))))))))

(define-test (core-edges zip-entry-with-no-name)
  ;; an entry of a zip archive whose name is empty is named by the empty string, a string as every
  ;; other name is
  (flet ((entry (name)
           (concatenate 'tuatara.text:octets #(80 75 3 4) (make-array 22 :initial-element 0)
                        (vector (length name) 0 0 0) (tuatara.text:string-octets name))))
    (is equal '("" "a.txt") (tuatara.io::zip-local-names (concatenate 'tuatara.text:octets (entry "") (entry "a.txt"))))))

(define-test (core-edges file-kinds-named-as-their-formats)
  ;; a gzip file's name is read after its extra field; a file of a kind many formats are made of
  ;; agrees with the names of those formats and disagrees with any other, plain text's too; boxes are
  ;; read in a time growing with their number
  (let ((head (concatenate 'tuatara.text:octets #(#x1F #x8B 8 #x0C 0 0 0 0 0 3 6 0 1 2 3 4 5 6)
                           (tuatara.text:string-octets "words.txt") #(0))))
    (true (search "was words.txt" (tuatara.io:octets-kind head)) "~s" (tuatara.io:octets-kind head)))
  (dolist (case '((:odg "drawing.odg" nil) (:zip "book.kra" nil) (:ole "Thumbs.db" nil) (:gzip "picture.svgz" nil)
                  (:sqlite "cache.mbtiles" nil) (:xml "layout.xaml" nil) (:xml "page.xhtml" nil)
                  (:zip "photo.jpg" t) (:png "notes.txt" t) (:png "diagram.png" nil)
                  (:zip "secret.txt" t) (:ole "notes.log" t) (:sqlite "contacts.csv" t) (:gzip "report.dat" t)
                  (:xml "layout.txt" t)))
    (destructuring-bind (kind name disagrees) case
      (is eq disagrees (tuatara.io::kind-name-disagrees-p kind name) "~a named ~a" kind name)))
  (flet ((box-time (count)
           (let ((octets (make-array (* 8 count) :element-type '(unsigned-byte 8) :initial-element 0)))
             (dotimes (i count) (setf (aref octets (+ 3 (* 8 i))) 8))
             (let ((start (thread-cpu-time)))
               (loop repeat 20 do (tuatara.io::box-children octets 0 (length octets)))
               (- (thread-cpu-time) start)))))
    (box-time 1000)
    (let ((few (max 1 (box-time 2000))) (many (box-time 8000)))
      (true (< many (* 8 few)) "~:d for 8,000 boxes against ~:d for 2,000 (internal time units)" many few))))

(define-test (core-edges file-kind-told-without-garbage)
  ;; a plain text, which goes past every kind, makes no list or string for each test of a kind
  (let ((octets (tuatara.text:string-octets
                 (with-output-to-string (out) (dotimes (i 40) (format out "line ~d of a plain text~%" i))))))
    (let ((made (octets-per-call (lambda () (tuatara.io:octets-kind octets)))))
      (true (< made 6000) "~:d octets for each file" made))))

(define-test (core-edges org-colours-keep-the-code-colours-uncopied)
  ;; the colours kept for a note's source blocks are given as they are, not copied, for each paint
  (let* ((text (format nil "#+begin_src lisp~%(f x)~%#+end_src~%"))
         (buffer (org-parts-buffer text nil))
         (kept (loop for i below 4000 collect (list i (1+ i) :org-bold))))
    (unwind-protect
         (let* ((view (org-parts-whole-view buffer))
                (size (tuatara.buffer:buffer-size buffer)))
           (with-functions-replaced ((tuatara.defaults::org-src-cached-highlights
                                      (lambda (&rest arguments) (declare (ignore arguments)) kept)))
             (let ((colours (tuatara.defaults::org-view-colours buffer view 0 size nil)))
               (true (member kept colours :test #'eq) "the kept list is one of the lists given"))
             (let ((made (octets-per-call
                          (lambda () (tuatara.defaults::org-view-colours buffer view 0 size nil)))))
               (true (< made 40000) "~:d octets for each paint" made))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (core-edges note-link-patterns-are-compiled-once)
  ;; looking for the links of a note does not compile its pattern again for each file
  (let ((text (format nil "see [[denote:20260106T090000][a note]] and [b](denote:20260107T090000)~%")))
    (true (functionp tuatara.defaults::*formatted-org-link-re*))
    (true (functionp tuatara.defaults::*formatted-markdown-link-re*))
    (dolist (kind '(:org :markdown-yaml))
      (let ((made (octets-per-call (lambda () (tuatara.defaults::formatted-linked-identifiers text kind)))))
        (true (< made 6000) "~:d octets for each file of kind ~a" made kind)))))

(define-test (core-edges watcher-finds-a-file-by-table)
  ;; an event about one file of thousands is found without going through them all
  (let* ((items (loop for i below 20000
                      collect (tuatara.io::make-watch-item nil (format nil "/data/d~d/f~d" (mod i 100) i) nil
                                                           (list (cons (format nil "/data/d~d" (mod i 100))
                                                                       (tuatara.text:string-octets
                                                                        (format nil "f~d" i)))))))
         (places (tuatara.io::items-by-place items))
         (wds (make-hash-table))
         (event (list 7 2 (tuatara.text:string-octets "f4242"))))
    (setf (gethash 7 wds) (list "/data/d42"))
    (tuatara.io::note-watch-event items places event wds (make-hash-table :test 'equal) 1000)
    (is equal '("/data/d42/f4242") (loop for item in items
                                         when (tuatara.io::watch-item-due item)
                                           collect (tuatara.io::watch-item-path item)))
    (let ((start (monotonic-seconds)))
      (loop repeat 1000 do (tuatara.io::note-watch-event items places event wds (make-hash-table :test 'equal) 1000))
      (true (< (- (monotonic-seconds) start) (* 1/10 (machine-slowdown)))
            "1000 events in ~,3f s" (- (monotonic-seconds) start)))))

(define-test (core-edges edit-told-to-tree-waits-briefly)
  ;; the editor tells a tree of each edit as it types: a helper that does not answer is ended soon
  (let ((tuatara.syntax:*syntax-helper-wait* 2)
        (began (get-internal-real-time)))
    (call-with-fake-helper (lambda (fd how body)
                             (declare (ignore how body))
                             (let ((all (words 4 1 0 1)))
                               (dotimes (i (length all))
                                 (unless (fake-send-octet fd (aref all i)) (return))
                                 (sleep 0.3))))
                           (lambda (helper)
                             (false (nth-value 1 (tuatara.syntax:edit-tree (tuatara.syntax::%make-tree helper 1)
                                                                           (list (list 0 0 1 '(0 . 0) '(0 . 0)
                                                                                       '(0 . 1))))))
                             ;; late once, as under load: the helper goes on
                             (true (tuatara.syntax:helper-alive helper))))
    ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
    (true (< (tuatara.runtime:seconds-since began) 1) "~,2f s" (tuatara.runtime:seconds-since began))))

(define-test (core-edges step-through-tree-late-once-goes-on)
  ;; a step through the tree answered late, as under load, finds nothing; the helper goes on
  (dolist (step (list (lambda (syntax) (tuatara.syntax::node-ancestry syntax 0 1))
                      (lambda (syntax) (tuatara.syntax::select-node syntax 0 1 :smallest))))
    (call-with-fake-helper (lambda (fd how body)
                             (declare (ignore how body))
                             (let ((all (words 4 1 0 1)))
                               (dotimes (i (length all))
                                 (unless (fake-send-octet fd (aref all i)) (return))
                                 (sleep 0.3))))
                           (lambda (helper)
                             (let* ((buffer (tuatara.buffer:make-buffer "*late-step*" :text "fn main() {}"))
                                    (syntax (tuatara.syntax::%make-syntax buffer (tuatara.syntax:find-grammar "rust")
                                                                          nil)))
                               (unwind-protect
                                    (progn
                                      (setf (tuatara.syntax::syntax-rope syntax) (tuatara.buffer:buffer-text buffer)
                                            (tuatara.syntax:syntax-tree syntax) (tuatara.syntax::%make-tree helper 1))
                                      (false (funcall step syntax))
                                      (true (tuatara.syntax:helper-alive helper)))
                                 (tuatara.buffer:kill-buffer buffer)))))))

(define-test (core-edges splice-reads-only-its-seams)
  ;; neighbours of one text stay as they were: a splice of a file of many pieces, its lines ended by a
  ;; carriage return and a newline, looks only where the new text meets the old, not at every piece
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "crlf.txt" dir)))
          (octets (tuatara.text:string-octets
                   (with-output-to-string (out) (dotimes (i 200000) (format out "line ~d~c~%" i #\Return)))))
          (looks 0))
      (alexandria:write-byte-vector-into-file octets path :if-exists :supersede)
      (multiple-value-bind (rope mapping) (tuatara.text:open-file-rope path)
        (unwind-protect
             (let ((indexed (tuatara.text:index-rope rope :threads 1)))
               (true (> (getf (tuatara.text:rope-statistics indexed) :spans) 30))
               (sb-int:encapsulate 'tuatara.text::clean-junction-p 'counted
                                   (lambda (original left right) (incf looks) (funcall original left right)))
               (let ((spliced (unwind-protect (tuatara.text:splice-rope indexed 10 10 (tuatara.text:string->rope "y"))
                                (sb-int:unencapsulate 'tuatara.text::clean-junction-p 'counted))))
                 (true (<= looks 2) "~d junctions looked at" looks)
                 (is = (1+ (length octets)) (tuatara.text:rope-octet-length spliced))
                 (is = (tuatara.text:rope-lines indexed) (tuatara.text:rope-lines spliced))))
          (tuatara.text:close-mapping mapping))))))

(define-test (core-edges line-ending-read-without-a-lock)
  ;; how a buffer's lines end is read for each line looked at: as quickly as any other state of it
  (let ((b (tuatara.buffer:make-buffer "core-edges line ending" :text "abc")))
    (unwind-protect
         (flet ((seconds (function)
                  (loop repeat 3
                        minimize (let ((start (progn (measures :time) (get-internal-run-time))))
                                   (loop repeat 2000000 do (funcall function b))
                                   (- (get-internal-run-time) start)))))
           (setf (tuatara.buffer:buffer-line-ending b) :crlf)
           (true (tuatara.buffer:buffer-crlf-p b))
           (let ((ending (seconds #'tuatara.buffer:buffer-line-ending))
                 (name (seconds #'tuatara.buffer:buffer-name)))
             (true (< ending (* 3 (max name 1))) "~d against ~d" ending name)))
      (tuatara.buffer:kill-buffer b))))

(define-test (core-edges small-things-packed-with-small-tables)
  ;; packing a few octets does not make tables for a quarter of a million tokens
  (let* ((octets (tuatara.text:string-octets "a small picture's few octets"))
         (made (octets-per-call (lambda () (tuatara.io:deflate octets)) 20)))
    (true (< made (* 400 1024)) "~:d octets" made)
    (is equalp octets (tuatara.io:inflate (tuatara.io:deflate octets)))))

(define-test (core-edges copy-looks-at-stop-and-progress-often)
  ;; a large copy says how far it has got, and looks at a stop, more than once in 64 MB
  (with-test-directory (dir)
    (let ((from (namestring (merge-pathnames "from" dir)))
          (to (namestring (merge-pathnames "to" dir)))
          (calls 0))
      (alexandria:write-byte-vector-into-file
       (make-array (* 33 1024 1024) :element-type '(unsigned-byte 8) :initial-element 7) from)
      (let ((in (sb-posix:open from sb-posix:o-rdonly))
            (out (sb-posix:open to (logior sb-posix:o-wronly sb-posix:o-creat) #o600)))
        (unwind-protect
             (true (tuatara.io:copy-fd-contents in out (* 33 1024 1024) :progress (lambda (done)
                                                                                   (declare (ignore done))
                                                                                   (incf calls))))
          (sb-posix:close in)
          (sb-posix:close out)))
      (true (>= calls 3) "~d" calls)
      (is = (* 33 1024 1024) (sb-posix:stat-size (sb-posix:stat to))))))

(define-test (core-edges spares-taken-and-given-back-without-garbage)
  ;; a kept buffer taken and given back, as each read of text does, makes nothing once it is kept
  (let ((spares (tuatara.runtime:make-spares (lambda () (make-array 16 :element-type '(unsigned-byte 8))))))
    (is = 0 (octets-per-call (lambda () (tuatara.runtime:with-spare (block spares) (aref block 0)))))))

(defun lending (form)
  "FORM, a lambda expression, compiled with WITH-SCRATCH-VECTORS lending each
vector from the thread's kept ones, as where vectors of octets cannot stand on
the stack, whatever this machine does."
  (let ((tuatara.runtime::*scratch-on-stack* nil))
    (compile nil form)))

(define-test (core-edges scratch-vectors-lent-of-the-length-and-type-asked)
  ;; each vector lent has exactly the length and element type asked for, as one made on the stack has
  (dolist (on-stack '(t nil))
    (let ((tuatara.runtime::*scratch-on-stack* on-stack))
      (let ((types (funcall (compile nil '(lambda (n)
                                           (tuatara.runtime:with-scratch-vectors
                                               ((octets n) (text 5 :element-type character)
                                                (bits (1+ n) :element-type bit :initial-element 1)
                                                (small 4 :element-type (unsigned-byte 3) :initial-element 0))
                                             (list (type-of octets) (type-of text) (type-of bits) (type-of small)
                                                   (count 1 bits)))))
                            7)))
        (is equal (list '(simple-array (unsigned-byte 8) (7)) '(simple-array character (5)) '(simple-bit-vector 8)
                        (type-of (make-array 4 :element-type '(unsigned-byte 3))) 8)
            types)))))

(define-test (core-edges scratch-vector-lent-again-holds-its-initial-element)
  ;; a vector lent again was given back holding what the last body wrote: the initial element asked for
  ;; is written over it
  (let ((dirty (lending '(lambda () (tuatara.runtime:with-scratch-vectors ((v 32)) (fill v 7) v))))
        (clean (lending '(lambda () (tuatara.runtime:with-scratch-vectors ((v 32 :initial-element 0))
                                      (list v (count 0 v)))))))
    (tuatara.runtime:with-scratch-store
      (let ((kept (funcall dirty)))
        (destructuring-bind (v zeros) (funcall clean)
          (true (eq kept v) "the same vector lent again")
          (is = 32 zeros))))))

(define-test (core-edges scratch-vectors-nested-are-apart)
  ;; the same length and type bound twice at once, nested or in a call within the body, gives two vectors;
  ;; each is lent again once given back
  (let* ((nested (lending '(lambda ()
                            (tuatara.runtime:with-scratch-vectors ((a 48) (b 48))
                              (tuatara.runtime:with-scratch-vectors ((c 48))
                                (list a b c))))))
         (deep (lending '(lambda (self depth)
                          (tuatara.runtime:with-scratch-vectors ((v 48))
                            (fill v depth)
                            (let ((below (if (zerop depth) '() (funcall self self (1- depth)))))
                              (true (every (lambda (o) (= o depth)) v) "depth ~d written over" depth)
                              (cons v below))))))
         (twice (tuatara.runtime:with-scratch-store (list (funcall nested) (funcall nested)))))
    (is = 3 (length (remove-duplicates (first twice))))
    (true (every (lambda (v) (member v (first twice))) (second twice)) "lent again")
    (is = 21 (length (remove-duplicates (tuatara.runtime:with-scratch-store (funcall deep deep 20)))))))

(define-test (core-edges scratch-vector-given-back-on-a-throw)
  ;; a body left by a throw gives its vector back, to be lent again
  (let ((throwing (lending '(lambda (out) (tuatara.runtime:with-scratch-vectors ((v 40)) (throw out v)))))
        (plain (lending '(lambda () (tuatara.runtime:with-scratch-vectors ((v 40)) v)))))
    (tuatara.runtime:with-scratch-store
      (let ((thrown (catch 'out (funcall throwing 'out))))
        (true (eq thrown (funcall plain)) "given back after the throw")))))

(define-test (core-edges scratch-vectors-of-each-thread-its-own)
  ;; two threads lending at once never share a vector, each keeping its own, with no lock
  (let* ((use (lending '(lambda (mark)
                         (tuatara.runtime:with-scratch-vectors ((v 100))
                           (fill v mark)
                           (loop repeat 50 always (every (lambda (o) (= o mark)) v))
                           (if (every (lambda (o) (= o mark)) v) v nil)))))
         (work (lambda (mark)
                 (let ((seen '()))
                   (dotimes (i 2000 seen)
                     (pushnew (funcall use mark) seen)))))
         (threads (loop for mark in '(1 2)
                        collect (tuatara.runtime:make-guarded-thread work :name "scratch test"
                                                                          :arguments (list mark))))
         (results (mapcar #'sb-thread:join-thread threads)))
    (dolist (seen results)
      (false (member nil seen) "a vector written by the other thread")
      (is = 1 (length seen)))
    (false (eq (first (first results)) (first (second results))))))

(define-test (core-edges scratch-vectors-kept-within-bounds)
  ;; a thread keeps at most a few vectors, none of them large, however many lengths it asks for
  (let ((varied (lending '(lambda (n) (tuatara.runtime:with-scratch-vectors ((v n)) (length v))))))
    (tuatara.runtime:with-scratch-store
      (loop for n from 1 to 100 do (funcall varied n))
      (funcall varied (* 1024 1024))
      (let ((kept (remove nil (tuatara.runtime::scratch-store-vectors tuatara.runtime::*scratch-store*))))
        (is = tuatara.runtime::+scratch-slots+ (length kept))
        (true (every (lambda (v) (<= (length v) 100)) kept))))))

(define-test (core-edges scratch-vectors-lent-without-garbage)
  ;; once a thread keeps a vector of each length and type it asks for, lending makes nothing
  (let ((lend (lending '(lambda ()
                         (tuatara.runtime:with-scratch-vectors ((octets 65536) (text 91 :element-type character)
                                                                (bits 256 :element-type bit :initial-element 0))
                           (+ (aref octets 0) (char-code (char text 0)) (sbit bits 0)))))))
    (is = 0 (tuatara.runtime:with-scratch-store (octets-per-call lend)))))

(define-test (core-edges scratch-vectors-lent-without-garbage-in-a-guarded-thread)
  ;; a thread made by MAKE-GUARDED-THREAD has a store of its own: lending there makes nothing once it keeps
  ;; the vector
  (let ((lend (lending '(lambda () (tuatara.runtime:with-scratch-vectors ((octets 4096)) (aref octets 0))))))
    (is = 0 (sb-thread:join-thread (tuatara.runtime:make-guarded-thread (lambda () (octets-per-call lend))
                                                                        :name "scratch test")))))

(define-test (core-edges scratch-vectors-right-in-a-thread-without-a-store)
  ;; a thread made elsewhere, with no store, is given new vectors of the length, type and element asked
  (let* ((lend (lending '(lambda ()
                          (tuatara.runtime:with-scratch-vectors ((a 9 :element-type character :initial-element #\k))
                            (tuatara.runtime:with-scratch-vectors ((b 9 :element-type character :initial-element #\k))
                              (setf (char b 0) #\x)
                              (list (type-of a) (count #\k a) (eq a b)))))))
         (results (sb-thread:join-thread
                   (sb-thread:make-thread (lambda ()
                                            (list tuatara.runtime::*scratch-store* (funcall lend) (funcall lend)))
                                          :name "scratch test"))))
    (false (first results) "no store")
    (is equal '((simple-array character (9)) 9 nil) (second results))
    (is equal (second results) (third results))))

(define-test (core-edges names-and-wakes-without-garbage)
  ;; a random name draws its bits from the system, and waking a thread makes nothing
  (let ((made (octets-per-call #'tuatara.io:random-name)))
    (true (< made 512) "~:d octets for each name" made))
  (is = 2 (length (remove-duplicates (list (tuatara.io:random-name) (tuatara.io:random-name)) :test #'string=)))
  (let ((pipe (tuatara.io:make-wake-pipe)))
    (unwind-protect
         (let ((made (octets-per-call (lambda () (tuatara.io:wake pipe) (tuatara.io:drain-wake-pipe pipe)))))
           (true (< made 16) "~:d octets for each wake" made))
      (tuatara.io:close-wake-pipe pipe))))

(define-test (core-edges program-group-ended-without-reading-proc)
  ;; a program no longer wanted, leading no session, is ended by its group without a look at every process
  (let ((looks 0)
        (mark (format nil "33.~d" (+ 100000 (random 900000)))))
    (sb-int:encapsulate 'tuatara.io::processes-in 'counted
                        (lambda (original &rest arguments) (incf looks) (apply original arguments)))
    (unwind-protect
         (let ((process (tuatara.io:start-program (list (tuatara.io:find-program "sh") "-c"
                                                        (format nil "sleep ~a & wait" mark)))))
           (sleep 0.1)
           (sb-thread:join-thread (tuatara.io::end-unwanted-program process) :default nil :timeout 10)
           (true (gone-within mark 3)))
      (sb-int:unencapsulate 'tuatara.io::processes-in 'counted))
    (is = 0 looks)))

(define-test (core-edges programs-ended-together-in-time)
  ;; those that do not end are ended together with what they started, SIGTERM passed over or not, in the time given to
  ;; all; one that is not among them goes on; those that end by themselves are not waited for longer
  (let ((mark (format nil "34.~d" (+ 100000 (random 900000)))) (other (format nil "35.~d" (+ 100000 (random 900000)))))
    (flet ((start (script &rest arguments)
             (tuatara.io:start-program (list (tuatara.io:find-program "sh") "-c"
                                             (apply #'format nil script arguments))))
           (seconds (processes)
             (let ((start (get-internal-real-time)))
               (tuatara.io:end-programs-in-time processes 1/2)
               (float (tuatara.runtime:seconds-since start)))))
      (let ((bystander (start "sleep ~a" other))
            (deaf (loop repeat 3 collect (start "trap '' TERM; sleep ~a & while :; do sleep ~:*~a; done" mark)))
            (plain (start "sleep ~a & wait" mark)))
        (unwind-protect
             (progn (sleep 0.3)
                    (let ((taken (seconds (cons plain deaf))))
                      (true (< taken 1.5) "~a s" taken))
                    (true (gone-within mark 1))
                    (true (sb-ext:process-alive-p bystander))
                    (let ((taken (seconds (list (start "sleep 0.05")))))
                      (true (< taken 0.3) "~a s" taken))
                    (true (< (seconds '()) 0.1)))
          (mapc #'tuatara.io:done-with-program (list* bystander plain deaf)))))))

(define-test (core-edges one-sandbox-trial-at-a-time)
  ;; asked again and again before it is known, the sandbox is tried once, and the PATH not walked each time
  (let ((kept tuatara.io::**sandbox-state**) (finds 0) (here sb-thread:*current-thread*))
    (unwind-protect
         (progn
           (setf tuatara.io::**sandbox-state** nil)
           (sb-int:encapsulate 'tuatara.io:find-program 'counted
                               (lambda (original &rest arguments)
                                 (when (eq sb-thread:*current-thread* here) (incf finds))
                                 (apply original arguments)))
           (unwind-protect
                (let ((answers (loop repeat 50 collect (tuatara.io:sandbox-status-now))))
                  (true (every (lambda (answer) (member answer '(:unknown :ready :missing :broken))) answers)))
             (sb-int:unencapsulate 'tuatara.io:find-program 'counted))
           (true (<= (count "sandbox trial" (sb-thread:list-all-threads) :key #'sb-thread:thread-name
                                                                         :test #'equal)
                     1))
           (is = 0 finds)
           (tuatara.runtime:wait-until (lambda () (not (find "sandbox trial" (sb-thread:list-all-threads)
                                                             :key #'sb-thread:thread-name :test #'equal)))
                                       10))
      (setf tuatara.io::**sandbox-state** kept))))

(define-test (core-edges sandbox-trial-with-no-thread)
  ;; with no thread to be had for the trial, the sandbox is not known yet and nothing is signalled on the editor's
  ;; thread; the trial is made when next asked
  (let ((kept tuatara.io::**sandbox-state**))
    (unwind-protect
         (progn
           (setf tuatara.io::**sandbox-state** nil)
           (when (tuatara.io::sandbox-program)
             (tuatara.runtime:wait-until (lambda () (null (car tuatara.io::**sandbox-trial**))) 10)
             (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'none
                                 (lambda (original &rest arguments)
                                   (declare (ignore original arguments))
                                   (error "Could not create new OS thread.")))
             (unwind-protect (is eq :unknown (tuatara.io:sandbox-status-now))
               (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'none))
             (false (car tuatara.io::**sandbox-trial**))
             (true (member (tuatara.io:sandbox-status-now) '(:unknown :ready :missing :broken)))
             (tuatara.runtime:wait-until (lambda () (null (car tuatara.io::**sandbox-trial**))) 10)))
      (setf tuatara.io::**sandbox-state** kept))))

(define-test (core-edges integer-too-large-for-its-octets-refused)
  ;; a number written in fewer octets than it needs is refused, never cut to its low octets; a negative one in
  ;; range is written as two's complement
  (let ((octets (tuatara.text:make-octets 8)))
    (fail (tuatara.text:octets-put-integer octets (expt 2 32) 4 :at 0))
    (fail (tuatara.text:octets-put-integer octets 256 1 :at 0))
    (fail (tuatara.text:octets-put-integer octets -129 1 :at 0))
    (is equalp (tuatara.text:make-octets 8) octets)
    (tuatara.text:octets-put-integer octets (1- (expt 2 32)) 4 :at 0)
    (tuatara.text:octets-put-integer octets -1 2 :at 4 :big-endian t)
    (is equalp #(255 255 255 255 255 255 0 0) octets)
    (tuatara.text:octets-put-integer octets -128 1 :at 6)
    (is = 128 (aref octets 6))))

(define-test (core-edges processors-counted-once)
  ;; each batch of work run in parallel asks how many processors there are: the system is asked once
  (tuatara.runtime:cpu-count)
  (let ((start (monotonic-seconds)))
    (loop repeat 100000 do (tuatara.runtime:cpu-count))
    (true (< (- (monotonic-seconds) start) (* 1/50 (machine-slowdown)))
          "~,3f s" (- (monotonic-seconds) start))))

(define-test (core-edges lease-keeper-rests)
  ;; with a large file open and nothing writing it, the keeper of its lease does not wake every few seconds
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.txt" dir) *lines-text*))
          (tuatara.io:*memory-read-limit* 1024)
          (looks 0))
      (with-visited (b path)
        (is eq :leased (tuatara.io:file-isolation b))
        (sleep 0.2)
        (sb-int:encapsulate 'tuatara.io:lease-breaking-p 'counted
                            (lambda (original fd) (incf looks) (funcall original fd)))
        (unwind-protect (sleep 6)
          (sb-int:unencapsulate 'tuatara.io:lease-breaking-p 'counted))
        (is = 0 looks)
        (tuatara.io:finish-leases)))))

(define-test (core-edges carry-grows-with-the-edits)
  ;; a line count carried over many edits at once takes time growing with their number, not its square
  (flet ((carry-time (count)
           (multiple-value-bind (b carried)
               (counted-carried (format nil "~{~6,'0d~%~}" (loop for i below (* 2 count) collect i)))
             (unwind-protect
                  (let ((tuatara.text:*carried-count-octets* most-positive-fixnum))
                    (tuatara.buffer:buffer-edit b (coerce (loop for i below count
                                                                collect (tuatara.text:make-edit
                                                                         (* i 14) (* i 14)
                                                                         (tuatara.text:string-octets "x")))
                                                          'simple-vector))
                    (let ((start (thread-cpu-time)))
                      (true (tuatara.text:carried-line-number carried (tuatara.buffer:buffer-version b) 0))
                      (- (thread-cpu-time) start)))
               (forget-counted-carried b)))))
    (carry-time 1000)
    (let ((few (max 1 (carry-time 4000))) (many (carry-time 16000)))
      (true (< many (* 8 few)) "~:d for 16,000 edits against ~:d for 4,000 (internal time units)" many few))))

(define-test (core-edges long-names-cut-one-way)
  ;; a name in the trash is cut as every name is, its ending kept, its .trashinfo within 255 octets
  (let ((name (tuatara.io::trash-name (concatenate 'string (make-string 300 :initial-element #\a) ".txt") 2)))
    (true (uiop:string-suffix-p name ".txt.2") "~a" name)
    (true (<= (+ (tuatara.text:string-octet-length name) (length ".trashinfo")) 255)))
  ;; a file whose name is near the longest a name may be is written whole beside itself, then renamed
  (with-test-directory (dir)
    (let ((path (tuatara.io:path-join (namestring dir) (make-string 240 :initial-element #\b))))
      (tuatara.io:replace-file path "written")
      (is string= "written" (file-text path)))))

(define-test (core-edges replaced-file-keeps-its-permissions)
  ;; a file only its owner may read stays so when written over; a new one takes the mode asked for
  (with-test-directory (dir)
    (let ((kept (tuatara.io:path-join (namestring dir) "kept"))
          (new (tuatara.io:path-join (namestring dir) "new")))
      (tuatara.io:replace-file kept "first")
      (sb-posix:chmod kept #o600)
      (tuatara.io:replace-file kept "second")
      (is string= "second" (file-text kept))
      (is = #o600 (logand (sb-posix:stat-mode (sb-posix:stat kept)) #o777))
      (tuatara.io:replace-file new "made" :mode #o640)
      (is = (logandc2 #o640 (tuatara.io::umask-bits)) (logand (sb-posix:stat-mode (sb-posix:stat new)) #o777)))))

(define-test (core-edges replaced-file-has-no-name-until-whole)
  ;; what is written has no name in the directory before it is whole, so that a crash leaves nothing; where the
  ;; file system has no such files, or will not name one, the file is written under a name, and whole all the same
  (with-test-directory (dir)
    (let* ((path (tuatara.io:path-join (namestring dir) "kept")) (seen '())
           (unnamed (let ((fd (tuatara.io:open-unnamed-file (namestring dir) #o600))) (when fd (sb-posix:close fd) t))))
      (flet ((written (text)
               (tuatara.io:replace-file path (lambda (fd)
                                               (tuatara.io::write-octets fd (tuatara.text:string-octets text)
                                                                         :path path)
                                               (setf seen (tuatara.io:directory-names (namestring dir))))
                                        :mode #o600)
               (is string= text (file-text path))
               (is = #o600 (logand (sb-posix:stat-mode (sb-posix:stat path)) #o777))
               (is equal '("kept") (tuatara.io:directory-names (namestring dir)))))
        (written "first")
        (when unnamed (is equal '() seen))
        (written "second")
        (when unnamed (is equal '("kept") seen))
        (dolist (name '(tuatara.io::open-unnamed-at tuatara.io::link-unnamed-at))
          (sb-int:encapsulate name 'refusing (constantly nil))
          (unwind-protect (written (format nil "with no ~a" name))
            (sb-int:unencapsulate name 'refusing)))
        ;; an error leaves the file as it was, and nothing beside it
        (fail (tuatara.io:replace-file path (lambda (fd) (declare (ignore fd)) (error "no more"))))
        (is equal '("kept") (tuatara.io:directory-names (namestring dir)))))))

(define-test (core-edges replaced-file-given-over-before-its-name)
  ;; what NAMING does is done to the new file, whole, while the old one still has the name, by either way of writing it
  (with-test-directory (dir)
    (let ((path (tuatara.io:path-join (namestring dir) "kept")))
      (flet ((written (old text)
               (let ((calls '()))
                 (tuatara.io:replace-file path text :naming (lambda (now to)
                                                              (push (list (file-text now) to (and old (file-text to)))
                                                                    calls)))
                 (is equal (list (list text path old)) calls)
                 (is string= text (file-text path)))))
        (written nil "first")
        (written "first" "second")
        (sb-int:encapsulate 'tuatara.io::open-unnamed-at 'refusing (constantly nil))
        (unwind-protect (written "second" "third")
          (sb-int:unencapsulate 'tuatara.io::open-unnamed-at 'refusing)))
      (fail (tuatara.io:replace-file path "fourth" :naming (lambda (now to) (declare (ignore now to)) (error "no"))))
      (is string= "third" (file-text path))
      (is equal '("kept") (tuatara.io:directory-names (namestring dir))))))

(define-test (core-edges writes-cut-short-found)
  ;; a new file a write cut short left is told of, once it is not being written any more
  (with-test-directory (dir)
    (let ((left (put-file (merge-pathnames ".tuatara-write-abc" dir) "half")) (dir (namestring dir)))
      (put-file (concatenate 'string dir "tuatara-write-abc") "a file of yours")
      (put-file (concatenate 'string dir ".tuatara-write-empty") "")
      (is equal '() (tuatara.io:cut-short-writes dir))
      (is equal '(".tuatara-write-abc") (tuatara.io:cut-short-writes dir :seconds -1))
      (sb-posix:utimes left 0 0)
      (is equal '(".tuatara-write-abc") (tuatara.io:cut-short-writes dir)))))

(define-test (core-edges permissions-refused-said-in-words)
  ;; a file system that will not take the permissions asked for says so as any refusal does: the refusal
  ;; made here as the permissions are worked out, the system's own call being out of reach of a test
  (with-test-directory (dir)
    (let* ((path (tuatara.io:path-join (namestring dir) "made"))
           (said (handler-case (progn (tuatara.io:write-text-file
                                       (tuatara.text:string->rope "made") path
                                       :expected nil
                                       :mode (lambda (mode)
                                               (declare (ignore mode))
                                               (error 'sb-posix:syscall-error :errno sb-posix:eperm :name "fchmod")))
                                      nil)
                   (tuatara.io:file-system-error (e) (princ-to-string e)))))
      (true (search "permissions" said) "said: ~a" said))))

(define-test (core-edges directory-renamed-without-walking-it)
  ;; a directory is renamed on the host's word for what it holds, none of its directories opened; on a refusal
  ;; it stays where it is
  (with-test-directory (dir)
    (let* ((root (namestring dir))
           (from (concatenate 'string root "from/"))
           (opened 0)
           (holding nil)
           (tuatara.runtime:*host*
             (make-answering-host 'tuatara.io:host-writing-refusal (lambda (path &key dirfd fd follow wait)
                                                                      (declare (ignore dirfd fd follow wait))
                                                                      (null path))
                                  'tuatara.io:host-tree-writing-refusal (lambda (directory)
                                                                           (declare (ignore directory))
                                                                           holding))))
      (dotimes (i 500)
        (ensure-directories-exist (format nil "~asub~d/" from i)))
      (sb-int:encapsulate 'tuatara.io::open-directory-entry 'counting
                          (lambda (function &rest arguments) (incf opened) (apply function arguments)))
      (unwind-protect
           (progn
             (tuatara.io:rename-path from (concatenate 'string root "to"))
             (is = 0 opened)
             (setf holding "it holds a place nothing is written in")
             (true (handler-case (progn (tuatara.io:rename-path (concatenate 'string root "to") from) nil)
                     (tuatara.io:writing-refused () t)))
             (true (tuatara.io:path-kind (concatenate 'string root "to"))))
        (sb-int:unencapsulate 'tuatara.io::open-directory-entry 'counting)))))

(define-test (core-edges zip64-archive-said-as-such)
  ;; an archive whose directory is told by a zip64 record is said to be one, not damaged
  (let ((octets (make-array (+ 56 20 22) :element-type '(unsigned-byte 8) :initial-element 0)))
    (tuatara.text:octets-put-integer octets #x06064b50 4 :at 0)
    (tuatara.text:octets-put-integer octets #x07064b50 4 :at 56)
    (tuatara.text:octets-put-integer octets 0 8 :at 64)
    (tuatara.text:octets-put-integer octets 1 4 :at 72)
    (tuatara.text:octets-put-integer octets #x06054b50 4 :at 76)
    (tuatara.text:octets-put-integer octets #xFFFF 2 :at 86)
    (tuatara.text:octets-put-integer octets #xFFFFFFFF 4 :at 88)
    (tuatara.text:octets-put-integer octets #xFFFFFFFF 4 :at 92)
    (let ((said (handler-case (progn (tuatara.io:zip-entries octets) nil)
                  (tuatara.io:zip-error (condition) (princ-to-string condition)))))
      (true (and said (search "zip64" said)) "~a" said))))

(define-test (core-edges zip-in-parts-said)
  ;; the last part of an archive split over several files is said to be one in parts, not damaged
  (let ((octets (make-array 22 :element-type '(unsigned-byte 8) :initial-element 0)))
    (tuatara.text:octets-put-integer octets #x06054b50 4 :at 0)
    (tuatara.text:octets-put-integer octets 2 2 :at 4)
    (tuatara.text:octets-put-integer octets 1 2 :at 8)
    (tuatara.text:octets-put-integer octets 1 2 :at 10)
    (tuatara.text:octets-put-integer octets 46 4 :at 12)
    (let ((said (handler-case (progn (tuatara.io:zip-entries octets) nil)
                  (tuatara.io:zip-error (condition) (princ-to-string condition)))))
      (true (and said (search "in parts" said)) "~a" said))))

(define-test (core-edges shown-place-bound-as-checked)
  ;; a place shown to a program shut in is given to bwrap as a descriptor of what was checked: a part
  ;; of its path swapped for a link after the check is refused, and a missing place is left out
  (with-test-directory (dir)
    (let* ((root (string-right-trim "/" (namestring dir)))
           (part (format nil "~a/part" root))
           (shown (format nil "~a/shown" part))
           (elsewhere (format nil "~a/elsewhere" root))
           (opened (list nil)))
      (ensure-directories-exist (format nil "~a/" shown))
      (ensure-directories-exist (format nil "~a/shown/" elsewhere))
      (let ((arguments (tuatara.io::mount-arguments (list shown) '() '() :opened opened)))
        (unwind-protect (true (member "--ro-bind-fd" arguments :test #'equal) "~s" arguments)
          (dolist (fd (car opened)) (sb-posix:close fd))))
      (setf (car opened) nil)
      (is equal '() (remove-if-not (lambda (word) (search "missing" word))
                                   (tuatara.io::mount-arguments (list (format nil "~a/missing" root)) '() '()
                                                                :opened opened)))
      (sb-int:encapsulate 'tuatara.io::check-shown-place 'swapped-after
                          (lambda (original place)
                            (prog1 (funcall original place)
                              (when (search "/part/shown" place)
                                (rename-file (format nil "~a/" part) (format nil "~a/kept/" root))
                                (sb-posix:symlink elsewhere part)))))
      (unwind-protect
           (fail (tuatara.io::mount-arguments (list shown) '() '() :opened opened) tuatara.io:file-system-error)
        (sb-int:unencapsulate 'tuatara.io::check-shown-place 'swapped-after)
        (dolist (fd (car opened)) (sb-posix:close fd))))))

(define-test (core-edges home-refused-in-its-own-words)
  ;; the home directory, reached through a link too, is refused saying why
  (with-test-directory (dir)
    (let ((home (string-right-trim "/" (sb-ext:native-namestring (user-homedir-pathname))))
          (link (format nil "~ahome-link" (namestring dir))))
      (sb-posix:symlink home link)
      (false (tuatara.io:shown-place-p link))
      (let ((said (handler-case (progn (tuatara.io::check-shown-place link) nil)
                    (tuatara.io:file-system-error (condition) (princ-to-string condition)))))
        (true (and said (search "home directory" said)) "~a" said)))))

(define-test (core-edges empty-group-not-signalled)
  ;; once a program's group is found empty, no signal is sent to its number, which another may now have
  (let ((group-kills 0))
    (sb-int:encapsulate 'tuatara.io::signal-group 'counted
                        (lambda (original group signal)
                          (let ((there (funcall original group signal)))
                            (when (and (= signal sb-unix:sigkill) (not there)) (incf group-kills))
                            there)))
    (unwind-protect
         (let ((process (tuatara.io:start-program (list (tuatara.io:find-program "sh") "-c" "sleep 0.2"))))
           (sleep 0.05)
           (sb-thread:join-thread (tuatara.io::end-unwanted-program process) :default nil :timeout 10))
      (sb-int:unencapsulate 'tuatara.io::signal-group 'counted))
    (is = 0 group-kills)))

(define-test (core-edges xml-comments-hold-no-elements)
  ;; a tag within a comment or CDATA is no element, as the XML reader has it
  (let ((xml "<w:body><!-- <w:p>old</w:p> --><w:p>one</w:p><![CDATA[<w:p>]]><w:p>two</w:p></w:body>"))
    (is equal '("<w:p>one</w:p>" "<w:p>two</w:p>")
        (mapcar (lambda (element) (subseq xml (car element) (cdr element))) (tuatara.text:xml-elements xml "w:p")))
    (is equal '("w:p" "w:p") (mapcar #'first (tuatara.text:xml-top-elements xml 8 (- (length xml) 9))))))

(define-test (core-edges xml-short-comment-agreed)
  ;; "<!-->" ends no comment for any of the readers: the element inside is in the comment for each
  (let ((xml "<r><!--><a/>--><b/></r>"))
    (is equal '("#document" nil ("r" nil ("b" nil))) (tuatara.text:xml-parse xml))
    (is equal '() (tuatara.text:xml-elements xml "a"))
    (is equal '("b") (mapcar #'first (tuatara.text:xml-top-elements xml 3 (- (length xml) 4))))))

(define-test (core-edges backup-of-a-long-name)
  ;; a file whose name is near the longest a name may be has a backup beside it all the same
  (with-test-directory (dir)
    (let ((path (tuatara.io:path-join (namestring dir) (make-string 240 :initial-element #\c))))
      (put-file path "kept")
      (multiple-value-bind (fd backup) (tuatara.io::backup-copy path (tuatara.io:path-stamp path))
        (unwind-protect (is string= "kept" (file-text backup))
          (sb-posix:close fd)
          (ignore-errors (sb-posix:unlink backup)))))))

(define-test (core-edges sandbox-needs-descriptor-binds)
  ;; a bwrap that cannot be given the places it shows as descriptors is not used: nothing is shown by name
  (with-test-directory (dir)
    (let ((stand-in (put-program (merge-pathnames "bwrap" dir)
                                 (format nil "#!/bin/sh~%case \"$1\" in~%--version) echo 'bubblewrap 0.7.0' ;;~%~
                                              --help) echo 'usage: bwrap [OPTIONS...] [--] COMMAND' ;;~%esac~%"))))
      (unwind-protect
           (let ((tuatara.io::*bwrap-name* stand-in))
             (multiple-value-bind (status detail) (tuatara.io:sandbox-status :again t)
               (is eq :broken status)
               (true (search "--ro-bind-fd" detail) "~a" detail)))
        (tuatara.io:sandbox-status :again t)))))

(define-test (core-edges late-edit-copy-let-go)
  ;; an edit asking a copy of the tree, answered late, leaves the helper running: the copy its late
  ;; answer names is let go over the same connection, which is used again after
  (let ((deleted '()))
    (call-with-fake-helper (lambda (fd how body)
                             (case how
                               (23 (sleep 0.6) (fake-send fd 1 0 (words 42)))
                               (8 (push (octets-u32 body 0) deleted) (fake-send fd 1 0 (words)))
                               (16 (fake-send fd 1 0 (words 0)))))
                           (lambda (helper)
                             (false (nth-value 1 (tuatara.syntax:edit-tree (tuatara.syntax::%make-tree helper 1)
                                                                           (list (list 0 0 1 '(0 . 0) '(0 . 0)
                                                                                       '(0 . 1)))
                                                                           :copy t)))
                             (true (tuatara.runtime:wait-until (lambda () deleted) 5))
                             (is equal '(42) deleted)
                             (true (tuatara.syntax:helper-alive helper))
                             (true (tuatara.runtime:wait-until
                                    (lambda () (tuatara.syntax::helper-idle helper)) 5))
                             (is = 1 (length (tuatara.syntax::helper-connections helper)))
                             (false (tree-holds-error-p (tuatara.syntax::%make-tree helper 1)))
                             (true (tuatara.syntax:helper-alive helper))))))

;;; Late replies of a helper

(defparameter *late-copy-reply* (concatenate '(vector (unsigned-byte 8)) (words 4 1 0 42))
  "A whole reply to an edit asking a copy: the copy's number 42.")

(defun fake-send-in-parts (fd octets &rest cuts)
  "Write OCTETS to FD in parts, cut at each of CUTS (octet offsets), the
parts 0.6 seconds apart; NIL when a part cannot be written."
  (sb-sys:with-pinned-objects (octets)
    (loop for (from to) on (append (list 0) cuts (list (length octets)))
          while to
          do (unless (= from 0) (sleep 0.6))
             (unless (eq t (tuatara.io:foreign-transfer fd (sb-sys:sap+ (sb-sys:vector-sap octets) from) (- to from)
                                                     :write nil))
               (return nil))
          finally (return t))))

(defun late-edit (helper &key copy)
  "Tell the tree numbered 1 of HELPER of an edit, asking a copy when COPY:
true when the helper answered in time."
  (nth-value 1 (tuatara.syntax:edit-tree (tuatara.syntax::%make-tree helper 1)
                                         (list (list 0 0 1 '(0 . 0) '(0 . 0) '(0 . 1)))
                                         :copy copy)))

(defun late-readers-gone-p ()
  "True when no thread reads a late reply of a helper."
  (notany (lambda (thread) (equal (sb-thread:thread-name thread) "syntax helper's late reply"))
          (sb-thread:list-all-threads)))

(define-test (core-edges late-reply-read-in-parts)
  ;; a late reply cut in its header, or in its body, is read on from where it was cut
  (dolist (cut '(6 14))
    (let ((deleted '()))
      (call-with-fake-helper (lambda (fd how body)
                               (case how
                                 (23 (fake-send-in-parts fd *late-copy-reply* cut))
                                 (8 (push (octets-u32 body 0) deleted) (fake-send fd 1 0 (words)))))
                             (lambda (helper)
                               (false (late-edit helper :copy t))
                               (true (tuatara.runtime:wait-until (lambda () deleted) 5) "cut at ~d" cut)
                               (is equal '(42) deleted)
                               (true (tuatara.syntax:helper-alive helper)))))))

(define-test (core-edges late-reader-ends-helper-as-hung)
  ;; a late reply that never comes whole ends the helper as hung, its buffer's text no more parsed
  (let ((tuatara.syntax:*syntax-helper-wait* 1)
        (buffer (tuatara.buffer:make-buffer "late.rs" :text "fn main() {}")))
    (unwind-protect
         (call-with-fake-helper (lambda (fd how body)
                                  (declare (ignore body))
                                  (when (= how 23) (fake-send-in-parts fd (subseq *late-copy-reply* 0 6))))
                                (lambda (helper)
                                  (setf (tuatara.syntax::helper-buffer helper) buffer)
                                  (false (late-edit helper :copy t))
                                  (true (tuatara.runtime:wait-until (lambda () (not (tuatara.syntax:helper-alive helper)))
                                                                    5))
                                  (is eq :hung (tuatara.syntax:helper-ended helper))
                                  (true (member :all (tuatara.syntax::faulted-names buffer)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (core-edges late-edit-without-copy-closes)
  ;; an edit asking no copy, answered late, closes its connection at once; one asking a copy whose
  ;; late answer names none deletes nothing, and keeps its connection
  (let ((deleted '()))
    (call-with-fake-helper (lambda (fd how body)
                             (case how
                               (23 (sleep 0.6) (fake-send fd 1 0 (words 0)))
                               (8 (push (octets-u32 body 0) deleted) (fake-send fd 1 0 (words)))))
                           (lambda (helper)
                             (false (late-edit helper))
                             (true (tuatara.runtime:wait-until
                                    (lambda () (null (tuatara.syntax::helper-connections helper))) 0.2))
                             (true (tuatara.syntax:helper-alive helper))))
    (call-with-fake-helper (lambda (fd how body)
                             (case how
                               (23 (sleep 0.6) (fake-send fd 1 0 (words 0)))
                               (8 (push (octets-u32 body 0) deleted) (fake-send fd 1 0 (words)))))
                           (lambda (helper)
                             (false (late-edit helper :copy t))
                             (true (tuatara.runtime:wait-until (lambda () (tuatara.syntax::helper-idle helper)) 5))
                             (true (tuatara.syntax:helper-alive helper))))
    (is eq nil deleted)))

(define-test (core-edges late-readers-held-to-a-few)
  ;; late replies awaited at once are few: past them, the helper is ended as hung
  (let ((tuatara.syntax:*syntax-helper-wait* 5))
    (call-with-fake-helper (lambda (fd how body) (declare (ignore fd how body)))
                           (lambda (helper)
                             (dotimes (i 2)
                               (false (late-edit helper :copy t))
                               (true (tuatara.syntax:helper-alive helper) "after ~d" (1+ i)))
                             (false (late-edit helper :copy t))
                             (false (tuatara.syntax:helper-alive helper))
                             (is eq :hung (tuatara.syntax:helper-ended helper))))
    (true (tuatara.runtime:wait-until #'late-readers-gone-p 5))))

(define-test (core-edges late-reader-ended-with-helper)
  ;; a helper ended while its late reply is awaited leaves no reader and no connection behind
  (let ((deleted '()))
    (call-with-fake-helper (lambda (fd how body)
                             (case how
                               (23 (sleep 1) (fake-send fd 1 0 (words 42)))
                               (8 (push (octets-u32 body 0) deleted) (fake-send fd 1 0 (words)))))
                           (lambda (helper)
                             (false (late-edit helper :copy t))
                             (tuatara.syntax::end-helper helper :stopped)
                             (true (tuatara.runtime:wait-until
                                    (lambda () (null (tuatara.syntax::helper-connections helper))) 3))
                             (true (tuatara.runtime:wait-until #'late-readers-gone-p 3))))
    (is eq nil deleted)))

(define-test (core-edges comment-ends-read-alike)
  ;; "<!-->" begins a comment, and does not end it, wherever elements are found by tag
  (let ((xml "<w:body><!--> <w:p>x</w:p> --><w:p>y</w:p></w:body>"))
    (is equal '("<w:p>y</w:p>")
        (mapcar (lambda (element) (subseq xml (car element) (cdr element))) (tuatara.text:xml-elements xml "w:p")))
    (is = 1 (length (tuatara.text:xml-top-elements xml 8 (- (length xml) 9))))))

(define-test (core-edges large-bounded-repeats-refused)
  ;; a repeat bounded at many times counts as one without bound; a few times does not
  (false (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "(a+){2,25}b") "aab"))
  (false (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "(a|a){1,30}b") "aab"))
  (true (cl-ppcre:scan (tuatara.syntax::compile-regex-for-query "(a+){2,3}b") "aab")))

(define-test (core-edges xml-elements-read-once)
  ;; elements found by tag read the text once: many comments before them, many elements after the one asked
  ;; for, many top elements each found in turn
  (let ((comments (format nil "<w:body>~{~a~}<w:p>x</w:p></w:body>" (make-list 30000 :initial-element "<!---->")))
        (paragraphs (format nil "<w:body>~{~a~}</w:body>" (make-list 20000 :initial-element "<w:p>x</w:p>"))))
    (multiple-value-bind (found ended) (within-seconds 1 (lambda () (tuatara.text:xml-elements comments "w:p")))
      (true ended "not found within a second")
      (is = 1 (length found)))
    (multiple-value-bind (found ended)
        (within-seconds 1 (lambda () (tuatara.text:xml-top-elements paragraphs 8 (- (length paragraphs) 9))))
      (true ended "not found within a second")
      (is = 20000 (length found)))))

(define-test (core-edges zip-stored-entry-sizes-checked-first)
  ;; a stored entry whose packed size is not its size is refused before its octets are copied; a name
  ;; longer than an archive holds is said to be that
  (let* ((big (make-array (* 32 1024 1024) :element-type '(unsigned-byte 8) :initial-element 7))
         (octets (tuatara.io:zip-octets (list (cons "big.bin" big))))
         (entry (copy-list (first (tuatara.io:zip-entries octets)))))
    (setf (getf entry :size) 10)
    (let* ((before (bytes-consed))
           (refused (handler-case (progn (tuatara.io:zip-entry-octets octets entry) nil)
                      (tuatara.defaults::zip-error () t))))
      (true refused)
      (let ((made (- (bytes-consed) before)))
        (true (< made (* 8 1024 1024)) "~:d octets made" made))))
  (let ((said (handler-case (progn (tuatara.io:zip-octets (list (cons (make-string 70000 :initial-element #\a) "x")))
                                   nil)
                (error (e) (princ-to-string e)))))
    (true (search "a name of 70,000 octets" said))))

(define-test (core-edges zip-entry-held-to-its-size)
  ;; a deflated entry that unpacks to more than its size says is refused, never unpacked past it
  (let* ((octets (deflated-zip))
         (entry (copy-list (zip-entry-named octets "long.xml"))))
    (setf (getf entry :size) 100)
    (fail (tuatara.defaults::zip-entry-octets octets entry) 'tuatara.defaults::zip-error)))

(define-test (core-edges kind-words-carry-no-controls)
  ;; what a file is said to be may name words of its own (a script's program, a PDF's version): controls in them
  ;; are written as codes, never sent on
  (flet ((words (&rest parts) (tuatara.io:octets-kind (apply #'octets-of parts))))
    (dolist (words (list (words "#!/bin/" 27 "[2Jsh" 10 "echo" 10)
                         (words "%PDF-" 27 "[1m" 10)
                         (words "%PDF-1" #x9B "2J" 10)))
      (true (stringp words))
      (false (find-if #'tuatara.text:control-code-p words :key #'char-code) "~s" words))
    (true (search "^[[1" (words "%PDF-" 27 "[1m" 10)))
    (true (search "1.7" (words "%PDF-1.7" 10)))))

(define-test (core-edges goes-on-after-memory-runs-out)
  ;; a window whose drawing, or a command that, takes all memory: each time room is made before anything else runs, so
  ;; that a thread asking for a little next does not end the editor, and saving is said to come first; the text typed
  ;; meanwhile is saved
  (dolist (case '("drawing" "command"))
    (surviving (shown case :script "test/core-edges/out-of-memory.lisp" :heap "1GB")
      (true (<= 10 (getf shown :failed)) "~a: failed ~a" case (getf shown :failed))
      (true (< (getf shown :held) 60) "~a: ~a% of the heap in use after" case (getf shown :held))
      (true (some (lambda (row) (search "save your files now (C-x s)" row)) (getf shown :said)) "~a: ~s" case shown)
      (is string= (format nil "~afirst~%" (make-string 10 :initial-element #\x)) (getf shown :saved)))))

(define-test (core-edges changes-copied-before-memory-runs-out)
  ;; memory taken in small pieces ends the editor inside a collection, nothing signalled: what was typed is in its
  ;; auto-saved copy by then, long before the wait of *AUTO-SAVE-IDLE* is over
  (loop repeat 3
        do (with-test-directory (dir)
             (let ((printed (nth-value 2 (survives-in-child "small" :script "test/core-edges/small-pieces.lisp"
                                                                    :directory dir)))
                   (copies (directory (merge-pathnames "copies/*.*" dir) :resolve-symlinks nil)))
               (is = 1 (length copies) "~a" (subseq printed (max 0 (- (length printed) 600))))
               (dolist (copy copies)
                 (true (uiop:string-prefix-p "abc" (uiop:read-file-string copy)) "~a" copy))))))

(define-test (core-edges room-made-again-where-a-collection-left-little)
  ;; a collection that freed little is followed by one more in the command loop, where what held the memory is
  ;; left, and no more than that; none where the heap is short no longer, or never was
  (loop for (short at-once later) in '(((t t t t) 1 1) ((t t nil) 1 0) ((t nil) 1 0) ((nil) 0 0))
        do (let ((collections 0) (tuatara.runtime::*room-still-short* nil) (tested sb-thread:*current-thread*))
             ;; what the threads of other tests ask meanwhile, as the watch on the memory does, is answered as ever
             (sb-int:encapsulate 'tuatara.runtime:heap-short-p 'test
                                 (lambda (f &rest used)
                                   (if (eq tested sb-thread:*current-thread*) (pop short) (apply f used))))
             (sb-int:encapsulate 'sb-ext:gc 'test
                                 (lambda (f &rest options)
                                   (if (eq tested sb-thread:*current-thread*)
                                       (incf collections)
                                       (apply f options))))
             (unwind-protect
                  (progn (true (tuatara.runtime:make-room-after (make-condition 'sb-kernel::heap-exhausted-error)))
                         (is = at-once collections)
                         (dotimes (time 3) (tuatara.defaults::room-again-tick nil))
                         (is = later (- collections at-once)))
               (sb-int:unencapsulate 'tuatara.runtime:heap-short-p 'test)
               (sb-int:unencapsulate 'sb-ext:gc 'test)))))

(define-test (core-edges room-made-only-where-there-is-little)
  ;; pieces of work each refused one thing larger than the heap leave nothing to collect: no collection is asked for
  (is = 0 (nth-value 1 (counting-calls (sb-ext:gc :stub nil)
                         (counting-calls (tuatara.runtime:heap-short-p :stub nil)
                           (fail (tuatara.runtime:run-tasks
                                  (coerce (loop repeat 40
                                                collect (lambda ()
                                                          (length (make-array (sb-ext:dynamic-space-size)
                                                                              :element-type '(unsigned-byte 8)))))
                                          'simple-vector))
                               'storage-condition))))))

(defun descriptors-given ()
  "What a program started by a call of the C library, which closes nothing itself, is given beside its standard
three: (N . WHAT) for each descriptor, WHAT what it is open on, those of the listing itself left out."
  (uiop:with-temporary-file (:pathname listing)
    (let ((name (sb-ext:native-namestring listing)))
      (sb-alien:alien-funcall
       (sb-alien:extern-alien "system" (function sb-alien:int sb-alien:c-string))
       (format nil "ls -l /proc/self/fd > ~a" name))
      (let ((found '()))
        (dolist (line (uiop:read-file-lines listing) (nreverse found))
          (cl-ppcre:register-groups-bind ((#'parse-integer fd) what) (" ([0-9]+) -> (.*)$" line)
            (unless (or (<= fd 2) (string= what name) (uiop:string-prefix-p "/proc/" what))
              (push (cons fd what) found))))))))

(define-test (core-edges descriptors-kept-from-programs)
  ;; what the editor opens and copies for itself does not reach a program a library starts
  (let ((before (descriptors-given)))
    (flet ((given () (set-difference (descriptors-given) before :test #'equal)))
      (tuatara.io:call-with-program (list (tuatara.io:find-program "sleep") "5")
                                    (lambda (process)
                                      (declare (ignore process))
                                      (is equal '() (given) "the ends of a program's pipes"))
                                    :input :stream :output :stream :error :stream)
      (let ((process (tuatara.io:start-program (list (tuatara.io:find-program "sleep") "5") :pty t)))
        (unwind-protect (is equal '() (given) "the terminal of a program")
          (tuatara.io:done-with-program process)))
      (let ((fd (sb-posix:open "/" (logior sb-posix:o-rdonly tuatara.runtime:+o-cloexec+))))
        (unwind-protect
             (let ((seen :none))
               (tuatara.io::map-directory-fd (lambda (name)
                                               (declare (ignore name))
                                               (when (eq seen :none) (setf seen (given))))
                                             fd "/")
               (is equal '() seen "a directory being read"))
          (sb-posix:close fd)))
      ;; of the pipes to gpg, the ends it is given and no others
      (tuatara.defaults::call-with-gpg-pipes
       "a passphrase" t
       (lambda (pipe second status)
         (is equal (sort (list (first pipe) (first second) (second status)) #'<) (sort (mapcar #'car (given)) #'<)
             "the pipes to gpg"))))))

(define-test (core-edges descriptors-handed-to-a-program-arrive)
  ;; one opened so that programs do not get it, made ready by FD-FOR-PROGRAM, is open in the program given it
  (multiple-value-bind (in out) (tuatara.io:new-pipe tuatara.runtime:+o-cloexec+)
    (let ((in (tuatara.runtime:fd-for-program in)))
      (unwind-protect
           (progn
             (tuatara.io:write-octets out (tuatara.text:string-octets "handed over") :path "a pipe")
             (sb-posix:close (shiftf out nil))
             (is equal "handed over"
                 (tuatara.io:call-with-program
                  (list (tuatara.io:find-program "cat") (format nil "/proc/self/fd/~d" in))
                  (lambda (process)
                    (tuatara.text:octets-string (tuatara.io::read-stream-octets (sb-ext:process-output process))))
                  :output :stream :preserve-fds (list in))))
        (sb-posix:close in)
        (when out (sb-posix:close out))))))

(defun interrupted-in-lisp (function)
  "Whether FUNCTION, called here, was found running Lisp code alone when this
thread was interrupted a fifth of a second later."
  (let ((thread sb-thread:*current-thread*) (found :none))
    (sb-thread:make-thread (lambda ()
                             (sleep 1/5)
                             (sb-thread:interrupt-thread
                              thread (lambda ()
                                       (setf found (and (tuatara.runtime:interrupted-in-lisp-p 'interrupted-in-lisp) t))
                                       (when found (throw 'interrupted nil))))))
    (catch 'interrupted (funcall function))
    found))

(define-test (core-edges interrupted-in-lisp-p)
  ;; code interrupted is told to be Lisp's or C's, a call back into Lisp from C as C's
  (is eq t (interrupted-in-lisp (lambda () (loop))))
  (is eq nil (interrupted-in-lisp (lambda () (sleep 1/2))))
  (is eq nil (interrupted-in-lisp (lambda () (sb-ext:run-program "/usr/bin/sleep" '("0.5"))))))

(defstruct (giving-job (:include tuatara.runtime:job))
  "A job that gives a program its input.")

(define-test (core-edges input-cut-short-never-acted-on)
  ;; a program stopped while its input is written is ended before that input is closed, so that one that reads to the
  ;; end and then notes how much it had never notes a part: at any moment, deaf to being asked to end, and gone to a
  ;; session of its own
  (with-test-directory (dir)
    (let* ((acted (namestring (merge-pathnames "acted" dir)))
           (reader (namestring (merge-pathnames "reader.sh" dir)))
           (input (make-string 8000000 :initial-element #\a))
           (octets (tuatara.text:string-octets input))
           (environment (list "PATH=/usr/bin:/bin"))
           (state (sb-ext:seed-random-state 2)))
      (alexandria:write-string-into-file (format nil "n=$(wc -c)~%echo $n >> '~a'~%" acted) reader)
      (labels ((sh (script) (list "/bin/sh" "-c" (format nil script reader)))
               (noted ()
                 (and (probe-file acted)
                      (mapcar #'parse-integer (remove "" (uiop:split-string (file-text acted) :separator '(#\Newline))
                                                      :test #'string=))))
               (cut () (remove (length octets) (noted)))
               (git (script cancel)
                 (tuatara.git::run-git-process (sh script) environment :input input :cancel cancel))
               (filter (script job write)
                 (tuatara.io:filter-through-program (sh script) write :job job :environment environment))
               (all-of-it (fd)
                 ;; a stop is taken for the end, as a writer may
                 (handler-case (tuatara.io:write-octets fd octets) (tuatara.io:file-system-error () nil)))
               (some-of-it (fd)
                 (tuatara.io:write-octets fd octets :end 1000)
                 (sleep 0.3)
                 (error "No more of it.")))
        ;; stopped at random moments
        (dolist (function (list (lambda (job) (git "exec sh '~a'" (tuatara.runtime:job-cancel job)))
                                (lambda (job) (filter "exec sh '~a'" job #'all-of-it))))
          (loop repeat 300
                do (let ((job (tuatara.runtime:start-job-thread (make-giving-job) function :name "giving")))
                     (sleep (+ 0.002 (random 0.02 state)))
                     (tuatara.runtime:job-stop job)
                     (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil :timeout 20))))
        (is equal '() (cut) "stopped at random")
        ;; asked to stop with no job to end it, deaf to SIGTERM, reading slowly
        (dolist (script '("trap '' TERM; sleep 0.5; sh '~a'" "exec 3<&0; setsid sh '~a' <&3 & exit 0"
                          "sleep 0.5; sh '~a'"))
          (let ((cancel (list nil)))
            (sb-thread:make-thread (lambda () (sleep 0.2) (setf (car cancel) t)))
            (git script cancel)
            (fail (filter script nil #'some-of-it))
            (tuatara.io:program-output (sh script) :input input :seconds 1/5)))
        (sleep 3)
        (is equal '() (cut) "stopped, left by an error, out of time")
        ;; given all of it, it acts
        (true (nth-value 1 (tuatara.io:program-output (sh "exec sh '~a'") :input input :seconds 10)))
        (is eql (length octets) (first (last (noted))))))))

(define-test (core-edges git-ended-for-a-full-drive-says-so)
  ;; git shut in and ended as its drive has too little room says that and what to do, as what git said or, where
  ;; that was not asked for, as git refused
  (sb-int:encapsulate 'tuatara.io:sandbox-run 'full
                      (lambda (original &rest arguments)
                        (declare (ignore original arguments))
                        (values (make-array 0 :element-type '(unsigned-byte 8)) :full "the drive is full" nil)))
  (unwind-protect
       (flet ((git (&rest keys) (apply #'tuatara.git::run-git-shut-in (list "git" "log") '() '() keys)))
         (multiple-value-bind (octets ok too-large said) (git :errors t)
           (declare (ignore octets))
           (false ok)
           (false too-large)
           (true (uiop:string-prefix-p "stopped: the drive of " said) "~a" said)
           (true (search "set *cache-directory*" said))
           (true (search "too little room" (tuatara.git::git-failure-words "log" said))))
         (true (search "too little room"
                       (handler-case (progn (git) "") (tuatara.git::git-refused (e) (princ-to-string e))))))
    (sb-int:unencapsulate 'tuatara.io:sandbox-run 'full)))

(define-test (core-edges transpose-lines-leaves-a-byte-order-mark-first)
  ;; the mark is no part of the line that changes places
  (let* ((mark (string (code-char #xFEFF))) (text (format nil "~aone~%two~%three~%" mark)))
    (flet ((after (keys) (session-text (nth-value 1 (run-keys keys :text text)))))
      (dolist (keys '("C-x C-t" "C-n C-x C-t" "C-f C-x C-t"))
        (is string= (format nil "~atwo~%one~%three~%" mark) (after keys) "~a" keys))
      (is string= text (after "C-n C-x C-t C-x u")))))

(define-test (core-edges word-motions-past-a-byte-order-mark)
  ;; going back over the first word of a file with a byte-order mark ends, at the start of the text
  (let ((b (tuatara.buffer:make-buffer "bom" :file "/nonexistent/bom.txt"
                                             :text (tuatara.text:string-octets (format nil "~chello there~%"
                                                                                       (code-char #xFEFF))))))
    (unwind-protect
         (is = 0 (handler-case (sb-ext:with-timeout 5
                                  (tuatara.text:rope-line-start
                                   (tuatara.buffer:buffer-text b)
                                   (tuatara.defaults::words-backward b (tuatara.defaults::words-forward b 0 1) 1)))
                    (sb-ext:timeout () -1)))
      (tuatara.buffer:kill-buffer b))))

(define-test (core-edges sorting-leaves-a-byte-order-mark-first)
  ;; the mark is no part of the first line: it stays first, once, and that line sorts by its own text
  (let* ((mark (string (code-char #xFEFF))) (text (format nil "~ac 3~%a 1~%~%b 2~%a 1~%" mark)))
    (flet ((after (&rest keys)
             (session-text (nth-value 1 (run-keys (append '("C-x h") keys (list :wait)) :text text)))))
      (loop for (command . lines) in '(("sort-lines" "" "a 1" "a 1" "b 2" "c 3")
                                       ("reverse-region" "a 1" "b 2" "" "a 1" "c 3")
                                       ("sort-paragraphs" "b 2" "a 1" "" "c 3" "a 1")
                                       ("delete-duplicate-lines" "c 3" "a 1" "" "b 2"))
            for said = (after (typed command))
            do (is string= (format nil "~a~{~a~%~}" mark lines) said "~a" command))
      (is string= text (after (typed "sort-lines") :wait "C-x u"))
      (is string= text (after (typed "reverse-region") :wait "C-x u")))))
