;;;; lisp/files/hash.lisp --- Sums (SHA-256, SHA-1, MD5) of a file on disk or of the selected text, in the background.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x sha256-sum sums the file the buffer visits or shows as it is on disk, or
;;;; with a selection the octets selected, or in a buffer with no file its whole
;;;; text; in a list of files it sums the files chosen there
;;;; (lisp/files/file-sums.lisp).
;;;; The sum is shown, kept in *Messages* and put on the kill ring to paste into
;;;; notes. A thread of its own reads the octets in pieces, a file through a
;;;; descriptor opened without changing its access time where the system allows,
;;;; and sums them with OpenSSL's libcrypto, whose SHA-256 uses the processor's
;;;; SHA instructions, several times as fast as GNU sha256sum. Without that
;;;; library the octets are written to sha256sum through a pipe instead.
;;;; Progress shows in the mode line, and M-x stop-job stops it. Nothing of the
;;;; file is run: the library only reads the octets it is given, and the program
;;;; is started with an argument list, never through a shell.

(in-package #:tuatara.defaults)

(defvar *hash-library* '("libcrypto.so.3" "libcrypto.so.4")
  "OpenSSL's crypto library, which sums with the processor's SHA instructions:
its name, or a list of names (OpenSSL 3's, then 4's), the first that loads
used; NIL, or none that can be loaded, and *HASH-PROGRAM* sums instead.")

(defvar *hash-program* "sha256sum"
  "The program that sums when *HASH-LIBRARY* cannot: GNU coreutils' sha256sum,
found on the PATH, which reads octets on its standard input and prints their
SHA-256 sum in hex.")

(defvar *hash-piece* (* 8 1024 1024)
  "Octets read and summed at a time: the step of the progress shown and of stopping.")

(defparameter *hash-carried-settings* '(*hash-library* *hash-program* *hash-piece*)
  "The settings a sum reads as it works, carried to the thread it works on as
they are on the editor's when it starts (TUATARA.RUNTIME:CARRY-SETTINGS).")

(defvar *hash-wait* 1/2
  "Seconds sha256-sum waits for a sum before letting the work go on in the
background.")

(define-record (hash-job (:include tuatara.runtime:job) (:constructor %make-hash-job) (:copier nil))
  "A SHA-256 sum computed for BUFFER, a job (TUATARA.RUNTIME:JOB): WHAT is
summed, for messages, TOTAL octets of it, the car of DONE counting those
summed so far; SUM, once done."
  (what nil :documentation "What HASH-JOB sums, as its messages name it.")
  (total 0 :documentation "How many octets HASH-JOB sums in all.")
  (done (list 0) :documentation "A list whose car counts the octets HASH-JOB has summed so far.")
  (sum nil :documentation "The SHA-256 sum HASH-JOB computed, NIL until it is done.")
  (then nil :documentation "A function of HASH-JOB called as it is taken in, in place of saying its sum, or NIL."))

(tuatara.runtime:define-job-words hash-job
  :at-exit :quiet
  :doing "Summing"
  :description (format nil "Summing ~a" (hash-job-what job))
  :verb (format nil "sum ~a" (hash-job-what job))
  :left-words "nothing summed")

(defun hash-library-p ()
  "The name of the library of *HASH-LIBRARY* that is loaded, loading it for the
first sum (FOREIGN-LIBRARY-P), or NIL when there is none."
  (find-if #'foreign-library-p (alexandria:ensure-list *hash-library*)))

(defun hash-progress (job)
  "How much of JOB is summed, from 0 to 99 while it runs."
  (tuatara.runtime:running-percent (car (hash-job-done job)) (hash-job-total job)))

(defmethod tuatara.runtime:job-percent ((job hash-job))
  "How much of the sum JOB is done, from 0 to 99 while it runs."
  (hash-progress job))

(defun close-source (source)
  "Have SOURCE, a source for SUM-SOURCE, let go of what it holds (a file read
through, FILE-SOURCE), however the sum ended: called with NIL instead of a
buffer, a source does so and gives 0. Twice is as once."
  (funcall source nil))

(defun digest-facts (digest)
  "What a sum by DIGEST, :SHA256, :SHA1 or :MD5, is made with, three values: its
name, how many octets it has, and the program that sums by it without
*HASH-LIBRARY*."
  (ecase digest
    (:sha256 (values "SHA-256" 32 *hash-program*))
    (:sha1 (values "SHA-1" 20 "sha1sum"))
    (:md5 (values "MD5" 16 "md5sum"))))

(defun sum-source (source buffer &key (digest :sha256) (cancel (list nil)) (done (list 0)) job)
  "The sum, in hex, of the octets SOURCE gives, by DIGEST (:SHA256, :SHA1 or :MD5),
summed by *HASH-LIBRARY* when it is there, else by the digest's program
\(DIGEST-FACTS); NIL when CANCEL's car turns true first. SOURCE is a function
that fills BUFFER with the next octets and returns how many, 0 at the end;
each piece is added to DONE's car. A program summing them is JOB's, when
given, which stopping ends. SOURCE is closed at the end, however it comes
\(CLOSE-SOURCE)."
  (unwind-protect (if (hash-library-p)
                      (library-sum source buffer digest cancel done)
                      (multiple-value-bind (name octets program) (digest-facts digest)
                        (declare (ignore name))
                        (program-sum source buffer program (* 2 octets) cancel done job)))
    (close-source source)))

(tuatara.runtime:define-c-function ("EVP_MD_CTX_new" evp-md-ctx-new) :pointer
  "A new digest context of *HASH-LIBRARY*, a null pointer when none could be made.")

(tuatara.runtime:define-c-function ("EVP_MD_CTX_free" evp-md-ctx-free) :void
  "Let go of the digest context CONTEXT."
  (context :pointer))

(tuatara.runtime:define-c-function ("EVP_sha256" evp-sha256) :pointer
  "The SHA-256 digest of *HASH-LIBRARY*.")

(tuatara.runtime:define-c-function ("EVP_sha1" evp-sha1) :pointer
  "The SHA-1 digest of *HASH-LIBRARY*.")

(tuatara.runtime:define-c-function ("EVP_md5" evp-md5) :pointer
  "The MD5 digest of *HASH-LIBRARY*.")

(tuatara.runtime:define-c-function ("EVP_DigestInit_ex" evp-digest-init) :int
  "Begin a sum by DIGEST in CONTEXT, ENGINE a null pointer; 1 when it began."
  (context :pointer) (digest :pointer) (engine :pointer))

(tuatara.runtime:define-c-function ("EVP_DigestUpdate" evp-digest-update) :int
  "Add the COUNT octets at DATA to the sum in CONTEXT; 1 when they were added."
  (context :pointer) (data :pointer) (count :size))

(tuatara.runtime:define-c-function ("EVP_DigestFinal_ex" evp-digest-final) :int
  "Write the sum in CONTEXT at OUT, SIZE a null pointer; 1 when it was written."
  (context :pointer) (out :pointer) (size :pointer))

(defun library-sum (source buffer digest cancel done)
  "The sum SUM-SOURCE gives with DIGEST, summed by *HASH-LIBRARY*, CANCEL and
DONE as it has them, SOURCE left open."
  (let ((ctx (evp-md-ctx-new))
        (null (sb-sys:int-sap 0)))
    (when (sb-sys:sap= ctx null) (refuse "OpenSSL could not start a sum"))
    (unwind-protect
         (progn
           (unless (= 1 (evp-digest-init ctx (ecase digest
                                              (:sha256 (evp-sha256)) (:sha1 (evp-sha1)) (:md5 (evp-md5)))
                                          null))
             (refuse "OpenSSL could not start a ~a sum" (digest-facts digest)))
           (loop for n = (if (car cancel) (return-from library-sum nil) (funcall source buffer))
                 while (plusp n)
                 do (unless (= 1 (sb-sys:with-pinned-objects (buffer)
                                   (evp-digest-update ctx (sb-sys:vector-sap buffer) n)))
                      (refuse "OpenSSL could not add to a sum"))
                    (incf (car done) n))
           (let ((sum (make-array (nth-value 1 (digest-facts digest)) :element-type '(unsigned-byte 8))))
             (unless (= 1 (sb-sys:with-pinned-objects (sum)
                            (evp-digest-final ctx (sb-sys:vector-sap sum) null)))
               (refuse "OpenSSL could not end a sum"))
             (tuatara.text:octets-hex sum)))
      (evp-md-ctx-free ctx))))

(defun program-sum (source buffer program digits cancel done job)
  "The sum SUM-SOURCE gives, DIGITS hex digits long, written through a pipe to
PROGRAM, which prints it, CANCEL, DONE and JOB as it has them, SOURCE left
open. Signals, with what the program said, when it prints no sum."
  (tuatara.io:call-with-program
   (list (or (tuatara.io:find-program program) (refuse "There is no program ~a to take the sum with" program)))
   (lambda (process)
     (let ((fd (sb-sys:fd-stream-fd (sb-ext:process-input process))))
       (loop for n = (if (car cancel) 0 (funcall source buffer))
             while (plusp n)
             do (handler-case (tuatara.io:write-octets fd buffer :end n :path program)
                  ;; it ended without reading everything: what it printed says why
                  (tuatara.io:file-system-error () (return)))
                (incf (car done) n)))
     (ignoring-errors-reported ("closing the input of ~a" program) (close (sb-ext:process-input process)))
     (tuatara.io:wait-for-program process)
     (unless (car cancel)
       (let* ((output (with-output-to-string (s)
                        (loop for line = (read-line (sb-ext:process-output process) nil) while line
                              do (write-line line s))))
              (said (string-trim '(#\Newline #\Space) output)))
         (if (and (eql (sb-ext:process-exit-code process) 0) (>= (length said) digits)
                  (every (lambda (c) (ascii-digit-p c 16)) (subseq said 0 digits)))
             (string-downcase (subseq said 0 digits))
             (refuse "~a failed~@[: ~a~]" program (and (plusp (length said)) said))))))
   :job job :input :stream :output :stream :error :output :external-format :default))

(defun file-source (fd path)
  "A source for SUM-SOURCE of the octets of the file open as file descriptor
(FD) (PATH for messages) to its end, read at explicit offsets while the
system reads ahead; to the end found, not the size reported, which is 0 for
the files the kernel makes up as they are read (/proc). A large file is read
through once (TUATARA.TEXT:BEGIN-FILE-READ-PASS), so that summing it leaves
in memory what was there; called with NIL, it lets go of that (CLOSE-SOURCE)."
  (let ((at 0)
        (pass (tuatara.text:begin-file-read-pass fd (tuatara.io:stamp-size (tuatara.io:fd-stamp fd path)) path)))
    (lambda (buffer)
      (if (null buffer)
          ;; closed (CLOSE-SOURCE)
          (progn (tuatara.text:end-file-read-pass (shiftf pass nil)) 0)
          (progn
            (tuatara.text:file-read-pass-note pass at (+ at (length buffer)))
            (let ((n (handler-bind ((error (lambda (e)
                                             (declare (ignore e))
                                             (tuatara.text:end-file-read-pass (shiftf pass nil)))))
                       (tuatara.io:read-fd-at fd buffer at :path path))))
              (if (plusp n)
                  (progn (unless pass (tuatara.io:advise-will-need fd (+ at n) (length buffer)))
                         (incf at n))
                  (tuatara.text:end-file-read-pass (shiftf pass nil)))
              n))))))

(defun range-source (octets ranges)
  "A source for SUM-SOURCE of OCTETS, a vector of octets or a rope, giving the
runs RANGES names one after the other, each (START . END), from START below
END. Signals an error when a run does not lie within OCTETS."
  (let ((size (if (tuatara.text:rope-p octets) (tuatara.text:rope-octet-length octets) (length octets))))
    (loop for (start . end) in ranges
          unless (and (typep start 'fixnum) (typep end 'fixnum) (<= 0 start end size))
            do (error "Octets ~a to ~a are not within the ~:d there are." start end size)))
  (let ((at (or (car (first ranges)) 0)) (end (or (cdr (first ranges)) 0)) (more (rest ranges))
        (rope (tuatara.text:rope-p octets)))
    (lambda (buffer)
      (loop while (and (= at end) more)
            do (setf at (car (first more)) end (cdr (first more)) more (rest more)))
      (let ((n (if buffer (min (length buffer) (- end at)) 0)))
        (when (plusp n)
          (if rope
              (tuatara.text:rope-copy-into octets at (+ at n) buffer)
              (replace buffer octets :start2 at :end2 (+ at n)))
          (incf at n))
        n))))

(defun hash-piece-octets (total)
  "How many octets a sum of TOTAL octets reads at a time: *HASH-PIECE*, or
TOTAL when less; *HASH-PIECE* for a file that says it holds none, as the files
the kernel makes up as they are read do (/proc, /sys)."
  (if (plusp total) (min *hash-piece* total) *hash-piece*))

(defun start-hash (buffer what total source &optional finish)
  "Start a job summing the TOTAL octets SOURCE gives for BUFFER, WHAT describing
them (TUATARA.RUNTIME:START-JOB-THREAD), which calls FINISH, when given, with
the sum once it has one (to check or signal) and at last with NIL (to let go
of what SOURCE reads), with *HASH-CARRIED-SETTINGS* bound there as they are
here. Returns the job."
  (let ((job (%make-hash-job :buffer buffer :what what :total total)))
    (tuatara.runtime:start-job-thread
     job (tuatara.runtime:carry-settings
          *hash-carried-settings*
          (lambda (job)
            (let ((sum (unwind-protect
                            (let ((sum (sum-source source (make-array (hash-piece-octets total)
                                                                      :element-type '(unsigned-byte 8))
                                                   :cancel (hash-job-cancel job) :done (hash-job-done job)
                                                   :job job)))
                              (when (and sum finish) (funcall finish sum))
                              sum)
                         (when finish (ignoring-errors-reported ("ending the sum") (funcall finish nil))))))
              (setf (hash-job-sum job) sum (hash-job-status job) (if sum :done :stopped)))))
     :name "tuatara sum" :details (format nil "~:d octets" total))))

(defun buffer-summed-file (buffer)
  "The native name of the file \\[sha256-sum] sums for BUFFER, or NIL for none. It is
the one shown as its pages or its picture, the one BUFFER's text was read from
without visiting it (its :TEXT-OF-FILE local, which a preview and a file's
metadata have), or the one it visits."
  (let ((file (or (tuatara.buffer:buffer-local buffer :viewed-file)
                  (tuatara.buffer:buffer-local buffer :text-of-file)
                  (tuatara.buffer:buffer-file buffer))))
    (and file (tuatara.io:native file))))

(defun buffer-file-sum-name (buffer)
  "What the sum of BUFFER's file (BUFFER-SUMMED-FILE) is said to be of: its name and
\"on disk\", or for a file on another machine the copy here of it."
  (let ((remote (buffer-remote-name buffer)) (path (buffer-summed-file buffer)))
    (cond (remote (format nil "the copy here of ~a" remote))
          ((remote-copy-p path) "the copy here of a file on another machine")
          (t (format nil "~a on disk" (abbreviated-path path))))))

(defun open-to-sum (path)
  "The file at PATH opened to be summed, a list: its file descriptor (FD), its
stamp, whether the kernel makes it up as it is read, and the source of its
octets (FILE-SOURCE), NIL for what is no regular file. Reads the disk."
  (let ((fd (tuatara.io:open-for-reading path t)) (opened nil))
    (unwind-protect
         (let ((stamp (tuatara.io:fd-stamp fd path)))
           (setf opened (list fd stamp
                              (eq :pseudo (tuatara.io:file-system-class (tuatara.io:fd-file-system fd)))
                              (and (eq (tuatara.io:stamp-kind stamp) :regular) (file-source fd path)))))
      (unless opened (sb-posix:close fd)))))

(defun hash-file (buffer path called)
  "Start summing the file at PATH as it is on disk, for BUFFER, CALLED so in
what is said; or say why not and return NIL. It is opened in the background and
waited for, the editor reading keys (WAIT-FOR-LOOK). A file that changes while
it is summed has no one sum: that is said instead, except for the files the
kernel makes up as they are read."
  (let ((cell (list nil)) (started nil))
    (flet ((let-go (opened)
             (destructuring-bind (fd stamp made-up source) opened
               (declare (ignore stamp made-up))
               (when source (close-source source))
               (sb-posix:close fd))))
      (unwind-protect
           (progn
             (wait-for-look (lambda ()
                              ;; opened once the waiting was given up: closed here
                              (let ((opened (open-to-sum path)))
                                (when (sb-ext:compare-and-swap (car cell) nil opened) (let-go opened))))
                            (format nil "Opening ~a" called))
             (destructuring-bind (fd stamp made-up source) (car cell)
               (if (null source)
                   (message "~a is not a regular file: nothing summed" called)
                   (setf started
                         (start-hash buffer (format nil "~a~:[~;, not the buffer's unsaved changes~]"
                                                    called (and buffer (tuatara.buffer:buffer-modified-p buffer)))
                                     (tuatara.io:stamp-size stamp) source
                                     (lambda (sum)
                                       (if sum
                                           (unless (or made-up
                                                       (tuatara.io:same-content-p stamp (tuatara.io:fd-stamp fd path)))
                                             (refuse "~a changed while being summed; sum it again" called))
                                           (sb-posix:close fd))))))))
        (unless started
          (let ((opened (sb-ext:compare-and-swap (car cell) nil :given-up)))
            (when opened (let-go opened))))))
    started))

(defun file-piece (size)
  "Octets to read a file of SIZE octets into a piece at a time: as many as it
holds, at least 4096 and at most *HASH-PIECE*."
  (make-array (max 4096 (min *hash-piece* size)) :element-type '(unsigned-byte 8)))

(defvar *file-sums* (make-hash-table :test 'equal :synchronized t)
  "The SHA-256 sums of files made this session, by what the system tells of
the file summed (FILE-SUM-KEY), at most *FILE-SUMS-KEPT* of them.")

(defvar *file-sums-kept* 65536
  "How many sums of files *FILE-SUMS* holds at most; it is emptied when full.")

(defvar *file-sum-settled-seconds* 2
  "How many seconds a file's change time (ctime) must lie before its summing
began for the sum to be kept for the session (KNOWN-FILE-SHA256); the sum
of a file changed later than that is made again each time it is asked for.")

(defun file-sum-key (stamp)
  "What *FILE-SUMS* knows a file's sum by: its device, inode, size,
modification time and change time (ctime) from STAMP, a list."
  (list (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp) (tuatara.io:stamp-size stamp)
        (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-ctime stamp)))

(defun fd-sum (fd name digest &key (cancel (list nil)) (done (list 0)) buffer)
  "The sum by DIGEST (SUM-SOURCE) of the file open as file descriptor (FD), NAME in
messages, read from its start; NIL when CANCEL's car turned true first. A second
value, true when the file is the same before and after (SAME-STATE-P), and as a
third its stamp before."
  (let* ((before (tuatara.io:fd-stamp fd name))
         (sum (sum-source (file-source fd name) (or buffer (file-piece (tuatara.io:stamp-size before)))
                          :digest digest :cancel cancel :done done)))
    (values sum (and sum (tuatara.io:same-state-p before (tuatara.io:fd-stamp fd name))) before)))

(define-record (made-sum (:constructor make-made-sum (digest sum maker made octets stamp)) (:copier nil))
  "A sum of a file with the file's size and times as it was summed: made by
FILE-SUM alone, so that none of these is of another moment than the sum."
  (digest :sha256 :read-only t :documentation "The digest of MADE-SUM, as FILE-SUM takes it.")
  (sum "" :read-only t :documentation "The sum MADE-SUM is, in hex.")
  (maker "" :read-only t :documentation "What made MADE-SUM, in words (SUM-MAKER).")
  (made 0 :read-only t :documentation "When MADE-SUM was made, a universal time.")
  (octets 0 :read-only t :documentation "How many octets MADE-SUM is of.")
  (stamp nil :read-only t :documentation "The stamp of the file, the same before and after MADE-SUM was made."))

(defun sum-maker (digest)
  "What makes a sum by DIGEST here, in words: the library loaded, or the program."
  (let ((library (hash-library-p)))
    (if library
        (concatenate 'string "OpenSSL's library " library)
        (concatenate 'string "the program " (nth-value 2 (digest-facts digest))))))

(defun file-sum (path digest &key (cancel (list nil)) (done (list 0)) buffer same-as)
  "The sum, in hex, of the file at PATH as it is on disk by DIGEST, :SHA256, :SHA1
or :MD5, as a second value how many octets were summed, and as a third the sum
with the file's size and times as it was summed (a MADE-SUM), for a report
\(TELL-SUMS-REPORT); summed on the thread that asks, as \\[sha256-sum] sums, its access time left alone where the
system allows. Where FILE-SHA256 gives NIL, this says why there is no sum: a
FILE-SYSTEM-ERROR for a file that cannot be read, a link at PATH, which is not
followed, and what is no regular file; a REFUSAL for one that changed while it
was summed. With SAME-AS, a stamp, a file other than the one that stamp was taken
of is an error too, as when a directory on the way was swapped for another. A job
asked to stop ends there (JOB-CHECK-STOP); elsewhere NIL once CANCEL's car is
true. The car of DONE counts the octets summed. BUFFER, octets to read into, is
made when not given: give one for many files. MD5 and SHA-1 show that a file was
not damaged by chance, not that nobody changed it on purpose."
  (tuatara.io:call-with-file
   path
   (lambda (fd name size)
     (declare (ignore size))
     (let ((begun (car done)))
       (multiple-value-bind (sum same stamp) (fd-sum fd name digest :cancel cancel :done done :buffer buffer)
         (cond ((null sum) (tuatara.runtime:job-check-stop) nil)
               (same (let ((octets (- (car done) begun)))
                       (values sum octets (make-made-sum digest sum (sum-maker digest) (get-universal-time)
                                                         octets stamp))))
               (t (refuse "~a changed while being summed" name))))))
   :operation "sum" :follow nil :same-as same-as))

(defun fd-sha256 (fd path &key (cancel (list nil)) (done (list 0)) buffer)
  "The SHA-256 sum, in hex, of the file open as file descriptor (FD) (PATH,
for messages), read from its start at explicit offsets on the thread that
asks, as FILE-SHA256 sums; NIL when it cannot be read or CANCEL's car turns
true first. When the file is the same before and after, as the system tells
\(SAME-STATE-P), and was last changed *FILE-SUM-SETTLED-SECONDS* or more
before the summing began, the sum is kept for the session
\(KNOWN-FILE-SHA256)."
  (let ((begun (tuatara.io:now-nanoseconds)))
    (ignoring-errors-reported ("summing ~a" path)
      (multiple-value-bind (sum same stamp) (fd-sum fd path :sha256 :cancel cancel :done done :buffer buffer)
        (when (and same (<= (tuatara.io:stamp-ctime stamp) (- begun (* *file-sum-settled-seconds* 1000000000))))
          (when (>= (hash-table-count *file-sums*) *file-sums-kept*)
            (clrhash *file-sums*))
          (setf (gethash (file-sum-key stamp) *file-sums*) sum))
        sum))))

(defun file-sha256 (path &key (cancel (list nil)) (done (list 0)) buffer)
  "The SHA-256 sum, in hex, of the file at PATH as it is on disk, summed on the
thread that asks (as \\[sha256-sum] sums, read without changing its access time
where the system allows), the car of DONE counting the octets summed; NIL when
it cannot be read or CANCEL's car turns true first. BUFFER, octets to read
into, is made when not given."
  (let ((fd (ignoring-errors-reported ("opening ~a" path) (tuatara.io:open-for-reading path t))))
    (when fd
      (unwind-protect (fd-sha256 fd path :cancel cancel :done done :buffer buffer)
        (ignoring-errors-reported ("closing ~a" path) (sb-posix:close fd))))))

(defun call-markable (path function)
  "Call FUNCTION while the file at PATH, one just made and yours alone, can be written
by its owner, as a mark can be put on no other; the permissions it had are given back
after. Where they cannot be changed FUNCTION is called all the same."
  (let ((mode (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp path :follow nil)))))
    (if (and (not (logtest #o200 mode))
             (ignoring-errors-reported ("making ~a markable" path)
               (tuatara.io:set-path-mode path (logior #o200 mode))))
        (unwind-protect (funcall function) (tuatara.io:set-path-mode path mode))
        (funcall function))))

(defun summed-still (path stamp sum &key (cancel (list nil)) buffer)
  "The stamp of the file at PATH when it is still the one whose SHA-256 was SUM and
stamp STAMP, or holds the same; else NIL. It is summed again where the stamp seems
another's, as some drives number a file anew when it is renamed; NIL too when
CANCEL's car turns true first."
  (let ((now (tuatara.io:path-stamp path :follow nil :failure nil)))
    (and now (eq :regular (tuatara.io:stamp-kind now))
         (or (tuatara.io:same-content-p stamp now) (equal sum (file-sha256 path :cancel cancel :buffer buffer)))
         now)))

(defun make-checked-copy (source target &key sum (cancel (list nil)) check outside flush)
  "The work of COPY-FILE-CHECKED, which has SUM, CANCEL and CHECK, and of
COPY-FILES-UNTRUSTED. Returns the SHA-256 of the copy and of the original, the
stamp of the copy at TARGET and what CHECK returned; NIL when stopped.
With OUTSIDE the copy is marked as come from outside, or remembered so, before
it has TARGET's name (CALL-KEEPING-UNTRUSTED), and SOURCE, evidence perhaps, is
not read where that would change its access time (OPEN-FOR-READING). With FLUSH
the copy is on the disk before it has that name."
  (let ((in (tuatara.io:open-for-reading source (if outside :keep-times t) :accept '(:regular) :operation "copy")))
    (unwind-protect
         (let* ((checked (and check (funcall check (tuatara.io:fd-real-path in))))
                (before (tuatara.io:fd-stamp in source))
                (buffer (file-piece (tuatara.io:stamp-size before)))
                (original sum) (copy nil) (summed nil))
           (labels ((stopped ()
                      (tuatara.runtime:job-check-stop)
                      (return-from make-checked-copy nil))
                    (copy-to (made)
                      (unless original
                        (setf original (fd-sha256 in source :cancel cancel :buffer buffer)))
                      (unless original
                        (when (car cancel) (stopped))
                        (refuse "~a could not be summed: nothing copied" source))
                      (unless (tuatara.io:copy-open-file-to in source made :cancel cancel) (stopped))
                      (unless (tuatara.io:same-content-p before (tuatara.io:fd-stamp in source))
                        (refuse "~a changed while it was copied: the copy at ~a taken away" source target))
                      (tuatara.io:call-with-file
                       made (lambda (fd path size)
                              (declare (ignore size))
                              (when flush (tuatara.io:flush-fd fd target))
                              (setf summed (tuatara.io:fd-stamp fd path)
                                    copy (fd-sha256 fd path :cancel cancel :buffer buffer)))
                       :follow nil)
                      (unless (equal original copy)
                        (when (car cancel) (stopped))
                        (refuse "the copy at ~a does not have its original's SHA-256: taken away" target))
                      t)
                    (make (&optional naming)
                      (tuatara.io:call-making-copy source target #'copy-to :naming naming)))
             (when (tuatara.io:path-kind target :follow nil)
               (error 'tuatara.io:file-system-error :operation "copy" :path target :errno sb-posix:eexist
                                                    :reason "a file is there already, which is left as it is"))
             (if outside
                 (call-keeping-untrusted source target
                                         (lambda (naming)
                                           (make (lambda (made name)
                                                   (call-markable made (lambda () (funcall naming made name))))))
                                         :origin source)
                 (make))
             (unless (setf summed (summed-still target summed copy :cancel cancel :buffer buffer))
               ;; what was marked may not be what stands there
               (when outside (mark-from-outside target source))
               (when (car cancel) (stopped))
               (refuse "the file at ~a is not the copy that was summed: another program changed it meanwhile, and it ~
                        is left there" target))
             (values copy original summed checked)))
      (sb-posix:close in))))

(defun copy-file-checked (source target &key sum (cancel (list nil)) check)
  "Copy the file SOURCE (where it leads, when it is a link) to TARGET, a new
file, as TUATARA.IO:COPY-REGULAR-FILE copies (never over anything there,
never in a place nothing may be written in, its mode and times kept), and
check the copy's SHA-256 against the original's before it has its name: until
then it has a hidden one beside TARGET. It is on the disk before that too, so
that no power cut leaves it empty or cut short under TARGET. The original is
summed, when SUM is not given, and copied through the one descriptor opened on
it, and found the same afterwards (its size and time of change), so that its
sum is that of the octets copied. Returns the copy's sum and, as a second
value, the original's; an error naming TARGET when the two differ (the copy
taken away) or another program changed the copy since (what is there left), or
SOURCE when it cannot be summed or changed meanwhile. Stopped
when CANCEL's car turns true: what was copied taken away, but for a copy that has
its name already and had to be summed again, a job's work ended
there (TUATARA.RUNTIME:JOB-CHECK-STOP), else NIL returned. Both are summed
in one piece of memory, the file's size or *HASH-PIECE* octets when that is
less. CHECK, when given, is called with where the file opened really is
\(TUATARA.IO:FD-REAL-PATH of the descriptor, NIL when the system does not
say) before anything is summed or copied; an error it signals stops the copy.
Files from outside, whose copies are to stay untrusted, are copied by
COPY-FILES-UNTRUSTED."
  (multiple-value-bind (copy original)
      (make-checked-copy source target :sum sum :cancel cancel :check check :flush t)
    (and copy (values copy original))))

(defun copy-files-untrusted (pairs copied &key (cancel (list nil)) check left-out)
  "Copy each of PAIRS, (FROM . TO), native names, a file from outside and the new file
to make of it, as COPY-FILE-CHECKED does, one after another on the thread
calling. Each copy stays untrusted wherever it goes: it is marked as come from
outside, or remembered so where the drive keeps no marks, before it has its name.
Nothing of a FROM is changed, its access time neither: one another account owns
is refused where reading it would change that, and so is one a link in evidence
leads to (LINK-IN-EVIDENCE). CHECK, when given, is called with FROM and where the
file opened really is, or NIL when the system does not say, before anything of it
is read; an error it signals ends the copying. Once the copying is over, by an
error or a stop too, those made are put on the disk, all by one call, and looked
at again. COPIED is called for each that is as it was made, in their order, with
FROM, TO, its size in octets, the SHA-256 it and its original have, and what CHECK
returned. One that is gone or changed by then, or that may not be on the disk, is
left as it is; LEFT-OUT, when given, is called for it with FROM, TO and why, in
words, and at the end an error names the first of them. Stopped when CANCEL's car
turns true, the file under way taken away."
  (let ((made '()))
    (unwind-protect
         (call-with-outside-names
          pairs
          (lambda ()
            (loop for (from . to) in pairs
                  until (car cancel)
                  do (check-no-link-in-evidence from)
                     (multiple-value-bind (sum original stamp checked)
                         (let ((from from))
                           (make-checked-copy from to :cancel cancel :outside t
                                                      :check (and check (lambda (real) (funcall check from real)))))
                       (declare (ignore original))
                       (when sum (push (list from to stamp sum checked) made))))))
      (tell-of-copies (reverse made) copied left-out cancel))))

(defun tell-of-copies (made copied left-out cancel)
  "The end of COPY-FILES-UNTRUSTED, which has COPIED, LEFT-OUT and CANCEL: put MADE,
the copies, each (FROM TO STAMP SUM CHECKED), on the disk, look at each again and
tell of it, then refuse when any was left out."
  (let ((sync (tuatara.io:file-system-syncer)) (left '()))
    (loop for (from to stamp sum checked) in made
          for failure = (funcall sync to)
          for why = (cond (failure (format nil "whether all of it is on the disk is not known (~a)"
                                           (tuatara.runtime:failure-words failure :said t)))
                          ((summed-still to stamp sum :cancel cancel) nil)
                          ((null (tuatara.io:path-kind to :follow nil)) "it is gone since it was copied")
                          (t
                           ;; what stands there may be another file, with no mark
                           (mark-from-outside to from)
                           (if (car cancel)
                               "the copying was stopped before it was summed again"
                               "it was changed since it was copied")))
          do (cond ((null why) (funcall copied from to (tuatara.io:stamp-size stamp) sum checked))
                   (t (push (cons to why) left)
                      (when left-out (funcall left-out from to why)))))
    (when left
      (destructuring-bind (to . why) (first (last left))
        (refuse "the copy at ~a is not vouched for: ~a~@[; nor ~[~;is one more~:;are ~:*~:d more~]~]"
                to why (and (rest left) (length (rest left))))))))

(defun octets-sum (octets ranges digest)
  "The sum in hex of the runs of OCTETS RANGES names, each (START . END), one
after the other, by DIGEST (:SHA256, :SHA1 or :MD5), as SUM-SOURCE sums."
  (let* ((source (range-source octets ranges))
         (total (tuatara.text:ranges-octets ranges))
         (buffer (make-array (max 1 (min *hash-piece* total)) :element-type '(unsigned-byte 8))))
    (sum-source source buffer :digest digest)))

(defun octets-ranges (octets start end ranges ranges-p)
  "RANGES when RANGES-P (given, an empty list too), else the one run of OCTETS
from START below END (their end when NIL), as a list of (START . END)."
  (if ranges-p
      ranges
      (list (cons start (or end (if (tuatara.text:rope-p octets)
                                    (tuatara.text:rope-octet-length octets)
                                    (length octets)))))))

(defun octets-sha256 (octets &key (start 0) end (ranges nil ranges-p))
  "The SHA-256 sum, in lower-case hex, of OCTETS, a vector of octets or a rope,
from START below END (their end when NIL), summed as \\[sha256-sum] sums.
RANGES, a list of runs (START . END), sums those runs one after the other in
their place instead, as a signature over two parts of a file is made, without
joining them first; START and END are then not looked at, and an empty list
gives the sum of no octets. Signals an error when a run does not lie within
OCTETS. Complexity: O(n) in the octets summed, in memory of at most
*HASH-PIECE* octets."
  (octets-sum octets (octets-ranges octets start end ranges ranges-p) :sha256))

(defun text-digest-name (text)
  "A name for TEXT, a string, to give a file or directory in the cache that
stands for it: the first 32 characters of its SHA-256 sum (OCTETS-SHA256), in
lower-case hex, of its UTF-8 octets. Two texts have the same name only if they
are the same."
  (subseq (octets-sha256 (tuatara.text:string-octets text)) 0 32))

(defun octets-md5 (octets &key (start 0) end (ranges nil ranges-p))
  "The MD5 digest (RFC 1321), in lower-case hex, of OCTETS, a vector of octets
or a rope, from START below END (their end when NIL): a check some file
formats carry, not a safe sum. RANGES, a list of runs (START . END), sums
those runs one after the other in their place instead, without joining them
first; START and END are then not looked at, and an empty list gives the sum
of no octets. Signals an error when a run does not lie within OCTETS.
Complexity: O(n) in the octets summed, in memory of at most *HASH-PIECE*
octets."
  (octets-sum octets (octets-ranges octets start end ranges ranges-p) :md5))

(defmethod tuatara.runtime:job-take-in ((job hash-job))
  "Say how JOB, which has ended, went: show its sum, which *Messages* keeps, and
put it on the kill ring; or say why there is none. Nothing is said once its
buffer was killed. A job given a function to call instead (HASH-JOB-THEN)
calls it."
  (cond
    ((hash-job-then job) (funcall (hash-job-then job) job))
    ((killed-job-buffer-p job))
    (t (ecase (hash-job-status job)
         (:done (kill-text (hash-job-sum job) :append nil)
                (message "SHA-256 of ~a: ~a (copied)" (hash-job-what job) (hash-job-sum job)))
         ((:stopped :failed) (message "~a" (tuatara.runtime:job-ending-words job)))))))

(defun sha256-hex-p (text)
  "True when TEXT is a SHA-256 sum as Tuatara writes one: 64 hexadecimal
digits, 0 to 9 and small a to f, as a string."
  (and (stringp text) (= 64 (length text))
       (every (lambda (c) (or (char<= #\0 c #\9) (char<= #\a c #\f))) text)))

(defun known-file-sha256 (stamp)
  "The SHA-256 sum of the file whose STAMP (PATH-STAMP, FD-STAMP) this is, when
it was summed this session and its device, inode, size, modification time and
change time are as they were then; NIL otherwise. A file written again at its
old size and given back its old modification time has a new change time, so
its old sum is not given. FD-SHA256 and FILE-SHA256 keep the sums they make
of a file unchanged while it was summed and for a few seconds before
\(*FILE-SUM-SETTLED-SECONDS*). Complexity: O(1)."
  (values (gethash (file-sum-key stamp) *file-sums*)))

(defun file-sha256-later (buffer path function &key as-read)
  "Sum the file at PATH as it is on disk in the background, as a job of BUFFER
\(its P sign lit on the mode line, how far it has got in per cent), then call
FUNCTION on the editor's thread with the SHA-256 sum in hex; or with NIL and
the words saying why when it could not be made: no regular file there, one
that cannot be read, one that changed while it was summed, the job stopped
\(\\[stop-job]). With AS-READ, also when the file on disk is no longer the
one BUFFER read (its stamp then and now differ), so that the sum is never
taken for the buffer's text when another program has changed the file. A
file summed this session and not changed since is not read again
\(KNOWN-FILE-SHA256). Nothing touches the file system on the calling thread,
so a file on a mount that no longer answers holds nothing up. Returns at once.
Complexity: O(the file's size) in the background, O(1) for a file summed
before."
  (let* ((name (tuatara.io:native path))
         (read (and as-read buffer (tuatara.io:buffer-file-stamp buffer)))
         (job (%make-hash-job :buffer buffer :what (tuatara.io:native-file-name name) :total 0))
         (said nil))
    (setf (hash-job-then job)
          (lambda (job)
            (funcall function (and (eq (hash-job-status job) :done) (hash-job-sum job))
                     (or said (tuatara.runtime:job-ending-words job)))))
    (tuatara.runtime:start-job-thread
     job (tuatara.runtime:carry-settings
          *hash-carried-settings*
          (lambda (job)
            (let ((stamp (tuatara.io:path-stamp name :failure nil)))
              (cond ((not (and stamp (eq (tuatara.io:stamp-kind stamp) :regular)))
                     (setf said (format nil "~a is not a regular file there" name)))
                    ((and as-read (not (and read (tuatara.io:same-state-p read stamp))))
                     (setf said (format nil "~a has changed on disk since it was read" name)))
                    ((known-file-sha256 stamp)
                     (setf (hash-job-sum job) (known-file-sha256 stamp)))
                    (t (setf (hash-job-total job) (tuatara.io:stamp-size stamp))
                       (let ((sum (file-sha256 name :cancel (hash-job-cancel job) :done (hash-job-done job))))
                         (cond ((null sum))
                               ((tuatara.io:same-state-p stamp (or (tuatara.io:path-stamp name :failure nil) stamp))
                                (setf (hash-job-sum job) sum))
                               (t (setf said (format nil "~a changed while being summed" name)))))))
              (setf (hash-job-status job) (if (hash-job-sum job) :done :stopped)))))
     :name "tuatara sum")
    nil))

(define-command sha256-sum (:cursors :once)
  "Show the SHA-256 sum of the file the buffer visits or shows as it is on disk (of a
file on another machine, its copy here), or with a selection of the octets
selected, or in a buffer with no file of its whole text, saying which; keep it in
*Messages* and put it on the kill ring.

In a list of files (\\[rimu], \\[trash-manager]) the files marked are summed, or
with none marked the one on the line, and of a directory every file below it. The
result is a report in a new buffer: who made the sums and when, what could not be
summed and why, then each file with its size, times and sum. It stays until you
kill it (\\[kill-buffer]), and \\[sums-report-save] there writes it to a file. The
sum of a single file is put on the kill ring too. Links are not followed. A
selection in the list is not looked at: mark the files.

A preview, a file's pages or picture, its metadata and an archive's contents are
summed as the file they show, never as the text shown.

Files are read without changing their access time where the system allows. What
takes long is summed in the background with its progress in the mode line;
\\[stop-job] stops it. While another job runs in the buffer it waits its turn
\(\\[jobs-manager])."
  (let* ((b (current-buffer))
         (paths (mode-chosen-files (buffer-major-mode b) b)))
    (multiple-value-bind (start end)
        (and (null paths) (tuatara.buffer:buffer-mark-active-p b) (tuatara.buffer:buffer-region b))
      (let ((selection (and start (< start end))))
        (run-or-queue b (cond (paths (summing-words paths))
                              (selection (format nil "Summing the selection (~:d octet~:p)" (- end start)))
                              ((buffer-summed-file b)
                               (format nil "Summing ~a" (buffer-file-sum-name b)))
                              (t (format nil "Summing ~a's text" (tuatara.buffer:buffer-name b))))
                      (and selection (list (cons start :before) (cons end :after)))
                      (lambda (&optional start end)
                        (if paths (sum-files b paths) (start-sum b start end))))))))

(defun start-sum (b start end)
  "Start the sum \\[sha256-sum] makes for B: of its text from START to END when
given, else of its file on disk (BUFFER-SUMMED-FILE), or of its whole text
without one; say how it goes."
  (let* ((path (and (null start) (buffer-summed-file b)))
         (job (cond (start
                     (start-hash b (format nil "the selection (~:d octet~:p)" (- end start)) (- end start)
                                 (range-source (tuatara.buffer:buffer-text b) (list (cons start end)))))
                    ((and path (remote-name-p path))
                     (message "~a is on another machine: open it, and its copy here is summed" path)
                     nil)
                    (path (hash-file b path (buffer-file-sum-name b)))
                    (t (let ((size (tuatara.buffer:buffer-size b)))
                         (start-hash b (format nil "~a's text (~:d octet~:p), not of a file"
                                               (tuatara.buffer:buffer-name b) size)
                                     size (range-source (tuatara.buffer:buffer-text b) (list (cons 0 size)))))))))
    (when job
      (take-in-soon job *hash-wait* (format nil "Summing ~a" (hash-job-what job))))))
