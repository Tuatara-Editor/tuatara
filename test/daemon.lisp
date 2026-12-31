;;;; test/daemon.lisp --- An editor in the background and its clients, over real local sockets.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test daemon
  :description "tuatara --daemon runs an editor with no screen, listening in a directory of the user's alone.
tuatara --client shows it in a terminal: a frame of its own, buffers of its own, C-x C-c closing it alone with
the exit code its files left. The daemon takes no other user's or container's program, one of a name runs at
once, and M-x daemon-quit or tuatara --stop stops it.")

;;; A daemon in this process, and clients of it on fake screens

(defvar *test-daemons* 0
  "How many daemons the tests have started: each is named for its number.")

(defun start-test-daemon (&optional (name (format nil "test~d" (incf *test-daemons*))))
  "Start a daemon in this process, NAME, by default one named for the tests,
its editor on a thread of its own, once it takes clients; three values: the
daemon, the thread, and its name."
  (let* ((daemon (tuatara.defaults::open-daemon name))
         (ready (sb-thread:make-semaphore :name "test daemon ready"))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (call-without-grammar-questions
                     (lambda ()
                       (tuatara.defaults::run-daemon-editor daemon
                                                            :ready (lambda () (sb-thread:signal-semaphore ready))))))
                  :name "test daemon")))
    (unless (sb-thread:wait-on-semaphore ready :timeout 60)
      (error "The test daemon did not start"))
    (values daemon thread name)))

(defun daemon-editor ()
  "The editor of the test daemon running now."
  (tuatara.command:running-editor))

(defun in-daemon (function)
  "Call FUNCTION on this thread while the test daemon's editor waits, and
return what it returns: to look at the editor's state, or change it."
  (tuatara.command:call-with-editor-held function :words "A test"))

(defun stop-test-daemon (thread)
  "Stop the test daemon whose editor runs on THREAD, if it runs still, and
wait for it; true when it ended."
  (let ((editor (daemon-editor)))
    (when (and editor (sb-thread:thread-alive-p thread))
      (in-daemon (lambda () (setf (tuatara.command:editor-running editor) nil)))))
  (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))

(defmacro with-test-daemon ((name &optional (thread (gensym "THREAD")) (daemon (gensym "DAEMON")) named)
                            &body body)
  "Run BODY with NAME bound to the name of a daemon started in this process
\(START-TEST-DAEMON), NAMED when given, THREAD to the thread its editor runs
on and DAEMON to the daemon, stopped after."
  `(multiple-value-bind (,daemon ,thread ,name) ,(if named `(start-test-daemon ,named) '(start-test-daemon))
     (declare (ignorable ,daemon ,name))
     (unwind-protect (progn ,@body)
       (stop-test-daemon ,thread))))

(defun attach-test-client (name &key (directory "/tmp/") files safe merge diff stop terminal environment standard-input
                                     (width 70) (height 14) window joins another (frames 1) far)
  "A client of the daemon NAME on a fake screen of WIDTH by HEIGHT, a window
when WINDOW. It asks for what a client started so asks for (FILES, each a
path or (PATH LINE COLUMN), SAFE, MERGE, DIFF, STOP, TERMINAL, ENVIRONMENT,
STANDARD-INPUT, a descriptor passed, JOINS, the word of a window the daemon
asked for, FRAMES, FAR as a client on another machine). ANOTHER opens a
window the daemon asks for. Returns three values: the fake screen, the
thread running the client, which returns its exit code and words as a list,
and the client."
  (let ((local (make-instance 'queued-fake-frontend :width width :height height :font-steps (and window 0)))
        (fd (tuatara.io:connect-to (tuatara.defaults::daemon-path name "socket"))))
    (tuatara.frontend:frontend-start local)
    (let ((client (tuatara.frontend:make-remote-client
                   fd local
                   :request (tuatara.frontend:make-request
                             :directory (namestring directory) :terminal terminal :environment environment
                             :files (mapcar (lambda (file)
                                              (if (consp file) file (list (namestring file) nil nil))) files)
                             :safe safe :merge merge :diff diff :stop stop :wait t
                             :standard-input (and standard-input t) :joins joins :frames frames :far far)
                   :standard-input standard-input :another another)))
      (values local
              (sb-thread:make-thread (lambda () (multiple-value-list (tuatara.frontend:run-remote-client client)))
                                     :name "test client")
              client))))

(defun type-keys (local keys)
  "Type KEYS, a key sequence as a string (\"C-x C-c\"), at LOCAL, a client's fake screen."
  (dolist (spec (tuatara.frontend:parse-key-sequence keys))
    (type-at local (tuatara.frontend:make-event :key :key (tuatara.frontend:spec-key spec)))))

(defun showing-now (local text)
  "True when the last frame LOCAL, a fake screen, painted shows TEXT, wrapped
onto the next row or not (FAKE-SCREEN-ACROSS-ROWS): a question naming a file
wraps where the length of the file's path says."
  (let ((screen (tuatara.frontend.fake:fake-screen local)))
    (and screen (search text (tuatara.frontend.fake:fake-screen-across-rows screen)) t)))

(defun shows (local text &optional (seconds 20))
  "Wait until LOCAL, a client's fake screen, shows TEXT in its last frame, at
most SECONDS; true when it does."
  (wait-until (lambda () (showing-now local text)) seconds))

(defun client-ends (runner &optional (seconds 20))
  "What the client thread RUNNER returned, its exit code and words as a
list, waiting SECONDS at most; :LATE when it has not ended."
  (sb-thread:join-thread runner :timeout seconds :default :late))

(defun window-opener (name &key (after 0))
  "Two values. The first is a function of a client and a word that opens
another window of a test client of the daemon NAME, attached with that word
AFTER seconds, as a client in a window does when the daemon asks it for one.
The second is a cell whose car is the list of the windows it opened, newest
first, each (FAKE-SCREEN RUNNER CLIENT) as ATTACH-TEST-CLIENT gives them."
  (let ((opened (list '())))
    (values (lambda (client word)
              (declare (ignore client))
              (flet ((open-it ()
                       (multiple-value-bind (local runner window) (attach-test-client name :window t :joins word)
                         (push (list local runner window) (car opened)))))
                (if (plusp after)
                    (sb-thread:make-thread (lambda () (sleep after) (open-it)) :name "test window opener")
                    (open-it))))
            opened)))

(defun live-client-frames ()
  "How many frames of the test daemon's editor its clients that have not
ended have: the frames shown, the one with no screen left out."
  (in-daemon (lambda ()
               (let ((editor (daemon-editor)))
                 (count-if (lambda (frame)
                             (let ((client (tuatara.command:frame-client frame)))
                               (and client (tuatara.command:client-remote client)
                                    (not (tuatara.command:client-ended client))
                                    (not (tuatara.command:idle-frame-p editor frame)))))
                           (tuatara.command:editor-frames editor))))))

;;; The directory, the lock and who may connect

(define-test (daemon directory-refusals)
  ;; the directory of sockets must be a directory, no link, the user's, and for the user alone
  (let ((uid (sb-posix:geteuid)))
    (flet ((refusal (mode &optional (owner uid) (private t))
             (tuatara.defaults::runtime-directory-refusal (tuatara.io:make-stamp 1 2 0 0 1 mode owner 0) "F" uid
                                                       :private private)))
      (false (refusal #o40700))
      (true (search "may be used by others" (refusal #o40755)))
      (true (search "may be used by others" (refusal #o40710)))
      (true (search "a link" (refusal #o120777)))
      (true (search "not a directory" (refusal #o100600)))
      (true (search "another user's" (refusal #o40700 (1+ uid))))
      ;; XDG_RUNTIME_DIR itself need only be closed to others' writing
      (false (refusal #o40755 uid nil))
      (true (refusal #o40777 uid nil))
      (true (search "not there" (tuatara.defaults::runtime-directory-refusal nil "F" uid)))))
  ;; with no XDG_RUNTIME_DIR, or one others may write in, nowhere: no fallback to /tmp
  (let ((tuatara.defaults::*runtime-directory* nil))
    (with-environment-variable ("XDG_RUNTIME_DIR" nil)
      (fail (tuatara.defaults::daemon-directory) 'tuatara.runtime:refusal)
      (sb-posix:setenv "XDG_RUNTIME_DIR" "/tmp" 1)
      (fail (tuatara.defaults::daemon-directory) 'tuatara.runtime:refusal)))
  ;; the tests' own directory, made for them alone
  (let ((directory (tuatara.defaults::daemon-directory)))
    (is = #o700 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp directory :follow nil))))
    (true (search "/runtime/tuatara/" directory))))

(define-test (daemon directories-on-the-way)
  ;; a directory on the way to one kept safe is root's or the user's, written in by others only with the sticky bit
  (let ((uid (sb-posix:geteuid)))
    (flet ((refusal (mode owner)
             (tuatara.defaults::runtime-directory-refusal (tuatara.io:make-stamp 1 2 0 0 1 mode owner 0) "F" uid
                                                       :on-the-way t)))
      (false (refusal #o40755 0))
      (false (refusal #o40755 uid))
      (false (refusal #o41777 0))
      (false (refusal #o41777 uid))
      (true (search "another user's" (refusal #o40755 (1+ uid))))
      (true (search "another user's" (refusal #o41777 (1+ uid))))
      (true (search "may be used by others" (refusal #o40775 uid)))
      (true (search "may be used by others" (refusal #o40777 0)))
      ;; in a rootless container, the system's /tmp shows as owned by the overflow id, which is taken when sticky
      (let ((outside (tuatara.defaults::outside-owner)))
        (when outside
          (false (refusal #o41777 outside))
          (true (search "another user's" (refusal #o40755 outside)))))))
  ;; the directory of sockets is refused when a directory on the way to it is open to others
  (with-test-directory (dir)
    (let ((open (namestring (merge-pathnames "open/runtime/" dir))))
      (ensure-directories-exist open)
      (sb-posix:chmod open #o700)
      (sb-posix:chmod (namestring (merge-pathnames "open/" dir)) #o777)
      (let ((tuatara.defaults::*runtime-directory* open))
        (fail (tuatara.defaults::daemon-directory) 'tuatara.runtime:refusal)))))

(define-test (daemon outside-owner-read-once)
  ;; the namespace's map of user ids is read once, however often a connection asks
  (let ((reads 0))
    (setf tuatara.defaults::*outside-owner* :unknown)
    (sb-int:encapsulate 'uiop:read-file-string 'counting
                        (lambda (function file &rest arguments)
                          (when (equal (namestring file) "/proc/self/uid_map") (incf reads))
                          (apply function file arguments)))
    (unwind-protect
         (is equal (tuatara.defaults::outside-owner) (tuatara.defaults::outside-owner))
      (sb-int:unencapsulate 'uiop:read-file-string 'counting))
    (is = 1 reads)))

(define-test (daemon peer-refusals)
  ;; another user's program, or one in another mount namespace, is refused; the same user's in the same one taken
  (let ((uid (sb-posix:geteuid)) (here (tuatara.io:mount-namespace (sb-posix:getpid))))
    (true here)
    (false (tuatara.defaults::peer-refusal uid here :own-namespace here))
    (true (search "another user's" (tuatara.defaults::peer-refusal (1+ uid) here :own-namespace here)))
    (true (search "container" (tuatara.defaults::peer-refusal uid (cons 1 2) :own-namespace here)))
    (true (tuatara.defaults::peer-refusal uid nil :own-namespace here))))

(define-test (daemon one-of-a-name)
  ;; a second daemon of a name is refused while the first holds its lock; a socket left behind is taken away
  (let ((first (tuatara.defaults::open-daemon "lock-test")))
    (unwind-protect
         (let ((refused (handler-case (progn (tuatara.defaults::close-daemon (tuatara.defaults::open-daemon "lock-test")) nil)
                          (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
           (true (search "runs already" refused)))
      (tuatara.defaults::close-daemon first)))
  ;; a socket a daemon left when it ended without taking it away: no one holds its lock, so it goes
  (let* ((path (tuatara.defaults::daemon-path "stale-test" "socket"))
         (left (tuatara.io:listen-at path)))
    (sb-posix:close left)
    (is eq :socket (tuatara.io:path-kind path :follow nil))
    (tuatara.defaults::close-daemon (tuatara.defaults::open-daemon "stale-test"))
    (false (tuatara.io:path-kind path :follow nil) "taken away as the daemon closed"))
  ;; something else at the socket's path is left as it is, and said
  (let ((path (tuatara.defaults::daemon-path "file-test" "socket")))
    (alexandria:write-string-into-file "mine" path)
    (unwind-protect
         (fail (tuatara.defaults::open-daemon "file-test") 'tuatara.runtime:refusal)
      (delete-file path)))
  ;; names that are not names
  (dolist (name '("" "a/b" "../x" "with space" "ā"))
    (false (tuatara.defaults::daemon-name-p name) "~s taken for a name" name)))

(define-test (daemon refused-where-no-locks-are-kept)
  ;; on a file system that keeps no locks a daemon refuses to start, saying why, as nothing could keep a second
  ;; from starting beside it; a state file there is still written, taken as locked
  (sb-int:encapsulate 'tuatara.runtime:lock-fd 'no-locks (lambda (function &rest arguments)
                                                         (declare (ignore function arguments))
                                                         :unlocked))
  (unwind-protect
       (progn
         (let ((refused (handler-case (progn (tuatara.defaults::close-daemon
                                              (tuatara.defaults::open-daemon "no-locks-test"))
                                             nil)
                          (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
           (true (and refused (search "keeps no locks" refused)) "~a" refused))
         (with-test-directory (dir)
           (let ((path (namestring (merge-pathnames "state" dir))))
             (is eq :written (tuatara.io:call-with-state-lock path (lambda () :written))))))
    (sb-int:unencapsulate 'tuatara.runtime:lock-fd 'no-locks)))

(define-test (daemon refusal-said-to-the-client)
  ;; a client refused before its hello is told why, in words it shows; one of another build is told to restart
  (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
    (tuatara.frontend:refuse-connection mine "This daemon is another user's")
    (let ((local (make-instance 'queued-fake-frontend)))
      (tuatara.frontend:frontend-start local)
      (let ((words (handler-case (progn (tuatara.frontend:make-remote-client theirs local) nil)
                     (tuatara.frontend:remote-refused (condition) (tuatara.frontend:remote-refused-words condition)))))
        (is string= "This daemon is another user's" words)))
    (sb-posix:close theirs))
  (let ((words (tuatara.program::refusal-words
                (make-condition 'tuatara.frontend:remote-refused :words "x" :other "Tuatara 0.0.1") "work")))
    (true (search "the daemon work runs Tuatara 0.0.1" words))
    (true (search "tuatara --stop=work" words))))

;;; Clients

(define-test (daemon client-opens-files-and-leaves-them)
  ;; a client shows its file where +LINE asks; C-x C-c closes it alone, with 0, and its buffer stays
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "kiwi.txt" dir)
                                      (format nil "~{line ~d~%~}" (loop for n from 1 to 40 collect n))))))
      (with-test-daemon (name thread)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list (list file 30 nil)))
          (true (shows local "line 30"))
          (true (shows local "kiwi.txt"))
          (type-keys local "C-x C-c")
          (is equal '(0 nil) (client-ends runner))
          (true (sb-thread:thread-alive-p thread) "the daemon goes on")
          (in-daemon (lambda ()
                       (let ((buffer (tuatara.defaults::buffer-visiting file))
                             (editor (daemon-editor)))
                         (true buffer "its buffer stays")
                         (is = 1 (length (tuatara.command:editor-frames editor)))
                         (true (tuatara.command:idle-frame-p editor (tuatara.command:editor-frame editor))
                               "the frame with no screen is back")
                         (let ((ended (find-if #'tuatara.command:client-ended
                                               (tuatara.command:buffer-clients buffer))))
                           (true ended)
                           ;; of an ended client only what names its directory is kept
                           (false (tuatara.command:client-frontend ended))
                           (false (tuatara.command:client-environment ended)))))))))))

(define-test (daemon key-directory-of-a-client-kept-from-sandboxes)
  ;; where a client's own GNUPGHOME says its keys are is shown to no program shut in, nor a directory holding it, also
  ;; once the client ended; a relative one is taken from where it was started; gpg goes by the daemon's own all the
  ;; same. One of a client on another machine names nothing here
  (with-test-directory (dir)
    (flet ((place (name) (namestring (ensure-directories-exist (merge-pathnames name dir)))))
      (with-test-daemon (name)
        (loop for (named directory far) in `((,(place "work/keys/") "/tmp/" nil) ("keys2" ,(place "code/") nil)
                                             ("" ,(place "empty/") nil) (,(place "there/keys/") "/tmp/" t))
              do (multiple-value-bind (local runner)
                     (attach-test-client name :directory directory :environment `(("GNUPGHOME" . ,named)) :far far)
                   (true (shows local "scratch"))
                   (in-daemon (lambda ()
                                (is equal (sb-posix:getenv "GNUPGHOME")
                                    (tuatara.command:call-in-frame
                                     (daemon-editor) (first (tuatara.command:editor-frames (daemon-editor)))
                                     (lambda () (tuatara.io:program-variable "GNUPGHOME"))))))
                   (type-keys local "C-x C-c")
                   (client-ends runner)))
        (in-daemon (lambda ()
                     (dolist (name '("work/keys/" "work/" "code/keys2/" "code/"))
                       (is equal "your private keys are kept there" (tuatara.io:place-unshown-why (place name))
                           "~a shown" name))
                     (dolist (name '("empty/" "there/keys/" "there/" "work/app/"))
                       (true (tuatara.io:shown-place-p (place name)) "~a not shown" name)))))))
  ;; the client says it, to a daemon on this machine alone
  (with-environment-variable ("GNUPGHOME" "/work/keys")
    (is equal '("GNUPGHOME" . "/work/keys")
        (assoc "GNUPGHOME" (tuatara.program::client-environment) :test #'string=))
    (is eq nil (assoc "GNUPGHOME" (tuatara.program::client-environment t) :test #'string=))))

(define-test (daemon buffers-kept-by-client)
  ;; each client is offered its own buffers; one that ended leaves its group in M-x buffer-manager, to be taken up
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text"))))
      (with-test-daemon (name)
        (multiple-value-bind (a a-runner) (attach-test-client name :directory dir :files (list alpha))
          (true (shows a "alpha text"))
          (multiple-value-bind (b b-runner) (attach-test-client name :directory dir :files (list beta))
            (true (shows b "beta text"))
            ;; C-x b in B offers B's own, not A's
            (type-keys b "C-x b")
            (true (shows b "Switch to buffer"))
            (false (tuatara.frontend.fake:fake-frame-showing b "alpha.txt") "A's buffer is not offered to B")
            (type-keys b "C-g")
            (type-keys a "C-x C-c")
            (is equal '(0 nil) (client-ends a-runner))
            ;; B's list of buffers: A's group, ended, holding A's file
            (type-keys b "C-x C-b")
            (true (shows b "Ended"))
            (true (shows b "client 1"))
            (type-keys b "C-x C-c")
            (is equal '(0 nil) (client-ends b-runner))))))))

(define-test (daemon a-client-gone)
  ;; a client whose connection drops is one that ended: its frames close, the daemon and its buffers go on
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "gone.txt" dir) "still here"))))
      (with-test-daemon (name thread)
        (multiple-value-bind (local runner client) (attach-test-client name :directory dir :files (list file))
          (true (shows local "still here"))
          (tuatara.io:shut-socket (tuatara.frontend::remote-client-fd client))
          (is equal '(nil nil) (client-ends runner))
          (true (wait-until (lambda ()
                              (in-daemon (lambda () (= 1 (length (tuatara.command:editor-frames (daemon-editor)))))))
                            10))
          (true (sb-thread:thread-alive-p thread))
          (true (in-daemon (lambda () (tuatara.defaults::buffer-visiting file)))))))))

(define-test (daemon client-waits-for-a-slow-init-file)
  ;; a client that connects while the daemon still reads its init file is shown once it is read, not refused
  (with-test-directory (dir)
    (let* ((init (put-file (merge-pathnames "init.lisp" dir) "(sleep 3)"))
           (name (format nil "test~d" (incf *test-daemons*)))
           (daemon (tuatara.defaults::open-daemon name))
           (thread (sb-thread:make-thread
                    (lambda ()
                      (let ((tuatara.defaults:*config-file* init))
                        (call-without-grammar-questions
                         (lambda () (tuatara.defaults::run-daemon-editor daemon)))))
                    :name "test daemon"))
           (said 0))
      (unwind-protect
           (let ((tuatara.frontend::*hello-seconds* 1))
             (multiple-value-bind (local runner)
                 (let ((fd (tuatara.io:connect-to (tuatara.defaults::daemon-path name "socket")))
                       (local (make-instance 'queued-fake-frontend :width 70 :height 14)))
                   (tuatara.frontend:frontend-start local)
                   (let* ((greeted (tuatara.frontend:greet-editor fd :starting (lambda () (incf said))))
                          (client (tuatara.frontend:make-remote-client
                                   fd local :request (tuatara.frontend:make-request :directory "/tmp/" :wait t)
                                            :greeted greeted)))
                     (values local (sb-thread:make-thread
                                    (lambda () (multiple-value-list (tuatara.frontend:run-remote-client client)))
                                    :name "test client"))))
               (true (shows local "scratch"))
               (is = 1 said "the wait said once")
               (type-keys local "C-x C-c")
               (is equal '(0 nil) (client-ends runner))))
        (wait-until #'daemon-editor 20)
        (stop-test-daemon thread)))))

(define-test (daemon git-editor-exit-codes)
  ;; tuatara --client as git's editor: C-c C-c saves the message and ends the client with 0, C-c C-k with 1
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "COMMIT_EDITMSG" dir))))
      (with-test-daemon (name thread)
        (dolist (case '(("F i r s t C-c C-c" 0 "First") ("N o p e C-c C-k" 1 "")))
          (destructuring-bind (keys code first) case
            (alexandria:write-string-into-file (format nil "~%# Please enter the commit message.~%") file
                                               :if-exists :supersede)
            (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
              (true (shows local "Please enter"))
              (type-keys local keys)
              (is eql code (first (client-ends runner)))
              (is string= (format nil "~a~%# Please enter the commit message.~%" first) (file-text file))
              (in-daemon (lambda () (let ((buffer (tuatara.defaults::buffer-visiting file)))
                                      (when buffer (tuatara.buffer:kill-buffer buffer))))))))
        (true (sb-thread:thread-alive-p thread) "the daemon goes on")))))

(define-test (daemon merge-exit-code)
  ;; --merge through a client: 0 once MERGED is saved with no conflict left
  (with-test-directory (dir)
    (flet ((file (name text) (namestring (put-file (merge-pathnames name dir) text))))
      (let ((base (file "base.txt" (format nil "one~%two~%three~%")))
            (local-file (file "local.txt" (format nil "one~%TWO~%three~%")))
            (remote (file "remote.txt" (format nil "one~%2~%three~%")))
            (merged (file "merged.txt" (format nil "one~%two~%three~%"))))
        (with-test-daemon (name)
          (multiple-value-bind (local runner)
              (attach-test-client name :directory dir :merge (list local-file base remote merged))
            (true (shows local "<<<<<<< local"))
            (type-keys local "C-c ^ n C-c ^ l C-x C-s")
            (true (wait-until (lambda () (string= (format nil "one~%2~%three~%") (file-text merged))) 10))
            (type-keys local "C-x C-c")
            (is equal '(0 nil) (client-ends runner))))
        ;; one larger than a merge may be counts as not resolved, and the client says why
        (kill-buffers-visiting dir)
        (let ((limit tuatara-user:*differences-limit*))
          (unwind-protect
               (with-test-daemon (name)
                 (alexandria:write-string-into-file (format nil "one~%two~%three~%") merged :if-exists :supersede)
                 (multiple-value-bind (local runner)
                     (attach-test-client name :directory dir :merge (list local-file base remote merged))
                   (true (shows local "<<<<<<< local"))
                   (setf tuatara-user:*differences-limit* 4)
                   (type-keys local "C-x C-c")
                   (destructuring-bind (&optional code words) (client-ends runner)
                     (is eql 1 code)
                     (true (search "could not be looked through for conflicts" words)))))
            (setf tuatara-user:*differences-limit* limit)))))))

(define-test (daemon standard-input-read)
  ;; - through a client: what is piped to it is read by the daemon into *stdin*
  (with-test-directory (dir)
    (with-test-daemon (name)
      (multiple-value-bind (in out) (sb-posix:pipe)
        (let ((octets (tuatara.text:string-octets (format nil "piped to the client~%"))))
          (tuatara.io:with-octets-sap (sap octets) (sb-posix:write out sap (length octets))))
        (sb-posix:close out)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :standard-input in)
          (true (shows local "piped to the client"))
          (true (shows local "*stdin*"))
          (type-keys local "C-x C-c")
          (is eql 0 (first (client-ends runner))))))))

(define-test (daemon encrypted-close-with-client)
  ;; a client's encrypted buffers close with it; one with changes is asked about, C-g keeping the client
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames (format nil "sec~cret.txt" (code-char #x202E)) dir)
                                      "the secret"))))
      (with-test-daemon (name)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "the secret"))
          (let ((buffer (in-daemon (lambda ()
                                     (let ((buffer (tuatara.defaults::buffer-visiting file)))
                                       (tuatara.defaults::note-encrypted buffer (list :symmetric t))
                                       buffer)))))
            (type-keys local "i x")
            (true (wait-until (lambda () (tuatara.buffer:buffer-modified-p buffer)) 10))
            (type-keys local "C-x C-c")
            (true (shows local "Decrypted text has changes not saved"))
            (true (shows local "sec<202E>ret.txt holds decrypted text") "the name beside the question hides nothing")
            (type-keys local "C-g")
            (true (wait-until (lambda () (not (showing-now local "Decrypted text has"))) 10))
            (is eq :late (client-ends runner 1/2) "kept by C-g")
            (true (tuatara.command:live-buffer-p buffer))
            (type-keys local "C-x C-c l")
            (is eql 0 (first (client-ends runner)))
            (true (wait-until (lambda () (not (tuatara.command:live-buffer-p buffer))) 10)
                  "closed with its client")))))))

(define-test (daemon encrypted-save-closes-client-when-done)
  ;; a refused save keeps the client; one going on in the background closes it only once done
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "secret.txt" dir) "the secret")))
          (answer nil)
          (ends '()))
      (with-test-daemon (name)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "the secret"))
          (let ((buffer (in-daemon (lambda ()
                                     (let ((buffer (tuatara.defaults::buffer-visiting file)))
                                       (tuatara.defaults::note-encrypted buffer (list :symmetric t))
                                       buffer)))))
            (type-keys local "i x")
            (true (wait-until (lambda () (tuatara.buffer:buffer-modified-p buffer)) 10))
            (sb-int:encapsulate 'tuatara.defaults::save-buffer-with-care 'answering
                                (lambda (function saved &key then &allow-other-keys)
                                  (declare (ignore function saved))
                                  (when (and answer then) (push then ends))
                                  answer))
            (unwind-protect
                 (progn
                   (type-keys local "C-x C-c s")
                   (is eq :late (client-ends runner 1) "kept, as the save was refused")
                   (true (tuatara.command:live-buffer-p buffer))
                   (setf answer t)
                   (type-keys local "C-x C-c s")
                   (true (wait-until (lambda () ends) 10))
                   (is eq :late (client-ends runner 1) "kept while the save goes on")
                   (true (tuatara.command:live-buffer-p buffer))
                   (in-daemon (lambda ()
                                (tuatara.buffer:buffer-mark-saved buffer)
                                (funcall (first ends) buffer)))
                   (is eql 0 (first (client-ends runner)))
                   (false (tuatara.command:live-buffer-p buffer)))
              (sb-int:unencapsulate 'tuatara.defaults::save-buffer-with-care 'answering))))))))

(define-test (daemon stopped-from-a-client)
  ;; M-x daemon-quit asks once about the changes not saved, n leaving them; the other client exits 1, told why
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "unsaved.txt" dir) "unsaved"))))
      (with-test-daemon (name thread)
        (multiple-value-bind (a a-runner) (attach-test-client name :directory dir :files (list file))
          (multiple-value-bind (b b-runner) (attach-test-client name :directory dir)
            (true (shows a "unsaved"))
            (type-keys a "i x")
            (true (shows a "xunsaved"))
            (true (shows b "scratch"))
            (type-keys b "M-x d a e m o n - q u i t RET")
            (true (shows b "Save the changed buffer unsaved.txt?"))
            (type-keys b "n RET")
            (is equal '(0 nil) (client-ends b-runner))
            (let ((other (client-ends a-runner)))
              (is eql 1 (first other))
              (true (search "stopped" (second other))))
            (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))) "the daemon ended")))))))

(define-modal-test (daemon stopped-with-no-terminal)
  ;; tuatara --stop with no terminal asks nothing: with auto-saving off, changes would be lost, so it stops nothing
  ;; and says which buffers hold them; with it on, the changes are kept as auto-saved copies and the daemon ends
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept")))
          (was tuatara-user:*auto-save*))
      (unwind-protect
           (with-test-daemon (name thread)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
               (true (shows local "kept"))
               (type-keys local "i y")
               (true (shows local "ykept"))
               (setf tuatara-user:*auto-save* nil)
               (let ((said (with-output-to-string (*error-output*)
                             (is eql 1 (tuatara.program::run-client (list :stop name :files '()) :terminal nil)))))
                 (true (search "kept.txt" said))
                 (true (search "goes on" said)))
               (true (sb-thread:thread-alive-p thread) "not stopped")
               (setf tuatara-user:*auto-save* t)
               (is eql 0 (tuatara.program::run-client (list :stop name :files '()) :terminal nil))
               (is eql 1 (first (client-ends runner)))
               (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))
               (let ((copy (tuatara.defaults::auto-save-path file)))
                 (unwind-protect (is string= "ykept" (file-text copy))
                   (ignore-errors (delete-file copy))))))
        (setf tuatara-user:*auto-save* was)))))

(define-test (daemon not-stopped-when-a-copy-cannot-be-written)
  ;; a change whose auto-saved copy cannot be written: tuatara --stop stops nothing, naming the buffer; SIGTERM ends
  ;; the daemon, saying in its log what is lost
  (with-test-directory (dir)
    (put-file (merge-pathnames "blocker" dir) "a file, no directory")
    (let ((tuatara-user:*auto-save* t)
          (tuatara-user:*auto-save-directory* (namestring (merge-pathnames "blocker/copies/" dir)))
          (tuatara.defaults::*daemon* t)
          (stopped 0))
      (with-visited (b (put-file (namestring (merge-pathnames "toroa.txt" dir)) "text"))
        (tuatara.buffer:buffer-insert b 0 "changed ")
        (with-functions-replaced ((tuatara.defaults::stop-daemon
                                   (lambda (&rest arguments) (declare (ignore arguments)) (incf stopped)))
                                  (tuatara.defaults::guard-leaving (constantly nil)))
          (flet ((stop (keep)
                   (let ((words nil))
                     (values (with-output-to-string (*error-output*)
                               (setf words (tuatara.defaults::stop-with-no-one-to-ask nil "ended" :keep-changes keep)))
                             words))))
            (multiple-value-bind (log words) (stop t)
              (declare (ignore log))
              (true (and words (search "toroa.txt" words)) "~s" words))
            (is = 0 stopped)
            (true (search "toroa.txt: they are lost" (stop nil)))
            (is = 1 stopped)))
        (tuatara.buffer:buffer-mark-saved b)))))

(define-modal-test (daemon stopped-from-a-terminal-asks-nothing)
  ;; tuatara --stop from a terminal asks nothing: the changes not saved are written as auto-saved copies and
  ;; the daemon ends, every client told
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept")))
          (was tuatara-user:*auto-save*))
      (unwind-protect
           (with-test-daemon (name thread)
             (setf tuatara-user:*auto-save* t)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
               (true (shows local "kept"))
               (type-keys local "i y")
               (true (shows local "ykept"))
               ;; a terminal the daemon takes as one, though no such device is there
               (sb-int:encapsulate 'tuatara.defaults::checked-terminal 'any
                                   (lambda (f device &rest keys) (declare (ignore f keys)) device))
               (unwind-protect
                    (multiple-value-bind (stopper stopping)
                        (attach-test-client name :directory dir :stop t :terminal "/dev/pts/99")
                      (declare (ignore stopper))
                      (is eql 0 (first (client-ends stopping))))
                 (sb-int:unencapsulate 'tuatara.defaults::checked-terminal 'any))
               (is eql 1 (first (client-ends runner)))
               (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))
               (let ((copy (tuatara.defaults::auto-save-path file)))
                 (unwind-protect (is string= "ykept" (file-text copy))
                   (ignore-errors (delete-file copy))))))
        (setf tuatara-user:*auto-save* was)))))

(define-test (daemon stop-closes-standard-input)
  ;; a client asking only to stop has its standard input closed, never read
  (with-test-directory (dir)
    (with-test-daemon (name thread)
      (multiple-value-bind (in out) (sb-posix:pipe)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :stop t :standard-input out)
          (declare (ignore local))
          (let ((ended (client-ends runner)))
            (is eql 0 (first ended))
            (true (search (format nil "The daemon ~a (pid:~d) is stopped" name (sb-posix:getpid)) (second ended))
                  "~s" ended))
          (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))
          ;; the client closed its own once passed: the daemon's is the only one there was
          (true (pipe-ended-p in) "the daemon's copy of the descriptor is closed"))))))

(define-test (daemon greeting-failed-closes-standard-input)
  ;; a greeting that fails once the client's request is read closes the standard input it passed
  (with-test-directory (dir)
    (with-test-daemon (name)
      (sb-int:encapsulate 'tuatara.defaults::live-client-count 'failing
                          (lambda (function editor)
                            (declare (ignore function editor))
                            (error "A count that fails")))
      (unwind-protect
           (multiple-value-bind (in out) (sb-posix:pipe)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :standard-input out)
               (declare (ignore local))
               (false (eq :late (client-ends runner)))
               (true (pipe-ended-p in) "the daemon's copy of the descriptor is closed")))
        (sb-int:unencapsulate 'tuatara.defaults::live-client-count 'failing)))))

(define-test (daemon clients-taken-after-a-failure-that-passes)
  ;; no connection for want of descriptors, then no thread to greet one on: the clients after it are still taken
  (with-test-directory (dir)
    (with-test-daemon (name thread daemon)
      (flet ((connected (function)
               (let ((fd (tuatara.io:connect-to (tuatara.defaults::daemon-path name "socket"))))
                 (unwind-protect (funcall function fd)
                   (sb-posix:close fd)))))
        (let ((left 2))
          (sb-int:encapsulate 'tuatara.io:accept-on 'failing
                              (lambda (function fd)
                                (if (minusp (decf left)) (funcall function fd) (values nil sb-posix:emfile))))
          (unwind-protect
               (progn (connected (lambda (fd) (declare (ignore fd)) (wait-until (lambda () (< left 2)) 10)))
                      (wait-until (lambda () (minusp left)) 2))
            (sb-int:unencapsulate 'tuatara.io:accept-on 'failing)))
        (when (true (sb-thread:thread-alive-p (tuatara.defaults::daemon-thread daemon)) "still taking connections")
          (true (wait-until (lambda () (zerop (tuatara.defaults::daemon-greeting daemon))) 10))
          (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'failing
                              (lambda (function &rest arguments)
                                (if (equal (getf (rest arguments) :name) "tuatara daemon greeting")
                                    (error "Could not create new OS thread.")
                                    (apply function arguments))))
          (unwind-protect
               (true (connected (lambda (fd)
                                  (wait-until (lambda () (plusp (tuatara.io:poll-fd fd tuatara.io:+pollin+ 0))) 5)))
                     "told that it is refused")
            (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'failing))
          (is = 0 (tuatara.defaults::daemon-greeting daemon))
          (when (true (sb-thread:thread-alive-p (tuatara.defaults::daemon-thread daemon)))
            (multiple-value-bind (local runner) (attach-test-client name :directory dir)
              (true (shows local "scratch"))
              (type-keys local "C-x C-c")
              (is equal '(0 nil) (client-ends runner)))))))))

(define-test (daemon waits-for-a-client-to-ask)
  ;; with no client, what asks waits for one, its frame then; work that asks nothing runs meanwhile
  (with-test-daemon (name)
    (let ((ran nil))
      (tuatara.command:defer-action (lambda () (setf ran (tuatara.command:frame-client
                                                           (tuatara.command:editor-frame (daemon-editor))))))
      (is eq t (in-daemon (constantly t)) "a hold runs with no client")
      (false ran)
      (multiple-value-bind (local runner) (attach-test-client name)
        (true (wait-until (lambda () ran) 10))
        (true (tuatara.command:client-remote ran) "done in the client's frame")
        (type-keys local "C-x C-c")
        (client-ends runner)))))

(defclass lending-fake-frontend (queued-fake-frontend)
  ((lent :initform '() :accessor lending-lent
         :documentation "The words shown each time the terminal was lent, newest first.")
   (given-up :initform (list nil) :accessor lending-given-up
             :documentation "The cons whose car turns true when the terminal lent is given up."))
  (:documentation "A client's fake screen that notes the terminal lent from it."))

(defmethod tuatara.frontend:frontend-lend-terminal ((f lending-fake-frontend) function &key words)
  (push words (lending-lent f))
  (funcall function (lending-given-up f)))

(define-test (daemon lends-a-clients-terminal)
  ;; a program is lent a client's terminal: the client gives it back, shows the words, and takes it again
  (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
    (let* ((local (make-instance 'lending-fake-frontend))
           (maker (progn (tuatara.frontend:frontend-start local)
                         (sb-thread:make-thread
                          (lambda () (tuatara.frontend:make-remote-client
                                      theirs local :request (tuatara.frontend:make-request :terminal "/dev/pts/99"))))))
           (remote (tuatara.frontend:make-remote-frontend mine))
           (client (sb-thread:join-thread maker))
           (runner (sb-thread:make-thread (lambda () (tuatara.frontend:run-remote-client client))))
           (inside nil))
      (is string= "/dev/pts/99" (tuatara.frontend:frontend-terminal-device remote))
      (is eq :done (tuatara.frontend:frontend-lend-terminal remote (lambda (given-up)
                                                                      (setf inside (lending-lent local))
                                                                      (if (car given-up) :given-up :done))
                                                             :words "gpg asks here"))
      (is equal '("gpg asks here") inside "given back before the program ran")
      ;; given up where the client runs, the editor is told; and so when the client goes meanwhile
      (flet ((lent (act)
               (tuatara.frontend:frontend-lend-terminal
                remote (lambda (given-up)
                         (false (car given-up))
                         (funcall act)
                         (tuatara.runtime:wait-until (lambda () (car given-up)) 10)))))
        (true (lent (lambda () (setf (car (lending-given-up local)) t))))
        (setf (lending-given-up local) (list nil))
        (true (lent (lambda () (tuatara.frontend::end-connection remote nil)))))
      (tuatara.frontend:frontend-stop remote)
      (client-done runner))))

(define-test (daemon environment-of-a-client)
  ;; programs started from a client's frame have its variables in place of the daemon's own, and none it lacks
  (let ((display (sb-posix:getenv "DISPLAY")))
    (sb-posix:setenv "DISPLAY" ":99" 1)
    (unwind-protect
         (with-test-daemon (name)
           (multiple-value-bind (local runner)
               (attach-test-client name :environment '(("PATH" . "/client/bin") ("LANG" . "mi_NZ.UTF-8")
                                                       ("GIT_DIR" . "/elsewhere") ("GIT_SSH_COMMAND" . "evil")
                                                       ("GIT_AUTHOR_NAME" . "Aroha") ("GPG_TTY" . "/dev/pts/0")))
             (true (shows local "scratch"))
             (let ((environment (in-daemon (lambda ()
                                             (let ((editor (daemon-editor)))
                                               (tuatara.command:call-in-frame
                                                editor (first (tuatara.command:editor-frames editor))
                                                #'tuatara.io:program-environment))))))
               (true (member "PATH=/client/bin" environment :test #'string=))
               (true (member "LANG=mi_NZ.UTF-8" environment :test #'string=))
               (true (member "GIT_AUTHOR_NAME=Aroha" environment :test #'string=))
               (dolist (name '("DISPLAY=" "GIT_DIR=/elsewhere" "GIT_SSH_COMMAND=" "GPG_TTY="))
                 (false (find-if (lambda (setting) (uiop:string-prefix-p name setting)) environment) "~a passed" name)))
             (type-keys local "C-x C-c")
             (client-ends runner)))
      (if display (sb-posix:setenv "DISPLAY" display 1) (sb-posix:unsetenv "DISPLAY")))))

(define-test (daemon options-read)
  ;; the command line of a daemon, a client and a stop
  (flet ((options (&rest arguments) (tuatara.program::read-options arguments :directory "/nonexistent/")))
    (is string= "default" (getf (options "--daemon") :daemon))
    (is string= "work" (getf (options "--daemon=work") :daemon))
    (is string= "work" (getf (options "--client=work" "--start" "a.txt") :client))
    (true (getf (options "--client" "--start") :start))
    (is string= "default" (getf (options "--stop") :stop))
    (dolist (wrong '(("--daemon" "-Q") ("--client" "-Q") ("--daemon" "a.txt") ("--stop" "a.txt") ("--start")
                     ("--daemon=a/b") ("--daemon" "--client") ("--daemon" "--gui") ("--stop" "--gui")
                     ("--client" "-c" "init.lisp")))
      (true (getf (apply #'options wrong) :error) "~s taken" wrong))
    ;; a client in a window of its own
    (let ((options (options "--client" "--gui" "a.txt")))
      (false (getf options :error))
      (true (getf options :gui)))
    (true (search "-Q" (getf (options "--daemon" "-Q") :error)))
    ;; listing the daemons, here or on another machine
    (is eq t (getf (options "--daemons") :daemons))
    (is string= "build.example" (getf (options "--daemons=build.example") :daemons))
    (is string= "build" (getf (options "--daemons=build:") :daemons))
    (dolist (wrong '(("--daemons" "a.txt") ("--daemons" "--client") ("--daemons=-oProxy")))
      (true (getf (apply #'options wrong) :error) "~s taken" wrong))))

(define-test (daemon daemons-listed)
  ;; tuatara --daemons: each daemon with its process, its clients and its buffers not saved, asked over a client's
  ;; connection that changes nothing; a socket left behind said as gone, one that never answers as not answering
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "listed.txt" dir) "text"))))
      (with-test-daemon (name)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "listed.txt"))
          (in-daemon (lambda () (tuatara.buffer:buffer-insert (tuatara.defaults::buffer-visiting file) 0 "x")))
          (let* ((gone (tuatara.defaults::daemon-path "gone-listed" "socket"))
                 (silent-path (tuatara.defaults::daemon-path "silent-listed" "socket"))
                 (silent (tuatara.io:listen-at silent-path))
                 (frames (live-client-frames)))
            (sb-posix:close (tuatara.io:listen-at gone))
            (unwind-protect
                 (let* ((tuatara.program::*status-seconds* 1)
                        (code nil)
                        (said (with-output-to-string (*standard-output*)
                                (setf code (tuatara.program::list-daemons))))
                        (lines (uiop:split-string said :separator '(#\Newline))))
                   (is = 0 code)
                   (flet ((line (daemon) (find-if (lambda (line) (uiop:string-prefix-p (format nil "~a " daemon) line))
                                                  lines)))
                     (let ((own (line name)))
                       (true own "~a" said)
                       (true (search (format nil "pid ~d, started " (sb-posix:getpid)) own) "~a" own)
                       (let ((unsaved (nth-value 1 (cl-ppcre:scan-to-strings
                                                    "1 client, ([0-9]+) buffers? with changes not saved" own))))
                         (true unsaved "~a" own)
                         (true (and unsaved (plusp (parse-integer (aref unsaved 0)))) "~a" own)))
                     (true (search "gone: it ended without taking its socket away" (line "gone-listed")) "~a" said)
                     (true (search "not answering within 1 seconds" (line "silent-listed")) "~a" said))
                   ;; asking made no frame and no client
                   (is = frames (live-client-frames)))
              (sb-posix:close silent)
              (tuatara.io:remove-file gone)
              (tuatara.io:remove-file silent-path)))
          (in-daemon (lambda () (tuatara.buffer:buffer-mark-saved (tuatara.defaults::buffer-visiting file))))
          (type-keys local "C-x C-c")
          (is equal '(0 nil) (client-ends runner))))))
  ;; none running
  (let ((tuatara.defaults::*runtime-directory*
          (namestring (ensure-directories-exist
                       (merge-pathnames (format nil "no-daemons-~36r/" (random (expt 36 6)))
                                        (tuatara.io:cache-directory))))))
    (unwind-protect
         (progn
           (sb-posix:chmod tuatara.defaults::*runtime-directory* #o700)
           (is string= (format nil "No daemon is running~%")
               (with-output-to-string (*standard-output*) (tuatara.program::list-daemons))))
      (uiop:delete-directory-tree (pathname tuatara.defaults::*runtime-directory*) :validate #'tests-own-path-p))))

(define-test (daemon standing-when-asking-fails)
  ;; a daemon whose connection fails while it is asked how it stands is said to be not answering, with why
  (let* ((name (format nil "failing-~36r" (random (expt 36 6))))
         (path (tuatara.defaults::daemon-path name "socket"))
         (listening (tuatara.io:listen-at path)))
    (sb-int:encapsulate 'tuatara.frontend:ask-editor-status 'failing
                        (lambda (function fd seconds)
                          (declare (ignore function fd seconds))
                          (error "a stand-in failure")))
    (unwind-protect
         (let ((standing (tuatara.program::daemon-standing name)))
           (is equal "not answering: a stand-in failure" standing)
           (is equal "not answering: a stand-in failure" (tuatara.program::standing-words standing)))
      (sb-int:unencapsulate 'tuatara.frontend:ask-editor-status 'failing)
      (sb-posix:close listening)
      (tuatara.io:remove-file path))))

(define-test (daemon standing-when-its-socket-cannot-be-reached)
  ;; a daemon's socket that may not be opened is said to be so, with the system's words, not to be slow to answer
  (let ((name (format nil "barred-~36r" (random (expt 36 6)))))
    (sb-int:encapsulate 'tuatara.io:connect-to 'barred
                        (lambda (function path) (declare (ignore function path)) (values nil sb-posix:eacces)))
    (unwind-protect
         (let ((standing (tuatara.program::daemon-standing name)))
           (is equal (format nil "out of reach: ~a" (sb-int:strerror sb-posix:eacces)) standing))
      (sb-int:unencapsulate 'tuatara.io:connect-to 'barred))))

(defclass listed-host (tuatara.runtime:host)
  ((variables :initarg :variables :reader listed-host-variables
              :documentation "The variables each program started is given, as NAME=VALUE strings."))
  (:documentation "A host whose programs are given VARIABLES and nothing else."))

(defmethod tuatara.io:host-program-environment ((host listed-host))
  (listed-host-variables host))

(define-test (daemon own-variables-ignore-the-client)
  ;; a client's variables are what programs run for it get, never what the editor's own directories and terminal are read from
  (with-environment-variable ("TUATARA_TEST_OWN" "/editor/own")
    (let ((tuatara.runtime:*host* (make-instance 'listed-host :variables '("TUATARA_TEST_OWN=/client/own"))))
      (is string= "/client/own" (tuatara.io:program-variable "TUATARA_TEST_OWN"))
      (is string= "/editor/own" (tuatara.runtime:own-variable "TUATARA_TEST_OWN"))
      (is string= "/editor/own/" (namestring (tuatara.io:own-directory "TUATARA_TEST_OWN")))))
  (with-environment-variable ("TUATARA_TEST_OWN" "relative/own")
    (false (tuatara.io:own-directory "TUATARA_TEST_OWN")))
  (with-environment-variable ("TUATARA_TEST_OWN" "")
    (false (tuatara.io:own-directory "TUATARA_TEST_OWN")))
  (with-environment-variable ("TUATARA_TEST_OWN" nil)
    (false (tuatara.runtime:own-variable "TUATARA_TEST_OWN"))
    (false (tuatara.io:own-directory "TUATARA_TEST_OWN"))))

(define-test (daemon variables-kept-narrowly)
  ;; only variables that say where a client is and who it is: none naming where git works, what it runs, or a terminal
  (dolist (name '("PATH" "LANG" "LC_ALL" "TERM" "DISPLAY" "GIT_AUTHOR_NAME" "GIT_COMMITTER_EMAIL"))
    (true (tuatara.command:client-variable-p name) "~a not kept" name))
  (dolist (name '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_CONFIG_PARAMETERS" "GIT_EXEC_PATH" "GIT_SSH_COMMAND"
                  "GIT_EXTERNAL_DIFF" "GIT_ASKPASS" "GIT_AUTHOR_DATE" "GIT_TRACE" "GIT_EDITOR" "GPG_TTY" "LD_PRELOAD"))
    (false (tuatara.command:client-variable-p name) "~a kept" name))
  ;; a daemon started from a command line keeps none of what that line ran with
  (let ((tuatara.runtime:*host*
          (make-instance 'listed-host
                         :variables '("HOME=/home/k" "PATH=/bin" "LC_TIME=mi_NZ" "XDG_RUNTIME_DIR=/run/user/1"
                                      "GIT_DIR=/x" "GIT_INDEX_FILE=/x/index" "PWD=/tmp" "TERM=xterm"
                                      "GPG_TTY=/dev/pts/1" "TMUX=/tmp/t" "LD_LIBRARY_PATH=/x" "APPDIR=/x"
                                      "TUATARA_APPIMAGE=1" "TUATARA_DAEMON=other"))))
    (is equal '("TUATARA_DAEMON=kaka" "HOME=/home/k" "PATH=/bin" "LC_TIME=mi_NZ" "XDG_RUNTIME_DIR=/run/user/1")
        (tuatara.io:restricted-environment tuatara.program::*daemon-variables* "TUATARA_DAEMON=kaka"))))

(define-test (daemon terminal-checked)
  ;; a terminal a client names is lent only when it is a terminal device of the user's, by a plain path
  (false (tuatara.defaults::checked-terminal nil))
  (false (tuatara.defaults::checked-terminal "/tmp/pts"))
  (false (tuatara.defaults::checked-terminal "/dev/null") "not a terminal of the user's")
  (false (tuatara.defaults::checked-terminal "/dev/pts/../null"))
  (false (tuatara.defaults::checked-terminal "/dev/pts/ptmx") "the user's it is not")
  (false (tuatara.defaults::checked-terminal "/dev/tty" :uid (1+ (sb-posix:geteuid)))))

(define-test (daemon old-kernel-said-plainly)
  ;; a kernel that cannot give the peer's pidfd: refused, saying so in plain words
  (multiple-value-bind (namespace why) (tuatara.defaults::peer-namespace -1)
    (false namespace)
    (false (eq why :unsupported) "a bad descriptor is not an old kernel")))

(define-test (daemon kills-from-decrypted-text-go-with-it)
  ;; text killed in an encrypted file's buffer leaves the kill ring as the client that had it closes
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "secret.txt" dir) "the secret line"))))
      (with-test-daemon (name)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "the secret line"))
          (in-daemon (lambda ()
                       (let ((buffer (tuatara.defaults::buffer-visiting file)))
                         (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t)
                               (tuatara.io:buffer-plaintext-p buffer) t)
                         (let ((tuatara.command:*current-buffer* buffer))
                           (tuatara.defaults::kill-text "the secret line" :append nil)
                           (tuatara.defaults::kill-text " and more" :append t)))))
          (true (in-daemon (lambda () (find "the secret line and more"
                                            (tuatara.command:editor-kill-ring (daemon-editor)) :test #'equal))))
          (multiple-value-bind (other other-runner) (attach-test-client name :directory dir)
            (true (shows other "scratch"))
            (type-keys local "C-x C-c")
            (is eql 0 (first (client-ends runner)))
            (false (in-daemon (lambda () (find-if (lambda (kill) (and (stringp kill) (search "secret" kill)))
                                                  (tuatara.command:editor-kill-ring (daemon-editor)))))
                   "the kill stayed on the ring")
            (type-keys other "C-x C-c")
            (client-ends other-runner)))))))

(define-test (daemon registers-from-decrypted-text-go-with-it)
  ;; text kept in a register from an encrypted file's buffer goes as the client that had it closes
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "secret.txt" dir) "the secret line"))))
      (with-test-daemon (name)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "the secret line"))
          (in-daemon (lambda ()
                       (let* ((editor (daemon-editor))
                              (buffer (tuatara.defaults::buffer-visiting file))
                              (frame (find buffer (tuatara.command:editor-frames editor)
                                           :key (lambda (f)
                                                  (tuatara.display:window-buffer (tuatara.command:frame-window f))))))
                         (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t)
                               (tuatara.io:buffer-plaintext-p buffer) t
                               (tuatara.buffer:buffer-mark buffer) 0
                               (tuatara.buffer:buffer-point buffer) 10
                               (tuatara.display:window-point (tuatara.command:frame-window frame)) 10))))
          (type-keys local "C-x r s a")
          (true (wait-until (lambda () (in-daemon (lambda () (gethash #\a tuatara.defaults::*registers*)))) 10))
          (multiple-value-bind (other other-runner) (attach-test-client name :directory dir)
            (true (shows other "scratch"))
            (type-keys local "C-x C-c")
            (is eql 0 (first (client-ends runner)))
            (false (in-daemon (lambda () (gethash #\a tuatara.defaults::*registers*))) "the register stayed")
            (type-keys other "C-x r i a")
            (true (shows other "Register a is empty"))
            (type-keys other "C-x r l")
            (true (shows other "Register"))
            (false (showing-now other "the secret"))
            (type-keys other "C-x C-c")
            (client-ends other-runner)))))))

(define-test (daemon refusal-names-no-encrypted-file)
  ;; a stop refused for changes that would be lost counts them, and names none of an encrypted file
  (let ((plain (tuatara.buffer:make-buffer "notes.txt"))
        (secret (tuatara.buffer:make-buffer "diary.gpg")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local secret :encrypted) (list :symmetric t))
           (let ((words (tuatara.defaults::lost-changes-words (list plain secret))))
             (true (search "2 buffers have changes" words) "~a" words)
             (true (search "1 of them encrypted: notes.txt;" words) "~a" words)
             (false (search "diary" words)))
           (let ((words (tuatara.defaults::lost-changes-words (list secret))))
             (true (search "1 buffer has changes no auto-saved copy would keep, 1 of them encrypted;" words) "~a" words)))
      (tuatara.buffer:kill-buffer plain)
      (tuatara.buffer:kill-buffer secret))))

;;; Clients in windows of their own

(define-test (daemon window-client-opens-another-window)
  ;; C-x 5 2 in a client in a window: another window of that client, a connection of its own, showing the
  ;; same buffer; its close button closes it alone, and C-x C-c closes the client, every window with it
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "kaka.txt" dir) "kaka text"))))
      (with-test-daemon (name)
        (multiple-value-bind (open opened) (window-opener name)
          (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file) :window t
                                                                       :another open)
            (true (shows local "kaka text"))
            (type-keys local "C-x 5 2")
            (true (wait-until (lambda () (car opened)) 10) "no other window was opened")
            (destructuring-bind (&optional second second-runner &rest window) (first (car opened))
              (declare (ignore window))
              (when second
                (true (shows second "kaka text"))
                (is = 2 (live-client-frames))
                ;; one buffer, typed into in the second window, shown in the first
                (type-keys second "i w e k a <escape>")
                (true (shows local "wekakaka text"))
                ;; the second window's close button: its frame alone
                (type-at second (tuatara.frontend:make-event :close))
                (is equal '(0 nil) (client-ends second-runner))
                (is = 1 (live-client-frames))
                (true (shows local "wekakaka text"))))
            (type-keys local "C-x C-c")
            (is equal '(0 nil) (client-ends runner))
            (is = 0 (live-client-frames))))))))

(define-test (daemon first-window-closed-client-goes-on)
  ;; the window a client in windows opened first may close first: the client goes on in the other, which
  ;; then gives the exit code; every window of a client ending is given its code
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "COMMIT_EDITMSG" dir))))
      (alexandria:write-string-into-file (format nil "~%# Please enter the commit message.~%") file)
      (with-test-daemon (name)
        (multiple-value-bind (open opened) (window-opener name)
          (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file) :window t
                                                                       :another open)
            (true (shows local "Please enter"))
            (type-keys local "C-x 5 2")
            (true (wait-until (lambda () (car opened)) 10) "no other window was opened")
            (destructuring-bind (&optional second second-runner &rest window) (first (car opened))
              (declare (ignore window))
              (when second
                (true (shows second "Please enter"))
                (type-at local (tuatara.frontend:make-event :close))
                (is equal '(0 nil) (client-ends runner))
                (is = 1 (live-client-frames) "the client goes on in its other window")
                ;; given up there: the client ends with 1, as git's editor
                (type-keys second "N o p e C-c C-k")
                (is eql 1 (first (client-ends second-runner)))))
            (is = 0 (live-client-frames))))))))

(define-test (daemon window-asked-for-by-no-one)
  ;; a connection saying it is a window the daemon asked for, by a word it never gave, is let go with 1
  (with-test-daemon (name)
    (multiple-value-bind (local runner client) (attach-test-client name :window t :joins "NOSUCHWORD")
      (declare (ignore local))
      (is equal '(1 "The daemon asked for no such window") (client-ends runner))
      ;; never painted: a client in windows takes no exit code from it
      (false (tuatara.frontend:remote-client-painted client))
      (is = 0 (live-client-frames)))))

(define-test (daemon terminal-client-asked-for-no-window)
  ;; C-x 5 2 in a client in a terminal: a frame taking turns there, no connection asked for
  (with-test-daemon (name)
    (multiple-value-bind (open opened) (window-opener name)
      (multiple-value-bind (local runner) (attach-test-client name :another open)
        (true (shows local "scratch"))
        (type-keys local "C-x 5 2")
        (true (wait-until (lambda () (= 2 (live-client-frames))) 10))
        (false (car opened))
        (type-keys local "C-x C-c")
        (is equal '(0 nil) (client-ends runner))))))

(define-modal-test (daemon rows-drawn-large-in-a-window-client)
  ;; a headline whose face is drawn two rows tall: laid out so for a client in a window, as one row in a terminal
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "tall.org" dir) (format nil "* Tall~%Under it.~%"))))
          (face (tuatara.display:find-face :org-level-1)))
      (with-test-daemon (name)
        (let ((old (in-daemon (lambda ()
                                (prog1 (tuatara.display::face-height face)
                                  (tuatara.display:set-face-attributes :org-level-1 :height 2))))))
          (unwind-protect
               (multiple-value-bind (window window-runner) (attach-test-client name :directory dir :files (list file)
                                                                                  :window t)
                 (true (shows window "Tall"))
                 (multiple-value-bind (terminal terminal-runner) (attach-test-client name :directory dir
                                                                                         :files (list file))
                   (true (shows terminal "Tall"))
                   (type-keys window "j")
                   (true (wait-until (lambda () (aref (tuatara.frontend.fake:fake-row-scales window) 0)) 10)
                         "the window's headline drawn as one row")
                   (false (aref (tuatara.frontend.fake:fake-row-scales terminal) 0))
                   (type-keys terminal "C-x C-c")
                   (client-ends terminal-runner))
                 (type-keys window "C-x C-c")
                 (client-ends window-runner))
            (in-daemon (lambda () (setf (tuatara.display::face-height face) old)))))))))

(define-test (daemon window-client-in-windows)
  ;; tuatara --client --gui in real windows on a display of their own, the daemon in this process: typing,
  ;; a paste from the desktop's clipboard, the font a step larger in one window alone, C-x 5 2 (both
  ;; windows drawn by the renderer the daemon's settings choose) and a close
  ;; button, a file and a picture dropped, and C-x C-c ending the client with 0, its buffers left in the daemon
  (if (null (tuatara.io:find-program "gtk4-broadwayd"))
      (skip "gtk4-broadwayd is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((file (namestring (put-file (merge-pathnames "kiwi.txt" dir) (format nil "kiwi window~%"))))
              (dropped (namestring (put-file (merge-pathnames "kea.txt" dir) (format nil "dropped kea~%"))))
              (picture (namestring (merge-pathnames "dot.png" dir))))
          (tuatara.frontend.gtk::load-gtk-libraries)
          (let* ((surface (tuatara.frontend.gtk::cairo-image-surface-create 0 64 48))
                 (cr (tuatara.frontend.gtk::cairo-create surface)))
            (tuatara.frontend.gtk::cairo-set-source-rgb cr 0.2d0 0.6d0 0.3d0)
            (tuatara.frontend.gtk::cairo-paint cr)
            (tuatara.frontend.gtk::cairo-surface-write-to-png surface picture)
            (tuatara.frontend.gtk::cairo-destroy cr)
            (tuatara.frontend.gtk::cairo-surface-destroy surface))
          (with-test-daemon (name)
            (let ((seen (let ((renderer tuatara-user:*gui-renderer*))
                          ;; the window client's renderer as the daemon's init file chose it
                          (setf tuatara-user:*gui-renderer* :cairo)
                          (unwind-protect (run-on-broadway dir "window-client.lisp" name
                                                           tuatara.defaults::*runtime-directory* file dropped picture
                                                           :out)
                            (setf tuatara-user:*gui-renderer* renderer)))))
              (true seen "the client wrote nothing")
              (false (getf seen :error) "~a" (getf seen :error))
              (false (getf seen :timed-out))
              (dolist (step '(:window :shows-file :typed :pasted :font-larger :another-window :another-shows
                              :typed-in-another :closed-another :dropped :picture))
                (true (getf seen step) "~(~a~) in ~s" step seen))
              (is eql 0 (getf seen :another-font-steps) "the other window's font as it started")
              (is equal '("GskCairoRenderer" "GskCairoRenderer") (getf seen :renderers))
              (is equal "cairo" (getf seen :renderer-kept))
              (false (getf seen :renderer-given) "GSK_RENDERER given to a program started")
              (is eql 0 (getf seen :exit-code))
              (is eql 0 (getf seen :windows-left))
              (is = 0 (live-client-frames))
              (in-daemon (lambda ()
                           (let ((buffer (tuatara.defaults::buffer-visiting file)))
                             (true buffer "its buffer stays in the daemon")
                             (when buffer
                               (true (search "from the desktop" (tuatara.buffer:buffer-string buffer)))
                               (true (search "zz" (tuatara.buffer:buffer-string buffer)))))
                           (true (tuatara.defaults::buffer-visiting dropped) "the file dropped opened")))))))))

(defmacro with-window-seconds ((seconds) &body body)
  "Run BODY with a window asked of a client waited for SECONDS at most."
  (let ((was (gensym "WAS")))
    `(let ((,was tuatara.frontend:*window-seconds*))
       (setf tuatara.frontend:*window-seconds* ,seconds)
       (unwind-protect (progn ,@body)
         (setf tuatara.frontend:*window-seconds* ,was)))))

(defun seconds-until (test &optional (seconds 20))
  "The seconds until TEST, a function of none, is true, waiting SECONDS at most; NIL when it never was."
  (let ((began (monotonic-seconds)))
    (and (wait-until test seconds) (- (monotonic-seconds) began))))

(define-test (daemon window-declined-at-once)
  ;; a client in a window that opens no other window (as many open as it opens) says so at once: C-x 5 2
  ;; returns at once, the frame is not made, and the reason is said
  (with-test-daemon (name)
    (multiple-value-bind (local runner)
        (attach-test-client name :window t
                                 :another (lambda (client word)
                                            (tuatara.frontend:decline-window
                                             client word "the client shows 32 windows, the most it opens")))
      (true (shows local "scratch"))
      (type-keys local "C-x 5 2")
      (let ((said (seconds-until (lambda () (showing-now local "No other window was opened")) 10)))
        (true said "the refusal was not said")
        (true (and said (< said 2)) "said after ~a seconds" said))
      (true (showing-now local "32 windows"))
      (is = 1 (live-client-frames))
      (type-keys local "C-x C-c")
      (is equal '(0 nil) (client-ends runner)))))

(define-test (daemon window-never-coming-holds-no-one)
  ;; a client asked for a window that never comes holds up neither itself nor another client: each types on
  ;; at once; past the wait it is said, and the window coming later still is let go, never painted
  (with-window-seconds (2)
    (with-test-daemon (name)
      (multiple-value-bind (open opened) (window-opener name :after 4)
        (multiple-value-bind (asking asking-runner) (attach-test-client name :window t :another open)
          (multiple-value-bind (other other-runner) (attach-test-client name)
            (true (shows asking "scratch"))
            (true (shows other "scratch"))
            (type-keys asking "C-x 5 2")
            (type-keys other "i k i w i <escape>")
            (let ((typed (seconds-until (lambda () (showing-now other "kiwi")) 10)))
              (true (and typed (< typed 1)) "typed in another client after ~a seconds" typed))
            (type-keys asking "i r u r u <escape>")
            (let ((typed (seconds-until (lambda () (showing-now asking "ruru")) 10)))
              (true (and typed (< typed 1)) "typed in the asking client after ~a seconds" typed))
            (true (shows asking "did not open within 2 seconds" 10))
            ;; the window coming late: let go, its client never painted
            (true (wait-until (lambda () (car opened)) 10))
            (destructuring-bind (&optional late late-runner late-client) (first (car opened))
              (declare (ignore late))
              (when late-runner
                (is equal '(1 "The daemon asked for no such window") (client-ends late-runner))
                (false (tuatara.frontend:remote-client-painted late-client))))
            (is = 2 (live-client-frames))
            (type-keys other "C-x C-c")
            (client-ends other-runner)
            (type-keys asking "C-x C-c")
            (is equal '(0 nil) (client-ends asking-runner))))))))

(define-test (daemon frames-from-a-window-client-at-once)
  ;; --frames 3 from a client in a window: the windows asked for, and what is typed taken at once, not
  ;; after waiting for each window
  (with-window-seconds (2)
    (with-test-daemon (name)
      (multiple-value-bind (local runner)
          (attach-test-client name :window t :frames 3 :another (lambda (client word) (declare (ignore client word))))
        (true (shows local "scratch"))
        (type-keys local "i k i w i <escape>")
        (let ((typed (seconds-until (lambda () (showing-now local "kiwi")) 20)))
          (true (and typed (< typed 1)) "typed after ~a seconds" typed))
        (is = 1 (live-client-frames))
        (type-keys local "C-x C-c")
        (is equal '(0 nil) (client-ends runner))))))

(define-test (daemon window-requests-held-to-their-most)
  ;; a client asking for window after window: at most four asked for at once, and its windows held to 32
  (with-test-daemon (name)
    (let ((asked 0))
      (multiple-value-bind (local runner)
          (attach-test-client name :window t :another (lambda (client word)
                                                        (declare (ignore client word))
                                                        (incf asked)))
        (true (shows local "scratch"))
        (type-keys local "C-x 5 2 C-x 5 2 C-x 5 2 C-x 5 2 C-x 5 2 C-x 5 2")
        (true (shows local "4 windows asked for are still to come" 10))
        (is = 4 asked "asked of the client")
        (type-keys local "C-x C-c")
        (is equal '(0 nil) (client-ends runner)))))
  (with-test-daemon (name)
    (multiple-value-bind (open opened) (window-opener name)
      (multiple-value-bind (local runner) (attach-test-client name :window t :another open)
        (true (shows local "scratch"))
        (loop repeat 40
              for before = (live-client-frames)
              do (type-keys local "C-x 5 2")
                 (wait-until (lambda () (or (> (live-client-frames) before) (showing-now local "No other window"))) 10)
              until (showing-now local "No other window"))
        (is = tuatara.frontend:+most-client-windows+ (live-client-frames))
        (true (showing-now local "the client shows 32 windows"))
        (type-keys local "C-x C-c")
        (is equal '(0 nil) (client-ends runner))
        (dolist (window (car opened))
          (client-ends (second window)))))))

(define-test (daemon window-for-a-killed-buffer-shows-another)
  ;; the buffer a window was asked to show is killed before the window comes: it shows another of the
  ;; client's buffers, never closed unasked
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "moa.txt" dir) "moa text")))
          (other (namestring (put-file (merge-pathnames "kea.txt" dir) "kea text"))))
      (with-test-daemon (name)
        (multiple-value-bind (open opened) (window-opener name :after 1)
          (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file other) :window t
                                                                       :another open)
            (true (shows local "moa text"))
            (type-keys local "C-x 5 2")
            (true (shows local "Opening a window") "the window was not asked for")
            (in-daemon (lambda () (tuatara.buffer:kill-buffer (tuatara.defaults::buffer-visiting file))))
            (false (in-daemon (lambda () (tuatara.defaults::buffer-visiting file))) "the buffer stays")
            (true (wait-until (lambda () (car opened)) 10))
            (destructuring-bind (&optional second second-runner &rest client) (first (car opened))
              (declare (ignore client))
              (when second
                (true (wait-until (lambda () (= 2 (live-client-frames))) 10) "the window was closed")
                (true (or (shows second "kea text" 5) (shows second "scratch" 1)))
                (type-keys local "C-x C-c")
                (is equal '(0 nil) (client-ends runner))
                (client-ends second-runner)))))))))

;;; Its lifetime

(define-test (daemon second-client-while-one-asks)
  ;; a client left at a question holds no other back: the next is given its frame meanwhile, the question
  ;; still open
  (with-test-daemon (name)
    (multiple-value-bind (a a-runner) (attach-test-client name)
      (true (shows a "scratch"))
      (type-keys a "C-x b")
      (true (shows a "Switch to buffer"))
      (multiple-value-bind (b b-runner) (attach-test-client name)
        (true (shows b "scratch" 10) "shown while the first client asks")
        (true (showing-now a "Switch to buffer") "the question goes on")
        (type-keys b "C-x C-c")
        (is equal '(0 nil) (client-ends b-runner))
        (type-keys a "C-g C-x C-c")
        (is equal '(0 nil) (client-ends a-runner))))))

(define-modal-test (daemon leader-on-c-x-spc-in-a-client)
  ;; in a client's frame C-x SPC opens the leader's keys in INSERT state, their key hints shown there
  (unwind-protect
       (progn
         (tuatara-user:bind-key "o y" 'beginning-of-line :map :leader)
         (tuatara-user:bind-key "o" nil :map :leader :label "own")
         (with-test-daemon (name)
           (multiple-value-bind (local runner) (attach-test-client name)
             (true (shows local "scratch"))
             (type-keys local "i k e a C-x SPC")
             (true (shows local "o +own"))
             (type-keys local "o y t u i")
             (true (shows local "tuikea") "the screen: ~s" (tuatara.frontend.fake:fake-screen local))
             (type-keys local "C-g C-x C-c")
             (is equal '(0 nil) (client-ends runner)))))
    (tuatara-user:unbind-key "o y" :map :leader)
    (tuatara-user:unbind-key "o" :map :leader)))

(defun daemon-terminated (daemon thread)
  "Send this process SIGTERM, as the desktop does at logout, with it ending
DAEMON (TUATARA.DEFAULTS::END-DAEMON-ON-TERMINATE), its editor running on
THREAD, and wait for that to end; true when it did. SIGTERM ends Lisp again
after, as it does by itself."
  (tuatara.defaults::end-daemon-on-terminate daemon)
  (unwind-protect
       (progn (sb-posix:kill (sb-posix:getpid) sb-unix:sigterm)
              (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))
    (sb-sys:enable-interrupt sb-unix:sigterm #'sb-unix::sigterm-handler)))

(define-modal-test (daemon terminated-keeps-auto-saved-copies)
  ;; SIGTERM, as at logout: nothing asked, a question open given up, every client told and exiting 1, the
  ;; changes kept as auto-saved copies, never an encrypted file's text
  (with-test-directory (dir)
    (let ((plain (namestring (put-file (merge-pathnames "plain.txt" dir) "plain")))
          (secret (namestring (put-file (merge-pathnames "secret.txt" dir) "secret")))
          (was tuatara-user:*auto-save*))
      (setf tuatara-user:*auto-save* t)
      (unwind-protect
           (with-test-daemon (name thread daemon)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list plain secret))
               (true (shows local "plain"))
               (in-daemon (lambda ()
                            (let ((buffer (tuatara.defaults::buffer-visiting secret)))
                              (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t)
                                    (tuatara.io:buffer-plaintext-p buffer) t)
                              (tuatara.buffer:buffer-insert buffer 0 "very "))))
               (type-keys local "i y")
               (true (shows local "yplain"))
               (type-keys local "ESC C-x b")
               (true (shows local "Switch to buffer"))
               (true (daemon-terminated daemon thread) "the daemon ended")
               (let ((ended (client-ends runner)))
                 (is eql 1 (first ended))
                 (true (search "SIGTERM" (second ended)) "~a" (second ended)))
               (let ((copy (tuatara.defaults::auto-save-path plain)))
                 (unwind-protect (is string= "yplain" (file-text copy))
                   (ignore-errors (delete-file copy))))
               (false (probe-file (tuatara.defaults::auto-save-path secret))
                      "an encrypted file's text is written nowhere")
               (is string= "plain" (file-text plain) "nothing saved")
               (is string= "secret" (file-text secret))))
        (setf tuatara-user:*auto-save* was)))))

(defun ended-while-a-write-waits (seconds end)
  "Have a test daemon make a directory once a tree was looked through for evidence,
which goes on for SECONDS (NIL: without end), a file changed in it, and call END with its name,
the daemon, its thread, the client's fake screen and the thread running the
client once that is waited for. Four values: how many seconds END took, what it
returned, what became of the write (:MADE, or why it was given up), and the text
of the file's auto-saved copy, or NIL."
  (with-test-directory (dir)
    (let* ((root (namestring dir)) (file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept")))
           (made (concatenate 'string root "made")) (go-on (sb-thread:make-semaphore)) (held nil)
           (outcome nil) (took nil) (value nil) (copy nil) (was tuatara-user:*auto-save*))
      (ensure-directories-exist (concatenate 'string root "cases/a/"))
      (setf tuatara-user:*auto-save* t)
      (sb-int:encapsulate 'tuatara.defaults::tree-refusal 'held
                          (lambda (function &rest arguments)
                            (when held (sb-thread:wait-on-semaphore go-on :timeout seconds))
                            (apply function arguments)))
      (unwind-protect
           (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
             (with-test-daemon (name thread daemon)
               (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
                 (true (shows local "kept"))
                 (type-keys local "i y")
                 (true (shows local "ykept"))
                 (type-keys local "ESC")
                 (setf held t copy (tuatara.defaults::auto-save-path file))
                 (ensure-directories-exist (concatenate 'string root "cases/b/"))
                 (tuatara.command:defer-action
                  (lambda ()
                    (setf outcome (handler-case (let ((why (tuatara.io:host-tree-writing-refusal tuatara.runtime:*host*
                                                                                                   root)))
                                                  (or why (progn (tuatara.io:make-directory made) :made)))
                                    (tuatara.command:quit (condition)
                                      (or (tuatara.command::quit-words condition) :quit))
                                    (error (condition) (princ-to-string condition)))))
                  :without-screen t)
                 (true (shows local "Looking through"))
                 (let ((start (get-internal-real-time)))
                   (setf value (funcall end name daemon thread local runner)
                         took (tuatara.runtime:seconds-since start)))
                 (setf held nil)
                 (sb-thread:signal-semaphore go-on 1000)))
             (false (probe-file (concatenate 'string made "/")))
             (values took value outcome (and (probe-file copy) (file-text copy))))
        (setf tuatara-user:*auto-save* was)
        (sb-int:unencapsulate 'tuatara.defaults::tree-refusal 'held)
        (sb-thread:signal-semaphore go-on 1000)
        (when copy (ignore-errors (delete-file copy)))))))

(define-modal-test (daemon told-to-end-while-a-write-waits)
  ;; SIGTERM, or tuatara --stop, while a write waits for a look that takes 20 s or never ends: the write is given
  ;; up, saying so, the changes are copied and the daemon ends as when nothing waits
  (dolist (seconds '(20 nil))
    (dolist (end (list (lambda (name daemon thread local runner)
                         (declare (ignore name local runner))
                         (daemon-terminated daemon thread))
                       (lambda (name daemon thread local runner)
                         (declare (ignore daemon local runner))
                         (multiple-value-bind (stopper stopping) (attach-test-client name :stop t)
                           (declare (ignore stopper))
                           (and (eql 0 (first (client-ends stopping)))
                                (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))))))
      (multiple-value-bind (took ended outcome copied) (ended-while-a-write-waits seconds end)
        (true ended)
        (true (< took 10) "~,1f s" took)
        (true (and (stringp outcome) (search "asked to end" outcome)) "~s" outcome)
        (is equal "ykept" copied)))))

(define-modal-test (daemon only-window-closed)
  ;; the window of the only client closed: the client ends and the daemon goes on, its buffers there
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept"))))
      (with-test-daemon (name)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "kept"))
          (type-at local (tuatara.frontend:make-event :close))
          (is eql 0 (let ((ended (client-ends runner))) (and (listp ended) (first ended)))))
        (true (shows (attach-test-client name :directory dir :files (list file)) "kept"))))))

(define-modal-test (daemon exit-typed-while-a-write-waits)
  ;; C-x C-c typed, or the window closed, while a write waits for a look that never ends: the write is given up
  ;; and what was asked is done
  (dolist (ask (list (lambda (local) (type-keys local "C-x C-c"))
                     (lambda (local) (type-at local (tuatara.frontend:make-event :close)))))
    (multiple-value-bind (took ended outcome)
        (ended-while-a-write-waits nil (lambda (name daemon thread local runner)
                                         (declare (ignore name daemon thread))
                                         (funcall ask local)
                                         (client-ends runner)))
      (is eql 0 (and (listp ended) (first ended)))
      (true (< took 10) "~,1f s" took)
      (true (and (stringp outcome) (search "asked to end" outcome)) "~s" outcome))))

(define-test (daemon told-to-end-with-its-editor-stuck)
  ;; SIGTERM while the editor's thread waits where nothing is heard: the text typed is in its auto-saved copy, the log
  ;; says so, and the process ends all the same, in the time it is given
  (with-test-directory (dir)
    (let ((stuck (sb-thread:make-semaphore)) (ended (sb-thread:make-semaphore))
          (file (namestring (put-file (merge-pathnames "stuck.txt" dir) "text"))) (was tuatara-user:*auto-save*)
          (given-unheard tuatara.defaults::*unheard-seconds*) (given-leaving tuatara.defaults::*leaving-seconds*)
          (given-end tuatara.defaults::*end-stuck-editor*))
      (unwind-protect
           (with-test-daemon (name thread daemon)
             (setf tuatara.defaults::*unheard-seconds* 1/5
                   tuatara.defaults::*leaving-seconds* 3
                   tuatara.defaults::*end-stuck-editor* (lambda () (sb-thread:signal-semaphore ended))
                   tuatara-user:*auto-save* t)
             (with-visited (b file)
               (tuatara.buffer:buffer-insert b 0 "typed ")
               (tuatara.command:defer-action (lambda () (sb-thread:wait-on-semaphore stuck :timeout 30))
                                             :without-screen t)
               (sleep 1/5)
               (tuatara.defaults::ask-editor-to-end (tuatara.defaults::daemon-end daemon))
               (true (sb-thread:wait-on-semaphore ended :timeout 20) "ended by force")
               (true (search "ran out of time and is ended"
                             (first (tuatara.defaults::editor-end-words (tuatara.defaults::daemon-end daemon)))))
               (is equal "typed text" (auto-saved-text b))
               (true (search "could not be heard: 1 buffer with changes auto-saved"
                             (second (tuatara.defaults::editor-end-words (tuatara.defaults::daemon-end daemon)))))
               (tuatara.buffer:buffer-mark-saved b)
               (delete-copy-of file))
             (sb-thread:signal-semaphore stuck))
        (setf tuatara.defaults::*unheard-seconds* given-unheard
              tuatara.defaults::*leaving-seconds* given-leaving
              tuatara.defaults::*end-stuck-editor* given-end
              tuatara-user:*auto-save* was)))))

(define-test (daemon stopping-wakes-its-loop)
  ;; a daemon stopped by work taken in on a wake, as SIGTERM's is, is woken to end at once, never left
  ;; waiting for an event that may not come
  (with-test-daemon (name thread daemon)
    (true (in-daemon (lambda ()
                       (let ((queue (tuatara.defaults::daemon-queue daemon)))
                         (loop while (tuatara.frontend:queue-pop queue 0))
                         (tuatara.defaults::stop-daemon (daemon-editor) :here nil)
                         (not (tuatara.frontend:queue-empty-p queue)))))
          "woken")
    (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))))

(defun hold-with-words (words semaphore)
  "Wait for SEMAPHORE on this thread, WORDS among what the call was given;
return WORDS."
  (sb-thread:wait-on-semaphore semaphore)
  words)

(define-test (daemon stuck-words-name-calls-only)
  ;; the log says where the editor's thread waits, and nothing of what the calls were given
  (let* ((release (sb-thread:make-semaphore))
         (thread (sb-thread:make-thread #'hold-with-words :arguments (list "Kākāpō" release) :name "held")))
    (unwind-protect
         (progn
           (sleep 0.3)
           (let ((words (tuatara.defaults::stuck-editor-words thread)))
             (true (search "HOLD-WITH-WORDS" words) "the call")
             (true (search "held" words) "the thread's name")
             (false (search "Kākāpō" words) "nothing it was given")))
      (sb-thread:signal-semaphore release)
      (sb-thread:join-thread thread))))

(defun stop-test-daemon-guarded (seconds exit-function)
  "Stop a test daemon, its process given SECONDS to end and EXIT-FUNCTION among
the work of its stopping when not NIL, while the process is not really ended:
returns true when it would have been. The function is left out again after."
  (let ((ended (sb-thread:make-semaphore))
        (given-seconds tuatara.defaults::*leaving-seconds*)
        (given-end tuatara.defaults::*end-stuck-editor*))
    (unwind-protect
         (with-test-daemon (name thread)
           (setf tuatara.defaults::*leaving-seconds* seconds
                 tuatara.defaults::*end-stuck-editor* (lambda () (sb-thread:signal-semaphore ended)))
           (when exit-function (push exit-function tuatara.command:*exit-functions*))
           ;; the editor, stopped, may end before the call that held it is told it is done
           (handler-case (in-daemon (lambda () (tuatara.defaults::stop-daemon (daemon-editor) :here nil)))
             (tuatara.runtime:refusal () nil))
           ;; polled: the end stopped by force interrupts this thread, which stopped it, and that ends a wait
           (prog1 (loop repeat 100
                        thereis (sb-thread:try-semaphore ended)
                        do (sleep 1/20))
             (sb-thread:join-thread thread :timeout 30 :default nil)))
      (setf tuatara.defaults::*leaving-seconds* given-seconds
            tuatara.defaults::*end-stuck-editor* given-end
            tuatara.command:*exit-functions* (remove exit-function tuatara.command:*exit-functions*)))))

(define-test (daemon stopping-cannot-stay)
  ;; work that never ends as the daemon stops: its process is ended all the same, in the time given
  (let* ((release (sb-thread:make-semaphore))
         (ended nil)
         (never (lambda (editor)
                  (declare (ignore editor))
                  (setf ended t)
                  (sb-thread:wait-on-semaphore release :timeout 3))))
    (true (stop-test-daemon-guarded 1/2 never) "ended by force")
    (true ended "the work was reached")))

(define-test (daemon stopping-in-time-is-left-alone)
  ;; a daemon that ends in its time is not ended by force after
  (false (stop-test-daemon-guarded 1 nil)))

(define-test (daemon terminated-with-auto-saving-off)
  ;; SIGTERM cannot be refused as tuatara --stop is: with auto-saving off, nothing is written and the daemon
  ;; ends, every client exiting 1
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "off.txt" dir) "off"))))
      (with-test-daemon (name thread daemon)
        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
          (true (shows local "off"))
          (type-keys local "i z")
          (true (shows local "zoff"))
          (true (daemon-terminated daemon thread))
          (is eql 1 (first (client-ends runner)))
          (false (probe-file (tuatara.defaults::auto-save-path file)))
          (is string= "off" (file-text file)))))))

(defun daemon-session-path (name)
  "The file the daemon NAME keeps its session in."
  (tuatara.io:path-join (tuatara.io:native (tuatara.io:state-directory)) (format nil "session-daemon-~a" name)))

(defun client-frame-windows (editor)
  "How many windows the frame of EDITOR's one client attached now shows."
  (let ((client (find-if (lambda (client) (and (tuatara.command:client-remote client)
                                               (not (tuatara.command:client-ended client))))
                         (tuatara.command:editor-clients (daemon-editor)))))
    (length (tuatara.display:area-windows
             (tuatara.display:area-root
              (tuatara.command:frame-window (first (tuatara.command:client-frames editor client))))))))

(define-test (daemon session-kept-by-name)
  ;; with the session kept, a daemon keeps it in a file of its name, the editor's own left alone; started
  ;; again it has its clients' groups, as ended, and a client asking for no files takes up the last, its
  ;; windows as they were
  (with-test-directory (dir)
    (let* ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept text")))
           (name (format nil "kept~d" (incf *test-daemons*)))
           (own (tuatara.defaults::session-path))
           (own-before (and (probe-file own) (file-text own)))
           (was tuatara.defaults::*keep-session*))
      (setf tuatara.defaults::*keep-session* t)
      (unwind-protect
           (progn
             (with-test-daemon (daemon-name thread daemon name)
               (multiple-value-bind (local runner) (attach-test-client daemon-name :directory dir :files (list file))
                 (true (shows local "kept text"))
                 (type-keys local "C-x 2")
                 (true (wait-until (lambda () (in-daemon (lambda () (= 2 (client-frame-windows (daemon-editor)))))) 10))
                 (type-keys local "C-x C-c")
                 (is equal '(0 nil) (client-ends runner))))
             (let ((text (file-text (daemon-session-path name))))
               (true (search (format nil "~%client 1 ") text) "~a" text)
               (true (search "kept.txt" text)))
             (is equal own-before (and (probe-file own) (file-text own)) "the editor's own session is left alone")
             ;; a daemon started again is a process of its own: none of the buffers of the one before
             (let ((buffer (tuatara.defaults::buffer-visiting file)))
               (when buffer (tuatara.buffer:kill-buffer buffer)))
             (with-test-daemon (daemon-name thread daemon name)
               (true (in-daemon (lambda ()
                                  (let ((buffer (tuatara.defaults::buffer-visiting file)))
                                    (and buffer (some #'tuatara.command:client-ended
                                                      (tuatara.command:buffer-clients buffer))))))
                     "its group is there, as ended")
               (multiple-value-bind (local runner) (attach-test-client daemon-name :directory dir)
                 (true (shows local "kept text"))
                 (true (wait-until (lambda () (in-daemon (lambda () (= 2 (client-frame-windows (daemon-editor)))))) 10)
                       "its windows as they were")
                 (in-daemon (lambda ()
                              (let ((clients (tuatara.command:buffer-clients (tuatara.defaults::buffer-visiting file))))
                                (is = 1 (length clients))
                                (false (tuatara.command:client-ended (first clients)) "the group taken up"))))
                 (type-keys local "C-x C-c")
                 (client-ends runner))))
        (setf tuatara.defaults::*keep-session* was)
        (ignore-errors (delete-file (daemon-session-path name)))))))

(define-test (daemon key-directories-kept-past-a-group-taken-up)
  ;; the client whose GNUPGHOME it was ends and another, with none, takes up its group, as it attaches or from the
  ;; buffer list: the keys are still shown to no program shut in
  (loop for way in '(:attaching :buffer-list)
        do (with-test-directory (dir)
             (let* ((file (namestring (put-file (merge-pathnames "takahe.txt" dir) "takahe text")))
                    (other (namestring (put-file (merge-pathnames "weka.txt" dir) "weka text")))
                    (project (namestring (ensure-directories-exist (merge-pathnames "project/" dir))))
                    (keys (namestring (ensure-directories-exist (merge-pathnames "project/keys/" dir))))
                    (name (format nil "keys~d" (incf *test-daemons*)))
                    (was tuatara.defaults::*keep-session*))
               (setf tuatara.defaults::*keep-session* (eq way :attaching))
               (unwind-protect
                    (with-test-daemon (daemon-name thread daemon name)
                      (multiple-value-bind (local runner)
                          (attach-test-client daemon-name :directory dir :files (list file)
                                                          :environment `(("GNUPGHOME" . ,keys)))
                        (true (shows local "takahe text"))
                        (type-keys local "C-x C-c")
                        (client-ends runner))
                      (multiple-value-bind (local runner)
                          (attach-test-client daemon-name :directory dir
                                                          :files (and (eq way :buffer-list) (list other)))
                        (true (shows local (if (eq way :attaching) "takahe text" "weka text")))
                        (when (eq way :buffer-list)
                          (do-in-client 2 (lambda ()
                                            (tuatara.defaults::take-up-ended-group
                                             (daemon-editor) (tuatara.command:current-client)
                                             (find-if #'tuatara.command:client-ended
                                                      (tuatara.command:editor-clients (daemon-editor)))))))
                        (in-daemon (lambda ()
                                     (false (find-if #'tuatara.command:client-ended
                                                     (tuatara.command:editor-clients (daemon-editor)))
                                            "~a: the group is not taken up" way)
                                     (dolist (place (list project keys))
                                       (is equal "your private keys are kept there"
                                           (tuatara.io:place-unshown-why place) "~a: ~a shown" way place))))
                        (type-keys local "C-x C-c")
                        (client-ends runner)))
                 (setf tuatara.defaults::*keep-session* was)
                 (dolist (path (list file other))
                   (let ((buffer (tuatara.defaults::buffer-visiting path)))
                     (when buffer (tuatara.buffer:kill-buffer buffer))))
                 (ignore-errors (delete-file (daemon-session-path name))))))))

(define-test (daemon key-directories-held-once-while-there)
  ;; as clients attach: a directory is held by the name given and by where it leads, each once, and one gone from a
  ;; temporary directory no longer
  (with-test-directory (dir)
    (let* ((keys (namestring (ensure-directories-exist (merge-pathnames "keys/" dir))))
           (brief (namestring (ensure-directories-exist (merge-pathnames "brief/" dir))))
           (link (concatenate 'string (tuatara.io:native dir) "link")) (away "/run/media/nobody/no-such-drive/keys"))
      (sb-posix:symlink keys link)
      (with-test-daemon (name)
        (flet ((attached-with (directory)
                 (multiple-value-bind (local runner)
                     (attach-test-client name :directory dir :environment `(("GNUPGHOME" . ,directory)))
                   (true (shows local "scratch"))
                   (type-keys local "C-x C-c")
                   (client-ends runner))
                 (in-daemon (lambda ()
                              (sort (mapcar (lambda (directory) (string-right-trim "/" directory))
                                            (tuatara.command:editor-key-directories (daemon-editor)))
                                    #'string<)))))
          (let ((kept (string-right-trim "/" keys)) (going (string-right-trim "/" brief)))
            (attached-with keys)
            (is equal (sort (list kept link) #'string<) (attached-with link))
            (sb-posix:unlink link)
            (is equal (list kept) (attached-with keys))
            (is equal (sort (list kept going) #'string<) (attached-with brief))
            (sb-posix:rmdir brief)
            (is equal (sort (list kept away) #'string<) (attached-with away))
            ;; one named before it is made is waited for, and gone once it has been there
            (is equal (sort (list kept away going) #'string<) (attached-with brief))
            (is equal (sort (list kept away going) #'string<) (attached-with keys))
            (ensure-directories-exist brief)
            (is equal (sort (list kept away going) #'string<) (attached-with keys))
            (sb-posix:rmdir brief)
            (is equal (sort (list kept away) #'string<) (attached-with keys))))))))

;; Regression: a directory of keys named again was dropped when it was gone, or known by a link that went.
(define-test (daemon key-directories-of-clients-still-there-never-dropped)
  (with-test-directory (dir)
    (let* ((keys (concatenate 'string (tuatara.io:native dir) "k"))
           (link (concatenate 'string (tuatara.io:native dir) "link"))
           (real (string-right-trim "/" (namestring (ensure-directories-exist (merge-pathnames "real/" dir))))))
      (sb-posix:symlink real link)
      (with-test-daemon (name)
        (labels ((attached (directory)
                   (multiple-value-list
                    (attach-test-client name :directory dir :environment `(("GNUPGHOME" . ,directory)))))
                 (end (client)
                   (true (shows (first client) "scratch"))
                   (type-keys (first client) "C-x C-c")
                   (client-ends (second client)))
                 (unshown-p (directory)
                   (in-daemon (lambda () (and (tuatara.io:place-unshown-why directory) t)))))
          ;; made again while its client is there, another client coming and going meanwhile
          (sb-posix:mkdir keys #o700)
          (let ((client (attached keys)))
            (true (shows (first client) "scratch"))
            (sb-posix:rmdir keys)
            (end (attached real))
            (sb-posix:mkdir keys #o700)
            (true (unshown-p keys))
            (end client))
          ;; gone, and named by a second client before it is made; made only once that has ended, and others came
          (sb-posix:rmdir keys)
          (end (attached keys))
          (end (attached real))
          (sb-posix:mkdir keys #o700)
          (true (unshown-p keys))
          ;; named by a link, then by itself; the link gone
          (end (attached link))
          (sb-posix:unlink link)
          (end (attached keys))
          (true (unshown-p real))
          ;; seen there with no client of it left: dropped once it is gone
          (sb-posix:rmdir keys)
          (end (attached real))
          (false (in-daemon (lambda ()
                              (member keys (tuatara.command:editor-key-directories (daemon-editor)) :test #'string=))))
          (is equal '() (in-daemon (lambda () (tuatara.command::editor-key-directories-held (daemon-editor))))))))))

(define-test (daemon client-fallback)
  ;; tuatara --client --fallback with no daemon running: nothing said, an editor of its own instead
  (let ((name (format nil "none~d" (incf *test-daemons*))))
    (let ((said (with-output-to-string (*error-output*)
                  (is eq :fallback (tuatara.program::run-client (list :client name :fallback t :files '())
                                                                 :terminal t)))))
      (is string= "" said))
    ;; as the desktop's Tuatara (client) starts it, in a window, with no terminal
    (is eq :fallback (tuatara.program::run-client (list :client name :fallback t :gui t :files '())
                                                   :terminal nil :desktop nil))
    (let ((said (with-output-to-string (*error-output*)
                  (is eql 1 (tuatara.program::run-client (list :client name :files '()) :terminal t)))))
      (true (search "no daemon named" said)))))

(define-test (daemon client-collects-often)
  ;; a client of a daemon keeps the heap it was saved with, of many gigabytes, but collects its
  ;; garbage after a few megabytes of it: the memory it touches painting frame after frame stays
  ;; small and in use, not hundreds of megabytes lying idle for the system to move out to swap
  (let ((was (sb-ext:bytes-consed-between-gcs)))
    (unwind-protect
         (progn
           ;; the arguments are looked for as files where the program was started: a directory of the test's own
           (with-test-directory (dir)
             (uiop:with-current-directory (dir)
               (tuatara.program::fit-heap (list "--client" "--gui"))))
           (is = tuatara.defaults::*client-nursery-octets* (sb-ext:bytes-consed-between-gcs))
           (true (<= (sb-ext:bytes-consed-between-gcs) (* 64 1024 1024))))
      (setf (sb-ext:bytes-consed-between-gcs) was))))

(define-test (daemon lifetime-options-read)
  ;; --fallback goes with --client alone; --generate-autostart with nothing but --daemon=NAME
  (flet ((options (&rest arguments) (tuatara.program::read-options arguments :directory "/nonexistent/")))
    (true (getf (options "--client" "--fallback" "a.txt") :fallback))
    (let ((read (options "--gui" "--client" "--fallback" "a.txt")))
      (false (getf read :error) "~a" (getf read :error))
      (true (getf read :fallback)))
    (true (getf (options "--generate-autostart") :generate-autostart))
    (is string= "work" (getf (options "--generate-autostart" "--daemon=work") :daemon))
    (dolist (wrong '(("--fallback") ("--client" "--start" "--fallback") ("--stop" "--fallback")
                     ("--generate-autostart" "a.txt") ("--generate-autostart" "--client")
                     ("--generate-autostart" "-c" "init.lisp") ("--generate-autostart" "--gui")))
      (true (getf (apply #'options wrong) :error) "~s taken" wrong))))

(defun call-with-slow-saves (seconds function)
  "Call FUNCTION while every save takes SECONDS longer, as on a slow drive."
  (sb-int:encapsulate 'tuatara.io::transformed-text 'slow (lambda (transformed &rest arguments)
                                                            (sleep seconds)
                                                            (apply transformed arguments)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'tuatara.io::transformed-text 'slow)))

(define-modal-test (daemon quit-waits-for-saves-begun)
  ;; M-x daemon-quit answered y: the daemon ends only once the saves it began are written, never cut short
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "slow.txt" dir) "slow"))))
      (call-with-slow-saves
       2 (lambda ()
           (with-test-daemon (name thread)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
               (true (shows local "slow"))
               (type-keys local "i x")
               (true (shows local "xslow"))
               (type-keys local "M-x d a e m o n - q u i t RET")
               (true (shows local "Save the changed buffer slow.txt?"))
               (type-keys local "y RET")
               (is eql 0 (first (client-ends runner 30)))
               (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))
               (is string= "xslow" (file-text file) "written before the daemon ended"))))))))

(define-modal-test (daemon terminated-waits-for-saves)
  ;; SIGTERM while a save runs: the save ends before the daemon does; one that takes longer than the daemon
  ;; waits is said, by its buffer's name, and the daemon ends all the same
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "saving.txt" dir) "saving"))))
      (call-with-slow-saves
       2 (lambda ()
           (with-test-daemon (name thread daemon)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
               (true (shows local "saving"))
               (type-keys local "i x C-x C-s")
               (true (wait-until (lambda () (tuatara.defaults::running-jobs)) 10) "the save runs")
               (true (daemon-terminated daemon thread))
               (is eql 1 (first (client-ends runner)))
               (is string= "xsaving" (file-text file) "written before the daemon ended")))))
      (let ((was tuatara.defaults::*no-one-to-ask-save-seconds*))
        (setf tuatara.defaults::*no-one-to-ask-save-seconds* 1)
        (unwind-protect
             (call-with-slow-saves
              6 (lambda ()
                  (with-test-daemon (name thread daemon)
                    (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
                      (true (shows local "xsaving"))
                      (type-keys local "i y C-x C-s")
                      (true (wait-until (lambda () (tuatara.defaults::running-jobs)) 10))
                      (let ((start (get-internal-real-time)))
                        (true (daemon-terminated daemon thread))
                        ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                        (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second))
                              "the daemon waits no longer than it may"))
                      (is eql 1 (first (client-ends runner)))
                      (true (search "cut short: saving.txt"
                                    (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))))
                  ;; the save cut short in a real daemon goes on here: let it end before the directory goes
                  (wait-until (lambda () (null (tuatara.defaults::running-jobs))) 10)))
          (setf tuatara.defaults::*no-one-to-ask-save-seconds* was))))))

(define-test (daemon evidence-waits-for-take-up)
  ;; a file opened safely (evidence) in the kept session is not opened as the daemon starts again: it waits
  ;; closed in its group, said by how many, and is opened safely when a client takes the group up; a plain
  ;; file opens again at once
  (with-test-directory (dir)
    (let* ((evidence (namestring (put-file (merge-pathnames "disk.img" dir) "evidence text")))
           (notes (namestring (put-file (merge-pathnames "notes.txt" dir) "notes text")))
           (name (format nil "evidence~d" (incf *test-daemons*)))
           (was tuatara.defaults::*keep-session*))
      (setf tuatara.defaults::*keep-session* t)
      (flet ((forget-buffers ()
               ;; a daemon started again is a process of its own: none of the buffers of the one before
               (dolist (file (list evidence notes))
                 (let ((buffer (tuatara.defaults::buffer-visiting file)))
                   (when buffer (tuatara.buffer:kill-buffer buffer))))))
        (unwind-protect
             (progn
               (with-test-daemon (daemon-name thread daemon name)
                 (multiple-value-bind (local runner) (attach-test-client daemon-name :directory dir :files (list notes))
                   (true (shows local "notes text"))
                   (type-keys local "C-x C-c")
                   (client-ends runner))
                 (multiple-value-bind (local runner)
                     (attach-test-client daemon-name :directory dir :files (list evidence) :safe t)
                   (true (shows local "evidence text"))
                   (type-keys local "C-x C-c")
                   (client-ends runner)))
               (true (search (format nil "buffer safe 0 ~a" evidence) (file-text (daemon-session-path name))))
               (forget-buffers)
               (with-test-daemon (daemon-name thread daemon name)
                 (false (in-daemon (lambda () (tuatara.defaults::buffer-visiting evidence))) "not opened at the start")
                 (true (in-daemon (lambda () (tuatara.defaults::buffer-visiting notes))) "a plain file opened again")
                 (true (search "1 file or directory opened safely (evidence) waits closed"
                               (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
                 (multiple-value-bind (local runner) (attach-test-client daemon-name :directory dir)
                   (true (shows local "evidence text") "opened as the group is taken up")
                   (true (in-daemon (lambda () (tuatara.io:safe-visit-p (tuatara.defaults::buffer-visiting evidence))))
                         "and safely")
                   (true (search "1 file of the group taken up opened safely"
                                 (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
                   (type-keys local "C-x C-c")
                   (client-ends runner))))
          (setf tuatara.defaults::*keep-session* was)
          (forget-buffers)
          (ignore-errors (delete-file (daemon-session-path name))))))))

(define-test (daemon evidence-as-it-was-after-termination)
  ;; a daemon with changes to a file in an evidence directory is left alone, then ended by SIGTERM: the changes are in
  ;; the auto-saved copy, or, with the copies' directory evidence too, in none; nothing in the evidence is touched
  (with-test-directory (dir)
    (let* ((file (namestring (put-file (ensure-directories-exist (merge-pathnames "seized/a.txt" dir)) "as found")))
           (seized (directory-namestring file))
           (before (files-as-they-are (namestring dir) '("seized/")))
           (settings '(tuatara-user:*auto-save* tuatara-user:*auto-save-directory* tuatara-user:*auto-save-idle*))
           (was (mapcar #'symbol-value settings)))
      (unwind-protect
           (with-evidence-directories ((list seized))
             (loop for (place copied) in `((,(namestring (merge-pathnames "copies/" dir)) t) (,seized nil))
                   do (mapc #'set settings (list t place 1/10))
                      (with-test-daemon (name thread daemon)
                        (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
                          (true (shows local "as found"))
                          (in-daemon (lambda ()
                                       (let ((buffer (tuatara.defaults::buffer-visiting file)))
                                         (setf (tuatara.io:safe-visit-p buffer) nil
                                               (tuatara.buffer:buffer-read-only-p buffer) nil)
                                         (tuatara.buffer:buffer-insert buffer 0 "not "))))
                          (true (shows local "not as found"))
                          (sleep 1/2)
                          (true (daemon-terminated daemon thread))
                          (client-ends runner)))
                      (is equal copied
                          (and (find "not as found" (directory (merge-pathnames "copies/*.*" dir))
                                     :test #'string= :key #'file-text)
                               t)
                          "changes kept in ~a" place)
                      (is equal before (files-as-they-are (namestring dir) '("seized/")) "copies in ~a" place)
                      (let ((buffer (tuatara.defaults::buffer-visiting file)))
                        (when buffer (tuatara.buffer:kill-buffer buffer)))
                      (mapc #'delete-file (directory (merge-pathnames "copies/*.*" dir)))))
        (mapc #'set settings was)))))

(define-test (daemon evidence-directory-waits-for-take-up)
  ;; a directory listed safely waits closed as a file opened safely does, not read as the daemon starts again
  (with-test-directory (dir)
    (let* ((evidence (concatenate 'string (tuatara.io:native dir) "seized/"))
           (name (format nil "seized~d" (incf *test-daemons*)))
           (was tuatara.defaults::*keep-session*))
      (ensure-directories-exist evidence)
      (put-file (concatenate 'string evidence "takahe.txt") "text")
      (setf tuatara.defaults::*keep-session* t)
      (flet ((listed ()
               (find-if (lambda (buffer) (equal evidence (tuatara.defaults::rimu-list-directory buffer)))
                        (remove-if-not #'tuatara.defaults::rimu-list-p tuatara.buffer:*buffers*))))
        (unwind-protect
             (progn
               (with-test-daemon (daemon-name thread daemon name)
                 (multiple-value-bind (local runner)
                     (attach-test-client daemon-name :directory dir :files (list evidence) :safe t)
                   (true (shows local "takahe.txt"))
                   (type-keys local "C-x C-c")
                   (client-ends runner)))
               (true (search "safe-directory" (file-text (daemon-session-path name))))
               (when (listed) (tuatara.buffer:kill-buffer (listed)))
               (with-test-daemon (daemon-name thread daemon name)
                 (false (in-daemon #'listed) "not listed at the start")
                 (multiple-value-bind (local runner) (attach-test-client daemon-name :directory dir)
                   (true (shows local "takahe.txt") "listed as the group is taken up")
                   (true (in-daemon (lambda () (tuatara.io:safe-visit-p (listed)))) "and safely")
                   (type-keys local "C-x C-c")
                   (client-ends runner))))
          (setf tuatara.defaults::*keep-session* was)
          (when (listed) (tuatara.buffer:kill-buffer (listed)))
          (ignore-errors (delete-file (daemon-session-path name))))))))

(define-test (daemon window-client-takes-up-its-windows)
  ;; a client in windows taking up the group of one that had two windows: the second is asked of it, and
  ;; laid out as it was once it comes
  (with-test-directory (dir)
    (let* ((file (namestring (put-file (merge-pathnames "toroa.txt" dir) "toroa text")))
           (name (format nil "windows~d" (incf *test-daemons*)))
           (was tuatara.defaults::*keep-session*))
      (setf tuatara.defaults::*keep-session* t)
      (unwind-protect
           (progn
             (with-test-daemon (daemon-name thread daemon name)
               (multiple-value-bind (open opened) (window-opener daemon-name)
                 (multiple-value-bind (local runner)
                     (attach-test-client daemon-name :directory dir :files (list file) :window t :another open)
                   (true (shows local "toroa text"))
                   (type-keys local "C-x 5 2")
                   (true (wait-until (lambda () (car opened)) 10) "no other window was opened")
                   (let ((second (first (first (car opened)))))
                     (when second
                       (true (shows second "toroa text"))
                       (type-keys second "C-x 2")
                       (true (wait-until (lambda () (= 2 (count-if (lambda (row) (search "toroa text" row))
                                                                   (tuatara.frontend.fake:fake-screen second))))
                                         10))))
                   (type-keys local "C-x C-c")
                   (client-ends runner))))
             (let ((buffer (tuatara.defaults::buffer-visiting file)))
               (when buffer (tuatara.buffer:kill-buffer buffer)))
             (with-test-daemon (daemon-name thread daemon name)
               (multiple-value-bind (open opened) (window-opener daemon-name)
                 (multiple-value-bind (local runner)
                     (attach-test-client daemon-name :directory dir :window t :another open)
                   (true (shows local "toroa text"))
                   (true (wait-until (lambda () (car opened)) 10) "the second window was not asked for")
                   (let ((second (first (first (car opened)))))
                     (when second
                       (true (wait-until (lambda () (= 2 (count-if (lambda (row) (search "toroa text" row))
                                                                   (tuatara.frontend.fake:fake-screen second))))
                                         10)
                             "laid out as it was")))
                   (is = 2 (live-client-frames))
                   (type-keys local "C-x C-c")
                   (client-ends runner)))))
        (setf tuatara.defaults::*keep-session* was)
        (ignore-errors (delete-file (daemon-session-path name)))))))

(define-test (daemon terminated-while-a-terminal-is-lent)
  ;; SIGTERM while a client's terminal is lent to a program and the editor waits: that is given up at once, and the
  ;; daemon ends
  (sb-int:encapsulate 'tuatara.defaults::checked-terminal 'any (lambda (function device &rest more)
                                                                 (declare (ignore function more))
                                                                 device))
  (unwind-protect
       (with-test-daemon (name thread daemon)
         (multiple-value-bind (local runner) (attach-test-client name :terminal "/dev/pts/99")
           (declare (ignore local))
           (let* ((lent nil) (given-up nil)
                  (remote (wait-until
                           (lambda ()
                             (find-if (lambda (frontend) (typep frontend 'tuatara.frontend:remote-frontend))
                                      (mapcar #'tuatara.command:frame-frontend
                                              (tuatara.command:editor-frames (daemon-editor)))))
                           10))
                  (waiting (sb-thread:make-thread
                            (lambda ()
                              (in-daemon
                               (lambda ()
                                 (tuatara.frontend:frontend-lend-terminal
                                  remote (lambda (cell)
                                           (setf lent t
                                                 given-up (wait-until (lambda () (car cell)) 20))))))))))
             (is string= "/dev/pts/99" (tuatara.frontend:frontend-terminal-device remote))
             (true (wait-until (lambda () lent) 10))
             (true (daemon-terminated daemon thread))
             (true given-up)
             (sb-thread:join-thread waiting :default nil :timeout 10)
             (client-ends runner))))
    (sb-int:unencapsulate 'tuatara.defaults::checked-terminal 'any)))

(define-test (daemon terminated-auto-saves-before-waiting)
  ;; SIGTERM while a save runs: the other changes are auto-saved before the daemon waits for the save, so
  ;; that a kill during the wait still leaves them
  (with-test-directory (dir)
    (let ((saving (namestring (put-file (merge-pathnames "saving.txt" dir) "saving")))
          (other (namestring (put-file (merge-pathnames "other.txt" dir) "other")))
          (was tuatara-user:*auto-save*))
      (setf tuatara-user:*auto-save* t)
      (unwind-protect
           (call-with-slow-saves
            4 (lambda ()
                (with-test-daemon (name thread daemon)
                  (multiple-value-bind (local runner)
                      (attach-test-client name :directory dir :files (list saving other))
                    (true (shows local "saving"))
                    (in-daemon (lambda ()
                                 (tuatara.buffer:buffer-insert (tuatara.defaults::buffer-visiting other) 0 "z")))
                    (type-keys local "i x C-x C-s")
                    (true (wait-until (lambda () (tuatara.defaults::running-jobs)) 10) "the save runs")
                    (tuatara.defaults::end-daemon-on-terminate daemon)
                    (unwind-protect
                         (progn
                           (sb-posix:kill (sb-posix:getpid) sb-unix:sigterm)
                           (let ((copy (tuatara.defaults::auto-save-path other)))
                             (true (wait-until (lambda () (probe-file copy)) 3) "no copy while the daemon waits")
                             (true (sb-thread:thread-alive-p thread) "the daemon still waits for the save")
                             (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))))
                             (ignore-errors (delete-file copy))))
                      (sb-sys:enable-interrupt sb-unix:sigterm #'sb-unix::sigterm-handler))
                    (client-ends runner)))))
        (setf tuatara-user:*auto-save* was)))))

(define-test (daemon lent-terminal-words-without-controls)
  ;; a file name with terminal escapes in the words shown is sent to the client without them
  (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
    (let* ((local (make-instance 'lending-fake-frontend))
           (maker (progn (tuatara.frontend:frontend-start local)
                         (sb-thread:make-thread
                          (lambda () (tuatara.frontend:make-remote-client
                                      theirs local :request (tuatara.frontend:make-request :terminal "/dev/pts/99"))))))
           (remote (tuatara.frontend:make-remote-frontend mine))
           (client (sb-thread:join-thread maker))
           (runner (sb-thread:make-thread (lambda () (tuatara.frontend:run-remote-client client)))))
      (tuatara.frontend:frontend-lend-terminal remote (constantly t)
                                               :words (format nil "decrypting a~c]0;owned~c.gpg" #\Esc (code-char 7)))
      (is equal '("decrypting a]0;owned.gpg") (lending-lent local))
      (tuatara.frontend:frontend-stop remote)
      (client-done runner))))

(define-test (daemon output-without-a-log-goes-nowhere)
  ;; with no log to be had, what the daemon prints once ready goes to /dev/null, not the starter's closed pipe
  (sb-int:encapsulate 'tuatara.io:session-log 'no-log (lambda (function &rest arguments)
                                                        (declare (ignore function arguments))
                                                        nil))
  (let ((fd (unwind-protect (tuatara.program::daemon-output "test")
              (sb-int:unencapsulate 'tuatara.io:session-log 'no-log))))
    (true fd)
    (when fd
      (unwind-protect (is = (sb-posix:stat-rdev (sb-posix:stat "/dev/null")) (sb-posix:stat-rdev (sb-posix:fstat fd)))
        (sb-posix:close fd)))))

(define-test (daemon lock-taken-as-core-takes-locks)
  ;; the daemon's lock is made and taken by core's one way of doing it, never through a link
  (let ((opened '()))
    (sb-int:encapsulate 'tuatara.io:open-lock-file 'noting-locks
                        (lambda (function path &rest keys) (push path opened) (apply function path keys)))
    (unwind-protect (tuatara.defaults::close-daemon (tuatara.defaults::open-daemon "core-lock-test"))
      (sb-int:unencapsulate 'tuatara.io:open-lock-file 'noting-locks))
    (is equal (list (tuatara.defaults::daemon-path "core-lock-test" "lock")) opened))
  ;; a link where the lock should be is refused, saying why
  (let ((path (tuatara.defaults::daemon-path "link-lock-test" "lock")))
    (sb-posix:symlink "/nonexistent/lock" path)
    (unwind-protect
         (let ((refused (handler-case (progn (tuatara.defaults::open-daemon "link-lock-test") nil)
                          (tuatara.runtime:refusal (condition) (princ-to-string condition)))))
           (true (search "cannot be opened" refused) "~a" refused))
      (sb-posix:unlink path))))

;;; The groups of clients that ended in the buffer list

(defun faces-over (local row text)
  "The faces the last frame of LOCAL painted over the first cell of ROW showing TEXT."
  (let ((column (search text (tuatara.frontend.fake:fake-screen-line local row))))
    (and column (faces-at local row column))))

(defun remote-client-numbered (number)
  "The client of the test daemon that came as NUMBER, one on a screen of its own."
  (in-daemon (lambda ()
               (find-if (lambda (client)
                          (and (tuatara.command:client-remote client)
                               (eql (tuatara.command:client-number client) number)))
                        (tuatara.command:editor-clients (daemon-editor))))))

(defun client-in-daemon-p (client)
  "True when CLIENT is still one of the test daemon's clients."
  (in-daemon (lambda () (and (member client (tuatara.command:editor-clients (daemon-editor))) t))))

(defun call-with-ended-groups (function)
  "Call FUNCTION with a daemon's clients: the
fake screen of a client that stays, with the buffer list showing, and the
clients that ended, A (two files, alpha and beta) and B (gamma), each a client
structure; the group of A ended an hour after B's."
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text")))
          (gamma (namestring (put-file (merge-pathnames "gamma.txt" dir) "gamma text")))
          (delta (namestring (put-file (merge-pathnames "delta.txt" dir) "delta text"))))
      (with-test-daemon (name)
        (multiple-value-bind (a a-runner) (attach-test-client name :directory dir :files (list alpha beta))
          (true (shows a "alpha text"))
          (multiple-value-bind (b b-runner) (attach-test-client name :directory dir :files (list gamma))
            (true (shows b "gamma text"))
            (multiple-value-bind (c c-runner)
                (attach-test-client name :directory dir :files (list delta) :width 100 :height 24)
              (true (shows c "delta text"))
              (type-keys c "C-x C-b")
              (true (shows c "This client"))
              (type-keys a "C-x C-c")
              (type-keys b "C-x C-c")
              (client-ends a-runner)
              (client-ends b-runner)
              (let ((ended-a (remote-client-numbered 1))
                    (ended-b (remote-client-numbered 2)))
                (in-daemon (lambda ()
                             (setf (tuatara.command:client-ended ended-b) (encode-universal-time 0 0 12 1 1 2026)
                                   (tuatara.command:client-ended ended-a) (encode-universal-time 0 0 13 1 1 2026))))
                (tuatara.command::wake-editor (daemon-editor))
                (funcall function c ended-a ended-b)
                (type-keys c "C-x C-c")
                (client-ends c-runner)))))))))

(define-test (daemon ended-groups-titled-faint-and-ordered)
  ;; a client that ended has a faint heading beginning Ended and its time; the live ones come first, then
  ;; the ended, the last to end first, then the group of every client
  (call-with-ended-groups
   (lambda (c ended-a ended-b)
     (declare (ignore ended-a ended-b))
     (true (shows c "Ended 13:00 — client 1 since") "the heading says when it ended")
     (let ((this (row-showing c "This client"))
           (last-ended (row-showing c "Ended 13:00"))
           (first-ended (row-showing c "Ended 12:00"))
           (everyone (row-showing c "Every client's")))
       (true (and this last-ended first-ended everyone) "all four headings are shown")
       (when (and this last-ended first-ended everyone)
         (true (< this last-ended first-ended everyone) "live, the last to end, the first to end, every client's")
         (true (member :list-dim (faces-over c last-ended "Ended 13:00")) "the ended heading is faint")
         (false (member :list-dim (faces-over c this "This client")) "the live heading is not"))))))

(defun marked-for-deletion ()
  "The keys marked for deletion in *Buffers*; call it in the daemon."
  (tuatara.defaults::list-marked (tuatara.buffer:find-buffer "*Buffers*") :deletion))

(defun goto-group-heading (client-screen group)
  "Put point of the buffer list on the heading of GROUP, a client, in the daemon."
  (declare (ignore client-screen))
  (in-daemon (lambda ()
               (let ((list (tuatara.buffer:find-buffer "*Buffers*")))
                 (tuatara.defaults::list-goto-entry list (list :section group))))))

(define-test (daemon ended-groups-return-takes-up)
  ;; RET on the heading of a group that ended takes its buffers into this client and the group goes
  (call-with-ended-groups
   (lambda (c ended-a ended-b)
     (declare (ignore ended-b))
     (goto-group-heading c ended-a)
     (type-keys c "RET")
     (true (wait-until (lambda () (not (client-in-daemon-p ended-a))) 10)
           "the group is gone")
     (let ((alpha (in-daemon (lambda () (tuatara.buffer:find-buffer "alpha.txt")))))
       (true alpha)
       (true (in-daemon (lambda ()
                          (let ((clients (tuatara.command::buffer-clients alpha)))
                            (and (notany #'tuatara.command:client-ended clients) clients))))
             "alpha is a live client's now"))
     (true (wait-until (lambda () (not (row-showing c "Ended 13:00"))) 10) "the list is made again")
     (true (row-showing c "Ended 12:00") "the other group stays"))))

(define-test (daemon ended-groups-d-marks-the-group)
  ;; d on the heading of a group that ended marks each of its buffers for deletion, no others
  (call-with-ended-groups
   (lambda (c ended-a ended-b)
     (declare (ignore ended-b))
     (flet ((marked ()
              (in-daemon (lambda ()
                           (sort (mapcar #'tuatara.buffer:buffer-name (marked-for-deletion)) #'string<)))))
       ;; the group open, so that its rows are on the screen
       (in-daemon (lambda ()
                    (tuatara.defaults::list-toggle-section (tuatara.buffer:find-buffer "*Buffers*") ended-a)))
       (goto-group-heading c ended-a)
       (type-keys c "d")
       (true (wait-until (lambda () (marked)) 10) "buffers are marked")
       (is equal '("*lisp-scratch*<2>" "*org-scratch*<2>" "alpha.txt" "beta.txt") (marked) "the group's buffers, no others")
       (true (in-daemon (lambda ()
                          (let ((row (find-if (lambda (line) (search "alpha.txt " line))
                                              (uiop:split-string (tuatara.buffer:buffer-string
                                                                  (tuatara.buffer:find-buffer "*Buffers*"))
                                                                 :separator '(#\Newline)))))
                            (and row (eql #\D (find-if-not (lambda (c) (char= c #\Space)) row))))))
             "each buffer's row shows its D")
       (type-keys c "x")
       (true (wait-until (lambda () (not (in-daemon (lambda () (tuatara.buffer:find-buffer "alpha.txt"))))) 10)
             "the group's buffers are killed")
       (true (in-daemon (lambda () (tuatara.buffer:find-buffer "gamma.txt"))) "the other group's stays")))))

(define-test (daemon ended-groups-evidence-stays-closed-until-take-up)
  ;; a file waiting closed in a group that ended is not opened by showing the list, folding or marking
  ;; the group, only by RET on its heading, and then safely
  (call-with-ended-groups
   (lambda (c ended-a ended-b)
     (declare (ignore ended-b))
     (with-test-directory (dir)
       (let ((evidence (namestring (put-file (merge-pathnames "disk.img" dir) "evidence text"))))
         (in-daemon (lambda () (push (list ended-a (list :safe 0 evidence)) tuatara.defaults::*evidence-waiting*)))
         (goto-group-heading c ended-a)
         (type-keys c "TAB")
         (type-keys c "d")
         (true (wait-until (lambda () (in-daemon (lambda () (marked-for-deletion)))) 10)
               "the group is marked")
         (false (in-daemon (lambda () (tuatara.defaults::buffer-visiting evidence))) "closed while the list is used")
         (goto-group-heading c ended-a)
         (type-keys c "RET")
         (true (wait-until (lambda () (in-daemon (lambda () (tuatara.defaults::buffer-visiting evidence)))) 10)
               "opened as the group is taken up")
         (true (in-daemon (lambda () (tuatara.io:safe-visit-p (tuatara.defaults::buffer-visiting evidence))))
               "and safely"))))))

(define-test (daemon capital-d-kills-a-clients-group)
  ;; D on the heading of a client's group, ended or live, kills the buffers of that group after asking
  (call-with-ended-groups
   (lambda (c ended-a ended-b)
     (declare (ignore ended-a))
     (flet ((buffer-there-p (name) (in-daemon (lambda () (and (tuatara.buffer:find-buffer name) t)))))
       (goto-group-heading c ended-b)
       (type-keys c "D")
       (true (shows c "Kill the 3 buffers") "asked as for a project")
       (type-keys c "y RET")
       (true (wait-until (lambda () (not (buffer-there-p "gamma.txt"))) 10) "the group's buffers are killed")
       (true (buffer-there-p "alpha.txt") "another group's stay")
       (true (buffer-there-p "delta.txt") "this client's stay")))))

(defun call-keeping-clients (value function)
  "Call FUNCTION with *CLIENT-KEPT-WITHOUT-BUFFERS* set to VALUE for every
thread, no client chosen to keep before or after."
  (let ((before tuatara-user:*client-kept-without-buffers*))
    (setf tuatara-user:*client-kept-without-buffers* value
          tuatara.defaults::*client-chosen-to-keep* nil)
    (unwind-protect (funcall function)
      (setf tuatara-user:*client-kept-without-buffers* before
            tuatara.defaults::*client-chosen-to-keep* nil))))

(define-modal-test (daemon clients-kept-without-buffers)
  ;; which client stays on when its last buffer, its scratch buffers included, is closed, as the setting says and
  ;; as chosen in the buffer list
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text"))))
      (labels ((close-all (screen)
                 ;; its file, then the scratch buffers it was given
                 (type-keys screen "C-x k RET")
                 (true (shows screen "*lisp-scratch*<"))
                 (type-keys screen "C-x k RET")
                 (true (shows screen "*org-scratch*<"))
                 (type-keys screen "C-x k RET"))
               (two-clients (value check)
                 (call-keeping-clients
                  value
                  (lambda ()
                    (with-test-daemon (name)
                      (multiple-value-bind (one one-runner)
                          (attach-test-client name :directory dir :files (list alpha) :width 200)
                        (multiple-value-bind (two two-runner)
                            (attach-test-client name :directory dir :files (list beta) :width 200)
                          (true (shows one "alpha text"))
                          (true (shows two "beta text"))
                          (funcall check one one-runner two two-runner))))))))
        ;; said on the list's heading alone, not in a question naming the group
        (false (search "persistent" (tuatara.defaults::buffer-section-title (tuatara.command:make-client :number 7))))
        ;; the one opened first stays, by default; the other goes
        (is eq :first tuatara-user:*client-kept-without-buffers*)
        (two-clients :first (lambda (one one-runner two two-runner)
                              (close-all one)
                              (is eq :late (client-ends one-runner 1) "the first stays")
                              (close-all two)
                              (is equal '(0 nil) (client-ends two-runner))))
        ;; its scratch buffer killed from the buffer list, which counts for nothing, as with C-x k: the client goes
        (two-clients :first (lambda (one one-runner two two-runner)
                              (declare (ignore one one-runner))
                              (type-keys two "C-x k RET")
                              (true (shows two "*lisp-scratch*<"))
                              (type-keys two "C-x k RET")
                              (true (shows two "*org-scratch*<"))
                              (is eq :late (client-ends two-runner 1) "one scratch buffer is left")
                              (type-keys two "C-x C-b")
                              (type-keys two "d")
                              (type-keys two "i x")
                              (is equal '(0 nil) (client-ends two-runner))))
        (two-clients :last (lambda (one one-runner two two-runner)
                             (close-all one)
                             (is equal '(0 nil) (client-ends one-runner))
                             (close-all two)
                             (is eq :late (client-ends two-runner 1) "the last left stays")))
        (two-clients :all (lambda (one one-runner two two-runner)
                            (close-all one)
                            (close-all two)
                            (is eq :late (client-ends one-runner 1))
                            (is eq :late (client-ends two-runner 1))))
        ;; in the buffer list, C-c K moves it to the client whose group the cursor is in
        (two-clients :first (lambda (one one-runner two two-runner)
                              (type-keys one "C-x C-b")
                              (true (shows one "(persistent)"))
                              (type-keys one "C-x k RET")
                              (true (shows one "alpha text"))
                              (type-keys two "C-x C-b")
                              (type-keys two "C-c K")
                              (true (shows two "(persistent)"))
                              (type-keys two "C-x k RET")
                              (true (shows two "beta text"))
                              (close-all one)
                              (is equal '(0 nil) (client-ends one-runner))
                              (close-all two)
                              (is eq :late (client-ends two-runner 1) "the one chosen stays")))))))

(defun buffer-owners (name)
  "The numbers of the clients of the test daemon that have the buffer NAME,
or :NONE when there is no buffer of that name."
  (in-daemon (lambda ()
               (let ((buffer (tuatara.buffer:find-buffer name)))
                 (if buffer
                     (mapcar #'tuatara.command:client-number (tuatara.command::buffer-clients buffer))
                     :none)))))

(defun shown-in-client (number)
  "The name of the buffer the selected window of the first frame of the test
daemon's client NUMBER shows."
  (let ((client (remote-client-numbered number)))
    (in-daemon (lambda ()
                 (let ((frame (first (tuatara.command:client-frames (daemon-editor) client))))
                   (tuatara.buffer:buffer-name
                    (tuatara.display:window-buffer (tuatara.command::frame-window frame))))))))

(defun typed-name (name)
  "NAME as keys typed one by one, then RET, for TYPE-KEYS."
  (format nil "~{~a~^ ~} RET" (map 'list #'string name)))

(define-test (daemon every-clients-buffers-stay-every-clients)
  ;; a buffer the daemon had before its clients stays every client's when a client shows it; M-x org-scratch in a
  ;; client shows the scratch buffer of its own; a file a client opens is its own
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text")))
          (gamma (namestring (put-file (merge-pathnames "gamma.txt" dir) "gamma text"))))
      (with-test-daemon (name)
        (let ((one (attach-test-client name :directory dir :files (list alpha) :width 200))
              (two (attach-test-client name :directory dir :files (list beta) :width 200)))
          (true (shows one "alpha text"))
          (true (shows two "beta text"))
          (is equal '() (buffer-owners "*lisp-scratch*") "the first client is given a scratch buffer of its own")
          (type-keys one "C-x b")
          (type-keys one (typed-name "*org-scratch*"))
          (true (shows one "Org-mode notes for quick jottings"))
          (is equal '() (buffer-owners "*org-scratch*") "shown with C-x b, it stays every client's")
          (type-keys one "M-x o r g - s c r a t c h RET")
          (true (shows one "*org-scratch*<2>"))
          (is equal '(1) (buffer-owners "*org-scratch*<2>") "the client's own")
          (is equal '() (buffer-owners "*org-scratch*") "every client's one left where it is")
          (type-keys one "C-x b")
          (type-keys one (typed-name "alpha.txt"))
          (true (shows one "alpha text"))
          (type-keys one "M-x o r g - s c r a t c h RET")
          (true (wait-until (lambda () (equal "*org-scratch*<2>" (shown-in-client 1))) 10)
                "asked again, the client's own is shown")
          (is eq :none (buffer-owners "*org-scratch*<4>") "and no other made")
          (type-keys two "M-x o r g - s c r a t c h RET")
          (true (shows two "*org-scratch*<3>"))
          (is equal '(2) (buffer-owners "*org-scratch*<3>") "the other client is given one of its own")
          (is equal '(1) (buffer-owners "*org-scratch*<2>"))
          (type-keys one "C-x C-f")
          (type-keys one (typed-name gamma))
          (true (shows one "gamma text"))
          (is equal '(1) (buffer-owners "gamma.txt") "a file opened in a client is its own"))))))

(defun client-scratch-names (client)
  "The names of the scratch buffers CLIENT, of the test daemon, has of its own,
sorted; call it in the daemon."
  (sort (loop for buffer in tuatara.buffer:*buffers*
              when (and (tuatara.buffer:buffer-local buffer :client-scratch)
                        (member client (tuatara.command::buffer-clients buffer)))
                collect (tuatara.buffer:buffer-name buffer))
        #'string<))

(define-test (daemon client-given-the-scratch-buffers-the-setting-names)
  ;; a client starts with a scratch buffer of its own of each kind *auto-scratch-buffers* names, on the one the
  ;; editor would start on, and none of the others; with none named, on an empty *scratch* of its own
  (with-test-directory (dir)
    (let ((before tuatara-user:*auto-scratch-buffers*))
      (unwind-protect
           (with-test-daemon (name)
             (loop for (setting kinds shown) in '((("*lisp-scratch*" "*org-scratch*")
                                                   ("*lisp-scratch*" "*org-scratch*") "*lisp-scratch*")
                                                  (("*org-scratch*") ("*org-scratch*") "*org-scratch*")
                                                  (("*lisp-scratch*") ("*lisp-scratch*") "*lisp-scratch*")
                                                  (() ("*scratch*") "*scratch*"))
                   for number from 1
                   do (in-daemon (lambda () (setf tuatara-user:*auto-scratch-buffers* setting)))
                      (let ((screen (attach-test-client name :directory dir :width 200)))
                        (true (shows screen shown))
                        (flet ((own-kinds ()
                                 ;; the names without the number a name taken already gets
                                 (let ((client (remote-client-numbered number)))
                                   (mapcar (lambda (name) (cl-ppcre:regex-replace "<\\d+>$" name ""))
                                           (in-daemon (lambda () (client-scratch-names client)))))))
                          (true (wait-until (lambda () (equal kinds (own-kinds))) 10) "~s: ~s" setting (own-kinds)))
                        (true (uiop:string-prefix-p shown (shown-in-client number))))))
        (setf tuatara-user:*auto-scratch-buffers* before)))))

(define-test (daemon kept-client-left-on-its-own-scratch)
  ;; the client that stays, its last buffer of its own killed, is left on a new scratch buffer of its own, no
  ;; buffer taken from every client's group or from another client
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text"))))
      (call-keeping-clients
       :first
       (lambda ()
         (with-test-daemon (name)
           (multiple-value-bind (one one-runner)
               (attach-test-client name :directory dir :files (list alpha) :width 200)
             (let ((two (attach-test-client name :directory dir :files (list beta) :width 200)))
               (true (shows one "alpha text"))
               (true (shows two "beta text"))
               (let* ((client (remote-client-numbered 1))
                      (scratches (in-daemon (lambda () (client-scratch-names client)))))
                 (is = 2 (length scratches))
                 (in-daemon (lambda ()
                              (dolist (name scratches)
                                (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer name)))))
                 (is equal '() (in-daemon (lambda () (client-scratch-names client))) "its scratch buffers are killed"))
               (type-keys one "C-x k RET")
               (true (wait-until (lambda () (eq :none (buffer-owners "alpha.txt"))) 10) "its last buffer is killed")
               (is eq :late (client-ends one-runner 1) "the client stays")
               (true (shows one "*lisp-scratch*<"))
               (let ((shown (shown-in-client 1)))
                 (true (search "*lisp-scratch*<" shown) "on a scratch buffer")
                 (is equal '(1) (buffer-owners shown) "of its own"))
               (is equal '() (buffer-owners "*lisp-scratch*") "every client's buffers stay so")
               (is equal '() (buffer-owners "*org-scratch*"))
               (is equal '(2) (buffer-owners "beta.txt") "the other client's stays its alone")))))))))

(define-modal-test (daemon client-ends-with-its-last-buffer)
  ;; with none kept, a client whose last buffer is killed goes as C-x C-c would send it, the daemon on; one with
  ;; another buffer left stays; one started with no files stays on its scratch buffer until a
  ;; buffer of its own is closed
  (call-keeping-clients nil #'check-client-ends-with-its-last-buffer))

(defun check-client-ends-with-its-last-buffer ()
  "The checks of the test CLIENT-ENDS-WITH-ITS-LAST-BUFFER."
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text"))))
      (with-test-daemon (name thread)
        (multiple-value-bind (one one-runner) (attach-test-client name :directory dir :files (list alpha))
          (true (shows one "alpha text"))
          (type-keys one "C-x k RET")
          (true (shows one "*lisp-scratch*<"))
          (is eq :late (client-ends one-runner 1) "its scratch buffers are left")
          (type-keys one "C-x k RET")
          (true (shows one "*org-scratch*<"))
          (is eq :late (client-ends one-runner 1) "its Org scratch buffer is left")
          (type-keys one "C-x k RET")
          (is equal '(0 nil) (client-ends one-runner))
          (true (sb-thread:thread-alive-p thread) "the daemon goes on"))
        (multiple-value-bind (two two-runner) (attach-test-client name :directory dir :files (list alpha beta))
          (true (shows two "alpha text"))
          (type-keys two "C-x k RET")
          (is eq :late (client-ends two-runner 1) "a buffer is left")
          (type-keys two "C-x b b e t a RET")
          (true (shows two "beta text"))
          (type-keys two "C-x k RET")
          (is eq :late (client-ends two-runner 1) "its scratch buffers are left")
          (type-keys two "C-x k RET")
          (is eq :late (client-ends two-runner 1) "one of them is left")
          (type-keys two "C-x k RET")
          (is equal '(0 nil) (client-ends two-runner)))
        (multiple-value-bind (none none-runner) (attach-test-client name :directory dir)
          (true (shows none "scratch"))
          (is eq :late (client-ends none-runner 1) "it stays on its scratch buffer")
          (type-keys none "C-x C-f")
          (type-keys none (format nil "~{~a~^ ~} RET" (map 'list #'string alpha)))
          (true (shows none "alpha text"))
          (type-keys none "C-x k RET")
          (is eq :late (client-ends none-runner 1) "back on its scratch buffer")
          (type-keys none "C-x k RET")
          (is eq :late (client-ends none-runner 1) "one of them is left")
          (type-keys none "C-x k RET")
          (is equal '(0 nil) (client-ends none-runner)))))))

(defun call-with-shared-file (check)
  "Call CHECK with the fake screens of two clients of a test daemon in a
project's directory, the first started on alpha.txt and beta.txt, the second on
alpha.txt and gamma.txt, so that both have alpha.txt and show it."
  (with-test-directory (dir)
    (put-file (merge-pathnames ".project" dir) "")
    (flet ((file (name) (namestring (put-file (merge-pathnames name dir) (format nil "~a text" (pathname-name name))))))
      (let ((alpha (file "alpha.txt")) (beta (file "beta.txt")) (gamma (file "gamma.txt")))
        (call-keeping-clients
         :all
         (lambda ()
           (with-test-daemon (name)
             (let* ((one (attach-test-client name :directory dir :files (list alpha beta) :width 200))
                    (two (progn (true (shows one "alpha text"))
                                (attach-test-client name :directory dir :files (list alpha gamma) :width 200))))
               (true (shows two "alpha text"))
               (is equal '(1 2) (sort (copy-list (buffer-owners "alpha.txt")) #'<) "both clients have it")
               (funcall check one two)))))))))

(define-test (daemon shared-buffer-left-by-one-client)
  ;; C-x k of a file two clients have leaves it to the other, nothing asked though it is modified, the first
  ;; client's window showing one of its own; killed then by the last to have it, it goes, asked about first
  (call-with-shared-file
   (lambda (one two)
     (in-daemon (lambda () (tuatara.buffer:buffer-insert (tuatara.buffer:find-buffer "alpha.txt") 0 "changed ")))
     (type-keys one "C-x k RET")
     ;; a question would hold the daemon's editor, so it is put away before the daemon is looked at
     (let ((asked (shows one "Kill modified buffer" 2)))
       (false asked "nothing asked")
       (when asked
         (type-keys one "C-g")
         (true (wait-until (lambda () (not (showing-now one "Kill modified buffer"))) 10))))
     (true (wait-until (lambda () (equal '(2) (buffer-owners "alpha.txt"))) 10) "left to the second client")
     (true (wait-until (lambda () (not (equal "alpha.txt" (shown-in-client 1)))) 10) "the first shows another")
     (is equal '(1) (buffer-owners (shown-in-client 1)) "one of its own")
     (is equal "alpha.txt" (shown-in-client 2) "the second still shows it")
     (true (in-daemon (lambda () (tuatara.buffer:buffer-modified-p (tuatara.buffer:find-buffer "alpha.txt"))))
           "its changes kept")
     (type-keys two "C-x k RET")
     (true (shows two "Kill modified buffer") "the last to have it is asked")
     (type-keys two "y e s RET")
     (true (wait-until (lambda () (eq :none (buffer-owners "alpha.txt"))) 10) "and kills it")
     (true (wait-until (lambda () (equal '(2) (buffer-owners (shown-in-client 2)))) 10)
           "the second shows one of its own"))))

(define-test (daemon shared-buffer-left-from-the-buffer-list)
  ;; D on a file two clients have in the buffer list leaves it to the other, as C-x k does
  (call-with-shared-file
   (lambda (one two)
     (declare (ignore two))
     (type-keys one "C-x C-b")
     (true (shows one "This client"))
     (in-daemon (lambda ()
                  (let* ((list (tuatara.buffer:find-buffer "*Buffers*"))
                         (alpha (tuatara.buffer:find-buffer "alpha.txt"))
                         (entry (find alpha (tuatara.buffer:buffer-local list 'tuatara.defaults::list-entries)
                                      :key (lambda (e) (and (consp e) (tuatara.defaults::entry-member e))))))
                    (tuatara.defaults::list-goto-entry list entry))))
     (type-keys one "D")
     (true (shows one "Kill the buffer alpha.txt?") "asked about alpha.txt")
     (type-keys one "y e s RET")
     (true (wait-until (lambda () (equal '(2) (buffer-owners "alpha.txt"))) 10) "left to the second client")
     (is equal "alpha.txt" (shown-in-client 2) "the second still shows it"))))

(define-test (daemon shared-buffer-killed-for-every-client)
  ;; C-u C-x p k kills the project's buffers whoever has them, a file both clients have among them
  (call-with-shared-file
   (lambda (one two)
     (declare (ignore two))
     (type-keys one "C-u C-x p k")
     (true (shows one "of client 2") "asked once, saying how many each client has")
     (type-keys one "y e s RET")
     (true (wait-until (lambda () (eq :none (buffer-owners "alpha.txt"))) 10) "the shared file is killed")
     (is eq :none (buffer-owners "beta.txt"))
     (is eq :none (buffer-owners "gamma.txt")))))

(define-test (daemon ready-said-after-another-line-at-once)
  ;; a line printed by the init file and "ready" written together: the start sees the daemon ready at once,
  ;; though both lines were read from its output in one go
  (with-test-directory (dir)
    (let ((tuatara.io:*saved-program*
            (tuatara.io:native (put-program (merge-pathnames "daemon.sh" dir)
                                            (format nil "#!/bin/sh~%printf 'a note\\nready\\n'~%sleep 4~%"))))
          (tuatara.frontend:*starting-seconds* 5)
          (start (get-internal-real-time)))
      (is = 0 (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
                (tuatara.program::start-daemon "ready-at-once" nil)))
      (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 3)))))

(define-test (daemon start-gives-up-on-a-line-never-ended)
  ;; a daemon that prints without a line end and then hangs is given up at the deadline, its words shown
  (with-test-directory (dir)
    (let ((tuatara.io:*saved-program*
            (tuatara.io:native (put-program (merge-pathnames "daemon.sh" dir)
                                            (format nil "#!/bin/sh~%printf 'loading'~%sleep 30~%"))))
          (tuatara.frontend:*starting-seconds* 2)
          (start (get-internal-real-time))
          (said (make-string-output-stream)))
      (is = 1 (let ((*standard-output* (make-broadcast-stream)) (*error-output* said))
                (tuatara.program::start-daemon "never-ended" nil)))
      (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 5))
      (let ((words (get-output-stream-string said)))
        (true (search "loading" words))
        (true (search "did not say it was ready" words))))))

(define-test (daemon init-file-trouble-said-to-each-client)
  ;; what went wrong with the init file as the daemon started is said to each client that comes, reason first, and
  ;; the buffer telling of it is shown to the first
  (with-test-daemon (daemon-name)
    (let ((outcome tuatara.defaults::*init-file-outcome*) (stop tuatara.defaults::*init-file-stop*))
      (unwind-protect
           (progn
             (in-daemon (lambda ()
                          (setf tuatara.defaults::*init-file-outcome* '(:unread . "Permission denied")
                                tuatara.defaults::*init-file-stop* '(1 . "Permission denied")
                                tuatara.defaults::*init-file-report* (list "Kea report")
                                tuatara.defaults::*init-file-report-due* t)))
             (dotimes (i 2)
               (multiple-value-bind (local runner) (attach-test-client daemon-name)
                 (true (shows local "Init file not read (C-h e): Permission denied"))
                 (if (zerop i)
                     (true (shows local "Kea report"))
                     (false (tuatara.frontend.fake:fake-frame-showing local "Kea report")))
                 (type-keys local "C-x C-c")
                 (client-ends runner))))
        (setf tuatara.defaults::*init-file-outcome* outcome
              tuatara.defaults::*init-file-stop* stop
              tuatara.defaults::*init-file-report* '()
              tuatara.defaults::*init-file-report-due* nil)))))

(define-test (daemon report-of-sums-is-its-clients-own)
  ;; the report of the files a client summed is that client's, not every client's
  (with-operations-tree (dir)
    (with-test-daemon (name)
      (let ((one (attach-test-client name :directory dir :files (list (namestring dir)) :width 160 :height 40))
            (two (attach-test-client name :directory dir :files (list (namestring (here dir "b.txt"))) :width 160)))
        (true (shows one "a.txt"))
        (true (shows two "b.txt"))
        (type-keys one (format nil "g f a . t x t RET ~a" *sum-keys*))
        (true (shows one "Files summed: a.txt"))
        (is equal '(1) (buffer-owners "*Files summed: a.txt*"))
        (false (showing-now two "Files summed: a.txt"))))))

(define-test (daemon report-of-sums-not-sent-to-another-client)
  ;; the client that asked has gone when its files are summed: the report is made, *Messages* tells of it, and the
  ;; client left is shown nothing and keeps its kill ring
  (with-operations-tree (dir)
    (with-no-report-buffers ()
      (with-test-daemon (name)
        (let ((path (tuatara.io:native (here dir "a.txt"))) (frame nil))
          (multiple-value-bind (one runner) (attach-test-client name :directory dir :files (list path) :width 160)
            (true (shows one "a.txt"))
            (let ((two (attach-test-client name :directory dir :files (list (tuatara.io:native (here dir "b.txt")))
                                                :width 160 :height 40)))
              (true (shows two "b.txt"))
              (let ((client (remote-client-numbered 1)))
                (setf frame (in-daemon (lambda ()
                                         (first (tuatara.command:client-frames (daemon-editor) client))))))
              (type-keys one "C-x C-c")
              (client-ends runner)
              (let ((kills (in-daemon (lambda () (tuatara.command:editor-kill-ring (daemon-editor))))))
                (in-daemon
                 (lambda ()
                   (let* ((job (tuatara.defaults::file-sums-job-for nil (list path)))
                          (tuatara.command:*editor* (daemon-editor)) (tuatara.runtime:*job-taken-in* job))
                     (setf (tuatara.runtime:job-frame job) frame
                           (tuatara.runtime:job-status job) :done)
                     (tuatara.defaults::work-out-file-sums job)
                     (tuatara.runtime:job-take-in job))))
                (is = 1 (length (report-buffers)))
                (false (shows two "Files summed: a.txt" 1))
                (true (in-daemon (lambda ()
                                   (search "Files summed: a.txt: "
                                           (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))))
                (is eq kills (in-daemon (lambda ()
                                          (tuatara.command:editor-kill-ring (daemon-editor)))))))))))))

;;; Whose a buffer is that a client's work makes or shows

(defun do-in-client (number function)
  "Have FUNCTION called as the next command in the first frame of the test
daemon's client NUMBER, its frame the one worked in, wait for it, and return
what it returned; :LATE when it was not called in time."
  (let ((client (remote-client-numbered number))
        (result (list :late))
        (done (sb-thread:make-semaphore)))
    (in-daemon (lambda ()
                 (let ((editor (daemon-editor)))
                   (tuatara.command::defer-event editor
                                                 (lambda ()
                                                   (unwind-protect (setf (car result) (funcall function))
                                                     (sb-thread:signal-semaphore done)))
                                                 (first (tuatara.command:client-frames editor client))))))
    (tuatara.command:wake-editor (daemon-editor))
    (sb-thread:wait-on-semaphore done :timeout 20)
    (car result)))

(defun make-no-ones-buffer (name)
  "Make a buffer NAME in the test daemon that no client's work made."
  (in-daemon (lambda () (tuatara.buffer:make-buffer name :text (format nil "text of ~a" name)))))

(defun owners-become (name numbers)
  "True once the clients that have the buffer NAME are those of NUMBERS, in
any order, waiting for them ten seconds at most."
  (wait-until (lambda ()
                (let ((owners (buffer-owners name)))
                  (and (listp owners) (equal numbers (sort (copy-list owners) #'<)))))
              10))

(defun call-with-two-clients (check)
  "Call CHECK with the fake screens of two clients of a test daemon, the first
on alpha.txt and the second on beta.txt, and the threads running them."
  (with-test-directory (dir)
    (flet ((file (name) (namestring (put-file (merge-pathnames name dir) (format nil "~a text" (pathname-name name))))))
      (let ((alpha (file "alpha.txt")) (beta (file "beta.txt")))
        (with-test-daemon (name)
          (multiple-value-bind (one one-runner)
              (attach-test-client name :directory dir :files (list alpha) :width 100 :height 24)
            (true (shows one "alpha text"))
            (multiple-value-bind (two two-runner)
                (attach-test-client name :directory dir :files (list beta) :width 100 :height 24)
              (true (shows two "beta text"))
              (funcall check one two one-runner two-runner))))))))

(defun start-held-job (number then)
  "Start work in the background from the test daemon's client NUMBER that waits
to be let go, THEN called with NIL once it is taken in; the function that lets
it go."
  (let ((go-on (sb-thread:make-semaphore)))
    (do-in-client number (lambda ()
                           (tuatara.defaults::work-later nil "waiting for a test"
                                                         (lambda () (sb-thread:wait-on-semaphore go-on :timeout 60) nil)
                                                         then)))
    (lambda () (sb-thread:signal-semaphore go-on))))

(define-test (daemon buffer-shown-any-way-is-the-clients)
  ;; however a buffer comes to stand in a window of a client's, selected or not, it is that client's from then on
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two one-runner two-runner))
     (flet ((shown-by (name way)
              (make-no-ones-buffer name)
              (is equal '() (buffer-owners name))
              (do-in-client 1 (lambda ()
                                (tuatara.defaults::only-window (tuatara.command:current-window))
                                (funcall way (tuatara.buffer:find-buffer name))
                                nil))
              (true (shows one (format nil "text of ~a" name)) "~a is shown" name)
              (true (owners-become name '(1)) "~a: ~s" name (buffer-owners name))))
       (shown-by "displayed" #'tuatara.command:display-buffer)
       (shown-by "at-the-bottom" (lambda (buffer) (tuatara.command:display-buffer-at buffer :bottom)))
       (shown-by "popped-to" #'tuatara.command:pop-to-buffer)
       (shown-by "beside" (lambda (buffer)
                            (tuatara.command::split-window (tuatara.command:current-window) :below :buffer buffer)))
       (shown-by "put-back" (lambda (buffer)
                              (let* ((window (tuatara.command::split-window (tuatara.command:current-window) :below
                                                                            :buffer buffer))
                                     (state (tuatara.display:window-state window)))
                                (tuatara.display:set-window-buffer
                                 window (tuatara.command:selected-window-buffer) :remember nil)
                                (tuatara.display:set-window-state window state))))
       (shown-by "in-a-new-frame" (lambda (buffer)
                                    (let ((editor (daemon-editor)))
                                      (tuatara.command::select-frame
                                       editor (tuatara.command::add-frame
                                               editor (tuatara.command:editor-frontend editor) buffer))))))
     (do-in-client 2 (lambda () (tuatara.command:display-buffer (tuatara.buffer:find-buffer "displayed")) nil))
     (true (owners-become "displayed" '(1 2)) "shown in another client too, it is both's"))))

(define-test (daemon buffer-made-in-a-client-is-its)
  ;; made in a client's work and not shown, a buffer is that client's; what no client began is every client's
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (do-in-client 1 (lambda ()
                       (tuatara.buffer:make-buffer "made")
                       (tuatara.buffer:make-buffer " hidden")
                       (unless (tuatara.buffer:find-buffer "*Notifications*")
                         (tuatara.buffer:make-buffer "*Notifications*"))
                       nil))
     (is equal '(1) (buffer-owners "made"))
     (is equal '() (buffer-owners " hidden") "one no list shows")
     (is equal '() (buffer-owners "*Notifications*") "one every client is offered")
     ;; the second client's frame is the one worked in as the first one's job is taken in
     (let ((let-go (start-held-job 1 (lambda (result)
                                       (declare (ignore result))
                                       (tuatara.buffer:make-buffer "by-job")))))
       (do-in-client 2 (constantly nil))
       (type-keys two "C-f")
       (funcall let-go)
       (true (owners-become "by-job" '(1)) "~s" (buffer-owners "by-job")))
     (let ((made nil))
       (flet ((tick (editor)
                (declare (ignore editor))
                (unless made
                  (setf made t)
                  (tuatara.buffer:make-buffer "by-tick")
                  (tuatara.defaults::work-later nil "work of a test" (constantly nil)
                                                (lambda (result)
                                                  (declare (ignore result))
                                                  (tuatara.buffer:make-buffer "by-ticks-job"))))
                nil))
         (in-daemon (lambda () (push #'tick tuatara.command:*tick-functions*)))
         (unwind-protect
              (progn (tuatara.command:wake-editor (daemon-editor))
                     (true (owners-become "by-tick" '()) "~s" (buffer-owners "by-tick"))
                     (true (owners-become "by-ticks-job" '()) "~s" (buffer-owners "by-ticks-job")))
           (in-daemon (lambda ()
                        (setf tuatara.command:*tick-functions* (remove #'tick tuatara.command:*tick-functions*)))))))
     ;; a client goes on for what it was shown, not for what was only made in its work, which is not shown in turn
     (call-keeping-clients
      nil
      (lambda ()
        (loop repeat 3
              do (is eq nil (member (shown-in-client 1) '("made" "by-job") :test #'equal))
                 (type-keys one "C-x k RET")
                 (sleep 1/2))
        (is equal '(0 nil) (client-ends one-runner))
        (is equal '(1) (buffer-owners "made")))))))

(define-test (daemon queued-job-goes-on-in-its-client)
  ;; a job that waited its turn begins in the frame it was asked for in, whichever is worked in by then
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one one-runner two-runner))
     (let ((free (list nil)))
       (sb-int:encapsulate 'tuatara.defaults::job-busy-p 'held
                           (lambda (function buffer)
                             (if (equal "alpha.txt" (tuatara.buffer:buffer-name buffer))
                                 (not (car free))
                                 (funcall function buffer))))
       (unwind-protect
            (progn
              (true (do-in-client 1 (lambda ()
                                      (tuatara.defaults::queue-if-busy
                                       (tuatara.buffer:find-buffer "alpha.txt") "work of a test" '()
                                       (lambda () (tuatara.buffer:make-buffer "by-queue"))))))
              (type-keys two "C-f")
              (do-in-client 2 (constantly nil))
              (setf (car free) t)
              (tuatara.command:wake-editor (daemon-editor))
              (true (owners-become "by-queue" '(1)) "~s" (buffer-owners "by-queue")))
         (sb-int:unencapsulate 'tuatara.defaults::job-busy-p 'held))))))

(define-test (daemon work-of-a-client-that-ended)
  ;; what work begun in a client makes once the client ended is in its group, shown in no other client's window,
  ;; what it says being said there; text it decrypts closes, changes kept; the group taken up, it is the taker's
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (flet ((report (name &rest more)
              (start-held-job 1 (lambda (result)
                                  (declare (ignore result))
                                  (tuatara.command:display-buffer
                                   (tuatara.buffer:make-buffer name :text (format nil "text of ~a" name)))
                                  (tuatara.command:message "made ~a" name)
                                  (mapc #'funcall more)))))
       (let* ((shown (report "late-report"))
              (secret (report "late-secret"
                              (lambda ()
                                (tuatara.defaults::note-encrypted (tuatara.buffer:find-buffer "late-secret") '())
                                (tuatara.defaults::note-encrypted
                                 (let ((buffer (tuatara.buffer:make-buffer "late-changed")))
                                   (tuatara.buffer:buffer-insert buffer 0 "changed")
                                   buffer)
                                 '()))))
              (taken (report "taken-up-report"))
              (frames (in-daemon (lambda () (length (tuatara.command:editor-frames (daemon-editor)))))))
         (type-keys one "C-x C-c")
         (is equal '(0 nil) (client-ends one-runner))
         (funcall shown)
         (true (owners-become "late-report" '(1)) "~s" (buffer-owners "late-report"))
         (true (shows two "made late-report") "said where someone is")
         (false (showing-now two "text of late-report") "not shown in another client's window")
         (is equal "beta.txt" (shown-in-client 2))
         (is = (1- frames) (in-daemon (lambda () (length (tuatara.command:editor-frames (daemon-editor))))))
         (funcall secret)
         (true (owners-become "late-changed" '(1)) "changes not saved are kept")
         (true (wait-until (lambda () (eq :none (buffer-owners "late-secret"))) 10) "decrypted text closes")
         (do-in-client 2 (lambda ()
                           (tuatara.defaults::take-up-ended-group
                            (daemon-editor) (tuatara.command:current-client)
                            (find-if #'tuatara.command:client-ended
                                     (tuatara.command:editor-clients (daemon-editor))))
                           nil))
         (true (owners-become "late-report" '(2)) "taken up")
         (funcall taken)
         (true (owners-become "taken-up-report" '(2)) "~s" (buffer-owners "taken-up-report"))
         (true (shows two "text of taken-up-report") "shown to the one that took the group up"))))))

(define-test (daemon previewed-buffers-stay-whose-they-were)
  ;; a list's cursor passing over buffers gathers none for the client; choosing one, or working in it, does
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two one-runner two-runner))
     (make-no-ones-buffer "passed-over")
     (make-no-ones-buffer "passed-beside")
     (setf tuatara-user:*preview-buffers* t)
     (type-keys one "C-x b")
     (type-keys one (format nil "~{~a~^ ~}" (map 'list #'string "passed-over")))
     (true (shows one "text of passed-over") "previewed as it is chosen from")
     ;; the question holds the daemon's editor: the buffer is looked at without waiting for it
     (is equal '() (tuatara.command::buffer-clients (tuatara.buffer:find-buffer "passed-over")))
     (type-keys one "C-g")
     (true (wait-until (lambda () (not (showing-now one "text of passed-over"))) 10))
     (is equal '() (buffer-owners "passed-over") "given up")
     (setf tuatara-user:*preview-buffers* nil)
     (type-keys one "C-x b")
     (type-keys one (typed-name "passed-over"))
     (true (owners-become "passed-over" '(1)) "chosen")
     (do-in-client 1 (lambda ()
                       (tuatara.defaults::side-preview-show
                        (tuatara.defaults::make-side-preview (tuatara.command:current-window))
                        (tuatara.buffer:find-buffer "passed-beside") nil)
                       nil))
     (true (shows one "text of passed-beside") "shown beside")
     (type-keys one "C-f")
     (is equal '() (buffer-owners "passed-beside"))
     (type-keys one "C-x o")
     (true (owners-become "passed-beside" '(1)) "worked in"))))

(defun screen-text (local)
  "The rows of the last frame LOCAL, a client's fake screen, painted."
  (tuatara.frontend.fake:fake-screen-across-rows (tuatara.frontend.fake:fake-screen local)))

(defun first-client-closes (one one-runner)
  "Close client 1 of the test daemon, whose fake screen is ONE and thread
ONE-RUNNER."
  (type-keys one "C-x C-c")
  (is equal '(0 nil) (client-ends one-runner) "~a" (screen-text one)))

(defun text-now (name)
  "The text of the buffer NAME of the test daemon, or NIL, read without waiting
for its editor, which a question may hold."
  (let ((buffer (tuatara.buffer:find-buffer name)))
    (and buffer (tuatara.buffer:buffer-string buffer))))

(define-test (daemon question-of-a-client-that-ended)
  ;; what a closed client's work asks is given up at once, told where someone is, in *Messages* and in the ended
  ;; group, and holds no other client up; nothing of a question asked with a secret at hand is told
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let ((answers '()))
       (flet ((asks (question)
                (start-held-job 1 (lambda (result)
                                    (declare (ignore result))
                                    (push :unanswered answers)
                                    (setf (first answers) (funcall question)))))
              (told (words)
                (true (wait-until (lambda () (search words (or (text-now "*Not done for client 1*") ""))) 10)
                      "~a" words)
                (true (search words (text-now "*Messages*")) "~a in *Messages*" words)))
         (let ((yes-or-no (asks (lambda () (tuatara.command:yes-or-no-p* "Write over kea.txt?"))))
               (password (asks (lambda ()
                                 (let ((tuatara.runtime:*secret-at-hand* t))
                                   (tuatara.command:read-password "Password for tui.zip: " :fresh t)))))
               (said (asks (lambda ()
                             (tuatara.defaults::undone-said ("Not signed: ~a" "weka.txt")
                               (tuatara.command:y-or-n-p* "Take away the blanks?")))))
               (handed-on (asks (lambda ()
                                  (tuatara.command:defer-action
                                      (lambda ()
                                        (push :unanswered answers)
                                        (setf (first answers) (tuatara.command:yes-or-no-p* "Trust kiwi?"))))
                                  :handed-on)))
               (taken-up (asks (lambda () (tuatara.command:yes-or-no-p* "Keep moa.txt?")))))
           (first-client-closes one one-runner)
           (funcall yes-or-no)
           (told "Given up, as client 1 has closed: Write over kea.txt?")
           (true (shows two "Given up, as client 1 has closed") "said where someone is")
           (is equal '(1) (buffer-owners "*Not done for client 1*"))
           (type-keys two "i x")
           (true (shows two "xbeta text") "the other client types on in its file: ~a" (screen-text two))
           (funcall password)
           (true (wait-until (lambda () (= 2 (length answers))) 10))
           (in-daemon (constantly nil))
           (false (search "tui.zip" (text-now "*Not done for client 1*")))
           (false (search "tui.zip" (text-now "*Messages*")))
           (funcall said)
           (told "Not signed: weka.txt")
           (funcall handed-on)
           (told "Trust kiwi?")
           (is equal '(:unanswered :handed-on nil :unanswered :unanswered) answers)
           (false (showing-now two "yes or no") "asked of nobody else")
           (is = 1 (in-daemon (lambda () (length (tuatara.command:editor-frames (daemon-editor))))))
           ;; whoever took the group up is asked
           (do-in-client 2 (lambda ()
                             (tuatara.defaults::take-up-ended-group
                              (daemon-editor) (tuatara.command:current-client)
                              (find-if #'tuatara.command:client-ended
                                       (tuatara.command:editor-clients (daemon-editor))))
                             nil))
           (funcall taken-up)
           (true (shows two "Keep moa.txt?") "asked of the one that took the group up")
           (type-keys two "y e s RET")
           (true (wait-until (lambda () (eq t (first answers))) 10))))))))

(define-test (daemon work-put-off-stays-its-clients)
  ;; what is handed on by a client's work, or called later from a tick function, is done where it was asked for, and
  ;; once its client has closed opens in no other client's window, text it decrypts closed
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let ((answered '()) (server (tuatara.lsp::make-lsp-server "kea" '("true") "/tmp/" 'python nil nil))
           (tick nil))
       (labels ((show (name)
                  (tuatara.command:display-buffer
                   (tuatara.buffer:make-buffer name :text (format nil "text of ~a" name))))
                (ask (name)
                  ;; an answer of a server that shows a buffer, as help does
                  (do-in-client 1 (lambda ()
                                    (tuatara.lsp::lsp-request server "tuatara/test" nil
                                                              (lambda (result error)
                                                                (declare (ignore result error))
                                                                (push name answered)
                                                                (show name)))
                                    nil)))
                (answer ()
                  ;; as LSP-TICK takes answers in, client 2 the one worked in
                  (setf tick (lambda (editor)
                               (declare (ignore editor))
                               (setf tuatara.command:*tick-functions*
                                     (remove tick tuatara.command:*tick-functions*))
                               (loop for id being the hash-keys of (tuatara.lsp::lsp-server-waiting server)
                                       using (hash-value then)
                                     do (remhash id (tuatara.lsp::lsp-server-waiting server))
                                        (funcall then nil nil))
                               nil))
                  (do-in-client 2 (lambda () (push tick tuatara.command:*tick-functions*) nil))
                  (type-keys two "C-f")))
         (sb-int:encapsulate 'tuatara.lsp::lsp-send-request 'taken
                             (lambda (function server method params register)
                               (declare (ignore function server method params))
                               (funcall register 1)
                               (values 1 t)))
         (unwind-protect
              (let ((report (start-held-job 1 (lambda (result)
                                                (declare (ignore result))
                                                (tuatara.command:defer-action
                                                    (lambda ()
                                                      (show "late-help")
                                                      (tuatara.defaults::note-encrypted
                                                       (show-hidden "late-clear") '())))))))
                (ask "help-for-one")
                (answer)
                (true (shows one "text of help-for-one") "shown where it was asked for")
                (is equal '(1) (buffer-owners "help-for-one"))
                (false (showing-now two "text of help-for-one"))
                (ask "help-too-late")
                (first-client-closes one one-runner)
                (answer)
                (true (owners-become "help-too-late" '(1)) "~s" (buffer-owners "help-too-late"))
                (funcall report)
                (true (owners-become "late-help" '(1)) "~s" (buffer-owners "late-help"))
                (true (wait-until (lambda () (eq :none (buffer-owners "late-clear"))) 10) "decrypted text closes")
                (is equal "beta.txt" (shown-in-client 2))
                (is equal '("help-too-late" "help-for-one") answered))
           (sb-int:unencapsulate 'tuatara.lsp::lsp-send-request 'taken)))))))

(defun show-hidden (name)
  "A new buffer NAME, shown in no window."
  (tuatara.buffer:make-buffer name :text "clear"))

(define-test (daemon found-and-fetched-where-it-was-asked-for)
  ;; a note looked for in the background is acted on, and a package's fetch that waited for another begun, in the
  ;; client that asked, though another is worked in when its turn comes
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one one-runner two-runner))
     (let ((places '()))
       (flet ((note-place (what)
                (push (list what (tuatara.command:client-number (tuatara.command:current-client))) places)))
         (type-keys two "C-f")
         (true (shows two "beta text"))
         (with-test-directory (dir)
           (put-file (merge-pathnames "kea.org" dir) "* Kea")
           (with-global (tuatara-user:*formatted-file-directory* (namestring dir))
             (do-in-client 1 (lambda ()
                               (tuatara.defaults::org-search-notes
                                "kea" (lambda (path) (search "kea.org" path))
                                (lambda (path) (declare (ignore path)) (note-place :found)))
                               nil))
             (true (wait-until (lambda () places) 10))))
         (do-in-client 1 (lambda ()
                           (tuatara.packages::fetch-when-let-go "kea-package" (lambda () (note-place :fetched)))
                           nil))
         ;; as LET-PACKAGE-GO begins it
         (do-in-client 2 (lambda ()
                           (funcall (cdr (pop tuatara.packages::*package-fetches-waiting*)))
                           nil))
         (is equal '((:fetched 1) (:found 1)) places))))))

(define-test (daemon compile-ends-where-it-was-asked-for)
  ;; the end of a compile is said, and what waited for it begun, in the frame the compile was asked for in, though its
  ;; last output is put in by a tick function while another client is worked in
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one-runner two-runner))
     (let ((began nil) (held nil))
       ;; there is output left as the job is taken in, however quick it was
       (sb-int:encapsulate 'tuatara.compile::take-in-output 'held
                           (lambda (function job)
                             (let ((took (funcall function job)))
                               (if (and (tuatara.compile::compile-job-ending job) (not (shiftf held t))) t took))))
       (unwind-protect
            (progn
              (do-in-client 1 (lambda ()
                                (let ((buffer (tuatara.buffer:make-buffer "*compiled*")))
                                  (tuatara.command:show-buffer buffer)
                                  (tuatara.compile::start-compile-now buffer "sleep 1; echo done" #p"/tmp/")
                                  (setf (tuatara.compile::compile-job-then (tuatara.compile::compile-under-way buffer))
                                        (lambda ()
                                          (setf began (tuatara.command:client-number
                                                       (tuatara.command:current-client))))))
                                nil))
              (type-keys two "C-f")
              (true (wait-until (lambda () began) 20))
              (true held)
              (is eql 1 began)
              (true (shows one "Compile finished") "said where it was asked for")
              (false (showing-now two "Compile finished")))
         (sb-int:unencapsulate 'tuatara.compile::take-in-output 'held))))))

(define-test (daemon block-decrypted-after-its-client-closed)
  ;; nothing is put in the buffer once nobody is there to read it: the block stays encrypted, changes made elsewhere
  ;; in the text stay; and a buffer kept for its changes is said to be so once
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let ((decrypt nil) (outputs '()) (from tuatara-user:*gpg-passphrase-from*)
           (block-text (format nil "-----BEGIN PGP MESSAGE-----~%~%hQ==~%-----END PGP MESSAGE-----~%")))
       (sb-int:encapsulate 'tuatara.defaults::run-gpg-work 'held
                           (lambda (function words arguments then &rest more)
                             (declare (ignore function words arguments more))
                             (setf decrypt (start-held-work
                                            (lambda ()
                                              (let ((output (octets-of "clear words")))
                                                (push output outputs)
                                                (funcall then output
                                                         '("BEGIN_DECRYPTION" "PLAINTEXT" "DECRYPTION_OKAY" "GOODMDC"
                                                           "END_DECRYPTION")
                                                         t "")))))))
       (unwind-protect
            (progn
              (setf tuatara-user:*gpg-passphrase-from* :agent)
              (do-in-client 1 (lambda ()
                                (let ((buffer (tuatara.buffer:make-buffer "letter" :text block-text)))
                                  (tuatara.command:show-buffer buffer)
                                  (tuatara.buffer:buffer-insert buffer 0 (format nil "a line not saved~%"))
                                  (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer))
                                  (tuatara.defaults::gpg-decrypt-region))
                                nil))
              (true (wait-until (lambda () decrypt) 20) "~a" (screen-text one))
              (first-client-closes one one-runner)
              (when decrypt (funcall decrypt))
              (true (shows two "Not decrypted: the client that asked has closed") "~a" (screen-text two))
              (is equal (format nil "a line not saved~%~a" block-text) (text-now "letter"))
              (true (and outputs (every (lambda (output) (every #'zerop output)) outputs)) "the clear text is wiped")
              (is equal '(1) (buffer-owners "letter")))
         (setf tuatara-user:*gpg-passphrase-from* from)
         (sb-int:unencapsulate 'tuatara.defaults::run-gpg-work 'held))))))

(defun start-held-work (then)
  "Start work in the background from the frame worked in that waits to be let
go, THEN called once it is taken in; the function that lets it go."
  (let ((go-on (sb-thread:make-semaphore)))
    (tuatara.defaults::work-later nil "waiting for a test"
                                  (lambda () (sb-thread:wait-on-semaphore go-on :timeout 60) nil)
                                  (lambda (result) (declare (ignore result)) (funcall then)))
    (lambda () (sb-thread:signal-semaphore go-on))))

(define-test (daemon work-beside-a-tick-functions-question)
  ;; while a question asked from a tick function waits in one client, what another client makes is its own
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two one-runner two-runner))
     (let* ((asked nil) (tick nil) (first-client (remote-client-numbered 1)) (second-client (remote-client-numbered 2))
            (beside (in-daemon (lambda ()
                                 (first (tuatara.command:client-frames (daemon-editor) second-client))))))
       (setf tick (lambda (editor)
                    (setf tuatara.command:*tick-functions* (remove tick tuatara.command:*tick-functions*))
                    (tuatara.command:call-in-frame
                     editor (first (tuatara.command:client-frames editor first-client))
                     (lambda () (setf asked t) (tuatara.command:y-or-n-p* "A tick asks?")))
                    nil))
       (do-in-client 1 (lambda () (push tick tuatara.command:*tick-functions*) nil))
       (type-keys one "C-f")
       (true (wait-until (lambda () asked) 10))
       (true (shows one "A tick asks?"))
       (unwind-protect
            (progn
              ;; the question holds the daemon's editor: work for the other frame is handed on without waiting for it
              (tuatara.command::defer-event (daemon-editor)
                                            (lambda () (tuatara.buffer:make-buffer "made-meanwhile"))
                                            beside)
              (tuatara.command:wake-editor (daemon-editor))
              (true (wait-until (lambda () (tuatara.buffer:find-buffer "made-meanwhile")) 10))
              (is equal (list second-client)
                  (tuatara.command::buffer-clients (tuatara.buffer:find-buffer "made-meanwhile"))))
         (type-keys one "n"))))))

(define-test (daemon previewed-buffer-displayed-is-the-clients)
  ;; a buffer a list's preview shows already is the client's once a command displays it
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two one-runner two-runner))
     (dolist (way (list #'tuatara.command:display-buffer
                        (lambda (buffer) (tuatara.command:display-buffer-at buffer :bottom))))
       (let ((name (format nil "previewed-~d" (random 1000000))))
         (make-no-ones-buffer name)
         (do-in-client 1 (lambda ()
                           (tuatara.defaults::only-window (tuatara.command:current-window))
                           (tuatara.defaults::side-preview-show
                            (tuatara.defaults::make-side-preview (tuatara.command:current-window))
                            (tuatara.buffer:find-buffer name) nil)
                           nil))
         (true (shows one (format nil "text of ~a" name)))
         (is equal '() (buffer-owners name))
         (do-in-client 1 (lambda () (funcall way (tuatara.buffer:find-buffer name)) nil))
         (true (owners-become name '(1)) "~s" (buffer-owners name)))))))

(define-test (daemon buffer-not-shown-yet-taken-up)
  ;; a buffer made and never shown is still not shown yet for the client that takes the group up
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two two-runner))
     (do-in-client 1 (lambda () (tuatara.buffer:make-buffer "never-shown" :text "text") nil))
     (flet ((shown-p (number)
              (let ((client (remote-client-numbered number)))
                (in-daemon (lambda ()
                             (tuatara.command:client-shown-buffer-p
                              client (tuatara.buffer:find-buffer "never-shown")))))))
       (false (shown-p 1))
       (first-client-closes one one-runner)
       (do-in-client 2 (lambda ()
                         (tuatara.defaults::take-up-ended-group
                          (daemon-editor) (tuatara.command:current-client)
                          (find-if #'tuatara.command:client-ended
                                   (tuatara.command:editor-clients (daemon-editor))))
                         nil))
       (true (owners-become "never-shown" '(2)))
       (false (shown-p 2) "not shown to the taker either")
       (do-in-client 2 (lambda ()
                         (tuatara.command:show-buffer (tuatara.buffer:find-buffer "never-shown")) nil))
       (true (wait-until (lambda () (shown-p 2)) 10))))))

(define-test (daemon choice-given-up-leaves-the-order-of-buffers)
  ;; buffers a choice with previews passed over keep their place in the order of use when it is given up
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two one-runner two-runner))
     (make-no-ones-buffer "passed-by")
     (do-in-client 1 (lambda () (tuatara.command:show-buffer (tuatara.buffer:make-buffer "used-last")) nil))
     (flet ((order () (do-in-client 1 (lambda ()
                                        (mapcar #'tuatara.buffer:buffer-name tuatara.command:*buffer-order*)))))
       ;; the order is noted as a key's command ends
       (type-keys one "C-f")
       (true (wait-until (lambda () (equal "used-last" (first (order)))) 10))
       (let ((before (order)))
         (setf tuatara-user:*preview-buffers* t)
         (unwind-protect
              (progn (type-keys one "C-x b")
                     (type-keys one (format nil "~{~a~^ ~}" (map 'list #'string "passed-by")))
                     (true (shows one "text of passed-by"))
                     (type-keys one "C-g")
                     (true (wait-until (lambda () (not (showing-now one "text of passed-by"))) 10))
                     (is equal before (order)))
           (setf tuatara-user:*preview-buffers* nil)))))))

;;; What a thread's work is part of, and what is told of a question nobody can answer

(defun worked-for-now ()
  "The number of the client that what is done here is for, or :NO-ONE."
  (let ((client (tuatara.command::client-worked-for)))
    (if client (tuatara.command:client-number client) :no-one)))

(defun deferred-in-client (number function)
  "Have FUNCTION called in the first frame of the test daemon's client NUMBER, as
DO-IN-CLIENT does, without waiting for it: it may ask a question. Returns a
function that does so again with another function, for use while one waits."
  (let ((frame (in-daemon (lambda ()
                            (first (tuatara.command:client-frames
                                    (daemon-editor)
                                    (find number (tuatara.command:editor-clients (daemon-editor))
                                          :key #'tuatara.command:client-number :from-end t)))))))
    (flet ((hand-over (function)
             (tuatara.command::defer-event (daemon-editor) function frame)
             (tuatara.command:wake-editor (daemon-editor))))
      (hand-over function)
      #'hand-over)))

(defun work-in-client (number local)
  "Type a key in client NUMBER of the test daemon, whose fake screen is LOCAL, and
wait until its frame is the one worked in."
  (type-keys local "C-f")
  (true (wait-until (lambda ()
                      (eql number (in-daemon (lambda ()
                                               (tuatara.command:client-number
                                                (tuatara.command:current-client (daemon-editor)))))))
                    10)))

(defun not-done-for (number)
  "The log of what the work of the test daemon's client NUMBER left undone, or \"\"."
  (or (text-now (format nil "*Not done for client ~d*" number)) ""))

(defun times-in (words text)
  "How many times WORDS stand in TEXT."
  (loop for at = (search words text) then (search words text :start2 (1+ at))
        while at count t))

(define-test (daemon threads-carry-the-work-they-are-made-in)
  ;; a thread made in a client's work is part of that work, as are one made by it, tasks handed to the pool and Lisp
  ;; evaluated; one made in no client's work, or kept for all work, is no client's
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one-runner two-runner))
     (flet ((on-thread (function &rest keys)
              (sb-thread:join-thread (apply #'tuatara.runtime:make-guarded-thread function keys) :default :failed))
            (both-tasks ()
              ;; each waits for the other, so that one of them runs on a worker of the pool
              (let* ((here (sb-thread:make-semaphore)) (there (sb-thread:make-semaphore)))
                (flet ((task (mine other)
                         (lambda ()
                           (sb-thread:signal-semaphore other)
                           (sb-thread:wait-on-semaphore mine :timeout 10)
                           (worked-for-now))))
                  (tuatara.runtime:run-tasks (vector (task here there) (task there here)) :parallelism 2)))))
       (is equal '(1 1 (1 1) 1 :no-one :no-one)
           (do-in-client 1 (lambda ()
                             (list (on-thread #'worked-for-now)
                                   (on-thread (lambda () (on-thread #'worked-for-now)))
                                   (coerce (on-thread #'both-tasks) 'list)
                                   (first (tuatara.defaults::evaluation-values
                                           (tuatara.defaults::run-evaluation
                                            '((worked-for-now)) (tuatara.command:current-buffer) :typed t)))
                                   (on-thread #'worked-for-now :kept t)
                                   (tuatara.command::call-for-frame (daemon-editor) nil
                                                                    (lambda () (on-thread #'worked-for-now))
                                                                    :of-no-one t)))))
       ;; what such a thread says is said where it was made, whoever is worked in
       (let ((go-on (sb-thread:make-semaphore)))
         (do-in-client 1 (lambda ()
                           (tuatara.runtime:make-guarded-thread
                            (lambda ()
                              (sb-thread:wait-on-semaphore go-on :timeout 60)
                              (tuatara.command:message "kea looked at")))
                           nil))
         (work-in-client 2 two)
         (sb-thread:signal-semaphore go-on)
         (true (shows one "kea looked at") "~a" (screen-text one)))))))

(define-test (daemon forgetting-is-asked-where-it-was-begun)
  ;; what is looked at on a thread is asked about in the client that asked for it, though another is worked in; once
  ;; that client has closed nobody else is asked, and nothing is deleted
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let ((gone '()))
       (flet ((forget (name)
                (let ((go-on (sb-thread:make-semaphore)))
                  (do-in-client 1 (lambda ()
                                    (tuatara.defaults::forget-kept
                                     name
                                     (lambda ()
                                       (sb-thread:wait-on-semaphore go-on :timeout 60)
                                       (list (tuatara.defaults::make-kept-thing
                                              "Made up" name 10 :forget (lambda () (push name gone) t)))))
                                    nil))
                  (work-in-client 2 two)
                  (lambda () (sb-thread:signal-semaphore go-on)))))
         (unwind-protect
              (progn
                (funcall (forget "the weka list"))
                (true (shows one "Forget the weka list") "asked where it was begun: ~a" (screen-text one))
                (false (showing-now two "Forget the weka list") "and not in the other: ~a" (screen-text two))
                (type-keys one "y e s RET")
                (true (wait-until (lambda () (equal '("the weka list") gone)) 10) "~s" gone)
                (let ((look (forget "the kiwi list")))
                  (first-client-closes one one-runner)
                  (funcall look))
                (true (wait-until (lambda () (search "Forget the kiwi list" (not-done-for 1))) 10)
                      "~a" (screen-text two))
                (type-keys two "i x")
                (true (shows two "bexta text") "the other types on: ~a" (screen-text two))
                (is equal '("the weka list") gone))
           ;; a question that came up in the wrong client is answered, or the daemon would not end
           (type-keys two "C-g")))))))

(define-test (daemon given-up-question-told-once-and-no-secret)
  ;; a question given up as nobody is there is told once, however it is asked; one asked with a secret at hand, and
  ;; what is said with one, are told nowhere
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let* ((ways (list (cons "one" (lambda (words) (tuatara.command:y-or-n-p* words)))
                        (cons "choice" (lambda (words)
                                         (tuatara.command:read-key-choice words '(("j" . "one") ("k" . "two")))))
                        (cons "typed" (lambda (words) (tuatara.command:yes-or-no-p* words)))
                        (cons "said" (lambda (words)
                                       (tuatara.defaults::undone-said ("~a" words)
                                         (tuatara.command:yes-or-no-p* "Something else?"))))))
            (late (do-in-client
                   1 (lambda ()
                       (loop for (name . way) in ways
                             append (loop for secret in '(nil t)
                                          collect (let ((words (format nil "~:[plain~;hidden~] ~a kea?" secret name))
                                                        (secret secret) (way way))
                                                    (list secret words
                                                          (tuatara.command:carrying-work
                                                           (lambda ()
                                                             (let ((tuatara.runtime:*secret-at-hand* secret))
                                                               (funcall way words))))))))))))
       (first-client-closes one one-runner)
       (loop for (secret words asks) in late
             for told from 1
             do (do-in-client 2 (lambda () (funcall asks) nil))
                (is = told (times-in "Given up, as client 1" (not-done-for 1)) "~a: ~a" words (not-done-for 1))
                (cond (secret
                       (false (search words (not-done-for 1)) words)
                       ;; nor that there was a question that is not told
                       (false (search "NIL" (not-done-for 1)) "~a" (not-done-for 1))
                       (false (search words (text-now "*Messages*")) words)
                       (do-in-client 2 (constantly nil))
                       (false (showing-now two words) "~a" (screen-text two)))
                      (t
                       (is = 1 (times-in words (not-done-for 1)) "~a: ~a" words (not-done-for 1))
                       (true (shows two words) "~a" (screen-text two))
                       (is = 1 (times-in words (screen-text two)) "~a" (screen-text two)))))))))

(define-test (daemon given-up-question-tells-no-marked-secret)
  ;; a question given up as nobody is there, and what the work says of it, are told without the text of a variable marked
  ;; secret: in the log of the client that has gone, in *Messages* and in the frame of the other client
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let* ((secret "ruru by the old gate")
            (late (do-in-client
                   1 (lambda ()
                       (list (tuatara.command:carrying-work
                              (lambda () (tuatara.command:yes-or-no-p* (format nil "Asked: ~a?" secret))))
                             (tuatara.command:carrying-work
                              (lambda ()
                                (tuatara.defaults::undone-said ("Said: ~a" secret)
                                  (tuatara.command:yes-or-no-p* "Something else?"))))
                             (tuatara.command:carrying-work
                              (lambda ()
                                (handler-case (tuatara.command:yes-or-no-p* "A third?")
                                  (tuatara.runtime:quit (quit)
                                    (tuatara.runtime:quit-saying quit (format nil "Left: ~a" secret)))))))))))
       (first-client-closes one one-runner)
       (loop for asks in late
             for told in '("Asked: (secret)" "Said: (secret)" "Left: (secret)")
             do (do-in-client 2 (lambda ()
                                  (let ((*shown-probe* secret)
                                        (tuatara.runtime::*secret-variables* '(*shown-probe*)))
                                    (funcall asks))
                                  nil))
                (true (search told (not-done-for 1)) "~a: ~a" told (not-done-for 1))
                (true (shows two told) "~a" (screen-text two)))
       (false (search secret (not-done-for 1)) "~a" (not-done-for 1))
       (false (search secret (text-now "*Messages*")))
       (false (showing-now two secret) "~a" (screen-text two))))))

(define-test (daemon work-put-off-is-whose-it-was)
  ;; what is put off is the work of the client it was put off in, of nobody where it was nobody's, and waits while a
  ;; question is open in that client; so do jobs, and what waits for one to end
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one-runner two-runner))
     (let ((done '()) (let-go nil) (carried nil))
       (labels ((note (what) (push (list what (worked-for-now)) done))
                (noted (what) (find what done :key #'first))
                (noter (what) (lambda (&rest ignored) (declare (ignore ignored)) (note what)))
                (kept-thread-hands-on ()
                  (sb-thread:join-thread
                   (tuatara.runtime:make-guarded-thread (lambda () (tuatara.command:carrying-work (noter :kept)))
                                                        :kept t))))
         (setf carried (do-in-client 1 (lambda ()
                                         (list (tuatara.command:carrying-work (noter :one))
                                               (kept-thread-hands-on)
                                               (tuatara.command::call-for-frame
                                                (daemon-editor) nil
                                                (lambda ()
                                                  (setf let-go (start-held-work (noter :job-of-no-one)))
                                                  (tuatara.command:carrying-work (noter :no-ones)))
                                                :of-no-one t)))))
         (funcall let-go)
         (true (wait-until (lambda () (noted :job-of-no-one)) 10))
         (do-in-client 2 (lambda () (mapc #'funcall carried) nil))
         (is equal '((:one 1) (:kept :no-one) (:no-ones :no-one) (:job-of-no-one :no-one))
             (mapcar #'noted '(:one :kept :no-ones :job-of-no-one)))
         ;; a job's ending, and a language server's work in the background, with the other client worked in
         (let ((lsp (sb-thread:make-semaphore)))
           (do-in-client 1 (lambda ()
                             (setf let-go (start-held-work (constantly nil)))
                             (tuatara.runtime:when-job-taken-in (first (last tuatara.runtime:*jobs*)) (noter :ending))
                             (tuatara.lsp::lsp-in-background
                              (lambda () (sb-thread:wait-on-semaphore lsp :timeout 60) nil) (noter :server))
                             nil))
           (work-in-client 2 two)
           (funcall let-go)
           (sb-thread:signal-semaphore lsp)
           (true (wait-until (lambda () (and (noted :ending) (noted :server))) 10))
           (is equal '((:ending 1) (:server 1)) (mapcar #'noted '(:ending :server))))
         ;; all of it waits for a question open in the client it is for
         (setf done '() let-go (do-in-client 1 (lambda () (start-held-work (noter :job)))))
         (let ((in-two (deferred-in-client 2 (constantly nil))) (reached nil))
           (deferred-in-client 1 (lambda () (note (if (tuatara.command:y-or-n-p* "Wait here?") :yes :no))))
           (unwind-protect
                (progn
                  (true (shows one "Wait here?"))
                  (funcall let-go)
                  (funcall in-two (lambda () (funcall (first carried)) (setf reached t)))
                  (true (wait-until (lambda () reached) 10))
                  (sleep 0.5)
                  (is equal '() done "nothing is done beside the question"))
             (type-keys one "y"))
           (true (wait-until (lambda () (= 3 (length done))) 10) "~s" done)
           (is equal '(:yes 1) (first (last done)) "the question first: ~s" done)
           (is equal '((:job 1) (:one 1)) (mapcar #'noted '(:job :one)))))))))

(define-test (daemon work-of-clients-gone-with-nobody-there)
  ;; with no client left, what closed clients handed on is done all the same, from a job and from a frame as it
  ;; closes, and what it asks given up and kept; a question of nobody's work too, but not while keys answer it
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (let* ((done '()) (of-no-one nil)
            (handing-on (start-held-job 1 (lambda (result)
                                            (declare (ignore result))
                                            (tuatara.command:defer-action
                                                (lambda ()
                                                  (push :from-a-job done)
                                                  (tuatara.command:yes-or-no-p* "Trust kiwi?"))))))
            (on-thread (sb-thread:make-semaphore)))
       (do-in-client 1 (lambda ()
                         (tuatara.runtime:make-guarded-thread
                          (lambda ()
                            (sb-thread:wait-on-semaphore on-thread :timeout 60)
                            (tuatara.command:defer-action (lambda () (push :from-a-thread done)))))
                         (tuatara.command::call-for-frame
                          (daemon-editor) nil
                          (lambda ()
                            (setf of-no-one (start-held-work (lambda ()
                                                               (tuatara.command:y-or-n-p* "Read moa.txt again?")))))
                          :of-no-one t)
                         nil))
       (first-client-closes one one-runner)
       ;; handed on in the frame just before it closes
       (deferred-in-client 2 (lambda ()
                               (tuatara.command:defer-action (lambda () (push :from-the-frame done)))
                               (tuatara.command::end-client (daemon-editor) (tuatara.command:current-client))))
       (is equal '(0 nil) (client-ends two-runner) "~a" (screen-text two))
       (true (wait-until (lambda () (equal '(:from-the-frame) done)) 10) "~s" done)
       (funcall handing-on)
       (true (wait-until (lambda () (search "Trust kiwi?" (not-done-for 1))) 10))
       (sb-thread:signal-semaphore on-thread)
       (true (wait-until (lambda () (equal '(:from-a-thread :from-a-job :from-the-frame) done)) 10) "~s" done)
       (funcall of-no-one)
       (true (wait-until (lambda () (search "Given up, as no client is here: Read moa.txt again?"
                                            (text-now "*Messages*")))
                         10))
       (in-daemon (lambda ()
                    (let ((editor (daemon-editor)))
                      (true (tuatara.command::question-unanswerable-p editor))
                      (setf (tuatara.command:editor-unread editor) (list :a-key))
                      (false (tuatara.command::question-unanswerable-p editor) "a key read ahead answers it")
                      (setf (tuatara.command:editor-unread editor) '()
                            (tuatara.command::editor-keys-playing editor) t)
                      (false (tuatara.command::question-unanswerable-p editor) "keys played answer it")
                      (setf (tuatara.command::editor-keys-playing editor) nil))))))))

(define-test (daemon closed-clients-work-disturbs-no-question)
  ;; what a closed client's work says does not take the place of a question open in another client; its decrypted
  ;; buffer kept for its changes is said to be kept once, however much of its work comes after
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let ((first-work nil) (second-work nil) (did 0) (said (messages-mark))
           (words "A decrypted text has changes not saved: kept"))
       (do-in-client 1 (lambda ()
                         (let ((buffer (show-hidden "clear.txt")))
                           (setf (tuatara.io:buffer-plaintext-p buffer) t)
                           (tuatara.buffer:buffer-insert buffer 0 "changed ")
                           (true (tuatara.buffer:buffer-modified-p buffer)))
                         nil))
       (flet ((says ()
                (start-held-job 1 (lambda (result)
                                    (declare (ignore result))
                                    (tuatara.command:message "weka done")
                                    (incf did)))))
         (setf first-work (says) second-work (says)))
       ;; ended as when its screen goes away, with nothing asked of the changes
       (deferred-in-client 1 (lambda ()
                               (tuatara.command::end-client (daemon-editor) (tuatara.command:current-client))))
       (is equal '(0 nil) (client-ends one-runner) "~a" (screen-text one))
       (funcall first-work)
       (true (wait-until (lambda () (= 1 did)) 10))
       (deferred-in-client 2 (lambda () (tuatara.command:y-or-n-p* "Stay in view?")))
       (unwind-protect
            (progn
              (true (shows two "Stay in view?"))
              (funcall second-work)
              (true (wait-until (lambda () (= 2 did)) 10))
              (sleep 0.3)
              (true (showing-now two "Stay in view?") "~a" (screen-text two)))
         (type-keys two "n"))
       (in-daemon (constantly nil))
       (is = 1 (times-in words (messages-since said)))
       (false (search "clear.txt" (messages-since said)) "its name kept to its client")
       (false (search "client ended [" (messages-since said)) "said once, not counted up")))))

(define-test (daemon lines-written-back-are-their-clients)
  ;; a file opened to write lines found back into it, and left unsaved, is the client's whose list it was, though
  ;; another is worked in; while a question waits in that client it is not written
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one-runner two-runner))
     (with-test-directory (dir)
       (let ((path (tuatara.io:native (put-file (merge-pathnames "gull.txt" dir) (format nil "kiwi~%")))) (job nil))
         (flet ((hand-over ()
                  (setf (tuatara.defaults::write-back-job-request job) (list path path '()))
                  (tuatara.command:wake-editor (daemon-editor)))
                (made (function)
                  (sb-int:encapsulate 'tuatara.defaults::write-back-file 'made
                                      (lambda (original &rest arguments)
                                        (declare (ignore original arguments))
                                        (funcall function)))))
           (unwind-protect
                (progn
                  (setf job (do-in-client 1 (lambda ()
                                              (tuatara.runtime:start-job-thread
                                               (tuatara.defaults::make-write-back-job nil '())
                                               (lambda (job)
                                                 (declare (ignore job))
                                                 (loop until (tuatara.runtime:job-check-stop) do (sleep 0.05)))
                                               :name "writing for a test"))))
                  (work-in-client 2 two)
                  (made (lambda () (tuatara.io:visit-file path)))
                  (hand-over)
                  (true (owners-become "gull.txt" '(1)) "~s" (buffer-owners "gull.txt"))
                  (let ((written nil))
                    (made (lambda () (setf written t)))
                    (deferred-in-client 1 (lambda () (tuatara.command:y-or-n-p* "Wait here?")))
                    (unwind-protect
                         (progn (true (shows one "Wait here?"))
                                (hand-over)
                                (sleep 0.5)
                                (false written))
                      (type-keys one "n"))
                    (true (wait-until (lambda () written) 10))))
             (sb-int:unencapsulate 'tuatara.defaults::write-back-file 'made)
             (when job (tuatara.runtime:job-stop job)))))))))

(define-test (daemon chosen-in-a-client-goes-on-there)
  ;; a compile that waits for the one running to stop, and the change a server makes for a command chosen, are the
  ;; client's that asked, though the compile stopped is another's and another is worked in
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one two one-runner two-runner))
     (let ((begun '()) (changed nil) (server (tuatara.lsp::make-lsp-server "kea" '("true") "/tmp/" 'python nil nil)))
       (sb-int:encapsulate 'tuatara.compile::start-compile-now 'noted
                           (lambda (function &rest arguments)
                             (push (worked-for-now) begun)
                             (apply function arguments)))
       (sb-int:encapsulate 'tuatara.compile::y-or-n-p* 'yes (constantly t))
       (sb-int:encapsulate 'tuatara.lsp::lsp-apply-workspace-edit 'noted
                           (lambda (function &rest arguments)
                             (declare (ignore function arguments))
                             (setf changed (worked-for-now))
                             1))
       (unwind-protect
            (progn
              (do-in-client 1 (lambda () (tuatara.compile::start-compile "sleep 30" #p"/tmp/") nil))
              (do-in-client 2 (lambda () (tuatara.compile::start-compile "true" #p"/tmp/") nil))
              (true (wait-until (lambda () (rest begun)) 20))
              (is equal '(2 1) begun)
              (do-in-client 1 (lambda ()
                                (setf (gethash 1 (tuatara.lsp::lsp-server-waiting server)) (constantly nil))
                                (push (cons 1 (tuatara.command:carrying-work #'funcall))
                                      (tuatara.lsp::lsp-server-acting server))
                                nil))
              (do-in-client 2 (lambda ()
                                (let ((tuatara.lsp::*lsp-answer* (constantly nil)))
                                  (funcall (gethash "workspace/applyEdit" tuatara.lsp::*lsp-request-functions*)
                                           server (tuatara.text:json-object "edit" (tuatara.text:json-object))))
                                nil))
              (true (wait-until (lambda () changed) 10))
              (is eql 1 changed))
         (sb-int:unencapsulate 'tuatara.compile::start-compile-now 'noted)
         (sb-int:unencapsulate 'tuatara.compile::y-or-n-p* 'yes)
         (sb-int:unencapsulate 'tuatara.lsp::lsp-apply-workspace-edit 'noted))))))

(defun call-while-busy (function &key (then (constantly nil)))
  "Call FUNCTION, of none, while a command in the test daemon's client 1 keeps its
editor busy, and give what it gives. The command then calls THEN, of none, and
the editor goes on."
  (let ((held (sb-thread:make-semaphore)) (go-on (sb-thread:make-semaphore)))
    (deferred-in-client 1 (lambda ()
                            (sb-thread:signal-semaphore held)
                            (sb-thread:wait-on-semaphore go-on :timeout 30)
                            (funcall then)))
    (true (sb-thread:wait-on-semaphore held :timeout 10))
    (unwind-protect (funcall function)
      (sb-thread:signal-semaphore go-on))))

(defun keys-before-a-frame (name dir file typed &rest events)
  "A client of the daemon NAME, in DIR on FILE, whose EVENTS come while the
editor is held up and the client has no frame yet; the editor is let go on once
TYPED of them are there or, when TYPED is a function, once it has been called with
the thread running the client and the client. Returns what ATTACH-TEST-CLIENT does."
  (let ((daemon (in-daemon (lambda () tuatara.defaults::*daemon*))))
    (call-while-busy
     (lambda ()
       (multiple-value-bind (local runner client)
           (attach-test-client name :directory dir :files (list file) :width 100 :height 24)
         (apply #'type-at local events)
         (if (functionp typed)
             (funcall typed runner client)
             (true (wait-until (lambda ()
                                 (let ((arrived (first (tuatara.defaults::daemon-arrived daemon))))
                                   (and arrived (>= (tuatara.frontend::remote-received arrived) typed))))
                               10)))
         (values local runner client))))))

(define-test (daemon keys-typed-before-a-client-has-its-frame)
  ;; what comes from a client the daemon has not yet given a frame waits for that frame; a client that goes first
  ;; takes it along, and closes no other's frame
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (beta (namestring (put-file (merge-pathnames "beta.txt" dir) "beta text")))
          (keys (loop for character across "ixy"
                      collect (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key character)))))
      (with-test-daemon (name)
        (multiple-value-bind (one one-runner) (attach-test-client name :directory dir :files (list alpha))
          (true (shows one "alpha text"))
          (multiple-value-bind (two two-runner)
              (apply #'keys-before-a-frame name dir beta 4
                     (tuatara.frontend:make-event :resize :width 90 :height 20) keys)
            (true (shows two "xybeta text"))
            (is equal "alpha text" (string-right-trim '(#\Newline) (text-now "alpha.txt")))
            (is equal '(70 90) (in-daemon (lambda ()
                                            (mapcar #'tuatara.command::frame-width
                                                    (tuatara.command:editor-frames (daemon-editor))))))
            (multiple-value-bind (three three-runner)
                (apply #'keys-before-a-frame name dir beta
                       (lambda (runner client)
                         (declare (ignore client))
                         (false (eq :late (client-ends runner))))
                       (append keys (list (tuatara.frontend:make-event :quit))))
              (declare (ignore three))
              (false (eq :late (client-ends three-runner)))
              (true (wait-until (lambda ()
                                  (= 2 (in-daemon (lambda ()
                                                    (length (tuatara.command:editor-frames (daemon-editor)))))))
                                10))
              (is equal "alpha text" (string-right-trim '(#\Newline) (text-now "alpha.txt")))
              (is equal "xybeta text" (string-right-trim '(#\Newline) (text-now "beta.txt")))
              (is eq :late (client-ends one-runner 1/10))
              (is eq :late (client-ends two-runner 1/10)))))))))

(define-test (daemon clients-without-a-frame-let-go)
  ;; while the editor is too busy to give a client its frame, one that goes, however much it sent first, is let go with
  ;; its socket and threads, and one that stays, sending more than is read ahead, is told and let go in the end; the
  ;; editor then goes on as before
  (with-test-directory (dir)
    (let ((alpha (namestring (put-file (merge-pathnames "alpha.txt" dir) "alpha text")))
          (seconds tuatara.frontend:*frame-seconds*)
          (keys (make-list 2500 :initial-element (tuatara.frontend:make-event
                                                  :key :key (tuatara.frontend:make-key #\x))))
          (remotes '()))
      (with-test-daemon (name)
        (multiple-value-bind (one one-runner) (attach-test-client name :directory dir :files (list alpha))
          (true (shows one "alpha text"))
          (let ((daemon (in-daemon (lambda () tuatara.defaults::*daemon*))))
            (flet ((arrived () (first (tuatara.defaults::daemon-arrived daemon)))
                   (all-gone ()
                     (true (wait-until (lambda () (null (tuatara.defaults::daemon-arrived daemon))) 10))
                     (dolist (remote remotes)
                       (true (wait-until (lambda () (tuatara.frontend::remote-closed remote)) 10) "its socket")
                       (false (sb-thread:thread-alive-p (tuatara.frontend::remote-reader remote)))
                       (false (sb-thread:thread-alive-p (tuatara.frontend::remote-writer remote)))
                       (true (<= (length (tuatara.frontend::remote-early remote)) 1)))))
              (unwind-protect
                   (progn
                     (apply #'keys-before-a-frame name dir alpha
                            (lambda (runner client)
                              (true (wait-until #'arrived 10))
                              (push (arrived) remotes)
                              (true (wait-until (lambda ()
                                                  (> (tuatara.frontend::remote-received (first remotes))
                                                     tuatara.frontend::+most-waiting-events+))
                                                10))
                              ;; as when the program is killed
                              (tuatara.io:shut-socket (tuatara.frontend::remote-client-fd client))
                              (false (eq :late (client-ends runner)))
                              (all-gone))
                            keys)
                     (setf tuatara.frontend:*frame-seconds* 2)
                     (apply #'keys-before-a-frame name dir alpha
                            (lambda (runner client)
                              (declare (ignore client))
                              (true (wait-until #'arrived 10))
                              (push (arrived) remotes)
                              ;; one that waits counts among the most there may be
                              (let ((most tuatara.defaults::*most-clients*))
                                (unwind-protect
                                     (let ((ended (progn (setf tuatara.defaults::*most-clients* 2)
                                                         (client-ends
                                                          (nth-value 1 (attach-test-client name :directory dir))))))
                                       (true (search "2 clients already" (and (consp ended) (second ended)))
                                             "~s" ended))
                                  (setf tuatara.defaults::*most-clients* most)))
                              (let ((ended (client-ends runner)))
                                (is eql 1 (and (consp ended) (first ended)))
                                (true (search "busy" (and (consp ended) (second ended))) "~s" ended))
                              (all-gone))
                            keys))
                (setf tuatara.frontend:*frame-seconds* seconds))
              (is = 2 (length remotes))
              (is = 1 (in-daemon (lambda () (length (tuatara.command:editor-frames (daemon-editor))))))
              (is equal "alpha text" (string-right-trim '(#\Newline) (text-now "alpha.txt")))
              (is eq :late (client-ends one-runner 1/10)))))))))

(define-test (daemon standard-input-closed-of-a-client-without-a-frame)
  ;; a client let go before it has its frame has the standard input it passed closed at once, the editor still busy
  (with-test-directory (dir)
    (let ((seconds tuatara.frontend:*frame-seconds*))
      (with-test-daemon (name)
        (true (shows (attach-test-client name :directory dir) "scratch"))
        (multiple-value-bind (in out) (sb-posix:pipe)
          (unwind-protect
               (call-while-busy
                (lambda ()
                  (setf tuatara.frontend:*frame-seconds* 1)
                  (let ((ended (client-ends (nth-value 1 (attach-test-client name :directory dir
                                                                                  :standard-input out)))))
                    (is eql 1 (and (consp ended) (first ended))))
                  ;; the client closed its own once passed
                  (true (pipe-ended-p in) "the daemon's copy of the descriptor is closed")))
            (setf tuatara.frontend:*frame-seconds* seconds)))))))

(defun stop-while-busy (name dir &key gone (then (constantly nil)))
  "Ask the daemon NAME to stop, from DIR, while its editor is busy for longer than
*FRAME-SECONDS*, here 1, or, when GONE, until the client asking has been killed;
the command keeping it busy then calls THEN. Returns what the client ended with
\(CLIENT-ENDS), and whether the stop then stood."
  (let ((seconds tuatara.frontend:*frame-seconds*)
        (daemon (in-daemon (lambda () tuatara.defaults::*daemon*))))
    (unwind-protect
         (call-while-busy
          (lambda ()
            (unless gone (setf tuatara.frontend:*frame-seconds* 1))
            (multiple-value-bind (local runner client) (attach-test-client name :directory dir :stop t)
              (declare (ignore local))
              (when gone
                (true (wait-until (lambda () (tuatara.defaults::daemon-arrived daemon)) 10))
                (tuatara.io:shut-socket (tuatara.frontend::remote-client-fd client)))
              (let ((ended (client-ends runner)))
                (true (wait-until (lambda () (null (tuatara.defaults::daemon-arrived daemon))) 10))
                (values ended (tuatara.defaults::daemon-stop-waits-p daemon (daemon-editor))))))
          :then then)
      (setf tuatara.frontend:*frame-seconds* seconds))))

(define-modal-test (daemon stop-stands-though-its-client-has-gone)
  ;; tuatara --stop to a daemon too busy to answer: the one who asked is told so, or has gone by itself, and the daemon
  ;; stops once it is free, the changes in it kept as auto-saved copies and its clients told; a question the busy
  ;; command asks after, in the second round, is given up and does not hold it
  (dolist (gone '(nil t))
    (with-test-directory (dir)
      (let ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept")))
            (was tuatara-user:*auto-save*))
        (unwind-protect
             (with-test-daemon (name thread)
               (setf tuatara-user:*auto-save* t)
               (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
                 (true (shows local "kept"))
                 (type-keys local "i y")
                 (true (shows local "ykept"))
                 (multiple-value-bind (ended stands)
                     (stop-while-busy name dir :gone gone
                                               :then (lambda ()
                                                       (when gone (tuatara.command:read-string "Which? "))))
                   (true stands "the stop stands")
                   (unless gone
                     (is eql 1 (and (consp ended) (first ended)))
                     (true (search (format nil "The daemon ~a (pid:~d) is busy and still runs: it stops once it is free"
                                           name (sb-posix:getpid))
                                   (and (consp ended) (second ended)))
                           "~s" ended)))
                 (is equal '(1 "The daemon was stopped (tuatara --stop)") (client-ends runner))
                 (true (not (eq :late (sb-thread:join-thread thread :timeout 30 :default :late))) "the daemon ended")
                 (let ((copy (tuatara.defaults::auto-save-path file)))
                   (unwind-protect (is equal "ykept" (and (probe-file copy) (file-text copy)))
                     (ignore-errors (delete-file copy))))))
          (setf tuatara-user:*auto-save* was))))))

(define-modal-test (daemon stop-that-stands-loses-nothing)
  ;; a stop done after its client was let go, with a change no copy keeps: the daemon goes on with the change, says in
  ;; its client why, and the stop is dropped, not done later when the change is saved
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "kept")))
          (was tuatara-user:*auto-save*))
      (unwind-protect
           (with-test-daemon (name thread)
             (multiple-value-bind (local runner) (attach-test-client name :directory dir :files (list file))
               (true (shows local "kept"))
               (type-keys local "i y")
               (true (shows local "ykept"))
               (setf tuatara-user:*auto-save* nil)
               (let ((said (messages-mark))
                     (daemon (in-daemon (lambda () tuatara.defaults::*daemon*))))
                 (true (nth-value 1 (stop-while-busy name dir)) "the stop stands")
                 (true (shows local "Asked to stop while it was busy"))
                 (true (wait-until (lambda () (not (tuatara.defaults::daemon-stop-waits-p daemon (daemon-editor)))) 10)
                       "the stop is dropped")
                 (true (search "kept.txt" (messages-since said)))
                 (is equal "ykept" (string-right-trim '(#\Newline) (text-now "kept.txt")))
                 (setf tuatara-user:*auto-save* t)
                 (type-keys local "z")
                 (true (shows local "yzkept"))
                 (is eq :late (client-ends runner 1/2))
                 (true (sb-thread:thread-alive-p thread)))))
        (setf tuatara-user:*auto-save* was)))))

(define-test (daemon refused-greeting-gives-nothing-to-wait-for)
  ;; a greeting refused, or that fails, gives NIL: nothing arrived whose frame is to be waited for
  (with-test-daemon (name)
    (let ((daemon (in-daemon (lambda () tuatara.defaults::*daemon*))))
      (flet ((greeted (hello)
               (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
                 (raw-peer theirs :hello hello)
                 (sb-thread:with-mutex ((tuatara.defaults::daemon-mutex daemon))
                   (incf (tuatara.defaults::daemon-greeting daemon)))
                 (unwind-protect (tuatara.defaults::greet daemon (daemon-editor) mine (sb-posix:getpid))
                   (sb-posix:close theirs)))))
        ;; no hello: refused
        (is eq nil (greeted (constantly nil)))
        (sb-int:encapsulate 'tuatara.defaults::live-client-count 'failing
                            (lambda (function editor)
                              (declare (ignore function editor))
                              (error "A count that fails")))
        (unwind-protect (is eq nil (greeted #'tuatara.frontend::put-hello))
          (sb-int:unencapsulate 'tuatara.defaults::live-client-count 'failing))
        (is = 0 (tuatara.defaults::daemon-greeting daemon))))))

(define-test (daemon secrets-said-for-a-closed-client-told-to-nobody)
  ;; what a thread says with a secret at hand is shown to its own client and kept nowhere; once that client has gone it
  ;; is shown to nobody, and nor is what its work writes in the echo area, says with a later message or says as it is
  ;; given up
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore two-runner))
     (let ((said (messages-mark)) (threads '()) (jobs '()) (done 0))
       (flet ((says (words secret)
                (let ((go-on (sb-thread:make-semaphore)))
                  (do-in-client 1 (lambda ()
                                    (let ((tuatara.runtime:*secret-at-hand* secret))
                                      (tuatara.runtime:make-guarded-thread
                                       (lambda ()
                                         (sb-thread:wait-on-semaphore go-on :timeout 60)
                                         (tuatara.command:message "~a" words))))
                                    nil))
                  (lambda () (sb-thread:signal-semaphore go-on))))
              (work (function)
                (start-held-job 1 (lambda (result)
                                    (declare (ignore result))
                                    (incf done)
                                    (let ((tuatara.runtime:*secret-at-hand* t)) (funcall function))))))
         (funcall (says "kea hidden while here" t))
         (true (shows one "kea hidden while here"))
         (false (showing-now two "kea hidden"))
         (setf threads (list (says "kea hidden once gone" t) (says "kea plain once gone" nil))
               jobs (list (work (lambda () (tuatara.command::echo "kea hidden in the echo area")))
                          (work (lambda ()
                                  (let ((tuatara.command::*command-notes* (list '())))
                                    (tuatara.command:say-with-command-messages "kea hidden with another")
                                    (let ((tuatara.runtime:*secret-at-hand* nil))
                                      (tuatara.command:message "kea read")))))
                          (work (lambda () (tuatara.command::keyboard-quit-signal "kea hidden as given up")))
                          (work (lambda ()
                                  (handler-case (tuatara.command::keyboard-quit-signal "kea hidden twice")
                                    (tuatara.runtime:quit (quit)
                                      (let ((tuatara.runtime:*secret-at-hand* nil))
                                        (tuatara.runtime:quit-saying
                                         quit (tuatara.runtime:quit-words quit)))))))))
         (first-client-closes one one-runner)
         (work-in-client 2 two)
         (funcall (first threads))
         (sleep 0.3)
         (false (showing-now two "kea hidden") "~a" (screen-text two))
         (funcall (second threads))
         (true (shows two "kea plain once gone") "what holds no secret is said")
         (loop for job in jobs
               for count from 1
               do (funcall job)
                  (true (wait-until (lambda () (= count done)) 10))
                  (in-daemon (constantly nil))
                  (false (showing-now two "kea hidden") "~a" (screen-text two)))
         (false (search "kea hidden" (not-done-for 1)) "~a" (not-done-for 1))
         (false (search "kea hidden" (messages-since said)) "~a" (messages-since said)))))))

(define-test (daemon job-begun-on-a-thread-is-its-clients)
  ;; a job begun on a thread of a client's work, not on the editor's, is that client's, and wakes the editor
  (call-with-two-clients
   (lambda (one two one-runner two-runner)
     (declare (ignore one one-runner two-runner))
     (let ((go-on (sb-thread:make-semaphore)) (whose nil) (wakes nil))
       (do-in-client 1 (lambda ()
                         (tuatara.runtime:make-guarded-thread
                          (lambda ()
                            (sb-thread:wait-on-semaphore go-on :timeout 60)
                            (setf wakes (functionp (tuatara.command::editor-job-waker)))
                            (tuatara.defaults::work-later nil "begun on a thread" (constantly nil)
                                                          (lambda (result)
                                                            (declare (ignore result))
                                                            (setf whose (worked-for-now))))))
                         nil))
       (work-in-client 2 two)
       (sb-thread:signal-semaphore go-on)
       (true (wait-until (lambda () whose) 10))
       (true wakes)
       (is eql 1 whose)))))
