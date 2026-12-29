;;;; tools/fuzz-remote.lisp --- Fuzz the messages of a remote frontend and its client, both ways.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded by tools/fuzz-lisp.sh remote, after tools/fuzz-common.lisp. Records what an
;;;; editor sends a client over a few frames (names, every face, rows, kept
;;;; rows, a cursor, a title, a question, its settings, another window asked
;;;; for) and what a client sends an editor (a hello, its screen, every kind
;;;; of event, pieces of a paste, answers, a window it does not open),
;;;; spoils copies ROUNDS times from SEED (octets changed, cut, put in,
;;;; lengths and counts made huge, messages repeated, mixed and made up) and
;;;; reads each as the other end would: the editor's reader acting on what a
;;;; client sent (a question awaiting its answer), the client's reader and its
;;;; painting on a fake frontend. One round in fifty goes over a real socket
;;;; to a remote frontend or a client with their threads, now and then with a
;;;; descriptor passed, with the hello or after it, and must end its
;;;; connection within seconds. Every 5,000 rounds one of these hostile but
;;;; well-made rounds runs too: a paste past the most taken, more pictures in
;;;; a frame than are kept, a flood of events the editor does not take, an
;;;; editor busy for seconds with a client typing, a session of the editor
;;;; given sizes, mouse places and closings at their bounds, and attaches
;;;; asking for what may not be asked (variables past their count or
;;;; misnamed, paths not absolute or holding a NUL, a terminal that is no
;;;; device, descriptors passed with no standard input asked for, or too
;;;; many). A failure is an error other than a malformed message, a read
;;;; running past the deadline, a connection not ended, a hostile round not
;;;; answered as it should be, descriptors left open, or the heap growing
;;;; past the cap; the octets that made it are written to build/fuzz/ and the
;;;; run ends with exit 1.

(defpackage #:tuatara.fuzz-remote
  (:use #:cl #:tuatara.fuzz)
  (:documentation "The remote frontend's fuzzer, run by tools/fuzz-lisp.sh remote."))

(in-package #:tuatara.fuzz-remote)

(ql:quickload :tuatara/frontend-fake :silent t)

(check-reaches)

(tuatara.defaults:install-defaults (tuatara.command:make-editor (tuatara.frontend.fake:make-fake-frontend)))

;;; What each end says, recorded

(defun outbox-octets (box)
  "The octets of the messages BOX holds."
  (subseq (tuatara.frontend:outbox-octets box) 0 (tuatara.frontend:outbox-fill box)))

(defun editor-messages ()
  "What an editor sends a client over a few frames, as octets, from the
first message after its hello."
  (let ((remote (make-instance 'tuatara.frontend:remote-frontend :fd -1)))
    (dotimes (n 4)
      (tuatara.frontend:frontend-begin-frame remote)
      (tuatara.frontend:frontend-put-row remote 0 (format nil "frame ~d: kiwi tūī ~c" n (code-char #xDCE9))
                                         :face :mode-line :spans '((0 5 (:keyword :bold)) (6 10 :string)))
      (tuatara.frontend:frontend-put-row remote 1 "kept" :face '(:region nil :mode-line))
      (tuatara.frontend:frontend-put-row remote 2 "large" :scales '((0 2 1 0 3/2) (2 5 3/2 1/2 3/2) (5 6 0 0 0))
                                                           :over '((1 "list" ((0 4 :region)))))
      (tuatara.frontend:frontend-put-row remote 3 (format nil "parts ~d" (mod n 2)) :parts '(2 4 6))
      (tuatara.frontend:frontend-set-cursor remote (mod n 3) n (nth (mod n 4) '(:block :bar :underline :hidden))
                                            (nth (mod n 4) '(nil "#102030" :bright-red 200)))
      (tuatara.frontend:frontend-end-frame remote))
    (let ((box (tuatara.frontend::remote-unsent remote)))
      (flet ((message (kind write)
               (let ((at (tuatara.frontend::begin-message box kind)))
                 (funcall write box)
                 (tuatara.frontend::end-message box at))))
        (message :title (lambda (box) (tuatara.frontend::put-text box "Tuatara: kiwi")))
        (message :selection (lambda (box)
                              (tuatara.frontend::put-number box 1 1)
                              (tuatara.frontend::put-text box "chosen")))
        (message :toggle (lambda (box) (tuatara.frontend::put-number box 0 1)))
        (message :raise (lambda (box) (declare (ignore box))))
        (message :ask (lambda (box)
                        (tuatara.frontend::put-number box 7 4) (tuatara.frontend::put-number box 2 1)
                        (tuatara.frontend::put-text box "Mono 12")))
        (message :settings #'tuatara.frontend::put-settings)
        (message :another (lambda (box) (tuatara.frontend::put-text box "W4XK2Q9")))
        ;; a picture from a daemon on another machine, in two pieces, and letting go of it
        (let* ((pixels (tuatara.text:make-octets 1200))
               (packed (tuatara.io:deflate (tuatara.frontend::rows-against-above pixels 60)))
               (half (floor (length packed) 2)))
          (tuatara.frontend::put-picture-begin box 7 20 20 3 (length packed))
          (message :picture-piece (lambda (box) (tuatara.frontend::put-picture-piece-of box 7 packed 0 half)))
          (message :picture-piece
                   (lambda (box) (tuatara.frontend::put-picture-piece-of box 7 packed half (length packed))))
          (message :picture-forget (lambda (box) (tuatara.frontend::put-number box 7 4))))
        (message :exit (lambda (box) (tuatara.frontend::put-number box 1 1))))
      (outbox-octets box))))

(defun client-messages ()
  "What a client sends an editor, as octets: its hello, its screen, events of
every kind, a paste in pieces and answers."
  (let ((box (tuatara.frontend:make-outbox)))
    (tuatara.frontend::put-hello box)
    (tuatara.frontend::put-facts-message
     box (tuatara.frontend.fake:make-fake-frontend
          :font-steps 1 :fonts '("Mono A" "Mono B") :cell-pixels '(8 16)
          :font-faces '(("Mono A" t (("Regular" "Mono A 11") ("Bold" "Mono A Bold 11")))))
     :attach
     (tuatara.frontend:make-request :directory "/home/kiwi/cases/" :terminal "/dev/pts/3"
                                    :environment '(("PATH" . "/usr/bin:/bin") ("LANG" . "mi_NZ.UTF-8")
                                                   ("GIT_DIR" . "/x"))
                                    :files '(("/tmp/a b" 12 3) ("/tmp/tūī" nil nil)) :safe t :hex t :frames 3
                                    :diff '("/tmp/old" "/tmp/new") :merge '("/l" "/b" "/r" "/m") :wait t :stop t))
    (tuatara.frontend::put-facts-message box (tuatara.frontend.fake:make-fake-frontend :desktop-style :dark) :facts)
    (dolist (event (list (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key #\a :ctrl t :meta t))
                         (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key (code-char #x1F95D)))
                         (tuatara.frontend:make-event :key :key
                                                      (tuatara.frontend:make-key :drag-mouse-1 :column 9 :row 3))
                         (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key :f12 :shift t))
                         (tuatara.frontend:make-event :resize :width 90 :height 30)
                         (tuatara.frontend:make-event :drop :files '("/tmp/a b" "/tmp/c") :column 2 :row 2)
                         (tuatara.frontend:make-event :focus)
                         (tuatara.frontend:make-event :close)))
      (tuatara.frontend::put-event box event))
    (let ((paste (tuatara.frontend:make-event :paste :text "")))
      (tuatara.frontend::put-event-message box paste :piece "first half, " :more t)
      (tuatara.frontend::put-event-message box paste :piece "second half"))
    (tuatara.frontend::put-answer box 1 "clipboard text" :more t)
    (tuatara.frontend::put-answer box 1 " and more")
    (tuatara.frontend::put-answer box 2 3)
    (tuatara.frontend::put-answer box 3 nil)
    (tuatara.frontend::put-no-window box "W4XK2Q9" "the client shows 32 windows, the most it opens")
    (let ((at (tuatara.frontend::begin-message box :picture-taken)))
      (tuatara.frontend::put-number box 7 4)
      (tuatara.frontend::put-number box 32768 4)
      (tuatara.frontend::end-message box at))
    (let ((at (tuatara.frontend::begin-message box :detach)))
      (tuatara.frontend::end-message box at))
    (outbox-octets box)))

(defparameter *seeds* (list (cons :client (editor-messages)) (cons :editor (client-messages)))
  "Each side's seed: what it reads, as recorded.")

;;; Spoiling

(defun message-starts (octets)
  "Where each message of OCTETS begins, as their lengths say, in order."
  (loop with at = 0
        while (<= (+ at 5) (length octets))
        collect at
        do (incf at (+ 4 (tuatara.text:octets-integer octets at 4)))))

(defun spoil (octets)
  "A copy of OCTETS spoilt in one to four ways at random: the ways every fuzzer
has (SPOIL-OCTETS), and a message's length made wrong, its kind changed, a
message repeated or taken out, the other side's messages mixed in, or the
whole made up."
  (flet ((at-a-message (out function)
           (let ((starts (message-starts out)))
             (if starts (funcall function (nth (pick (length starts)) starts)) out))))
    (spoil-octets
     octets
     :own (list (lambda (out)
                  (at-a-message out (lambda (at)
                                      (tuatara.text:octets-put-integer out (pick (ash 1 (+ 3 (pick 29)))) 4 :at at))))
                (lambda (out)
                  (at-a-message out (lambda (at) (setf (aref out (+ at 4)) (pick 32)) out)))
                (lambda (out)
                  (let ((starts (message-starts out)))
                    (if (cdr starts)
                        (let* ((i (pick (1- (length starts)))) (start (nth i starts)) (end (nth (1+ i) starts)))
                          (if (zerop (pick 2))
                              (concatenate 'tuatara.text:octets (subseq out 0 end) (subseq out start end)
                                           (subseq out end))
                              (concatenate 'tuatara.text:octets (subseq out 0 start) (subseq out end))))
                        out)))
                (lambda (out)
                  (let ((other (cdr (nth (pick 2) *seeds*))) (at (pick (length out))))
                    (concatenate 'tuatara.text:octets (subseq out 0 at) other (subseq out at))))
                (lambda (out)
                  (declare (ignore out))
                  (random-octets (pick 200)))))))

;;; Reading

(defun read-as-side (inbox side)
  "The work of READ-AS: read INBOX as SIDE reads it."
  (handler-case
      (if (eq side :client)
          (let* ((local (tuatara.frontend.fake:make-fake-frontend :cell-pixels '(8 16) :font-steps 0 :fonts '("Mono")))
                 (client (tuatara.frontend::%make-remote-client -1 local inbox)))
            (tuatara.frontend:frontend-start local)
            (loop for kind = (tuatara.frontend::read-message inbox)
                  while kind
                  do (let ((item (tuatara.frontend::take-from-editor client kind inbox)))
                       ;; the questions are answered over the socket, of which there is none
                       (when (and item (not (eq (first item) :ask)))
                         (push item (tuatara.frontend::remote-client-arrived client)))))
            (tuatara.frontend::paint-arrived client))
          (let ((remote (make-instance 'tuatara.frontend:remote-frontend :fd -1)))
            ;; no one takes the events here, so none is waited for; a question awaits its answer
            (setf (tuatara.frontend::remote-closing remote) t
                  (tuatara.frontend::remote-asked remote)
                  (list (tuatara.frontend::make-asked (pick 4)
                                                      (svref tuatara.frontend::*questions*
                                                             (pick (length tuatara.frontend::*questions*))))))
            (loop for kind = (tuatara.frontend::read-message inbox)
                  while kind
                  do (case kind
                       (:hello (tuatara.frontend::take-hello inbox))
                       (:attach (tuatara.frontend::take-facts inbox :whole t)
                        (tuatara.frontend::take-request inbox)
                        (tuatara.frontend:message-read inbox))
                       (t (unless (tuatara.frontend::take-from-client remote kind inbox) (return)))))))
    (tuatara.frontend:malformed-message () nil)))

(defun read-as (octets side)
  "Read OCTETS as SIDE (:CLIENT or :EDITOR) reads what the other end sends,
acting on each message as it does, a client painting on a fake frontend; the
settings a client takes from them are this run's only while it reads."
  (let ((inbox (tuatara.frontend:make-inbox nil side :octets (copy-seq octets) :end (length octets)))
        (settings (mapcar #'first tuatara.frontend::*display-settings*)))
    (progv settings (mapcar (lambda (name) (and (boundp name) (symbol-value name))) settings)
      (read-as-side inbox side))))

(defparameter *socket-wait* 5
  "The seconds OVER-A-SOCKET waits at each of its three steps: for the hello to be taken, for the connection to end
and for the client's reading thread to end.")

(defun socket-round-p (round)
  "True when round number ROUND goes over a real socket (OVER-A-SOCKET), one round in fifty."
  (zerop (mod round 50)))

(defun ended-of-itself-p (remote)
  "True when the connection of REMOTE, a remote frontend, ends within
*SOCKET-WAIT* seconds with nothing taken from it, and its two threads with it."
  (tuatara.runtime:wait-until (lambda ()
                                (and (tuatara.frontend::remote-ended remote)
                                     (not (sb-thread:thread-alive-p (tuatara.frontend::remote-reader remote)))
                                     (not (sb-thread:thread-alive-p (tuatara.frontend::remote-writer remote)))))
                              *socket-wait*))

(defun over-a-socket (octets side descriptor with-hello framed)
  "Send OCTETS, spoilt, after a good hello, to a remote frontend (SIDE
:EDITOR) or a client (:CLIENT) with its threads, DESCRIPTOR (an open pipe's
end, or NIL) passed with them, or WITH-HELLO with the hello; true when its
connection ended, or the hello was refused, within *SOCKET-WAIT* seconds of
each of its steps. A frontend FRAMED has a frame, and the editor must then be
told that the client went; one without is a client the editor has not come to."
  (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
    (let ((box (tuatara.frontend:make-outbox)) (vector (coerce octets 'tuatara.text:octets)))
      (when (and descriptor with-hello)
        (push (cons 0 (sb-posix:dup descriptor)) (tuatara.frontend::outbox-descriptors box))
        (setf descriptor nil))
      (flet ((send ()
               (tuatara.io:with-octets-sap (sap vector)
                 (tuatara.io:send-with-descriptors theirs sap (length vector) (and descriptor (list descriptor))))
               (tuatara.io:shut-socket theirs)))
        (unwind-protect
             (if (eq side :editor)
                 (progn
                   (tuatara.frontend::put-hello box)
                   (tuatara.frontend::put-facts-message box (tuatara.frontend.fake:make-fake-frontend) :attach)
                   (tuatara.frontend:send-outbox theirs box *socket-wait*)
                   (let ((remote (handler-case (tuatara.frontend:make-remote-frontend mine)
                                   (tuatara.frontend:remote-refused () (sb-posix:close mine) nil))))
                     (or (null remote)
                         (progn
                           (when framed (setf (tuatara.frontend:frontend-frame remote) :a-frame))
                           (send)
                           (prog1 (and (ended-of-itself-p remote)
                                       (or (not framed)
                                           (loop for event = (tuatara.frontend:queue-pop
                                                              (tuatara.frontend:frontend-queue remote) 0)
                                                 while event
                                                 thereis (eq (tuatara.frontend:event-kind event) :detached))))
                             (tuatara.frontend:frontend-stop remote))))))
                 (let* ((local (tuatara.frontend.fake:make-fake-frontend))
                        (maker (sb-thread:make-thread (lambda ()
                                                        (handler-case (tuatara.frontend:make-remote-client mine local)
                                                          (tuatara.frontend:remote-refused () nil))))))
                   (tuatara.frontend:frontend-start local)
                   (tuatara.frontend::put-hello box)
                   (let ((at (tuatara.frontend::begin-message box :settings)))
                     (tuatara.frontend::put-settings box)
                     (tuatara.frontend::end-message box at))
                   (tuatara.frontend:send-outbox theirs box *socket-wait*)
                   (let ((client (sb-thread:join-thread maker)))
                     (unless client
                       (sb-posix:close mine)
                       (return-from over-a-socket t))
                     (send)
                     ;; the fake frontend reads no keys: the client's reading thread ends by itself
                     (let ((reader (tuatara.frontend::remote-client-reader client)))
                       (prog1 (not (eq :late (sb-thread:join-thread reader :timeout *socket-wait* :default :late)))
                         (tuatara.frontend::paint-arrived client)
                         (tuatara.frontend::close-remote-client client))))))
          (ignore-errors (sb-posix:close theirs)))))))

;;; Hostile rounds, well made

(defun open-descriptors ()
  "How many descriptors this process has open."
  (length (directory "/proc/self/fd/*" :resolve-symlinks nil)))

(defun peer-editor-frontend (&key (width 80) (height 24) (frame :a-frame))
  "A remote frontend painting FRAME, by default a keyword standing for one, and
the client's end of its socket, the client's hello and screen said by hand: two
values. With FRAME NIL it is a client the editor has not come to."
  (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
    (let ((box (tuatara.frontend:make-outbox)))
      (tuatara.frontend::put-hello box)
      (tuatara.frontend::put-facts-message
       box (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels '(8 16)) :attach)
      (tuatara.frontend:send-outbox theirs box 5)
      (let ((remote (tuatara.frontend:make-remote-frontend mine)))
        (setf (tuatara.frontend:frontend-frame remote) frame)
        (values remote theirs)))))

(defun send-events (fd events)
  "Send EVENTS over FD as a client does, a paste in pieces; true when all were sent."
  (let ((box (tuatara.frontend:make-outbox)))
    (dolist (event events)
      (tuatara.frontend::put-event box event))
    (tuatara.frontend:send-outbox fd box 30)))

(defun paste-past-the-most ()
  "A paste a few octets past +MOST-TEXT+: NIL when it is left out and said, else what went wrong."
  (multiple-value-bind (remote theirs) (peer-editor-frontend)
    (unwind-protect
         (let* ((text (make-string (+ tuatara.frontend::+most-text+ 1 (pick 100)) :initial-element #\p))
                (sender (sb-thread:make-thread
                         (lambda () (send-events theirs (list (tuatara.frontend:make-event :paste :text text))))))
                (event (tuatara.frontend:queue-pop (tuatara.frontend:frontend-queue remote) 30)))
           (sb-thread:join-thread sender :timeout 30 :default nil)
           (unless (and event (eq (tuatara.frontend:event-kind event) :said))
             (format nil "a paste past the most came as ~s" (and event (tuatara.frontend:event-kind event)))))
      (tuatara.frontend:frontend-stop remote)
      (sb-posix:close theirs))))

(defun more-pictures-than-kept ()
  "Frames of 17 to 24 pictures each to a real client: NIL when it stays
connected and keeps at most +MOST-PICTURES+, else what went wrong."
  (let ((local (tuatara.frontend.fake:make-fake-frontend :cell-pixels '(8 16))))
    (tuatara.frontend:frontend-start local)
    (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
      (let* ((maker (sb-thread:make-thread (lambda () (tuatara.frontend:make-remote-client theirs local))))
             (remote (tuatara.frontend:make-remote-frontend mine))
             (client (sb-thread:join-thread maker))
             (images (loop repeat 40 collect (tuatara.frontend:make-image 2 2 3 (tuatara.text:make-octets 12)))))
        (unwind-protect
             (progn
               (dotimes (frame 3)
                 (tuatara.frontend:frontend-begin-frame remote)
                 (loop repeat (+ 17 (pick 8)) for row from 0
                       do (tuatara.frontend:frontend-put-image remote (nth (pick 40) images) row 0 1 1))
                 (tuatara.frontend:frontend-end-frame remote))
               (sleep 0.3)
               (cond ((tuatara.frontend::remote-client-ended client) "the client's connection ended")
                     ((> (length (tuatara.frontend::remote-client-pictures client)) tuatara.frontend::+most-pictures+)
                      "the client keeps more pictures than it may")))
          (tuatara.frontend:frontend-stop remote)
          (tuatara.frontend::close-remote-client client))))))

(defun flood ()
  "Events by the ten thousand the editor does not take: NIL when no more than
+MOST-WAITING-EVENTS+ are read ahead and the frontend stops at once, else what went wrong."
  (multiple-value-bind (remote theirs) (peer-editor-frontend)
    (let* ((key (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key #\f)))
           (sender (sb-thread:make-thread (lambda () (send-events theirs (make-list 50000 :initial-element key))))))
      (sleep 0.5)
      (let ((read (tuatara.frontend::remote-received remote)) (began (get-internal-real-time)))
        (tuatara.frontend:frontend-stop remote)
        (sb-thread:join-thread sender :timeout 30 :default nil)
        (sb-posix:close theirs)
        (cond ((> read (1+ tuatara.frontend::+most-waiting-events+)) (format nil "~d events read ahead" read))
              ((> (tuatara.runtime:seconds-since began) 5) "the frontend took more than 5 s to stop"))))))

(defun gone-in-a-flood ()
  "A client that sends more events than are read ahead and goes, first one the
editor has given no frame, then one it takes nothing from: NIL when the
connection ends each time, else what went wrong."
  (loop for frame in '(nil :a-frame)
        thereis (multiple-value-bind (remote theirs) (peer-editor-frontend :frame frame)
                  (let ((key (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key #\g))))
                    (send-events theirs (make-list (+ 1100 (pick 1500)) :initial-element key))
                    (sb-posix:close theirs)
                    (prog1 (unless (ended-of-itself-p remote)
                             (format nil "a client gone in a flood, its frame ~s, kept its connection" frame))
                      (tuatara.frontend:frontend-stop remote))))))

(defun editor-busy ()
  "An editor that takes no event for over two seconds while a client types:
NIL when the connection survives and every event comes once it takes them,
else what went wrong."
  (multiple-value-bind (remote theirs) (peer-editor-frontend)
    (let* ((count (+ 2000 (pick 2000)))
           (key (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key #\b)))
           (sender (sb-thread:make-thread (lambda () (send-events theirs (make-list count :initial-element key))))))
      (sleep (+ 2 (random 1.0 *random*)))
      (prog1 (cond ((tuatara.frontend::remote-ended remote) "the connection ended while the editor was busy")
                   ((/= count (loop repeat count
                                    while (tuatara.frontend:queue-pop (tuatara.frontend:frontend-queue remote) 2)
                                    count t))
                    "events were lost")
                   ((tuatara.frontend::remote-ended remote) "the connection ended once events were taken"))
        (tuatara.frontend:frontend-stop remote)
        (sb-thread:join-thread sender :timeout 30 :default nil)
        (sb-posix:close theirs)))))

(defun editor-at-the-bounds ()
  "An editor session whose one screen is a client's, given sizes, mouse
places and closings at their bounds, then left: NIL when it ends so, else
what went wrong."
  (multiple-value-bind (remote theirs) (peer-editor-frontend :frame nil)
    (let ((draining (sb-thread:make-thread
                     (lambda ()
                       (let ((octets (tuatara.text:make-octets 65536)))
                         (tuatara.io:with-octets-sap (sap octets)
                           (loop (let ((got (sb-unix:unix-read theirs sap 65536)))
                                   (unless (and got (plusp got)) (return))))))))))
      (flet ((key (base &rest keys)
               (tuatara.frontend:make-event :key :key (apply #'tuatara.frontend:make-key base keys))))
        (send-events theirs
                     (append (list (tuatara.frontend:make-event :resize :width 1 :height 1)
                                   (key #\a)
                                   (key :down-mouse-1 :column 65535 :row 65535)
                                   (tuatara.frontend:make-event :resize :width tuatara.frontend::+most-columns+
                                                                        :height tuatara.frontend::+most-rows+)
                                   (key :wheel-down :column 4095 :row 2047)
                                   (key :drag-mouse-1 :column 0 :row 65535)
                                   ;; pasted into *scratch*, before the file dropped is visited: nothing to save
                                   (tuatara.frontend:make-event :paste :text "kiwi")
                                   (tuatara.frontend:make-event :drop :files '("/nonexistent/fuzz")
                                                                      :column 65535 :row 0)
                                   (tuatara.frontend:make-event :focus)
                                   (tuatara.frontend:make-event :close)
                                   (tuatara.frontend:make-event :resize :width 80 :height 24))
                             (mapcar (lambda (spec)
                                       (tuatara.frontend:make-event :key :key (tuatara.frontend:spec-key spec)))
                                     (tuatara.frontend:parse-key-sequence "C-g C-x C-c"))))
        (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
          (when scratch (tuatara.buffer:kill-buffer scratch)))
        (tuatara.buffer:make-buffer "*scratch*" :text "")
        (prog1 (handler-case
                   (sb-ext:with-timeout 120
                     ;; no grammar is offered to be fetched, which would ask
                     (let ((tuatara.defaults::*grammars-not-now*
                             (mapcar (lambda (language)
                                       (string-downcase (symbol-name (tuatara.defaults::language-name language))))
                                     tuatara.defaults::*languages*)))
                       (tuatara.command:run-editor remote :setup #'tuatara.defaults:install-defaults
                                                          :buffer (tuatara.buffer:find-buffer "*scratch*")))
                     nil)
                 (sb-ext:timeout () "the session did not end in 120 s")
                 (error (condition) (format nil "the session failed: ~a" condition)))
          (sb-thread:join-thread draining :timeout 10 :default nil)
          (sb-posix:close theirs))))))

(defun put-raw-request (box &key (flags 1) (frames 1) (directory "/tmp") (terminal "") environment (files '())
                                  (diff '()) (merge '()) environment-count files-count joins (agent "")
                                  (notes '()) notes-count)
  "Put in BOX the fields of a client's request as given, none held to its
bounds: ENVIRONMENT, (NAME . VALUE) pairs, and FILES, paths, after the counts
ENVIRONMENT-COUNT and FILES-COUNT say (their lengths unless given); JOINS, the
word of a window asked for, when given; AGENT, the path of an agent's socket;
and NOTES, texts, after the count NOTES-COUNT says (their length unless given)."
  (tuatara.frontend::put-number box flags 2)
  (tuatara.frontend::put-number box frames 1)
  (tuatara.frontend::put-text box directory)
  (tuatara.frontend::put-text box terminal)
  (tuatara.frontend::put-number box (or environment-count (length environment)) 2)
  (loop for (name . value) in environment
        do (tuatara.frontend::put-text box name) (tuatara.frontend::put-text box value))
  (tuatara.frontend::put-number box (or files-count (length files)) 2)
  (dolist (path files)
    (tuatara.frontend::put-text box path) (tuatara.frontend::put-number box 0 4) (tuatara.frontend::put-number box 0 4))
  (dolist (paths (list diff merge))
    (tuatara.frontend::put-number box (length paths) 1)
    (dolist (path paths) (tuatara.frontend::put-text box path)))
  (when joins
    (tuatara.frontend::put-text box joins))
  (tuatara.frontend::put-text box agent)
  (tuatara.frontend::put-number box (or notes-count (length notes)) 1)
  (dolist (note notes) (tuatara.frontend::put-text box note)))

(defparameter *hostile-attaches*
  `((:taken)
    (:taken :environment ,(loop for n below 128 collect (cons (format nil "GIT_V~d" n) "x")))
    (:refused :environment ,(loop for n below 129 collect (cons (format nil "GIT_V~d" n) "x")))
    (:refused :environment-count 65535 :environment (("PATH" . "/bin")))
    (:refused :environment (("path" . "/bin")))
    (:refused :environment (("9PATH" . "/bin")))
    (:refused :environment (("PATH" . ,(format nil "/bin~c/x" (code-char 0)))))
    (:refused :files ("relative.txt"))
    (:refused :files (""))
    (:refused :files (,(format nil "/tmp/a~cb" (code-char 0))))
    (:refused :files (,(concatenate 'string "/" (make-string 4096 :initial-element #\a))))
    (:refused :files-count 65535 :files ("/tmp/a"))
    (:refused :directory "relative")
    (:refused :directory "")
    (:refused :terminal "/tmp/pts")
    (:refused :terminal ,(format nil "/dev/pts/1~c" (code-char 0)))
    (:refused :frames 0)
    (:refused :frames 17)
    (:taken :flags 65)
    (:refused :flags 65 :terminal "/dev/pts/1")
    (:refused :flags 128)
    (:refused :diff ("/a"))
    (:refused :merge ("/a" "/b" "/c"))
    (:refused :descriptors 1)
    (:refused :flags 17)
    (:refused :flags 17 :descriptors 2)
    (:taken :flags 17 :descriptors 1)
    (:taken :flags 33 :joins "W4XK2Q9")
    (:refused :flags 33)
    (:refused :flags 33 :joins "")
    (:refused :flags 33 :joins "a word")
    (:refused :flags 33 :joins ,(format nil "W4X~cK" (code-char 0)))
    (:refused :flags 33 :joins ,(make-string 65 :initial-element #\W))
    (:taken :flags 65 :agent "/tmp/agent")
    (:refused :agent "/tmp/agent")
    (:refused :flags 65 :agent "agent")
    (:refused :flags 65 :agent ,(format nil "/tmp/a~cb" (code-char 0)))
    (:refused :flags 65 :agent ,(concatenate 'string "/" (make-string 256 :initial-element #\a)))
    (:taken :notes ("a note" ""))
    (:refused :notes-count 255 :notes ("a note"))
    (:refused :notes-count 1))
  "Requests a client may send as it attaches, each (OUTCOME . KEYS): KEYS as
PUT-RAW-REQUEST takes them, and :DESCRIPTORS, how many pipe ends are passed
with the attach; OUTCOME, whether the editor takes the client or refuses it.")

(defun pipe-closed-everywhere-p (in)
  "True when the pipe read at IN has no writing end open anywhere (IN is closed after)."
  (unwind-protect
       (and (plusp (tuatara.io:poll-fd in 1 1000))
            (let ((octet (tuatara.text:make-octets 1)))
              (zerop (tuatara.io:with-octets-sap (sap octet) (sb-posix:read in sap 1)))))
    (sb-posix:close in)))

(defun hostile-attach (outcome keys)
  "Attach a client whose request is KEYS (*HOSTILE-ATTACHES*) to a remote
frontend: NIL when it is taken or refused as OUTCOME says, and every
descriptor passed is closed once the frontend is gone; else what went wrong."
  (let ((count (or (getf keys :descriptors) 0))
        (request-keys (loop for (key value) on keys by #'cddr unless (eq key :descriptors) append (list key value))))
    (multiple-value-bind (mine theirs) (tuatara.io:socket-pair)
      (let ((pipes (loop repeat count collect (multiple-value-list (sb-posix:pipe))))
            (box (tuatara.frontend:make-outbox)))
        (tuatara.frontend::put-hello box)
        (let ((at (tuatara.frontend::begin-message box :attach)))
          (tuatara.frontend::put-facts box (tuatara.frontend.fake:make-fake-frontend) :whole t)
          (apply #'put-raw-request box request-keys)
          (tuatara.frontend::end-message box at)
          ;; one at each octet from the attach's first: one passing carries one descriptor
          (loop for pipe in pipes for k from 0
                do (push (cons (+ at k) (sb-posix:dup (second pipe))) (tuatara.frontend::outbox-descriptors box))))
        (unwind-protect
             (let* ((sender (sb-thread:make-thread (lambda () (tuatara.frontend:send-outbox theirs box 5))))
                    (remote (handler-case (tuatara.frontend:make-remote-frontend mine)
                              ;; refused, the socket is the caller's to close
                              (tuatara.frontend:remote-refused () (sb-posix:close mine) nil)))
                    (got (if remote :taken :refused)))
               (sb-thread:join-thread sender :timeout 10 :default nil)
               (when remote
                 (let ((input (tuatara.frontend:request-standard-input (tuatara.frontend:remote-request remote))))
                   (when (integerp input) (sb-posix:close input)))
                 (tuatara.frontend:frontend-stop remote))
               (dolist (pipe pipes) (sb-posix:close (second pipe)))
               (cond ((not (eq got outcome)) (format nil "~(~a~), not ~(~a~), for ~s" got outcome keys))
                     ((notevery (lambda (pipe) (pipe-closed-everywhere-p (first pipe))) pipes)
                      (format nil "a descriptor passed left open for ~s" keys))))
          (sb-posix:close theirs))))))

(defun hostile-attaches ()
  "Every request of *HOSTILE-ATTACHES*, in turn: NIL when each is taken or
refused as it should be and leaves no descriptor open, else what went wrong."
  (loop for (outcome . keys) in *hostile-attaches*
        thereis (hostile-attach outcome keys)))

(defparameter *hostile-rounds* (list #'paste-past-the-most #'more-pictures-than-kept #'flood #'gone-in-a-flood
                                     #'editor-busy #'editor-at-the-bounds #'hostile-attaches)
  "The hostile but well-made rounds, run in turn.")

;;; The run

(let ((sockets 0) (hostile 0) (descriptors nil))
  (run-rounds
   (lambda (round)
     (declare (ignore round))
     (destructuring-bind (side . seed) (nth (pick 2) *seeds*)
       (values (spoil seed) side)))
   (lambda (octets side round)
     ;; now and then with a descriptor passed
     (if (socket-round-p round)
         (multiple-value-bind (in out) (if (zerop (pick 3)) (sb-posix:pipe) (values nil nil))
           (incf sockets)
           (unwind-protect
                (unless (over-a-socket octets side out (and out (zerop (pick 2))) (evenp sockets))
                  (error "its connection did not end"))
             (when in (sb-posix:close in) (sb-posix:close out))))
         (read-as octets side)))
   :what "streams"
   ;; the rounds over a socket may take their waits (three of them) and still be sound
   :deadline (lambda (round)
               (and *deadline* (if (socket-round-p round) (max *deadline* (* 3 *socket-wait*)) *deadline*)))
   ;; every 5,000 rounds one of the hostile but well-made rounds, in turn
   :before (lambda (round)
             (when (zerop (mod (1+ round) 5000))
               (let* ((check (nth (mod hostile (length *hostile-rounds*)) *hostile-rounds*))
                      (failure (handler-case (funcall check) (error (condition) (princ-to-string condition)))))
                 (incf hostile)
                 (when failure
                   (failed round (tuatara.text:make-octets 0) "hostile: ~a: ~a" check failure)))))
   ;; descriptors passed are all closed: as many open as after the first ten thousand rounds
   :every (lambda (round)
            (let ((open (open-descriptors)))
              (if descriptors
                  (when (> open (+ descriptors 16))
                    (failed round (tuatara.text:make-octets 0) "~d descriptors open, ~d before" open descriptors))
                  (setf descriptors open))))
   :summary (lambda () (format nil "~:d of them over a socket, ~:d hostile rounds" sockets hostile))))
