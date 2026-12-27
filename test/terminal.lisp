;;;; test/terminal.lisp --- M-x terminal: a terminal inside a buffer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test terminal
  :description "M-x terminal: a shell in a buffer, what is typed going to it (Escape and C-c too) but for the keys kept for the editor, its colours as faces, its size the window's, NORMAL state showing its screen as text, and killing the buffer ending the shell.")

(defun terminal-session (steps &key
                                 (width 80)
                                 (height 12)
                                 (program '("bash" "--norc" "--noprofile" "-i"))
                                 (place :full) cell-pixels)
  "Run an editor session on STEPS, each a string of keys typed, (:until
FUNCTION) waiting (ten seconds at most, failing the test past them) until
FUNCTION, of the current buffer, is true, (:do FUNCTION) calling FUNCTION of
the current buffer, or (:mouse BASE COLUMN ROW . MODIFIERS) a mouse key at
that cell of the screen (MODIFIERS :ctrl t, say), the terminal's program
PROGRAM, shown at PLACE. Every terminal still running is ended afterwards,
its buffer killed. CELL-PIXELS, a cell's width and height in pixels as a
list, has the frontend show pictures. Returns the frontend and the editor."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels cell-pixels))
        (tuatara-user:*terminal-program* program)
        (tuatara-user:*terminal-place* place)
        (tuatara.command::*buffer-places* '()))
    (setf tuatara.defaults::*command-history* '())
    (labels ((buffer () (tuatara.display:window-buffer (tuatara.command:editor-window tuatara.command:*editor*)))
             (take (steps start)
               (let ((step (first steps)))
                 (cond ((null steps))
                       ((and (consp step) (eq (first step) :mouse))
                        (destructuring-bind (base column row &rest modifiers) (rest step)
                          (tuatara.frontend.fake:fake-queue-event
                           f
                           (tuatara.frontend:make-event :key :key
                                                        (apply #'tuatara.frontend:make-key base
                                                               :column column
                                                               :row row modifiers))))
                        (tuatara.frontend.fake:fake-queue-event f
                                                                 (lambda ()
                                                                   (take (rest steps) (get-internal-real-time)))))
                       ((and (consp step) (eq (first step) :do))
                        (funcall (second step) (buffer))
                        (take (rest steps) (get-internal-real-time)))
                       ((and (consp step) (eq (first step) :until))
                        (cond ((funcall (second step) (buffer))
                               (take (rest steps) (get-internal-real-time)))
                              ((> (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))
                               (waited-in-vain (second step) 10)
                               (take (rest steps) (get-internal-real-time)))
                              (t (sleep 0.02)
                                 (tuatara.frontend.fake:fake-queue-event f (lambda () (take steps start))))))
                       (t (queue-test-keys f (list step))
                          (tuatara.frontend.fake:fake-queue-event
                           f (lambda () (take (rest steps) (get-internal-real-time)))))))))
      (tuatara.frontend.fake:fake-queue-event f (lambda () (take steps (get-internal-real-time))))
      (unwind-protect
           (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults))
        (loop for emulator being the hash-values of tuatara.terminal-emulator::*emulators*
              do (tuatara.terminal-emulator::stop-emulator emulator))
        ;; and their buffers, so that the next session's first terminal is *terminal* again
        (dolist (buffer (copy-list tuatara.buffer:*buffers*))
          (when (uiop:string-prefix-p "*terminal*" (tuatara.buffer:buffer-name buffer))
            (tuatara.buffer:kill-buffer buffer)))
        (setf tuatara.terminal-emulator::*terminal-buffers* '())))))

(defun buffer-holding (text)
  "A function of a buffer: true when its text holds TEXT."
  (lambda (buffer) (search text (tuatara.buffer:buffer-string buffer))))

(define-test (terminal a-shell-typed-into)
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "e c h o SPC h i - $ ( ( 6 * 7 ) ) RET" (list :until (buffer-holding "hi-42"))))
    (declare (ignore f))
    (let ((buffer (session-buffer editor)))
      (true (uiop:string-prefix-p "*terminal*" (tuatara.buffer:buffer-name buffer)))
      (true (search "hi-42" (tuatara.buffer:buffer-string buffer)))
      ;; the shell's own session, the terminal its controlling one: job control
      (false (search "no job control" (tuatara.buffer:buffer-string buffer)))
      (is eq :insert (tuatara.defaults::modal-state buffer))
      ;; the shell's own lines, not the editor's: nothing typed into the text
      (true (tuatara.buffer:buffer-local buffer :read-only)))))

(define-test (terminal stray-leaving-of-the-other-screen-ignored)
  ;; a program saying it leaves the alternate screen when it is not on it (a login's logout): the cursor stays
  (dolist (split '("" "sleep 0.3; "))
    (let ((script (format nil "printf 'x\\033[?1049h\\033[?1049l\\r\\n'; printf 'one\\r\\ntwo\\r\\nthree\\r\\n'; printf '\\033[?10'; ~
                               ~aprintf '49l'; printf 'ENDMARK'; sleep 30" split))
          (order nil))
      (terminal-session (list "M-x t e r m i n a l RET"
                              (list :until (buffer-holding "ENDMARK"))
                              (list :do (lambda (buffer)
                                          (let ((text (tuatara.buffer:buffer-string buffer)))
                                            (setf order (list (search "three" text) (search "ENDMARK" text)))))))
                        :program (list "/bin/sh" "-c" script))
      (true (and (first order) (second order) (< (first order) (second order))) "after: ~a" order))))

(define-test (terminal escape-given-to-a-full-screen-program)
  ;; with Escape as quit and *terminal-send-escape*, a program on the alternate screen gets it, as nvim needs
  (let ((tuatara-user:*escape-quits* t) (tuatara-user:*terminal-send-escape* t))
    (terminal-session (list "M-x t e r m i n a l RET"
                            (list :until (buffer-holding "READY"))
                            "ESC"
                            (list :until (buffer-holding "GOT 1b")))
                      :program (list "/bin/sh" "-c"
                                     "printf '\\033[?1049h'; stty raw -echo; printf 'READY\\r\\n'; c=$(dd bs=1 count=1 2>/dev/null | od -An -tx1 | tr -d ' '); printf 'GOT %s\\r\\n' \"$c\"; sleep 30"))))

(define-test (terminal send-escape-from-a-key-of-your-own)
  ;; bound as its documentation says, it gives Escape to a program not on the alternate screen,
  ;; with Escape itself quitting
  (let ((tuatara-user:*escape-quits* t)
        (tuatara-user:*terminal-editor-keys* (cons "C-;" tuatara-user:*terminal-editor-keys*)))
    (unwind-protect
         (progn
           (tuatara-user:bind-key "C-;" 'tuatara-user::terminal-send-escape :mode 'tuatara-user::terminal)
           (terminal-session (list "M-x t e r m i n a l RET"
                                   (list :until (buffer-holding "READY"))
                                   "C-;"
                                   (list :until (buffer-holding "GOT 1b")))
                             :program (list "/bin/sh" "-c"
                                            "stty raw -echo; printf 'READY\\r\\n'; c=$(dd bs=1 count=1 2>/dev/null | od -An -tx1 | tr -d ' '); printf 'GOT %s\\r\\n' \"$c\"; sleep 30")))
      (tuatara-user:unbind-key "C-;" :mode 'tuatara-user::terminal))))

(define-test (terminal version-key-from-layout)
  ;; the number that asks the library for its version string comes from its headers
  (when (tuatara.terminal-emulator::terminal-library-p)
    (true (integerp (tuatara.terminal-emulator::vt :build-info-version)))
    (true (tuatara.terminal-emulator::terminal-library-version))))

(define-test (terminal library-version-said)
  ;; what the loaded library says of itself is what the pin builds, and that it is patched
  (when (tuatara.terminal-emulator::terminal-library-p)
    (let ((pinned (format nil "~a~:[~;+patched~]"
                          (loop for line in (uiop:read-file-lines
                                             (asdf:system-relative-pathname :tuatara "lisp/terminal/library.pin"))
                                when (uiop:string-prefix-p "version" line)
                                  return (string-trim '(#\Space #\Tab) (subseq line 7)))
                          (terminal-library-patches))))
      (is string= pinned (tuatara.terminal-emulator::terminal-library-version))
      (true (tuatara.frontend.fake:fake-frame-showing
             (run-keys "M-x t e r m i n a l - v e r s i o n RET" :width 80)
             (format nil "libghostty-vt ~a" pinned))))))

(define-test (terminal typed-line-shown)
  ;; what is typed shows as it is typed, before RET (the shell's line editor echoing it)
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "e c h o SPC z z z" (list :until (buffer-holding "echo zzz"))))
    (declare (ignore f))
    (true (search "echo zzz" (tuatara.buffer:buffer-string (session-buffer editor))))))

(define-test (terminal control-keys-reach-the-program)
  ;; C-c stops what runs, the shell asking again at once: what is typed then runs
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                "s l e e p SPC 3 0 RET" (list :until (buffer-holding "sleep 30"))
                                "C-c" "e c h o SPC a f t e r RET" (list :until (buffer-holding "after"))))
      (declare (ignore f))
      (true (search "after" (tuatara.buffer:buffer-string (session-buffer editor))))
      ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
      (true (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second))))))

(define-test (terminal editor-keys-kept)
  ;; C-x stays the editor's: C-x b asks which buffer, nothing sent to the shell
  (let ((f (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                   "C-x b"))))
    (true (tuatara.frontend.fake:fake-frame-showing f "Switch to buffer"))))

(define-test (terminal colours-as-faces)
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "p r i n t f SPC ' \\ 0 3 3 [ 3 1 m r e d \\ 0 3 3 [ 0 m - t e x t \\ n ' RET"
                              (list :until (buffer-holding "red-text"))))
    (declare (ignore f))
    (let* ((buffer (session-buffer editor))
           (text (tuatara.buffer:buffer-string buffer))
           (at (search "red-text" text :from-end t))
           (spans (tuatara.defaults::made-spans-between buffer at (+ at 8))))
      (true spans)
      (true (find-if (lambda (span) (and (<= (first span) at) (member :colour-fg-1 (third span)))) spans)))))

(define-test (terminal colours-follow-the-theme)
  ;; the sixteen basic colours are the theme's; with no theme, the terminal's own (the number)
  (let ((theme tuatara.display:*current-theme*))
    (unwind-protect
         (progn
           (tuatara.display:apply-theme 'tuatara.defaults::ao-dark)
           (let ((face (tuatara.terminal-emulator::terminal-colour-face :fg 1)))
             (is equal
                 (tuatara.display:theme-role-colour (tuatara.display:find-theme 'tuatara.defaults::ao-dark)
                                                    'tuatara.defaults::red)
                 (tuatara.display:face-attribute face :fg))
             ;; another theme put in force: coloured again for it as it is
             (tuatara.display:apply-theme 'tuatara.defaults::ao-light)
             (is equal
                 (tuatara.display:theme-role-colour (tuatara.display:find-theme 'tuatara.defaults::ao-light)
                                                    'tuatara.defaults::red)
                 (tuatara.display:face-attribute face :fg))
             (tuatara.display:apply-theme nil)
             (is eql 1 (tuatara.display:face-attribute face :fg))
             ;; a colour beyond the sixteen, and one of 24 bits, as the program chose them
             (is eql 202 (tuatara.display:face-attribute (tuatara.terminal-emulator::terminal-colour-face :fg 202) :fg))
             (tuatara.display:apply-theme 'tuatara.defaults::ao-dark)
             (is equal "#ff0000"
                 (tuatara.display:face-attribute (tuatara.terminal-emulator::terminal-colour-face :bg "#ff0000") :bg))
             ;; a colour of 24 bits taken to the nearest of 4,096: shades close together share a face
             (is eq (tuatara.terminal-emulator::terminal-colour-face :fg "#123457")
                 (tuatara.terminal-emulator::terminal-colour-face :fg "#113355"))
             (isnt eq (tuatara.terminal-emulator::terminal-colour-face :fg "#123457")
                   (tuatara.terminal-emulator::terminal-colour-face :fg "#223457"))))
      (tuatara.display:apply-theme theme))))

(define-test (terminal colours-again-only-for-a-theme)
  ;; programs' colours are coloured again once a theme is put in force, not each time a face
  ;; changes: that would go through every colour programs ever chose, on the editor's thread
  (let ((theme tuatara.display:*current-theme*) (walked 0)
        (faces (loop for i below 300
                     collect (tuatara.terminal-emulator::terminal-colour-face
                              :fg (format nil "#~2,'0x~2,'0x40" (* 17 (mod i 16)) (* 17 (floor i 16))))))
        (tuatara.terminal-emulator::*terminal-buffers* '()))
    (sb-int:encapsulate 'tuatara.display:add-face 'walked
                        (lambda (function &rest arguments) (incf walked) (apply function arguments)))
    (unwind-protect
         (progn
           (tuatara.display:apply-theme 'tuatara.defaults::ao-light)
           (tuatara.terminal-emulator::terminal-tick nil)
           (is equal "#11ff44" (tuatara.display:face-attribute (nth 241 faces) :fg))
           (setf walked 0)
           (tuatara.display:set-face-attributes :mode-line-sign-idle
                                                :fg (tuatara.display:face-attribute :mode-line-sign-idle :fg))
           (tuatara.terminal-emulator::terminal-tick nil)
           (is = 0 walked "~d faces coloured again after a face changed" walked))
      (sb-int:unencapsulate 'tuatara.display:add-face 'walked)
      (tuatara.display:apply-theme theme))))

(defun test-look-faces (fg bg &optional inverse)
  "The faces TERMINAL-FACES gives a cell of palette colours FG and BG (NIL for the terminal's own), reversed when
INVERSE."
  (let ((look (tuatara.terminal-emulator::make-look
               (if fg (tuatara.terminal-emulator::palette-code fg) 0)
               (if bg (tuatara.terminal-emulator::palette-code bg) 0)
               (if inverse (tuatara.terminal-emulator::look-bit :inverse) 0))))
    (tuatara.terminal-emulator::terminal-faces look)))

(defun test-faces-contrast (faces)
  "The contrast of the text and ground colours FACES show."
  (flet ((colour (kind) (find-if #'identity (mapcar (lambda (face) (tuatara.display:face-attribute face kind)) faces))))
    (tuatara.display:contrast-ratio (colour :fg) (colour :bg))))

(define-test (terminal unreadable-colours-are-drawn-readable)
  ;; ls colours a directory anyone may write to blue on green (ow=34;42); under Ao that is about 1.1:1; the window's text or ground colour stands in for the text
  (let ((theme tuatara.display:*current-theme*))
    (unwind-protect
         (dolist (name '(tuatara.defaults::ao-dark tuatara.defaults::ao-light))
           (tuatara.display:apply-theme name)
           (let ((faces (test-look-faces 4 2)))
             (true (>= (test-faces-contrast faces) 3) "~a: blue on green still ~,2f:1" name (test-faces-contrast faces))
             ;; the ground stays the program's
             (is eq :colour-bg-2 (second faces)))
           ;; a pair that reads well is as the program chose it
           (is equal '(:colour-fg-7 :colour-bg-0) (test-look-faces 7 0))
           ;; the terminal's own colour on either side: unknown, left alone
           (is equal '(:colour-fg-2) (test-look-faces 2 nil))
           (is equal '(:colour-bg-2) (test-look-faces nil 2))
           ;; reversed video is left alone
           (is eq :colour-fg-4 (first (test-look-faces 4 2 t))))
      (tuatara.display:apply-theme theme))))

(define-test (terminal readable-faces-cached-and-follow-the-theme)
  ;; the faces of a look are the same twice, and worked out again for the theme put in force
  (let ((theme tuatara.display:*current-theme*))
    (unwind-protect
         (progn
           (tuatara.display:apply-theme 'tuatara.defaults::ao-dark)
           (let ((first (test-look-faces 4 2)))
             (is eq first (test-look-faces 4 2))
             (tuatara.display:apply-theme 'tuatara.defaults::ao-light)
             (let ((second (test-look-faces 4 2)))
               (isnt eq first second)
               (true (>= (test-faces-contrast second) 3)))))
      (tuatara.display:apply-theme theme))))

(define-test (terminal look-faces-bounded)
  ;; a program choosing a new true colour for every character fills the faces kept for looks no further than
  ;; *terminal-looks-kept*
  (let ((text (with-output-to-string (out)
                (dotimes (i 100000)
                  (format out "~c[38;2;~d;~d;~dm~c[48;2;~d;~d;~dmx" #\Escape
                          (ldb (byte 8 16) i) (ldb (byte 8 8) i) (ldb (byte 8 0) i)
                          #\Escape (ldb (byte 8 0) i) (ldb (byte 8 8) i) (ldb (byte 8 16) i))))))
    (is = 100000 (length (tuatara.terminal-emulator:ansi-pieces text)))
    (true (<= (hash-table-count (cdr tuatara.terminal-emulator::*terminal-look-faces*))
              tuatara.terminal-emulator::*terminal-looks-kept*))))

(define-modal-test (terminal normal-state-as-text)
  ;; C-\ stops typing: the screen stands still as text, keys move point there
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "e c h o SPC s t i l l RET" (list :until (buffer-holding "still"))
                              "C-\\" "k k"))
    (declare (ignore f))
    (let ((buffer (session-buffer editor)))
      (is eq :support (tuatara.defaults::buffer-modal-class buffer))
      (true (tuatara.buffer:buffer-local buffer 'tuatara.terminal-emulator::terminal-history-view))
      (false (search "kk" (tuatara.buffer:buffer-string buffer))))))

(define-test (terminal history-in-normal-state)
  ;; stopping typing shows the whole history as text, colours and all, point on the cursor's line
  (let ((history nil))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                "p r i n t f SPC ' \\ 0 3 3 [ 3 1 m r e d - l i n e \\ 0 3 3 [ 0 m \\ n ' ; SPC s e q SPC 1 SPC 3 0 0 RET"
                                (list :until (buffer-holding (format nil "~%300~%")))
                                "C-\\"
                                (list :until (buffer-holding "red-line"))
                                (list :until (lambda (b)
                                               (setf history (list (tuatara.buffer:buffer-string b)
                                                                   (tuatara.buffer:buffer-line-number b (tuatara.buffer:buffer-point b))
                                                                   (tuatara.buffer:buffer-line-count b)
                                                                   (let ((at (search "red-line"
                                                                                     (tuatara.buffer:buffer-string b)
                                                                                     :from-end t)))
                                                                     (and at (tuatara.defaults::made-spans-between b at (+ at 8))))))
                                               t))
                                "i"
                                (list :until (lambda (b) (not (search "red-line" (tuatara.buffer:buffer-string b))))))
                          :height 12)
      (declare (ignore f))
      (destructuring-bind (text line lines spans) history
        ;; every line, those gone up off the screen too
        (true (search (format nil "~%1~%2~%3~%") text))
        (true (search (format nil "~%150~%") text))
        (true (>= lines 300))
        ;; the colours kept
        (true (find-if (lambda (span) (member :colour-fg-1 (third span))) spans))
        ;; point where the program's cursor was: on the prompt after 300
        (true (> line 300)))
      ;; typing again: the screen as it is, not the history
      (let ((buffer (session-buffer editor)))
        (is eq :insert (tuatara.defaults::modal-state buffer))
        (true (< (tuatara.buffer:buffer-line-count buffer) 20))))))

(define-test (terminal toggled-to-from-its-history-view)
  ;; terminal-toggle from another window selects the terminal in its history view and types into it again
  (let ((after nil))
    (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                            "C-\\" (list :until (buffer-holding "$"))
                            (list :do (lambda (buffer) (declare (ignore buffer)) (tuatara.defaults::other-window)))
                            (list :do (lambda (buffer)
                                        (declare (ignore buffer))
                                        (tuatara.terminal-emulator::terminal-toggle)))
                            (list :do (lambda (buffer)
                                        (setf after (list (tuatara.terminal-emulator::terminal-typing-p buffer)
                                                          (tuatara.buffer:buffer-local
                                                           buffer 'tuatara.terminal-emulator::terminal-history-view))))))
                      :place :bottom :height 30)
    (is equal '(t nil) after)))

(define-test (terminal history-view-without-modal-editing)
  ;; with modal editing off, the history view all the same: Emacs's keys move there, nothing
  ;; goes to the shell; RET copies what is selected and types into it again
  (let ((tuatara-user:*modal-editing* nil) (copied nil))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                "e c h o SPC h i s t o r y - 4 2 RET" (list :until (buffer-holding "history-42"))
                                "C-\\" (list :until (lambda (b) (declare (ignore b))
                                                       (tuatara.frontend.fake:fake-frame-showing
                                                        (tuatara.command:editor-frontend tuatara.command:*editor*) "its history as text")))
                                "C-p C-p C-a C-SPC C-e RET"
                                (list :until (lambda (b) (declare (ignore b))
                                               (setf copied (princ-to-string (first (tuatara.command:editor-kill-ring tuatara.command:*editor*))))
                                               t))))
      (true (tuatara.frontend.fake:fake-frame-showing f "Terminal history"))
      (let ((buffer (session-buffer editor)))
        (false (tuatara.buffer:buffer-local buffer 'tuatara.terminal-emulator::terminal-history-view))
        (true (search "history-42" copied))))))

(define-test (terminal c-g-stops-typing)
  ;; C-g leaves typing as C-\ does, as it leaves INSERT state anywhere
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$")) "C-g"))
    (declare (ignore f))
    (true (tuatara.buffer:buffer-local (session-buffer editor) 'tuatara.terminal-emulator::terminal-history-view))))

(define-test (terminal c-g-to-the-program-when-not-kept)
  ;; C-g left out of the kept keys goes to the program, C-\ still stopping typing
  (let ((tuatara-user:*terminal-editor-keys* (remove "C-g" tuatara-user:*terminal-editor-keys* :test #'string=)))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                "c a t SPC - v RET" (list :until (buffer-holding "cat -v"))
                                "C-g RET" (list :until (buffer-holding "^G"))))
      (declare (ignore f))
      (let ((buffer (session-buffer editor)))
        (true (search "^G" (tuatara.buffer:buffer-string buffer)))
        (is eq :insert (tuatara.defaults::modal-state buffer))))))

(define-test (terminal escape-follows-escape-quits)
  ;; with *escape-quits* Escape stops typing as C-g does; without, it goes to the program
  (let ((tuatara-user:*escape-quits* t))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$")) "ESC"))
      (declare (ignore f))
      (true (tuatara.buffer:buffer-local (session-buffer editor) 'tuatara.terminal-emulator::terminal-history-view))))
  (let ((tuatara-user:*escape-quits* nil))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$")) "ESC"))
      (declare (ignore f))
      (is eq :insert (tuatara.defaults::modal-state (session-buffer editor)))))
  ;; and C-q ESC gives the program its Escape all the same: cat -v shows it as ^[
  (let ((tuatara-user:*escape-quits* t))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                "c a t SPC - v RET" (list :until (buffer-holding "cat -v"))
                                "C-q ESC RET" (list :until (buffer-holding "^["))))
      (declare (ignore f))
      (true (search "^[" (tuatara.buffer:buffer-string (session-buffer editor))))
      (is eq :insert (tuatara.defaults::modal-state (session-buffer editor))))))

(define-test (terminal kept-keys-sent-with-c-q)
  ;; C-q sends the next key whatever it is: cat -v shows C-g and C-x as it got them
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "c a t SPC - v RET" (list :until (buffer-holding "cat -v"))
                              "C-q C-g C-q C-x RET" (list :until (buffer-holding "^G^X"))))
    (declare (ignore f))
    (let ((buffer (session-buffer editor)))
      (true (search "^G^X" (tuatara.buffer:buffer-string buffer)))
      (is eq :insert (tuatara.defaults::modal-state buffer)))))

(define-test (terminal fits-its-window)
  ;; the shell is told the window's size, and the new one when it changes
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "s t t y SPC s i z e RET" (list :until (buffer-holding "12 80"))
                              "C-x 2" "s t t y SPC s i z e RET" (list :until (buffer-holding "6 80")))
                        :width 80 :height 14)
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search "12 80" text))
      (true (search "6 80" text)))))

(define-test (terminal exit-kills-the-buffer)
  ;; the shell ending kills its buffer, saying how it ended
  (let ((f (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                                   "e x i t SPC 3 RET"
                                   (list :until (lambda (b)
                                                  (not (uiop:string-prefix-p "*terminal*"
                                                                             (tuatara.buffer:buffer-name b)))))))))
    (true (tuatara.frontend.fake:fake-frame-showing f "*terminal* ended (exit 3)"))
    (false (tuatara.buffer:find-buffer "*terminal*"))
    (is = 0 (hash-table-count tuatara.terminal-emulator::*emulators*))))

(define-test (terminal ends-with-its-program)
  ;; the shell ending kills its buffer though a program it left, deaf to the terminal closing, holds it; that
  ;; program is ended
  (let* ((text "")
         (f (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "left"))
                                    (list :do (lambda (b) (setf text (tuatara.buffer:buffer-string b))))
                                    (list :until (lambda (b)
                                                   (not (uiop:string-prefix-p "*terminal*"
                                                                              (tuatara.buffer:buffer-name b))))))
                              :program '("sh" "-c" "(trap '' HUP; exec sleep 30) & echo left $!; sleep 1; exit 0")))
         (left (numbers-after "left" text)))
    (true (tuatara.frontend.fake:fake-frame-showing f "*terminal* ended (exit 0)"))
    (true left)
    (when left
      (true (tuatara.runtime:wait-until (lambda () (not (pid-alive-p left))) 10))
      (ignore-errors (sb-posix:kill left sb-posix:sigkill)))))

(defun terminal-windows (editor)
  "EDITOR's windows showing a terminal."
  (remove-if-not (lambda (w)
                   (uiop:string-prefix-p "*terminal*" (tuatara.buffer:buffer-name (tuatara.display:window-buffer w))))
                 (tuatara.command:editor-windows editor)))

(define-test (terminal shown-where-said)
  ;; at the bottom, a third of the screen; on the left, beside the rest
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))) :place :bottom :height 30)
    (declare (ignore f))
    (let* ((windows (tuatara.command:editor-windows editor))
           (terminal (first (terminal-windows editor)))
           (other (find terminal windows :test-not #'eq)))
      (is = 2 (length windows))
      (true (> (tuatara.display:area-top terminal) (tuatara.display:area-top other)))
      (true (<= 6 (tuatara.display:area-height terminal) 12))
      (is eq terminal (tuatara.command:editor-window editor))))
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))) :place :left :width 100)
    (declare (ignore f))
    (let* ((terminal (first (terminal-windows editor)))
           (other (find terminal (tuatara.command:editor-windows editor) :test-not #'eq)))
      (true (< (tuatara.display:area-left terminal) (tuatara.display:area-left other))))))

(defun typed-command (name)
  "The keys typing M-x NAME RET."
  (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string name)))

(define-test (terminal placed-where-asked)
  ;; terminal-left, -right, -top, -bottom and -full each open a new terminal there, whatever *terminal-place* says
  (multiple-value-bind (f editor)
      (terminal-session (list (typed-command "terminal-right") (list :until (buffer-holding "$"))
                              (typed-command "terminal-top") (list :until (buffer-holding "$"))
                              (typed-command "terminal-left") (list :until (buffer-holding "$")))
                        :place :bottom :width 120 :height 40)
    (declare (ignore f))
    (let* ((terminals (terminal-windows editor))
           (left (find "*terminal*<3>" terminals
                       :key (lambda (w) (tuatara.buffer:buffer-name (tuatara.display:window-buffer w)))
                       :test #'string=))
           (right (find "*terminal*" terminals
                        :key (lambda (w) (tuatara.buffer:buffer-name (tuatara.display:window-buffer w)))
                        :test #'string=))
           (top (find "*terminal*<2>" terminals
                      :key (lambda (w) (tuatara.buffer:buffer-name (tuatara.display:window-buffer w)))
                      :test #'string=)))
      (is = 3 (length terminals))
      (is = 4 (length (tuatara.command:editor-windows editor)))
      (true (and left right top))
      (when (and left right top)
        (is = 0 (tuatara.display:area-left left))
        ;; at the side half the screen wide (*terminal-width*), at the top 0.3 of its height (*terminal-size*)
        (true (<= 55 (tuatara.display:area-width left) 62) "~d" (tuatara.display:area-width left))
        (true (<= 9 (tuatara.display:area-height top) 13) "~d" (tuatara.display:area-height top))
        (true (> (tuatara.display:area-left right) (tuatara.display:area-left left)))
        (is = 0 (tuatara.display:area-top top))
        ;; the one opened last selected, typing there
        (is eq left (tuatara.command:editor-window editor)))))
  ;; -full in the selected window, -bottom below everything; neither moves *terminal-place*'s window
  (multiple-value-bind (f editor)
      (terminal-session (list (typed-command "terminal-full") (list :until (buffer-holding "$"))
                              (typed-command "terminal-bottom") (list :until (buffer-holding "$")))
                        :place :right :width 120 :height 40)
    (declare (ignore f))
    (let ((windows (tuatara.command:editor-windows editor)))
      (is = 2 (length windows))
      (is = 2 (length (terminal-windows editor)))
      (true (> (tuatara.display:area-top (tuatara.command:editor-window editor))
               (tuatara.display:area-top (find (tuatara.command:editor-window editor) windows :test-not #'eq)))))))

(define-test (terminal toggled)
  ;; made when there is none, hidden from inside it, shown again: the same terminal, still running
  (let ((emulators '()))
    (multiple-value-bind (f editor)
        (terminal-session (list "M-x t e r m i n a l - t o g g l e RET" (list :until (buffer-holding "$"))
                                "e c h o SPC k e p t - $ ( ( 4 0 + 2 ) ) RET" (list :until (buffer-holding "kept-42"))
                                (list :until (lambda (b) (declare (ignore b))
                                               (push (copy-list (alexandria:hash-table-values tuatara.terminal-emulator::*emulators*)) emulators)
                                               t))
                                "M-x t e r m i n a l - t o g g l e RET"
                                (list :until (lambda (b) (declare (ignore b))
                                               (push (length (terminal-windows tuatara.command:*editor*)) emulators)
                                               t))
                                "M-x t e r m i n a l - t o g g l e RET" (list :until (buffer-holding "kept-42"))
                                (list :until (lambda (b) (declare (ignore b))
                                               (push (copy-list (alexandria:hash-table-values tuatara.terminal-emulator::*emulators*)) emulators)
                                               t)))
                          :place :bottom :height 30)
      (declare (ignore f))
      (destructuring-bind (shown-again hidden-windows running) emulators
        ;; hidden: no window shows it, its program going on
        (is = 0 hidden-windows)
        (is = 1 (length running))
        ;; shown again, selected, typed into, the same program and screen
        (is equal running shown-again)
        (true (uiop:string-prefix-p "*terminal*" (tuatara.buffer:buffer-name (session-buffer editor))))
        (is eq :insert (tuatara.defaults::modal-state (session-buffer editor)))))))

(define-test (terminal hidden-not-drawn)
  ;; a hidden terminal's program goes on writing with nothing drawn; shown again, all it wrote is there
  (let ((refreshed nil) (start 0))
    (multiple-value-bind (f editor)
        (unwind-protect
             (terminal-session (list "M-x t e r m i n a l - t o g g l e RET" (list :until (buffer-holding "$"))
                                     "s l e e p SPC 0 . 5 ; SPC e c h o SPC d o n e - $ ( ( 1 5 0 * 2 ) ) RET"
                                     "M-x t e r m i n a l - t o g g l e RET"
                                     (list :do (lambda (b)
                                                 (declare (ignore b))
                                                 (setf start (get-internal-real-time) refreshed 0)
                                                 (sb-int:encapsulate
                                                  'tuatara.terminal-emulator::terminal-refresh 'hidden
                                                  (lambda (function &rest arguments)
                                                    (incf refreshed)
                                                    (apply function arguments)))))
                                     (list :until (lambda (b)
                                                    (declare (ignore b))
                                                    (> (tuatara.runtime:seconds-since start) 1.5)))
                                     (list :do (lambda (b)
                                                 (declare (ignore b))
                                                 (sb-int:unencapsulate
                                                  'tuatara.terminal-emulator::terminal-refresh 'hidden)))
                                     "M-x t e r m i n a l - t o g g l e RET" (list :until (buffer-holding "done-300")))
                               :place :bottom :height 30)
          (sb-int:unencapsulate 'tuatara.terminal-emulator::terminal-refresh 'hidden))
      (declare (ignore f))
      (is = 0 refreshed)
      (true (search "done-300" (tuatara.buffer:buffer-string (session-buffer editor)))))))

(defun copied (text)
  "A step of TERMINAL-SESSION: TEXT copied, first on the kill ring."
  (list :do (lambda (buffer) (declare (ignore buffer)) (tuatara.defaults::push-kill text))))

(define-test (terminal pasted-marked-and-safe)
  ;; a program that asks for pastes marked gets them so, the paste's Escape taken out
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (copied (format nil "one~ctwo~%" #\Escape))
                              (list :until (buffer-holding "ready"))
                              "C-V" (list :until (buffer-holding "two"))
                              "RET" (list :until (buffer-holding "201~")))
                        :program '("sh" "-c" "printf '\\033[?2004hready\\n'; stty -echo; cat -v"))
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search "^[[200~onetwo" text))
      (true (search "^[[201~" text)))))

(define-test (terminal pasted-end-marker-taken-out)
  ;; a paste holding the end of a marked paste, by Escape or by the one character CSI, cannot end it early
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET"
                              (copied (format nil "a~c[201~~b~cc~%" #\Escape (code-char #x9b)))
                              (list :until (buffer-holding "ready"))
                              "C-V" (list :until (buffer-holding "bc"))
                              "RET" (list :until (buffer-holding "201~")))
                        :program '("sh" "-c" "printf '\\033[?2004hready\\n'; stty -echo; cat -v"))
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search "^[[200~a[201~bc" text) "~a" text))))

(define-test (terminal pasted-into-the-outer-terminal)
  ;; text pasted into the terminal Tuatara runs in goes to the program, marked and made safe
  ;; as any paste there, never typed as keys
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                              (list :do (lambda (buffer)
                                          (declare (ignore buffer))
                                          (tuatara.frontend.fake:fake-queue-event
                                           (tuatara.command:editor-frontend tuatara.command:*editor*)
                                           (tuatara.frontend:make-event :paste :text
                                                                        (format nil "one~c:two~%" #\Escape)))))
                              (list :until (buffer-holding "two"))
                              "RET" (list :until (buffer-holding "201~")))
                        :program '("sh" "-c" "printf '\\033[?2004hready\\n'; stty -echo; cat -v"))
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search "^[[200~one:two" text))
      (true (search "^[[201~" text)))))

(define-test (terminal pasted-lines-wait-for-ret)
  ;; pasted into the shell, its lines are run only when RET is pressed
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET"
                              (copied (format nil "echo pasted-~a~%echo pasted-~a" "one" "two"))
                              (list :until (buffer-holding "$"))
                              "C-V" (list :until (buffer-holding "echo pasted-two"))
                              (list :do (lambda (buffer)
                                          (false (search (format nil "~%pasted-one")
                                                         (tuatara.buffer:buffer-string buffer)))))
                              "RET" (list :until (buffer-holding (format nil "~%pasted-two")))))
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search (format nil "~%pasted-one") text))
      (true (search (format nil "~%pasted-two") text)))))

(define-test (terminal pasted-from-the-history-view)
  ;; C-y there pastes and types into the terminal again
  (multiple-value-bind (f editor)
      (let ((tuatara-user:*modal-editing* nil))
        (terminal-session (list "M-x t e r m i n a l RET" (copied "echo from-history")
                                (list :until (buffer-holding "$"))
                                "C-g" "C-y" (list :until (buffer-holding "echo from-history"))
                                "RET" (list :until (buffer-holding (format nil "~%from-history"))))))
    (declare (ignore f))
    (let ((buffer (session-buffer editor)))
      (true (search (format nil "~%from-history") (tuatara.buffer:buffer-string buffer)))
      (true (tuatara.terminal-emulator::terminal-typing-p buffer)))))

(define-test (terminal follows-directory-and-title)
  ;; the program's cd and its title, in the buffer's directory and the mode line
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                              (list :until (lambda (buffer)
                                             (equal "/usr/" (tuatara.buffer:buffer-local buffer :directory)))))
                        :width 120
                        :program '("sh" "-c" "printf '\\033]2;a-title\\007ready\\n'; cd /usr; exec cat"))
    (let ((buffer (session-buffer editor)))
      (is equal "/usr/" (tuatara.buffer:buffer-local buffer :directory))
      (is equal "/usr/" (tuatara.defaults::buffer-directory buffer))
      (true (tuatara.frontend.fake:fake-frame-showing f "*terminal*" "a-title" "/usr/")))))

(define-test (terminal mouse-to-a-program-that-tracks-it)
  ;; a click at the screen's fourth column, third row, as the program asked to hear of it
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                              '(:mouse :down-mouse-1 3 2) '(:mouse :up-mouse-1 3 2)
                              (list :until (buffer-holding "3m")))
                        :program '("sh" "-c" "printf '\\033[?1000h\\033[?1006hready\\n'; stty -echo -icanon; exec cat -v"))
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search "^[[<0;4;3M^[[<0;4;3m" text) "the program read ~s" text))))

(define-test (terminal wheel-as-keys-in-full-screen)
  ;; a full-screen program that does not track the mouse: the wheel is the up key, three times
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                              '(:mouse :wheel-up 3 2) (list :until (buffer-holding "^[[A^[[A^[[A")))
                        :program '("sh" "-c" "printf '\\033[?1049hready\\n'; stty -echo -icanon; exec cat -v"))
    (declare (ignore f))
    (true (search "^[[A^[[A^[[A" (tuatara.buffer:buffer-string (session-buffer editor))))))

(define-test (terminal wheel-up-shows-the-history)
  ;; the shell, which does not track the mouse: the wheel up goes into the history view
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              '(:mouse :wheel-up 3 2)
                              (list :until (lambda (buffer) (not (tuatara.terminal-emulator::terminal-typing-p buffer))))))
    (declare (ignore f))
    (false (tuatara.terminal-emulator::terminal-typing-p (session-buffer editor)))))

(define-test (terminal addresses-found)
  (is equal '("https://example.org/a_(b)" "http://x.y/z" "file:///tmp/f")
      (mapcar (lambda (text) (apply #'subseq "see https://example.org/a_(b). and (http://x.y/z), file:///tmp/f'" text))
              (tuatara.terminal-emulator::text-urls "see https://example.org/a_(b). and (http://x.y/z), file:///tmp/f'"))))

(define-test (terminal addresses-end-where-core-ends-them)
  ;; a terminal's addresses end as core's address pattern ends them: at a character RFC 3986 does not let one hold
  (is equal '((0 14) (20 32))
      (tuatara.terminal-emulator::text-urls "https://x.nz/a|b or FILE:///tmp/ōtaki")))

(define-test (terminal links-underlined-and-opened)
  ;; a link a program wrote (OSC 8) and an address written: underlined; C-click on the
  ;; first, to a file here, opens it in Tuatara
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "linked.txt" dir))))
      (with-open-file (out file :direction :output :if-exists :supersede) (write-line "linked file" out))
      (multiple-value-bind (f editor)
          (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                                  (list :do (lambda (buffer)
                                              (let ((emulator (tuatara.buffer:buffer-local buffer :emulator)))
                                                (is equal (format nil "file://~a" file)
                                                    (tuatara.terminal-emulator::terminal-link-at buffer emulator 1 0))
                                                (is equal "https://example.org/x"
                                                    (tuatara.terminal-emulator::terminal-link-at buffer emulator 12 1))
                                                (false (tuatara.terminal-emulator::terminal-link-at buffer emulator 3 1))
                                                ;; the library held a while by its reader: the link not waited for
                                                (let* ((held (sb-thread:make-semaphore))
                                                       (release (sb-thread:make-semaphore))
                                                       (holder (sb-thread:make-thread
                                                                (lambda ()
                                                                  (sb-thread:with-mutex
                                                                      ((tuatara.terminal-emulator::emulator-lock emulator))
                                                                    (sb-thread:signal-semaphore held)
                                                                    (sb-thread:wait-on-semaphore release))))))
                                                  (sb-thread:wait-on-semaphore held)
                                                  (let ((asker (sb-thread:make-thread
                                                                (lambda ()
                                                                  (tuatara.terminal-emulator::emulator-link emulator 1 0)))))
                                                    (is eq nil (sb-thread:join-thread asker :timeout 2 :default :waited))
                                                    (sb-thread:signal-semaphore release)
                                                    (sb-thread:join-thread holder)
                                                    (sb-thread:join-thread asker :default nil)))
                                                ;; underlined: the link's text, at the start, and the address on the
                                                ;; next row
                                                (multiple-value-bind (octets spans)
                                                    (tuatara.terminal-emulator::terminal-shown-text (tuatara.buffer:buffer-local buffer 'tuatara.terminal-emulator::terminal-rows)
                                                                                           (tuatara.buffer:buffer-local buffer 'tuatara.terminal-emulator::terminal-looks) nil 0)
                                                  (let ((text (tuatara.text:octets-string octets)))
                                                  (let ((links (remove-if-not (lambda (span)
                                                                                (member :link (third span))) spans)))
                                                    (true (find 0 links :key #'first))
                                                    (true (find (search "https://example.org/x" text) links
                                                                :key #'first))))))))
                                  '(:mouse :down-mouse-1 1 0 :ctrl t)
                                  ;; asked first, the file it leads to named beside the question while it is open
                                  (list :until #'question-asked) (list :until (frame-showing file)) "y"
                                  (list :until (lambda (buffer)
                                                 (equal "linked.txt" (tuatara.buffer:buffer-name buffer)))))
                            :width 250
                            :program (list "sh" "-c" (format nil "printf '\\033]8;;file://~a\\033\\\\name\\033]8;;\\033\\\\\\nsee: https://example.org/x.\\nready\\n'; exec cat" file)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Open this file in Tuatara?"))
        (is equal "linked.txt" (tuatara.buffer:buffer-name (session-buffer editor)))))))

(defun question-asked (buffer)
  "A function for TERMINAL-SESSION's :until: true once something is asked, in
the minibuffer or by a key in the echo area (Y-OR-N-P*)."
  (declare (ignore buffer))
  (or (tuatara.command:editor-minibuffer-active tuatara.command:*editor*)
      tuatara.command::*key-question*))

(defun frame-showing (text)
  "A function for TERMINAL-SESSION's :until: true once the session's frame
shows TEXT, which has no spaces (a path), whole or wrapped onto the rows
after, each begun with the soft wrap sign."
  (lambda (buffer)
    (declare (ignore buffer))
    (some (lambda (screen)
            (search text (remove-if (lambda (c) (member c '(#\Space #\↪)))
                                    (apply #'concatenate 'string (coerce screen 'list)))))
          (tuatara.frontend.fake::fake-history
           (tuatara.command::frame-frontend (tuatara.command::editor-frame tuatara.command:*editor*))))))

(defun file-link-program (file)
  "A program for TERMINAL-SESSION writing a link (OSC 8) to FILE that shows a
web address, then ready, and reading what is typed."
  (list "sh" "-c" (format nil "printf '\\033]8;;file://~a\\033\\\\https://example.org/\\033]8;;\\033\\\\\\nready\\n'; exec cat" file)))

(define-test (terminal link-message-stays-after-the-release)
  ;; Control held as the button is let go after a click on a link: the link's answer stays, nothing said of the release
  (let ((f (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                                   '(:mouse :down-mouse-1 1 0 :ctrl t) '(:mouse :up-mouse-1 1 0 :ctrl t))
                             :program (list "sh" "-c" "printf '\\033]8;;file://elsewhere.example/x\\033\\\\name\\033]8;;\\033\\\\\\nready\\n'; exec cat"))))
    (true (search "is no file of this computer" (tuatara.frontend.fake:fake-screen-line f 11)))
    (false (tuatara.frontend.fake:fake-frame-showing f "is undefined"))))

(define-test (terminal file-link-asks-first)
  ;; a link showing a web address but leading to a file: the file named, nothing opened on no
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "other.txt" dir))))
      (with-open-file (out file :direction :output :if-exists :supersede) (write-line "other file" out))
      (multiple-value-bind (f editor)
          (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                                  '(:mouse :down-mouse-1 1 0 :ctrl t)
                                  (list :until #'question-asked) (list :until (frame-showing file)) "n"
                                  (list :until (lambda (buffer) (declare (ignore buffer)) (not (question-asked nil)))))
                            :width 250 :program (file-link-program file))
        (true (tuatara.frontend.fake:fake-frame-showing f "Open this file in Tuatara?"))
        (true (uiop:string-prefix-p "*terminal*" (tuatara.buffer:buffer-name (session-buffer editor))))
        (false (find "other.txt" tuatara.buffer:*buffers* :key #'tuatara.buffer:buffer-name :test #'equal))))))

(define-test (terminal file-link-in-a-safe-directory-opened-safely)
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "other.txt" dir)))
          (tuatara-user:*untrusted-directories* (list (namestring dir))))
      (with-open-file (out file :direction :output :if-exists :supersede) (write-line "other file" out))
      (multiple-value-bind (f editor)
          (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                                  '(:mouse :down-mouse-1 1 0 :ctrl t)
                                  (list :until #'question-asked) "y"
                                  (list :until (lambda (buffer) (equal "other.txt" (tuatara.buffer:buffer-name buffer)))))
                            :width 250 :program (file-link-program file))
        (declare (ignore f))
        (let ((buffer (session-buffer editor)))
          (is equal "other.txt" (tuatara.buffer:buffer-name buffer))
          (true (tuatara.io:safe-visit-p buffer)))))))

(define-test (terminal starts-at-home-from-another-machine)
  ;; from a buffer standing in a directory on another machine, the shell starts at home, saying so
  (let ((place (tuatara.buffer:make-buffer "*there*")))
    (setf (tuatara.buffer:buffer-local place :directory) "/ssh:box:/srv/")
    (unwind-protect
         (multiple-value-bind (f editor)
             (terminal-session (list (list :do (lambda (buffer) (declare (ignore buffer))
                                                 (tuatara.command:show-buffer place)))
                                     "M-x t e r m i n a l RET" (list :until (buffer-holding "at:")))
                               :width 120 :program '("sh" "-c" "echo at:$(pwd)/; exec cat"))
           (true (search (format nil "at:~a" (tuatara.io:home-directory))
                         (tuatara.buffer:buffer-string (session-buffer editor))))
           (true (tuatara.frontend.fake:fake-frame-showing f "on another machine")))
      (tuatara.buffer:kill-buffer place))))

(define-test (terminal starts-at-home-from-a-safe-visit)
  ;; from a file opened safely, or a directory of *safe-directories*: the shell starts at home
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "evidence.txt" dir)))
          (home (tuatara.io:home-directory)))
      (with-open-file (out file :direction :output :if-exists :supersede) (write-line "evidence" out))
      (with-open-file (out (merge-pathnames "plain.txt" dir) :direction :output :if-exists :supersede)
        (write-line "plain" out))
      (flet ((started (steps)
               (multiple-value-bind (f editor)
                   (terminal-session (append steps
                                             (list "M-x t e r m i n a l RET" (list :until (buffer-holding "at:"))))
                                     :width 120 :program '("sh" "-c" "echo at:$(pwd)/; exec cat"))
                 (let ((buffer (session-buffer editor)))
                   (true (search (format nil "at:~a" home) (tuatara.buffer:buffer-string buffer)))
                   (is equal home (tuatara.buffer:buffer-local buffer :directory))
                   (true (tuatara.frontend.fake:fake-frame-showing f "home directory"))))))
        (started (list (list :do (lambda (buffer) (declare (ignore buffer)) (tuatara.defaults::visit-path file :safe t)))))
        ;; a buffer standing in a directory of *safe-directories*
        (let ((tuatara-user:*untrusted-directories* (list (namestring dir)))
              (place (tuatara.buffer:make-buffer "*in-the-evidence*")))
          (setf (tuatara.buffer:buffer-local place :directory) (namestring dir))
          (unwind-protect
               (started (list (list :do (lambda (buffer) (declare (ignore buffer))
                                          (tuatara.command:show-buffer place)))))
            (tuatara.buffer:kill-buffer place)))
        ;; elsewhere, the buffer's own directory
        (multiple-value-bind (f editor)
            (terminal-session (list (list :do (lambda (buffer) (declare (ignore buffer))
                                                (tuatara.defaults::visit-path (namestring (merge-pathnames "plain.txt" dir)))))
                                    "M-x t e r m i n a l RET" (list :until (buffer-holding "at:")))
                              :width 120 :program '("sh" "-c" "echo at:$(pwd)/; exec cat"))
          (declare (ignore f))
          (true (search (format nil "/~a/" (car (last (pathname-directory dir))))
                        (tuatara.buffer:buffer-local (session-buffer editor) :directory))))))))

(define-test (terminal multi-line-paste-asks-when-not-marked)
  ;; a program that does not ask for pastes marked: lines pasted only after asking
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (copied (format nil "first-pasted~%second-pasted~%"))
                              (list :until (buffer-holding "ready"))
                              "C-V" (list :until #'question-asked) "n RET"
                              (list :until (lambda (buffer) (declare (ignore buffer)) (not (question-asked nil))))
                              (list :do (lambda (buffer)
                                          (false (search "first-pasted" (tuatara.buffer:buffer-string buffer)))))
                              "C-V" (list :until #'question-asked) "y RET"
                              (list :until (buffer-holding "second-pasted")))
                        :program '("sh" "-c" "stty -echo; printf 'ready\\n'; exec cat"))
    (true (tuatara.frontend.fake:fake-frame-showing f "Paste 2 lines?"))
    (false (tuatara.frontend.fake:fake-frame-showing f "go on?") "the reason in the details, not the prompt")
    (true (search (format nil "first-pasted~%second-pasted") (tuatara.buffer:buffer-string (session-buffer editor))))))

(define-test (terminal search-cancelled-is-forgotten)
  ;; C-s, then typing again before the history is in: viewing the history later asks nothing
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "last-line"))
                              "C-s" "i"
                              (list :until #'tuatara.terminal-emulator::terminal-typing-p)
                              "C-g"
                              (list :until (lambda (buffer)
                                             (and (not (tuatara.terminal-emulator::terminal-typing-p buffer))
                                                  ;; the history in, not the screen alone
                                                  (> (tuatara.buffer:buffer-line-count buffer) 1000))))
                              ;; a few ticks more, in which a search left over would begin
                              (list :do (lambda (buffer) (declare (ignore buffer)) (sleep 0.3))))
                        :program '("sh" "-c" "seq 1 300000; echo last-line; exec cat"))
    (declare (ignore f))
    (false (tuatara.command:editor-minibuffer-active editor))
    (false (tuatara.terminal-emulator::terminal-typing-p (session-buffer editor)))))

(define-test (terminal refused-place-leaves-no-buffer)
  ;; a size that cannot be: refused, and no terminal buffer left behind
  (let ((tuatara-user:*terminal-size* 0))
    (true (tuatara.frontend.fake:fake-frame-showing (terminal-session (list "M-x t e r m i n a l RET") :place :bottom)
                                                    "is no size")))
  (false (find-if (lambda (buffer) (uiop:string-prefix-p "*terminal*" (tuatara.buffer:buffer-name buffer)))
                  tuatara.buffer:*buffers*))
  (is = 0 (hash-table-count tuatara.terminal-emulator::*emulators*)))

(defun history-shown (buffer)
  "A function for TERMINAL-SESSION's :until: true once BUFFER, a terminal, is
in its history view and shows the history read."
  (and (not (tuatara.terminal-emulator::terminal-typing-p buffer))
       (not (tuatara.buffer:buffer-local buffer 'tuatara.terminal-emulator::terminal-was-typing))
       (null (tuatara.buffer:buffer-local buffer 'tuatara.terminal-emulator::terminal-history))))

(define-test (terminal link-found-in-the-history)
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                              "C-g" (list :until (lambda (buffer) (not (tuatara.terminal-emulator::terminal-typing-p buffer))))
                              (list :until #'history-shown)
                              (list :do (lambda (buffer)
                                          (is equal "https://example.org/y"
                                              (tuatara.terminal-emulator::terminal-history-link-at
                                               buffer (+ (tuatara.buffer:buffer-goto-line buffer 1) 8))))))
                        :program '("sh" "-c" "printf 'a line\\nsee at https://example.org/y\\nready\\n'; exec cat"))
    (declare (ignore f editor))))

(define-test (terminal written-link-found-in-the-history-after-a-resize)
  ;; a link a program wrote (OSC 8), in the history view: found on its line though the screen was laid out again
  ;; narrower since, its rows wrapped anew
  (let ((found :none))
    (terminal-session
     (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
           "C-g" (list :until #'history-shown)
           (list :do (lambda (buffer)
                       (tuatara.terminal-emulator::emulator-resize (tuatara.buffer:buffer-local buffer :emulator) 20 4)
                       (setf found (tuatara.terminal-emulator::terminal-history-link-at
                                    buffer (1+ (tuatara.buffer:buffer-goto-line buffer 3)))))))
     :program (list "sh" "-c" (concatenate 'string "for i in 1 2 3 4; do printf '\\033]8;;http://h/%d\\033\\\\link%d"
                                           "\\033]8;;\\033\\\\ aaaaaaaaaaaaaaaaaaaaaaaaaaaaa\\n' $i $i; done; "
                                           "echo ready; exec cat")))
    (is equal "http://h/4" found)))

(defun picture-program (file format)
  "A program, for TERMINAL-SESSION, that sends the picture in FILE, in kitty's
FORMAT (32 for 2 by 2 pixels of red, green, blue and alpha; 100 for PNG), to
be shown 4 columns by 2 rows, then prints ready and waits."
  (list "sh" "-c" (format nil "printf '\\033_Ga=T,f=~d,~@[~a,~]c=4,r=2,q=2;'; base64 -w0 '~a'; printf '\\033\\\\'; echo; echo ready; exec cat"
                          format (and (= format 32) "s=2,v=2") file)))

(defun shown-pictures (buffer)
  "The pictures BUFFER, a terminal, places over its text."
  (tuatara.buffer:buffer-local buffer :pictures))

(define-test (terminal pictures-shown)
  ;; a picture a program sends, shown over the cells it placed it in
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "pixels" dir))) (seen nil))
      (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence (coerce '(255 0 0 255  0 255 0 255  0 0 255 255  255 255 255 128) '(vector (unsigned-byte 8))) out))
      (multiple-value-bind (f editor)
          (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                                  (list :until (lambda (buffer) (shown-pictures buffer)))
                                  (list :do (lambda (buffer) (setf seen (shown-pictures buffer)))))
                            :cell-pixels '(10 20) :program (picture-program file 32))
        (declare (ignore editor))
        (is = 1 (length seen))
        (destructuring-bind (image row column columns rows) (first seen)
          (is equal '(2 2 4) (list (tuatara.frontend:image-width image) (tuatara.frontend:image-height image)
                                   (tuatara.frontend:image-channels image)))
          (is equal '(255 0 0 255) (coerce (subseq (tuatara.frontend:image-pixels image) 0 4) 'list))
          (is equal '(0 0 4 2) (list row column columns rows)))
        ;; and drawn by the frontend there
        (true (find-if (lambda (put) (and (= 4 (fourth put)) (= 2 (fifth put))))
                       (reduce #'append (tuatara.frontend.fake:fake-image-history f))))))))

(define-test (terminal pictures-in-text)
  ;; kitty's pictures in text (Unicode placeholders): picture 7 placed as 4 by 2 cells
  ;; written as U+10EEEE in its colour, each row's first cell marked with its row and
  ;; column, the rest following on; drawn over those cells, the characters shown as spaces
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "pixels" dir))) (seen nil) (text nil))
      (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence (coerce '(255 0 0 255  0 255 0 255  0 0 255 255  255 255 255 255) '(vector (unsigned-byte 8))) out))
      (terminal-session
       (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
             (list :until (lambda (buffer) (shown-pictures buffer)))
             (list :do (lambda (buffer) (setf seen (shown-pictures buffer) text (tuatara.buffer:buffer-string buffer)))))
       :cell-pixels '(10 20)
       :program (list "sh" "-c"
                      (format nil "printf '\\033_Ga=T,U=1,i=7,f=32,s=2,v=2,c=4,r=2,q=2;'; base64 -w0 '~a'; printf '\\033\\\\'; ~
                                   p='\\364\\216\\273\\256'; printf \"\\033[38;5;7m$p\\314\\205\\314\\205$p$p$p\\033[39m|\\n\\033[38;5;7m$p\\314\\215\\314\\205$p$p$p\\033[39m|\\nready\\n\"; exec cat"
                              file)))
      (is = 1 (length seen) "pictures shown: ~s" (mapcar #'rest seen))
      (destructuring-bind (image row column columns rows) (first seen)
        (is equal '(0 0 4 2) (list row column columns rows))
        ;; drawn at its cells' size: 4 by 2 cells of 10 by 20 pixels
        (is equal '(40 40) (list (tuatara.frontend:image-width image) (tuatara.frontend:image-height image)))
        ;; the 2 by 2 picture made as large as fits: red top left, blue bottom left
        (is equal '(255 0 0 255) (coerce (subseq (tuatara.frontend:image-pixels image) 0 4) 'list))
        (is equal
            '(0 0 255 255)
            (coerce (subseq (tuatara.frontend:image-pixels image) (* 4 (* 39 40)) (+ 4 (* 4 (* 39 40)))) 'list)))
      ;; the cells' characters shown as spaces
      (true (search (format nil "    |~%    |") text)))))

(define-test (terminal pictures-from-kitty-icat)
  ;; kitty's own icat, placing a picture where the cursor is and in text: shown both ways,
  ;; 7 by 4 cells for a 64 by 64 picture in cells of 10 by 20 pixels
  (if (not (and (tuatara.io:find-program "kitten") (eq :ready (tuatara.io:sandbox-status))))
      (skip "kitty's kitten or the sandbox is not here" (true nil))
      (dolist (flags '("" "--unicode-placeholder"))
        (let ((seen nil))
          (terminal-session
           (list "M-x t e r m i n a l RET" (list :until (buffer-holding "done-icat"))
                 (list :until (lambda (buffer) (shown-pictures buffer)))
                 (list :do (lambda (buffer) (setf seen (shown-pictures buffer)))))
           :cell-pixels '(10 20)
           :program (list "sh" "-c"
                          (format nil
                                  "kitten icat --transfer-mode=stream --align left ~a '~a'; echo done-icat; exec cat"
                                  flags
                                  (namestring (merge-pathnames "data/icons/hicolor/64x64/apps/tuatara.png"
                                                               (asdf:system-source-directory :tuatara))))))
          (is = 1 (length seen) "~a: ~s" flags (mapcar #'rest seen))
          (is equal '(7 4) (list (fourth (first seen)) (fifth (first seen))) "~a" flags)))))

(define-test (terminal png-picture-drawn-in-the-sandbox)
  ;; a PNG picture is drawn by the program the sandbox shuts in
  (if (not (eq :ready (tuatara.io:sandbox-status)))
      (skip "The sandbox is not ready here" (true nil))
      (with-test-directory (dir)
        (let ((file (namestring (merge-pathnames "picture.png" dir))) (seen nil))
          (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
            (write-sequence (tuatara.defaults::png-octets
                             (tuatara.frontend:make-image 3 2 3 (coerce '(255 0 0 0 255 0 0 0 255  9 9 9 9 9 9 9 9 9)
                                                                        '(simple-array (unsigned-byte 8) (*)))))
                            out))
          (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "ready"))
                                  (list :until (lambda (buffer) (shown-pictures buffer)))
                                  (list :do (lambda (buffer) (setf seen (shown-pictures buffer)))))
                            :cell-pixels '(10 20) :program (picture-program file 100))
          (is = 1 (length seen))
          (let ((image (first (first seen))))
            (is equal '(3 2) (list (tuatara.frontend:image-width image) (tuatara.frontend:image-height image)))
            (is equal '(255 0 0) (coerce (subseq (tuatara.frontend:image-pixels image) 0 3) 'list)))))))

(defun selected-elsewhere (text)
  "A step of TERMINAL-SESSION: TEXT selected in another program, the primary selection."
  (list :do (lambda (buffer) (declare (ignore buffer))
              (setf (tuatara.frontend.fake:fake-primary (tuatara.command:editor-frontend tuatara.command:*editor*)) text))))

(define-test (terminal middle-button-pastes-into-the-program)
  ;; the middle button pastes what is selected anywhere, marked as pasted: run on RET
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (selected-elsewhere "echo from-primary")
                              (list :until (buffer-holding "$"))
                              '(:mouse :mouse-2 3 0) (list :until (buffer-holding "echo from-primary"))
                              "RET" (list :until (buffer-holding (format nil "~%from-primary")))))
    (declare (ignore f))
    (true (search (format nil "~%from-primary") (tuatara.buffer:buffer-string (session-buffer editor))))))

(define-test (terminal searched-from-typing)
  ;; C-s while typing: the history view, and a search back from the cursor once it is in
  (multiple-value-bind (f editor)
      (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "last-line"))
                              "C-s" (list :until (lambda (buffer) (declare (ignore buffer))
                                                   (tuatara.command:editor-minibuffer-active tuatara.command:*editor*)))
                              "w a n t e d RET")
                        :program '("sh" "-c" "echo first; echo the-wanted-one; echo other; echo last-line; exec cat"))
    (declare (ignore f))
    (let* ((buffer (session-buffer editor)) (point (tuatara.buffer:buffer-point buffer)))
      (false (tuatara.terminal-emulator::terminal-typing-p buffer))
      (true (search "the-wanted-one" (tuatara.buffer:buffer-string buffer
                                                                   :start (tuatara.buffer:buffer-line-start buffer point)
                                                                   :end (tuatara.buffer:buffer-line-end buffer point)))))))

(define-test (terminal search-begun-by-its-command)
  ;; the search asked for while typing is begun by its command, not by a key: C-r bound to another command in the
  ;; history view runs nothing unasked
  (let ((keymap (tuatara.modes:mode-keymap 'tuatara.terminal-emulator:terminal-mode)))
    (tuatara.command:define-key keymap "C-r" 'tuatara.defaults::end-of-buffer)
    (unwind-protect
         (multiple-value-bind (f editor)
             (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "last-line"))
                                     "C-s" (list :until (lambda (buffer) (declare (ignore buffer))
                                                          (tuatara.command:editor-minibuffer-active
                                                           tuatara.command:*editor*)))
                                     "w a n t e d RET")
                               :program '("sh" "-c" "echo first; echo the-wanted-one; echo last-line; exec cat"))
           (declare (ignore f))
           (let* ((buffer (session-buffer editor)) (point (tuatara.buffer:buffer-point buffer)))
             (true (search "the-wanted-one"
                           (tuatara.buffer:buffer-string buffer :start (tuatara.buffer:buffer-line-start buffer point)
                                                                :end (tuatara.buffer:buffer-line-end buffer point))))))
      (tuatara.command:define-key keymap "C-r" nil))))

(define-test (terminal killed-ends-the-shell)
  (terminal-session (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                          (list :until (lambda (b) (declare (ignore b))
                                         (= 1 (hash-table-count tuatara.terminal-emulator::*emulators*))))
                          "C-x k RET"))
  (is = 0 (hash-table-count tuatara.terminal-emulator::*emulators*)))

(define-test (terminal title-cut-to-columns)
  ;; a title of wide characters is cut to the columns it may take, not to as many characters
  (let ((b (tuatara.buffer:make-buffer "*terminal title test*")))
    (unwind-protect
         (let ((tuatara-user:*terminal-title-limit* 5))
           (setf (tuatara.buffer:buffer-local b 'tuatara.terminal-emulator::terminal-title) "漢字漢字")
           (is string= "漢字…" (tuatara.terminal-emulator::terminal-mode-line-title nil b))
           (setf (tuatara.buffer:buffer-local b 'tuatara.terminal-emulator::terminal-title) "short")
           (is string= "short" (tuatara.terminal-emulator::terminal-mode-line-title nil b)))
      (tuatara.buffer:kill-buffer b))))

(define-test (terminal font-size-repeat-keys)
  ;; right after C-x C-=, = makes the font larger again rather than going to the
  ;; shell; once another key has gone to the shell, = goes there too
  (multiple-value-bind (f editor)
      (terminal-session (list (list :do (lambda (buffer)
                                          (declare (ignore buffer))
                                          (setf (tuatara.frontend.fake:fake-font-steps
                                                 (tuatara.command::editor-frontend tuatara.command:*editor*))
                                                0)))
                              "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                              "C-x C-= =" "e c h o SPC z q =" (list :until (buffer-holding "echo zq="))))
    (is = 2 (tuatara.frontend.fake:fake-font-steps f))
    (let ((text (tuatara.buffer:buffer-string (session-buffer editor))))
      (true (search "echo zq=" text))
      (false (search "=echo" text)))))

(define-test (terminal history-marks-read-in-one-pass)
  ;; a history whose prompts a shell marks (OSC 133, ended by ESC \) costs the same for
  ;; each more prompt, however long the history: the end of each mark is found where it is
  (flet ((history (prompts)
           (with-output-to-string (out)
             (dotimes (k prompts)
               (format out "~c]133;A~c\\$ ls~%a.txt  b.txt~%" #\Escape #\Escape))))
         (seconds (text)
           (let ((start (thread-cpu-time)))
             (tuatara.terminal-emulator:ansi-pieces text)
             (/ (- (thread-cpu-time) start) internal-time-units-per-second))))
    (is equal (list (format nil "$ ls~%a.txt  b.txt~%")) (tuatara.terminal-emulator:ansi-pieces (history 1)))
    (is equal
        (list (format nil "a~%b"))
        (tuatara.terminal-emulator:ansi-pieces (format nil "a~c]0;title~c~%b" #\Escape (code-char 7))))
    ;; about 0.2 µs a prompt; 50 µs when each mark's end was looked for to the end of the history
    (let* ((small (history 8000)) (large (history 32000))
           (each (/ (- (seconds large) (seconds small)) 24000)))
      (true (< each 0.000005) "~,2f µs for each more prompt" (* each 1000000)))))

(define-test (terminal new-colours-keep-the-faces-generation)
  ;; the faces of a program's new colours leave the faces' generation alone, so every painter keeps what it
  ;; holds, and are counted for frontends that send faces elsewhere
  (let ((before tuatara.display:*face-generation*) (version (tuatara.display:faces-version)))
    (dotimes (i 40)
      (tuatara.terminal-emulator::terminal-faces
       (tuatara.terminal-emulator::make-look
        (tuatara.terminal-emulator::rgb-code (* 17 (mod i 8)) (* 17 (floor i 8)) 51) 0)))
    (is = before tuatara.display:*face-generation*)
    (true (> (tuatara.display:faces-version) version))))

(define-test (terminal row-looks-counted-once)
  ;; a row whose every cell has a look of its own is laid out in time linear in its length, its spans in octets
  ;; right past a character of two octets
  (let* ((row (format nil "~c~a" (code-char #xe9) (make-string 399 :initial-element #\a)))
         (looks (loop for i below 400 collect (list i (1+ i) 0)))
         (counted 0))
    (sb-int:encapsulate 'tuatara.text:string-octet-length 'counted
                        (lambda (function string &rest arguments &key (start 0) (end (length string)))
                          (incf counted (- end start))
                          (apply function string arguments)))
    (let ((spans (third (unwind-protect (tuatara.terminal-emulator::terminal-row-shown row looks 0)
                          (sb-int:unencapsulate 'tuatara.text:string-octet-length 'counted)))))
      (true (< counted (* 3 400)) "~d characters counted" counted)
      (is equal '(0 2) (subseq (first spans) 0 2))
      (is equal '(2 3) (subseq (second spans) 0 2))
      (is equal '(400 401) (subseq (car (last spans)) 0 2)))))

(define-test (terminal one-character-lines-shown)
  ;; a row holding one character, or one before spaces, is shown, the spaces after it left out
  (let ((rows (vector "a   " "bb  " "c   " " x  " "y   " "    "))
        (looks (make-array 6 :initial-element '())))
    (is string= (format nil "a~%bb~%c~% x~%y~%")
        (tuatara.text:octets-string (tuatara.terminal-emulator::terminal-shown-text rows looks nil 0)))
    ;; the spaces before the cursor kept
    (is string= (format nil "a~%bb~%c~% x~%y~%  ")
        (tuatara.text:octets-string (tuatara.terminal-emulator::terminal-shown-text rows looks 5 2)))))

(define-test (terminal refresh-makes-changed-rows-only)
  ;; a screen of 200 by 50 in colours with addresses, one row changing: the other rows' text,
  ;; addresses and faces are not read from the library nor made again, as they were for every refresh
  (true (tuatara.terminal-emulator::terminal-library-p))
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "screen.txt" dir))))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (dotimes (row 49)
          (dotimes (word 12)
            (format out "~c[38;5;~dmword~2,'0d~c[0m " #\Escape (+ row word) word #\Escape))
          (format out "see https://example.org/~d and more text to the row's end~%" row)))
      (let ((e (tuatara.terminal-emulator::start-emulator "sh"
                                                          (list "-c" (format nil "cat '~a'; exec cat" file))
                                                          :columns 200
                                                          :rows 50))
            (buffer (tuatara.buffer:make-buffer "*terminal refresh test*")))
        (unwind-protect
             (let ((deadline (tuatara.runtime:deadline-in 10)))
               (loop until (or (search "example.org/48" (tuatara.buffer:buffer-string buffer))
                               (<= (tuatara.runtime:seconds-left deadline) 0))
                     do (tuatara.terminal-emulator::terminal-refresh buffer e :all t)
                        (sleep 1/50))
               (true (search "example.org/48" (tuatara.buffer:buffer-string buffer)))
               (labels ((type-one ()
                          ;; a character typed, echoed on the cursor's row
                          (tuatara.terminal-emulator::emulator-input e "x")
                          (let ((deadline (tuatara.runtime:deadline-in 5)))
                            (loop until (or (tuatara.terminal-emulator::emulator-changed e)
                                            (<= (tuatara.runtime:seconds-left deadline) 0))
                                  do (sleep 1/100))))
                        (typed (all)
                          ;; the rows read from the library, and the rows whose text and faces are made
                          (type-one)
                          (multiple-value-bind (read made)
                              (counting-calls (tuatara.terminal-emulator::terminal-row-shown)
                                (nth-value 1 (counting-calls (tuatara.terminal-emulator::read-frame-row)
                                               (tuatara.terminal-emulator::terminal-refresh buffer e :all all))))
                            (list read made)))
                        (octets (rows)
                          ;; the garbage of a refresh with no row changed, one or all, the least of three
                          (loop repeat 3
                                minimize (progn
                                           (unless (eq rows :none) (type-one))
                                           (let ((before (bytes-consed)))
                                             (tuatara.terminal-emulator::terminal-refresh buffer e :all (eq rows :all))
                                             (- (bytes-consed) before))))))
                 (is equal '(50 50) (typed t))
                 (loop repeat 3
                       do (destructuring-bind (read made) (typed nil)
                            (true (<= 1 read 2) "~d rows read for one row changed" read)
                            (true (<= 1 made 2) "~d rows made for one row changed" made)))
                 (true (search "xxxx" (tuatara.buffer:buffer-string buffer)))
                 ;; the text and faces of the rows not changed are not put together again either
                 (let ((every (octets :all)) (one (octets :one)) (none (octets :none)))
                   (true (and (< (* 10 one) every) (< (* 40 none) every))
                         "~:d octets for no row changed, ~:d for one, ~:d for the whole screen" none one every)
                   ;; output scrolling, every row changed: the whole screen put in at once, not row by row
                   (tuatara.terminal-emulator::emulator-input
                    e (format nil "~{~a~%~}" (loop for i below 60 collect (format nil "line ~d" i))))
                   (let ((deadline (tuatara.runtime:deadline-in 5)))
                     (loop until (or (search "line 59" (tuatara.terminal-emulator::emulator-text e))
                                     (<= (tuatara.runtime:seconds-left deadline) 0))
                           do (sleep 1/100)))
                   (is = 1 (nth-value 1 (counting-calls (tuatara.terminal-emulator::terminal-screen-replaced)
                                          (tuatara.terminal-emulator::terminal-refresh buffer e))))
                   ;; and what one row's refresh shows is what the whole screen's does
                   (type-one)
                   (tuatara.terminal-emulator::terminal-refresh buffer e)
                   (let ((text (tuatara.buffer:buffer-string buffer)))
                     (tuatara.terminal-emulator::terminal-refresh buffer e :all t)
                     (is string= (tuatara.buffer:buffer-string buffer) text)))))
          (tuatara.terminal-emulator::stop-emulator e)
          (tuatara.buffer:kill-buffer buffer))))))

(defun random-terminal-output ()
  "A random piece of a program's output for a terminal 40 columns by 12 rows, as printf's %b reads it: colours,
reverse, cursor moves, line clears, new lines that scroll, now and then a clear of the screen, wide characters
and letters."
  (with-output-to-string (out)
    (dotimes (i (1+ (random 6)))
      (case (random 9)
        (0 (format out "\\033[~dm" (nth (random 6) '(0 1 31 32 44 7))))
        (1 (format out "\\033[~d;~dH" (1+ (random 12)) (1+ (random 40))))
        (2 (format out "\\033[K"))
        (3 (format out "\\r\\n"))
        (4 (format out "~a" (nth (random 5) '("中文" "😀x" "éé" "wide中" "ab"))))
        (5 (when (zerop (random 8)) (format out "\\033[2J")))
        (t (dotimes (k (1+ (random 12))) (write-char (code-char (+ 97 (random 26))) out)))))))

(define-test (terminal rows-refreshed-as-the-whole-screen)
  ;; a screen refreshed a row at a time shows what one refreshed whole does: text, faces and point, after each
  ;; burst of output, the width changed now and then as a window's is
  (flet ((spans (buffer)
           (sort (copy-list (tuatara.defaults::made-spans-list buffer))
                 (lambda (a b) (or (< (first a) (first b)) (and (= (first a) (first b)) (< (second a) (second b))))))))
    (dotimes (seed 3)
      (let* ((*random-state* (sb-ext:seed-random-state seed))
             (e (tuatara.terminal-emulator::start-emulator
                 "sh" (list "-c" "stty -echo; while IFS= read -r l; do printf '%b' \"$l\"; done") :columns 40 :rows 12))
             (rows (tuatara.buffer:make-buffer (format nil "*rows ~d*" seed)))
             (whole (tuatara.buffer:make-buffer (format nil "*whole ~d*" seed))))
        (flet ((refreshed (buffer &rest options)
                 (loop while (eq :busy (apply #'tuatara.terminal-emulator::terminal-refresh buffer e options))
                       do (sleep 1/100))))
          (unwind-protect
               (progn
                 (sleep 0.3)
                 (refreshed rows :all t)
                 (dotimes (step 25)
                   (when (zerop (random 15))
                     (tuatara.terminal-emulator::emulator-resize e (+ 30 (random 20)) 12))
                   (tuatara.terminal-emulator::emulator-input
                    e (tuatara.text:string-octets (format nil "~a~%" (random-terminal-output))))
                   (let ((deadline (tuatara.runtime:deadline-in 3)))
                     (loop until (or (tuatara.terminal-emulator::emulator-changed e)
                                     (<= (tuatara.runtime:seconds-left deadline) 0))
                           do (sleep 1/100)))
                   (sleep 0.05)
                   (refreshed rows)
                   (refreshed whole :all t)
                   (is string= (tuatara.buffer:buffer-string whole) (tuatara.buffer:buffer-string rows)
                       "seed ~d step ~d" seed step)
                   (is equal (spans whole) (spans rows) "seed ~d step ~d" seed step)
                   (is = (tuatara.buffer:buffer-point whole) (tuatara.buffer:buffer-point rows)
                       "seed ~d step ~d" seed step)))
            (tuatara.terminal-emulator::stop-emulator e)
            (tuatara.buffer:kill-buffer rows)
            (tuatara.buffer:kill-buffer whole)))))))

(define-test (terminal unknown-key-reported)
  ;; a key written wrongly in a list of keys matches nothing, the others still do; debug mode keeps why in its log
  (let ((key (tuatara.frontend:make-key #\x :ctrl t)))
    (drain-debug-reports)
    (unwind-protect
         (progn
           (true (tuatara.terminal-emulator::key-among-p (tuatara.frontend:key-spec key) '("C-<nokey>" "C-x")))
           (false (tuatara.terminal-emulator::key-among-p (tuatara.frontend:key-spec key) '("C-<nokey>")))
           (true (sb-concurrency:queue-empty-p tuatara.runtime:*debug-reports*))
           (tuatara.runtime:set-debug t)
           ;; a list read for the first time: the one above is kept, parsed once
           (false (tuatara.terminal-emulator::key-among-p (tuatara.frontend:key-spec key) (list "C-<nokey>")))
           (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                              while report collect (princ-to-string (fourth report)))))
             (true (find-if (lambda (text) (search "reading the keys \"C-<nokey>\" failed" text)) texts)
                   "~s" texts)))
      (drain-debug-reports))))

(define-test (terminal screen-waits-for-a-question-about-it)
  ;; while a question waiting in a frame is about a terminal, what its program prints stays in
  ;; the terminal, not shown in the buffer; once the question is answered, it is shown
  (let ((during nil))
    (unwind-protect
         (multiple-value-bind (f editor)
             (terminal-session
              (list "M-x t e r m i n a l RET" (list :until (buffer-holding "$"))
                    (list :do (lambda (buffer)
                                (setf tuatara.command::*taking-in-inside-question* t
                                      tuatara.command::*buffers-held-by-questions*
                                      (list (cons buffer (tuatara.command:editor-frame tuatara.command:*editor*))))))
                    "e c h o SPC k e a - $ ( ( 6 * 7 ) ) RET"
                    ;; a second for the program to print, the editor going round meanwhile
                    (list :until (let ((end nil))
                                   (lambda (buffer)
                                     (declare (ignore buffer))
                                     (> (get-internal-real-time)
                                        (or end (setf end (+ (get-internal-real-time) internal-time-units-per-second)))))))
                    (list :do (lambda (buffer)
                                (setf during (tuatara.buffer:buffer-string buffer)
                                      tuatara.command::*taking-in-inside-question* nil
                                      tuatara.command::*buffers-held-by-questions* '())))
                    (list :until (buffer-holding "kea-42"))))
           (declare (ignore f))
           (false (search "kea-42" during))
           (true (search "kea-42" (tuatara.buffer:buffer-string (session-buffer editor)))))
      (setf tuatara.command::*taking-in-inside-question* nil
            tuatara.command::*buffers-held-by-questions* '()))))

(define-test (terminal typed-keys-are-not-parsed-again)
  ;; the configured key lists are read once, not again for each key typed
  (let ((spec (tuatara.frontend:key-spec (tuatara.frontend:make-key #\a))))
    (tuatara.terminal-emulator::terminal-paste-key-p spec)
    (tuatara.terminal-emulator::key-among-p spec tuatara-user:*terminal-editor-keys*)
    (let ((calls (nth-value 1 (counting-calls (tuatara.frontend:parse-key-sequence)
                                (dotimes (i 50)
                                  (tuatara.terminal-emulator::terminal-paste-key-p spec)
                                  (tuatara.terminal-emulator::key-among-p spec tuatara-user:*terminal-editor-keys*))))))
      (is = 0 calls))
    (true (tuatara.terminal-emulator::key-among-p '(:ctrl #\x) tuatara-user:*terminal-editor-keys*))))

(define-test (terminal program-directory-looked-at-once-while-it-is-quiet)
  ;; a terminal that printed nothing new is not asked for its program's directory and title again
  (true (tuatara.terminal-emulator::terminal-library-p))
  (let ((e (tuatara.terminal-emulator::start-emulator "sh" (list "-c" "echo ready; exec cat") :columns 40 :rows 5))
        (buffer (tuatara.buffer:make-buffer "*terminal follow test*")))
    (unwind-protect
         (progn
           (loop repeat 500
                 until (plusp (tuatara.terminal-emulator::emulator-last-output e))
                 do (sleep 1/100))
           (let ((tuatara.terminal-emulator::*terminal-follow-interval* 0))
             (tuatara.terminal-emulator::follow-terminal-program buffer e)
             (let ((calls (nth-value 1 (counting-calls (tuatara.terminal-emulator::emulator-directory)
                                         (dotimes (i 50)
                                           (tuatara.terminal-emulator::follow-terminal-program buffer e))))))
               (is = 0 calls))))
      (tuatara.terminal-emulator::stop-emulator e)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (terminal pictures-sent-in-a-flood-are-dropped)
  ;; a program sending PNG pictures faster than a few a second has the rest dropped, not drawn
  (let ((tuatara.terminal-emulator::*png-allowance* (list tuatara.terminal-emulator::*terminal-png-decodes-per-second*
                                                          (get-internal-real-time) nil)))
    (let ((calls (nth-value 1 (counting-calls (tuatara.terminal-emulator::decode-picture :stub nil)
                                (dotimes (i 200)
                                  (tuatara.terminal-emulator::decode-terminal-png
                                   (tuatara.runtime:null-pointer) (tuatara.runtime:null-pointer)
                                   0 (tuatara.runtime:null-pointer)))))))
      (true (<= 1 calls (+ 2 tuatara.terminal-emulator::*terminal-png-decodes-per-second*))
            "~d pictures were drawn of 200 sent" calls))))

(define-test (terminal pictures-allowed-after-a-restart)
  ;; the allowance counts from the first picture, not from when the saved image was built: a clock read before
  ;; the start (later than now once the image's clock starts again) or none yet still lets the first be drawn
  (dolist (counted (list nil (+ (get-internal-real-time) (* 60 internal-time-units-per-second))))
    (let ((tuatara.terminal-emulator::*png-allowance*
            (list tuatara.terminal-emulator::*terminal-png-decodes-per-second* counted nil)))
      (true (tuatara.terminal-emulator::png-decode-allowed-p) "counted ~a" counted))))

(define-test (terminal c1-controls-left-out)
  ;; a program's C1 controls and DEL never reach the history's text, nor what a C1 control begins
  (is equal '("abcd")
      (tuatara.terminal-emulator:ansi-pieces (format nil "a~cb~c2Kc~cd" (code-char 127) (code-char #x9b)
                                                     (code-char #x85)))))

(define-test (terminal history-keeps-reverse-and-faint)
  ;; text a program marks only by reverse video or as faint keeps that look in the history
  (is equal '(("a" (:terminal-reverse)) "b" ("c" (:terminal-dim)) "d")
      (tuatara.terminal-emulator:ansi-pieces (format nil "~c[7ma~c[27mb~c[2mc~c[22md"
                                                     #\Escape #\Escape #\Escape #\Escape))))

(define-test (terminal file-link-to-another-machine-asked-first)
  ;; a program's file link naming a file on another machine connects there only after a yes to connecting
  (let ((asked '()) (visited '()))
    (with-functions-replaced ((tuatara.command:y-or-n-p* (lambda (&rest arguments)
                                                           (declare (ignore arguments))
                                                           t))
                              (tuatara.command:yes-or-no-p* (lambda (prompt &key details)
                                                              (declare (ignore details))
                                                              (push prompt asked)
                                                              nil))
                              (tuatara.defaults::visit-remote (lambda (name safe show)
                                                                (declare (ignore safe show))
                                                                (push name visited)
                                                                nil)))
      (tuatara.terminal-emulator::open-terminal-link "file:///ssh:beacon.invalid:/x"))
    (is equal '("Connect to beacon.invalid?") asked)
    (is equal '() visited)))

(define-test (terminal scrollback-as-set)
  ;; *terminal-scrollback*: 0 keeps only the screen, no history at all
  (flet ((history (scrollback wanted)
           ;; the history comes into the view a moment after it is shown: waited for by a row WANTED, else a while
           (let ((tuatara-user:*terminal-scrollback* scrollback)
                 (text nil))
             (terminal-session (list "M-x t e r m i n a l RET"
                                     (list :until (buffer-holding "ready"))
                                     "C-g"
                                     (list :until (if wanted
                                                      (buffer-holding wanted)
                                                      (let ((from nil))
                                                        (lambda (buffer)
                                                          (declare (ignore buffer))
                                                          (unless from (setf from (get-internal-real-time)))
                                                          (> (- (get-internal-real-time) from)
                                                             internal-time-units-per-second)))))
                                     (list :do (lambda (buffer) (setf text (tuatara.buffer:buffer-string buffer)))))
                               :program '("sh" "-c" "seq -f 'row-%g.' 100; echo ready; cat"))
             text)))
    (true (search "row-1." (history 100000 "row-1.")))
    (let ((none (history 0 nil)))
      (true (search "row-100." none))
      (false (search "row-1." none) "~a" none))))
