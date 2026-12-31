;;;; test/tui.lisp --- The terminal frontend and the program's start: names for shared pictures, the random numbers of
;;;; each start.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test tui
  :description "The terminal frontend and the program's start, as frontends/tui has them.")

(define-test (tui random-numbers-new-at-each-start)
  ;; two starts of one saved executable begin with the same state; each draws its own numbers
  (let ((saved (make-random-state nil)))
    (flet ((first-number ()
             (let ((*random-state* (make-random-state saved)))
               (tuatara.program::fresh-random-state)
               (random (expt 2 64)))))
      (isnt = (first-number) (first-number)))))

(define-test (tui picture-names-new-at-each-start)
  ;; the names of shared pictures do not repeat a state saved in the executable
  (let ((saved (make-random-state nil)))
    (flet ((name () (let ((*random-state* (make-random-state saved))) (tuatara.frontend.tui::shared-picture-name))))
      (let ((one (name)) (two (name)))
        (isnt string= one two)
        (true (uiop:string-prefix-p (format nil "tuatara-~d-" (sb-posix:getpid)) one))))))

(define-test (tui window-only-without-a-terminal)
  ;; a window of its own only when neither the input nor the output is a terminal, on a desktop
  (flet ((window (input output desktop)
           (tuatara.program::window-wanted-p :input input :output output :desktop desktop)))
    (true (window nil nil ":0"))
    (false (window nil t ":0"))
    (false (window t nil ":0"))
    (false (window t t ":0"))
    (false (window nil nil nil))))

(define-test (tui first-line-of-a-closed-file)
  ;; a file not there and one that may not be read both give no line; only the second is
  ;; kept in the debug log, as a failure
  (let ((path (namestring (merge-pathnames "first-line" *test-state-directory*))))
    (with-open-file (out path :direction :output :if-exists :supersede) (format out "max~%"))
    (drain-debug-reports)
    (unwind-protect
         (progn
           (is string= "max" (tuatara.program::file-first-line path))
           (sb-posix:chmod path 0)
           (tuatara.runtime:set-debug t)
           (false (tuatara.program::file-first-line (format nil "~a.missing" path)))
           (is equal '() (debug-texts))
           (false (tuatara.program::file-first-line path))
           (let ((texts (debug-texts)))
             (true (find-if (lambda (text) (search (format nil "reading ~a failed" path) text)) texts) "~s" texts)))
      (drain-debug-reports)
      (delete-file path))))

(define-test (tui input-pending-counts-what-is-kept)
  ;; with nothing on the terminal's input, a resize kept to hand over and keys handed
  ;; back are input waiting all the same
  (multiple-value-bind (empty writer) (sb-posix:pipe)
    (let ((saved (sb-posix:dup 0))
          (f (tuatara.frontend.tui:make-tui-frontend)))
      (unwind-protect
           (progn
             (sb-posix:dup2 empty 0)
             (let ((tuatara.frontend.tui::*keys-given-back* nil))
               (false (tuatara.frontend:frontend-input-pending-p f))
               (push (tuatara.frontend:make-event :resize :width 80 :height 24) (tuatara.frontend.tui::tui-pending f))
               (true (tuatara.frontend:frontend-input-pending-p f))
               (setf (tuatara.frontend.tui::tui-pending f) '()
                     tuatara.frontend.tui::*keys-given-back* (list 97))
               (true (tuatara.frontend:frontend-input-pending-p f))))
        (sb-posix:dup2 saved 0)
        (mapc #'sb-posix:close (list saved empty writer))))))

(define-test (tui file-names-not-utf-8-on-the-command-line)
  ;; a file name that is not UTF-8 on the command line: every argument kept, that
  ;; name's octets as its raw bytes' characters, the runtime's options left out
  (with-test-directory (directory)
    (let ((cmdline (merge-pathnames "cmdline" directory)))
      (with-open-file (o cmdline :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (concatenate '(vector (unsigned-byte 8))
                                     (sb-ext:string-to-octets "tuatara") #(0)
                                     (sb-ext:string-to-octets "--dynamic-space-size")
                                     #(0)
                                     (sb-ext:string-to-octets "3GB")
                                     #(0)
                                     (sb-ext:string-to-octets "--gui") #(0)
                                     (sb-ext:string-to-octets "bad")
                                     #(255 254)
                                     (sb-ext:string-to-octets "name.txt")
                                     #(0)
                                     (sb-ext:string-to-octets "a.txt") #(0))
                        o))
      (is equal (list "tuatara" "--gui" (format nil "bad~c~cname.txt" (code-char #xDCFF) (code-char #xDCFE)) "a.txt")
          (tuatara.program::command-line-arguments :argv nil :from (uiop:native-namestring cmdline)))
      (is equal '("tuatara" "x") (tuatara.program::command-line-arguments :argv '("tuatara" "x") :from "/nonexistent")))))

(define-test (tui heap-restart-with-a-name-not-utf-8)
  ;; such a name is handed on as its octets; with no program there to run, this
  ;; start goes on with its heap
  (let ((sb-ext:*posix-argv* (list "tuatara" (format nil "bad~cname" (code-char #xDCFF))))
        (tuatara.io:*saved-program* "/nonexistent/tuatara"))
    (unwind-protect (finish (tuatara.program::restart-with-heap 100))
      (sb-posix:unsetenv "TUATARA_HEAP_DECIDED"))))

(define-test (tui terminal-given-back-alike)
  ;; stopping and lending the terminal give it back the same way, and a lent terminal is taken
  ;; again as the editor had it: the kitty keyboard, the mouse, pastes, rows shown in the order sent, the
  ;; screen painted whole
  (let ((calls '()))
    (with-functions-replaced ((tuatara.frontend.tui::%endwin (lambda () (push :endwin calls)))
                              (tuatara.frontend.tui::%clearok (lambda (window on)
                                                                (declare (ignore window on))
                                                                (push :clearok calls)))
                              (tuatara.frontend.tui::%wrefresh (lambda (window)
                                                                 (declare (ignore window))
                                                                 (push :refresh calls)))
                              (tuatara.frontend.tui::forget-images (lambda (f all)
                                                                     (declare (ignore f))
                                                                     (push (list :forget all) calls))))
      (flet ((sent (function)
               (let ((f (tuatara.frontend.tui:make-tui-frontend))
                     (tuatara.frontend.tui::*kitty-keyboard-on* t)
                     (tuatara.frontend.tui::*kitty-flags* 31)
                     (tuatara.frontend.tui::*altgr-held* t)
                     (tuatara.frontend.tui::*shown-cursor-shape* :bar)
                     (tuatara.frontend.tui::*shown-cursor-colour* "#123456")
                     (tuatara.frontend.tui::*saved-stderr* nil)
                     (tuatara.frontend.tui::*shared-pictures* '()))
                 (setf (tuatara.frontend.tui::tui-window f) :window (tuatara.frontend.tui::tui-mouse f) t
                       calls '())
                 (values (with-output-to-string (*standard-output*) (funcall function f))
                         (reverse calls)
                         tuatara.frontend.tui::*kitty-keyboard-on*
                         tuatara.frontend.tui::*shown-cursor-shape*
                         tuatara.frontend.tui::*altgr-held*))))
        (let* ((esc (string #\Escape))
               (given-back (concatenate 'string esc "[0 q" esc "]112" (string (code-char 7)) esc "[<u"
                                        esc "[?1004l" esc "[?1002l" esc "[?1006l" esc "[?2004l" esc "[8h")))
          (multiple-value-bind (out calls kitty shape) (sent #'tuatara.frontend:frontend-stop)
            (is string= given-back out)
            (is equal '((:forget t) :endwin) calls)
            (false kitty)
            (false shape))
          ;; AltGr held when the terminal was lent: not held when it comes back, its letting go unseen
          (multiple-value-bind (out calls kitty shape held)
              (sent (lambda (f) (tuatara.frontend:frontend-lend-terminal f (lambda (given-up)
                                                                              (declare (ignore given-up))
                                                                              (write-string "program")))))
            (is string= (concatenate 'string given-back "program" esc "[>31u" esc "[?1004h"
                                     esc "[?1002h" esc "[?1006h" esc "[?2004h" esc "[8l")
                out)
            (is equal '((:forget t) :endwin :clearok :refresh) calls)
            (true kitty)
            (false shape)
            (false held)))))))

(define-test (tui mouse-reports-follow-the-mouse-setting)
  ;; the terminal is asked for the mouse only while *mouse* and *tui-mouse* are both on; turned off
  ;; while running, it is told to stop at once, and turned on, to start
  (let* ((esc (string #\Escape))
         (stop (concatenate 'string esc "[?1002l" esc "[?1006l"))
         (start (concatenate 'string esc "[?1002h" esc "[?1006h")))
    (flet ((sent (reporting mouse tui-mouse)
             (let ((f (tuatara.frontend.tui:make-tui-frontend))
                   (tuatara-user:*mouse* mouse) (tuatara-user:*tui-mouse* tui-mouse)
                   (tuatara.frontend.tui::*kitty-keyboard-on* nil)
                   (tuatara.frontend.tui::*colours-wanted* (tuatara.frontend.tui::wanted-colours)))
               (setf (tuatara.frontend.tui::tui-window f) :window (tuatara.frontend.tui::tui-mouse f) reporting
                     (tuatara.frontend.tui::tui-padding f)
                     (multiple-value-list (tuatara.frontend:padding-sides tuatara-user:*tui-padding*)))
               (values (with-output-to-string (*standard-output*)
                         (tuatara.frontend:frontend-settings-changed f))
                       (tuatara.frontend.tui::tui-mouse f)))))
      (multiple-value-bind (out reporting) (sent t nil t)
        (is string= stop out)
        (false reporting))
      (multiple-value-bind (out reporting) (sent nil t t)
        (is string= start out)
        (true reporting))
      ;; off and staying off, whichever of the two keeps it so: nothing is sent
      (is string= "" (sent nil nil t))
      (is string= "" (sent nil nil nil))
      (is string= "" (sent nil t nil))
      (is string= stop (sent t t nil)))))

(define-test (tui row-written-without-garbage)
  ;; a row's spans and the face painted past its text are written to the terminal from the row itself,
  ;; no piece of it copied: little garbage for each span more (faces combined as they always are)
  (let ((written (make-string-output-stream)) (recording t))
    (with-functions-replaced ((tuatara.frontend.tui::%wmove (lambda (window y x) (declare (ignore window y x)) 0))
                              (tuatara.frontend.tui::%getmaxx (lambda (window) (declare (ignore window)) 300))
                              (tuatara.frontend.tui::%getmaxy (lambda (window) (declare (ignore window)) 50))
                              (tuatara.frontend.tui::%getcurx (lambda (window) (declare (ignore window)) 200))
                              (tuatara.frontend.tui::%wclrtoeol (lambda (window) (declare (ignore window)) 0))
                              (tuatara.frontend.tui::attributes-on (lambda (window attrs)
                                                                     (declare (ignore window attrs))))
                              (tuatara.frontend.tui::attributes-off (lambda (window) (declare (ignore window))))
                              (tuatara.frontend.tui::spec-attributes (lambda (spec) (declare (ignore spec)) 1))
                              (tuatara.display:combine-faces (lambda (face base) (declare (ignore base)) face))
                              (tuatara.frontend.tui::%waddstr-octets
                               (lambda (window octets) (declare (ignore window))
                                 (when recording (write-string (tuatara.runtime:sap-string octets) written))
                                 0)))
      (let ((f (tuatara.frontend.tui:make-tui-frontend))
            (text (make-string 200 :initial-element #\x)))
        (setf (tuatara.frontend.tui::tui-window f) :window)
        (flet ((consed (count)
                 (let ((spans (loop for k below count collect (list (* k 5) (+ (* k 5) 3) :bold))))
                   (tuatara.frontend:frontend-put-row f 0 text :face :mode-line :spans spans)
                   (let ((before (bytes-consed)))
                     (dotimes (k 100) (tuatara.frontend:frontend-put-row f 0 text :face :mode-line :spans spans))
                     (/ (- (bytes-consed) before) 100)))))
          (tuatara.frontend:frontend-put-row f 0 text :face :mode-line :spans '((0 3 :bold)))
          ;; the row's text, then spaces to the edge
          (is string=
              (concatenate 'string text (make-string 100 :initial-element #\Space))
              (get-output-stream-string written))
          (setf recording nil)
          (let ((few (consed 2)) (many (consed 40)))
            (true (< (/ (- many few) 38) 48) "~d octets of garbage for a row of 40 spans, ~d for one of 2" many few)))))))

(define-test (tui frontends-call-c-one-way)
  ;; the terminal and the window call their C libraries as the rest of the editor
  ;; does, through SBCL's own foreign calls: no library of their own to do it
  (let ((libraries '("cffi" "babel" "trivial-features")))
    (labels ((needed (name)
               (let ((system (asdf:find-system name nil)))
                 (when system
                   (cons (asdf:primary-system-name system)
                         (loop for dependency in (asdf:system-depends-on system)
                               when (stringp dependency) append (needed dependency)))))))
      (dolist (system '("tuatara/program" "tuatara/frontend-tui" "tuatara/frontend-gtk"))
        (is equal '() (intersection libraries (needed system) :test #'string=) "~a needs ~a" system
            (intersection libraries (needed system) :test #'string=)))))
  (dolist (file (directory (merge-pathnames "frontends/**/*.lisp" (asdf:system-source-directory :tuatara))))
    (false (search "cffi:" (uiop:read-file-string file)) "~a calls C through cffi" (enough-namestring file))))

(define-test (tui lent-terminal-words-written-out)
  ;; the words shown on the terminal lent to a program have their control characters written out
  (let ((f (tuatara.frontend.tui:make-tui-frontend))
        (said (make-string-output-stream)))
    (setf (tuatara.frontend.tui::tui-window f) t)
    (sb-int:encapsulate 'tuatara.frontend.tui::give-terminal-back 'lending-nothing
                        (lambda (function f) (declare (ignore function f))))
    (sb-int:encapsulate 'tuatara.frontend.tui::take-terminal-again 'lending-nothing
                        (lambda (function &rest arguments) (declare (ignore function arguments))))
    (unwind-protect
         (let ((*standard-output* said))
           (tuatara.frontend:frontend-lend-terminal
            f (constantly t) :words (format nil "decrypting a~c]0;owned~c.gpg" #\Esc (code-char 7))))
      (sb-int:unencapsulate 'tuatara.frontend.tui::give-terminal-back 'lending-nothing)
      (sb-int:unencapsulate 'tuatara.frontend.tui::take-terminal-again 'lending-nothing))
    (let ((text (get-output-stream-string said)))
      (true (search "decrypting a^[]0;owned^G.gpg" text) "~s" text)
      (false (find #\Esc text)))))

(define-test (tui lent-terminal-given-up-by-its-signals)
  ;; the terminal lent to a program, C-c, C-\\ and a hang-up tell the work it is given up, and C-z does nothing:
  ;; none ends or halts the editor, and the terminal is taken again as ever
  (let ((f (tuatara.frontend.tui:make-tui-frontend)) (taken 0) (*standard-output* (make-broadcast-stream))
        (signals (list sb-unix:sigterm sb-unix:sighup sb-unix:sigint))
        (before (list tuatara.frontend:*ending-handler* tuatara.frontend:*ending-asked*)))
    (setf (tuatara.frontend.tui::tui-window f) t)
    (sb-int:encapsulate 'tuatara.frontend.tui::give-terminal-back 'lending-nothing
                        (lambda (function f) (declare (ignore function f))))
    (sb-int:encapsulate 'tuatara.frontend.tui::take-terminal-again 'lending-nothing
                        (lambda (function &rest arguments) (declare (ignore function arguments)) (incf taken)))
    (unwind-protect
         (flet ((lent (signal seconds)
                  (tuatara.frontend:frontend-lend-terminal
                   f (lambda (given-up)
                       (false (car given-up))
                       (sb-posix:kill (sb-posix:getpid) signal)
                       (tuatara.runtime:wait-until (lambda () (car given-up)) seconds)
                       (car given-up)))))
           (setf tuatara.frontend:*ending-handler* nil tuatara.frontend:*ending-asked* nil)
           (false (lent sb-unix:sigtstp 0.3))
           ;; a client, with no handler of its own: asked to end (SIGTERM), it is given up, and ends once the
           ;; terminal is taken again
           (let ((asked '()))
             (sb-int:encapsulate 'tuatara.frontend.tui::ask-to-end-again 'noting
                                 (lambda (function)
                                   (declare (ignore function))
                                   (false tuatara.frontend:*terminal-lent*)
                                   (push taken asked)))
             (unwind-protect (true (lent sb-unix:sigterm 10))
               (sb-int:unencapsulate 'tuatara.frontend.tui::ask-to-end-again 'noting))
             (is equal '(2) asked "ended once, after the terminal was taken again"))
           (dolist (signal (list sb-unix:sigint sb-unix:sigquit))
             (true (lent signal 10) "~d" signal))
           (is = 4 taken)
           ;; an editor, its signals its own: C-c gives the terminal up alone, the others end the editor too, and
           ;; still do once the terminal is taken again
           (let ((ended (list 0)))
             (sb-int:encapsulate 'tuatara.defaults::ask-editor-to-end 'counting
                                 (lambda (function end) (declare (ignore function end)) (incf (car ended))))
             (unwind-protect
                  (progn
                    (tuatara.defaults::end-on-signals nil signals)
                    (true (lent sb-unix:sigint 10))
                    (is = 0 (car ended))
                    (true (lent sb-unix:sigterm 10))
                    (is = 1 (car ended))
                    ;; asked to end already, nothing is asked there
                    (true (tuatara.frontend:frontend-lend-terminal f #'car))
                    (setf tuatara.frontend:*ending-asked* nil)
                    (true (lent sb-unix:sighup 10))
                    (is = 2 (car ended))
                    (sb-posix:kill (sb-posix:getpid) sb-unix:sigterm)
                    (true (wait-until (lambda () (= 3 (car ended))) 10) "SIGTERM after the loan"))
               (sb-int:unencapsulate 'tuatara.defaults::ask-editor-to-end 'counting)))
           (is = 8 taken)
           (false tuatara.frontend:*terminal-lent*))
      (sb-sys:enable-interrupt sb-unix:sighup :ignore)
      (sb-sys:enable-interrupt sb-unix:sigterm #'sb-unix::sigterm-handler)
      (sb-sys:enable-interrupt sb-unix:sigint #'sb-unix::sigint-handler)
      (setf tuatara.frontend:*ending-handler* (first before) tuatara.frontend:*ending-asked* (second before))
      (sb-int:unencapsulate 'tuatara.frontend.tui::give-terminal-back 'lending-nothing)
      (sb-int:unencapsulate 'tuatara.frontend.tui::take-terminal-again 'lending-nothing))))

(define-test (tui terminal-resize-wakes-the-wait)
  ;; a resize (SIGWINCH) wakes the wait for events, so that it needs no timeout to notice one
  (let ((f (tuatara.frontend.tui:make-tui-frontend))
        (wake (tuatara.io:make-wake-pipe)))
    (setf (tuatara.frontend.tui::tui-wake f) wake)
    (setf (car tuatara.frontend.tui::**terminal-resized**) nil)
    (unwind-protect
         (progn
           (tuatara.frontend.tui::watch-terminal-size f)
           (sb-posix:kill (sb-posix:getpid) sb-unix:sigwinch)
           (true (consp (tuatara.io:wait-for-fds (list (car wake)) 5)) "the wake pipe was written")
           (true (car tuatara.frontend.tui::**terminal-resized**)))
      (sb-sys:enable-interrupt sb-unix:sigwinch :default)
      (setf (car tuatara.frontend.tui::**terminal-resized**) nil
            (tuatara.frontend.tui::tui-wake f) nil)
      (tuatara.io:close-wake-pipe wake))))

(define-test (tui wake-and-resize-drained-together-still-tick)
  ;; a wake written beside a resize is not lost: the tick it asks for is given
  (setf (car tuatara.frontend.tui::**frontend-woken**) nil
        (car tuatara.frontend.tui::**terminal-resized**) t)
  (unwind-protect
       (progn
         (false (tuatara.frontend.tui::wake-gives-tick-p) "a resize alone gives no tick")
         (setf (car tuatara.frontend.tui::**frontend-woken**) t)
         (true (tuatara.frontend.tui::wake-gives-tick-p) "a wake with a resize gives one")
         (false (car tuatara.frontend.tui::**frontend-woken**)))
    (setf (car tuatara.frontend.tui::**terminal-resized**) nil)))

(defun call-with-terminal-stood-in (function)
  "Call FUNCTION with a frontend whose terminal is stood in for, 80 by 24 cells
of 8 by 16 pixels, drawing pictures in place of text, and with a function of a
function of no arguments: it calls that one and returns what this sent the
terminal, a list of control sequences without their ESC, pictures' commands
from their _G on."
  (let ((sent '()))
    (flet ((take (control) (push control sent)))
      (with-functions-replaced
          ((tuatara.frontend.tui::%wmove (lambda (window y x) (declare (ignore window y x)) 0))
           (tuatara.frontend.tui::%getmaxx (lambda (window) (declare (ignore window)) 80))
           (tuatara.frontend.tui::%getmaxy (lambda (window) (declare (ignore window)) 24))
           (tuatara.frontend.tui::%getcurx (lambda (window) (declare (ignore window)) 5))
           (tuatara.frontend.tui::%wclrtoeol (lambda (window) (declare (ignore window)) 0))
           (tuatara.frontend.tui::%werase (lambda (window) (declare (ignore window)) 0))
           (tuatara.frontend.tui::%wbkgd (lambda (window ch) (declare (ignore window ch)) 0))
           (tuatara.frontend.tui::%wrefresh (lambda (window) (declare (ignore window)) 0))
           (tuatara.frontend.tui::%curs-set (lambda (visibility) (declare (ignore visibility)) 0))
           (tuatara.frontend.tui::%waddstr-octets (lambda (window octets) (declare (ignore window octets)) 0))
           (tuatara.frontend.tui::attributes-on (lambda (window attrs) (declare (ignore window attrs))))
           (tuatara.frontend.tui::attributes-off (lambda (window) (declare (ignore window))))
           (tuatara.frontend.tui::spec-attributes (lambda (spec) (declare (ignore spec)) 1))
           (tuatara.frontend.tui::background-character (lambda (attrs) (declare (ignore attrs)) 32))
           (tuatara.frontend.tui::cursor-colour-code (lambda (colour) (declare (ignore colour)) :default))
           (tuatara.frontend.tui::pictures-in-text-p (constantly t))
           (tuatara.io:terminal-window-size (lambda (fd) (declare (ignore fd)) (values 24 80 640 384)))
           (tuatara.frontend.tui::send-image (lambda (image number) (declare (ignore image number))))
           (tuatara.frontend.tui::kitty-command
            (lambda (control &optional (payload "")) (take (format nil "_G~a;~a" control payload))))
           (tuatara.frontend.tui::pair-for (constantly 1))
           (tuatara.frontend.tui::colour-pair (constantly 0))
           (tuatara.frontend.tui::%waddstr (lambda (window text) (declare (ignore window text)) 0))
           (tuatara.frontend.tui::terminal-control
            (lambda (control &rest arguments) (declare (ignore arguments)) (take control))))
        (let ((f (tuatara.frontend.tui:make-tui-frontend))
              (tuatara.frontend.tui::*shown-frame* nil)
              (tuatara.frontend.tui::*colours* t)
              (tuatara.frontend.tui::*terminal-colours* 256)
              (tuatara-user:*tui-pictures* t))
          (setf (tuatara.frontend.tui::tui-window f) :window)
          (funcall function f (lambda (work)
                                (setf sent '())
                                (funcall work)
                                (reverse sent))))))))

(defun paint-stood-in-frame (f text column &optional image)
  "Paint a frame on F: TEXT as its first row, its first two characters bold, the
cursor at COLUMN of it, and IMAGE, when given, in two cells under it."
  (tuatara.frontend:frontend-begin-frame f)
  (tuatara.frontend:frontend-put-row f 0 text :spans '((0 2 :bold)))
  (when image (tuatara.frontend:frontend-put-image f image 1 0 2 1))
  (tuatara.frontend:frontend-set-cursor f 0 column :block)
  (tuatara.frontend:frontend-end-frame f))

(define-test (tui frame-the-same-not-sent-again)
  ;; a timer that wakes the editor with nothing changed (the mode line's signs fading) paints a frame the same as
  ;; the one on the screen: it is not sent, so the terminal gets no empty frame half a second after each key; in
  ;; a terminal that draws pictures in place of text, a frame that differs only by its picture is sent
  (call-with-terminal-stood-in
   (lambda (f sent-by)
     (flet ((frame (text column &optional image)
              (and (member "[?2026h" (funcall sent-by (lambda () (paint-stood-in-frame f text column image)))
                           :test #'string=)
                   t)))
       (true (frame "hello" 5) "the first frame is sent")
       (false (frame "hello" 5) "the same frame again is not")
       (true (frame "hullo" 5) "a row changed is sent")
       (true (frame "hullo" 4) "the cursor moved is sent")
       (false (frame "hullo" 4) "and the same again is not")
       (with-functions-replaced ((tuatara.frontend.tui::frame-row-hash (constantly 7)))
         (true (frame "hallo" 4) "with one hash for every row")
         (true (frame "hello" 4) "a frame of the same hash and another row is sent")
         (false (frame "hello" 4) "and the same again is not"))
       (let ((kea (tuatara.frontend:make-image 2 1 3 (make-array 6 :element-type '(unsigned-byte 8))))
             (kaka (tuatara.frontend:make-image 2 1 3 (make-array 6 :element-type '(unsigned-byte 8)))))
         (true (frame "hullo" 4 kea) "a frame with a picture is sent")
         (false (frame "hullo" 4 kea) "the same again is not")
         (true (frame "hullo" 4 kaka) "another picture in the same cells is sent"))))))

(define-test (tui no-frame-without-a-picture-in-kitty)
  ;; kitty 0.48.2 leaves the first picture after a frame with none undrawn until something else wakes it: each frame
  ;; that shows none has a clear one, and a frame not sent sends none; it is taken away with the other pictures
  (call-with-terminal-stood-in
   (lambda (f sent-by)
     (flet ((clear-put (text &optional image)
              (count-if (lambda (control) (uiop:string-prefix-p "_Ga=T,f=32,s=1,v=1,i=17," control))
                        (funcall sent-by (lambda () (paint-stood-in-frame f text 0 image))))))
       (let ((kea (tuatara.frontend:make-image 2 1 3 (make-array 6 :element-type '(unsigned-byte 8)))))
         (is = 1 (clear-put "hello"))
         (is = 0 (clear-put "hello"))
         (is = 1 (clear-put "hullo"))
         (is = 0 (clear-put "hullo" kea))
         (is = 1 (clear-put "hullo"))
         (let ((tuatara-user:*tui-pictures* nil))
           (is = 0 (clear-put "hallo")))
         (with-functions-replaced ((tuatara.frontend.tui::pictures-in-text-p (constantly nil)))
           (is = 0 (clear-put "hollo")))))
     (true (find "_Ga=d,d=I,i=17,q=2;" (funcall sent-by (lambda () (tuatara.frontend.tui::forget-images f t)))
                 :test #'string=))
     ;; nearly every key sends it: its words are not made anew each time
     (with-functions-replaced ((tuatara.frontend.tui::kitty-command
                                (lambda (control &optional payload) (declare (ignore control payload)))))
       (let ((before (bytes-consed)))
         (dotimes (i 1000)
           (tuatara.frontend.tui::put-clear-picture f))
         (let ((consed (- (bytes-consed) before)))
           (true (< consed 200000) "~:d octets for 1,000 frames" consed))))
     ;; its number is no other picture's
     (false (loop for count below 4096
                  thereis (= (tuatara.frontend.tui::clear-picture-id) (tuatara.frontend.tui::kitty-image-id count)))))))

(define-test (tui kitty-key-past-the-last-character)
  ;; a CSI u key whose code, shifted code, base or text is past the last character is no key, not an error
  (dolist (parameters '("57;1;1114112u" "1114112;1" "97:1114112;2" "97::1114112;1" "97;;97:1114112"))
    (false (tuatara.frontend.tui::kitty-key (string-right-trim "u" parameters)) "~a" parameters)))

(define-test (tui frame-hash-reads-every-face-of-a-list)
  ;; two rows whose spans differ only in a fifth face of a list hash apart, so the second is sent
  (flet ((hash (fifth)
           (tuatara.frontend.tui::frame-row-hash 0 0 "words" nil
                                                 (list (list 0 5 (list :bold :italic :underline :region fifth))))))
    (isnt = (hash :highlight) (hash :warning))
    (isnt = (tuatara.frontend.tui::frame-row-hash 0 0 "words" '(:a :b :c :d :highlight) '())
        (tuatara.frontend.tui::frame-row-hash 0 0 "words" '(:a :b :c :d :warning) '()))))

(defun tui-read-typed (text)
  "The events the terminal frontend makes of TEXT read after an ESC, as if the
terminal sent it, each character at once, then nothing."
  (tuatara.frontend.tui::load-ncurses)
  (let ((left (coerce text 'list))
        (f (make-instance 'tuatara.frontend.tui::tui-frontend))
        (window (sb-sys:int-sap 0)))
    (sb-int:encapsulate 'tuatara.frontend.tui::read-wide-char 'typed
                        (lambda (function window)
                          (declare (ignore function window))
                          (if left (values 0 (char-code (pop left))) (values -1 0))))
    (unwind-protect
         (let ((first (let ((tuatara.frontend.tui::*kitty-keyboard-on* nil))
                        (tuatara.frontend.tui::read-escape-sequence f window))))
           (values (remove nil (cons first (tuatara.frontend.tui::tui-pending f))) left))
      (sb-int:unencapsulate 'tuatara.frontend.tui::read-wide-char 'typed))))

(define-test (tui late-picture-answer-is-no-key)
  ;; a picture's answer coming late (ESC _ G ... ESC \) is read whole and is no key; M-_ typed is still a key
  (let ((tuatara.frontend.tui::*terminal-answer-late* t))
    (multiple-value-bind (events left) (tui-read-typed (format nil "_Gi=31;OK~c\\" #\Escape))
      (is equal '() events)
      (is equal '() left))
    ;; the device attributes end the answers: none comes after them
    (tui-read-typed "[?62;c")
    (false tuatara.frontend.tui::*terminal-answer-late*))
  (flet ((keys (text)
           (mapcar (lambda (event) (tuatara.frontend:key-description
                                    (tuatara.frontend:key-spec (tuatara.frontend:event-key event))))
                   (tui-read-typed text))))
    (is equal '("M-_" "x") (keys "_x"))
    ;; with no answer to come, G after it is a key too
    (let ((tuatara.frontend.tui::*terminal-answer-late* nil))
      (is equal '("M-_" "G") (keys "_G")))))

(define-test (tui frame-told-from-one-of-the-same-hash)
  ;; two frames of one hash are told apart by their rows, and a frame the same is not
  (let ((f (tuatara.frontend.tui:make-tui-frontend)))
    (flet ((paint (string face spans)
             (tuatara.frontend.tui::clear-painted-rows f 2)
             (tuatara.frontend.tui::note-painted-row f 1 string face spans)
             (prog1 (tuatara.frontend.tui::rows-as-shown-p f)
               (rotatef (tuatara.frontend.tui::tui-painted-rows f) (tuatara.frontend.tui::tui-shown-rows f)))))
      (false (paint "kiwi" nil '((0 2 :bold))))
      (true (paint (copy-seq "kiwi") nil (list (list 0 2 :bold))))
      (false (paint "kiwo" nil '((0 2 :bold))))
      (false (paint "kiwo" :region '((0 2 :bold))))
      (false (paint "kiwo" :region '((0 3 :bold)))))
    ;; a face of many attributes differs in its last one
    (isnt = (tuatara.frontend.tui::face-hash '((:fg "#010203" :bg "#040506" :bold t :underline "#000001") :region))
          (tuatara.frontend.tui::face-hash '((:fg "#010203" :bg "#040506" :bold t :underline "#000002") :region)))))

(define-test (tui clipboard-wait-given-up-on-c-g)
  ;; a paste waiting for a change of the clipboard being read is given up on with C-g, at once
  (let ((kept (tuatara.frontend:make-clipboard-kept))
        (answer :none)
        (seconds nil))
    (tuatara.frontend:clipboard-read-done kept "before")
    (tuatara.frontend:clipboard-read-begun kept)
    (run-keys (list (lambda ()
                      ;; the C-g queued after this counts as typed while it waits
                      (setf (tuatara.frontend.fake:fake-pending
                             (tuatara.command:editor-frontend tuatara.command:*editor*))
                            (lambda (f) (tuatara.frontend.fake::fake-events f)))
                      (let ((start (get-internal-real-time)))
                        (setf answer (multiple-value-list (tuatara.command:wait-for-clipboard-text kept))
                              ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                              seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second))))
                    "C-g"))
    (is equal '(nil t) answer)
    (true (and seconds (< seconds 1/2)) "waited ~a s" seconds)))

(define-test (tui clipboard-written-in-the-background)
  ;; a copy hands the text to the clipboard's program and returns at once; the newest text given meanwhile
  ;; is the one written
  (with-test-directory (dir)
    (let* ((out (tuatara.io:native (merge-pathnames "clipboard" dir)))
           (writer (put-program (merge-pathnames "copy.sh" dir) (format nil "#!/bin/sh~%sleep 1~%cat > ~a~%" out)))
           (tuatara.frontend.tui::*clipboard-programs* (list (list writer) (list writer)))
           (tuatara.frontend.tui::*clipboard-writer* nil)
           (f (make-instance 'tuatara.frontend.tui::tui-frontend)))
      (let ((start (get-internal-real-time)))
        (true (tuatara.frontend:frontend-set-clipboard f "first"))
        (true (tuatara.frontend:frontend-set-clipboard f "second"))
        (true (tuatara.frontend:frontend-set-clipboard f "third"))
        (true (< (- (get-internal-real-time) start) (* 1/2 internal-time-units-per-second))))
      (loop repeat 100 until (equal (ignore-errors (file-text out)) "third") do (sleep 0.1))
      (is equal "third" (ignore-errors (file-text out))))))

(define-test (tui clipboard-read-after-a-copy)
  ;; the clipboard read straight after a copy gives the text copied, while its program is still writing it
  (with-test-directory (dir)
    (let* ((out (tuatara.io:native (merge-pathnames "clipboard" dir)))
           (writer (put-program (merge-pathnames "copy.sh" dir) (format nil "#!/bin/sh~%sleep 1~%cat > ~a~%" out)))
           (reader (put-program (merge-pathnames "paste.sh" dir) (format nil "#!/bin/sh~%cat ~a~%" out)))
           (tuatara.frontend.tui::*clipboard-programs* (list (list writer) (list reader)))
           (tuatara.frontend.tui::*clipboard-writer* nil)
           (f (make-instance 'tuatara.frontend.tui::tui-frontend)))
      (alexandria:write-string-into-file "old" out)
      (true (tuatara.frontend:frontend-set-clipboard f "new"))
      (is equal "new" (tuatara.frontend:frontend-clipboard f))
      (loop repeat 100 until (equal (ignore-errors (file-text out)) "new") do (sleep 0.1))
      (is equal "new" (tuatara.frontend:frontend-clipboard f)))))

(define-test (tui clipboard-read-before-its-watch-saw-a-copy)
  ;; a copy written is what a read gives until the watch of the clipboard has read it back, not the text the watch
  ;; had from before; what another program puts there after it counts from then
  (with-test-directory (dir)
    (let* ((writer (put-program (merge-pathnames "copy.sh" dir) (format nil "#!/bin/sh~%cat > /dev/null~%")))
           (kept (tuatara.frontend:make-clipboard-kept))
           (tuatara.frontend.tui::*clipboard-programs* (list (list writer) (list writer)))
           (tuatara.frontend.tui::*clipboard-writer* nil)
           (tuatara.frontend.tui::*clipboard-watch* (tuatara.frontend.tui::make-clipboard-watch :kept kept))
           (f (make-instance 'tuatara.frontend.tui::tui-frontend)))
      (flet ((watch-reads (text)
               (tuatara.frontend:clipboard-read-begun kept)
               (tuatara.frontend:clipboard-read-done kept text)))
        (watch-reads "old")
        (true (tuatara.frontend:frontend-set-clipboard f "new"))
        (true (tuatara.frontend.tui::finish-clipboard-writing 10))
        (is equal "new" (tuatara.frontend:frontend-clipboard f))
        (watch-reads "new")
        (is equal "new" (tuatara.frontend:frontend-clipboard f))
        (watch-reads "from elsewhere")
        (is equal "from elsewhere" (tuatara.frontend:frontend-clipboard f))))))

(define-test (tui clipboard-copied-here-and-elsewhere-in-any-order)
  ;; what a paste gives after a copy here, one elsewhere and the watch's reads of both, in each order they come in:
  ;; :WRITE and :WRITTEN a copy here, :FAILED one that was not written, :BEGIN a read begun, a text what one brought
  (flet ((pasted (&rest steps)
           (let ((kept (tuatara.frontend:make-clipboard-kept)))
             (tuatara.frontend:clipboard-read-begun kept)
             (tuatara.frontend:clipboard-read-done kept "old")
             (dolist (step steps)
               (case step
                 (:write (tuatara.frontend:clipboard-write-begun kept "ours"))
                 (:written (tuatara.frontend:clipboard-write-done kept t))
                 (:failed (tuatara.frontend:clipboard-write-done kept nil))
                 (:begin (tuatara.frontend:clipboard-read-begun kept))
                 (t (tuatara.frontend:clipboard-read-done kept step))))
             (if (tuatara.frontend:clipboard-kept-settled-p kept)
                 (tuatara.frontend:clipboard-kept-value kept)
                 :waits))))
    ;; the watch has not told of the copy yet, reads it, and then what is copied elsewhere
    (is equal "ours" (pasted :write :written))
    (is equal :waits (pasted :write :written :begin))
    (is equal "ours" (pasted :write :written :begin "ours"))
    (is equal :waits (pasted :write :written :begin "ours" :begin))
    (is equal "theirs" (pasted :write :written :begin "ours" :begin "theirs"))
    ;; copied elsewhere before the copy here was read: its read, or both, bring that
    (is equal "theirs" (pasted :write :written :begin "theirs"))
    (is equal "theirs" (pasted :write :written :begin "theirs" :begin "theirs"))
    ;; the copy here read before its program has ended
    (is equal "ours" (pasted :write :begin "ours" :written))
    (is equal :waits (pasted :write :begin "ours" :written :begin))
    (is equal "theirs" (pasted :write :begin "ours" :written :begin "theirs"))
    ;; and something copied elsewhere before that end too
    (is equal :waits (pasted :write :begin "ours" :begin :written))
    (is equal "theirs" (pasted :write :begin "ours" :begin :written "theirs"))
    (is equal "theirs" (pasted :write :begin "ours" :begin "theirs" :written))
    (is equal "theirs" (pasted :write :begin "theirs" :written))
    ;; its read under way as the program ends: nothing is waited for, and the next change counts
    (is equal "ours" (pasted :write :begin :written))
    (is equal "ours" (pasted :write :begin :written "ours"))
    (is equal :waits (pasted :write :begin :written "ours" :begin))
    (is equal "theirs" (pasted :write :begin :written "ours" :begin "theirs"))
    ;; a read of a change from before the copy, whenever it comes in
    (is equal "ours" (pasted :begin :write "old" :written))
    (is equal "ours" (pasted :begin :write :written "old"))
    (is equal "ours" (pasted :begin :write :written "old" :begin "ours"))
    (is equal "theirs" (pasted :begin :write :written "old" :begin "theirs"))
    ;; a copy that could not be written leaves the clipboard as it was
    (is equal "old" (pasted :write :failed))
    (is equal "theirs" (pasted :write :begin :failed "theirs"))))

(define-test (tui clipboard-copied-elsewhere-read-after-a-copy-here)
  ;; a copy here read by the watch before its program has ended; then something is copied elsewhere, and a paste while
  ;; that is being read waits for it
  (with-test-directory (dir)
    (let* ((writer (put-program (merge-pathnames "copy.sh" dir) (format nil "#!/bin/sh~%cat > /dev/null~%sleep 0.3~%")))
           (kept (tuatara.frontend:make-clipboard-kept))
           (tuatara.frontend.tui::*clipboard-programs* (list (list writer) (list writer)))
           (tuatara.frontend.tui::*clipboard-writer* nil)
           (tuatara.frontend.tui::*clipboard-watch* (tuatara.frontend.tui::make-clipboard-watch :kept kept))
           (f (make-instance 'tuatara.frontend.tui::tui-frontend)))
      (tuatara.frontend:clipboard-read-begun kept)
      (tuatara.frontend:clipboard-read-done kept "old")
      (tuatara.frontend:frontend-set-clipboard f "ours")
      (sleep 0.1)
      (tuatara.frontend:clipboard-read-begun kept)
      (tuatara.frontend:clipboard-read-done kept "ours")
      (true (tuatara.frontend.tui::finish-clipboard-writing 10))
      (is equal "ours" (tuatara.frontend:frontend-clipboard f))
      (tuatara.frontend:clipboard-read-begun kept)
      (let ((reading (sb-thread:make-thread (lambda ()
                                              (sleep 0.3)
                                              (tuatara.frontend:clipboard-read-done kept "theirs")))))
        (is equal "theirs" (tuatara.frontend:frontend-clipboard f))
        (sb-thread:join-thread reading)))))

(define-test (tui clipboard-writer-goes-on-after-an-error)
  ;; a copy whose writing goes wrong is let go: a read asks the clipboard again, and the next copy is written
  (with-test-directory (dir)
    (let* ((out (tuatara.io:native (merge-pathnames "clipboard" dir)))
           (writer (put-program (merge-pathnames "copy.sh" dir) (format nil "#!/bin/sh~%cat > ~a~%" out)))
           (tuatara.frontend.tui::*clipboard-programs* (list (list writer) (list writer)))
           (tuatara.frontend.tui::*clipboard-writer* nil)
           (f (make-instance 'tuatara.frontend.tui::tui-frontend)))
      (sb-int:encapsulate 'tuatara.io:program-output 'failing
                          (lambda (function command &rest keys)
                            (if (equal (getf keys :input) "goes wrong")
                                (error "a stand-in failure")
                                (apply function command keys))))
      (unwind-protect
           (progn
             (true (tuatara.frontend:frontend-set-clipboard f "goes wrong"))
             (true (tuatara.runtime:wait-until
                    (lambda () (null (tuatara.frontend.tui::pending-clipboard-text (list writer))))
                    10))
             (true (tuatara.frontend:frontend-set-clipboard f "written"))
             (true (tuatara.runtime:wait-until (lambda () (equal (ignore-errors (file-text out)) "written")) 10))
             (is equal "written" (ignore-errors (file-text out))))
        (sb-int:unencapsulate 'tuatara.io:program-output 'failing)))))

(define-test (tui clipboard-secret-kept-from-debug-log)
  ;; a secret copied while a copy that was no secret came first stays out of the debug log when the clipboard's
  ;; program does not take it
  (drain-debug-reports)
  (with-test-directory (dir)
    (let* ((takes (put-program (merge-pathnames "takes.sh" dir) (format nil "#!/bin/sh~%cat > /dev/null~%")))
           (quits (put-program (merge-pathnames "quits.sh" dir) (format nil "#!/bin/sh~%exit 0~%")))
           (tuatara.frontend.tui::*clipboard-writer* nil)
           (secret (concatenate 'string "tuatara-secret-marker " (make-string 300000 :initial-element #\x))))
      ;; the calls of a failure are written the first time it comes from its place: as if it never came before
      (sb-thread:with-mutex (tuatara.runtime::*error-report-lock*)
        (let ((places tuatara.runtime::*error-report-places*))
          (loop for key being the hash-keys of places
                when (equal (car key) "giving ~a its input") do (remhash key places))))
      (unwind-protect
           (progn
             (tuatara.runtime:set-debug t)
             (tuatara.frontend.tui::give-clipboard-text (list takes) "no secret")
             (true (tuatara.runtime:wait-until
                    (lambda () (null (tuatara.frontend.tui::pending-clipboard-text (list takes))))
                    10))
             (let ((tuatara.runtime:*secret-at-hand* t))
               (tuatara.frontend.tui::give-clipboard-text (list quits) secret))
             (true (tuatara.runtime:wait-until
                    (lambda () (null (tuatara.frontend.tui::pending-clipboard-text (list quits))))
                    10))
             (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                while report collect (princ-to-string (fourth report)))))
               (true (find-if (lambda (text) (search "its input failed" text)) texts) "~s" texts)
               (false (find-if (lambda (text) (search "tuatara-secret-marker" text)) texts))))
        (drain-debug-reports)))))

(define-test (tui clipboard-written-before-stop)
  ;; quitting just after a copy waits for the clipboard's program to write it, a second at most
  (with-test-directory (dir)
    (flet ((stop-after-copy (pause)
             (let* ((out (tuatara.io:native (merge-pathnames (format nil "clipboard-~a" pause) dir)))
                    (writer (put-program (merge-pathnames (format nil "copy-~a.sh" pause) dir)
                                         (format nil "#!/bin/sh~%sleep ~a~%cat > ~a~%" pause out)))
                    (tuatara.frontend.tui::*clipboard-programs* (list (list writer) (list writer)))
                    (tuatara.frontend.tui::*clipboard-writer* nil)
                    (tuatara.frontend.tui::*clipboard-watch* nil)
                    (f (make-instance 'tuatara.frontend.tui::tui-frontend))
                    (start (get-internal-real-time)))
               (true (tuatara.frontend:frontend-set-clipboard f "copied"))
               (tuatara.frontend:frontend-stop f)
               (values (ignore-errors (file-text out))
                       (/ (- (get-internal-real-time) start) internal-time-units-per-second)))))
      (is equal "copied" (stop-after-copy "0.2"))
      (multiple-value-bind (text seconds) (stop-after-copy "4")
        (false text)
        (true (< seconds 3) "stopping took ~,1f s" seconds)))))

(defun tui-next-event-reading (text &key (kitty nil))
  "The event the terminal frontend's NEXT-EVENT gives when the terminal sends
TEXT, each character there at once, and after it says again and again that
it has input with none to read, as a terminal that hung up does. KITTY is
whether the kitty keyboard protocol is taken as on."
  (tuatara.frontend.tui::load-ncurses)
  (let ((left (coerce text 'list))
        (f (tuatara.frontend.tui:make-tui-frontend))
        (me sb-thread:*current-thread*))
    (setf (tuatara.frontend.tui::tui-window f) (sb-sys:int-sap 0)
          (tuatara.frontend.tui::tui-wake f) (cons -2 -3)
          (tuatara.frontend.tui::tui-padding f) (list 0 0 0 0))
    (sb-int:encapsulate 'tuatara.io:wait-for-fds 'terminal-read
                        (lambda (function fds seconds)
                          (if (eq sb-thread:*current-thread* me) (list 0) (funcall function fds seconds))))
    (unwind-protect
         (with-functions-replaced ((tuatara.frontend.tui::read-wide-char
                                    (lambda (window)
                                      (declare (ignore window))
                                      (if left (values 0 (char-code (pop left))) (values -1 0))))
                                   (tuatara.frontend.tui::%nodelay (lambda (window on) (declare (ignore window on)) 0))
                                   (tuatara.frontend.tui::%keypad (lambda (window on) (declare (ignore window on)) 0))
                                   (tuatara.frontend.tui::follow-terminal-size (lambda (f) (declare (ignore f))))
                                   (tuatara.frontend.tui::decide-kitty-keyboard (lambda ())))
           (let ((tuatara.frontend.tui::*kitty-keyboard-on* kitty))
             (tuatara.frontend.tui::next-event f nil)))
      (sb-int:unencapsulate 'tuatara.io:wait-for-fds 'terminal-read))))

(define-test (tui mouse-reports-of-no-use-are-no-hang-up)
  ;; reports of the right button dragged give no key, but they were read: however many come, the terminal has
  ;; not hung up, and the key after them is read
  (let ((event (tui-next-event-reading
                (format nil "~{~a~}b" (loop for column from 1 to 80
                                            collect (format nil "~c[<34;~d;10M" #\Escape column))))))
    (is eq :key (tuatara.frontend:event-kind event))
    (is equal "b" (tuatara.frontend:key-description
                   (tuatara.frontend:key-spec (tuatara.frontend:event-key event)))))
  (is eq :quit (tuatara.frontend:event-kind (tui-next-event-reading ""))))

(define-test (tui lent-terminal-keyboard-asked-on-the-editor-screen)
  ;; the terminal keeps the kitty keyboard's modes for each screen apart: taken back, the editor's screen is
  ;; shown again before the protocol is asked for, so that it is on there and not on the shell's screen
  (with-functions-replaced ((tuatara.frontend.tui::%endwin (lambda () (write-string "<leave>")))
                            (tuatara.frontend.tui::%clearok (lambda (window on) (declare (ignore window on))))
                            (tuatara.frontend.tui::%wrefresh (lambda (window)
                                                               (declare (ignore window))
                                                               (write-string "<enter>")))
                            (tuatara.frontend.tui::forget-images (lambda (f all) (declare (ignore f all)))))
    (let ((f (tuatara.frontend.tui:make-tui-frontend))
          (tuatara.frontend.tui::*kitty-keyboard-on* t)
          (tuatara.frontend.tui::*kitty-flags* 5)
          (tuatara-user:*altgr-as-meta* nil)
          (tuatara.frontend.tui::*saved-stderr* nil)
          (tuatara.frontend.tui::*shared-pictures* '()))
      (setf (tuatara.frontend.tui::tui-window f) :window)
      (let* ((out (with-output-to-string (*standard-output*)
                    (tuatara.frontend:frontend-lend-terminal f (lambda (given-up)
                                                                  (declare (ignore given-up))
                                                                  (write-string "<lent>")))))
             (pop (search (format nil "~c[<u" #\Escape) out))
             (push (search (format nil "~c[>5u" #\Escape) out)))
        (true (and pop push) "~s" out)
        (true (< pop (search "<leave>" out)) "taken off on the editor's screen: ~s" out)
        (true (< (search "<enter>" out) push) "put on again on the editor's screen: ~s" out)))))

(define-test (tui screen-started-again-follows-the-mouse-and-background)
  ;; other colours and no mouse asked for together, as an init file does: the screen started again for the colours
  ;; still tells the terminal to stop reporting the mouse, and paints the theme's background on its new window;
  ;; ncurses is told while it starts never to move the cursor with tabs, which the terminal keeps in its cells,
  ;; and the variable saying so is gone after, for the programs started later
  (let ((no-hard-tabs :not-started))
    (flet ((none (&rest arguments) (declare (ignore arguments)) 0))
      (with-functions-replaced ((tuatara.frontend.tui::%endwin #'none)
                                (tuatara.frontend.tui::%newterm (lambda (&rest arguments)
                                                                  (declare (ignore arguments))
                                                                  (setf no-hard-tabs
                                                                        (sb-posix:getenv "NCURSES_NO_HARD_TABS"))
                                                                  (sb-sys:int-sap 1)))
                                (tuatara.frontend.tui::%set-term #'none)
                                (tuatara.frontend.tui::%keypad #'none)
                                (tuatara.frontend.tui::stdscr (lambda () (sb-sys:int-sap 0)))
                                (tuatara.frontend.tui::direct-terminal-type (constantly nil))
                                (tuatara.frontend.tui::define-terminal-keys #'none)
                                (tuatara.frontend.tui::%has-colors (constantly nil))
                                (tuatara.frontend.tui::%raw #'none)
                                (tuatara.frontend.tui::%noecho #'none)
                                (tuatara.frontend.tui::%nonl #'none)
                                (tuatara.frontend.tui::%typeahead #'none)
                                (tuatara.frontend.tui::%set-escdelay #'none)
                                (tuatara.frontend.tui::%curs-set #'none)
                                (tuatara.frontend.tui::%clearok #'none)
                                (tuatara.frontend.tui::queue-resize #'none))
        (let ((f (tuatara.frontend.tui:make-tui-frontend))
              (tuatara-user:*tui-colours* 256) (tuatara-user:*tui-mouse* nil) (tuatara-user:*mouse* t)
              (tuatara.frontend.tui::*colours-wanted* :not-asked)
              (tuatara.frontend.tui::*kitty-keyboard-on* nil)
              (tuatara.frontend.tui::*screen* nil)
              (tuatara.frontend.tui::*colours* nil)
              (tuatara.frontend.tui::*terminal-colours* 0)
              (tuatara.frontend.tui::*colours-why* "")
              (tuatara.frontend.tui::*shown-frame* nil)
              (tuatara.frontend.tui::*background-generation* 7))
          (setf (tuatara.frontend.tui::tui-window f) (sb-sys:int-sap 0) (tuatara.frontend.tui::tui-mouse f) t
                (tuatara.frontend.tui::tui-padding f)
                (multiple-value-list (tuatara.frontend:padding-sides tuatara-user:*tui-padding*)))
          (let ((out (with-output-to-string (*standard-output*) (tuatara.frontend:frontend-settings-changed f))))
            (true (search (format nil "~c[?1002l" #\Escape) out) "the mouse stopped: ~s" out)
            (false (tuatara.frontend.tui::tui-mouse f))
            (is = -1 tuatara.frontend.tui::*background-generation*)
            (is equal "1" no-hard-tabs)
            (false (sb-posix:getenv "NCURSES_NO_HARD_TABS"))))))))

(define-test (tui key-after-meta-bracket-kept)
  ;; M-[ and then a key whose own sequence follows at once (the up arrow, ESC [ A): both keys, and nothing of the
  ;; second typed as text
  (multiple-value-bind (events left) (tui-read-typed (format nil "[~c[Ax" #\Escape))
    (is equal '("M-[" "<up>") (mapcar (lambda (event) (tuatara.frontend:key-description
                                                      (tuatara.frontend:key-spec (tuatara.frontend:event-key event))))
                                      events))
    (is equal '(#\x) left)))

(define-test (tui paste-and-sequence-limits-hold-while-they-come)
  ;; a paste whose characters keep coming ends after *paste-most-seconds*, and a CSI sequence whose parameters
  ;; keep coming is broken off, so that neither holds the editor; the stand-in terminal stops after 100000
  (let* ((sent 0)
         (window (sb-sys:int-sap 0))
         (f (make-instance 'tuatara.frontend.tui::tui-frontend)))
    (with-functions-replaced ((tuatara.frontend.tui::read-wide-char
                               (lambda (window)
                                 (declare (ignore window))
                                 (if (< sent 100000) (progn (incf sent) (values 0 (char-code #\1))) (values -1 0))))
                              (tuatara.frontend.tui::%nodelay (lambda (window on) (declare (ignore window on)) 0))
                              (tuatara.frontend.tui::%keypad (lambda (window on) (declare (ignore window on)) 0)))
      (let ((tuatara.frontend.tui::*paste-most-seconds* 0)
            (tuatara.frontend.tui::*paste-pause-seconds* 0))
        (true (< (length (tuatara.frontend:event-text (tuatara.frontend.tui::read-paste f window))) 100)))
      (setf sent 0)
      (false (nth-value 1 (tuatara.frontend.tui::read-csi window)))
      (true (< sent 1000) "~d characters read" sent))))

(define-test (tui no-pictures-where-their-cells-have-no-colour)
  ;; a terminal that draws a picture in place of its cells knows the picture by their colour: with no colours (or
  ;; fewer than 256) no pictures are offered, as their cells would be blank
  (with-functions-replaced ((tuatara.frontend.tui::pictures-in-text-p (constantly t))
                            (tuatara.io:terminal-window-size (lambda (fd)
                                                               (declare (ignore fd))
                                                               (values 24 80 640 384))))
    (let ((f (tuatara.frontend.tui:make-tui-frontend))
          (tuatara-user:*tui-pictures* t))
      (setf (tuatara.frontend.tui::tui-window f) :window)
      (let ((tuatara.frontend.tui::*colours* nil) (tuatara.frontend.tui::*terminal-colours* 0))
        (false (tuatara.frontend:frontend-images-p f)))
      (let ((tuatara.frontend.tui::*colours* t) (tuatara.frontend.tui::*terminal-colours* 256))
        (true (tuatara.frontend:frontend-images-p f))))))

(define-test (tui long-paste-at-start-read-whole)
  ;; a paste made while the terminal's answer was read at the start is handed back whole, however long, and read as
  ;; a paste, not as keys
  (tuatara.frontend.tui::load-ncurses)
  (let ((f (tuatara.frontend.tui:make-tui-frontend))
        (me sb-thread:*current-thread*)
        (pasted (make-string 290 :initial-element #\a))
        (tuatara.frontend.tui::*keys-given-back* '())
        (tuatara.frontend.tui::*kitty-keyboard-on* nil))
    (setf (tuatara.frontend.tui::tui-window f) (sb-sys:int-sap 0)
          (tuatara.frontend.tui::tui-wake f) (cons -2 -3))
    (sb-int:encapsulate 'tuatara.io:wait-for-fds 'terminal-read
                        (lambda (function fds seconds)
                          (if (eq sb-thread:*current-thread* me) (list 0) (funcall function fds seconds))))
    (unwind-protect
         (with-functions-replaced ((tuatara.frontend.tui::%wget-wch (lambda (window place)
                                                                     (declare (ignore window place))
                                                                     -1))
                                   (tuatara.frontend.tui::%nodelay (lambda (window on) (declare (ignore window on)) 0))
                                   (tuatara.frontend.tui::%keypad (lambda (window on) (declare (ignore window on)) 0))
                                   (tuatara.frontend.tui::follow-terminal-size (lambda (f) (declare (ignore f))))
                                   (tuatara.frontend.tui::decide-kitty-keyboard (lambda ())))
           (tuatara.frontend.tui::give-back-keys (format nil "~c[200~~~a~c[201~~" #\Escape pasted #\Escape))
           (let ((event (tuatara.frontend.tui::next-event f nil)))
             (is eq :paste (tuatara.frontend:event-kind event))
             (is string= pasted (tuatara.frontend:event-text event))))
      (sb-int:unencapsulate 'tuatara.io:wait-for-fds 'terminal-read))))

(define-test (tui keys-handed-back-past-one-of-no-use)
  ;; a key handed back that is of no use (the right button dragged) is no event, and the keys handed back after it
  ;; are read at once, the terminal not waited on for them
  (tuatara.frontend.tui::load-ncurses)
  (let ((f (tuatara.frontend.tui:make-tui-frontend))
        (me sb-thread:*current-thread*)
        (waits 0)
        (tuatara.frontend.tui::*keys-given-back* '())
        (tuatara.frontend.tui::*kitty-keyboard-on* nil))
    (setf (tuatara.frontend.tui::tui-window f) (sb-sys:int-sap 0)
          (tuatara.frontend.tui::tui-wake f) (cons -2 -3)
          (tuatara.frontend.tui::tui-padding f) (list 0 0 0 0))
    (sb-int:encapsulate 'tuatara.io:wait-for-fds 'terminal-read
                        (lambda (function fds seconds)
                          (if (eq sb-thread:*current-thread* me)
                              (progn (incf waits) (list 0))
                              (funcall function fds seconds))))
    (unwind-protect
         (with-functions-replaced ((tuatara.frontend.tui::%wget-wch (lambda (window place)
                                                                     (declare (ignore window place))
                                                                     -1))
                                   (tuatara.frontend.tui::%nodelay (lambda (window on) (declare (ignore window on)) 0))
                                   (tuatara.frontend.tui::%keypad (lambda (window on) (declare (ignore window on)) 0))
                                   (tuatara.frontend.tui::follow-terminal-size (lambda (f) (declare (ignore f))))
                                   (tuatara.frontend.tui::decide-kitty-keyboard (lambda ())))
           (tuatara.frontend.tui::give-back-keys (format nil "~c[<34;5;10Mb" #\Escape))
           (let ((event (tuatara.frontend.tui::next-event f nil)))
             (is eq :key (tuatara.frontend:event-kind event))
             (is equal "b" (tuatara.frontend:key-description
                            (tuatara.frontend:key-spec (tuatara.frontend:event-key event))))
             (is = 0 waits)))
      (sb-int:unencapsulate 'tuatara.io:wait-for-fds 'terminal-read))))

(define-test (tui colours-on-a-terminal-of-few)
  ;; with no colours nothing stands in for a colour (no bold for the basic ones); on a terminal of eight, one of
  ;; the 256 becomes the nearest of its own (196, red, is red, not blue)
  (let ((tuatara.frontend.tui::*direct-colour* nil))
    (let ((tuatara.frontend.tui::*terminal-colours* 0))
      (is equal '(-1 0) (multiple-value-list (tuatara.frontend.tui::terminal-colour :red)))
      (is equal '(-1 0) (multiple-value-list (tuatara.frontend.tui::terminal-colour "#ff0000"))))
    (let ((tuatara.frontend.tui::*terminal-colours* 8))
      (is equal '(1 0) (multiple-value-list (tuatara.frontend.tui::terminal-colour 196))))))

(define-test (tui bar-cursor-cells)
  ;; another cursor of a split in a bar's shape comes as near the real bar as a cell allows: on a space a thin
  ;; bar at the cell's left edge in the cursor's colour, on a letter the letter in that colour, underlined; in a
  ;; terminal of eight colours an underline only
  (let ((theme tuatara.display::*current-theme*) (written '()) (pairs '()))
    (unwind-protect
         (with-functions-replaced ((tuatara.frontend.tui::%wmove (lambda (window y x) (declare (ignore window y x)) 0))
                                   (tuatara.frontend.tui::%getmaxx (lambda (window) (declare (ignore window)) 80))
                                   (tuatara.frontend.tui::%getmaxy (lambda (window) (declare (ignore window)) 24))
                                   (tuatara.frontend.tui::%wclrtoeol (lambda (window) (declare (ignore window)) 0))
                                   (tuatara.frontend.tui::pair-for
                                    (lambda (fg bg)
                                      (let ((at (position (list fg bg) pairs :test #'equal)))
                                        (if at
                                            (1+ at)
                                            (progn (setf pairs (append pairs (list (list fg bg)))) (length pairs))))))
                                   (tuatara.frontend.tui::attributes-on (lambda (window attrs)
                                                                          (declare (ignore window))
                                                                          (push attrs written)))
                                   (tuatara.frontend.tui::attributes-off (lambda (window) (declare (ignore window))))
                                   (tuatara.frontend.tui::%waddstr-octets
                                    (lambda (window octets) (declare (ignore window))
                                      (push (tuatara.runtime:sap-string octets) written)
                                      0)))
           (tuatara.display:apply-theme 'tuatara.defaults::ao-dark)
           (tuatara.display:set-face-attributes :split-cursor :fg nil :bg nil :reverse nil :underline :bar
                                                              :underline-colour "#ff0000")
           (let ((f (tuatara.frontend.tui:make-tui-frontend))
                 (tuatara.frontend.tui::*direct-colour* nil))
             (setf (tuatara.frontend.tui::tui-window f) :window)
             (flet ((cells (colours)
                      (let ((tuatara.frontend.tui::*colours* t) (tuatara.frontend.tui::*terminal-colours* colours))
                        (setf written '())
                        (tuatara.display:set-face-attributes :split-cursor :dim nil)
                        (tuatara.frontend:frontend-put-row f 0 " a" :spans '((0 1 :split-cursor) (1 2 :split-cursor)))
                        ;; each cell as (TEXT UNDERLINED FG BG)
                        (loop for (attrs text) on (reverse written) by #'cddr
                              collect (list text (logtest attrs tuatara.frontend.tui::+a-underline+)
                                            (nth (1- (ash attrs -32)) pairs))))))
               (let ((pair (let ((tuatara.frontend.tui::*terminal-colours* 256))
                             (list (tuatara.frontend.tui::terminal-colour "#ff0000")
                                   (tuatara.frontend.tui::terminal-colour "#080d15")))))
                 (is equal (list (list (string (code-char #x258f)) nil pair) (list "a" t pair)) (cells 256)))
               ;; eight colours: underlined, the text as it is
               (is equal '((" " t) ("a" t)) (mapcar (lambda (cell) (subseq cell 0 2)) (cells 8))))))
      (tuatara.display:apply-theme theme))))
