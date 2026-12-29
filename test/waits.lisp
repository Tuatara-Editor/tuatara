;;;; test/waits.lisp --- Waiting for work in the background: keys read, C-g stops the waiting.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test waits
  :description "A command that waits for work in the background (a thread, a large file's lines
being counted, a parse, the characters' names) keeps reading keys. It goes on when the work ends,
showing what it waits for and how far the work has got; C-g gives the waiting up at once, the work
going on unless the wait stops it too. Other keys typed meanwhile are handled after it, in order.")

(defun waiting-session (wait keys &key (text "") file (width 100) (height 10))
  "Start a session on a scratch buffer holding TEXT, or visiting FILE, call WAIT,
a function of the editor, in its turn, then type KEYS, keys queued counting as
typed while the editor waits, as a terminal has them. Returns the frontend, the
editor, what WAIT returned (:QUIT when it gave up the command) and the seconds
it took."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height))
        (result :not-called) (seconds nil))
    (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (unless file (tuatara.buffer:make-buffer "*scratch*" :text text))
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (let ((start (get-internal-real-time)))
           (setf result (handler-case (funcall wait tuatara.command:*editor*)
                          (tuatara.command:quit () :quit))
                 seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))))
    (queue-test-keys f keys)
    (let ((editor (tuatara.command:run-editor f :files (and file (list file))
                                                :setup #'tuatara.defaults:install-defaults
                                                :buffer (tuatara.buffer:find-buffer "*scratch*"))))
      (values f editor result seconds))))

(defun sleeping-thread (seconds &optional then)
  "A thread that sleeps SECONDS, then calls THEN when given."
  (sb-thread:make-thread (lambda () (sleep seconds) (when then (funcall then))) :name "test work"))

(defun end-thread (thread)
  "End THREAD, work a test left going, and wait for it."
  (ignore-errors (sb-thread:terminate-thread thread))
  (ignore-errors (sb-thread:join-thread thread :default nil)))

;; a wait for a condition never sleeps past its time, however long its interval
(define-test (waits wait-until-keeps-to-its-time)
  (let ((start (get-internal-real-time)))
    (false (tuatara.runtime:wait-until (constantly nil) 1/50 :interval 1))
    ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
    (true (< (tuatara.runtime:seconds-since start) 1/2))))

(define-test (waits waiting-ends-stops-and-keeps-keys)
  (let ((tuatara-user:*modal-editing* nil))
    ;; the work ends: true, what is waited for shown with the key that stops the waiting
    (let ((thread (sleeping-thread 0.4)))
      (multiple-value-bind (f editor result)
          (waiting-session (lambda (e)
                             (declare (ignore e))
                             (tuatara.command:wait-interruptibly thread :message "Waiting a while...")) "")
        (declare (ignore editor))
        (is eq t result)
        (true (tuatara.frontend.fake:fake-frame-showing f "Waiting a while... (C-g stops waiting)"))))
    ;; work that ends within the grace shows nothing
    (let ((thread (sleeping-thread 0.01)))
      (multiple-value-bind (f editor result)
          (waiting-session (lambda (e)
                             (declare (ignore e))
                             (tuatara.command:wait-interruptibly thread :message "Quick work...")) "")
        (declare (ignore editor))
        (is eq t result)
        (false (tuatara.frontend.fake:fake-frame-showing f "Quick work"))))
    ;; C-g gives the waiting up at once, the work going on, nothing more said
    (let ((thread (sleeping-thread 5)))
      (unwind-protect
           (multiple-value-bind (f editor result seconds)
               (waiting-session (lambda (e) (declare (ignore e))
                                  (prog1 (multiple-value-list (tuatara.command:wait-interruptibly thread))
                                    (true (sb-thread:thread-alive-p thread))))
                                "C-g")
             (declare (ignore editor))
             (is equal '(nil :running) result)
             (true (< seconds 1/2) "~,2f s" seconds)
             (true (tuatara.frontend.fake:fake-frame-showing f "Working... (C-g stops waiting)"))
             (false (tuatara.frontend.fake:fake-frame-showing f "did not end at once")))
        (end-thread thread)))
    ;; keys typed meanwhile are kept, and handled after the wait, in order
    (let ((thread (sleeping-thread 0.4)))
      (multiple-value-bind (f editor result)
          (waiting-session (lambda (e)
                             (list (tuatara.command:wait-interruptibly thread)
                                   (length (tuatara.command:editor-unread e))))
                           "a b")
        (declare (ignore f))
        (is equal '(t 2) result)
        (is string= "ab" (session-text editor))))
    ;; the message asked again as the wait goes, showing how far the work has got
    (let ((until (+ (get-internal-real-time) (round (* 0.9 internal-time-units-per-second))))
          (asked 0))
      (multiple-value-bind (f editor result)
          (waiting-session (lambda (e) (declare (ignore e))
                             (tuatara.command:wait-until-interruptibly
                              (lambda () (>= (get-internal-real-time) until))
                              :message (lambda () (format nil "Step ~d" (incf asked)))))
                           "")
        (declare (ignore editor))
        (is eq t result)
        (true (tuatara.frontend.fake:fake-frame-showing f "Step 1 (C-g stops waiting)"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Step 3 (C-g stops waiting)"))))
    ;; with STOP, C-g stops the work too: work that then ends is simply stopped
    (let* ((told nil)
           (thread (sb-thread:make-thread (lambda () (loop until told do (sleep 0.01))) :name "test work")))
      (multiple-value-bind (f editor result seconds)
          (waiting-session (lambda (e) (declare (ignore e))
                             (multiple-value-list
                              (tuatara.command:wait-interruptibly thread :message "Busy..."
                                                                         :stop (lambda (thread)
                                                                                 (declare (ignore thread))
                                                                                 (setf told t)))))
                           "C-g")
        (declare (ignore editor))
        (is equal '(nil) result)
        (true (< seconds 1/2) "~,2f s" seconds)
        (false (sb-thread:thread-alive-p thread))
        (true (tuatara.frontend.fake:fake-frame-showing f "Busy... (C-g stops it)"))
        (false (tuatara.frontend.fake:fake-frame-showing f "did not end at once"))))
    ;; work that does not end when told is left to end on its own, and said to be
    (let ((thread (sleeping-thread 5)))
      (unwind-protect
           (multiple-value-bind (f editor result)
               (waiting-session (lambda (e) (declare (ignore e))
                                  (multiple-value-list
                                   (tuatara.command:wait-interruptibly thread :stop (lambda (thread) (declare (ignore thread))))))
                                "C-g")
             (declare (ignore editor))
             (is equal '(nil :running) result)
             (true (tuatara.frontend.fake:fake-frame-showing f "Stopped; what was under way did not end at once")))
        (end-thread thread)))))

(define-test (waits no-time-left-to-wait)
  ;; no time left is no error: whether the work has ended is answered at once
  (let ((thread (sleeping-thread 5)))
    (unwind-protect
         (dolist (seconds '(0 -1))
           (multiple-value-bind (f editor result took)
               (waiting-session (lambda (e)
                                  (declare (ignore e))
                                  (handler-case (multiple-value-list
                                                 (tuatara.command:wait-interruptibly thread :seconds seconds))
                                    (error (e) (type-of e))))
                                "")
             (declare (ignore f editor))
             (is equal '(nil :running) result)
             (true (< took 1) "~,2f s" took)))
      (end-thread thread)))
  (let ((thread (sleeping-thread 0)))
    (sb-thread:join-thread thread)
    (is equal '(t) (nth-value 2 (waiting-session (lambda (e)
                                                   (declare (ignore e))
                                                   (multiple-value-list
                                                    (tuatara.command:wait-interruptibly thread :seconds 0)))
                                                 "")))))

(define-test (waits waiting-woken-by-the-work)
  ;; work that says when it may be ready is asked only then, not fifty times a second
  (let* ((asked 0)
         (ready nil)
         (wake (sb-thread:make-semaphore))
         (worker (sb-thread:make-thread (lambda ()
                                          (sleep 1/2)
                                          (setf ready t)
                                          (sb-thread:signal-semaphore wake)))))
    (true (let ((tuatara.command:*editor* nil))
            (tuatara.command:wait-until-interruptibly (lambda () (incf asked) ready) :wake wake)))
    (sb-thread:join-thread worker)
    (true (< asked 15) "asked ~d times" asked)))

(define-test (waits waiting-for-lines-counted)
  (with-test-directory (dir)
    (let ((path (namestring (put-file (merge-pathnames "big.txt" dir) (sample-lines 5000))))
          (tuatara-user:*modal-editing* nil))
      (flet ((buffer-of (editor) (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (unwind-protect
             (progn
               ;; all the lines: the wait ends when they are counted, showing how far the count has got
               (with-lines-counted-slowly (:pause 0.5)
                 (multiple-value-bind (f editor result)
                     (waiting-session (lambda (e) (let ((b (buffer-of e)))
                                                    (tuatara.defaults::wait-for-counting b)
                                                    (tuatara.buffer:buffer-indexed-p b)))
                                      "" :file path)
                   (is eq t result)
                   (true (tuatara.frontend.fake:fake-frame-showing f "Counting the lines of big.txt: " "% (C-g stops waiting)"))
                   (tuatara.buffer:kill-buffer (buffer-of editor))))
               ;; a line: where it starts, the message saying which
               (with-lines-counted-slowly (:pause 0.5)
                 (multiple-value-bind (f editor result)
                     (waiting-session (lambda (e) (tuatara.defaults::wait-for-counting (buffer-of e) 41)) "" :file path)
                   ;; NIL when the count had ended by the time it was looked at
                   (if result
                       (is = (length (to-octets (subseq (sample-lines 5000) 0 (search "41 é" (sample-lines 5000))))) result)
                       (true (tuatara.buffer:buffer-indexed-p (buffer-of editor))))
                   (true (tuatara.frontend.fake:fake-frame-showing f "Counting the lines of big.txt up to line 42: "))
                   (tuatara.buffer:kill-buffer (buffer-of editor))))
               ;; C-g gives up the command at once, the counting going on
               (with-lines-counted-slowly (:pause 1.5)
                 (multiple-value-bind (f editor result seconds)
                     (waiting-session (lambda (e)
                                        (let ((b (buffer-of e)))
                                          (handler-case (tuatara.defaults::wait-for-counting b)
                                            (tuatara.command:quit ()
                                              (let ((job (tuatara.io:index-job-of b)))
                                                (true (and job (eq :running (tuatara.io::index-job-status job))))
                                                :quit)))))
                                      "C-g" :file path)
                   (declare (ignore f))
                   (is eq :quit result)
                   (true (< seconds 1/2) "~,2f s" seconds)
                   (tuatara.buffer:kill-buffer (buffer-of editor))))
               ;; a key typed while M-g g waits for the line is handled once it is there
               (with-lines-counted-slowly (:pause 0.5)
                 (let ((tuatara.buffer:*line-scan-limit* 100)
                       (f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10)))
                   (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
                   (tuatara.frontend.fake:fake-queue-keys f "M-g g 4 2 RET x")
                   (let* ((editor (tuatara.command:run-editor f
                                                              :files (list path)
                                                              :setup #'tuatara.defaults:install-defaults))
                          (b (buffer-of editor))
                          (text (tuatara.buffer:buffer-string b)))
                     (true (tuatara.frontend.fake:fake-frame-showing f "Counting the lines of big.txt up to line 42"))
                     (true (search (format nil "~%40 é 中 😀 line~%x41 é") text))
                     (tuatara.buffer:kill-buffer b)))))
          (kill-buffers-visiting dir))))))

(defun thread-under-way (thread)
  "A stand-in for PARSE-UNDER-WAY-P: true while THREAD runs, after waiting at
most the seconds given for it to end."
  (lambda (syntax &optional (seconds 0))
    (declare (ignore syntax))
    (if (plusp seconds)
        (eq :running (sb-thread:join-thread thread :timeout seconds :default :running))
        (sb-thread:thread-alive-p thread))))

(define-test (waits waiting-for-the-outline-parse)
  ;; the outline waits on the parse itself, no thread of its own polling it
  (let* ((done nil)
         (parse (sleeping-thread 0.4 (lambda () (setf done t)))))
    (with-functions-replaced ((tuatara.syntax:syntax-ready-tree (lambda (syntax)
                                                                  (declare (ignore syntax))
                                                                  (and done :tree)))
                              (tuatara.syntax:parse-under-way-p (thread-under-way parse)))
      (multiple-value-bind (f editor result)
          (waiting-session (lambda (e) (declare (ignore e)) (tuatara.defaults::outline-tree :syntax)) "")
        (declare (ignore editor))
        (is eq :tree result)
        (true (tuatara.frontend.fake:fake-frame-showing f "Reading the text... (C-g stops waiting)")))))
  ;; C-g gives up the command at once, the parse going on
  (let ((parse (sleeping-thread 3)))
    (unwind-protect
         (with-functions-replaced ((tuatara.syntax:syntax-ready-tree (lambda (syntax) (declare (ignore syntax)) nil))
                                   (tuatara.syntax:parse-under-way-p (thread-under-way parse)))
           (multiple-value-bind (f editor result seconds)
               (waiting-session (lambda (e) (declare (ignore e))
                                  (handler-case (tuatara.defaults::outline-tree :syntax)
                                    (tuatara.command:quit () (true (sb-thread:thread-alive-p parse)) :quit)))
                                "C-g")
             (declare (ignore f editor))
             (is eq :quit result)
             (true (< seconds 1/2) "~,2f s" seconds)))
      (end-thread parse))))

(define-test (waits waiting-for-the-org-parse)
  (let* ((parse (fdefinition 'tuatara.defaults::org-parse))
         (text (format nil "* One~%a~%** Two~%b~%* Three~%"))
         (pause 0.4)
         (worker nil))
    (flet ((org-session (keys seconds wait)
             (waiting-session (lambda (e)
                                (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window e))))
                                  (setf pause 0)
                                  (tuatara.defaults::set-major-mode b 'tuatara.defaults::org-mode)
                                  (setf pause seconds)
                                  ;; a change, so that the parse is behind the text
                                  (tuatara.buffer:buffer-insert b
                                                                (tuatara.buffer:buffer-size b)
                                                                (format nil "* Four~%"))
                                  (funcall wait b)))
                              keys :text text)))
      (with-functions-replaced ((tuatara.defaults::org-parse (lambda (text &rest arguments)
                                                               (sleep pause)
                                                               (apply parse text arguments))))
        (let ((tuatara.defaults::*org-parse-at-once* 0))
          ;; the tree of the text as it is now, once it is parsed
          (multiple-value-bind (f editor result)
              (org-session "" 0.4 (lambda (b) (length (tuatara.defaults::org-headlines (tuatara.defaults::org-parse-tree (tuatara.defaults::org-parse-now b))))))
            (declare (ignore editor))
            (is = 4 result)
            (true (tuatara.frontend.fake:fake-frame-showing f "Reading the file... (C-g stops waiting)")))
          ;; C-g gives up the command at once, the parse going on
          (multiple-value-bind (f editor result seconds)
              (org-session "C-g" 2 (lambda (b)
                                   (handler-case (tuatara.defaults::org-parse-now b)
                                     (tuatara.command:quit ()
                                       (setf worker (tuatara.defaults::org-state-worker (tuatara.defaults::org-buffer-state b)))
                                       (true (and worker (sb-thread:thread-alive-p worker)))
                                       :quit))))
            (declare (ignore f editor))
            (is eq :quit result)
            (true (< seconds 1/2) "~,2f s" seconds)
            (when worker (sb-thread:join-thread worker :default nil))))))))

(define-test (waits typing-never-parses-a-large-note)
  ;; a note past *org-parse-at-once* is parsed in the background after a change, never by the
  ;; one colouring it; that waits a moment for the parse, and takes it when it is done in time
  (let* ((parse #'tuatara.defaults::org-parse)
         (threads '())
         (text (with-output-to-string (out)
                 (loop while (<= (file-position out) tuatara.defaults::*org-parse-at-once*)
                       for i from 0 do (format out "* Heading ~d~%Some body text.~%" i))))
         (buffer (tuatara.buffer:make-buffer "large.org" :text text)))
    (with-functions-replaced ((tuatara.defaults::org-parse (lambda (text &rest arguments)
                                                             (push sb-thread:*current-thread* threads)
                                                             (apply parse text arguments))))
      (let ((tuatara.defaults::*org-parse-wait* 5))
        (tuatara.buffer:buffer-insert buffer 0 "x")
        (tuatara.defaults::org-buffer-parse buffer)
        (is eql
            (tuatara.buffer:buffer-version buffer)
            (tuatara.defaults::org-state-version (tuatara.defaults::org-buffer-state buffer)))
        (is = 1 (length threads))
        (false (member sb-thread:*current-thread* threads))))
    (tuatara.buffer:buffer-mark-saved buffer)
    (tuatara.buffer:kill-buffer buffer)))

(define-test (waits waiting-for-the-character-names)
  (let ((kept tuatara.defaults::*character-names*) (names (list :names)))
    (unwind-protect
         (flet ((listing (seconds)
                  (setf tuatara.defaults::*character-names* nil
                        tuatara.defaults::*character-names-thread*
                        (sleeping-thread seconds (lambda ()
                                                   (setf tuatara.defaults::*character-names*
                                                         (sb-ext:make-weak-pointer names)
                                                         tuatara.defaults::*character-names-thread* nil))))))
           ;; the names once listed
           (listing 0.4)
           (multiple-value-bind (f editor result)
               (waiting-session (lambda (e) (declare (ignore e)) (tuatara.defaults::character-names)) "")
             (declare (ignore editor))
             (is equal '(:names) result)
             (true (tuatara.frontend.fake:fake-frame-showing f "Listing the characters' names... (C-g stops waiting)")))
           ;; C-g gives up the command at once, the listing going on, for next time
           (let ((thread (listing 2)))
             (multiple-value-bind (f editor result seconds)
                 (waiting-session (lambda (e) (declare (ignore e))
                                    (handler-case (tuatara.defaults::character-names)
                                      (tuatara.command:quit () (true (sb-thread:thread-alive-p thread)) :quit)))
                                  "C-g")
               (declare (ignore f editor))
               (is eq :quit result)
               (true (< seconds 1/2) "~,2f s" seconds))
             (sb-thread:join-thread thread :default nil)
             (is equal '(:names) (tuatara.defaults::kept-character-names))))
      (setf tuatara.defaults::*character-names* kept
            tuatara.defaults::*character-names-thread* nil))))

(define-test (waits character-names-listed-again-after-a-dead-listing)
  ;; a listing that ended without names does not stop the next one
  (let ((kept tuatara.defaults::*character-names*)
        (dead (sb-thread:make-thread (lambda ()))))
    (sb-thread:join-thread dead)
    (unwind-protect
         (progn
           (setf tuatara.defaults::*character-names* nil
                 tuatara.defaults::*character-names-thread* dead)
           (multiple-value-bind (f editor result)
               (waiting-session (lambda (e) (declare (ignore e)) (tuatara.defaults::character-names)) "")
             (declare (ignore f editor))
             (true result)))
      (setf tuatara.defaults::*character-names* kept
            tuatara.defaults::*character-names-thread* nil))))

(define-modal-test (waits held-key-frames)
  ;; a key held down: the keys waiting are handled before a frame is drawn, the last one shown
  (flet ((frames (pending)
           (let ((f (tuatara.frontend.fake:make-fake-frontend :width 40 :height 8)))
             (when pending
               (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f))))
             (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
               (when scratch (tuatara.buffer:kill-buffer scratch)))
             (tuatara.buffer:make-buffer "*scratch*"
                                         :text (format nil "~{line ~d~%~}" (loop for i from 1 to 60 collect i)))
             (queue-test-keys f (format nil "~{~a~^ ~}" (loop repeat 40 collect "j")))
             (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                         :buffer (tuatara.buffer:find-buffer "*scratch*"))))
               (values (length (tuatara.frontend.fake::fake-history f))
                       (tuatara.frontend.fake:fake-frame-showing f "line 41")
                       (session-point editor))))))
    (multiple-value-bind (typed-ahead shown point) (frames t)
      (multiple-value-bind (one-by-one shown-too point-too) (frames nil)
        (true (< typed-ahead 10) "~d frames for 40 keys waiting" typed-ahead)
        (true (>= one-by-one 40))
        (true shown) (true shown-too)
        (is = point point-too)))))

(define-test (waits slow-parses-not-waited-for)
  ;; a note whose last parse took longer than the colouring would wait is not waited for:
  ;; typing in it never stops for its parse
  (let ((state (tuatara.defaults::make-org-state)))
    (setf (tuatara.defaults::org-state-parse-seconds state) 1)
    (false (tuatara.defaults::org-await-parse state (list 7)))
    ;; no wait was begun for that version
    (false (tuatara.defaults::org-state-waited state))))
(define-test (waits ending-typed-as-a-command-alone)
  ;; the keys that end the editor, typed while it waits, count when they will run: not as the keys another command
  ;; works on, told by those that read one, nor as the end of a longer sequence
  (let* ((editor (tuatara.command:make-editor (tuatara.frontend.fake:make-fake-frontend)))
         (keymap (tuatara.command:make-keymap)))
    (tuatara.command:define-keys keymap '(("C-x C-c" tuatara.defaults::save-buffers-kill-editor)
                                          ("C-h k" tuatara.defaults::describe-key)
                                          ("C-q" tuatara.defaults::quoted-insert) ("a" tuatara.defaults::forward-char)))
    (with-functions-replaced ((tuatara.command::active-keymaps (lambda (&rest more) (declare (ignore more))
                                                                 (list keymap))))
      (flet ((ending-p (keys)
               (setf (tuatara.command::editor-unread editor)
                     (mapcar (lambda (spec)
                               (tuatara.frontend:make-event :key :key (tuatara.frontend:spec-key spec)))
                             (tuatara.frontend:parse-key-sequence keys)))
               (and (tuatara.command::ending-typed-p editor) t)))
        (loop for (keys ends) in '(("C-x C-c" t) ("a a C-x C-c" t) ("b C-x C-c" t) ("C-x" nil) ("C-h k C-x C-c" nil)
                                   ("C-q C-x C-c" nil) ("C-h k C-x C-c C-x C-c" t))
              do (is eq ends (ending-p keys) "~a" keys))))))

(define-test (waits thread-result-within-a-time)
  ;; a guarded thread's answer, taken within a time: what it returned, or that it is still running
  (is equal '(42 t) (multiple-value-list
                     (tuatara.runtime:thread-result (tuatara.runtime:make-guarded-thread (lambda () 42)) 10)))
  (is equal '(nil t) (multiple-value-list
                      (tuatara.runtime:thread-result (tuatara.runtime:make-guarded-thread (lambda () (error "no")))
                                                     10)))
  (let* ((gate (sb-thread:make-semaphore))
         (thread (tuatara.runtime:make-guarded-thread (lambda () (sb-thread:wait-on-semaphore gate) :done))))
    (is equal '(nil nil) (multiple-value-list (tuatara.runtime:thread-result thread 1/20)))
    (sb-thread:signal-semaphore gate)
    (is equal '(:done t) (multiple-value-list (tuatara.runtime:thread-result thread 10)))))

(define-test (waits first-index-at-or-after)
  ;; the one search of a run of integers that never decrease: the first index at or after a value (the layout's
  ;; character rows), and with the value one more, the first above one (an Org table's rows after a rule)
  (let ((run (vector 2 4 4 7)))
    (is = 0 (tuatara.runtime:first-index-at-or-after run 0))
    (is = 1 (tuatara.runtime:first-index-at-or-after run 3))
    (is = 1 (tuatara.runtime:first-index-at-or-after run 4))
    (is = 3 (tuatara.runtime:first-index-at-or-after run (1+ 4)))
    (is = 4 (tuatara.runtime:first-index-at-or-after run 8))
    (is = 0 (tuatara.runtime:first-index-at-or-after #() 1))))

(define-test (waits colouring-rules-given-up-with-c-g)
  ;; a command that needs a language's colouring rules (an export colouring a source block) says what it waits
  ;; for, and C-g ends the waiting at once
  (let* ((language (tuatara.defaults::find-language 'toml))
         (kept (tuatara.defaults::language-query language))
         (tuatara.defaults::*rules-editor-wait* 5)
         (tuatara-user:*modal-editing* nil))
    (setf (tuatara.defaults::language-query language) nil)
    (sb-int:encapsulate 'tuatara.defaults::compile-language-query 'slow
                        (lambda (function &rest arguments) (declare (ignore function arguments)) (sleep 3) nil))
    (unwind-protect
         (multiple-value-bind (f editor result seconds)
             (waiting-session (lambda (e) (declare (ignore e))
                                (tuatara.defaults::language-compiled-query language :colouring))
                              "C-g")
           (declare (ignore editor))
           (is eq nil result)
           (true (< seconds 1) "~,2f s" seconds)
           (true (tuatara.frontend.fake:fake-frame-showing f "The colouring rules of toml are being made ready")))
      (sb-int:unencapsulate 'tuatara.defaults::compile-language-query 'slow)
      (setf (tuatara.defaults::language-query language) kept))))

(define-test (waits all-colouring-rules-waited-for-once)
  ;; an export on the editor's thread waits once for all of a language's colouring rules: one C-g ends the export,
  ;; which says that it was stopped; left alone, it has its colours
  (let* ((language (tuatara.defaults::find-language 'toml))
         (tuatara-user:*modal-editing* nil)
         (kept (list (tuatara.defaults::language-query language) (tuatara.defaults::language-injection-query language)
                     (tuatara.defaults::language-locals-query language)))
         (note (format nil "#+begin_src toml~%a = \"b\"~%#+end_src~%")))
    (flet ((exported (seconds keys)
             (setf (tuatara.defaults::language-query language) nil
                   (tuatara.defaults::language-injection-query language) nil
                   (tuatara.defaults::language-locals-query language) nil)
             (sb-int:encapsulate 'tuatara.defaults::compile-language-query 'slow
                                 (lambda (function &rest arguments) (sleep seconds) (apply function arguments)))
             (unwind-protect
                  (multiple-value-bind (f editor result taken)
                      (waiting-session (lambda (e)
                                         (declare (ignore e))
                                         (handler-case (values (org-latex-of note :enhanced t))
                                           (tuatara.command:quit (e) (princ-to-string e))))
                                       keys)
                    (declare (ignore editor))
                    (true (tuatara.frontend.fake:fake-frame-showing
                           f "The colouring rules of toml are being made ready"))
                    (list result taken))
               ;; the work given up ends on its own
               (tuatara.runtime:wait-until (lambda () (zerop (hash-table-count tuatara.defaults::*warming*))) 30)
               (sb-int:unencapsulate 'tuatara.defaults::compile-language-query 'slow))))
      (unwind-protect
           (progn
             (destructuring-bind (result taken) (exported 1 "C-g")
               (is equal "The export was stopped" result)
               (true (< taken 1) "~,2f s" taken))
             (true (search "\\color[HTML]" (first (exported 1/4 "")))))
        (setf (tuatara.defaults::language-query language) (first kept)
              (tuatara.defaults::language-injection-query language) (second kept)
              (tuatara.defaults::language-locals-query language) (third kept)))))
  ;; in a job asked to stop, the next kind is not begun
  (let ((tuatara.runtime::*work-cancel* (list t)) (made 0))
    (sb-int:encapsulate 'tuatara.defaults::language-compiled-query 'counted
                        (lambda (function &rest arguments) (declare (ignore function arguments)) (incf made)))
    (unwind-protect (fail (tuatara.defaults::compile-colouring-rules (tuatara.defaults::find-language 'toml))
                        tuatara.runtime:job-stopped)
      (sb-int:unencapsulate 'tuatara.defaults::language-compiled-query 'counted))
    (is = 0 made)))

(define-test (waits definition-looked-for-off-the-editor-thread)
  ;; a definition not found at once is looked for on a thread of its own: C-g ends the command, a key typed meanwhile
  ;; is done after it, and the place given is the definition's, were the text edited meanwhile
  (let ((tuatara-user:*modal-editing* nil)
        (text (format nil "~v@{;; words~%~}(defun kea () 1)~%" 40 nil)))
    (flet ((looked (seconds keys &optional meanwhile)
             (let ((threads '()))
               (sb-int:encapsulate 'tuatara.defaults::nearest-in-rope 'slow
                                   (lambda (function rope symbol hint halt)
                                     (pushnew sb-thread:*current-thread* threads)
                                     (loop with end = (tuatara.runtime:deadline-in seconds)
                                           until (or (funcall halt) (tuatara.runtime:deadline-passed-p end))
                                           do (sleep 1/100))
                                     (funcall function rope symbol hint halt)))
               (when meanwhile
                 (sb-int:encapsulate 'tuatara.defaults::looked-for-waiting 'edited
                                     (lambda (function look doing)
                                       (multiple-value-prog1 (funcall function look doing) (funcall meanwhile)))))
               (unwind-protect
                    (multiple-value-bind (f editor result taken)
                        (waiting-session (lambda (e)
                                           (declare (ignore e))
                                           (tuatara.defaults::nearest-definition (tuatara.command:current-buffer)
                                                                                 'cl-user::kea 0))
                                         keys :text text)
                      (values result taken f (session-text editor) (length threads)))
                 (when meanwhile (sb-int:unencapsulate 'tuatara.defaults::looked-for-waiting 'edited))
                 (sb-int:unencapsulate 'tuatara.defaults::nearest-in-rope 'slow)))))
      (multiple-value-bind (result taken f) (looked 20 "C-g")
        (is eq :quit result)
        (true (< taken 5) "~,2f s" taken)
        (true (tuatara.frontend.fake:fake-frame-showing f "Looking for the definition (C-g stops it)")))
      (multiple-value-bind (result taken f after threads) (looked 1/2 "x")
        (declare (ignore taken f))
        (is eql (search "(defun" text) result)
        (is string= (concatenate 'string "x" text) after)
        (is = 2 threads))
      (is eql (+ 4 (search "(defun" text))
          (looked 0 "" (lambda () (tuatara.buffer:buffer-insert (tuatara.command:current-buffer) 0 "new ")))))))
