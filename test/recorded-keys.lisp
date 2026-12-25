;;;; test/recorded-keys.lisp --- Keys recorded and played back: C-x ( C-x ) C-x e, the counter, names.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test recorded-keys
  :description "Keys recorded with C-x ( and C-x ), answers typed to questions among them, and
played again with C-x e: as many times as a prefix argument says, or until a play fails; a
failing command or search stops every play there. Each play one step to undo; nothing drawn
till the end; C-g between plays. The counter they insert; names that keep them as commands.")

(defvar *plays-noted* '()
  "What TEST-NOTE-PLAY noted at each run, latest first.")

(defvar *play-note* nil
  "A function of no arguments TEST-NOTE-PLAY calls and notes what it returns.")

(tuatara.command:define-command test-note-play ()
  "Note what *PLAY-NOTE* gives, for the tests of recorded keys."
  (push (funcall *play-note*) *plays-noted*))

(defun recorded-keys-session (keys &key (text "") (width 60) (height 8) note pending)
  "Run KEYS (as RUN-KEYS takes them) on a scratch buffer holding TEXT, with no
keys recorded before and the counter as it starts, C-c y running
TEST-NOTE-PLAY with NOTE, a function of the frontend; with PENDING, a function
of the frontend, keys count as typed while it answers true. A part of KEYS
\(:PASTE TEXT) is TEXT pasted. Returns the frontend and the editor."
  (setf tuatara.defaults::*last-recorded-keys* nil tuatara.defaults::*last-recorded-keys-name* nil
        tuatara.defaults::*keys-counter* 1 tuatara.defaults::*keys-counter-format* "%d"
        tuatara.defaults::*keys-counter-set* nil tuatara.defaults::*keys-counter-inserted* nil *plays-noted* '())
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height)))
    (setf *play-note* (and note (lambda () (funcall note f))))
    (when pending (setf (tuatara.frontend.fake:fake-pending f) pending))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text text)
    (setf tuatara.defaults::*command-history* '() tuatara.defaults::*pattern-history* '()
          tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
    (queue-test-keys f (list (lambda () (tuatara-user:bind-key "C-c y" 'test-note-play))))
    (dolist (part (if (listp keys) keys (list keys)))
      (if (and (consp part) (eq (first part) :paste))
          (tuatara.frontend.fake:fake-queue-event f (tuatara.frontend:make-event :paste :text (second part)))
          (queue-test-keys f (list part))))
    (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                            :buffer (tuatara.buffer:find-buffer "*scratch*")))))

(defun session-message (editor)
  "What the echo area of EDITOR says last, or the empty string."
  (or (tuatara.command:editor-message editor) ""))

(defparameter *five-lines* (format nil "one~%two~%three~%four~%five~%"))

(define-test (recorded-keys played-as-often-as-asked)
  ;; C-d C-n recorded deletes a line's first character and goes down: played once, then twice
  (is string= (format nil "ne~%wo~%hree~%our~%five~%")
      (session-text (nth-value 1 (recorded-keys-session "C-x ( C-d C-n C-x ) C-x e C-u 2 C-x e" :text *five-lines*))))
  ;; e right after plays them once more, again and again
  (is string= (format nil "ne~%wo~%hree~%our~%five~%")
      (session-text (nth-value 1 (recorded-keys-session "C-x ( C-d C-n C-x ) C-x e e e" :text *five-lines*))))
  ;; C-x e while recording is left out of the recording, which goes on
  (multiple-value-bind (f editor) (recorded-keys-session "C-x ( C-d C-x e C-n C-x ) C-x e" :text *five-lines*)
    (declare (ignore f))
    (is string= (format nil "ne~%wo~%three~%four~%five~%") (session-text editor))))

(define-test (recorded-keys answers-to-questions-played)
  ;; the search's text is recorded with its keys: each play searches for date again
  (let ((text "x date1 date2 date3 date4"))
    (is string= "x date date date3 date4"
        (session-text (nth-value 1 (recorded-keys-session "C-x ( C-s d a t e RET C-d C-x ) C-x e" :text text))))
    ;; with 0, until a play fails: the search finding nothing more ends it
    (multiple-value-bind (f editor) (recorded-keys-session "C-x ( C-s d a t e RET C-d C-x ) C-u 0 C-x e" :text text)
      (declare (ignore f))
      (is string= "x date date date date" (session-text editor))
      (true (search "Played 3 times, until: No match for date" (session-message editor))))))

(define-test (recorded-keys failing-step-stops-every-play)
  ;; a failed search stops the plays there, saying how many were done
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-s d a t e RET C-d C-x ) C-u 5 C-x e" :text "x date1 date2 y")
    (declare (ignore f))
    (is string= "x date date y" (session-text editor))
    (true (search "Stopped after 1 of 5 plays: No match for date" (session-message editor))))
  ;; a key bound to nothing stops them too, before the keys after it
  (multiple-value-bind (f editor)
      (recorded-keys-session (list (lambda () (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-undefined "C-d C-c q C-d"))
                                   "C-u 3 M-x t e s t - r e c o r d e d - u n d e f i n e d RET")
                             :text "abcdef")
    (declare (ignore f))
    (unwind-protect
         (progn (is string= "bcdef" (session-text editor))
                (true (search "Stopped after 0 of 3 plays: C-c q is undefined" (session-message editor))))
      (tuatara.command:forget-command 'tuatara-user::test-recorded-undefined)
      (fmakunbound 'tuatara-user::test-recorded-undefined)))
  ;; keys that end before the question they answer fail, never waiting for more
  (multiple-value-bind (f editor)
      (recorded-keys-session (list (lambda () (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-unfinished "C-s x y"))
                                   "M-x t e s t - r e c o r d e d - u n f i n i s h e d RET")
                             :text "abc xy")
    (declare (ignore f))
    (unwind-protect (true (search "ended before the question" (session-message editor)))
      (tuatara.command:forget-command 'tuatara-user::test-recorded-unfinished)
      (fmakunbound 'tuatara-user::test-recorded-unfinished))))

(define-test (recorded-keys each-play-one-undo)
  ;; three plays, three steps: one undo takes back the last play alone
  (is string= (format nil "ne~%wo~%hree~%four~%five~%")
      (session-text (nth-value 1 (recorded-keys-session "C-x ( C-d C-n C-x ) C-u 3 C-x e C-x u" :text *five-lines*))))
  (is string= (format nil "ne~%wo~%three~%four~%five~%")
      (session-text (nth-value 1 (recorded-keys-session "C-x ( C-d C-n C-x ) C-u 3 C-x e C-x u C-x u" :text *five-lines*)))))

(define-test (recorded-keys quit-keeps-nothing)
  ;; C-g while recording gives the recording up: the keys recorded before play
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-d C-n C-x ) C-x ( C-a C-g C-x ) C-x e" :text *five-lines*)
    (declare (ignore f))
    (is string= (format nil "ne~%wo~%three~%four~%five~%") (session-text editor))
    (false (tuatara.command:keys-recording-p))))

(define-test (recorded-keys nothing-drawn-while-playing)
  ;; nothing is drawn while the keys play, their question's keys included: each play notes
  ;; the same count of frames drawn; the screen shows the end once they are done
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-s d a t e RET C-c y C-x ) C-u 3 C-x e" :text "date date date date"
                                                                         :note #'tuatara.frontend.fake:fake-frames)
    (declare (ignore editor))
    (is = 4 (length *plays-noted*))
    (is = 1 (length (remove-duplicates (subseq *plays-noted* 0 3))))
    (true (> (tuatara.frontend.fake:fake-frames f) (first *plays-noted*)))))

(define-test (recorded-keys mode-line-sign)
  ;; Rec, in its face, while recording; gone after
  (multiple-value-bind (f editor) (recorded-keys-session "C-x ( C-n C-x )" :text *five-lines*)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f " Rec "))
    (true (loop for (spans) in (tuatara.frontend.fake:fake-face-history f)
                  thereis (loop for row-spans across spans
                                  thereis (find :mode-line-recording row-spans :key #'third))))
    (false (loop for row below 8
                   thereis (search " Rec " (tuatara.frontend.fake:fake-screen-line f row))))))

(define-test (recorded-keys quit-between-plays)
  ;; C-g typed while they play stops them between two plays; a key typed before it acts after
  (multiple-value-bind (f editor)
      (recorded-keys-session (list "C-x ( C-c y C-x ) C-u 0 C-x e" "C-n" "C-g")
                             :text *five-lines*
                             :note (lambda (f)
                                     (declare (ignore f))
                                     (when (> (length *plays-noted*) 1000) (error "Not stopped")) t)
                             :pending (lambda (f)
                                        (and (>= (length *plays-noted*) 6) (tuatara.frontend.fake::fake-events f))))
    (is = 6 (length *plays-noted*))
    (true (tuatara.frontend.fake:fake-frame-showing f "Quit after 5 plays"))
    (is = 4 (session-point editor))))

(define-test (recorded-keys progress-on-long-plays)
  ;; plays going on for more than a second say in the mode line how many are done
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-c y C-x ) C-u 1 5 0 C-x e" :text *five-lines* :width 80
                                                                 :note (lambda (f) (declare (ignore f)) (sleep 1/100) t))
    (declare (ignore editor))
    (true (some (lambda (screen) (some (lambda (row) (and (search "Played " row) (search "/150" row))) screen))
                (tuatara.frontend.fake:fake-history f)))))

(define-test (recorded-keys counter)
  ;; the counter steps each time it is inserted, in the format set
  ;; a format that cannot be used is refused, the one before kept
  (multiple-value-bind (f editor)
      (recorded-keys-session "M-x s e t - k e y s - c o u n t e r - f o r m a t RET DEL DEL % q RET" :text "")
    (declare (ignore f))
    (true (search "not understood" (session-message editor)))
    (is string= "%d" tuatara.defaults::*keys-counter-format*))
  (is string= (format nil "1~%2~%3~%~%")
      (session-text (nth-value 1 (recorded-keys-session "C-x ( M-x i n s e r t - k e y s - c o u n t e r RET C-n C-x ) C-u 2 C-x e"
                                                        :text (format nil "~%~%~%~%")))))
  (is string= (format nil "005~%006~%~%")
      (session-text (nth-value 1 (recorded-keys-session
                                  (list "M-x s e t - k e y s - c o u n t e r - f o r m a t RET DEL DEL % 0 3 d RET"
                                        "M-x s e t - k e y s - c o u n t e r RET 5 RET"
                                        "C-x ( M-x i n s e r t - k e y s - c o u n t e r RET C-n C-x ) C-x e")
                                  :text (format nil "~%~%~%"))))))

(define-test (recorded-keys counter-inserted-again)
  ;; with C-u alone the number inserted last goes in again and the counter stays; a number typed is added
  (let ((insert "M-x i n s e r t - k e y s - c o u n t e r RET"))
    (is string= "112243"
        (session-text (nth-value 1 (recorded-keys-session
                                    (format nil "~a C-u ~a C-u 2 ~a C-u ~a C-u - ~a ~a"
                                            insert insert insert insert insert insert)))))))

(define-test (recorded-keys kept-by-name)
  (unwind-protect
       (progn
         ;; named, the keys are a command of that name
         (is string= (format nil "ne~%wo~%three~%four~%five~%")
             (session-text (nth-value 1 (recorded-keys-session
                                         "C-x ( C-d C-n C-x ) M-x n a m e - r e c o r d e d - k e y s RET t e s t - k i l l - f i r s t RET M-x t e s t - k i l l - f i r s t RET"
                                         :text *five-lines*))))
         (true (tuatara.command:find-command 'tuatara-user::test-kill-first))
         ;; a command's name is refused
         (multiple-value-bind (f editor)
             (recorded-keys-session "C-x ( C-d C-x ) M-x n a m e - r e c o r d e d - k e y s RET f o r w a r d - c h a r RET" :text "abc")
           (declare (ignore f))
           (true (search "forward-char is the name of a command" (session-message editor))))
         ;; the definition inserted for an init file makes the same command again, bound to the key
         (let ((written nil))
           (multiple-value-bind (f editor)
               (recorded-keys-session "C-x ( C-d C-n C-x ) M-x i n s e r t - r e c o r d e d - k e y s - d e f i n i t i o n RET t e s t - k i l l - a g a i n RET C - c SPC m RET"
                                      :text "x")
             (declare (ignore f))
             (setf written (session-text editor)))
           (is string= (format nil "(define-recorded-keys 'test-kill-again \"C-d C-n\")~%(bind-key \"C-c m\" 'test-kill-again)~%") written)
           (let ((*package* (find-package :tuatara-user)))
             (eval (read-from-string (subseq written 0 (position #\Newline written)))))
           (is string= (format nil "ne~%two~%three~%four~%five~%")
               (session-text (nth-value 1
                                        (recorded-keys-session "M-x t e s t - k i l l - a g a i n RET"
                                                               :text *five-lines*))))))
    (dolist (name '(tuatara-user::test-kill-first tuatara-user::test-kill-again))
      (tuatara.command:forget-command name)
      (fmakunbound name))))

(defun pending-while-playing (f)
  "True while recorded keys play, between plays too, and F has events
queued: keys typed meanwhile."
  (and (plusp tuatara.command::*keys-plays-within*) (tuatara.frontend.fake::fake-events f)))

(define-test (recorded-keys played-search-ends-whatever-is-typed)
  ;; a key typed while a played search runs waits till the plays are over; the searches end
  (multiple-value-bind (f editor)
      (recorded-keys-session (list "C-x ( C-s d a t e RET C-d C-x ) C-u 2 C-x e" "C-a")
                             :text "x date1 date2 date3" :pending #'pending-while-playing)
    (declare (ignore f))
    (is string= "x date date date" (session-text editor))
    (is = 0 (session-point editor)))
  ;; C-g typed while they play stops them, whatever they are at
  (multiple-value-bind (f editor)
      (recorded-keys-session (list "C-x ( C-s d a t e RET C-d C-x ) C-u 5 C-x e" "C-g")
                             :text "x date1 date2 date3 date4 date5 date6" :pending #'pending-while-playing)
    (is string= "x date date date3 date4 date5 date6" (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Quit after 1 of 5 plays")))
  ;; in a played search, only C-g stops it, and the play with it; other keys wait for after
  (let* ((f (tuatara.frontend.fake:make-fake-frontend))
         (tuatara.command:*editor* (tuatara.command:make-editor f))
         (playing (setf (tuatara.command::editor-keys-playing tuatara.command:*editor*)
                        (tuatara.command::make-playing (vector))))
         (stop (tuatara.defaults::search-stopper nil nil)))
    (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
    (tuatara.frontend.fake:fake-queue-keys f "C-n")
    (false (funcall stop))
    (is = 1 (length (tuatara.command:editor-unread tuatara.command:*editor*)))
    (tuatara.frontend.fake:fake-queue-keys f "C-g")
    (true (funcall stop))
    (is eq :quit (tuatara.command::playing-failed playing))))

(define-test (recorded-keys held-keys-recorded-once)
  ;; keys a question held back and put back are recorded once, when they are read again
  (let* ((f (tuatara.frontend.fake:make-fake-frontend))
         (editor (tuatara.command:make-editor f))
         (recording (setf (tuatara.command::editor-keys-recording editor) (tuatara.command::make-recording)))
         (a (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key #\a)))
         (b (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key #\b))))
    (tuatara.command::record-event recording a)
    (tuatara.command::record-event recording b)
    (tuatara.command::put-back-events editor (list a b))
    (tuatara.command:read-event editor)
    (tuatara.command:read-event editor)
    (is equal (list a b) (coerce (tuatara.command::recording-events recording) 'list))))

(define-test (recorded-keys pastes-recorded)
  ;; text pasted while recording is pasted again by each play
  (is string= "hi hi hi "
      (session-text (nth-value 1 (recorded-keys-session (list "C-x (" '(:paste "hi ") "C-x ) C-u 2 C-x e"))))))

(define-test (recorded-keys each-buffer-one-undo)
  ;; a play that edits two buffers is one step to undo in each: one undo there after two
  ;; plays leaves what one play left
  (flet ((other-after (keys)
           (unwind-protect
                (progn
                  (recorded-keys-session (list (lambda () (tuatara.buffer:make-buffer "other" :text "abcdefghijkl"))
                                               "C-x ( C-d C-x b o t h e r RET C-d C-f C-d C-x b RET C-x )"
                                               keys)
                                         :text "123456")
                  (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "other")))
             (let ((other (tuatara.buffer:find-buffer "other")))
               (when other (tuatara.buffer:kill-buffer other))))))
    (let ((once (other-after "C-x e")))
      (isnt string= once (other-after "C-u 2 C-x e"))
      (is string= once (other-after "C-u 2 C-x e C-x b o t h e r RET C-x u")))))

(define-test (recorded-keys windows-laid-out-while-playing)
  ;; C-v played after moving lands where typing it does: the window is laid out between the keys
  (let ((text (format nil "~{line ~d~%~}" (loop for i below 200 collect i))))
    (is =
        (session-point (nth-value 1
                                  (recorded-keys-session "C-u 1 0 C-n C-v C-u 1 0 C-n C-v C-u 1 0 C-n C-v" :text text)))
        (session-point (nth-value 1 (recorded-keys-session "C-x ( C-u 1 0 C-n C-v C-x ) C-u 2 C-x e" :text text))))))

(define-test (recorded-keys unfinished-question-not-waited-on)
  ;; keys ending inside a question fail at once, work in the background going on or not,
  ;; one whose candidates come in the background too
  (let ((busy (lambda (editor) (declare (ignore editor)) t))
        (seconds nil) (started nil))
    (unwind-protect
         (multiple-value-bind (f editor)
             (recorded-keys-session
              (list (lambda ()
                      (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-unfinished "C-x C-f")
                      (push busy tuatara.command:*tick-functions*))
                    :tick
                    (lambda () (setf started (get-internal-real-time)))
                    "M-x t e s t - r e c o r d e d - u n f i n i s h e d RET"
                    (lambda ()
                      ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                      (setf seconds (/ (- (get-internal-real-time) started) internal-time-units-per-second)
                            tuatara.command:*tick-functions* (remove busy tuatara.command:*tick-functions*))))
              :text "abc xy")
           (declare (ignore f))
           (true (search "ended before the question" (session-message editor)))
           (true (< seconds (* 2 (machine-slowdown)))))
      (setf tuatara.command:*tick-functions* (remove busy tuatara.command:*tick-functions*))
      (tuatara.command:forget-command 'tuatara-user::test-recorded-unfinished)
      (fmakunbound 'tuatara-user::test-recorded-unfinished))))

(define-test (recorded-keys names-that-read-back)
  ;; a name that reads as a number, or is one of Lisp's own, is refused
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-n C-x ) M-x n a m e - r e c o r d e d - k e y s RET - 5 RET" :text *five-lines*)
    (declare (ignore f))
    (true (search "-5 reads as -5, not as a name" (session-message editor)))
    (false (fboundp 'tuatara-user::|-5|)))
  ;; a name refused leaves no symbol behind
  (recorded-keys-session "C-x ( C-n C-x ) M-x n a m e - r e c o r d e d - k e y s RET 2 e 9 RET" :text *five-lines*)
  (false (find-symbol "2E9" '#:tuatara-user))
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-n C-x ) M-x n a m e - r e c o r d e d - k e y s RET p i RET" :text *five-lines*)
    (declare (ignore f))
    (true (search "pi is a name of Lisp's own" (session-message editor)))))

(define-test (recorded-keys counter-width-bounded)
  ;; a width that would take more memory than any counter needs is refused
  (multiple-value-bind (f editor)
      (recorded-keys-session "M-x s e t - k e y s - c o u n t e r - f o r m a t RET DEL DEL % 2 0 0 0 0 d RET" :text "")
    (declare (ignore f))
    (true (search "a width of more than 1,000 is not taken" (session-message editor)))
    (is string= "%d" tuatara.defaults::*keys-counter-format*)))

(define-test (recorded-keys refused-step-fails-the-play)
  ;; a recorded key refused when played (the buffer made read-only) stops every play there
  (multiple-value-bind (f editor)
      (recorded-keys-session "C-x ( C-d C-n C-x ) C-x C-q C-u 3 C-x e" :text *five-lines*)
    (declare (ignore f))
    (is string= (format nil "ne~%two~%three~%four~%five~%") (session-text editor))
    (true (search "Stopped after 0 of 3 plays" (session-message editor)))
    (true (search "read-only" (session-message editor)))))

(define-test (recorded-keys start-names-the-quit-key)
  ;; the key that gives the recording up is named as it is bound, modal editing on or off
  (dolist (modal '(t nil))
    (let ((tuatara.defaults::*modal-editing* modal))
      (multiple-value-bind (f editor) (recorded-keys-session "C-x (" :text *five-lines*)
        (declare (ignore f))
        (is string= "Recording keys: C-x ) ends the recording, C-g gives it up" (session-message editor)
            "modal editing ~:[off~;on~]" modal)))))

(define-test (recorded-keys name-prompt-offers-the-default)
  ;; the name given before is offered as other questions offer theirs
  (let ((asked nil))
    (unwind-protect
         (progn
           (recorded-keys-session
            (list "C-x ( C-d C-x ) M-x n a m e - r e c o r d e d - k e y s RET t e s t - p r o m p t e d RET M-x i n s e r t - r e c o r d e d - k e y s - d e f i n i t i o n RET"
                  (lambda () (setf asked (tuatara.command:editor-minibuffer-prompt tuatara.command:*editor*)))
                  "RET RET")
            :text "abc")
           (is equal "Name of the command (default test-prompted): " asked))
      (tuatara.command:forget-command 'tuatara-user::test-prompted)
      (fmakunbound 'tuatara-user::test-prompted))))

(defun stopped-within (n)
  "A note for TEST-NOTE-PLAY that fails the play once it has run N times, so
that keys played until one fails end in a test whatever the code does."
  (lambda (f) (declare (ignore f)) (when (> (length *plays-noted*) n) (error "Not stopped")) t))

(define-test (recorded-keys plays-stop-at-a-read-only-buffer)
  ;; a word expanded in a buffer that cannot be changed fails the play, as every other change does
  (let ((tuatara.defaults::*modal-editing* nil))
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( C-c y M-/ C-x ) C-x C-q C-u 0 C-x e" :text "apple ap"
                                                                         :note (stopped-within 5))
      (declare (ignore f))
      (true (search "until: Buffer is read-only" (session-message editor)) "~s" (session-message editor)))))

(define-test (recorded-keys plays-stop-at-the-ends)
  ;; with 0, a move down on the last line, or up on the first, fails the play and ends them
  (let ((tuatara.defaults::*modal-editing* nil))
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( C-a - C-c y C-n C-x ) C-u 0 C-x e" :text (format nil "a~%b~%c~%d")
                                                                       :note (stopped-within 100))
      (declare (ignore f))
      (is string= (format nil "-a~%-b~%-c~%-d") (session-text editor))
      (is string= "Played 2 times, until: End of buffer" (session-message editor)))
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-n C-n C-x ( C-e ! C-c y C-p C-x ) C-u 0 C-x e" :text (format nil "a~%b~%c")
                                                                               :note (stopped-within 100))
      (declare (ignore f))
      (is string= (format nil "a!~%b!~%c!") (session-text editor))
      (is string= "Played 1 time, until: Beginning of buffer" (session-message editor)))
    ;; a character at a time, forward and back
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( C-c y C-f C-x ) C-u 0 C-x e" :text "abcd" :note (stopped-within 100))
      (declare (ignore f))
      (is = 4 (session-point editor))
      (is string= "Played 3 times, until: End of buffer" (session-message editor)))
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-e C-x ( C-c y C-b C-x ) C-u 0 C-x e" :text "abcd" :note (stopped-within 100))
      (declare (ignore f))
      (is = 0 (session-point editor))
      (is string= "Played 3 times, until: Beginning of buffer" (session-message editor)))
    ;; a count stops there too, saying so
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( C-c y C-n C-x ) C-u 5 C-x e"
                               :text (format nil "a~%b~%c")
                               :note (stopped-within 100))
      (declare (ignore f))
      (is string= "Stopped after 1 of 5 plays: End of buffer" (session-message editor)))
    ;; outside a play, moving at the end says nothing, as before
    (multiple-value-bind (f editor) (recorded-keys-session "C-n C-n C-f C-n" :text (format nil "a~%b"))
      (declare (ignore f))
      (is = 3 (session-point editor))
      (false (search "End of buffer" (session-message editor))))
    ;; in a narrowed buffer, the end of the part shown
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-n C-SPC C-n C-n M-x n a r r o w - t o - r e g i o n RET C-x ( C-c y C-p C-x ) C-u 0 C-x e"
                               :text (format nil "a~%b~%c~%d~%e") :note (stopped-within 100))
      (declare (ignore f))
      (true (search "until: Beginning of the part shown" (session-message editor)) "~a" (session-message editor))))
  ;; the modal layer's j, k and h, which move as C-n, C-p and C-b do
  (let ((tuatara.defaults::*modal-editing* t))
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( g h i - SPC C-g C-c y j C-x ) C-u 0 C-x e" :text (format nil "a~%b~%c")
                                                                               :note (stopped-within 100))
      (declare (ignore f))
      (is string= (format nil "- a~%- b~%- c") (session-text editor))
      (is string= "Played 1 time, until: End of buffer" (session-message editor)))
    (multiple-value-bind (f editor)
        (recorded-keys-session "g e C-x ( g h i - SPC C-g C-c y k C-x ) C-u 0 C-x e" :text (format nil "a~%b~%c")
                                                                                   :note (stopped-within 100))
      (declare (ignore f))
      (is string= (format nil "- a~%- b~%- c") (session-text editor))
      (is string= "Played 1 time, until: Beginning of buffer" (session-message editor)))
    (multiple-value-bind (f editor)
        (recorded-keys-session "g e C-x ( C-c y h C-x ) C-u 0 C-x e" :text "abcd" :note (stopped-within 100))
      (declare (ignore f))
      (is = 0 (session-point editor))
      (true (search "until: Beginning of buffer" (session-message editor)) "~a" (session-message editor)))))

(define-test (recorded-keys counter-set-kept-for-the-next-recording)
  ;; the number set while nothing is recorded begins the next recording, however far plays
  ;; in between took the counter
  (is string= (format nil "1~%5~%6~%5~%")
      (session-text (nth-value 1 (recorded-keys-session
                                  (list "C-x ( M-x i n s e r t - k e y s - c o u n t e r RET C-n C-x )"
                                        "M-x s e t - k e y s - c o u n t e r RET 5 RET"
                                        "C-u 2 C-x e"
                                        "C-x ( M-x i n s e r t - k e y s - c o u n t e r RET C-x )")
                                  :text (format nil "~%~%~%~%")))))
  ;; plays still go on from where the counter is, and a recording with none set begins at 1
  (is string= (format nil "1~%2~%3~%1~%")
      (session-text (nth-value 1 (recorded-keys-session
                                  (list "C-x ( M-x i n s e r t - k e y s - c o u n t e r RET C-n C-x )"
                                        "C-u 2 C-x e"
                                        "C-x ( M-x i n s e r t - k e y s - c o u n t e r RET C-x )")
                                  :text (format nil "~%~%~%~%"))))))

(define-test (recorded-keys secret-never-recorded)
  ;; a passphrase typed while recording is kept nowhere: <secret> stands in its place
  (flet ((ask (f) (declare (ignore f)) (tuatara.command:read-password "Passphrase: ")))
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( C-c y s e c r e t RET C-d C-x )" :text "abc" :note #'ask)
      (declare (ignore f))
      (is string= "C-c y <secret> C-d"
          (tuatara.defaults::recorded-keys-text tuatara.defaults::*last-recorded-keys*))
      (false (search "s e c" (tuatara.buffer:buffer-string (tuatara.command:messages-buffer))))
      (true (search "<secret>" (tuatara.buffer:buffer-string (tuatara.command:messages-buffer))))
      (is string= "bc" (session-text editor)))
    ;; nor can the keys be written for an init file
    (multiple-value-bind (f editor)
        (recorded-keys-session (format nil "C-x ( C-c y s e c r e t RET C-x ) M-x ~{~a~^ ~} RET"
                                       (coerce "insert-recorded-keys-definition" 'list))
                               :note #'ask)
      (declare (ignore f))
      (true (search "cannot all be written as text: C-c y <secret>" (session-message editor)))
      (is string= "" (session-text editor)))
    ;; a play stops at the question and leaves it to you, the keys after it unplayed
    (multiple-value-bind (f editor)
        (recorded-keys-session "C-x ( C-c y s e c r e t RET C-d C-x ) C-u 3 C-x e o t h e r RET" :text "abc"
                               :note #'ask)
      (declare (ignore f))
      (is equal '("other" "secret") *plays-noted*)
      (is string= "bc" (session-text editor))
      (true (search "plays: a secret was typed there" (session-message editor))))))

(define-test (recorded-keys recorded-keys-name-refused)
  ;; something that is no name is refused as one, not met with an error of its type
  (dolist (name '(42 "kiwi" nil))
    (fail (tuatara-user:define-recorded-keys name "C-e") 'tuatara.runtime:refusal)))

(define-test (recorded-keys plays-look-only-at-buffers-they-edit)
  ;; a play makes its changes one step to undo in the buffers it edited alone: with many buffers
  ;; open, nothing is done for each of the others on each play
  (let ((others (loop for i below 200 collect (tuatara.buffer:make-buffer (format nil " play-other-~d" i))))
        (merged 0))
    (unwind-protect
         (progn
           (sb-int:encapsulate 'tuatara.buffer:merge-undo-groups 'count
                               (lambda (function &rest arguments) (incf merged) (apply function arguments)))
           (unwind-protect
                (is string= (format nil "~a~%" (make-string 20 :initial-element #\x))
                    (session-text (nth-value 1 (recorded-keys-session "C-x ( C-d C-x ) C-u 2 0 C-x e"
                                                                      :text (format nil "~a~a~%"
                                                                                    (make-string 21 :initial-element #\y)
                                                                                    (make-string 20 :initial-element #\x))))))
             (sb-int:unencapsulate 'tuatara.buffer:merge-undo-groups 'count))
           (true (< merged 100) "~d merges for 20 plays" merged))
      (mapc #'tuatara.buffer:kill-buffer others))))
