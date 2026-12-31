;;;; test/typed-ahead.lisp --- Keys typed before a question is shown, and which questions they answer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test typed-ahead
  :description "Keys typed ahead answer what a key asks for at once. They answer nothing that a command
asks once it has waited for work in the background, and nothing that such work asks by itself: they
were typed for the text, before the question was known of. Recorded keys that play answer each.")

(defun answered-in-session (keys note)
  "Run KEYS (RECORDED-KEYS-SESSION), all typed ahead: each counts as typed while
the editor is at the work of those before it. C-c y calls NOTE, a function that
asks something, and the value is what it returned last, or :UNANSWERED."
  (let ((answer :unanswered))
    (recorded-keys-session keys :pending #'tuatara.frontend.fake::fake-events :width 100
                                :note (lambda (f) (declare (ignore f)) (setf answer (funcall note)) t))
    answer))

(defun wait-a-little ()
  "Wait for work in the background, as a command does."
  (tuatara.command:wait-interruptibly (sleeping-thread 0.4)))

(define-test (typed-ahead command-that-waited-takes-no-key-typed-ahead)
  ;; what a command asks at once is answered by keys typed ahead, what it asks once it has waited is not,
  ;; whichever way it asks
  (dolist (asked (list (list "y RET" (lambda () (tuatara.command:yes-or-no-p* "Go on?")))
                       (list "y" (lambda () (tuatara.command:y-or-n-p* "Go on?")))
                       (list "k e a RET" (lambda () (tuatara.command:read-string "Name: ")))
                       (list "y" (lambda () (tuatara.command:read-key-choice "Go on?" '(("y") ("n")))))))
    (destructuring-bind (answer ask) asked
      (let ((keys (format nil "C-c y ~a" answer)))
        ;; however busy the machine
        (let ((tuatara.command::*wait-grace* 5))
          (false (eq :unanswered (answered-in-session keys ask)) "~a, asked at once" answer))
        (is eq :unanswered (answered-in-session keys (lambda () (wait-a-little) (funcall ask)))
            "~a, asked after waiting" answer)
        ;; keys recorded are meant for it, waited or not
        (let ((plays 0))
          (is = 1 (length (remove :unanswered
                                  (list (answered-in-session
                                         (list "C-x (" keys "C-x )" "C-x e")
                                         (lambda ()
                                           (when (= 2 (incf plays)) (wait-a-little))
                                           (funcall ask))))))
              "~a, played" answer)
          (is = 2 plays))))))

(defun session-of-note (note keys &rest after)
  "Run a session in which C-c y calls NOTE, on KEYS, typed ahead when nothing
comes AFTER them, further steps as AUTO-SAVE-SESSION takes them."
  (with-test-buffer (plain "plain")
    (let ((tuatara.defaults::*modal-editing* nil))
      (setf *play-note* (lambda () (funcall note) t))
      (auto-save-session (list* (lambda ()
                                  (tuatara-user:bind-key "C-c y" 'test-note-play)
                                  ;; in no mode with a C-c y of its own
                                  (tuatara.command:show-buffer plain))
                                keys after)
                         :pending (null after)))))

(define-test (typed-ahead a-second-question-follows-the-first-answer)
  ;; once a question after waiting is answered, the next takes what is typed right behind that answer
  (let ((answers '()))
    (session-of-note (lambda ()
                       (wait-a-little)
                       (push (tuatara.command:yes-or-no-p* "First?") answers)
                       (push (tuatara.command:yes-or-no-p* "Second?") answers))
                     "C-c y" (list :until (asking "First?")) "y RET y RET")
    (is equal '(t t) answers)))

(defun asked-by-itself (ask how &rest steps)
  "What ASK, a function that asks something, returned when work that comes by
itself calls it, STEPS typed (SESSION-OF-NOTE), one alone ahead of the question;
:UNANSWERED when it was not answered. HOW says what work: :JOB, a job's end
taken in; :DEFERRED, an action another thread puts off."
  (let ((answer :unanswered))
    (flet ((ask (&rest arguments) (declare (ignore arguments)) (setf answer (funcall ask))))
      (apply #'session-of-note
             (lambda ()
               (ecase how
                 (:deferred (sb-thread:join-thread
                             (sb-thread:make-thread (lambda () (tuatara.command:defer-action #'ask))
                                                    :name "test work")))
                 (:job (let ((job (tuatara.defaults::work-later nil "test work" (constantly t) #'ask)))
                         (true (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10)
                               "the job at its end")))))
             steps))
    answer))

(define-test (typed-ahead question-that-comes-by-itself-takes-no-key-typed-ahead)
  (dolist (how '(:job :deferred))
    (is eq :unanswered (asked-by-itself (lambda () (tuatara.command:yes-or-no-p* "Go on?")) how "C-c y y RET") "~a" how)
    (is eq :unanswered (asked-by-itself (lambda () (tuatara.command:y-or-n-p* "Go on?")) how "C-c y y") "~a" how)
    ;; one pressed once it is shown does
    (is eq t (asked-by-itself (lambda () (tuatara.command:yes-or-no-p* "Go on?")) how
                              "C-c y" (list :until (asking "Go on?")) "y RET")
        "~a, answered" how))
  ;; a new passphrase, typed twice without a pause
  (is string= "kea nest" (asked-by-itself (lambda () (tuatara.command:read-password "New" :confirm t)) :deferred
                                          "C-c y" (list :until (asking "New"))
                                          "k e a SPC n e s t RET k e a SPC n e s t RET")))

(define-test (typed-ahead question-no-recorded-key-answers-takes-no-key-typed-ahead)
  ;; what ASK-UNRECORDED asks once a play has stopped is not answered by a yes typed before it shows, whatever keys
  ;; typed ahead did where it was put off; one typed once it shows answers it
  (dolist (outside '(nil t))
    (let ((answer :unanswered) (ahead :unknown))
      (flet ((played (&rest after)
               (setf answer :unanswered)
               (apply #'session-of-note
                      (lambda ()
                        (flet ((ask ()
                                 (tuatara.defaults::ask-unrecorded
                                  "Asked first"
                                  (lambda ()
                                    (setf ahead tuatara.command::*typed-ahead-answers*
                                          answer (tuatara.command:yes-or-no-p* "Lose it?"))))))
                          (if outside
                              (let ((tuatara.command::*typed-ahead-answers* t)) (ask))
                              (ask))))
                      after)))
        (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-question "C-c y")
        (played (format nil "M-x ~a RET y e s RET" (rimu-typed "test-recorded-question")))
        (is eq :unanswered answer "~a" outside)
        (is eq nil ahead "~a" outside)
        (played (format nil "M-x ~a RET" (rimu-typed "test-recorded-question"))
                (list :until (asking "Lose it?")) "y e s RET")
        (is eq t answer "~a" outside)))))

(define-test (typed-ahead action-put-off-by-a-command-keeps-its-keys)
  ;; what a key's command puts off till the next turn still follows that key: typed ahead answers hold
  (let ((answer :unanswered))
    (answered-in-session "C-c y y RET"
                         (lambda ()
                           (tuatara.command:defer-action
                            (lambda () (setf answer (tuatara.command:yes-or-no-p* "Go on?"))))))
    (is eq t answer)))

(defun saved-over-another-program (steps &key put-off)
  "The text on disk after a file changed here is saved by STEPS (AUTO-SAVE-SESSION),
one alone typed ahead, another program having written it since it was read. With
PUT-OFF it did so while the save waited for work in the background, as for a
formatter, which is done before the next key is read."
  (with-test-directory (dir)
    (let ((file (native-in dir "kept.txt")) (tuatara.defaults::*modal-editing* nil))
      (flet ((others () (put-file file "the other program's, and longer")))
        (let ((tuatara.defaults::*before-save-functions*
                (list (lambda (buffer)
                        (when (shiftf put-off nil)
                          (others)
                          (sb-thread:join-thread
                           (sb-thread:make-thread
                            (lambda ()
                              (tuatara.command:defer-action
                               (lambda () (tuatara.defaults::save-buffer-with-care buffer))))
                            :name "test work"))
                          :later)))))
          (put-file file "as it was")
          (unwind-protect
               (auto-save-session (list* (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                         "o u r s"
                                         (lambda () (unless put-off (others)))
                                         steps)
                                  :pending (null (rest steps)))
            (kill-buffers-visiting dir))
          (file-text file))))))

(define-test (typed-ahead text-of-another-program-kept-from-keys-typed-ahead)
  ;; "Overwrite ...?" follows C-x C-s at once: typed ahead answers are meant for it
  (is string= "oursas it was" (saved-over-another-program '("C-x C-s y RET")))
  ;; the save having waited, they are not, and the other program's text stays
  (is string= "the other program's, and longer" (saved-over-another-program '("C-x C-s y RET") :put-off t))
  ;; an answer given once it is asked holds
  (is string= "oursas it was"
      (saved-over-another-program (list "C-x C-s" (list :until (asking "Overwrite")) "y RET") :put-off t)))

(define-test (typed-ahead work-in-the-background-takes-its-time)
  ;; however a command waits, for a thread as here or for a job, and however often a question between was answered:
  ;; what it asks after is not answered by keys typed ahead
  (flet ((ask () (tuatara.command:yes-or-no-p* "Go on?"))
         (sleeping-job () (tuatara.defaults::work-later nil "test work" (lambda () (sleep 0.4)) (constantly nil))))
    (loop for (name wait) in
          `(("a thread joined" ,(lambda () (sb-thread:join-thread (sleeping-thread 0.4))))
            ("a job taken in soon" ,(lambda () (tuatara.defaults::take-in-soon (sleeping-job) 5)))
            ("a condition" ,(lambda () (let ((start (get-internal-real-time)))
                                         (tuatara.runtime:wait-until
                                          (lambda () (> (tuatara.runtime:seconds-since start) 0.3)) 5))))
            ("a program" ,(lambda () (uiop:run-program '("sleep" "0.4")))))
          do (is eq :unanswered (answered-in-session "C-c y y RET" (lambda () (funcall wait) (ask))) name)
             (is eq :unanswered (answered-in-session "C-c y y RET y RET"
                                                     (lambda () (ask) (funcall wait) (ask)))
                 "~a, after a question" name)
             ;; in what the command put off till the next turn too
             (let ((answer :unanswered))
               (answered-in-session "C-c y y RET"
                                    (lambda ()
                                      (tuatara.command:defer-action
                                       (lambda () (funcall wait) (setf answer (ask))))))
               (is eq :unanswered answer "~a, put off" name)))))

(define-test (typed-ahead text-of-the-second-file-kept)
  ;; C-x s saves two files, the first slowly, the second written by another program meanwhile: the question about the
  ;; second is not answered by what was typed ahead
  (with-test-directory (dir)
    (let ((one (native-in dir "one.txt")) (two (native-in dir "two.txt")) (tuatara.defaults::*modal-editing* nil))
      (put-file one "one") (put-file two "two")
      (sb-int:encapsulate 'tuatara.io::write-text-file 'slow
                          (lambda (function rope path &rest arguments)
                            (when (search "one.txt" (tuatara.io:native path))
                              (put-file two "the other program's, and longer")
                              (sleep 0.4))
                            (apply function rope path arguments)))
      (unwind-protect
           (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET o u r s" (rimu-typed two))
                                    (format nil "C-x C-f C-a C-k ~a RET o u r s" (rimu-typed one))
                                    "C-x s y y RET")
                              :pending t)
        (sb-int:unencapsulate 'tuatara.io::write-text-file 'slow)
        (tuatara.io:finish-leases)
        (kill-buffers-visiting dir))
      (is string= "oursone" (file-text one))
      (is string= "the other program's, and longer" (file-text two)))))

(define-test (typed-ahead answer-recorded-where-the-play-gives-it)
  ;; quick work's question comes before the next key while keys are recorded, as when they play: its answer is recorded
  ;; there, and the text typed after it stays text
  (let ((answers '()) (text nil))
    (with-functions-replaced ((tuatara.defaults::key-waiting-p (constantly t)))
      (session-of-note (lambda ()
                         (tuatara.defaults::take-in-soon
                          (tuatara.defaults::work-later nil "test work" (lambda () (sleep 0.2))
                                                        (lambda (result)
                                                          (declare (ignore result))
                                                          (push (tuatara.command:read-string "Name: ") answers)))
                          5))
                       "C-x ( C-c y" (list :until (asking "Name: ")) "k e a RET z C-x )"
                       "C-x e"
                       (lambda () (setf text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "plain"))))))
    (is equal '("kea" "kea") answers)
    (is string= "zz" text)))
