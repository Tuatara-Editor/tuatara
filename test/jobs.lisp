;;;; test/jobs.lisp --- Jobs in the background one after another: the queue, M-x jobs-manager.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test jobs
  :description "A job asked for while another runs in its buffer waits its turn instead of being
refused, first in first out, on the text as the one before leaves it; the mode line says how far
the one running has got and counts those waiting, their text is painted, and M-x jobs-manager lists
the jobs and drops those marked.")

(define-test (jobs what-a-kind-means-at-exit)
  ;; what each kind of job has done to it at a kill or an exit is in one list: asked about, stopped, waited for,
  ;; waited for once stopped
  (loop for (kind . expected) in '((:stop t t nil nil) (:quiet nil t nil nil) (:wait t nil t nil)
                                   (:finish t t nil t))
        for job = (tuatara.defaults::make-remote-write-job nil nil nil nil)
        do (with-functions-replaced ((tuatara.runtime:job-at-exit (constantly kind)))
             (is equal expected (loop for meaning in '(:asks :stops :waits :finishes)
                                      collect (tuatara.runtime:job-at-exit-p job meaning))
                 "~a" kind)))
  (is equal '(:stop :quiet :wait :finish) (mapcar #'first tuatara.runtime::*kinds-at-exit*)))

(defun waiting-spans (frontend)
  "The (START END) spans in :job-waiting of every frame FRONTEND painted."
  (loop for (spans) in (reverse (tuatara.frontend.fake::fake-face-history frontend))
        append (loop for row across spans
                     append (loop for (start end face) in row
                                  when (member :job-waiting (if (listp face) face (list face)))
                                    collect (list start end)))))

(define-modal-test (jobs one-after-another)
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
    (with-background ()
      ;; a second replacement waits for the first, and works on its result
      (multiple-value-bind (f editor) (run-keys "% r r a / b RET % r r b / c RET" :text "a a a" :width 150)
        (true (tuatara.frontend.fake:fake-frame-showing f "Queued, first in line: Replacing"))
        ;; the mode line: P lit, not what either does, nor how far or how many
        (true (processing-shown f "TUATARA["))
        (false (tuatara.frontend.fake:fake-frame-showing f "TUATARA[" "queued"))
        (false (tuatara.frontend.fake:fake-frame-showing f "TUATARA[" "Replacing"))
        (is string= "c c c" (session-text editor)))
      ;; what it will change is painted while it waits: its matches alone
      (multiple-value-bind (f editor) (run-keys "% r r a / b RET % r r x / y RET" :text "a x a x" :width 150)
        (let ((spans (waiting-spans f)))
          (true spans)
          (true (every (lambda (span) (= 1 (- (second span) (first span)))) spans)))
        (is string= "b y b y" (session-text editor)))
      ;; a sort waits for a replacement too, and sorts what it leaves
      (multiple-value-bind (f editor)
          (run-keys "% r r 1 / 9 RET % M-x s o r t - l i n e s RET" :text (format nil "b1~%a2~%c1~%") :width 150)
        (true (tuatara.frontend.fake:fake-frame-showing f "Queued, first in line: Sorting"))
        (is string= (format nil "a2~%b9~%c9~%") (session-text editor))))))

(define-modal-test (jobs mode-line-of-its-buffer)
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      ;; a job says nothing in the mode line of another buffer
      (let ((f (run-keys "% r r a / b RET C-x b o t h e r C-j" :text "a a a" :width 150)))
        (true (processing-shown f "TUATARA[" "*scratch*"))
        ;; faint in the other, in the same place
        (true (tuatara.frontend.fake:fake-frame-showing f "TUATARA[" " PD [-] other"))
        (false (processing-shown f "TUATARA[" "other"))))))

(tuatara.runtime:define-record (job-ending-another (:include tuatara.runtime:job) (:copier nil))
  "A job whose result, taken in, comes as another job ends."
  (other nil :documentation "The job that ends then, or NIL."))

(defmethod tuatara.runtime:job-take-in ((job job-ending-another))
  (when (job-ending-another-other job)
    (setf (tuatara.runtime:job-status (job-ending-another-other job)) :done)))

(define-test (jobs one-ending-during-a-tick-is-waited-for)
  ;; a job that ends while a tick takes in the others has a result to come: the tick says there is work, the next
  ;; takes it in, and only then is there none
  (let* ((late (make-job-ending-another))
         (ended (make-job-ending-another :other late))
         (tuatara.runtime:*jobs* (list late ended)))
    (setf (tuatara.runtime:job-status late) :running
          (tuatara.runtime:job-status ended) :done)
    (true (tuatara.defaults::jobs-tick nil))
    (is equal (list late) tuatara.runtime:*jobs*)
    (false (tuatara.defaults::jobs-tick nil))
    (is equal '() tuatara.runtime:*jobs*)))

(define-test (jobs dropped-and-stopped-said)
  ;; what is said after jobs were dropped or stopped, each part a sentence's
  (is string= "Dropped 1 waiting job" (tuatara.defaults::jobs-ended-words 1 0))
  (is string= "Stopping 2 jobs" (tuatara.defaults::jobs-ended-words 0 2))
  (is string= "Dropped 2 waiting jobs; stopping 1 job" (tuatara.defaults::jobs-ended-words 2 1)))

(define-test (jobs daemon-sign)
  (is equal '("D" :mode-line-sign-idle) (tuatara.defaults::daemon-mode-line nil nil))
  (let ((tuatara.defaults::*daemon* t))
    (is equal '("D" :mode-line-sign) (tuatara.defaults::daemon-mode-line nil nil)))
  (let ((tuatara-user:*daemon-indicator* nil))
    (false (tuatara.defaults::daemon-mode-line nil nil))))

(define-test (jobs sign-and-keys)
  ;; P stands first, faint while nothing runs, with or without directories kept read;
  ;; NIL shows nothing; C-x j lists the jobs, C-x J stops the buffer's
  (let ((f (run-keys "" :width 80)))
    (true (tuatara.frontend.fake:fake-frame-showing f " PD [-] *scratch*"))
    (false (processing-shown f)))
  (let ((tuatara-user:*processing-indicator* nil))
    (let ((f (run-keys "" :width 80)))
      (true (tuatara.frontend.fake:fake-frame-showing f " [-] *scratch*"))))
  (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-x j" :width 80) "No jobs in the background"))
  (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-x J" :width 80) "Nothing is running in this buffer")))

(define-modal-test (jobs question-counts-folded-jobs)
  ;; x asks as every list does: a capital, and the jobs a folded section hides counted
  (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      (let ((f (run-keys "% r r a / b RET M-x j o b s - m a n a g e r RET d C-p TAB x" :text "a a a" :width 150
                                                                                       :height 12)))
        (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Stop the job *scratch*?"))
        (true (tuatara.frontend.fake:fake-frame-showing f "It is in a folded section.")))
      (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
      (let ((f (run-keys "% r r a / b RET M-x j o b s - m a n a g e r RET" :text "a a a" :width 150 :height 12)))
        (true (tuatara.frontend.fake:fake-frame-showing f " M" "State"))))))

(define-modal-test (jobs list-and-drop)
  ;; a list left by an earlier test would keep its point
  (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      ;; the list shows the job running and the one waiting; d then x drops it, after asking
      (multiple-value-bind (f editor)
          (run-keys "% r r a / b RET % r r b / c RET M-x j o b s - m a n a g e r RET j d x y RET q"
                    :text "a a a" :width 150 :height 12)
        (true (tuatara.frontend.fake:fake-frame-showing f "State" "Job"))
        (true (tuatara.frontend.fake:fake-frame-showing f "▾ *scratch* (2)"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Replacing" "Replacing a with b in the selection"))
        (true (tuatara.frontend.fake:fake-frame-showing f "waiting, first in line" "Replacing b with c in the selection"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Dropped 1 waiting job"))
        (is string= "b b b" (session-text editor)))
      ;; x acts on those marked for deletion only; D on those marked (m), as in every list
      (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
      (multiple-value-bind (f editor)
          (run-keys "% r r a / b RET % r r b / c RET M-x j o b s - m a n a g e r RET j m x D y RET q"
                    :text "a a a" :width 150 :height 12)
        (true (tuatara.frontend.fake:fake-frame-showing f "No jobs marked for deletion"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Dropped 1 waiting job"))
        (is string= "b b b" (session-text editor)))
      ;; l on a job goes to its buffer, as in every manager
      (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
      (let ((editor (nth-value 1 (run-keys "% r r a / b RET M-x j o b s - m a n a g e r RET l"
                                           :text "a a a" :width 150 :height 12))))
        (is string= "*scratch*" (tuatara.buffer:buffer-name (session-buffer editor))))
      ;; nothing in the background: the list says so
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "M-x j o b s - m a n a g e r RET"
                                                                :text "x"
                                                                :width 150
                                                                :height 12)
                                                      "No jobs in the background")))))

(define-test (jobs places-in-line-by-buffer)
  ;; a waiting job's place is among those of its own buffer
  (let* ((jobs (loop for buffer in '(:one :two :one :two :two)
                     collect (tuatara.defaults::make-queued-job buffer "work" nil nil nil nil nil)))
         (places (let ((tuatara.defaults::*job-queue* jobs)) (tuatara.defaults::queue-places))))
    (is equal '(1 1 2 2 3) (mapcar (lambda (job) (gethash job places)) jobs))))

(define-modal-test (jobs marked-waiting-job-keeps-its-place)
  ;; marking a waiting job draws its row again with its own place in line, not one counted on from the full draw
  (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      (let ((f (run-keys "% r r a / b RET % r r b / c RET % r r c / d RET M-x j o b s - m a n a g e r RET j j m q"
                         :text "a a a" :width 150 :height 12)))
        (true (tuatara.frontend.fake:fake-frame-showing f "waiting, second in line" "Replacing c with d"))
        (false (tuatara.frontend.fake:fake-frame-showing f "third in line"))))))

(define-modal-test (jobs queued-case-follows-its-text)
  ;; a case change queued behind a job that lengthens the text before it changes the text it was given, where
  ;; that text stands when its turn comes, even on the text now
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
    (with-background ()
      (sb-int:encapsulate 'tuatara.buffer:buffer-text-at 'unknown (lambda (function &rest arguments)
                                                                      (declare (ignore function arguments))
                                                                      nil))
      (unwind-protect
           (let ((editor (nth-value 1 (run-keys (list "% r r a / X X X X RET"
                                                      (lambda ()
                                                        (let ((b (session-buffer tuatara.command:*editor*)))
                                                          (tuatara.defaults::select-bounds b 3 5)
                                                          (funcall 'tuatara.defaults::upcase-region))))
                                                :text (format nil "ab~%cd~%ef~%") :width 150))))
             (is string= (format nil "XXXXb~%CD~%ef~%") (session-text editor)))
        (sb-int:unencapsulate 'tuatara.buffer:buffer-text-at 'unknown)))))

(define-test (jobs selection-commands-say-nothing-selected)
  ;; the commands on the selection say alike that they were not run when nothing is selected
  (dolist (command '("u p c a s e - r e g i o n" "k i l l - r e g i o n" "k i l l - r i n g - s a v e"))
    (let ((f (run-keys (format nil "M-x ~a RET" command) :text "abc" :width 80)))
      (true (tuatara.frontend.fake:fake-frame-showing f "No selection:" "was not run")))))

(define-test (jobs reports-say-alike)
  (is string= "in 1.5 seconds" (tuatara.defaults::job-done-words 1.5 0))
  (is string= "in 2 seconds; 1,203 kept as you edited them" (tuatara.defaults::job-done-words 2 1203))
  (is string= "in 2 seconds: 5 lines changed; 1 kept as you edited them"
      (tuatara.defaults::job-done-words 2 1 "5 lines changed"))
  ;; each kind of job says it so
  (is string= "Put the region in upper case in 2 seconds: 5 lines changed; 1 kept as you edited them"
      (funcall (tuatara.defaults::case-report :up) nil :done 5 2 1))
  (is string= "Commented 3 lines in 2 seconds" (funcall (tuatara.defaults::comment-job-report t) nil :done 3 2 0))
  (is string= "Uncommented 1 line in 2 seconds; 2 kept as you edited them"
      (funcall (tuatara.defaults::comment-job-report nil) nil :done 1 2 2))
  (is string= "Joined the lines in 0.5 seconds" (funcall (tuatara.defaults::join-report) nil :done 9 0.5 0))
  ;; counts of matches, the lines a job is done to
  (is string= "1 match on 1 line" (tuatara.defaults::matches-on-lines-words 1 1))
  (is string= "12,345 matches on 2 lines" (tuatara.defaults::matches-on-lines-words 12345 2))
  (is string= "0 matches on 0 lines" (tuatara.defaults::matches-on-lines-words 0 0))
  (let ((b (tuatara.buffer:make-buffer "*lines done*" :text (format nil "a~%b~%"))))
    (unwind-protect
         (progn (is string= "Sorting the whole buffer" (tuatara.defaults::lines-done-words "Sorting" b 0 4))
                ;; nothing selected: a file of records without its header, say
                (is string= "Sorting lines" (tuatara.defaults::lines-done-words "Sorting" b 2 4))
                (setf (tuatara.buffer:buffer-mark b) 1
                      (tuatara.buffer:buffer-point b) 3
                      (tuatara.buffer:buffer-mark-active-p b) t)
                (is string= "Sorting the selection's lines" (tuatara.defaults::lines-done-words "Sorting" b 0 2))
                (is string= "Sorting the selection's lines" (tuatara.defaults::lines-done-words "Sorting" b 2 4)))
      (tuatara.buffer:kill-buffer b))))

(define-modal-test (jobs manager-opens-on-the-first-job)
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      ;; one job, then one running and one waiting, the list shown before: m marks the first
      (dolist (keys '("C-x h r r a / b RET C-x j q C-x j m" "C-x h r r a / b RET % r r b / c RET C-x j q C-x j m"))
        (let ((list (tuatara.buffer:find-buffer "*Jobs*"))) (when list (tuatara.buffer:kill-buffer list)))
        (true (tuatara.frontend.fake:fake-frame-showing (run-keys keys :text "a a a" :width 150 :height 12)
                                                        "1 marked"))))))
