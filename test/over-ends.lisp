;;;; test/over-ends.lisp --- Matches that run over a line's or record's end, counted, said and asked about.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test over-ends
  :description "Lines and records are not deleted for a match that runs into them from the one before unless that
is asked, and hiding them says it.")

(define-test (over-ends within-a-record-of-several-lines-none)
  ;; a match over the line break inside a quoted field stays in its record; one over the record's end does not
  (let* ((text (format nil "a,\"one~%two\"~%b,one~%two,c~%"))
         (rope (tuatara.text:string->rope text))
         (all (runs-of (list (list 0 (length text))))))
    (with-records (f buffer path) ((list "") :text text)
      (is equal '(1 . 14)
          (nth-value 4 (tuatara.defaults::lines-matching (list (tuatara.defaults::make-search-filter "one\\ntwo"))
                                                         rope all nil
                                                         :ends (tuatara.defaults::record-ends buffer)))))))

(defparameter *over-ends-text* (lines-text "zero" "one one" "two" "kea" "one" "tui")
  "Lines of which the pattern one\\stwo matches the second and third, over the end of the second.")

(defparameter *over-ends-commands*
  `(("flush-lines" "delete" ,(lines-text "zero" "kea" "one" "tui"))
    ("keep-lines" "delete the others" ,(lines-text "one one" "two")))
  "Each command that deletes lines by a pattern, what its question calls that, and what it leaves of
*OVER-ENDS-TEXT* for one\\stwo.")

(defun over-ends-keys (command pattern)
  "The keys that run COMMAND, a name, on the whole buffer with PATTERN."
  (format nil "C-x h M-x ~a RET ~a RET" (key-string command) (key-string pattern)))

(define-test (over-ends asked-before-lines-are-deleted)
  ;; at once and by a job: asked once, with how many and the line of the first; no and C-g delete nothing, yes all
  ;; the lines the match lies on. Matches within their line ask nothing.
  (dolist (threshold (list tuatara.defaults::*rewrite-threshold* 0))
    (let ((tuatara.defaults::*rewrite-threshold* threshold))
      (loop for (command verb left) in *over-ends-commands*
            for keys = (over-ends-keys command "one\\stwo")
            do (dolist (answer '(nil t))
                 (with-questions (prompts answer)
                   (multiple-value-bind (f editor)
                       (run-keys-in-turns (list keys "") :text *over-ends-text* :width 160)
                     (is equal (list (format nil "1 match runs over a line's end, the first on line 2: ~a?" verb))
                         prompts
                         "~a, over ~d octets" command threshold)
                     (is string= (if answer left *over-ends-text*) (session-text editor)
                         "~a, ~:[no~;yes~], over ~d octets" command answer threshold)
                     (true (tuatara.frontend.fake:fake-frame-showing f (if answer "Deleted " "Nothing deleted"))))))
               ;; the question itself, answered with keys
               (loop for (answer wanted) in (list (list "n" *over-ends-text*) (list "C-g" *over-ends-text*)
                                                  (list "y" left))
                     do (is string= wanted
                            (session-text (nth-value 1 (run-keys-in-turns (list keys answer "")
                                                                          :text *over-ends-text* :width 160)))
                            "~a answered ~a, over ~d octets" command answer threshold))
               (with-questions (prompts nil)
                 (run-keys-in-turns (list (over-ends-keys command "one") "") :text *over-ends-text* :width 160)
                 (is equal '() prompts "~a, no match over a line's end" command))))))

(define-test (over-ends asked-while-the-lines-are-not-counted)
  ;; the count is not waited for: the question comes without the line
  (let* ((buffer (tuatara.buffer:make-buffer "*uncounted*" :text *over-ends-text*))
         (ask (tuatara.defaults::asked-over-ends buffer (constantly (cons 3 5)) nil "line"))
         (counted 0) (known nil))
    (unwind-protect
         (progn
           (sb-int:encapsulate 'tuatara.buffer:ensure-indexed 'counted
                               (lambda (function &rest arguments) (incf counted) (apply function arguments)))
           (sb-int:encapsulate 'tuatara.buffer:buffer-indexed-p 'told
                               (lambda (function &rest arguments) (declare (ignore function arguments)) known))
           (loop for (is-known wanted) in '((nil "3 matches run over a line's end: delete?")
                                            (t "3 matches run over a line's end, the first on line 2: delete?"))
                 do (setf known is-known)
                    (with-questions (prompts nil)
                      (is string= "Nothing deleted" (funcall ask (constantly nil)))
                      (is equal (list wanted) prompts)))
           (is = 0 counted))
      (sb-int:unencapsulate 'tuatara.buffer:ensure-indexed 'counted)
      (sb-int:unencapsulate 'tuatara.buffer:buffer-indexed-p 'told)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (over-ends answered-only-once-seen)
  ;; a y typed ahead of the question deletes nothing; one played from recorded keys answers it
  (let* ((keys (over-ends-keys "flush-lines" "one\\stwo")) (left (lines-text "zero" "kea" "one" "tui")))
    (is string= *over-ends-text*
        (session-text (nth-value 1 (recorded-keys-session (format nil "~a y" keys)
                                                          :text *over-ends-text* :width 160
                                                          :pending #'tuatara.frontend.fake::fake-events))))
    ;; recorded, taken back and played
    (is string= left
        (session-text (nth-value 1 (run-keys-in-turns (list (format nil "C-x ( ~a" keys) "y" "C-x ) C-x u"
                                                            "C-x e" "")
                                                      :text *over-ends-text* :width 160))))))

(define-test (over-ends asked-before-records-are-deleted)
  ;; records "2,ß," and "3,,ab": [^,]*,, matches from the end of the first, which holds no two commas together
  (let ((text (format nil "n,x,y~%2,ß,~%3,,ab~%4,k,z~%")))
    (loop for (keys left) in `(("C-x / d" ,(format nil "n,x,y~%4,k,z~%"))
                               ("C-x / k" ,(format nil "n,x,y~%2,ß,~%3,,ab~%")))
          do (dolist (answer '(nil t))
               (with-questions (prompts answer)
                 (with-records (f buffer path) ((list (format nil "~a RET [ ^ , ] * , , RET" keys) :tick) :text text)
                   (is = 1 (length prompts) "~a: ~s" keys prompts)
                   (true (search "1 match runs over a record's end, the first on line 2" (or (first prompts) ""))
                         "~a: ~s" keys prompts)
                   (is string= (if answer left text) (tuatara.buffer:buffer-string buffer)
                       "~a, ~:[no~;yes~]" keys answer)))))))

(define-test (over-ends said-when-records-are-hidden)
  ;; hiding asks nothing, but the message and the mode line say it; none said where every match stays in its record
  (let ((text (format nil "n,x,y~%2,ß,~%3,,ab~%4,k,z~%")))
    (dolist (keys '("C-x / f RET ~a RET" "C-x / h RET ~a RET" "C-x / s ~a RET"))
      (loop for (pattern said) in '(("[ ^ , ] * , ," t) (", ," nil))
            do (with-questions (prompts nil)
                 (with-records (f buffer path) ((list (format nil keys pattern) :tick) :text text)
                   (is equal '() prompts)
                   (is string= text (tuatara.buffer:buffer-string buffer))
                   (is eq said
                       (and (tuatara.frontend.fake:fake-frame-showing
                             f "; 1 match runs over a record's end, the first on line 2; ")
                            t)
                       "message of ~a ~a" keys pattern)
                   (is eq said
                       (and (search "1 match runs over a record's end" (tuatara.defaults::filters-mode-line nil buffer))
                            t)
                       "mode line of ~a ~a" keys pattern)))))))

(define-modal-test (over-ends text-changed-meanwhile-nothing-deleted)
  ;; an edit made while the job looks: the matches counted are those of the text before, so nothing is asked or
  ;; deleted; the same when the text changes while it is asked
  (let ((tuatara.defaults::*sort-wait* 0)
        (tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece-hook* (lambda () (loop repeat 1000 until *held-go* do (sleep 0.01))))
        (keys (over-ends-keys "flush-lines" "one\\stwo")))
    (with-questions (prompts t)
      (multiple-value-bind (f editor)
          (run-held (list (format nil "~a C-g M-> i x C-g" keys)) :text *over-ends-text* :width 160)
        (is equal '() prompts)
        (is string= (concatenate 'string *over-ends-text* "x") (session-text editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing deleted: the text changed meanwhile"))))
    (with-questions (prompts (progn (tuatara.buffer:buffer-insert (tuatara.buffer:find-buffer "*scratch*") 0 "x") t))
      (multiple-value-bind (f editor)
          (run-held (list keys) :text *over-ends-text* :width 160)
        (is = 1 (length prompts))
        (is string= (concatenate 'string "x" *over-ends-text*) (session-text editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing deleted: the text changed meanwhile"))))))

(define-test (over-ends counted-in-a-list)
  ;; a match from one entry into the next is counted, one within an entry shown on two lines is not
  (flet ((over (pattern)
           (let ((filtering (tuatara.defaults::make-list-filtering))
                 (source (tuatara.defaults::make-list-source (lines-text "a1" "b" "c1" "d" "e1" "e2") nil nil
                                                             (let ((e (list :e))) (vector '(:a) '(:b) '(:c) '(:d) e e))
                                                             0)))
             (seventh (multiple-value-list (tuatara.defaults::work-out-filter
                                            filtering (tuatara.defaults::make-search-filter pattern) source nil))))))
    (is equal '(2) (over "1\\n[bd]"))
    (is equal nil (over "1\\ne2"))
    (is equal nil (over "1"))))
