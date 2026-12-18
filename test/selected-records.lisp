;;;; test/selected-records.lisp --- Records chosen by hand hidden, held as places that move with edits.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test selected-records
  :description "Records of a file hidden by hand (C-x / H): the region's, every cursor's or a rectangle's rows, a
record over several lines whole; C-u keeping only them. The same records stay hidden as lines are added or
deleted before, between and after them, the hidden lines cannot be edited, reading the file again takes the
filter away with a message, and C-x / l names it. The places held agree with a plain model under random
edits.")

(defun select-lines (from below)
  "A step of keys selecting from the start of line FROM to the start of line
BELOW, lines counted from 0."
  (lambda () (let ((b (tuatara.command:current-buffer)))
               (setf (tuatara.buffer:buffer-mark b) (tuatara.buffer:buffer-goto-line b from)
                     (tuatara.buffer:buffer-mark-active-p b) t
                     (tuatara.buffer:buffer-point b) (tuatara.buffer:buffer-goto-line b below)))))

(defun hide-lines-by-hand (buffer lines &key (hide t))
  "Hide in BUFFER, a file of records, the lines LINES (numbers from 0, in
order) as one filter of records chosen by hand, as
\\[selected-filter-hide-records] keeps it; with HIDE NIL keep them alone."
  (let ((runs (make-array 0 :element-type 'fixnum :adjustable t :fill-pointer 0)))
    (dolist (line lines)
      (tuatara.defaults::add-run runs (tuatara.buffer:buffer-goto-line buffer line)
                                 (tuatara.buffer:buffer-goto-line buffer (1+ line))))
    (tuatara.defaults::keep-new-filter
     buffer (tuatara.defaults::make-chosen-filter buffer (coerce runs '(simple-array fixnum (*))) (length lines)
                                                  hide))))

(defun line-text-end (buffer line)
  "Where the text of BUFFER's line LINE, from 0, ends."
  (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-goto-line buffer line)))

(defun shown-after-refilter (buffer)
  "The records BUFFER shows once its filters are worked out again for its text
as it is now, as a filter added or taken away has them."
  (when (tuatara.defaults::list-filtering buffer)
    (tuatara.defaults::refilter-lines buffer))
  (records-shown buffer))

(define-test (selected-records region-hidden)
  ;; the two records the region takes are hidden, the text kept whole, and C-x / l names the filter
  (let ((listed nil))
    (with-records (f buffer path) ((list (select-lines 2 4) "C-x / H" :tick "C-x / l"
                                         (lambda () (setf listed (tuatara.buffer:buffer-string
                                                                  (tuatara.command:current-buffer))))))
      (is equal '("name,place,count" "kiwi,Akaroa,3" "kiwi,Raglan,7" "weka,Akaroa,1") (records-shown buffer))
      (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
      ;; no pattern: no string, and no text matched
      (is equal '(nil) (filter-strings buffer))
      (false (tuatara:search-filter-match-p (first (tuatara:search-filters buffer)) "kiwi,Akaroa,3"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Filtered by 2 chosen records hidden: 3 of 5 records"))
      (true (cl-ppcre:scan "(?m)^2 chosen records hidden\\s+chosen by hand\\s+3$" listed))))
  ;; no selection: the record at point; the header line is never taken
  (with-records (f buffer path) ((list (line-start-of 3) "C-x / H"))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "tui,Raglan,5" "kiwi,Raglan,7" "weka,Akaroa,1")
        (records-shown buffer))
    (true (screen-showing f "1 chosen record hidden")))
  (with-records (f buffer path) ((list (line-start-of 0) "C-x / H"))
    (false (tuatara.defaults::search-filters buffer))
    (true (tuatara.frontend.fake:fake-frame-showing f "No record selected")))
  ;; taken away as the other filters are
  (with-records (f buffer path) ((list (select-lines 2 4) "C-x / H C-x / r"))
    (false (tuatara.defaults::search-filters buffer))
    (is = 6 (length (records-shown buffer)))))

(define-test (selected-records keep-only)
  ;; C-u keeps only the records chosen
  (let ((listed nil))
    (with-records (f buffer path) ((list (select-lines 2 4) "C-u C-x / H" :tick "C-x / l"
                                         (lambda () (setf listed (tuatara.buffer:buffer-string
                                                                  (tuatara.command:current-buffer))))))
      (is equal '("name,place,count" "tui,Raglan,5" "kea,Arthur's Pass,2") (records-shown buffer))
      (true (cl-ppcre:scan "(?m)^2 chosen records kept\\s+chosen by hand\\s+2$" listed)))))

(define-modal-test (selected-records every-cursor)
  ;; each cursor's selection: the records holding a match of kiwi
  (with-records (f buffer path) ((list "% s k i w i RET C-x / H"))
    (is equal '("name,place,count" "tui,Raglan,5" "kea,Arthur's Pass,2" "weka,Akaroa,1") (records-shown buffer))))

(define-test (selected-records rectangle)
  ;; each row of a rectangle
  (with-records (f buffer path) ((list (line-start-of 2) "C-x r SPC C-n C-n C-f C-x / H"))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "weka,Akaroa,1") (records-shown buffer))))

(define-test (selected-records record-over-lines)
  ;; a record whose quoted field holds a line break is hidden whole, chosen by its second line
  (let ((text (format nil "name,note~%a,\"one~%two\"~%b,x~%c,y~%")))
    (with-records (f buffer path) ((list (line-start-of 2) "C-x / H") :text text)
      (is equal '("name,note" "b,x" "c,y") (records-shown buffer))
      (true (screen-showing f "1 chosen record hidden: 2 of 3 records")))))

(define-test (selected-records edits-around)
  ;; two runs hidden, tui and the second kiwi: lines put in and deleted before, between and after them, the
  ;; one put in at the end of a hidden line starting a line of its own; the same records stay hidden, as shown
  ;; and once the filters are worked out again
  (let ((shown '()) (again '()))
    (with-records (f buffer path)
        ((list (lambda ()
                 (let ((b (tuatara.command:current-buffer)))
                   (hide-lines-by-hand b '(2 4))
                   ;; from the end back, so that the line numbers hold
                   (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-size b) (format nil "end,X,0~%"))
                   (tuatara.buffer:buffer-insert b (line-text-end b 3) (format nil "~%mid,X,0"))
                   (tuatara.buffer:buffer-insert b (line-text-end b 2) (format nil "~%after-tui,X,0"))
                   (tuatara.buffer:buffer-insert b (line-text-end b 1) (format nil "~%new,X,0"))
                   ;; the first kiwi, before tui, and kea, between the two, deleted whole
                   (let ((kea (tuatara.buffer:buffer-goto-line b 5)))
                     (tuatara.buffer:buffer-delete b kea (tuatara.buffer:buffer-goto-line b 6)))
                   (tuatara.buffer:buffer-delete b (tuatara.buffer:buffer-goto-line b 1)
                                                 (tuatara.buffer:buffer-goto-line b 2))
                   (setf shown (records-shown b) again (shown-after-refilter b))))))
      (is string= (format nil "name,place,count~%new,X,0~%tui,Raglan,5~%after-tui,X,0~%mid,X,0~%kiwi,Raglan,7~%~
                               weka,Akaroa,1~%end,X,0~%")
          (tuatara.buffer:buffer-string buffer))
      (is equal '("name,place,count" "new,X,0" "after-tui,X,0" "mid,X,0" "weka,Akaroa,1" "end,X,0") shown)
      (is equal shown again))))

(define-test (selected-records kept-record-deleted-whole)
  ;; C-u: tui and the second kiwi kept; tui deleted whole goes, and kea after it stays hidden; the count follows
  (with-records (f buffer path)
      ((list (lambda ()
               (let ((b (tuatara.command:current-buffer)))
                 (hide-lines-by-hand b '(2 4) :hide nil)
                 (tuatara.buffer:buffer-delete b (tuatara.buffer:buffer-goto-line b 2)
                                               (tuatara.buffer:buffer-goto-line b 3))))))
    (is equal '("name,place,count" "kiwi,Raglan,7") (shown-after-refilter buffer))
    (is equal '("1 chosen record kept")
        (mapcar #'tuatara.defaults::search-filter-words (tuatara:search-filters buffer)))))

(define-test (selected-records hidden-record-undone)
  ;; a record put in, hidden, and its putting in undone: the record after it is not hidden in its place
  (with-records (f buffer path)
      ((list (lambda ()
               (let ((b (tuatara.command:current-buffer)))
                 (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-goto-line b 1) (format nil "new,X,0~%"))
                 (hide-lines-by-hand b '(1))
                 (tuatara.buffer:buffer-undo b)))))
    (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
    (is equal (butlast (uiop:split-string *filter-test-records* :separator '(#\Newline)))
        (shown-after-refilter buffer))))

(define-test (selected-records kept-record-typed-at-start)
  ;; C-u: text typed at the start of a kept record after the header stays in it, the record kept whole
  (with-records (f buffer path)
      ((list (lambda ()
               (let ((b (tuatara.command:current-buffer)))
                 (hide-lines-by-hand b '(1) :hide nil)
                 (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-goto-line b 1) "x")
                 (tuatara.defaults::refilter-lines b)
                 (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-goto-line b 1) "y")))))
    (is equal '("name,place,count" "yxkiwi,Akaroa,3") (shown-after-refilter buffer))
    (let ((marks (tuatara.defaults::chosen-records-marks
                  (tuatara.defaults::search-filter-chosen (first (tuatara:search-filters buffer))))))
      (is = (tuatara.buffer:buffer-goto-line buffer 1) (aref marks 0)))))

(define-test (selected-records hidden-lines-not-edited)
  ;; an edit inside a hidden record is refused, the text left as it was
  (with-records (f buffer path)
      ((list (lambda ()
               (let ((b (tuatara.command:current-buffer)))
                 (hide-lines-by-hand b '(2))
                 (fail (tuatara.buffer:buffer-insert b (1+ (tuatara.buffer:buffer-goto-line b 2)) "Z"))
                 (fail (tuatara.buffer:buffer-delete b (tuatara.buffer:buffer-goto-line b 2) (line-text-end b 2)))))))
    (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))))

(define-test (selected-records reload-takes-it-away)
  ;; the file read again: the filter of chosen records goes, and that is said; a pattern's stays
  (with-records (f buffer path) ((list "C-x / s k RET" (select-lines 1 2) "C-x / H"
                                       (lambda ()
                                         (sleep 0.01)
                                         (with-open-file (o (tuatara.buffer:buffer-file
                                                             (tuatara.command:current-buffer))
                                                            :direction :output :if-exists :supersede)
                                           (write-string (cl-ppcre:regex-replace "tui" *filter-test-records* "kaka")
                                                         o)))
                                       "M-x r e v e r t - b u f f e r RET" :tick))
    (true (search "The whole text was replaced: filter 1 chosen record hidden taken away"
                  (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
    (is equal '("k") (filter-strings buffer))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "kaka,Raglan,5" "kea,Arthur's Pass,2" "kiwi,Raglan,7"
                "weka,Akaroa,1")
        (records-shown buffer))))

(define-test (selected-records places-agree-with-a-model)
  ;; random records put in, deleted, typed at the start of and undone around records chosen at random, hidden
  ;; or with C-u kept alone: the records left are always those the model gives, once the filters are worked
  ;; out again, and as shown before for those hidden. The model holds each record's run: a record put in, or
  ;; put back by undo, between two records of one run is in it, and in no run otherwise.
  (let ((*random-state* (sb-ext:seed-random-state 1214)) (failures '()))
    (dotimes (round 40)
      (let* ((count (+ 3 (random 12)))
             (lines (loop for i from 1 to count collect (format nil "r~d,~d" round i)))
             (chosen (loop for line in lines when (zerop (random 3)) collect line))
             (hide (or (null chosen) (evenp round)))
             (text (format nil "name,n~%~{~a~%~}" lines)))
        (with-records (f buffer path)
            ((list (lambda ()
                     (let ((b (tuatara.command:current-buffer))
                           ;; the model: each record's line and the run it is chosen in, NIL for none
                           (model (let ((run 0) (in nil))
                                    (mapcar (lambda (line)
                                              (let ((chosen-p (member line chosen :test #'string=)))
                                                (when (and chosen-p (not in)) (incf run))
                                                (setf in chosen-p)
                                                (cons line (and chosen-p run))))
                                            lines)))
                           (done '())
                           (made 0))
                       (flet ((hidden-p (entry) (if hide (cdr entry) (not (cdr entry))))
                              (line-start (n) (tuatara.buffer:buffer-goto-line b n))
                              (inside (n)
                                ;; the run of both records around the place before record N, else NIL
                                (let ((before (and (> n 1) (cdr (nth (- n 2) model))))
                                      (after (cdr (nth (1- n) model))))
                                  (and before (eql before after) before)))
                              (edited (start end text)
                                ;; true when the edit was made: one changing lines hidden is refused
                                (handler-case (progn (tuatara.buffer:buffer-replace b start end text) t)
                                  (error () nil))))
                         (when chosen
                           (hide-lines-by-hand b (loop for (nil . in) in model for n from 1 when in collect n)
                                               :hide hide))
                         (dotimes (step 16)
                           (let ((shown (loop for entry in model for n from 1 unless (hidden-p entry) collect n))
                                 (what (random 8)))
                             (cond
                               ((and done (< what 2))
                                ;; undone: what is hidden is put right once the filters are worked out again
                                (tuatara.buffer:buffer-undo b)
                                (destructuring-bind (kind n &optional line) (pop done)
                                  (setf model (ecase kind
                                                (:put-in (append (subseq model 0 (1- n)) (nthcdr n model)))
                                                (:deleted (append (subseq model 0 (1- n)) (list (cons line (inside n)))
                                                                  (nthcdr (1- n) model)))
                                                (:typed (loop for entry in model for k from 1
                                                              collect (if (= k n)
                                                                          (cons (subseq (car entry) 1) (cdr entry))
                                                                          entry))))
                                        what :undone)))
                               ((or (null shown) (< what 5))
                                ;; a new record before line N (1 to one past the last), typed where a line shown
                                ;; is: at the end of the one before, or the start of the one after; between two
                                ;; hidden lines nothing can go. It is in the run of the two records around it.
                                (let* ((n (1+ (random (1+ (length model)))))
                                       (line (format nil "new~d" (incf made)))
                                       (before-shown (or (= n 1) (not (hidden-p (nth (- n 2) model)))))
                                       (after-shown (and (<= n (length model)) (not (hidden-p (nth (1- n) model))))))
                                  (when (cond (before-shown
                                               (let ((at (line-text-end b (1- n))))
                                                 (edited at at (format nil "~%~a" line))))
                                              (after-shown
                                               (edited (line-start n) (line-start n) (format nil "~a~%" line))))
                                    (push (list :put-in n) done)
                                    (setf model (append (subseq model 0 (1- n)) (list (cons line (inside n)))
                                                        (nthcdr (1- n) model))))))
                               ((< what 7)
                                ;; a record shown deleted whole
                                (let ((n (nth (random (length shown)) shown)))
                                  (when (edited (line-start n) (line-start (1+ n)) "")
                                    (push (list :deleted n (car (nth (1- n) model))) done)
                                    (setf model (append (subseq model 0 (1- n)) (nthcdr n model))))))
                               (t
                                ;; x typed at the start of a record shown
                                (let ((n (nth (random (length shown)) shown)))
                                  (when (edited (line-start n) (line-start n) "x")
                                    (push (list :typed n) done)
                                    (setf model (loop for entry in model for k from 1
                                                      collect (if (= k n) (cons (format nil "x~a" (car entry))
                                                                                (cdr entry))
                                                                  entry)))))))
                             (let ((want (cons "name,n" (loop for entry in model
                                                              unless (hidden-p entry) collect (car entry)))))
                               (let ((before (records-shown b)) (after (shown-after-refilter b)))
                                 (unless (and (or (eq what :undone) (not hide) (equal want before))
                                              (equal want after))
                                   (push (list round hide step what want before after) failures))))))))))
             :text text)
          (is string= (format nil "name,n~%") (subseq (tuatara.buffer:buffer-string buffer) 0 7)))))
    (false failures)))

(define-test (selected-records carried-in-little-time)
  ;; the places of 2,000 runs (as many as there may be cursors) carried to the text now on the editor thread,
  ;; as a change reaching hidden lines has them: within a key's time after one edit, and growing by little more
  ;; than a run's mapping for each edit made since
  (measures :time)
  (let* ((count 4001)
         (text (format nil "name,n~%~{r~d,x~%~}" (loop for i from 1 to count collect i)))
         (one 0) (many 0))
    (with-records (f buffer path)
        ((list (lambda ()
                 (let ((b (tuatara.command:current-buffer)))
                   (hide-lines-by-hand b (loop for n from 2 to count by 2 collect n))
                   (let ((chosen (tuatara.defaults::search-filter-chosen
                                  (first (tuatara.defaults::search-filters b)))))
                     (flet ((cost ()
                              ;; the places carried from where they were chosen, 20 times: the least of three
                              (loop repeat 3
                                    minimize (let ((start (get-internal-real-time)))
                                               (loop repeat 20
                                                     do (tuatara.defaults::chosen-records-now
                                                         chosen (tuatara.buffer:buffer-version b)))
                                               (/ (- (get-internal-real-time) start) 20))))
                            (put-in (edits)
                              ;; EDITS records put in after the first
                              (dotimes (i edits)
                                (tuatara.buffer:buffer-insert b (line-text-end b 1) (format nil "~%n~d,x" i)))))
                       (put-in 1)
                       (setf one (cost))
                       (put-in 100)
                       (setf many (cost)))))))
             :text text)
      (let ((key (/ one (/ internal-time-units-per-second 1000)))
            (edit (/ (- many one) 100 2000 (/ internal-time-units-per-second 1000000000))))
        (format t "~&carried: ~,2f ms after one edit, ~,1f ns a run and an edit more~%" key edit)
        (true (< key 8) "~,2f ms after one edit" key)
        (true (< edit 1000) "~,1f ns a run and an edit" edit)))))

(define-test (selected-records hidden-lines-for-a-job)
  ;; what is hidden, taken for a job as it is now: the first line among the lines hidden, the others as shown
  (let ((hidden '()) (before :not-asked))
    (with-records (f buffer path)
        ((list (lambda ()
                 (let ((b (tuatara.command:current-buffer)))
                   (setf before (tuatara.display:folds-now b))
                   (hide-lines-by-hand b '(0 2))
                   ;; asked after the text changed, of the line starts it had
                   (let ((now (tuatara.display:folds-now b))
                         (starts (loop for line from 0 below 4 collect (tuatara.buffer:buffer-goto-line b line))))
                     (tuatara.buffer:buffer-insert b (line-text-end b 1) (format nil "~%new"))
                     (setf hidden (mapcar (lambda (at) (tuatara.display:folds-hide-line-p now at)) starts))))))
         :text (format nil "one~%two~%three~%four~%") :type "log")
      (false before)
      (is equal '(t nil t nil) hidden))))
