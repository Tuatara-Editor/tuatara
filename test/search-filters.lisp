;;;; test/search-filters.lisp --- Lists narrowed by search filters, stacked, listed and taken away.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test search-filters
  :description "Search filters: any list narrowed as a pattern is typed (C-x / s), the pattern kept on RET and
the next one narrowing what it left, C-g letting only the one typed go. Headings kept over the entries shown.
More text a list gives of its entries matched in the background; the filters listed, one taken away from the
middle and all taken away; C-s narrowing the lists that ask for it; the filters' matches lit elsewhere.")

(defparameter *filter-test-entries*
  '((:heading . "Fruit") "apple" "banana" "cherry" (:heading . "Vegetables") "carrot" "leek")
  "The entries of the list the search filters' tests narrow: two headings, each over its foods.")

(defun filter-test-list (&key text searches)
  "Make the current buffer the list of *FILTER-TEST-ENTRIES*, a line each
under a title line, narrowed as SET-SEARCH-FILTERING says with TEXT and SEARCHES."
  (let ((buffer (tuatara.command:current-buffer)))
    (tuatara.modes:set-major-mode buffer 'tuatara.defaults::special-mode)
    (tuatara.defaults::render-pieces
     buffer (cons (format nil "Foods~%")
                  (mapcar (lambda (entry) (format nil "~a~%" (if (consp entry) (cdr entry) entry)))
                          *filter-test-entries*))
     :entries *filter-test-entries* :first-line 1 :point :start)
    (tuatara:set-search-filtering buffer :heading #'consp :text text :searches searches :nouns "foods")))

(defvar *seen-lines* nil
  "The lines the test list showed where a session's keys said :LOOK.")

(defun filtered-session (keys &rest options)
  "Run KEYS in a session whose buffer is the test list (FILTER-TEST-LIST,
given OPTIONS), :LOOK among them keeping the lines it shows there in
*SEEN-LINES*, as a search is still typed; return the frontend, the editor and
the list."
  (let ((list nil))
    (setf *seen-lines* nil)
    (multiple-value-bind (f editor)
        (run-keys (list* (lambda () (setf list (apply #'filter-test-list options)))
                         (substitute (lambda () (setf *seen-lines* (list (shown-lines list) (tuatara.buffer:buffer-string list))))
                                     :look (if (listp keys) keys (list keys))))
                  :width 100 :height 20)
      (values f editor list))))

(defun shown-lines (buffer)
  "The lines BUFFER shows, the line on its filters dropped."
  (remove-if (lambda (line) (or (zerop (length line)) (search "iltered by" line)))
             (uiop:split-string (tuatara.buffer:buffer-string buffer) :separator '(#\Newline))))

(defun filter-strings (buffer)
  "The patterns of the filters kept on BUFFER."
  (mapcar #'tuatara:search-filter-string (tuatara:search-filters buffer)))

(define-test (search-filters read-the-matcher-running)
  ;; a filter reads the text, its end and a group of the match under way from cl-ppcre, through one place
  (let ((seen nil))
    (cl-ppcre:scan (list :sequence (list :register "ab")
                         (list :filter (lambda (position)
                                         (setf seen (list (tuatara.syntax::scan-text) (tuatara.syntax::scan-end)
                                                          (multiple-value-list (tuatara.syntax::scan-register 1))))
                                         position)))
                   "xxabyy" :end 5)
    (is equal '("xxabyy" 5 (2 4)) seen)))

(define-test (search-filters narrowed-as-typed)
  ;; typed, the list narrows; headings stay over the entries shown, a heading with none goes
  (multiple-value-bind (f editor list) (filtered-session '("C-x / s a n" :look))
    (declare (ignore editor list))
    (is equal '("Foods" "Fruit" "banana") (first *seen-lines*))
    (true (tuatara.frontend.fake:fake-frame-showing f "1/5    Regex filter: an"))
    (true (search "Filtered by an: 1 of 5 foods" (second *seen-lines*))))
  ;; RET keeps it as a filter; the summary says how to list and take them away
  (multiple-value-bind (f editor list) (filtered-session "C-x / s a n RET")
    (declare (ignore f editor))
    (is equal '("an") (filter-strings list))
    (true (search "C-x / l lists the filters, C-x / r takes them away" (tuatara.buffer:buffer-string list)))
    ;; the entry on each line is the one shown there
    (is equal "banana" (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 3))))
  ;; C-g lets the one typed go: the whole list again
  (multiple-value-bind (f editor list) (filtered-session "C-x / s a n C-g")
    (declare (ignore f editor))
    (false (filter-strings list))
    (is equal '("Foods" "Fruit" "apple" "banana" "cherry" "Vegetables" "carrot" "leek") (shown-lines list)))
  ;; case ignored without capitals, kept with them; DEL widens again; literal text with M-r
  (filtered-session '("C-x / s A" :look))
  (is equal '("Foods") (first *seen-lines*))
  (filtered-session '("C-x / s l e e DEL DEL" :look))
  (is equal '("Foods" "Fruit" "apple" "Vegetables" "leek") (first *seen-lines*))
  ;; DEL with point further down than the narrowed list reaches: narrowed again, point on its entry
  (multiple-value-bind (f editor list)
      (filtered-session (list (lambda ()
                                (tuatara.defaults::goto (tuatara.buffer:buffer-size (tuatara.command:current-buffer))))
                              "C-x / s l e e k DEL DEL" :look "RET"))
    (declare (ignore editor))
    (is equal '("Foods" "Fruit" "apple" "Vegetables" "leek") (first *seen-lines*))
    (is equal '("le") (filter-strings list))
    (false (tuatara.frontend.fake:fake-frame-showing f "outside buffer")))
  (multiple-value-bind (f editor list) (filtered-session "C-x / s M-r a . RET")
    (declare (ignore f editor))
    (is equal '("Foods") (shown-lines list))
    (is equal "\"a.\"" (tuatara.defaults::search-filter-words (first (tuatara:search-filters list)))))
  ;; a pattern that does not compile yet leaves the list as it was
  (multiple-value-bind (f editor list) (filtered-session '("C-x / s c (" :look))
    (declare (ignore editor list))
    (is equal '("Foods" "Fruit" "cherry" "Vegetables" "carrot") (first *seen-lines*))
    (true (tuatara.frontend.fake:fake-frame-showing f "incomplete")))
  ;; not a list: said so
  (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-x / s" :text "plain text")
                                                  "Not a list or a file of records")))

(define-test (search-filters stacked)
  ;; each filter narrows what the one before it left
  (multiple-value-bind (f editor list) (filtered-session "C-x / s a RET C-x / s r RET")
    (declare (ignore f editor))
    (is equal '("a" "r") (filter-strings list))
    (is equal '("Foods" "Vegetables" "carrot") (shown-lines list))
    (true (search "Filtered by a, r: 1 of 5 foods" (tuatara.buffer:buffer-string list))))
  ;; C-g drops only the one being typed
  (multiple-value-bind (f editor list) (filtered-session "C-x / s a RET C-x / s z C-g")
    (declare (ignore f editor))
    (is equal '("a") (filter-strings list))
    (is equal '("Foods" "Fruit" "apple" "banana" "Vegetables" "carrot") (shown-lines list)))
  ;; the pattern is edited as any answer in the minibuffer; no key but RET and C-g ends it
  (multiple-value-bind (f editor list) (filtered-session "C-x / s l C-a e C-n RET")
    (declare (ignore f editor))
    (is equal '("el") (filter-strings list)))
  ;; M-p brings back a pattern kept before
  (multiple-value-bind (f editor list) (filtered-session "C-x / s a RET C-x / s M-p DEL r RET")
    (declare (ignore f editor))
    (is equal '("a" "r") (filter-strings list)))
  ;; made again, the list is narrowed again
  (multiple-value-bind (f editor list) (filtered-session (list "C-x / s e RET" (lambda () (filter-test-list))))
    (declare (ignore f editor))
    (is equal '("Foods" "Fruit" "apple" "cherry" "Vegetables" "leek") (shown-lines list))))

(define-test (search-filters taken-away)
  ;; three filters; the middle one taken away from the list of filters, the last worked out again
  (let ((filters-list nil))
    (multiple-value-bind (f editor list)
        (filtered-session (list "C-x / s e RET C-x / s r RET C-x / s l RET C-x / l"
                                (lambda ()
                                  (setf filters-list (tuatara.command:current-buffer))
                                  ;; the second filter's line
                                  (setf (tuatara.buffer:buffer-point filters-list)
                                        (tuatara.buffer:buffer-goto-line filters-list 5)))
                                "d"))
      (declare (ignore f editor))
      (is equal '("Foods" "Fruit" "apple" "Vegetables" "leek") (shown-lines list))
      (is equal '("e" "l") (filter-strings list))
      (true (search "The filters narrowing" (tuatara.buffer:buffer-string filters-list)))
      (false (search "\"r\"" (tuatara.buffer:buffer-string filters-list)))))
  ;; the list of filters says what each leaves
  (multiple-value-bind (f editor list) (filtered-session "C-x / s e RET C-x / s r RET C-x / l")
    (declare (ignore f list))
    (let ((text (session-text editor)))
      (true (search "regex, case ignored" text))
      (true (cl-ppcre:scan "(?m)^e\\s+regex, case ignored\\s+3$" text))
      (true (cl-ppcre:scan "(?m)^r\\s+regex, case ignored\\s+1$" text))))
  ;; all taken away, from the list itself
  (multiple-value-bind (f editor list) (filtered-session "C-x / s e RET C-x / s r RET C-x / r")
    (declare (ignore editor))
    (false (filter-strings list))
    (is equal '("Foods" "Fruit" "apple" "banana" "cherry" "Vegetables" "carrot" "leek") (shown-lines list))
    (true (tuatara.frontend.fake:fake-frame-showing f "2 filters taken away"))))

(defun wait-for-filter-jobs ()
  "Wait, a few seconds at most, till no list is being filtered in the background."
  (let ((until (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (loop while (and (some (lambda (job)
                             (and (tuatara.defaults::search-filter-job-p job) (tuatara.runtime:job-running-p job)))
                                 tuatara.runtime:*jobs*)
                     (< (get-internal-real-time) until))
          do (sleep 0.01))))

(define-test (search-filters more-text-in-background)
  ;; a list giving more text of its entries is matched in the background; only that text with a part named
  (let ((more (lambda (entry where)
                (declare (ignore where))
                (cdr (assoc entry '(("banana" . "long and yellow") ("leek" . "long and green")) :test #'equal)))))
    (multiple-value-bind (f editor list)
        (filtered-session (list "C-x / s l o n g" #'wait-for-filter-jobs :tick "RET") :text more)
      (declare (ignore f editor))
      (is equal '("Foods" "Fruit" "banana" "Vegetables" "leek") (shown-lines list))
      (is equal '("long") (filter-strings list)))
    ;; what the line says counts too
    (multiple-value-bind (f editor list)
        (filtered-session (list "C-x / s a p p" #'wait-for-filter-jobs :tick "RET") :text more)
      (declare (ignore f editor))
      (is equal '("Foods" "Fruit" "apple") (shown-lines list)))
    ;; matched alone, made for the test: a filter looking at a part sees only what the list gives of it
    (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "filter parts")))
           (filtering (tuatara.defaults::list-filtering-made buffer))
           (filter (tuatara.defaults::make-search-filter "an" :where :colour)))
      (setf (tuatara.defaults::list-filtering-text filtering)
            (lambda (entry where) (declare (ignore entry)) (and (eq where :colour) "green")))
      (false (tuatara.defaults::entry-matches-p filtering filter "banana" "banana"))
      (true (tuatara.defaults::entry-matches-p filtering
                                               (tuatara.defaults::make-search-filter "green" :where :colour) "x" "x"))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (search-filters column-of-an-entry-whose-cells-fail)
  ;; an entry whose cells cannot be made is not matched, and the others are looked at all the same
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "filter cells")))
         (filtering (tuatara.defaults::list-filtering-made buffer))
         (filter (tuatara.defaults::make-search-filter "an" :where (list :column 0 buffer))))
    (tuatara.defaults::keep-list-table buffer #("Name")
                                       (lambda (entry) (if (eq entry :broken) (error "no cells") (vector entry)))
                                       #("apple"))
    (is equal '(nil t nil) (mapcar (lambda (entry)
                                     (and (tuatara.defaults::entry-matches-p filtering filter entry nil) t))
                                   '(:broken "banana" "apple")))
    (tuatara.buffer:kill-buffer buffer)))

;;; Parts of the entries, as a mailbox's list names its headers

(defparameter *filter-test-parts*
  '(("apple" ("colour" . "red") ("taste" . "a.b sweet")) ("banana" ("colour" . "yellow") ("taste" . "axb"))
    ("cherry" ("colour" . "red")) ("carrot" ("colour" . "orange")) ("leek" ("colour" . "green")))
  "What the test list gives of each food's parts: its colour, and some their taste.")

(defun filter-test-part (entry where)
  "The text of the part WHERE of ENTRY, a food of the test list, or NIL."
  (cdr (assoc where (cdr (assoc entry *filter-test-parts* :test #'equal)) :test #'equal)))

(define-test (search-filters parts-of-entries)
  ;; a list naming its entries' parts is filtered by one: asked for first, its text tried alone
  (flet ((session (keys)
           (multiple-value-bind (f editor list)
               (filtered-session (list (lambda ()
                                         (tuatara:set-search-filtering (tuatara.command:current-buffer)
                                                                       :heading #'consp :text #'filter-test-part
                                                                       :nouns "foods" :parts '("colour" "taste")
                                                                       :light-part (lambda (part regex)
                                                                                     (format nil "~a=(?:~a)" part regex))))
                                       keys #'wait-for-filter-jobs :tick))
             (declare (ignore editor))
             (values list f))))
    (multiple-value-bind (list f) (session "C-x / f c o l o u r RET ^ r e d $ RET")
      (is equal '("Foods" "Fruit" "apple" "cherry") (shown-lines list))
      (is equal '("colour: ^red$") (mapcar #'tuatara.defaults::search-filter-words (tuatara:search-filters list)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Filter by:"))
      ;; lit as the list says that part's matches are lit
      (let ((other (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "lit") :text "colour=red")))
        (tuatara:light-search-filters list other)
        (is string= "(?i:colour=(?:^red$))"
            (tuatara.defaults::search-state-string (car tuatara.defaults::*search-lit*)))
        (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
        (tuatara.buffer:kill-buffer other)))
    ;; what a part holds is the only text tried: the line's words are not
    (is equal '("Foods") (shown-lines (session "C-x / f c o l o u r RET a p p l e RET")))
    ;; an entry without the part is no match; hidden by the inverse filter, those without it stay
    (is equal '("Foods" "Fruit" "apple" "banana") (shown-lines (session "C-x / f t a s t e RET . RET")))
    (is equal '("Foods" "Fruit" "cherry" "Vegetables" "carrot" "leek")
        (shown-lines (session "C-x / h t a s t e RET . RET")))
    ;; a regular expression by default; literal text with M-r, its dot only a dot
    (is equal '("Foods" "Fruit" "apple" "banana") (shown-lines (session "C-x / f t a s t e RET a . b RET")))
    (is equal '("Foods" "Fruit" "apple") (shown-lines (session "C-x / f t a s t e RET M-r a . b RET")))
    (is equal '("Foods") (shown-lines (session "C-x / f t a s t e RET M-r [ a RET"))))
  ;; a part offered with the words the list gives of it; case kept or ignored when the package says so
  (multiple-value-bind (f editor list)
      (filtered-session (list (lambda ()
                                (tuatara:set-search-filtering (tuatara.command:current-buffer)
                                                              :heading #'consp :text #'filter-test-part :nouns "foods"
                                                              :parts '(("colour" . "what colour it is"))))
                              "C-x / f")
                        :text #'filter-test-part)
    (declare (ignore editor list))
    (true (tuatara.frontend.fake:fake-frame-showing f "what colour it is")))
  (multiple-value-bind (f editor list)
      (filtered-session (list (lambda () (tuatara:add-search-filter (tuatara.command:current-buffer) "RED" :part "colour"
                                                                                                         :ignore-case t))
                              #'wait-for-filter-jobs :tick)
                        :text #'filter-test-part)
    (declare (ignore f editor))
    (is equal '("Foods" "Fruit" "apple" "cherry") (shown-lines list)))
  (multiple-value-bind (f editor list)
      (filtered-session (list (lambda () (tuatara:add-search-filter (tuatara.command:current-buffer) "red" :part "colour"
                                                                                                         :ignore-case nil))
                              #'wait-for-filter-jobs :tick)
                        :text (lambda (entry where)
                                (let ((colour (filter-test-part entry where))) (and colour (string-upcase colour)))))
    (declare (ignore f editor))
    (is equal '("Foods") (shown-lines list)))
  ;; the entries the filters leave, and the filters worked out again when the text changed
  (let ((colours (list (cons "leek" "green"))) (before nil))
    (multiple-value-bind (f editor list)
        (filtered-session (list (lambda () (true (eq t (tuatara:entries-left-by-filters (tuatara.command:current-buffer)))))
                                (lambda () (tuatara:add-search-filter (tuatara.command:current-buffer) "green" :part "colour"))
                                #'wait-for-filter-jobs :tick
                                (lambda ()
                                  (setf before (tuatara:entries-left-by-filters (tuatara.command:current-buffer)))
                                  (push (cons "apple" "green") colours)
                                  (tuatara:refilter-search-filters (tuatara.command:current-buffer)))
                                #'wait-for-filter-jobs :tick)
                          :text (lambda (entry where) (and (equal where "colour") (cdr (assoc entry colours :test #'equal)))))
      (declare (ignore f editor))
      (is equal '("leek") before)
      (is equal '("apple" "leek") (tuatara:entries-left-by-filters list))
      (is equal '("Foods" "Fruit" "apple" "Vegetables" "leek") (shown-lines list))))
  ;; a package adds a filter it made, kept with those typed, on a part and inverse too
  (multiple-value-bind (f editor list)
      (filtered-session (list "C-x / s r RET"
                              (lambda ()
                                (true (tuatara:add-search-filter (tuatara.command:current-buffer) "red" :part "colour"
                                                                                                      :hide t)))
                              #'wait-for-filter-jobs :tick)
                        :text #'filter-test-part)
    (declare (ignore f editor))
    (is equal '("r" "red") (filter-strings list))
    (is equal '("Foods" "Vegetables" "carrot") (shown-lines list))
    (multiple-value-bind (filter why) (tuatara:add-search-filter list "(")
      (false filter)
      (true (stringp why)))))

(define-test (search-filters failing-text-reported)
  ;; an entry whose more text fails is not matched, and debug mode keeps the failure in its log
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "filter failing")))
         (filtering (tuatara.defaults::list-filtering-made buffer))
         (filter (tuatara.defaults::make-search-filter "an" :where :colour)))
    (setf (tuatara.defaults::list-filtering-text filtering)
          (lambda (entry where) (declare (ignore where)) (error "no text for ~a" entry)))
    (drain-debug-reports)
    (unwind-protect
         (progn
           (false (tuatara.defaults::entry-matches-p filtering filter "banana" "banana"))
           (true (sb-concurrency:queue-empty-p tuatara.runtime:*debug-reports*))
           (tuatara.runtime:set-debug t)
           (false (tuatara.defaults::entry-matches-p filtering filter "banana" "banana"))
           (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                              while report collect (princ-to-string (fourth report)))))
             (true (find-if (lambda (text) (search "filter it failed: no text for banana" text)) texts) "~s" texts)))
      (drain-debug-reports)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (search-filters searches-narrow)
  ;; a list that asks for it is narrowed by C-s itself
  (multiple-value-bind (f editor list) (filtered-session "C-s c h RET" :searches t)
    (declare (ignore f editor))
    (is equal '("ch") (filter-strings list))
    (is equal '("Foods" "Fruit" "cherry") (shown-lines list)))
  ;; elsewhere C-s searches the text
  (multiple-value-bind (f editor list) (filtered-session "C-s c h RET")
    (declare (ignore f))
    (false (filter-strings list))
    (true (plusp (session-point editor)))))

(define-test (search-filters lit-elsewhere)
  ;; the filters' matches lit in another buffer, as a search's are after it ends
  (multiple-value-bind (f editor list) (filtered-session "C-x / s a n RET C-x / s M-r e RET")
    (declare (ignore f editor))
    (let ((other (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "lit") :text "Banana and EEL")))
      (tuatara:light-search-filters list other)
      (is eq other (cdr tuatara.defaults::*search-lit*))
      (is string= "(?i:an)|(?i:e)" (tuatara.defaults::search-state-string (car tuatara.defaults::*search-lit*)))
      (true tuatara.defaults::*search-lit-shown*)
      (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
      (tuatara.buffer:kill-buffer other))))

(define-test (search-filters sections-are-headings)
  ;; a list that says nothing of its headings: its section lines, (:section NAME)
  ;; as every list writes them, are headings, kept over what is shown, never counted
  (let ((list nil))
    (run-keys (list (lambda ()
                      (setf list (tuatara.command:current-buffer))
                      (tuatara.modes:set-major-mode list 'tuatara.defaults::special-mode)
                      (tuatara.defaults::render-pieces list
                                                       (list (format nil "Fruit~%")
                                                             (format nil "apple~%")
                                                             (format nil "banana~%"))
                                                       :entries '((:section :fruit) "apple" "banana") :point :start))
                    "C-x / s n a n RET")
              :width 100 :height 20)
    (is equal '("Fruit" "banana") (shown-lines list))
    (true (search "1 of 2 entries" (tuatara.buffer:buffer-string list)))))

(define-test (search-filters sections-spaced)
  ;; the empty line between sections shows only between sections shown
  (let ((list nil))
    (run-keys (list (lambda ()
                      (setf list (tuatara.command:current-buffer))
                      (tuatara.modes:set-major-mode list 'tuatara.defaults::special-mode)
                      (tuatara.defaults::render-pieces
                       list (mapcar (lambda (line) (format nil "~a~%" line))
                                    '("Fruit" "apple" "" "Nuts" "walnut" "" "Roots" "kumara" "" "Greens" "puha"))
                       :entries '((:section :fruit) "apple" nil (:section :nuts) "walnut" nil
                                  (:section :roots) "kumara" nil (:section :greens) "puha")
                       :point :start))
                    "C-x / s p p l e | p u h a RET")
              :width 100 :height 20)
    ;; the line on the filters, then the rest
    (is equal '("Fruit" "apple" "" "Greens" "puha" "")
        (rest (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline))))))

(define-test (search-filters entries-on-several-lines)
  ;; an entry shown on several lines in a row is matched by any of them, shown whole and counted once
  (let ((list nil)
        (kea (list :bird "kea")) (tui (list :bird "tui")))
    (run-keys (list (lambda ()
                      (setf list (tuatara.command:current-buffer))
                      (tuatara.modes:set-major-mode list 'tuatara.defaults::special-mode)
                      (tuatara.defaults::render-pieces
                       list (mapcar (lambda (line) (format nil "~a~%" line))
                                    '("Birds" "kea" "  alpine parrot" "tui" "  white throat tuft"))
                       :entries (list '(:section :birds) kea kea tui tui) :point :start))
                    "C-x / s p a r r o t RET")
              :width 100 :height 20)
    (is equal '("Birds" "kea" "  alpine parrot") (shown-lines list))
    (true (search "1 of 2 entries" (tuatara.buffer:buffer-string list)))))

(define-test (search-filters stepping-by-entries)
  ;; n and p of a list: from the first line of one entry to the next, an entry on several lines passed whole
  (let* ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "stepping")))
         (kea (list :bird "kea")) (tui (list :bird "tui")) (ruru (list :bird "ruru")))
    (unwind-protect
         (flet ((line () (tuatara.buffer:buffer-line-number list (tuatara.buffer:buffer-point list))))
           (tuatara.defaults::render-pieces
            list (mapcar (lambda (line) (format nil "~a~%" line)) '("Birds" "kea" "  alpine" "" "tui" "  tuft" "ruru"))
            :entries (list kea kea nil tui tui ruru) :first-line 1 :point :start)
           (is eq kea (tuatara.defaults::list-step-entry list 1))
           (is = 1 (line))
           (is eq tui (tuatara.defaults::list-step-entry list 1))
           (is = 4 (line))
           ;; from the second line of an entry, back to the one before it
           (setf (tuatara.buffer:buffer-point list) (tuatara.buffer:buffer-goto-line list 5))
           (is eq kea (tuatara.defaults::list-step-entry list -1))
           (is = 1 (line))
           ;; a test passes entries over; none left: NIL, point where it was
           (is eq ruru (tuatara.defaults::list-step-entry list 1 :test (lambda (entry) (not (eq entry tui)))))
           (is = 6 (line))
           (false (tuatara.defaults::list-step-entry list 1))
           (is = 6 (line)))
      (tuatara.buffer:kill-buffer list))))

(define-test (search-filters folded-sections)
  ;; folding a list narrowed by filters: what the filters leave is counted in the whole list, a
  ;; folded section with none of it stays hidden, and the filters taken away leave the folds as they are
  (let ((list nil))
    (labels ((draw (buffer)
               (multiple-value-bind (entries pieces)
                   (tuatara.defaults::sectioned-pieces buffer '((:fruit "apple" "banana") (:nuts "walnut" "pecan"))
                                                       (lambda (section) (string-downcase (symbol-name section)))
                                                       (lambda (member section)
                                                         (declare (ignore section))
                                                         (list (format nil "  ~a~%" member))))
                 (tuatara.defaults::render-pieces buffer pieces :entries entries :redraw #'draw :point :keep)))
             (lines ()
               (rest (remove ""
                             (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline))
                             :test #'string=)))
             (summary () (first (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline)))))
      (run-keys (list (lambda ()
                        (setf list (tuatara.command:current-buffer))
                        (tuatara.modes:set-major-mode list 'tuatara.defaults::sectioned-list-mode)
                        (draw list))
                      "C-x / s a p p RET" "S-TAB"
                      (lambda ()
                        (is equal '("▸ fruit (2)") (lines))
                        (true (search "1 of 4 entries" (summary))))
                      "S-TAB"
                      (lambda ()
                        (is equal '("▾ fruit (2)" "  apple") (lines))
                        (true (search "1 of 4 entries" (summary)))
                        ;; of the entries marked, those the filters hide
                        (is equal '((:member "walnut" :nuts))
                            (tuatara.defaults::keys-hidden-by-filters list
                                                                      '((:member "apple" :fruit)
                                                                        (:member "walnut" :nuts)))))
                      (lambda () (setf (tuatara.buffer:buffer-point list) (tuatara.buffer:buffer-goto-line list 1)))
                      "TAB"
                      (lambda ()
                        (is equal '("▸ fruit (2)") (lines))
                        (true (search "1 of 4 entries" (summary))))
                      ;; the filters taken away, the section folded meanwhile stays folded
                      "M-x s e a r c h - f i l t e r - r e m o v e - a l l RET"
                      (lambda ()
                        (is equal '("▸ fruit (2)" "▾ nuts (2)" "  walnut" "  pecan")
                            (remove ""
                                    (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline))
                                    :test #'string=))))
                :width 100 :height 20))))

(define-test (search-filters folded-sections-within-sections)
  ;; a list of sections within sections narrowed by filters: a heading shows when one under it shows, and a
  ;; section folded hides those it holds, headings and all
  (let ((list nil))
    (labels ((draw (buffer)
               (multiple-value-bind (entries pieces)
                   (tuatara.defaults::sectioned-pieces
                    buffer '((:food :sections ((:food . :fruit) "apple" "banana") ((:food . :nuts) "walnut" "pecan"))
                             (:roots "kumara"))
                    (lambda (section) (string-downcase (symbol-name (if (consp section) (cdr section) section))))
                    (lambda (member section)
                      (declare (ignore section))
                      (list (format nil "  ~a~%" member))))
                 (tuatara.defaults::render-pieces buffer pieces :entries entries :redraw #'draw :point :keep)))
             (lines ()
               (rest (remove ""
                             (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline))
                             :test #'string=))))
      (run-keys (list (lambda ()
                        (setf list (tuatara.command:current-buffer))
                        (tuatara.modes:set-major-mode list 'tuatara.defaults::sectioned-list-mode)
                        (draw list))
                      "C-x / s a p p RET"
                      (lambda ()
                        (is equal '("▾ food (4)" "  ▾ fruit (2)" "    apple") (lines))
                        (tuatara.defaults::list-toggle-section list :food))
                      (lambda ()
                        (is equal '("▸ food (4)") (lines))
                        (tuatara.defaults::list-toggle-section list :food)
                        (tuatara.defaults::list-toggle-section list '(:food . :fruit)))
                      (lambda ()
                        (is equal '("▾ food (4)" "  ▸ fruit (2)") (lines))))
                :width 100 :height 20))))

(define-test (search-filters lines-going-with-headings)
  ;; a list may hide a heading with nothing under it, and give lines that go with their heading, never matched nor
  ;; counted
  (let ((entries '((:day 1) (:grid 1) "alpha" (:day 2) (:grid 2) "beta" (:day 3)))
        (list nil))
    (run-keys (list (lambda ()
                      (setf list (tuatara.command:current-buffer))
                      (tuatara.modes:set-major-mode list 'tuatara.defaults::special-mode)
                      (tuatara.defaults::render-pieces
                       list
                       (list (format nil "Plan~%") (format nil "Day 1~%") (format nil "  grid~%") (format nil "alpha~%")
                             (format nil "Day 2~%")
                             (format nil "  grid~%")
                             (format nil "beta~%")
                             (format nil "Day 3~%"))
                       :entries entries :first-line 1 :point :start)
                      (tuatara:set-search-filtering list :nouns "items" :empty-headings nil
                                                         :heading (lambda (entry)
                                                                    (and (consp entry) (eq (first entry) :day)))
                                                         :decoration (lambda (entry)
                                                                       (and (consp entry) (eq (first entry) :grid)))))
                    "C-x / s a l p h a RET"
                    (lambda ()
                      (is equal '("Plan" "Day 1" "  grid" "alpha") (shown-lines list))
                      (true (search "Filtered by alpha: 1 of 2 items" (tuatara.buffer:buffer-string list))))
                    "C-x / s g r i d RET"
                    (lambda ()
                      (is equal '("Plan") (shown-lines list))))
              :width 100 :height 20)))
;;; Records of a CSV narrowed by search filters: the lines no filter leaves hidden, the text kept whole

(defparameter *filter-test-records*
  (format nil "name,place,count~%kiwi,Akaroa,3~%tui,Raglan,5~%kea,Arthur's Pass,2~%kiwi,Raglan,7~%weka,Akaroa,1~%")
  "The CSV the search filters' tests of records narrow: a header and five birds.")

(defun records-file (text &key (type "csv"))
  "A new file of TYPE in the test directory holding TEXT; its path."
  (let ((path (merge-pathnames (format nil "tuatara-filter-~a.~a" (random 100000000) type) (uiop:temporary-directory))))
    (with-open-file (o path :direction :output :if-exists :supersede) (write-string text o))
    path))

(defun records-shown (buffer)
  "The lines of BUFFER its windows show, those search filters hide left out."
  (let* ((text (tuatara.buffer:buffer-string buffer))
         (bounds (tuatara.display:hidden-bounds buffer))
         (start 0) (shown '()))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          do (unless (and bounds (loop for i from 0 below (length bounds) by 2
                                       ;; a range from the very start hides the lines up to its end
                                       thereis (if (zerop (aref bounds i))
                                                   (< start (aref bounds (1+ i)))
                                                   (< (aref bounds i) start (1+ (aref bounds (1+ i)))))))
               (push line shown))
             (incf start (1+ (tuatara.text:string-octet-length line))))
    (remove "" (nreverse shown) :test #'string=)))

(defun records-session (items &key (text *filter-test-records*) (type "csv") (height 20))
  "Run ITEMS, as RUN-KEYS takes them, in a buffer visiting a new file of TYPE
holding TEXT; return the frontend, the buffer and the file, the buffer left
for the caller to look at and kill (KILL-RECORDS)."
  (let* ((path (records-file text :type type))
         (buffer nil))
    (multiple-value-bind (f editor)
        (run-keys (cons (lambda () (setf buffer (tuatara.command:current-buffer))) items)
                  :file path :width 100 :height height)
      (declare (ignore editor))
      (values f buffer path))))

(defun kill-records (buffer path)
  "Kill BUFFER, a records session's, without asking, and delete its file PATH."
  (when (and buffer (tuatara.buffer:live-buffer-p buffer))
    (tuatara.buffer:kill-buffer buffer))
  (ignore-errors (delete-file path)))

(defun screen-showing (f text)
  "True when the last frame F painted has TEXT on one of its rows."
  (loop for row below (length (tuatara.frontend.fake::fake-screen f))
        thereis (search text (tuatara.frontend.fake:fake-screen-line f row))))

(defmacro with-records ((f buffer path) (items &rest options) &body body)
  "Run BODY with F, BUFFER and PATH bound to RECORDS-SESSION's values for
ITEMS and OPTIONS, the buffer killed and its file deleted after."
  `(multiple-value-bind (,f ,buffer ,path) (records-session ,items ,@options)
     (declare (ignorable ,f))
     (unwind-protect (progn ,@body)
       (kill-records ,buffer ,path))))

(define-test (search-filters csv-records-shown-and-hidden)
  ;; C-x / s in a CSV hides the records the pattern does not match, the header kept, the text whole
  (with-records (f buffer path) ('("C-x / s k i w i RET"))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "kiwi,Raglan,7") (records-shown buffer))
    (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
    (true (screen-showing f "Filtered by kiwi: 2 of 5 records"))
    (true (screen-showing f "kiwi,Akaroa,3..."))
    (is equal '("kiwi") (filter-strings buffer)))
  ;; the whole line is matched, smart case as in a search: a capital heeds it
  (with-records (f buffer path) ('("C-x / s a k a r o a RET"))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "weka,Akaroa,1") (records-shown buffer)))
  (with-records (f buffer path) ('("C-x / s R a g RET"))
    (is equal '("name,place,count" "tui,Raglan,5" "kiwi,Raglan,7") (records-shown buffer)))
  (with-records (f buffer path) ('("C-x / s r A G RET"))
    (is equal '("name,place,count") (records-shown buffer)))
  ;; the header is never hidden, whatever the pattern
  (with-records (f buffer path) ('("C-x / s z z z RET"))
    (is equal '("name,place,count") (records-shown buffer))
    (true (screen-showing f "Filtered by zzz: 0 of 5 records")))
  ;; narrowed as typed, C-g lets the one typed go
  (let ((seen nil))
    (with-records (f buffer path)
      ((list "C-x / s t u" (lambda () (setf seen (records-shown (tuatara.command:current-buffer)))) "C-g"))
(is equal '("name,place,count" "tui,Raglan,5") seen)
(false (filter-strings buffer))
(is = 6 (length (records-shown buffer))))))

(define-test (search-filters log-records)
  ;; a log is narrowed as a CSV is, but has no header: its first line is hidden as any other
  (let ((log (format nil "2026-10-01 00:00:01 INFO start~%2026-10-01 00:00:02 ERROR disk full~%~
                          2026-10-01 00:00:03 INFO ok~%2026-10-01 00:00:04 ERROR no network~%")))
    (with-records (f buffer path) ('("C-x / s e r r o r RET") :text log :type "log")
      (true (typep (tuatara.modes:buffer-major-mode buffer) 'tuatara.defaults::log-mode))
      (is equal '("2026-10-01 00:00:02 ERROR disk full" "2026-10-01 00:00:04 ERROR no network") (records-shown buffer))
      (is string= log (tuatara.buffer:buffer-string buffer))
      (true (search "ERROR disk full" (tuatara.frontend.fake:fake-screen-line f 0)))
      (true (screen-showing f "Filtered by error: 2 of 4 records")))
    (with-records (f buffer path) ('("C-x / s z z z RET") :text log :type "log")
      (false (records-shown buffer))
      (true (screen-showing f "Filtered by zzz: 0 of 4 records")))
    (with-records (f buffer path) ('("C-x / s s t a r t RET") :text log :type "log")
      (is equal '("2026-10-01 00:00:01 INFO start") (records-shown buffer))))
  ;; JSON Lines has a mode of its own, coloured as JSON, its lines records
  (let ((lines (format nil "{\"bird\": \"kiwi\", \"count\": 3}~%{\"bird\": \"tui\", \"count\": 5}~%")))
    (with-records (f buffer path) ('("C-x / s t u i RET") :text lines :type "jsonl")
      (true (typep (tuatara.modes:buffer-major-mode buffer) 'tuatara.defaults::jsonl-mode))
      (true (typep (tuatara.modes:buffer-major-mode buffer) 'tuatara.defaults::json-mode))
      (is equal '("{\"bird\": \"tui\", \"count\": 5}") (records-shown buffer))))
  ;; a JSON file is no file of records
  (false (tuatara.defaults::filters-hide-lines-p (make-instance 'tuatara.defaults::json-mode) nil))
  (true (tuatara.defaults::filters-hide-lines-p (make-instance 'tuatara.defaults::hosts-generic-mode) nil)))

(define-test (search-filters csv-stacked)
  ;; each filter narrows what the one before left; C-x / l lists them; C-x / r takes them away
  (with-records (f buffer path) ('("C-x / s k i w i RET C-x / s r a g RET"))
    (is equal '("name,place,count" "kiwi,Raglan,7") (records-shown buffer))
    (true (screen-showing f "Filtered by kiwi, rag: 1 of 5 records")))
  (let ((text nil))
    (with-records (f buffer path) ((list "C-x / s k i w i RET C-x / s r a g RET C-x / l"
                                         (lambda () (setf text (tuatara.buffer:buffer-string (tuatara.command:current-buffer))))))
      (true (cl-ppcre:scan "(?m)^kiwi\\s+regex, case ignored\\s+2$" text))
      (true (cl-ppcre:scan "(?m)^rag\\s+regex, case ignored\\s+1$" text))))
  ;; one taken away from the list of filters: the other works out again
  (with-records (f buffer path) ((list "C-x / s k i w i RET C-x / s r a g RET C-x / l"
                                       (lambda () (let ((list (tuatara.command:current-buffer)))
                                                    (setf (tuatara.buffer:buffer-point list)
                                                          (tuatara.buffer:buffer-goto-line list 4))))
                                       "d"))
    (is equal '("rag") (filter-strings buffer))
    (is equal '("name,place,count" "tui,Raglan,5" "kiwi,Raglan,7") (records-shown buffer)))
  (with-records (f buffer path) ('("C-x / s k i w i RET C-x / s r a g RET C-x / r"))
    (false (filter-strings buffer))
    (is = 6 (length (records-shown buffer)))
    (false (tuatara.display:hidden-bounds buffer))
    (true (tuatara.frontend.fake:fake-frame-showing f "2 filters taken away: every record is shown"))))

(define-test (search-filters judged-apart-counts-each-alone)
  ;; judged apart, the list of filters says what each leaves of the whole on its own; in turn, of what those
  ;; before it left; a list and a file of records alike
  (let ((text nil))
    (flet ((seen () (setf text (tuatara.buffer:buffer-string (tuatara.command:current-buffer)))))
      (with-records (f buffer path) ((list "C-x / s k i w i RET C-x / s r a g RET C-x / l t" #'seen))
        (true (cl-ppcre:scan "(?m)^kiwi\\s+regex, case ignored\\s+2$" text) "~a" text)
        (true (cl-ppcre:scan "(?m)^rag\\s+regex, case ignored\\s+2$" text) "~a" text)
        (is equal '("name,place,count" "kiwi,Raglan,7") (records-shown buffer)))
      (with-records (f buffer path) ((list "C-x / s k i w i RET C-x / s r a g RET C-x / l t t" #'seen))
        (true (cl-ppcre:scan "(?m)^rag\\s+regex, case ignored\\s+1$" text) "~a" text))
      (filtered-session (list "C-x / s e RET C-x / s r RET C-x / l t" #'seen))
      (true (cl-ppcre:scan "(?m)^e\\s+regex, case ignored\\s+3$" text) "~a" text)
      (true (cl-ppcre:scan "(?m)^r\\s+regex, case ignored\\s+2$" text) "~a" text))))

(define-test (search-filters judged-apart-carried-over)
  ;; a list drawn again with entries it had, filters judged apart: what each leaves, and leaves on its own,
  ;; carried over without matching again, nothing changed till the job's results are taken in
  (flet ((source (lines)
           (tuatara.defaults::make-list-source (format nil "~{~a~%~}" lines) nil nil (coerce lines 'simple-vector) 0)))
    (let* ((filtering (tuatara.defaults::make-list-filtering))
           (old (source '("apple" "banana" "cherry" "carrot" "leek")))
           (new (source '("apple" "carrot" "leek")))
           (filters (list (tuatara.defaults::make-search-filter "e") (tuatara.defaults::make-search-filter "r"))))
      (setf (tuatara.defaults::list-filtering-apart filtering) t
            (tuatara.defaults::list-filtering-filters filtering) filters)
      (let ((bits nil))
        (dolist (filter filters)
          (setf bits (multiple-value-call #'tuatara.defaults::keep-worked-out filter old
                       (tuatara.defaults::work-out-filter filtering filter old bits)))))
      (is equal '(3 2) (mapcar #'tuatara.defaults::search-filter-alone filters))
      (let* ((held (tuatara.defaults::filters-held-for filtering old))
             (carried (tuatara.defaults::carried-filters filtering (car held) new (cdr held))))
        (is equal filters (mapcar #'first carried))
        (is equal '(2 0) (mapcar #'third carried))
        (is equal '(2 1) (mapcar #'fourth carried))
        (is equal '((1 0 1) (0 1 0)) (mapcar (lambda (row) (coerce (fifth row) 'list)) carried))
        ;; nothing changed meanwhile; an entry the list had not: matched again
        (is equal '(3 2) (mapcar #'tuatara.defaults::search-filter-alone filters))
        (false (tuatara.defaults::carried-filters filtering old (source '("apple" "fig")) (cdr held)))))))

(define-test (search-filters list-drawn-again-carried-at-once)
  ;; a short list that gives more text of its entries, drawn again with entries it had, as when one is marked:
  ;; what its filters left carried over at once, no job started, nothing matched again
  (flet ((source (lines)
           (tuatara.defaults::make-list-source (format nil "~{~a~%~}" lines) nil nil (coerce lines 'simple-vector) 0)))
    (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "carried at once")))
           (filtering (tuatara.defaults::list-filtering-made buffer))
           (old (source '("apple" "banana" "cherry" "carrot" "leek")))
           (new (source '("apple" "carrot" "leek")))
           (filter (tuatara.defaults::make-search-filter "e")))
      (setf (tuatara.defaults::list-filtering-text filtering) (lambda (entry where) (declare (ignore entry where)) nil)
            (tuatara.defaults::list-filtering-filters filtering) (list filter)
            (tuatara.defaults::list-filtering-source filtering) old)
      (multiple-value-call #'tuatara.defaults::keep-worked-out filter old
        (tuatara.defaults::work-out-filter filtering filter old nil))
      (let ((from (tuatara.defaults::filters-held-for filtering old)))
        (setf (tuatara.defaults::list-filtering-source filtering) new)
        (unwind-protect
             (progn (true (tuatara.defaults::work-out-filters buffer filtering from))
                    (false (tuatara.defaults::list-filtering-job filtering))
                    (is = 2 (tuatara.defaults::search-filter-count filter)))
          (tuatara.defaults::stop-filtering-job filtering)
          (tuatara.buffer:kill-buffer buffer))))))

;; What is left is not said to be all where a match may be longer than the longest looked for: where a try of the
;; pattern came to the end of what is looked over, and nowhere else.
(defun cut-short-said-p (pattern text)
  "True when filtering the lines of TEXT, a string, by PATTERN says that a longer match may have been missed."
  (let ((rope (tuatara.text:string->rope text)) (tuatara.syntax:*scan-cut-short* (list nil)))
    (tuatara.defaults::lines-matching-everywhere (tuatara.defaults::make-search-filter pattern) rope
                                                 (runs-of (list (list 0 (tuatara.text:rope-octet-length rope))))
                                                 nil nil nil nil)
    (car tuatara.syntax:*scan-cut-short*)))

(define-test (search-filters longest-match-said)
  (flet ((rows (n control) (with-output-to-string (o) (dotimes (i n) (format o control (mod (* i 7919) 1000003)))))
         (run (n char) (make-string n :initial-element char)))
    (let* ((figures (rows 280000 "~7,'0d~%")) (words (rows 200000 "bcd e~*fg hij~%"))
           (log (rows 70000 "ERROR ~7,'0d wrong, x = 1;~%"))
           (spaces (run 2200000 #\Space)) (letters (run 2200000 #\x)))
      ;; a match over two megabytes long, of each kind a pattern can have: missed, or cut short, and said to be so
      (loop for (pattern start middle end) in `(("START\\n(?:\\d{7}\\n)+END" "START~%" ,figures "END")
                                                ("START[\\d\\n]+END" "START~%" ,figures "END")
                                                ("START[^1a]*?END" "START~%" ,words "END")
                                                ("START[\\s\\S]*END" "START~%" ,figures "END")
                                                ("HE[\\s\\S]*LONGEREND" "HEAD~%" ,figures "LONGEREND")
                                                ("\\AHEAD[\\s\\S]*END" "HEAD~%" ,figures "END")
                                                ("a\\s+b" "a" ,spaces "b") ("\\s+b" "a" ,spaces "b")
                                                ("ax+b" "a" ,letters "b") ("x+" "a" ,letters "b")
                                                ("START.*END" "START" ,letters "END")
                                                ("START[^,]*END" "START" ,letters "END")
                                                ("START(?=.*END)" "START" ,letters "END")
                                                ("START(?=[\\s\\S]*END)" "START" ,figures "END"))
            do (true (cut-short-said-p pattern (format nil "~@?~a~a~%c~%" start middle end)) "~a" pattern))
      ;; no such match possible in a text as long
      (loop for pattern in '("wrong.*\\nERROR" "ERROR.*x" "wrong.*\\n.*0009.*\\n" "\\w+\\s*=\\s*\\d+" "wrong[^;]*;"
                             "0007919[\\s\\S]*?x" "(?:ERROR.*\\n){1,3}x" "\\s+x" "\\n+" "^.*$" "[\\s\\S]{0,40}x")
            do (false (cut-short-said-p pattern log) "~a" pattern))))
  ;; and said where the count is shown
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "long") :text "a")))
    (unwind-protect
         (let ((filtering (tuatara.defaults::list-filtering-made buffer))
               (filter (tuatara.defaults::make-search-filter "b[\\s\\S]*c")))
           (setf (tuatara.defaults::list-filtering-lines filtering) t
                 (tuatara.defaults::list-filtering-shown filtering) t
                 (tuatara.defaults::list-filtering-shown-count filtering) 0
                 (tuatara.defaults::list-filtering-nouns filtering) "records"
                 (tuatara.defaults::list-filtering-filters filtering) (list filter))
           (is string= "Filtered by b[\\s\\S]*c: 0 of 1 records" (tuatara.defaults::filter-count-words filtering 1))
           (setf (tuatara.defaults::search-filter-short filter) t)
           (is string= "Filtered by b[\\s\\S]*c: 0 of 1 records; a match may be longer than the 1.0 MiB looked through"
               (tuatara.defaults::filter-count-words filtering 1)))
      (tuatara.buffer:kill-buffer buffer)))
  (is string= "8 left out; a match may be longer than the 1.0 MiB looked through"
      (tuatara.defaults::found-lines-note 3 2000 0 nil '(4 1 1 0 2) t))
  (is string= "A match may be longer than the 1.0 MiB looked through"
      (tuatara.defaults::found-lines-cut 3 2000 t 0 '(0 0 0 0 0) t)))

;; Nothing is deleted when a match may have been missed, and that is said: at once, in the background, and in the
;; commands for records.
(define-test (search-filters nothing-deleted-when-cut-short)
  (looking-less-far (20000)
    (let ((text (long-match-text)) (pattern (key-string *long-match-pattern*))
          (said "Nothing deleted: a match may be longer than the 19.5 KiB looked through"))
      (dolist (threshold '(33554432 0))
        (let ((tuatara.defaults::*rewrite-threshold* threshold))
          (dolist (command '("keep-lines" "flush-lines"))
            (multiple-value-bind (f editor)
                (run-keys-in-turns (list (format nil "C-x h M-x ~a RET ~a RET" (key-string command) pattern) "")
                                   :text text :width 120)
              (is string= text (session-text editor) "~a, threshold ~d" command threshold)
              (true (screen-showing f said) "~a, threshold ~d" command threshold)
              ;; no time beside it, which would read as how long was looked
              (false (screen-showing f (format nil "~a in " said)) "~a, threshold ~d" command threshold)))
          (dolist (key '("k" "d"))
            (with-records (f buffer path) ((list (format nil "C-x / ~a RET ~a RET" key pattern)
                                                 #'wait-for-running-jobs :tick)
                                           :text text :type "log")
              (is string= text (tuatara.buffer:buffer-string buffer) "C-x / ~a, threshold ~d" key threshold)
              (true (screen-showing f said) "C-x / ~a, threshold ~d" key threshold))))))
    ;; a pattern whose matches are all looked for deletes as ever
    (is string= (format nil "head~%START~%line 77 END~%tail~%")
        (session-text (nth-value 1 (run-keys-in-turns (list "C-x h M-x f l u s h - l i n e s RET w o r d s RET" "")
                                                      :text (long-match-text)))))))

;; What was deleted is counted without what stays as it was edited meanwhile; of records over several lines the lines
;; are counted then, as a record may have gone in part.
(define-test (search-filters deleted-counted-without-what-was-edited)
  (let ((tuatara.defaults::*rewrite-threshold* 0) (tuatara.defaults::*sort-wait* 0)
        (tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
    (flet ((edit () (let ((b (tuatara.command:current-buffer)))
                      (tuatara.buffer:buffer-insert b (search "two" (tuatara.buffer:buffer-string b)) "x"))))
      (multiple-value-bind (f editor)
          (run-keys (list "C-x h M-x f l u s h - l i n e s RET f o o RET" #'edit #'wait-for-running-jobs :tick :tick)
                    :text (format nil "foo one~%foo two~%bar~%foo three~%") :width 120)
        (is string= (format nil "foo xtwo~%bar~%") (session-text editor))
        (true (screen-showing f "Deleted 2 matching lines in "))
        (true (screen-showing f "; 1 kept as you edited them")))
      (with-records (f buffer path) ((list "C-x / d 1 RET f o o RET" #'edit #'wait-for-running-jobs :tick :tick)
                                     :text (format nil "name,n~%foo,\"a~%b\"~%foo,two~%bar,1~%") :type "csv")
        (is string= (format nil "name,n~%foo,xtwo~%bar,1~%") (tuatara.buffer:buffer-string buffer))
        (true (screen-showing f "Deleted 2 matching lines in "))))))

;; A record of several lines edited while a job deletes records stays whole, with those the edit joined to it, and the
;; others go; where an edit leaves a quoted field open to the end, all from there on stays, which is said.
(defun deleted-while-edited (text edit &optional (keys "C-x / d 1 RET f o o RET"))
  "TEXT, a CSV, after KEYS begin a job over it and EDIT, a function of the buffer,
runs before the job has done its work; then the last row of the screen, and the
text once the edit, then the deletion too, are undone."
  (let ((edited nil))
    (let ((tuatara.defaults::*rewrite-threshold* 0) (tuatara.defaults::*sort-wait* 0)
          (tuatara.defaults::*rewrite-piece-hook* (lambda () (loop until edited do (sleep 0.001)))))
      (with-records (f buffer path) ((list keys (lambda ()
                                                  (funcall edit (tuatara.command:current-buffer))
                                                  (setf edited t))
                                           #'wait-for-running-jobs :tick :tick)
                                     :text text :type "csv")
        (let ((left (tuatara.buffer:buffer-string buffer)) (height (length (tuatara.frontend.fake:fake-screen f))))
          (tuatara.buffer:buffer-undo buffer)
          (tuatara.buffer:buffer-undo buffer)
          (values left (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f (1- height)))
                  (tuatara.buffer:buffer-string buffer)))))))

(define-test (search-filters edited-records-kept-whole)
  (let ((text (format nil "n,v~%foo,\"a~%b\"~%foo,\"c~%d\"~%bar,1~%foo,e~%foo,\"f~%g\"~%bar,2~%")))
    (flet ((put (before string) (lambda (b) (tuatara.buffer:buffer-insert b (search before text) string)))
           (take (from length)
             (lambda (b) (tuatara.buffer:buffer-delete b (search from text) (+ (search from text) length)))))
      (loop for (name edit left said) in
            (list (list "its last line" (put "d\"" "xx") "foo,\"c~%xxd\"~%bar,1~%bar,2~%"
                        "Deleted 5 matching lines in ")
                  (list "its first line" (put "foo,\"c" "x") "xfoo,\"c~%d\"~%bar,1~%bar,2~%"
                        "Deleted 5 matching lines in ")
                  (list "shorter" (take "c" 1) "foo,\"~%d\"~%bar,1~%bar,2~%" "Deleted 5 matching lines in ")
                  (list "a line more" (put "d\"" (format nil "x~%")) "foo,\"c~%x~%d\"~%bar,1~%bar,2~%"
                        "Deleted 5 matching lines in ")
                  (list "joined with the next" (take (format nil "~%bar,1") 1) "foo,\"c~%d\"bar,1~%bar,2~%"
                        "Deleted 5 matching lines in ")
                  (list "its two lines joined" (take (format nil "~%d") 1) "foo,\"cd\"~%bar,1~%bar,2~%"
                        "Deleted 5 matching lines in ")
                  ;; the field goes on to the next quotation mark, which begins the last record's
                  (list "its closing mark gone" (take (format nil "\"~%bar,1") 1)
                        "foo,\"c~%d~%bar,1~%foo,e~%foo,\"f~%g\"~%bar,2~%" "Deleted 2 matching lines in ")
                  (list "open to the end" (take (format nil "\"~%bar,2") 1) "bar,1~%foo,\"f~%g~%bar,2~%"
                        "From line 3 on nothing changed, a quoted field is open there. Deleted 5 matching lines in ")
                  (list "a record before it" (put (format nil "foo,\"c") (format nil "new,1~%")) "new,1~%bar,1~%bar,2~%"
                        "Deleted 4 matching records in ")
                  (list "another" (put "bar,1" "x") "xbar,1~%bar,2~%" "Deleted 4 matching records in "))
            do (multiple-value-bind (now words undone) (deleted-while-edited text edit)
                   (is string= (format nil "n,v~%~?" left '()) now "~a" name)
                   (true (search said words) "~a: ~a" name words)
                   (is string= text undone "~a undone" name))))))

(define-test (search-filters edited-last-record-and-text-typed-after-it)
  ;; the last record, with no line break after it, made shorter than all before it, then a quotation mark typed at the
  ;; very end and taken back: the job's result is still taken in
  (multiple-value-bind (left words)
      (deleted-while-edited (format nil "n~%,\"foo\"~%a,\"zzzzzzzzzzzzzzzz\"")
                            (lambda (b)
                              (tuatara.buffer:buffer-delete b 4 (- (tuatara.buffer:buffer-size b) 2))
                              (let ((end (tuatara.buffer:buffer-size b)))
                                (tuatara.buffer:buffer-insert b end "\"")
                                (tuatara.buffer:buffer-delete b end (1+ end))))
                            "C-x / d 2 RET f o o RET")
    (is string= (format nil "n~%,\"z\"") left)
    (true (search "Deleted " words) "~a" words)))

(define-test (search-filters records-after-an-open-quote-counted)
  ;; a quote never closed within what is read for a record: that record is its first line, and each line after it is one
  (let* ((lines 60000)
         (rope (tuatara.text:string->rope
                (format nil "b,\"open~%~{~a~%~}" (loop for i from 1 to lines
                                                      collect (format nil "~:[plain~;kiwi~],0123456789012"
                                                                      (zerop (mod i 60)))))))
         (ends (tuatara.defaults::csv-record-ends 44)) (memo (tuatara.defaults::make-record-memo)) (records 0)
         (kiwis 0))
    (loop with at = 0
          for after = (min (tuatara.text:rope-octet-length rope) (1+ (tuatara.text:rope-line-end rope at)))
          while (< at (tuatara.text:rope-octet-length rope))
          do (when (= 107 (tuatara.text:rope-octet rope at))
               (incf kiwis)
               (when (= at (tuatara.defaults::line-record memo rope at after ends)) (incf records)))
             (setf at after))
    (is = 1000 kiwis)
    (is = kiwis records)))

(define-test (search-filters edited-records-never-broken)
  ;; whatever is typed or deleted meanwhile, what is left is whole records of the text as edited, in order, and each of
  ;; those gone is one the pattern matches, as many as is said
  (let ((state 7))
    (flet ((pick (n) (setf state (mod (+ (* state 1103515245) 12345) 2147483648)) (mod (ash state -8) n)))
      (flet ((records (text)
               (let ((rope (tuatara.text:string->rope text)) (ends (tuatara.defaults::csv-record-ends 44)))
                 (loop with at = 0 while (< at (length text))
                       collect (let ((after (nth-value 1 (funcall ends rope at))))
                                 (prog1 (subseq text at after) (setf at after)))))))
        (dotimes (round 60)
          (let* ((text (format nil "n,v~%~{~a~%~}"
                               (loop repeat 12 collect (format nil "~:[bar~;foo~],~[~d~;\"~d~%y\"~;\"~d~%,~%z\"~]"
                                                               (plusp (pick 3)) (pick 3) (pick 100)))))
                 (now nil))
            (multiple-value-bind (left words)
                (deleted-while-edited
                 text
                 (lambda (b)
                   (dotimes (i (1+ (pick 3)))
                     (let* ((size (tuatara.buffer:buffer-size b)) (at (+ 4 (pick (- size 4)))))
                       (if (zerop (pick 2))
                           (tuatara.buffer:buffer-delete b at (min size (+ at 1 (pick 4))))
                           (tuatara.buffer:buffer-insert b at (aref #("x" "\"" "," "
" "\",\"") (pick 5))))))
                   (setf now (tuatara.buffer:buffer-string b))))
              (let ((rest (records left)) (gone 0) (whole 0) (wrong '()))
                (dolist (record (records now))
                  (cond ((equal record (first rest)) (pop rest))
                        ((eql 0 (search "foo," record)) (incf whole) (incf gone (count #\Newline record)))
                        (t (push record wrong))))
                (true (and (null rest) (null wrong)) "round ~d: ~s left of ~s" round left now)
                (true (or (search (format nil "Deleted ~d matching line" gone) words)
                          (search (format nil "Deleted ~d matching record" whole) words))
                      "round ~d: ~d gone, ~a" round gone words)))))))))

(define-test (search-filters record-taken-whole-by-one-line-selected)
  ;; keep-lines and flush-lines with one line of a record selected keep or delete the record, not that line of it
  (let ((text (format nil "n,v~%bar,1~%foo,\"a~%b~%c\"~%foo,e~%")))
    (dolist (threshold '(33554432 0))
      (dolist (part '("foo,\"a" "b~%" "c\""))
        (let ((tuatara.defaults::*rewrite-threshold* threshold) (at (search (format nil part) text)))
          (with-records (f buffer path) ((list (lambda ()
                                                 (let ((b (tuatara.command:current-buffer)))
                                                   (setf (tuatara.buffer:buffer-mark b) at
                                                         (tuatara.buffer:buffer-point b) (1+ at)
                                                         (tuatara.buffer:buffer-mark-active-p b) t)))
                                               "M-x f l u s h - l i n e s RET 1 RET f o o RET"
                                               #'wait-for-running-jobs :tick)
                                         :text text :type "csv")
            (is string= (format nil "n,v~%bar,1~%foo,e~%") (tuatara.buffer:buffer-string buffer)
                "~a, threshold ~d" part threshold)
            (true (screen-showing f "Deleted 1 matching line"))))))))

;; A pattern whose lookahead may read the whole text at each place is never tried on all of it on the editor's thread:
;; its job begins at once, and what it matches in sight is looked for as long as a frame may take.
(define-test (search-filters far-lookahead-in-the-background)
  (loop for (pattern far) in '(("kiwi(?=[\\s\\S]*tui)" t) ("kiwi" nil))
        do (let ((here 0) (looks '()))
             (sb-int:encapsulate 'tuatara.defaults::work-out-now 'counted
                                 (lambda (function buffer filtering filter &rest arguments)
                                   ;; not those typed on the way to PATTERN
                                   (when (eq far (tuatara.defaults::matcher-looks-far-p
                                                  (tuatara.defaults::search-filter-matcher filter)))
                                     (incf here))
                                   (apply function buffer filtering filter arguments)))
             (sb-int:encapsulate 'tuatara.defaults::lines-on-screen 'noted
                                 (lambda (function &rest arguments)
                                   (push tuatara.syntax:*look-at-once* looks)
                                   (apply function arguments)))
             (unwind-protect
                  (with-records (f buffer path) ((list (format nil "C-x / s ~a RET" (key-string pattern))
                                                       #'wait-for-filter-jobs :tick #'wait-for-filter-jobs :tick)
                                                 :text (format nil "kiwi 1~%kiwi 2~%tui~%kiwi 3~%") :type "log")
                    (is equal (if far '("kiwi 1" "kiwi 2") '("kiwi 1" "kiwi 2" "kiwi 3")) (records-shown buffer))
                    (is eq far (zerop here) "~a tried ~d times at once" pattern here)
                    (true (every (lambda (look) (< look tuatara.syntax:*look-at-once*)) looks)))
               (sb-int:unencapsulate 'tuatara.defaults::work-out-now 'counted)
               (sb-int:unencapsulate 'tuatara.defaults::lines-on-screen 'noted)))))

;; In brackets a carriage return is a character of its own, as in a search: a value of two lines ending in one and a
;; newline has eight.
(define-test (search-filters carriage-return-counted-in-brackets)
  (let ((text (format nil "n,v~c~%1,\"abc~c~%def\"~c~%2,zz~c~%" #\Return #\Return #\Return #\Return)))
    (loop for (pattern left) in '(("[^q]{8}" 1) ("[^q]{9}" 0) ("abc\\ndef" 1) ("c[^q]{2}d" 1))
          do (with-records (f buffer path) ((list (format nil "C-x / k 2 RET ~a RET" (key-string pattern))
                                                  #'wait-for-running-jobs :tick)
                                            :text text :type "csv")
               (is = left (if (search "abc" (subseq (tuatara.buffer:buffer-string buffer) 5)) 1 0)
                   "~a" pattern)))))

;; A pattern too deep for the text is said with the same words whether the lines are done at once or in the background.
(define-test (search-filters too-deep-lines-same-words)
  (let ((text (format nil "~{~a~%~}~ac~%" (loop repeat 300 collect "aaac")
                      (make-string 600000 :initial-element #\a))))
    (dolist (threshold '(33554432 0))
      (let ((tuatara.defaults::*rewrite-threshold* threshold))
        (loop for (keys words) in '(("C-x h M-x k e e p - l i n e s RET ~a RET" "Could not change the lines: ")
                                    ("C-x h M-x f l u s h - l i n e s RET ~a RET" "Could not change the lines: ")
                                    ("C-x h M-x r e p l a c e - r e g e x p RET ~a / X RET" "Could not replace: "))
              do (multiple-value-bind (f editor)
                     (run-keys-in-turns (list (format nil keys (key-string "(?:aa?)+c")) "") :text text)
                   (is string= text (session-text editor) "~a, threshold ~d" keys threshold)
                   (true (screen-showing f (format nil "~athe pattern is too deep for this text" words))
                         "~a, threshold ~d" keys threshold)))))))

;; A filter whose pattern is too deep for the text is said to be so and taken away, and nothing an older one left is
;; shown as what it leaves; the one before it stays.
(define-test (search-filters too-deep-taken-away)
  (let ((text (with-output-to-string (o)
                (format o "a~%START~%")
                (dotimes (i 20000) (format o "ERROR ~7,'0d something wrong~%" i))
                (format o "END~%b~%START~%ERROR 1~%END~%")))
        (typed (key-string "START\\n(?:ERROR.*\\n)+END")) (asked '()))
    (flet ((asking (f)
             (declare (ignore f))
             (push (tuatara.command:editor-minibuffer-prompt tuatara.command:*editor*) asked)))
      ;; kept
      (with-records (f buffer path) ((list (format nil "C-x / s ~a RET" typed) #'wait-for-filter-jobs :tick)
                                     :text text :type "log")
        (true (tuatara.frontend.fake:fake-frame-showing f "the pattern is too deep for this text"))
        (false (screen-showing f "of 20,007"))
        (false (filter-strings buffer))
        (is = 20007 (length (records-shown buffer))))
      ;; after one that leaves less
      (with-records (f buffer path) ((list "C-x / s E R R O R | S T A R T | E N D RET" #'wait-for-filter-jobs :tick
                                           (format nil "C-x / s ~a RET" typed) #'wait-for-filter-jobs :tick)
                                     :text text :type "log")
        (true (tuatara.frontend.fake:fake-frame-showing f "the pattern is too deep for this text"))
        (is equal '("ERROR|START|END") (filter-strings buffer))
        (is = 20005 (length (records-shown buffer))))
      ;; while it is typed, the question says so
      (with-records (f buffer path) ((list (format nil "C-x / s ~a" typed) #'wait-for-filter-jobs :tick
                                           #'wait-for-filter-jobs :tick (lambda () (asking nil)) "C-g")
                                     :text text :type "log")
        (true (search "[the pattern is too deep for this text]" (first asked)) "~s" (first asked))
        (is = 20007 (length (records-shown buffer)))))))

;; A filter on a column looks at the whole cell, which the list shows cut: a change past the cut counts too.
(define-test (search-filters column-changed-past-its-cut)
  (flet ((name (end) (format nil "~a-~a" (make-string 90 :initial-element #\n) end)))
    (let ((one (tuatara.buffer:make-buffer (name "alpha") :text "1")) (counts '()))
      (flet ((count-shown ()
               (push (tuatara.defaults::list-filtering-shown-count
                      (tuatara.defaults::list-filtering (tuatara.buffer:find-buffer "*Buffers*")))
                     counts)))
        (unwind-protect
             (run-keys (list (format nil "M-x ~a RET" (key-string "buffer-manager"))
                             (lambda ()
                               (let ((list (tuatara.buffer:find-buffer "*Buffers*")))
                                 (tuatara.command:with-buffer-current (list)
                                   (tuatara.defaults::keep-new-filter
                                    list (tuatara.defaults::make-search-filter "alpha" :where (list :column 2 list))))))
                             :tick #'count-shown
                             (lambda () (setf (tuatara.buffer:buffer-name one) (name "gamma")))
                             "r" :tick #'count-shown)
                       :text "x" :width 200)
          (tuatara.buffer:kill-buffer one)))
      (is equal '(1 0) (reverse counts)))))

;; A list drawn again whose entries are those it had but whose lines say something else: what the filters left is
;; worked out again, on the editor's thread and in the background, where a mark alone changes nothing.
(define-test (search-filters list-drawn-again-with-other-lines)
  (flet ((source (lines entries)
           (tuatara.defaults::make-list-source (format nil "~{~a~%~}" lines) nil nil (coerce entries 'simple-vector)
                                               0)))
    (dolist (at-once '(20000 0))
      (loop for (lines . wanted) in '((("  alpha 1" "  beta 2" "  gamma 3" "  more g") . #*1000)
                                      (("> alpha 1" " Dbeta 2" "  gamma 3" "  more g") . #*1000)
                                      (("  gamma 1" "  alphabet 2" "  gamma 3" "  more g") . #*0100)
                                      (("  alpha 1" "  beta 2" "  gamma 3" "  alpha g") . #*1011))
            do (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "other lines")))
                      (filtering (tuatara.defaults::list-filtering-made buffer))
                      (entries '(:one :two :three :three))
                      (old (source '("  alpha 1" "  beta 2" "  gamma 3" "  more g") entries))
                      (new (source lines entries))
                      (filter (tuatara.defaults::make-search-filter "alpha")))
                 (setf (tuatara.defaults::list-filtering-filters filtering) (list filter)
                       (tuatara.defaults::list-filtering-source filtering) old)
                 (multiple-value-call #'tuatara.defaults::keep-worked-out filter old
                   (tuatara.defaults::work-out-filter filtering filter old nil))
                 (let ((from (tuatara.defaults::filters-held-for filtering old)))
                   (setf (tuatara.defaults::list-filtering-source filtering) new)
                   (unwind-protect
                        (let ((carried (tuatara.defaults::carried-filters filtering old new (cdr from)))
                              (tuatara.defaults::*filters-carried-at-once* at-once))
                          (is eq (equal wanted #*1000) (and carried t) "~s carried over" lines)
                          (tuatara.defaults::work-out-filters buffer filtering from)
                          (loop repeat 200 while (tuatara.defaults::list-filtering-job filtering) do (sleep 0.01))
                          (is equal wanted (tuatara.defaults::search-filter-kept filter) "~s" lines))
                     (tuatara.defaults::stop-filtering-job filtering)
                     (tuatara.buffer:kill-buffer buffer))))))))

;; A list drawn again, a mark on a line making the pattern go too deep there: it is drawn, the filter saying why.
(define-test (search-filters list-drawn-again-too-deep)
  (flet ((source (mark)
           (let ((lines (list (format nil "~a ~ac" mark (make-string 600000 :initial-element #\a)) "  beta")))
             (tuatara.defaults::make-list-source (format nil "~{~a~%~}" lines) nil nil (vector :one :two) 0))))
    (dolist (at-once '(20000 0))
      (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "too deep again")))
             (filtering (tuatara.defaults::list-filtering-made buffer))
             (old (source " ")) (new (source ">"))
             (filter (tuatara.defaults::make-search-filter ">.(?:aa?)+c|beta"))
             (tuatara.defaults::*filters-carried-at-once* at-once))
        (setf (tuatara.defaults::list-filtering-filters filtering) (list filter)
              (tuatara.defaults::list-filtering-source filtering) old)
        (multiple-value-call #'tuatara.defaults::keep-worked-out filter old
          (tuatara.defaults::work-out-filter filtering filter old nil))
        (let ((from (tuatara.defaults::filters-held-for filtering old)))
          (setf (tuatara.defaults::list-filtering-source filtering) new)
          (unwind-protect
               (progn
                 (is eq :drawn (handler-case (progn (tuatara.defaults::work-out-filters buffer filtering from) :drawn)
                                 ((or error storage-condition) (why) why)))
                 (loop repeat 1000
                       while (tuatara.defaults::take-in-filter-jobs buffer)
                       do (sleep 0.01))
                 (is equal "the pattern is too deep for this text" (tuatara.defaults::filtering-problem buffer)))
            (tuatara.defaults::stop-filtering-job filtering)
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (search-filters csv-tsv-and-header-lock)
  ;; a TSV alike; the header kept at the top while filters hide the rest
  (with-records (f buffer path)
    ('("C-x / s k e a RET") :text (format nil "name	place~%kiwi	Akaroa~%kea	Arthur's Pass~%") :type "tsv")
(is equal '("name	place" "kea	Arthur's Pass") (records-shown buffer))
(true (screen-showing f "Filtered by kea: 1 of 2 records")))
  (with-records (f buffer path) ('("C-x / L C-x / s w e k a RET M->"))
    (is string= "name,place,count" (tuatara.frontend.fake:fake-screen-line f 0))
    (is equal '("name,place,count" "weka,Akaroa,1") (records-shown buffer))))

(define-modal-test (search-filters csv-edits)
  (let ((kiwi-line 1))
    (flet ((on-line (n) (lambda () (let ((b (tuatara.command:current-buffer)))
                                     (setf (tuatara.buffer:buffer-point b) (tuatara.buffer:buffer-goto-line b n))))))
      ;; a record shown edited stays shown though it no longer matches, until the filters are worked out again
      (with-records (f buffer path) ((list "C-x / s k i w i RET" (on-line kiwi-line) "d d"))
        (is equal '("name,place,count" "wi,Akaroa,3" "kiwi,Raglan,7") (records-shown buffer)))
      (with-records (f buffer path) ((list "C-x / s k i w i RET" (on-line kiwi-line) "d d C-x / s , RET"))
        (is equal '("name,place,count" "kiwi,Raglan,7") (records-shown buffer)))
      ;; a selection over hidden records: deleting it is refused, nothing changed
      (with-records (f buffer path) ((list "C-x / s k i w i RET"
                                           (lambda () (let ((b (tuatara.command:current-buffer)))
                                                        (setf (tuatara.buffer:buffer-mark b) 0
                                                              (tuatara.buffer:buffer-mark-active-p b) t
                                                              (tuatara.buffer:buffer-point b)
                                                              (tuatara.buffer:buffer-size b))))
                                           "C-w"))
        (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
        (true (tuatara.frontend.fake:fake-frame-showing f "That would change lines the search filters hide")))
      ;; so are keep-lines and a sort over them
      (with-records (f buffer path) ((list "C-x / s k i w i RET"
                                           (lambda () (let ((b (tuatara.command:current-buffer)))
                                                        (setf (tuatara.buffer:buffer-mark b) 0
                                                              (tuatara.buffer:buffer-mark-active-p b) t
                                                              (tuatara.buffer:buffer-point b)
                                                              (tuatara.buffer:buffer-size b))))
                                           "M-x k e e p - l i n e s RET RET a RET"))
        (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
        (true (tuatara.frontend.fake:fake-frame-showing f "That would change lines the search filters hide")))
      (with-records (f buffer path) ((list "C-x / s k i w i RET C-x h M-x s o r t - l i n e s RET"))
        (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
        (true (tuatara.frontend.fake:fake-frame-showing f "That would change lines the search filters hide")))
      ;; deleting the newline that joins a record shown to one hidden: refused
      (with-records (f buffer path) ((list "C-x / s k i w i RET" (on-line kiwi-line) "C-e C-d"))
        (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer)))
      ;; a record shown killed whole goes, the hidden ones stay; undo brings it back
      (with-records (f buffer path)
        ((list "C-x / s k i w i RET" (on-line kiwi-line) "M-x k i l l - w h o l e - l i n e RET"))
(is string= (remove-first-line *filter-test-records* 1) (tuatara.buffer:buffer-string buffer))
(is equal '("name,place,count" "kiwi,Raglan,7") (records-shown buffer)))
      (with-records (f buffer path)
        ((list "C-x / s k i w i RET" (on-line kiwi-line) "M-x k i l l - w h o l e - l i n e RET u" :tick))
(is string= *filter-test-records* (tuatara.buffer:buffer-string buffer))
(is equal '("name,place,count" "kiwi,Akaroa,3" "kiwi,Raglan,7") (records-shown buffer)))
      ;; point is kept on the records shown: down from the first kiwi goes to the second
      (with-records (f buffer path) ((list "C-x / s k i w i RET" (on-line kiwi-line) "j"))
        (is = (tuatara.buffer:buffer-goto-line buffer 4) (tuatara.buffer:buffer-point buffer))))))

;;; Taking text from records narrowed: only the records shown

(defparameter *filter-test-pairs*
  (format nil "name,n~%a1,x~%b2,y~%a3,x~%b4,y~%a5,x~%b6,y~%")
  "A CSV whose records alternate, those with x shown by the filter x, those
with y hidden between them and after the last.")

(defun line-start-of (n)
  "A step of keys putting point at the start of line N, from 0."
  (lambda () (let ((b (tuatara.command:current-buffer)))
               (setf (tuatara.buffer:buffer-point b) (tuatara.buffer:buffer-goto-line b n)))))

(defvar *seen-kill* nil
  "The kill first on the kill ring where a session's keys looked at it (SEE-KILL).")

(defun see-kill ()
  "A step of keys keeping the kill first on the kill ring in *SEEN-KILL*."
  (lambda () (setf *seen-kill* (first (tuatara.command:editor-kill-ring tuatara.command:*editor*)))))

(define-modal-test (search-filters copies-take-records-shown)
  (let ((shown (format nil "a1,x~%a3,x~%a5,x~%")))
    ;; V over three records shown, two hidden between: y copies the three alone, and says what it left out
    (with-records (f buffer path)
      ((list "C-x / s x RET" (line-start-of 1) "V j j y" (see-kill)) :text *filter-test-pairs*)
(is string= shown *seen-kill*)
(is string= *filter-test-pairs* (tuatara.buffer:buffer-string buffer))
(true (tuatara.frontend.fake:fake-frame-showing f "Copied, 2 lines hidden by the search filters left out")))
    ;; a region copied with M-w alike, from mid-record to mid-record
    (with-records (f buffer path) ((list "C-x / s x RET"
                                         (lambda () (let ((b (tuatara.command:current-buffer)))
                                                      (setf (tuatara.buffer:buffer-mark b)
                                                            (1+ (tuatara.buffer:buffer-goto-line b 1))
                                                            (tuatara.buffer:buffer-mark-active-p b) t
                                                            (tuatara.buffer:buffer-point b)
                                                            (+ 2 (tuatara.buffer:buffer-goto-line b 5)))))
                                         "M-w" (see-kill))
                                   :text *filter-test-pairs*)
      (is string= (format nil "1,x~%a3,x~%a5") *seen-kill*))
    ;; banking over hidden records banks those shown, and they are copied and pasted as lines
    (let ((banked nil))
      (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "V j j m l"
                                           (lambda () (setf banked (tuatara.defaults::banked-line-count (tuatara.command:current-buffer))))
                                           "y" (see-kill) "g g p")
                                     :text *filter-test-pairs*)
        (is = 3 banked)
        (true (tuatara.frontend.fake:fake-frame-showing f "Banked 3 lines (3 total), 2 lines hidden by the search filters left out"))
        (is string= shown *seen-kill*)
        (true (search shown (tuatara.buffer:buffer-string buffer)))))
    ;; deleting banked records takes the shown ones alone, the hidden ones kept
    (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "V j j m l d") :text *filter-test-pairs*)
      (is string= (format nil "name,n~%b2,y~%b4,y~%b6,y~%") (tuatara.buffer:buffer-string buffer)))
    ;; a rectangle over them: the rows of the hidden records left out, in the store and on the kill ring
    (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "m v j j l y") :text *filter-test-pairs*)
      (is equal '("a1" "a3" "a5") tuatara.defaults::*killed-rectangle*)
      (true (tuatara.frontend.fake:fake-frame-showing f "Copied a rectangle of 3 rows, 2 lines hidden by the search filters left out")))
    ;; cut, changed or written over, the rows of the hidden records are left as they are
    (let ((cut (format nil "name,n~%,x~%b2,y~%,x~%b4,y~%,x~%b6,y~%"))
          (changed (format nil "name,n~%Z,x~%b2,y~%Z,x~%b4,y~%Z,x~%b6,y~%")))
      (setf tuatara.defaults::*killed-rectangle* nil)
      (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "m v j j l d") :text *filter-test-pairs*)
        (is string= cut (tuatara.buffer:buffer-string buffer))
        (is equal '("a1" "a3" "a5") tuatara.defaults::*killed-rectangle*))
      (setf tuatara.defaults::*killed-rectangle* nil)
      (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "m v j j l c Z C-g C-g")
                                     :text *filter-test-pairs*)
        (is string= changed (tuatara.buffer:buffer-string buffer))
        (is equal '("a1" "a3" "a5") tuatara.defaults::*killed-rectangle*))
      (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "m v j j l C-x r t Z RET")
                                     :text *filter-test-pairs*)
        (is string= changed (tuatara.buffer:buffer-string buffer)))
      ;; cut in the background, the store holds the rows cut alone
      (setf tuatara.defaults::*killed-rectangle* nil)
      (let ((tuatara.defaults::*rewrite-threshold* 0))
        (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "m v j j l d"
                                             (lambda ()
                                               (loop repeat 200
                                                     while (tuatara.runtime:jobs-of (tuatara.command:current-buffer)
                                                                                    :running t)
                                                     do (sleep 0.02))))
                                       :text *filter-test-pairs*)
          (is string= cut (tuatara.buffer:buffer-string buffer))
          (is equal '("a1" "a3" "a5") (let ((kept tuatara.defaults::*killed-rectangle*))
                                        (if (tuatara.defaults::rectangle-source-p kept)
                                            (tuatara.defaults::source-texts kept)
                                            kept))))))
    (with-records (f buffer path)
      ((list "C-x / s x RET" (line-start-of 1) "m v j j l M-w" (see-kill)) :text *filter-test-pairs*)
(is string= (format nil "a1~%a3~%a5") *seen-kill*))
    ;; counting words counts the records shown
    (with-records (f buffer path) ((list "C-x / s x RET M-x c o u n t - w o r d s RET") :text *filter-test-pairs*)
      (true (tuatara.frontend.fake:fake-frame-showing f "Buffer has 4 lines"))
      (true (message-says f "3 lines hidden by the search filters left out")))
    ;; with no filter, everything between is copied, and nothing said of it
    (with-records (f buffer path) ((list (line-start-of 1) "V j j y" (see-kill)) :text *filter-test-pairs*)
      (is string= (format nil "a1,x~%b2,y~%a3,x~%") *seen-kill*)
      (false (tuatara.frontend.fake:fake-frame-showing f "left out")))))

(define-test (search-filters rectangle-past-cursors-limit-leaves-hidden-rows)
  ;; c on a rectangle taller than the cursors may be stores and empties the rows shown alone, those out of sight
  ;; in the background too
  (let ((tuatara-user:*cursors-limit* 2)
        (tuatara-user:*split-limit-ask* nil))
    (setf tuatara.defaults::*killed-rectangle* nil)
    (with-records (f buffer path) ((list "C-x / s x RET" (line-start-of 1) "m v j j l c Z C-g C-g"
                                         (lambda ()
                                           (tuatara.runtime:wait-until
                                            (lambda () (null (tuatara.runtime:jobs-of (tuatara.command:current-buffer)
                                                                                      :running t)))
                                            4)))
                                   :text *filter-test-pairs*)
      (is string= (format nil "name,n~%Z,x~%b2,y~%Z,x~%b4,y~%Z,x~%b6,y~%") (tuatara.buffer:buffer-string buffer))
      (is equal '("a1" "a3" "a5") (let ((kept tuatara.defaults::*killed-rectangle*))
                                    (if (tuatara.defaults::rectangle-source-p kept)
                                        (tuatara.defaults::source-texts kept)
                                        kept))))))

(define-modal-test (search-filters copies-take-folds-whole)
  ;; a folded Org subtree is copied whole: folds are not search filters
  (let ((tuatara-user:*org-startup-indented* nil) (*seen-kill* nil))
    (run-keys (list "M-x o r g - m o d e RET S-TAB V y" (see-kill))
              :text (format nil "* One~%body one~%* Two~%body two~%"))
    (is string= (format nil "* One~%body one~%") *seen-kill*)))

(defun remove-first-line (text n)
  "TEXT without its line N, from 0."
  (format nil "~{~a~%~}" (let ((lines (butlast (uiop:split-string text :separator '(#\Newline)))))
                           (append (subseq lines 0 n) (nthcdr (1+ n) lines)))))

(define-modal-test (search-filters csv-save-and-revert)
  ;; saving writes the whole file, with the edit made to a record shown
  (with-records (f buffer path) ((list "C-x / s k i w i RET"
                                       (lambda () (let ((b (tuatara.command:current-buffer)))
                                                    (setf (tuatara.buffer:buffer-point b)
                                                          (tuatara.buffer:buffer-goto-line b 4))))
                                       "i X C-g C-x C-s" :tick))
    (is string=
        (cl-ppcre:regex-replace "kiwi,Raglan" *filter-test-records* "Xkiwi,Raglan")
        (uiop:read-file-string path))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "Xkiwi,Raglan,7") (records-shown buffer)))
  ;; read again after the file changed on disk: the filters worked out again for what it holds now
  (with-records (f buffer path) ((list "C-x / s k i w i RET"
                                       (lambda ()
                                         (sleep 0.01)
                                         (with-open-file (o (tuatara.buffer:buffer-file (tuatara.command:current-buffer))
                                                            :direction :output :if-exists :supersede)
                                           (write-string (cl-ppcre:regex-replace "tui,Raglan" *filter-test-records* "kiwi,Ohope") o)))
                                       "M-x r e v e r t - b u f f e r RET" :tick))
    (is equal '("name,place,count" "kiwi,Akaroa,3" "kiwi,Ohope,5" "kiwi,Raglan,7") (records-shown buffer))))

(defun many-records (n)
  "A CSV of N records under a header, every third a kiwi."
  (with-output-to-string (out)
    (format out "name,number~%")
    (dotimes (i n) (format out "~:[weka~;kiwi~],~d~%" (zerop (mod i 3)) i))))

(define-test (search-filters csv-in-background)
  ;; a large file: the window's lines matched at once, the rest in the background, counted once done
  (let* ((release (list nil))
         (tuatara.defaults::*search-filter-quick-characters* 100)
         (tuatara.defaults::*filter-piece* 300)
         (tuatara.defaults::*rewrite-piece-hook*
           (lambda () (loop repeat 1000 until (car release) do (sleep 0.01))))
         (partial nil) (counting nil) (first-job nil) (second-job nil))
    (unwind-protect
         (with-records (f buffer path)
             ((list "C-x / s k i"
                    (lambda () (setf first-job (tuatara.defaults::list-filtering-job
                                                (tuatara.defaults::list-filtering (tuatara.command:current-buffer)))))
                    "w i"
                    (lambda ()
                      (let ((b (tuatara.command:current-buffer)))
                        (setf partial (records-shown b)
                              second-job (tuatara.defaults::list-filtering-job (tuatara.defaults::list-filtering b)))))
                    "RET"
                    (lambda () (setf counting (tuatara.defaults::filtered-counts (tuatara.command:current-buffer))))
                    (lambda () (setf (car release) t) (wait-for-filter-jobs))
                    :tick)
              :text (many-records 300) :height 12)
           ;; before the job ended: the window's worth from the top, a header and kiwis only
           (true (< 1 (length partial) 20))
           (true (every (lambda (line) (or (search "kiwi" line) (search "name" line))) partial))
           (true (tuatara.frontend.fake:fake-frame-showing f "Filtered by kiwi: … records (counting)"))
           (true (processing-shown f))
           ;; the next key stopped the first job and started another
           (true first-job)
           (true second-job)
           (false (eq first-job second-job))
           (true (car (tuatara.runtime:job-cancel first-job)))
           ;; done: every kiwi, counted
           (true counting)
           (is = 101 (length (records-shown buffer)))
           (true (screen-showing f "Filtered by kiwi: 100 of 300 records")))
      (setf (car release) t)
      (wait-for-filter-jobs))))

(define-test (search-filters csv-after-typing-pauses)
  ;; a file too large to filter at each key: the window's lines at each key, the job only once typing
  ;; pauses, or at once on RET
  (let ((tuatara.defaults::*search-filter-quick-characters* 100)
        (tuatara.defaults::*count-at-once-seconds* 0)
        (tuatara.defaults::*count-at-once-least* 0)
        (tuatara.defaults::*typing-pause* 1000)
        (job :unset) (due nil) (partial nil))
    (with-records (f buffer path)
        ((list "C-x / s k i w i"
               (lambda ()
                 (let* ((b (tuatara.command:current-buffer)) (filtering (tuatara.defaults::list-filtering b)))
                   (setf job (tuatara.defaults::list-filtering-job filtering)
                         due (tuatara.defaults::list-filtering-due filtering)
                         partial (records-shown b))))
               "RET" #'wait-for-filter-jobs :tick)
         :text (many-records 300) :height 12)
      (false job)
      (true due)
      (true (< 1 (length partial) 20))
      (true (every (lambda (line) (or (search "kiwi" line) (search "name" line))) partial))
      (is = 101 (length (records-shown buffer)))
      (true (screen-showing f "Filtered by kiwi: 100 of 300 records")))))

(defun record-line-end-reads (thunk)
  "Call THUNK, a function of none, and give two values: the farthest octet the
editor's thread started a search for a line end from while it ran, and how
many searches it made."
  (let ((editor sb-thread:*current-thread*) (farthest 0) (calls 0))
    (sb-int:encapsulate 'tuatara.text:rope-find-line-end 'farthest
                        (lambda (function rope &rest arguments)
                          (when (eq sb-thread:*current-thread* editor)
                            (incf calls)
                            (setf farthest (max farthest (or (getf arguments :start) 0))))
                          (apply function rope arguments)))
    (unwind-protect (funcall thunk)
      (sb-int:unencapsulate 'tuatara.text:rope-find-line-end 'farthest))
    (values farthest calls)))

(define-test (search-filters csv-key-reads-only-the-window)
  ;; at each key of a filter of a large file the editor matches the lines from the window's top
  ;; on, and cuts the text into pieces only as far as it reads: never to the end of the file,
  ;; which on a file of gigabytes not in memory held each key for seconds
  (let ((tuatara.defaults::*search-filter-quick-characters* 100)
        (tuatara.defaults::*count-at-once-seconds* 0)
        (tuatara.defaults::*count-at-once-least* 0)
        (tuatara.defaults::*typing-pause* 1000)
        (partial nil) (farthest nil))
    (setf farthest
          (record-line-end-reads
           (lambda ()
             (with-records (f buffer path)
                 ((list "C-x / s k i w i" (lambda () (setf partial (records-shown (tuatara.command:current-buffer))))
                        "C-g")
                  :text (many-records 400000) :height 12)
               (true (< 1 (length partial) 20))
               (true (every (lambda (line) (or (search "kiwi" line) (search "name" line))) partial))))))
    (true (< farthest (* 2 1024 1024)) "the editor read to octet ~:d of the file at a key" farthest)))

;; Finding where the records of a CSV start reads no field up to the first quote, and for the first lines filters leave
;; little beside what is looked at, wherever in the file.
(define-test (search-filters first-records-read-little)
  (let* ((quoted (with-output-to-string (o)
                   (dotimes (i 200000) (format o "~d,\"a~:[ ~;~%~]b\",kiwi~%" i (zerop (mod i 5))))))
         (ends (tuatara.defaults::csv-record-ends 44))
         (filters (mapcar #'tuatara.defaults::make-search-filter '("kiwi" "a"))))
    (loop for (text most) in (list (list (many-records 200000) 0) (list quoted 400000))
          do (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope)) (read 0)
                    (from (tuatara.defaults::record-cut rope (tuatara.text:rope-line-start rope (floor size 2)) ends)))
               (sb-int:encapsulate 'tuatara.defaults::record-starts-between 'read
                                   (lambda (function rope anchor line-start &rest arguments)
                                     (incf read (- line-start anchor))
                                     (apply function rope anchor line-start arguments)))
               (unwind-protect
                    (tuatara.defaults::lines-matching filters rope (runs-of (list (list from size))) nil
                                                      :ends (tuatara.defaults::record-ends-from ends from) :most 12)
                 (sb-int:unencapsulate 'tuatara.defaults::record-starts-between 'read))
               (true (<= read most) "~:d octets read for the starts of records" read)))))

(define-test (search-filters text-key-reads-only-the-window)
  ;; the same in a file of plain lines, not of records
  (let ((tuatara.defaults::*search-filter-quick-characters* 100)
        (tuatara.defaults::*count-at-once-seconds* 0)
        (tuatara.defaults::*count-at-once-least* 0)
        (tuatara.defaults::*typing-pause* 1000)
        (partial nil) (farthest nil))
    (setf farthest
          (record-line-end-reads
           (lambda ()
             (with-records (f buffer path)
                 ((list "C-x / s k i w i" (lambda () (setf partial (records-shown (tuatara.command:current-buffer))))
                        "C-g")
                  :text (many-records 400000) :type "log" :height 12)
               (true (< 1 (length partial) 20))
               (true (every (lambda (line) (or (search "kiwi" line) (search "name" line))) partial))))))
    (true (< farthest (* 2 1024 1024)) "the editor read to octet ~:d of the file at a key" farthest)))

(define-test (search-filters narrowing-key-reads-only-the-runs)
  ;; a second filter, typed after a first that left a few lines of a large file, is matched at
  ;; each key on the editor's thread over those lines alone, with the first filter's runs given
  (let ((tuatara.defaults::*search-filter-quick-characters* 1000)
        (tuatara.defaults::*count-at-once-seconds* 0)
        (tuatara.defaults::*count-at-once-least* 0)
        (tuatara.defaults::*typing-pause* 1000)
        (editor sb-thread:*current-thread*)
        (narrowed 0) (partial nil) (farthest nil)
        (text (format nil "name,number~%~{~a~%~}~a"
                      (loop for i below 30 collect (format nil "kiwi,~d" i))
                      (with-output-to-string (o) (dotimes (i 400000) (format o "weka,~d~%" i))))))
    (sb-int:encapsulate 'tuatara.defaults::lines-matching 'narrowing
                        (lambda (function filters rope ranges &rest arguments)
                          (when (and (eq sb-thread:*current-thread* editor)
                                     (< (tuatara.defaults::runs-octets ranges) 1000))
                            (incf narrowed))
                          (apply function filters rope ranges arguments)))
    (unwind-protect
         (setf farthest
               (record-line-end-reads
                (lambda ()
                  (with-records (f buffer path)
                      ((list "C-x / s k i w i RET" #'wait-for-filter-jobs :tick
                             "C-x / s 1" (lambda () (setf partial (records-shown (tuatara.command:current-buffer))))
                             "RET")
                       :text text :height 12)
                    (true (< 1 (length partial) 20))
                    (true (every (lambda (line) (or (search "kiwi" line) (search "name" line))) partial))
                    (true (every (lambda (line) (or (search "name" line) (find #\1 line))) partial))))))
      (sb-int:unencapsulate 'tuatara.defaults::lines-matching 'narrowing))
    (true (plusp narrowed) "no key matched the lines the first filter left")
    (true (< farthest (* 2 1024 1024)) "the editor read to octet ~:d of the file at a key" farthest)))

(define-test (search-filters stop-while-cutting-into-pieces)
  ;; a job stopped while its file is being cut into pieces for the workers ends there: the cutting
  ;; stops at the first piece, not after the whole text, and nothing is found
  (let* ((rope (tuatara.text:string->rope (many-records 400000)))
         (filter (tuatara.defaults::make-search-filter "kiwi"))
         (found :unset) (halted 0) (pieces (floor (tuatara.text:rope-octet-length rope) 10000)))
    (multiple-value-bind (farthest calls)
        (let ((tuatara.defaults::*filter-piece* 10000))
          (record-line-end-reads
           (lambda ()
             (setf found (multiple-value-list
                          (tuatara.defaults::lines-matching-everywhere
                           filter rope (runs-of (list (list 0 (tuatara.text:rope-octet-length rope)))) nil nil
                           (lambda () (incf halted) t) nil))))))
      (declare (ignore farthest))
      (true (< 100 pieces))
      (is = 0 (length (first found)))
      (is = 0 (second found))
      (true (<= calls 2) "the text was cut ~d times after the stop, of ~d pieces" calls pieces)
      (is = 1 halted))))

(define-test (search-filters csv-stop-job)
  ;; stopped: the filter it was working out taken away, everything shown as before
  (let* ((release (list nil))
         (tuatara.defaults::*search-filter-quick-characters* 100)
         (tuatara.defaults::*filter-piece* 300)
         (tuatara.defaults::*rewrite-piece-hook*
           (lambda () (loop repeat 1000 until (car release) do (sleep 0.01)))))
    (unwind-protect
         (with-records (f buffer path)
             ((list "C-x / s k i w i RET M-x s t o p - j o b RET y RET"
                    (lambda () (setf (car release) t) (wait-for-filter-jobs))
                    :tick)
              :text (many-records 300) :height 12)
           (true (tuatara.frontend.fake:fake-frame-showing f "Stop filtering"))
           (false (filter-strings buffer))
           (is = 301 (length (records-shown buffer))))
      (setf (car release) t)
      (wait-for-filter-jobs))))

(define-test (search-filters filter-prompt-cursor)
  ;; C-x / s: the pattern typed in the minibuffer, the cursor after it on its row
  (let ((seen nil))
    (filtered-session (list "C-x / s a n" (lambda () (setf seen (question-look))) "RET"))
    (destructuring-bind (cursor screen spans) seen
      (declare (ignore spans))
      ;; what it leaves of the list before the prompt, as a search's count
      (is string= "1/5    Regex filter: an" (string-right-trim " " (aref screen (car cursor))))
      (is = 23 (cdr cursor)))))

(define-test (search-filters filter-unusable-pattern-waits)
  ;; RET on a filter whose pattern cannot be used keeps the question open, saying why; C-g keeps none
  (with-records (f buffer path) ('("C-x / s ( k e a RET C-g"))
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex filter [incomplete]: (kea"))
    (false (filter-strings buffer))
    (is = 6 (length (records-shown buffer)))))

(define-test (search-filters filter-slow-pattern)
  ;; a nested repeat stuck on a record: each key answered within a tenth of a second, the
  ;; filtering going on in the background and saying so; C-g stops it, inside that record too
  (let ((times '()) (left-running t))
    (flet ((stamp () (push (monotonic-seconds) times)))
      (call-with-watchdog
       20 (lambda ()
            (with-records (f buffer path)
                ((list "C-x / s ^ ( a + ) +" #'stamp "$" #'stamp :tick #'stamp "C-g" #'stamp
                       (lambda ()
                         (loop repeat 50
                               while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)
                               do (sleep 0.01))
                         (setf left-running (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))))
                 :text (format nil "name,count~%kea,2~%~a!,3~%tui,5~%" (make-string 40 :initial-element #\a)))
              (true (tuatara.frontend.fake:fake-frame-showing f "Regex filter [slow pattern: still filtering]: ^(a+)+$"))
              (false (filter-strings buffer))
              (is = 4 (length (records-shown buffer)))))))
    (false left-running)
    (loop for (later earlier) on times while earlier
          do (true (< (- later earlier) 1/10) "a key took ~,3f s"
                   (- later earlier)))))

(define-modal-test (search-filters rectangle-lit-where-shown)
  ;; a rectangle across lines the filters hide is lit on the lines shown alone,
  ;; not worked out for every hidden line between them at each frame
  (let ((path (records-file (with-output-to-string (o)
                              (format o "n,a~%")
                              (loop for i below 5000 do (format o "~d,~d~%" i (* 7 i))))))
        (b nil) (lit nil))
    (unwind-protect
         (run-keys (list (lambda () (setf b (tuatara.command:current-buffer)))
                         "C-x / s ^ ( 5 | 4 9 9 5 ) , RET" :tick
                         (lambda () (loop repeat 500 while (tuatara.runtime:jobs-of b :running t) do (sleep 0.01)))
                         (line-start-of 6) "m v j l" :tick
                         (lambda ()
                           (let* ((e tuatara.command:*editor*) (w (tuatara.command:editor-window e)))
                             (setf lit (remove :region (apply #'append (tuatara.command::window-highlights-for
                                                                        e w (tuatara.display:window-rows w)))
                                               :key #'third :test-not #'eq)))))
                   :file path :width 60 :height 10)
      (kill-records b path))
    (is = 2 (length lit) "lit: ~s" (subseq lit 0 (min 6 (length lit))))))

(defun list-records-after (keys text &key on-disk (mode "csv-mode") crlf)
  "The text after typing KEYS on TEXT in MODE, with CRLF its lines ending
with a carriage return and a newline. With ON-DISK, the work goes to disk in
tiny pieces, a few lines each, so that a small text exercises it."
  (flet ((run ()
           (session-text (nth-value 1 (run-keys-in-turns (list (format nil "M-x ~a RET ~a" (typed-keys mode) keys) "")
                                                         :text text :width 100 :crlf crlf)))))
    (if on-disk
        (let ((tuatara.defaults::*rewrite-piece* 16)
              (tuatara.defaults::*rewrite-checkpoint* 8))
          (run))
        (run))))

(defparameter *list-records-sample*
  (format nil "NAME,CITY,NOTE~%Ann,Auckland,tea~%Bob,\"Napier, Hawke's Bay\",coffee~%Cat,Nelson,\"said \"\"hi\"\"\"~%Dan,Auckland~%")
  "Records: a quoted field holding the separator, one holding doubled quotes, one short a field.")

(define-modal-test (search-filters records-kept-and-deleted)
  (dolist (on-disk '(nil t))
    ;; by the header's name: the quoted field's value, the comma inside it no separator
    (is string= (format nil "NAME,CITY,NOTE~%Bob,\"Napier, Hawke's Bay\",coffee~%")
        (list-records-after (format nil "C-x / k C I T Y RET ~a RET" (typed-keys "^Napier, H"))
                            *list-records-sample*
                            :on-disk on-disk))
    ;; by its number, from 1: the city, Auckland's records deleted, the header kept though it does not match
    (is string= (format nil "NAME,CITY,NOTE~%Bob,\"Napier, Hawke's Bay\",coffee~%Cat,Nelson,\"said \"\"hi\"\"\"~%")
        (list-records-after "C-x / d 2 RET a u c k RET" *list-records-sample* :on-disk on-disk))
    ;; a doubled quote read as one; a record short of the column does not match
    (is string= (format nil "NAME,CITY,NOTE~%Cat,Nelson,\"said \"\"hi\"\"\"~%")
        (list-records-after (format nil "C-x / k $ 3 RET ~a RET" (typed-keys "\"hi\"$"))
                            *list-records-sample*
                            :on-disk on-disk))
    ;; the whole record
    (is string= (format nil "NAME,CITY,NOTE~%Ann,Auckland,tea~%Dan,Auckland~%")
        (list-records-after "C-x / k RET l a n d RET" *list-records-sample* :on-disk on-disk))
    ;; a tab-separated file by its own separator
    (is string= (format nil "A	B~%2	y~%")
        (list-records-after "C-x / k B RET y RET" (format nil "A	B~%1	x~%2	y~%") :on-disk on-disk :mode "tsv-mode"))
    ;; a log: the whole line, no header
    (is string= (format nil "10:00 ERROR disk~%10:02 ERROR net~%")
        (list-records-after "C-x / k RET E R R O R RET"
                            (format nil "10:00 ERROR disk~%10:01 INFO up~%10:02 ERROR net~%")
                            :on-disk on-disk :mode "log-mode"))
    ;; a log by the date its lines begin with, compared as a date, as written and in UTC
    (let ((log (format nil "2026-06-29T22:10:04+02:00 login aroha~%2026-06-30T23:30:00-05:00 login hemi~%2026-07-01T00:15:00+02:00 login aroha~%2026-07-01 08:00:00 +0200 backup~%")))
      (is string= (format nil "2026-07-01T00:15:00+02:00 login aroha~%2026-07-01 08:00:00 +0200 backup~%")
          (list-records-after (format nil "C-x / k $ 1 RET ~a RET" (typed-keys "[[:date>=2026-07-01:]]")) log
                              :on-disk on-disk :mode "log-mode"))
      (is string= (format nil "2026-06-29T22:10:04+02:00 login aroha~%2026-07-01T00:15:00+02:00 login aroha~%")
          (list-records-after (format nil
                                      "C-x h M-x k e e p - l i n e s RET $ 1 RET ~a RET"
                                      (typed-keys "[[:dateutc<2026-07-01:]]")) log
                                      :on-disk on-disk :mode "log-mode"))))
  ;; no such column: said, nothing changed
  (multiple-value-bind (f editor) (run-keys "M-x c s v - m o d e RET C-x / k P L A C E RET"
                                            :text *list-records-sample*
                                            :width 100)
    (is string= *list-records-sample* (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "No such column: PLACE")))
  ;; not a file of records: said, nothing changed
  (multiple-value-bind (f editor) (run-keys "C-x / d" :text "a b c" :width 100)
    (is string= "a b c" (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Not a file of records (a CSV, a log): list-delete-records was not run")))
  ;; one step to undo
  (is string= *list-records-sample* (list-records-after "C-x / d 2 RET a u c k RET u" *list-records-sample*)))

(define-modal-test (search-filters long-records-over-many-lines-tried-whole)
  ;; a record of more characters than fit where a line is first read, over many lines, is tried whole by a filter of a
  ;; column and by every way of deleting by one, at once and on disk
  (let* ((long (format nil "2,\"START~%~{ERROR ~d~%~}END\",z~%" (loop for i below 60 collect i)))
         (text (format nil "id,text,end~%1,x,z~%~a3,\"START~%ERROR 1~%END\",z~%4,y,z~%" long))
         (without (format nil "id,text,end~%1,x,z~%4,y,z~%"))
         (kept (format nil "id,text,end~%~a3,\"START~%ERROR 1~%END\",z~%" long))
         (typed (typed-keys "START")))
    (loop for (keys left) in '(("C-x / f" "2 of 4 records") ("C-x / h" "2 of 4 records"))
          do (with-records (f buffer path) ((list (format nil "~a 2 RET ~a RET" keys typed)) :text text)
               (true (search left (or (tuatara.defaults::filters-mode-line nil buffer) ""))
                     "~a: ~s" keys (tuatara.defaults::filters-mode-line nil buffer))))
    (dolist (on-disk '(nil t))
      (loop for (keys wanted) in `(("C-x / k 2 RET ~a RET" ,kept)
                                   ("C-x / d 2 RET ~a RET" ,without)
                                   ("C-x h M-x k e e p - l i n e s RET $ 2 RET ~a RET" ,kept)
                                   ("C-x h M-x f l u s h - l i n e s RET $ 2 RET ~a RET" ,without))
            do (is string= wanted (list-records-after (format nil keys typed) text :on-disk on-disk)
                   "~a, on disk ~a" keys on-disk)))))

(define-test (search-filters column-past-the-line-limit-said)
  ;; a record longer than the limit has its column tried on its start alone: a filter
  ;; counts it where it says what it leaves, and keep-lines by a column deletes nothing
  (let ((limit tuatara.defaults::*rewrite-line-limit*)
        (text (format nil "NAME,NOTE~%Ann,kiwi~%Bob,~a kiwi~%Cat,tui~%" (make-string 30 :initial-element #\x))))
    (unwind-protect
         (progn
           (setf tuatara.defaults::*rewrite-line-limit* 20)
           (with-records (f buffer path) ('("C-x / f N O T E RET k i w i RET") :text text)
             (is equal '("NAME,NOTE" "Ann,kiwi") (records-shown buffer))
             (let ((words (tuatara.defaults::filters-mode-line nil buffer)))
               (true (search "1 of 3 records; 1 line longer than 20 B tried on their start" (or words ""))
                     "the mode line says ~s" words)))
           (multiple-value-bind (f editor)
               (run-keys-in-turns
                (list "M-x c s v - m o d e RET C-x h M-x k e e p - l i n e s RET N O T E RET k i w i RET" "")
                :text text :width 160)
             (is string= text (session-text editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "Nothing deleted: 1 line longer than 20 B"))))
      (setf tuatara.defaults::*rewrite-line-limit* limit))))

(define-test (search-filters records-shown-and-hidden)
  ;; shown by a column, the others hidden, nothing deleted; the filter kept with the others
  (with-records (f buffer path) ((list "C-x / f C I T Y RET ^ a u c k RET" :tick) :text *list-records-sample*)
    (is string= *list-records-sample* (tuatara.buffer:buffer-string buffer))
    (is equal '("NAME,CITY,NOTE" "Ann,Auckland,tea" "Dan,Auckland") (records-shown buffer))
    (is equal '("$2: ^auck") (mapcar #'tuatara.defaults::search-filter-words (tuatara.defaults::search-filters buffer))))
  ;; hidden by a column; the next filter narrows what it leaves
  (with-records (f buffer path)
    ((list "C-x / h 2 RET ^ a u c k RET" :tick "C-x / s c o f RET" :tick) :text *list-records-sample*)
(is string= *list-records-sample* (tuatara.buffer:buffer-string buffer))
(is equal '("NAME,CITY,NOTE" "Bob,\"Napier, Hawke's Bay\",coffee") (records-shown buffer))
(is equal
'("not $2: ^auck" "cof")
(mapcar #'tuatara.defaults::search-filter-words (tuatara.defaults::search-filters buffer))))
  ;; a log: the whole line hidden; the filters taken away show every line again
  (with-records (f buffer path) ((list "C-x / h RET I N F O RET" :tick) :type "log"
                                 :text (format nil "10:00 ERROR disk~%10:01 INFO up~%10:02 ERROR net~%"))
    (is equal '("10:00 ERROR disk" "10:02 ERROR net") (records-shown buffer)))
  ;; a large file: worked out in the background on all but two cores, as C-x / s is
  (with-records (f buffer path) ((list "C-x / h 2 RET 7 RET" :tick
                                       (lambda ()
                                         (loop repeat 500
                                               while (tuatara.runtime:jobs-of (tuatara.command:current-buffer)
                                                                              :running t)
                                               do (sleep 0.01))))
                                 :text (with-output-to-string (o)
                                         (format o "n,a~%")
                                         (loop for i below 100000 do (format o "~d,~d~%" i (* 7 i)))))
    (is = (loop for i below 100000 count (not (find #\7 (princ-to-string (* 7 i)))))
        (tuatara.defaults::filtered-counts buffer)))
  ;; a list: its entries hidden, or shown, by the whole line, headings kept over those left
  (multiple-value-bind (f editor list) (filtered-session "C-x / h a n RET")
    (declare (ignore f editor))
    (is equal '("Foods" "Fruit" "apple" "cherry" "Vegetables" "carrot" "leek") (shown-lines list))
    (is equal '("not an") (mapcar #'tuatara.defaults::search-filter-words (tuatara.defaults::search-filters list))))
  (multiple-value-bind (f editor list) (filtered-session "C-x / f e RET")
    (declare (ignore f editor))
    (is equal '("Foods" "Fruit" "apple" "cherry" "Vegetables" "leek") (shown-lines list)))
  ;; not filterable: said
  (multiple-value-bind (f editor) (run-keys "C-x / f" :text "a b c" :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "search-filter-show-records was not run"))))

(defparameter *headerless-records*
  (format nil "Eve,Wellington~%Ann,Auckland~%Dan,Auckland~%")
  "Records with no header: the first line is a record like the rest.")

(define-test (search-filters first-line-a-record)
  ;; C-x / t in a CSV: the first line filtered with the rest, deleted when it does not match
  (is string= (format nil "Ann,Auckland~%Dan,Auckland~%")
      (list-records-after "C-x / t C-x / k 2 RET ^ a u c k RET" *headerless-records*))
  (is string= (format nil "Eve,Wellington~%")
      (list-records-after "C-x / t C-x / d $ 2 RET a u c k RET" *headerless-records*))
  ;; the columns offered by number, the first record's values beside them, never as names
  (multiple-value-bind (f editor) (run-keys "M-x c s v - m o d e RET C-x / t C-x / k E v e RET"
                                            :text *headerless-records*
                                            :width 100)
    (is string= *headerless-records* (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "First line a record like the rest"))
    (true (tuatara.frontend.fake:fake-frame-showing f "No such column: Eve (a number from 1)")))
  ;; hidden by filters like the rest; the same key again keeps it shown as the header
  (let ((before nil))
    (with-records (f buffer path) ((list "C-x / t" "C-x / f 2 RET ^ a u c k RET" :tick
                                         (lambda () (setf before (records-shown (tuatara.command:current-buffer))))
                                         "C-x / t" :tick)
                                   :text *headerless-records*)
      (is equal '("Ann,Auckland" "Dan,Auckland") before)
      (is equal '("Eve,Wellington" "Ann,Auckland" "Dan,Auckland") (records-shown buffer))
      (true (tuatara.frontend.fake:fake-frame-showing f "First line the header, always shown"))))
  ;; *csv-header* nil for every CSV buffer; its first line no name in the mode line
  (let ((tuatara-user::*csv-header* nil))
    (multiple-value-bind (f editor) (run-keys "M-x c s v - m o d e RET C-x / k 2 RET W RET"
                                              :text *headerless-records*
                                              :width 100)
      (is string= (format nil "Eve,Wellington~%") (session-text editor))
      (false (tuatara.frontend.fake:fake-frame-showing f "col 1 Eve")))))

(define-test (search-filters first-line-a-header)
  ;; a log's first line is a record; C-x / t makes it a header, shown and kept whatever the pattern
  (let ((log (format nil "time level message~%10:00 ERROR disk~%10:01 INFO up~%10:02 ERROR net~%")))
    (is string= (format nil "10:00 ERROR disk~%10:02 ERROR net~%")
        (list-records-after "C-x / k RET E R R O R RET" log :mode "log-mode"))
    (is string= (format nil "time level message~%10:00 ERROR disk~%10:02 ERROR net~%")
        (list-records-after "C-x / t C-x / k RET E R R O R RET" log :mode "log-mode"))
    (is string= (format nil "time level message~%10:01 INFO up~%")
        (list-records-after "C-x / t C-x / d RET E R R O R RET" log :mode "log-mode"))
    (with-records (f buffer path) ((list "C-x / t" "C-x / s I N F O RET" :tick) :type "log" :text log)
      (is equal '("time level message" "10:01 INFO up") (records-shown buffer))))
  ;; not a file of records: said, nothing changed
  (multiple-value-bind (f editor) (run-keys "C-x / t" :text "a b c" :width 100)
    (is string= "a b c" (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Not a file of records (a CSV, a log): list-toggle-header was not run"))))

(defun by-column (mode text column pattern &optional (keys "C-x / k"))
  "TEXT in MODE after KEYS (keep records) on COLUMN with PATTERN."
  (list-records-after (format nil "~a ~a RET ~a RET" keys (typed-keys column) (typed-keys pattern)) text :mode mode))

(define-test (search-filters columns-of-every-record-file)
  ;; a log by its words, $2 the second; named by its header once C-x / t makes the first line one
  (let ((log (format nil "10:00 ERROR disk~%10:01 INFO up ERROR~%10:02 ERROR net~%")))
    (is string= (format nil "10:00 ERROR disk~%10:02 ERROR net~%") (by-column "log-mode" log "$2" "^ERROR$"))
    (is string= (format nil "time level message~%10:01 INFO up ERROR~%")
        (list-records-after (format nil "C-x / t C-x / k l e v e l RET ~a RET" (typed-keys "^INFO$"))
                            (format nil "time level message~%~a" log) :mode "log-mode")))
  ;; the password file by its seven names, each offered with the first record's value
  (multiple-value-bind (f editor) (run-keys "M-x e t c - p a s s w d - g e n e r i c - m o d e RET C-x / k"
                                            :text (format nil "root:x:0:0:root:/root:/bin/bash~%")
                                            :width 100
                                            :height 14)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "$7 /bin/bash")))
  (is string= (format nil "bob:x:1000:1000:Bob:/home/bob:/bin/zsh~%")
      (by-column "etc-passwd-generic-mode" (format nil "root:x:0:0:root:/root:/bin/bash~%bob:x:1000:1000:Bob:/home/bob:/bin/zsh~%") "shell" "zsh$"))
  ;; hosts by address and name, the other names by number
  (is string= (format nil "127.0.0.1 localhost~%")
      (by-column "hosts-generic-mode"
                 (format nil "127.0.0.1 localhost~%10.0.0.2 nas nas.lan~%") "name" "^nas$" "C-x / d"))
  (is string= (format nil "10.0.0.2 nas nas.lan~%")
      (by-column "hosts-generic-mode" (format nil "127.0.0.1 localhost~%10.0.0.2 nas nas.lan~%") "$3" "lan$"))
  ;; .env: export left out, quotes and a comment after them taken off
  (let ((env (format nil "export A=1~%B=\"two words\" # note~%C = 3 # three~%")))
    (is string= (format nil "B=\"two words\" # note~%") (by-column "dotenv-mode" env "value" "^two words$"))
    (is string= (format nil "C = 3 # three~%") (by-column "dotenv-mode" env "value" "^3$"))
    (is string= (format nil "export A=1~%") (by-column "dotenv-mode" env "name" "^A$")))
  ;; requirements by name, version and markers
  (let ((reqs (format nil "requests>=2.0~%numpy==1.26 ; python_version>'3'~%flask~%")))
    (is string=
        (format nil "numpy==1.26 ; python_version>'3'~%")
        (by-column "pip-requirements-mode" reqs "version" "^=="))
    (is string=
        (format nil "numpy==1.26 ; python_version>'3'~%")
        (by-column "pip-requirements-mode" reqs "markers" "python"))
    (is string= (format nil "flask~%") (by-column "pip-requirements-mode" reqs "name" "^flask$")))
  ;; todo.txt by its parts and its tags' keys
  (let ((todo (format nil "x 2026-10-01 2026-09-30 pay rent +home~%(A) 2026-10-02 call mum @phone due:2026-10-20~%buy milk +home @shops~%")))
    (is string=
        (format nil "x 2026-10-01 2026-09-30 pay rent +home~%buy milk +home @shops~%")
        (by-column "todotxt-mode" todo "project" "^home$"))
    (is string=
        (format nil "(A) 2026-10-02 call mum @phone due:2026-10-20~%")
        (by-column "todotxt-mode" todo "priority" "A"))
    (is string=
        (format nil "(A) 2026-10-02 call mum @phone due:2026-10-20~%")
        (by-column "todotxt-mode" todo "due" "10-20$"))
    (is string=
        (format nil "x 2026-10-01 2026-09-30 pay rent +home~%")
        (by-column "todotxt-mode" todo "created" "^2026-09"))
    (is string= (format nil "x 2026-10-01 2026-09-30 pay rent +home~%") (by-column "todotxt-mode" todo "done" "x"))
    (is string= (format nil "buy milk +home @shops~%") (by-column "todotxt-mode" todo "text" "^buy")))
  ;; JSON Lines by key, a path of keys, a string's escapes undone; a line that is no JSON has no value
  (let ((json (format nil "{\"level\":\"error\",\"user\":{\"id\":7}}~%{\"level\":\"info\",\"msg\":\"caf\\u00e9\"}~%not json~%")))
    (is string=
        (format nil "{\"level\":\"error\",\"user\":{\"id\":7}}~%")
        (by-column "jsonl-mode" json "level" "^error$"))
    (is string=
        (format nil "{\"level\":\"error\",\"user\":{\"id\":7}}~%")
        (by-column "jsonl-mode" json "user.id" "^7$"))
    (is string=
        (format nil "{\"level\":\"info\",\"msg\":\"caf\\u00e9\"}~%")
        (by-column "jsonl-mode" json "msg" "\\x{e9}$")))
  ;; shown by a column, the filter named by it
  (with-records (f buffer path) ((list "C-x / f l e v e l RET e r r RET" :tick) :type "jsonl"
                                 :text (format nil "{\"level\":\"error\"}~%{\"level\":\"info\"}~%"))
    (is equal '("{\"level\":\"error\"}") (records-shown buffer))
    (is equal
        '("level: err")
        (mapcar #'tuatara.defaults::search-filter-words (tuatara.defaults::search-filters buffer))))
  ;; a .gitignore has no columns: the whole line, asked at once
  (is string=
      (format nil "build/~%")
      (list-records-after "C-x / k b u i l d RET" (format nil "build/~%*.o~%") :mode "gitignore-mode")))

(define-test (search-filters columns-asked-before-any-grammar-question)
  ;; the first file of a language whose grammar is off asks whether to turn it on in a session
  ;; typing its own keys; the keys of these sessions must reach the column question
  (dolist (mode '("todotxt-mode" "hosts-generic-mode" "pip-requirements-mode"))
    (setf tuatara.defaults::*grammars-not-now* '()
          tuatara.defaults::*grammar-answers-read* nil)
    (is string= (format nil "keep~%")
        (list-records-after "C-x / k RET k e e p RET" (format nil "keep~%drop~%") :mode mode))))

(define-test (search-filters header-lock-in-a-log)
  (let ((log (format nil "time level message~%~{10:~2,'0d INFO line ~:*~d~%~}" (loop for i below 40 collect i))))
    ;; no header yet: said, nothing kept
    (with-records (f buffer path) ((list "C-x / L") :type "log" :text log :height 10)
      (true (screen-showing f "No header: C-x / t makes the first line one"))
      (false (tuatara.buffer:buffer-local buffer :header-line)))
    ;; the key named is the one bound now
    (with-records (f buffer path) ((list (lambda ()
                                           (let ((map tuatara.defaults::*global-keymap*))
                                             (tuatara.command:define-key map "C-x / t" nil)
                                             (tuatara.command:define-key map "C-x / T"
                                                                         'tuatara.defaults::list-toggle-header)))
                                         "C-x / L")
                                   :type "log" :text log :height 10)
      (true (screen-showing f "No header: C-x / T makes the first line one")))
    ;; once C-x / t makes the first line a header, C-x / L keeps it at the top as the rest scrolls
    (with-records (f buffer path) ((list "C-x / t C-x / L M->") :type "log" :text log :height 10)
      (is string= "time level message" (tuatara.frontend.fake:fake-screen-line f 0))
      (true (tuatara.frontend.fake:fake-frame-showing f "Header kept at the top")))
    ;; *list-header-lock*: kept as soon as C-x / t makes one; C-x / t again lets it go with the header
    (let ((tuatara-user:*list-header-lock* t))
      (with-records (f buffer path) ((list "C-x / t M->") :type "log" :text log :height 10)
        (is string= "time level message" (tuatara.frontend.fake:fake-screen-line f 0)))
      (with-records (f buffer path) ((list "C-x / t C-x / t M->") :type "log" :text log :height 10)
        (false (tuatara.buffer:buffer-local buffer :header-line))))
    ;; another mode lets go of a log's filters, its lock and its header
    (with-records (f buffer path)
      ((list "C-x / t C-x / L C-x / s E R R O R RET" :tick "M-x t e x t - m o d e RET")
       :type
       "log"
       :text
       log
       :height
       10)
(false (tuatara.defaults::search-filters buffer))
(false (tuatara.display:hidden-bounds buffer))
(false (tuatara.buffer:buffer-local buffer :header-line))
(is eq :mode (tuatara.buffer:buffer-local buffer :list-header :mode)))
    ;; not a file of records: said
    (multiple-value-bind (f editor) (run-keys "C-x / L" :text "a b c" :width 100)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Not a file of records (a CSV, a log): list-toggle-header-lock was not run")))))

(define-test (search-filters columns-of-lists)
  ;; a table list asks for a column, by its title, the first row's value beside it, and tries the cell alone
  (let ((made '()))
    (flet ((forget-list ()
             (let ((list (tuatara.buffer:find-buffer "*Buffers*")))
               (when list (tuatara.buffer:kill-buffer list)))))
     (forget-list)
     (unwind-protect
         (multiple-value-bind (f editor)
             (run-keys (list (lambda ()
                               (dolist (name '("alpha-notes" "beta" "gamma"))
                                 (let ((b (tuatara.buffer:make-buffer name)))
                                   (push b made)
                                   (tuatara.buffer:buffer-insert b 0 (if (string= name "beta") "alpha inside" "text")))))
                             "C-x C-b C-x / f N a m e RET ^ a l p h a RET" :tick)
                       :width 120 :height 30)
           (declare (ignore editor))
           (let* ((list (tuatara.buffer:find-buffer "*Buffers*"))
                  (shown (shown-lines list)))
             (true (find-if (lambda (line) (search "alpha-notes" line)) shown))
             (false (find-if (lambda (line) (search " beta " line)) shown))
             (false (find-if (lambda (line) (search "gamma" line)) shown))
             (is equal
                 '("Name: ^alpha")
                 (mapcar #'tuatara.defaults::search-filter-words (tuatara.defaults::search-filters list)))
             ;; a column's filter lights nothing: what it matches in other columns is no match of it
             (setf tuatara.defaults::*search-lit* nil)
             (tuatara:light-search-filters list list)
             (false tuatara.defaults::*search-lit*)
             (true (tuatara.frontend.fake:fake-frame-showing f "Filter by the column:"))
             ;; the columns offered: those with a title
             (is equal '("MR" "W" "Name" "Size" "Mode" "Filename/Process")
                     (mapcar #'first (tuatara.defaults::list-table-columns list)))))
      (dolist (b made) (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b)))
      (forget-list))))
  ;; the package manager: by its State column
  (let ((tuatara.packages::*declared-packages* '(("kea" "https://example.nz/kea" nil)
                                                 ("tui" "https://example.nz/tui" nil))))
    (multiple-value-bind (f editor) (run-keys "M-x p a c k a g e - m a n a g e r RET C-x / h N a m e RET k e a RET"
                                              :width 160
                                              :height 20)
      (declare (ignore f editor))
      (let ((list (find-if (lambda (b) (search "ackage" (tuatara.buffer:buffer-name b))) tuatara.buffer:*buffers*)))
        (true list)
        (when list
          (let ((shown (shown-lines list)))
            (true (find-if (lambda (line) (search "tui" line)) shown))
            (false (find-if (lambda (line) (search " kea " line)) shown))))))))

(define-test (search-filters longer-of-two-filters-lit)
  ;; of two filters that match from one place the longer is lit whole, in whatever order they were kept
  (multiple-value-bind (f editor list) (filtered-session "C-x / s r RET C-x / s r r RET")
    (declare (ignore f editor))
    (let ((other (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "lit") :text "cherry or beet")))
      (tuatara:light-search-filters list other)
      (is equal '("rr" "r")
          (mapcar #'third (regex-oracle "cherry or beet" (tuatara.defaults::search-state-string
                                                          (car tuatara.defaults::*search-lit*)))))
      (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
      (tuatara.buffer:kill-buffer other))))

(define-test (search-filters lit-with-their-own-groups)
  ;; filters lit together each keep their own groups: the second's \1 is its own first
  (multiple-value-bind (f editor list) (filtered-session "C-x / s ( r ) \\ 1 RET C-x / s ( e ) \\ 1 RET")
    (declare (ignore f editor))
    (let ((other (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "lit") :text "cherry and beet")))
      (tuatara:light-search-filters list other)
      (let ((pattern (tuatara.defaults::search-state-string (car tuatara.defaults::*search-lit*))))
        (is string= "(?i:(r)\\1)|(?i:(e)\\2)" pattern)
        (is equal '("rr" "ee") (mapcar #'third (regex-oracle "cherry and beet" pattern))))
      (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
      (tuatara.buffer:kill-buffer other)))
  (is string= "(?<y>a)\\3\\\\1" (tuatara.defaults::shift-group-references "(?<y>a)\\1\\\\1" 2))
  ;; a condition on a group's number names the group further on too
  (is string= "(a)?(?(3)b|c)" (tuatara.defaults::shift-group-references "(a)?(?(1)b|c)" 2))
  ;; a set and \Q...\E hold no references, and a number past the groups is a character
  (is string= "[\\1](a)\\2\\Q\\1\\E\\x{A}" (tuatara.defaults::shift-group-references "[\\1](a)\\1\\Q\\1\\E\\12" 1))
  ;; a comment at a pattern's end does not take in the end of its group, nor the filters after it
  (multiple-value-bind (f editor list) (filtered-session "C-x / s ( ? x ) r SPC r SPC # SPC w RET C-x / s e RET")
    (declare (ignore f editor))
    (let ((other (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "lit") :text "cherry # w beet")))
      (tuatara:light-search-filters list other)
      (is equal '("e" "rr" "e" "e")
          (mapcar #'third (regex-oracle "cherry # w beet" (tuatara.defaults::search-state-string
                                                           (car tuatara.defaults::*search-lit*)))))
      (setf tuatara.defaults::*search-lit* nil tuatara.defaults::*search-lit-shown* nil)
      (tuatara.buffer:kill-buffer other)))
  ;; quoted text left open ends with its pattern too; what is closed, or cannot be used, stays as it is
  (loop for (pattern closed) in `(("\\Qa.b" "\\Qa.b\\E") ("(?x)a # (" ,(format nil "(?x)a # (~%")) ("(?x)[#]" "(?x)[#]")
                                  ("\\Qa\\E#" "\\Qa\\E#") ("a(" "a("))
        do (is string= closed (tuatara.defaults::pattern-closed pattern) "~s" pattern))
  (is equal '("a.b" "z")
      (mapcar #'third (regex-oracle "a.b axb z" (format nil "(?i:~a)|(?i:z)"
                                                        (tuatara.defaults::pattern-closed "\\Qa.b")))))
  ;; literal text lit as itself, letters beyond ASCII too
  (let ((pattern (tuatara.defaults::search-quote "café (x)" t :parsed nil)))
    (true (tuatara.syntax:compile-regex pattern))
    (is equal '("café (x)") (mapcar #'third (regex-oracle "a café (x) b" pattern)))))

;;; What a filter of records leaves, held against one scan of the whole text

(defun filter-units (rope crlf ends)
  "Every record of ROPE, a line each or as ENDS ends them (RECORD-ENDS), as
\(START TEXT-END AFTER): where it starts, where its text ends (before a
carriage return too with CRLF) and where the next starts."
  (let ((total (tuatara.text:rope-octet-length rope)))
    (loop for at = 0 then after
          while (< at total)
          for (text-end after) = (multiple-value-list (tuatara.defaults::record-bounds rope at ends))
          collect (list at (tuatara.defaults::record-text-end rope text-end crlf) after))))

(defun scan-kept-starts (rope matcher crlf &key ends ranges hide)
  "The starts of the records of ROPE a filter by MATCHER leaves, worked out
from one scan of the whole text: a record is matched when any part of a
match lies in it, its line end included, or an empty match is in it no
further on than the end of its text. Only the records starting in RANGES, a
list of (START END), when given; with HIDE, those not matched."
  (let ((matches (tuatara.defaults::line-matches rope matcher t 0 (tuatara.text:rope-octet-length rope))))
    (loop for (start text-end after) in (filter-units rope crlf ends)
          when (and (or (null ranges) (loop for (a b) in ranges thereis (<= a start (1- b))))
                    (eq (not hide)
                        (loop for (s e) in matches
                              thereis (if (= s e)
                                          (<= start s text-end)
                                          (and (< s after) (>= (1- e) start))))))
            collect start)))

(defun runs-starts (rope runs crlf ends)
  "The starts of the records of ROPE that RUNS (LINES-MATCHING) hold."
  (loop for (start) in (filter-units rope crlf ends)
        when (loop for i from 0 below (length runs) by 2
                   thereis (<= (aref runs i) start (1- (aref runs (1+ i)))))
          collect start))

(defun runs-of (ranges)
  "RANGES, a list of (START END), as LINES-MATCHING takes them."
  (coerce (loop for (a b) in ranges collect a collect b) '(simple-array fixnum (*))))

(defun filter-scan-agrees (text pattern &key crlf ends ranges hide (everywhere nil))
  "True when a filter for PATTERN on TEXT leaves the records one scan of the
whole text finds (SCAN-KEPT-STARTS), and counts them; with EVERYWHERE, worked
out in small pieces on all but two cores. Else what each found, for the
report."
  (let* ((rope (tuatara.text:string->rope text))
         (filter (tuatara.defaults::make-search-filter pattern :hide hide))
         (matcher (tuatara.defaults::search-filter-matcher filter))
         (ranges (or ranges (list (list 0 (tuatara.text:rope-octet-length rope)))))
         (oracle (scan-kept-starts rope matcher crlf :ends ends :ranges ranges :hide hide)))
    (multiple-value-bind (runs count)
        (if everywhere
            (let ((tuatara.defaults::*filter-piece* 700))
              (tuatara.defaults::lines-matching-everywhere filter rope (runs-of ranges) crlf nil nil nil ends))
            (tuatara.defaults::lines-matching (list filter) rope (runs-of ranges) crlf :ends ends))
      (let ((found (runs-starts rope runs crlf ends)))
        (or (and (equal oracle found) (= count (length oracle)))
            (list :pattern pattern :scan oracle :filter found :count count))))))

(defparameter *crossing-filter-patterns*
  '("[^,]*login" "\\s+2026" "\\W2026" "\\s+via" "(?:[A-Za-z0-9+/]{4}\\s*){10,}=*")
  "Patterns whose matches run over line ends, held against one scan whole and in pieces.")

(defparameter *filter-agreement-patterns*
  (append *agreement-patterns*
          '("^$" "$" "^" "x*" "a\\s" "\\s" "\\z" "\\A2026" "(?<=\\n)2026" "(?<!\\d)\\d{2}$" "\\r" "\\n")
          *crossing-filter-patterns*)
  "The patterns filters are held against one scan with: every kind searched
for, anchors, empty matches, line ends, and matches running over them.")

(defparameter *line-bound-filter-patterns*
  '("login" "ERROR" "[0-9]+" "\\d$" "^2026-0[1-6]" "^$" "$" "(?<=user=)\\w+" "kōrero" "x*")
  "Patterns whose matches stay within a line, for filters worked out in pieces.")

(define-test (search-filters filters-agree-with-a-scan)
  ;; a filter of records leaves the lines in which a scan of the whole text finds a match,
  ;; LF and CRLF, as the search finds it: the same lines a search lights
  (with-evidence-seed
    (dolist (crlf '(nil t))
      (let ((text (evidence-text 300 :crlf crlf)))
        (dolist (pattern *filter-agreement-patterns*)
          (is eq t (filter-scan-agrees text pattern :crlf crlf)))
        (dolist (pattern '("login" "\\d$" "^$" "a\\s"))
          (is eq t (filter-scan-agrees text pattern :crlf crlf :hide t)))
        (dolist (pattern (append *line-bound-filter-patterns* *crossing-filter-patterns*))
          (is eq t (filter-scan-agrees text pattern :crlf crlf :everywhere t)))
        ;; lines a filter before left: the runs it leaves, others hidden
        (let* ((rope (tuatara.text:string->rope text))
               (runs (tuatara.defaults::lines-matching (list (tuatara.defaults::make-search-filter "e")) rope
                                                      (runs-of (list (list 0 (tuatara.text:rope-octet-length rope)))) crlf))
               (ranges (loop for i from 0 below (length runs) by 2 collect (list (aref runs i) (aref runs (1+ i))))))
          (dolist (pattern *line-bound-filter-patterns*)
            (is eq t (filter-scan-agrees text pattern :crlf crlf :ranges ranges))
            (is eq t (filter-scan-agrees text pattern :crlf crlf :ranges ranges :everywhere t)))))))
  ;; records over several lines, quoted line breaks in a CSV: a record matched anywhere is
  ;; left whole, its line breaks part of it
  (dolist (crlf '(nil t))
    (let ((text (format nil
                        (if crlf
                            "n,a~c~%kiwi,\"one~c~%two\"~c~%tui,\"x~c~%kea\"~c~%weka,y~c~%"
                            "n,a~*~%kiwi,\"one~*~%two\"~*~%tui,\"x~*~%kea\"~*~%weka,y~*~%")
                        #\Return #\Return #\Return #\Return #\Return #\Return)))
      (dolist (pattern '("kiwi" "two" "kea" "^kea" "one\\s+two" "\\n" "y$" "$" "^" "zzz"))
        (let ((ends (tuatara.defaults::csv-record-ends 44)))
          (is eq t (filter-scan-agrees text pattern :crlf crlf :ends ends))
          (is eq t (filter-scan-agrees text pattern :crlf crlf :ends ends :hide t))
          (is eq t (filter-scan-agrees text pattern :crlf crlf :ends ends :everywhere t)))))))

(define-test (search-filters match-carried-into-a-touching-stretch)
  ;; stretches that touch, the second the last line with no line end of its own: a match
  ;; running from the one into the other leaves the lines one scan of the whole text finds,
  ;; whether the lines are taken in pieces or not
  (dotimes (before 3)
    (let* ((text (format nil "~{~a~%~}x~%y" (make-list before :initial-element "a")))
           (rope (tuatara.text:string->rope text))
           (cut (1- (length text)))
           (filter (tuatara.defaults::make-search-filter "x\\ny"))
           (oracle (scan-kept-starts rope (tuatara.defaults::search-filter-matcher filter) nil)))
      (true oracle)
      (dolist (most '(nil 1000))
        (multiple-value-bind (runs count)
            (tuatara.defaults::lines-matching (list filter) rope (runs-of (list (list 0 cut) (list cut (length text))))
                                              nil :most most)
          (is equal oracle (runs-starts rope runs nil nil) "after ~d lines, most ~a" before most)
          (is = (length oracle) count "counted after ~d lines, most ~a" before most))))))

(define-test (search-filters filter-pieces-bounded-by-lines)
  ;; pieces of short lines for the workers end at the line limit however few octets they hold
  (let* ((rope (tuatara.text:string->rope (make-string 1000 :initial-element #\Newline)))
         (pieces '()))
    (tuatara.defaults::map-line-pieces (lambda (piece) (push piece pieces)) rope (runs-of '((0 1000))) 100000 64)
    (setf pieces (nreverse pieces))
    (is = 16 (length pieces))
    (true (every (lambda (piece) (<= (tuatara.text:rope-count-newlines rope (aref piece 0) (aref piece 1)) 64))
                 pieces))
    (is equal '(0 1000) (list (aref (first pieces) 0) (aref (car (last pieces)) 1))))
  ;; cut every few lines, a filter worked out in pieces still leaves what one scan leaves,
  ;; matches running over line ends across the cuts too
  (let ((tuatara.defaults::*sort-piece-lines* 3))
    (with-evidence-seed
      (dolist (crlf '(nil t))
        (let ((text (evidence-text 300 :crlf crlf)))
          (dolist (pattern (append *line-bound-filter-patterns* *crossing-filter-patterns*))
            (is eq t (filter-scan-agrees text pattern :crlf crlf :everywhere t))))))))

(defun kept-line-numbers (text runs)
  "The numbers (from 0) of the lines of TEXT that RUNS (LINES-MATCHING) hold."
  (let ((starts (cons 0 (loop for i from 0 below (1- (length text)) when (char= #\Newline (char text i)) collect (1+ i)))))
    (loop for start in starts for n from 0
          when (loop for i from 0 below (length runs) by 2 thereis (<= (aref runs i) start (1- (aref runs (1+ i)))))
            collect n)))

(define-test (search-filters lines-a-match-runs-over)
  ;; a match running over a line end leaves every line any part of it lies on: whole, in
  ;; pieces cut inside the match, a megabyte at a time, LF and CRLF, and in a list
  (dolist (crlf '(nil t))
    (flet ((text (&rest lines)
             (format nil "~{~a~:[~*~;~c~]~%~}" (loop for line in lines collect line collect crlf collect #\Return))))
      (dolist (case (list (list "[^,]*foo" (text "a,b" "foo,c" "zz") '(0 1))
                          (list "\\s+foo" (text "a,b" "foo,c" "zz") '(0 1))
                          (list "\\Wfoo" (text "a,b" "foo,c" "zz") '(0 1))
                          (list "1\\r?\\ny" (text "h1,h2" "x,1" "y,2" "z,3") '(1 2))
                          (list "\\nz" (text "h1,h2" "x,1" "y,2" "z,3") '(2 3))
                          (list "(?:[A-Za-z0-9+/]{4}\\s*){12,}=*"
                                (text "head,1" "S2lhIG9yYSBrb3V0b3Uga2F0b2Es" "IHRoZSBrZWEgaXMgYSBwYXJyb3Q=" "tail,2")
                                '(1 2))))
        (destructuring-bind (pattern string lines) case
          (let* ((rope (tuatara.text:string->rope string))
                 (filter (tuatara.defaults::make-search-filter pattern))
                 (all (runs-of (list (list 0 (length string))))))
            (is equal lines
                (kept-line-numbers string (tuatara.defaults::lines-matching (list filter) rope all crlf)) "~a" pattern)
            (is equal lines
                (kept-line-numbers string (tuatara.defaults::lines-matching (list filter) rope all crlf :most 10)))
            (let ((tuatara.defaults::*filter-piece* 1))
              (is equal lines
                  (kept-line-numbers string
                                     (tuatara.defaults::lines-matching-everywhere filter rope all crlf nil nil nil))
                  "~a in pieces" pattern))
            (is eq t (filter-scan-agrees string pattern :crlf crlf))
            ;; hidden: the lines no part of a match lies on
            (is equal (sort (set-difference (loop for n from 0 below (count #\Newline string) collect n) lines) #'<)
                (sort (kept-line-numbers string (tuatara.defaults::lines-matching
                                                 (list (tuatara.defaults::make-search-filter pattern :hide t)) rope all crlf))
                      #'<))
            ;; a list's lines, matched together
            (let ((list-lines (coerce (butlast (uiop:split-string (remove #\Return string) :separator '(#\Newline))) 'simple-vector)))
              (is equal lines
                  (loop for bit across (tuatara.defaults::list-lines-matched filter list-lines 0 (length list-lines)
                                                                             (constantly t))
                        for n from 0 when (= bit 1) collect n)
                  "~a in a list" pattern))))))))

;;; filters in turn (a pipe) and apart (an intersection), lists and records alike
(defun list-chain-kept (lines patterns apart)
  "The numbers (from 0) of LINES, a list's, left by search filters for
PATTERNS, worked out one after another as a list's filters are, judged APART
or in turn."
  (let* ((filtering (tuatara.defaults::make-list-filtering))
         (source (tuatara.defaults::make-list-source (format nil "~{~a~%~}" lines) nil nil
                                                      (coerce lines 'simple-vector) 0))
         (bits nil))
    (setf (tuatara.defaults::list-filtering-apart filtering) apart)
    (dolist (pattern patterns)
      (setf bits (tuatara.defaults::work-out-filter filtering (tuatara.defaults::make-search-filter pattern)
                                                    source bits)))
    (loop for bit across bits for n from 0 when (= bit 1) collect n)))

(defun records-chain-kept (lines patterns apart &key everywhere)
  "The numbers (from 0) of LINES, records a line each, left by search filters
for PATTERNS, worked out at once as a file's filters are, or one after another
on every core as its job works them out with EVERYWHERE, judged APART or in
turn; and how many records they say they leave."
  (let* ((text (format nil "~{~a~%~}" lines))
         (rope (tuatara.text:string->rope text))
         (all (runs-of (list (list 0 (length text)))))
         (filters (mapcar #'tuatara.defaults::make-search-filter patterns)))
    (multiple-value-bind (runs count)
        (if everywhere
            (let ((previous nil) (count 0) (tuatara.defaults::*filter-piece* 1))
              (dolist (filter filters)
                (multiple-value-bind (runs left)
                    (tuatara.defaults::lines-matching-everywhere filter rope
                                                                 (if (or apart (null previous)) all previous)
                                                                 nil nil nil nil nil (and (not apart) previous))
                  (multiple-value-setq (previous count)
                    (tuatara.defaults::records-left rope runs previous apart nil left))))
              (values previous count))
            (tuatara.defaults::lines-matching filters rope all nil :apart apart))
      (values (kept-line-numbers text runs) count))))

(define-test (search-filters chain-in-turn-or-apart)
  ;; in turn, each filter sees only the lines those before it left, joined as one text, in a list and a
  ;; file of records alike: a match cannot reach a line left out, nor start in one; apart, each is judged
  ;; on the whole text and what all leave is kept, whatever their order
  (let ((lines '("xa" "b" "xc")))
    (dolist (case '((("x" "a\\nb") nil ()) (("a\\nb" "x") nil (0))
                    (("x" "b\\nx") nil ()) (("b\\nx" "x") nil (2))
                    (("x" "a\\nb") t (0)) (("a\\nb" "x") t (0))
                    (("x" "b\\nx") t (2)) (("b\\nx" "x") t (2))))
      (destructuring-bind (patterns apart kept) case
        (is equal kept (list-chain-kept lines patterns apart) "list ~s~:[~; apart~]" patterns apart)
        (multiple-value-bind (numbers count) (records-chain-kept lines patterns apart)
          (is equal kept numbers "records ~s~:[~; apart~]" patterns apart)
          (is = (length kept) count "records ~s counted~:[~; apart~]" patterns apart))
        (multiple-value-bind (numbers count) (records-chain-kept lines patterns apart :everywhere t)
          (is equal kept numbers "records ~s in pieces~:[~; apart~]" patterns apart)
          (is = (length kept) count "records ~s in pieces counted~:[~; apart~]" patterns apart))))))

;; The first lines several filters leave, asked for as a screen is filled: the lines the whole text taken at once
;; leaves, in order, wherever the pieces are cut, matches of a later filter running over every cut included.
(define-test (search-filters first-lines-of-a-chain)
  (flet ((lines (filters rope crlf most ends)
           (multiple-value-bind (runs count)
               (tuatara.defaults::lines-matching filters rope
                                                 (runs-of (list (list 0 (tuatara.text:rope-octet-length rope))))
                                                 crlf :most most :ends ends)
             (let ((starts (runs-starts rope runs crlf ends)))
               (is = count (length starts))
               starts)))
         (filters (specs)
           (loop for (pattern hide) in specs collect (tuatara.defaults::make-search-filter pattern :hide hide))))
    ;; a match of the second filter over a cut at any of its octets
    (let* ((before (format nil "~{~a~%~}" (loop repeat 60 collect "keep kkkkkkkkkkkk")))
           (rope (tuatara.text:string->rope (format nil "~akeep START~%keep k~%keep END~%~a" before before)))
           (chain (filters '(("keep") ("START[\\s\\S]*?END")))))
      (loop for piece from 1000 to 1060
            do (let ((tuatara.defaults::*filter-screen-piece* piece))
                 (is = 3 (length (lines chain rope nil 50 nil)) "in pieces of ~d" piece))))
    (with-evidence-seed
      (dolist (crlf '(nil t))
        (let ((rope (tuatara.text:string->rope (evidence-text 400 :crlf crlf))))
          (dolist (specs '((("e") ("[^,]*login")) (("e") ("\\s+2026" t)) (("login" t) ("\\W2026") ("a\\s"))
                           (("[^,]*login") ("\\s+via" t) ("o")) (("e") ("x*")) (("e") ("\\d$")) (("e") ("login"))
                           (("o") ("(?:[A-Za-z0-9+/]{4}\\s*){10,}=*" t))))
            (let* ((chain (filters specs)) (whole (lines chain rope crlf nil nil)))
              (dolist (piece '(500 3000 9000))
                (let ((tuatara.defaults::*filter-screen-piece* piece))
                  (is equal whole (lines chain rope crlf 1000000 nil) "~s in pieces of ~d" specs piece)
                  (let ((some (lines chain rope crlf 5 nil)))
                    (is <= (length some) (min 5 (length whole)))
                    (is equal (subseq whole 0 (length some)) some "the first of ~s in pieces of ~d" specs piece)))))))))
    ;; records over several lines, cut within them
    (let ((rope (tuatara.text:string->rope
                 (format nil "~{~a~}" (loop for i below 300
                                            collect (format nil "~d,\"e one~%~:[two~;three~]\"~%~d,x~%" i (evenp i)
                                                            i)))))
          (ends (tuatara.defaults::csv-record-ends 44)))
      (dolist (specs '((("e") ("one\\s+two")) (("e") ("two\\W+\\d" t)) (("x" t) ("three\"\\s"))))
        (let* ((chain (filters specs)) (whole (lines chain rope nil nil ends)))
          (true whole)
          (dolist (piece '(100 1000 5000))
            (let ((tuatara.defaults::*filter-screen-piece* piece))
              (is equal whole (lines chain rope nil 1000000 ends) "records, ~s in pieces of ~d" specs piece))))))))

;; A filter that hides, stopped at any moment: the lines it had not come to are not among those left.
(define-test (search-filters hiding-stopped-midway)
  (let* ((text (with-output-to-string (o)
                 (dotimes (i 12000)
                   (format o "row ~6,'0d ~:[hide~;keep~] ~a~%" i (zerop (mod i 5))
                           (make-string 60 :initial-element #\a)))))
         (rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope)))
    (dolist (pattern '("hide" "(?:a|b|ab)*hide|h.*d.*e.*(?:a+a+)+$" "hi.e"))
      (dolist (most '(nil 100000))
        (loop with filter = (tuatara.defaults::make-search-filter pattern :hide t)
              for asked from 1 to 40
              do (let ((calls 0))
                   (multiple-value-bind (runs count looked)
                       (tuatara.defaults::lines-matching (list filter) rope (runs-of (list (list 0 size))) nil
                                                         :most most :halt (lambda () (>= (incf calls) asked)))
                     (let ((left (loop for i from 0 below (length runs) by 2
                                       append (loop for start = (aref runs i)
                                                      then (1+ (tuatara.text:rope-line-end rope start))
                                                    while (< start (aref runs (1+ i))) collect start))))
                       (is = count (length left))
                       (is >= count looked)
                       (true (every (lambda (start) (string= "keep" (tuatara.text:rope-string rope :start (+ start 11)
                                                                                              :end (+ start 15))))
                                    left)
                             "~a stopped at the ~:r question, ~d left" pattern asked count)))))))))

(define-test (search-filters list-total-counted-once)
  ;; how many entries a list has is counted once for the list made, not at every key
  (let* ((filtering (tuatara.defaults::make-list-filtering))
         (two-lines (list "b"))
         (source (tuatara.defaults::make-list-source "" nil nil (vector '(:section "A") "a" two-lines two-lines "c") 0))
         (looked 0))
    (is = 3 (tuatara.defaults::listed-entry-count filtering source))
    (sb-int:encapsulate 'tuatara.defaults::heading-entry-p 'counted
                        (lambda (function &rest arguments) (incf looked) (apply function arguments)))
    (unwind-protect (is = 3 (tuatara.defaults::listed-entry-count filtering source))
      (sb-int:unencapsulate 'tuatara.defaults::heading-entry-p 'counted))
    (is = 0 looked)))

(defun least-seconds (function)
  "The least of three runs' seconds of FUNCTION, called with none."
  (loop repeat 3
        minimize (let ((start (thread-cpu-time)))
                   (funcall function)
                   (/ (- (thread-cpu-time) start) internal-time-units-per-second))))

(define-test (search-filters filters-at-search-speed)
  ;; a filter of a large log finds its lines as fast as a search finds its matches, not
  ;; reading every line as text: within a few times one scan's time
  (let* ((text (with-output-to-string (o)
                 (dotimes (i 120000)
                   (format o "2026-10-01 10:~2,'0d:~2,'0d ~a request ~d took ~dms~%"
                           (mod i 60) (mod (* 7 i) 60) (if (zerop (mod i 97)) "ERROR" "INFO") i (mod (* 13 i) 1000)))))
         (rope (tuatara.text:string->rope text))
         (all (runs-of (list (list 0 (tuatara.text:rope-octet-length rope))))))
    (dolist (pattern '("ERROR" "error" "took 9\\d\\dms"))
      (let* ((filter (tuatara.defaults::make-search-filter pattern))
             (matcher (tuatara.defaults::search-filter-matcher filter))
             (scan (least-seconds (lambda ()
                                    (let ((n 0))
                                      (tuatara.defaults::map-matcher-matches (lambda (s e m g)
                                                                               (declare (ignore s e m g))
                                                                               (incf n) nil)
                                                                             rope matcher 0
                                                                             (tuatara.text:rope-octet-length rope))
                                      n))))
             (filter-time (least-seconds (lambda () (tuatara.defaults::lines-matching (list filter) rope all nil)))))
        (true (< filter-time (+ 0.002 (* 3 scan))) "~a: filtered in ~,4fs, scanned in ~,4fs" pattern filter-time scan)))))

(define-test (search-filters json-path-cut-once)
  ;; a JSON Lines filter by a path of keys cuts the path once, not on every line
  (let* ((fields (tuatara.defaults::mode-record-fields (make-instance 'tuatara.defaults::jsonl-mode) nil))
         (each (tuatara.defaults::record-fields-each fields))
         (line "{\"user\": {\"id\": 7, \"name\": \"Hēmi \\\"H\\\"\"}}")
         (cuts 0))
    (sb-int:encapsulate 'uiop:split-string 'counted
                        (lambda (function &rest arguments) (incf cuts) (apply function arguments)))
    (unwind-protect
         (progn
           (dotimes (i 100)
             (is string= "7" (funcall each line (length line) "user.id" (lambda (s a z) (subseq s a z)))))
           (dotimes (i 100)
             (is string= "Hēmi \"H\"" (funcall each line (length line) "user.name" (lambda (s a z) (subseq s a z))))))
      (sb-int:unencapsulate 'uiop:split-string 'counted))
    (true (<= cuts 2) "two paths cut ~d times for 200 lines" cuts)
    (false (funcall each "{\"user\": " 9 "user.id" (lambda (s a z) (subseq s a z))))))

(defun json-line-value-read-whole (text field)
  "What a JSON Lines line TEXT gives for FIELD when the whole line is read as
JSON and the value looked up in what is read: the oracle of the JSON Lines filters."
  (let* ((object (handler-case (tuatara.text:json-read text) (tuatara.text:json-error () nil)))
         (value (and (hash-table-p object)
                     (multiple-value-bind (whole found) (gethash field object)
                       (if found
                           (tuatara.text:json-get whole)
                           (apply #'tuatara.text:json-get object (uiop:split-string field :separator ".")))))))
    (and value (if (stringp value) value (tuatara.text:json-write value)))))

(define-test (search-filters json-column-in-parallel)
  ;; a JSON Lines filter by a path of keys, worked out in pieces on all but two cores at once, tries
  ;; each line's own value: the same lines a line-by-line reading keeps, however the pieces start
  (let* ((text (with-output-to-string (o)
                 (dotimes (i 400)
                   (format o "{\"user\": {\"id\": ~d}, \"name\": \"~:[weka~;kiwi~]\"}~%" i (zerop (mod i 5))))))
         (rope (tuatara.text:string->rope text))
         (each (tuatara.defaults::record-fields-each
                (tuatara.defaults::mode-record-fields (make-instance 'tuatara.defaults::jsonl-mode) nil)))
         (filter (tuatara.defaults::make-search-filter "kiwi|^1"
                                                       :test (tuatara.defaults::field-line-matcher each "user.id")))
         (oracle (loop for line in (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))
                       count (cl-ppcre:scan "kiwi|^1" (json-line-value-read-whole line "user.id"))))
         (count nil))
    ;; the path is slow to cut, so every piece asks for it before the first has it
    (sb-int:encapsulate 'uiop:split-string 'slowed
                        (lambda (function &rest arguments) (sleep 0.05) (apply function arguments)))
    (unwind-protect
         (let ((tuatara.defaults::*filter-piece* 300))
           (setf count (nth-value 1 (tuatara.defaults::lines-matching-everywhere
                                     filter rope
                                     (runs-of (list (list 0 (tuatara.text:rope-octet-length rope)))) nil nil nil nil))))
      (sb-int:unencapsulate 'uiop:split-string 'slowed))
    (is = 111 oracle)
    (is = oracle count)))

(define-test (search-filters json-value-found-in-place)
  ;; a JSON Lines field is what reading the whole line finds, for every kind of value and line;
  ;; a string or a whole number is found in the line itself, nothing made for it
  (let* ((each (tuatara.defaults::record-fields-each
                (tuatara.defaults::mode-record-fields (make-instance 'tuatara.defaults::jsonl-mode) nil)))
         (lines (list "{\"id\": 7, \"name\": \"Hēmi\", \"ok\": true, \"no\": false, \"gone\": null}"
                      "{\"id\": -12, \"name\": \"tab\\there \\\"q\\\" \\u0041\\u00e9\\ud83d\\ude00 \\ud800x\"}"
                      "{\"id\": 1.50, \"size\": 2e3, \"neg\": -0, \"big\": 12345678901234567890}"
                      "{\"user\": {\"id\": 3, \"name\": {\"first\": \"Aroha\"}, \"tags\": [1, \"two\", {\"id\": 9}]}}"
                      "{\"user.id\": \"dotted key\", \"user\": {\"id\": 4}}"
                      "{\"user.id\": null, \"user\": {\"id\": 5}}"
                      "{\"id\": 1, \"id\": 2, \"user\": {\"id\": 6}, \"user\": 7}"
                      "{\"user\": 7, \"user\": {\"id\": 8}}"
                      "{\"n\\u0061me\": \"escaped key\", \"list\": [], \"obj\": {}, \"arr\": [1, [2, 3], {\"a\": null}]}"
                      "  {\"id\" : 10 ,\"name\":\"spaced\"}  "
                      "[1, 2, 3]" "7" "\"text\"" "" "{" "{\"id\": 1,}" "{\"id\": 01}" "{\"id\": 1} x"
                      "{\"id\": tru}" "{\"name\": \"bad \\x escape\"}" "{\"id\": 1.}" "{\"id\": -}" "{\"id\": 1e}"
                      (format nil "{\"name\": \"control ~c\"}" (code-char 1))
                      (format nil "{\"deep\": ~a1~a}"
                              (make-string 600 :initial-element #\[)
                              (make-string 600 :initial-element #\]))
                      (format nil "{\"long\": ~a}" (make-string 1200 :initial-element #\7))))
         (fields '("id" "name" "ok" "no" "gone" "size" "neg" "big" "user" "user.id" "user.name.first" "user.tags"
                   "user.name" "list" "obj" "arr" "deep" "long" "missing" "user.missing" "" "id.x")))
    (dolist (line lines)
      (dolist (field fields)
        (is equal (json-line-value-read-whole line field)
            (funcall each line (length line) field (lambda (s a z) (subseq s a z)))
            "~s of ~s" field line)))
    (let ((line "{\"id\": 1234, \"name\": \"Aroha Ngata\", \"user\": {\"id\": 42, \"city\": \"Ōtautahi\"}, \"ok\": true}"))
      (dolist (field '("id" "name" "user.id" "user.city" "ok"))
        (let ((made (least-bytes (lambda () (funcall each line (length line) field (lambda (s a z) (declare (ignore s a z)) t))) 1000)))
          (true (< made 16) "~,1f octets made for ~a of a line" made field))))))

(define-test (search-filters group-named-like-a-filter-refused)
  ;; a group whose name begins as a filter's mark does is refused in words, as
  ;; any pattern that cannot be read is, not a failure of the search
  (dolist (pattern (list (format nil "(?<~ax>)" tuatara.syntax::*filter-mark*)
                         (format nil "(?<~aiban-x>)" tuatara.syntax::*filter-mark*)
                         (format nil "(?<~adate-zz>)" tuatara.syntax::*filter-mark*)))
    (let ((words (handler-case (progn (tuatara.syntax:compile-regex pattern) nil)
                   (tuatara.syntax:pattern-refused (e) (tuatara.syntax:pattern-refused-words e)))))
      (true (and words (search "may not be named" words)) "~s: ~s" pattern words))))

(define-test (search-filters narrowed-text-made-as-far-as-known)
  ;; while the filters are still worked out, the list shown is made only as far as the entries from the top of
  ;; the window go, not over the whole list at each key typed
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "filter far")))
         (filtering (tuatara.defaults::list-filtering-made buffer))
         (n 20000)
         (text (format nil "~{entry ~d~%~}" (loop for i below n collect i)))
         (entries (coerce (loop for i below n collect (format nil "entry ~d" i)) 'simple-vector))
         (shown (make-array n :element-type 'bit :initial-element 0))
         (counted 0))
    (setf (sbit shown 0) 1 (sbit shown 1) 1
          (tuatara.defaults::list-filtering-source filtering) (tuatara.defaults::make-list-source text '() '() entries 0)
          (tuatara.defaults::list-filtering-shown filtering) shown
          (tuatara.defaults::list-filtering-due filtering) (list nil nil))
    (sb-int:encapsulate 'tuatara.text:string-octet-length 'counted
                        (lambda (function &rest arguments) (incf counted) (apply function arguments)))
    (unwind-protect
         (let ((made (tuatara.defaults::filtered-list-text filtering)))
           (true (search "entry 1" made))
           (false (search "entry 2" made)))
      (sb-int:unencapsulate 'tuatara.text:string-octet-length 'counted)
      (tuatara.buffer:kill-buffer buffer))
    (true (< counted 100))))

(define-test (search-filters top-entry-found-where-the-narrowed-list-keeps-it)
  ;; the narrowed list keeps where in the whole list each entry it shows is, so that the entry at the top of
  ;; the window is found there at each key typed, not looked for from the list's start
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "filter top")))
         (filtering (tuatara.defaults::list-filtering-made buffer))
         (n 10000)
         (text (format nil "~{entry ~d~%~}" (loop for i below n collect i)))
         (entries (coerce (loop for i below n collect (format nil "entry ~d" i)) 'simple-vector))
         (shown (make-array n :element-type 'bit :initial-element 0)))
    (setf (sbit shown 0) 1 (sbit shown 5000) 1 (sbit shown 9999) 1
          (tuatara.defaults::list-filtering-source filtering) (tuatara.defaults::make-list-source text '() '() entries 0)
          (tuatara.defaults::list-filtering-shown filtering) shown)
    (unwind-protect
         (multiple-value-bind (made spans buttons kept first-line) (tuatara.defaults::filtered-list-text filtering)
           (declare (ignore spans buttons))
           (is equalp #(0 5000 9999) (tuatara.defaults::list-filtering-shown-from filtering))
           (tuatara.buffer:buffer-insert buffer 0 made)
           (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-entries) (coerce kept 'simple-vector)
                 (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-first-line) first-line)
           (is = 9999 (tuatara.defaults::shown-entry-index buffer filtering entries
                                                           (tuatara.buffer:buffer-goto-line buffer (+ first-line 2)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (search-filters long-lines-let-a-stop-in)
  ;; a filter trying lines of its own way asks whether to stop as the octets pass, not only every 1024 lines,
  ;; so that a stop asked for after the first of many long lines ends the scan within two of them
  (let* ((line (make-string 300000 :initial-element #\a))
         (rope (tuatara.text:string->rope (format nil "~{~a~%~}" (make-list 6 :initial-element line))))
         (tried 0)
         (filter (tuatara.defaults::make-search-filter "b" :test (lambda (scanner text length)
                                                                   (declare (ignore scanner text length))
                                                                   (incf tried)
                                                                   nil))))
    (tuatara.defaults::lines-decoded filter rope
                                     (coerce (list 0 (tuatara.text:rope-octet-length rope)) '(vector fixnum)) nil
                                     :halt (lambda () (plusp tried)))
    (true (<= 1 tried 2) "~d long lines tried after the stop" tried)))

(define-test (search-filters whole-text-deleted-keeps-hidden-lines)
  ;; deleting the whole text is an edit of the lines filters hide, refused as any other; the whole text
  ;; swapped at once, as reading the file again, goes through
  (with-test-buffer (b "*delete-hidden*" :text (format nil "a~%b~%c~%"))
    (tuatara.display:hide-ranges b (make-array 2 :element-type 'fixnum :initial-contents '(1 4)))
    (let ((tuatara.buffer:*before-edit-functions* (list 'tuatara.defaults::guard-hidden-lines)))
      (fail (tuatara.buffer:buffer-delete b 0 (tuatara.buffer:buffer-size b)))
      (is string= (format nil "a~%b~%c~%") (tuatara.buffer:buffer-string b))
      (finish (tuatara.buffer:buffer-swap-text b (tuatara.text:string->rope (format nil "d~%"))
                                               (lambda (p bias) (declare (ignore bias)) (min p 2))
                                               (lambda (p bias) (declare (ignore bias)) (min p 6))))
      (is string= (format nil "d~%") (tuatara.buffer:buffer-string b)))))

;; a splice that puts text in a hidden line is refused as an insertion is, the text short or too large to
;; copy; one that puts whole lines after the hidden ones goes through
(define-test (search-filters splice-into-hidden-lines-refused)
  (with-test-buffer (b "*splice-hidden*" :text (format nil "a~%b~%c~%"))
    (tuatara.display:hide-ranges b (make-array 2 :element-type 'fixnum :initial-contents '(1 4)))
    (let ((tuatara.buffer:*before-edit-functions* (list 'tuatara.defaults::guard-hidden-lines)))
      (dolist (shown '(4096 2))
        (let ((tuatara.buffer::*spliced-octets-shown* shown))
          (fail (tuatara.buffer:buffer-splice b 3 3 (tuatara.text:string->rope "xyz")))
          (is string= (format nil "a~%b~%c~%") (tuatara.buffer:buffer-string b))))
      (let ((tuatara.buffer::*spliced-octets-shown* 2))
        (finish (tuatara.buffer:buffer-splice b 4 4 (tuatara.text:string->rope (format nil "~%d"))))))))

(define-test (search-filters undo-goes-through-hidden-lines)
  ;; undo and redo take back a change to the lines filters now hide, whatever command asks for them
  ;; (cursors-undo as well as undo)
  (with-test-buffer (b "*undo-hidden*" :text (format nil "a~%b~%c~%"))
    (tuatara.buffer:buffer-insert b 2 "x")
    (tuatara.display:hide-ranges b (make-array 2 :element-type 'fixnum :initial-contents '(1 4)))
    (let ((tuatara.buffer:*before-edit-functions* (list 'tuatara.defaults::guard-hidden-lines)))
      (finish (tuatara.buffer:buffer-undo b))
      (is string= (format nil "a~%b~%c~%") (tuatara.buffer:buffer-string b))
      (finish (tuatara.buffer:buffer-redo b))
      (is string= (format nil "a~%xb~%c~%") (tuatara.buffer:buffer-string b))
      ;; an edit of a hidden line is still refused
      (fail (tuatara.buffer:buffer-insert b 3 "y")))))

(define-test (search-filters csv-filter-after-a-byte-order-mark)
  ;; a CSV that begins with a byte-order mark, as Excel writes one: its first field is quoted all the same,
  ;; the header over two lines is one record, and a filter on the first column keeps that header whole and finds
  ;; the same records as in the file without the mark
  (dolist (mark (list (string (code-char #xfeff)) ""))
    (let ((text (format nil "~a\"i,d~%no\",name~%1,Aroha~%2,Hemi~%" mark)))
      (with-records (f buffer path) ((list "C-x / f $ 1 RET ^ 1 RET" :tick) :text text)
        (is equal (list (format nil "~a\"i,d" mark) "no\",name" "1,Aroha") (records-shown buffer) "~s" mark)
        (is equal (list (format nil "i,d~%no") "name") (tuatara.defaults::csv-header-names buffer))
        (let ((rope (tuatara.buffer:buffer-text buffer)))
          (is = (tuatara.text:rope-line-end rope (1+ (tuatara.text:rope-line-end rope 0)))
              (tuatara.defaults::csv-record-end rope 0 :delimiter 44) "~s" mark))))))

(define-test (search-filters list-of-filters-outlives-them)
  ;; the list of a file's filters, shown while the file leaves the mode they were made in, says there are none
  (with-records (f buffer path) ('() :text (format nil "name,place~%kiwi,Akaroa~%tui,Raglan~%"))
    (tuatara:add-search-filter buffer "kiwi")
    (let ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "filters"))))
      (unwind-protect
           (progn
             (setf (tuatara.buffer:buffer-local list 'tuatara.defaults::filtered-list) buffer)
             (is = 2 (length (tuatara.defaults::search-filters-key list)))
             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::special-mode)
             (false (tuatara.defaults::list-filtering buffer))
             (is equal '(nil) (tuatara.defaults::search-filters-key list))
             (tuatara.defaults::search-filters-render list buffer)
             (true (search "No filters" (tuatara.buffer:buffer-string list))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (search-filters toggled-apart-from-the-list-narrowed)
  ;; search-filter-toggle-apart in the list itself changes what a pattern running across lines leaves: in turn
  ;; it never reaches the line the filter before it left out, apart it is judged on the whole file; again, back
  (let ((keys "C-x / s k i w i RET C-x / s 3 \\ n t u i RET")
        (toggle (command-keys "search-filter-toggle-apart")))
    (with-records (f buffer path) ((list keys))
      (is equal '("name,place,count") (records-shown buffer)))
    (with-records (f buffer path) ((list (format nil "~a ~a" keys toggle)))
      (true (screen-showing f "Filters judged apart, each on the whole"))
      (is equal '("name,place,count" "kiwi,Akaroa,3") (records-shown buffer))
      (is string= *filter-test-records* (tuatara.buffer:buffer-string buffer)))
    (with-records (f buffer path) ((list (format nil "~a ~a ~a" keys toggle toggle)))
      (true (screen-showing f "Filters narrow in turn"))
      (is equal '("name,place,count") (records-shown buffer))))
  ;; in a buffer no filter narrows, it says so
  (multiple-value-bind (f editor) (run-keys (command-keys "search-filter-toggle-apart") :text "kiwi" :width 100)
    (is string= "kiwi" (session-text editor))
    (true (plusp (length (echo-text f))))))
