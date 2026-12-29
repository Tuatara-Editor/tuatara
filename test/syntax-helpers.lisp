;;;; test/syntax-helpers.lisp --- Tree-sitter: helpers kept, shared and ended, and what they are told.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

;; one match of one capture, for the first octet, repeated as a reply of
;; LIES-HEAPED-UP-REPLY gives it
(defparameter *one-match* (words 0 1 0 0 1 0))

(defun lies-heaped-up-reply (octets)
  "A helper's reply to a request for matches, OCTETS of matches of one capture
each, as many as fit in them: written by halves, not consed match by match."
  (let* ((match (length *one-match*))
         (reply (make-array (* match (floor octets match)) :element-type '(unsigned-byte 8))))
    (replace reply *one-match*)
    (loop for done = match then (* 2 done)
          while (< done (length reply))
          do (replace reply reply :start1 done :end2 done))
    reply))

(define-test (syntax lying-matches-cost-little)
  ;; a reply of more matches than were asked for the part ends its helper at
  ;; once, however large the text: one as large as a reply may be, for ten
  ;; octets of a text of 4 MB, is not read; matches whose tests would read the
  ;; whole text over and over fail those tests past what they may read, at once
  (let* ((grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar "((identifier) @name (#match? @name \"^x\"))"))
         (rope (tuatara.text:string->rope (make-string (* 4 1024 1024) :initial-element #\x)))
         (bytes (tuatara.text:rope-octet-length rope))
         (heaped (lies-heaped-up-reply (- tuatara.syntax::+reply-most+ 1024))))
    (dolist (case (list (list 5000 10) (list (floor (length heaped) (length *one-match*)) 1) (list 100 bytes)))
      (destructuring-bind (matches width) case
        (let ((reply (if (= width 1)
                         heaped
                         (apply #'concatenate '(vector (unsigned-byte 8))
                                (loop repeat matches collect (words 0 1 0 0 width 0)))))
              (seen 0) ended (began (get-internal-real-time)))
          (call-with-fake-helper
           (lambda (fd how body) (declare (ignore how body)) (fake-send fd 1 0 reply))
           (lambda (helper)
             (setf (gethash (tuatara.syntax::query-number query) (tuatara.syntax::helper-queries helper)) t)
             (setf began (get-internal-real-time))
             (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                 (declare (ignore pattern captures count))
                                                 (incf seen))
                                               query (tuatara.syntax::%make-tree helper 1) rope 0 10 :partial t)
             (setf ended (tuatara.syntax:helper-ended helper))))
          (if (< width bytes)
              (is eq :broken ended "~s" (list (length reply) width))
              (progn (false ended) (is = 0 seen)))
          (true (< seen (min matches 5000)) "~d matches taken" seen)
          ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
          (true (< (tuatara.runtime:seconds-since began) 2)))))))

;; a Python name a.a.a ... 100,000 deep: every one of its parts holds the
;; first line, and matches there, its name captured at its end, far past it
(defparameter *deep-attributes*
  (with-output-to-string (s)
    (write-string "x = a" s)
    (dotimes (i 100000) (write-string ".a" s))
    (terpri s))
  "A Python line of an attribute chain 100,000 deep.")

(define-test (syntax matches-left-out-are-counted)
  ;; matches touching the part asked about only where nothing is captured are
  ;; left out, but counted: past four times the most taken, the part has too
  ;; many, and the helper stops looking
  (let ((noted 0) (seen 0))
    (multiple-value-bind (tree rope parser) (parse-string "python" *deep-attributes*)
      (sb-int:encapsulate 'tuatara.syntax::too-many-matches 'counted
                          (lambda (function &rest arguments) (incf noted) (apply function arguments)))
      (unwind-protect
           (let ((query (tuatara.syntax:compile-query (tuatara.syntax:find-grammar "python")
                                                      "(attribute attribute: (identifier) @property)")))
             (true tree)
             (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                 (declare (ignore pattern captures count))
                                                 (incf seen))
                                               query tree rope 0 10 :partial t)
             (is = 1 noted "the part had too many")
             (is = 0 seen)
             (true (tuatara.syntax:helper-alive (tuatara.syntax::tree-helper tree))))
        (sb-int:unencapsulate 'tuatara.syntax::too-many-matches 'counted)
        (release-parse tree parser)))))

(define-test (syntax quick-matches-on-a-thread-that-must-not-wait)
  ;; a part of one line of the name 100,000 deep, asked on a thread that must
  ;; not wait, as a command on the editor's own asks it: given up on within
  ;; a few milliseconds, the helper kept; colours leave the part without its
  ;; matches, anything else is refused, never handed what was found
  (let ((noted 0) (seen 0))
    (multiple-value-bind (tree rope parser) (parse-string "python" *deep-attributes*)
      (sb-int:encapsulate 'tuatara.syntax::too-many-matches 'counted
                          (lambda (function &rest arguments) (incf noted) (apply function arguments)))
      (unwind-protect
           (let ((query (tuatara.syntax:compile-query (tuatara.syntax:find-grammar "python")
                                                      "(attribute attribute: (identifier) @property)")))
             (true tree)
             ;; the query given to the helper first, as it is once a buffer is coloured
             (tuatara.syntax::ensure-query (tuatara.syntax::tree-helper tree) query)
             (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p
                                                                (this-thread-only)))
                   (started (monotonic-seconds)))
               (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                   (declare (ignore pattern captures count))
                                                   (incf seen))
                                                 query tree rope 0 10 :partial t)
               (true (< (- (monotonic-seconds) started) 0.2) "~,3f s"
                     (- (monotonic-seconds) started))
               (fail (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                         (declare (ignore pattern captures count))
                                                         (incf seen))
                                                       query tree rope 0 10)
                     'tuatara.syntax:matches-given-up))
             (is = 2 noted)
             (is = 0 seen)
             (true (tuatara.syntax:helper-alive (tuatara.syntax::tree-helper tree))))
        (sb-int:unencapsulate 'tuatara.syntax::too-many-matches 'counted)
        (release-parse tree parser)))))

(define-test (syntax quick-matches-held-to-their-time)
  ;; the same short line two million times, every one a match of the whole
  ;; text, far below the most taken for it: on a thread that must not wait
  ;; the matches stop at *QUICK-MATCHES-TIME*, not at a count
  (let ((noted 0))
    (multiple-value-bind (tree rope parser)
        (parse-string "python" (with-output-to-string (s) (dotimes (i 2000000) (write-line "a" s))))
      (sb-int:encapsulate 'tuatara.syntax::too-many-matches 'counted
                          (lambda (function &rest arguments) (incf noted) (apply function arguments)))
      (unwind-protect
           (let ((query (tuatara.syntax:compile-query (tuatara.syntax:find-grammar "python") "(identifier) @name"))
                 (octets (tuatara.text:rope-octet-length rope)))
             (true tree)
             (tuatara.syntax::ensure-query (tuatara.syntax::tree-helper tree) query)
             ;; two million matches are well within the most taken for the whole text
             (true (> (tuatara.syntax::most-matches 0 octets) (* 4 2000000)))
             (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p
                                                                (this-thread-only)))
                   (tuatara.syntax::*quick-matches-time* 0.03)
                   (started (monotonic-seconds)))
               (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                   (declare (ignore pattern captures count)))
                                                 query tree rope 0 octets :partial t)
               (true (< (- (monotonic-seconds) started) 0.5) "~,3f s"
                     (- (monotonic-seconds) started)))
             (is = 1 noted "the matches stopped at their time"))
        (sb-int:unencapsulate 'tuatara.syntax::too-many-matches 'counted)
        (release-parse tree parser)))))

(defun python-docstring-text (octets)
  "Python text of about OCTETS octets, nearly all of them a docstring of a
word on each line, in a function first."
  (with-output-to-string (s)
    (format s "def first():~%    \"\"\"~%")
    (dotimes (i (floor octets 11)) (format s "    Words.~%"))
    (format s "    \"\"\"~%    return 1~%")))

(defun python-docstring-buffer ()
  "A buffer holding PYTHON-DOCSTRING-TEXT of 150 KB, its own helper started
and Python's rules compiled."
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*docstring*")
                                            :text (python-docstring-text (* 150 1024)))))
    (true (tuatara.syntax:buffer-helper buffer))
    (true (funcall (tuatara.defaults::injection-resolver :rich 3) "python"))
    buffer))

(defun docstring-middle (text &optional (lines 0))
  "Where the line LINES after the one seven eighths into TEXT, ASCII, begins
and ends, as two values: in a 150 KB text, far enough in that the part read
around it (INJECTION-WINDOW) begins inside the docstring."
  (let ((at (1+ (or (position #\Newline text :end (floor (* 7 (length text)) 8) :from-end t) -1))))
    (dotimes (i lines) (setf at (1+ (position #\Newline text :start at))))
    (values at (1+ (position #\Newline text :start at)))))

(defun docstring-middle-colours (buffer &optional (lines 0))
  "The colours of the line LINES after the one DOCSTRING-MIDDLE finds in
BUFFER's text, inside its docstring, read as Python as a text in another language in
it, from as far around as INJECTION-WINDOW says, with what is kept for those
\(CALL-WITH-INJECTIONS-KEPT) for its text as it is now, on a thread taken
for the editor's; true as a second value while work on them goes on in the
background or the colours are not final."
  (let ((tuatara.syntax:*helper* (tuatara.syntax:buffer-helper buffer))
        (tuatara.syntax:*parsing-buffer* buffer)
        (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)))
        (rope (tuatara.buffer:buffer-text buffer))
        (resolve (tuatara.defaults::injection-resolver :rich 3)))
    (multiple-value-bind (start end) (docstring-middle (tuatara.text:rope-string rope) lines)
      (multiple-value-bind (from to) (tuatara.syntax:injection-window rope start end)
        (tuatara.syntax:call-with-injections-kept
         buffer (tuatara.buffer:buffer-version buffer)
         (lambda (round)
           (declare (ignore round))
           (copy-tree (tuatara.syntax:language-highlights resolve "python" (list (cons from to))
                                                          rope start end))))))))

(defun colouring-job (buffer)
  "The work in the background on the texts in other languages of BUFFER when
it works out colours, else NIL."
  (let* ((kept (tuatara.buffer:buffer-local buffer :injections-kept))
         (job (and kept (tuatara.syntax::injections-kept-job kept))))
    (and job (some #'rest (tuatara.syntax::injected-parse-items job)) job)))

(defun docstring-coloured-later (buffer &optional (seconds 30))
  "Ask for the colours of DOCSTRING-MIDDLE-COLOURS of BUFFER until they are
final, for at most SECONDS: the colours, and true as a second value when
they were worked out in the background on the way."
  (let ((deadline (tuatara.runtime:deadline-in seconds)) (later nil))
    (loop
      (multiple-value-bind (colours pending) (docstring-middle-colours buffer)
        (when (colouring-job buffer) (setf later t))
        (when (or (not pending) (tuatara.runtime:deadline-passed-p deadline))
          (return (values colours later))))
      (sleep 0.02))))

(define-test (syntax colours-worked-out-in-the-background)
  ;; near the end of a Python text 150 KB long, inside its docstring, read
  ;; from within it: honest code thousands deep whose matches
  ;; take longer than the editor's thread is given, so worked out in the
  ;; background, shown once ready and kept, the next frame asking the helper
  ;; nothing, nor a frame scrolled by a few lines
  (let ((tuatara.syntax::*quick-matches-time* 0.005)
        (buffer (python-docstring-buffer))
        (asked 0))
    (unwind-protect
         (multiple-value-bind (colours later) (docstring-coloured-later buffer)
           (true later "coloured in the background")
           (true colours "the middle line coloured")
           (sb-int:encapsulate 'tuatara.syntax::call-send 'counted
                               (lambda (function &rest arguments) (incf asked) (apply function arguments)))
           (unwind-protect
                (progn
                  (multiple-value-bind (again pending) (docstring-middle-colours buffer)
                    (is equal colours again)
                    (false pending))
                  (multiple-value-bind (scrolled pending) (docstring-middle-colours buffer 5)
                    (true scrolled "the line five down coloured")
                    (false pending)
                    (false (colouring-job buffer))))
             (sb-int:unencapsulate 'tuatara.syntax::call-send 'counted))
           (is = 0 asked "helper asked"))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax colours-from-the-background-dropped-when-stale)
  ;; colours being worked out in the background for a text since changed, or
  ;; for a buffer since killed, are not kept, and nothing waits on them
  (let ((tuatara.syntax::*quick-matches-time* 0.005) (placed 0))
    (sb-int:encapsulate 'tuatara.syntax::keep-placed 'counted
                        (lambda (function &rest arguments) (incf placed) (apply function arguments)))
    (dolist (how '(:edited :killed))
      (let ((buffer (python-docstring-buffer))
            (killed nil))
        (unwind-protect
             (let ((deadline (tuatara.runtime:deadline-in 30)))
               (loop until (or (colouring-job buffer) (tuatara.runtime:deadline-passed-p deadline))
                     do (docstring-middle-colours buffer) (sleep 0.02))
               (let ((job (colouring-job buffer))
                     (kept (tuatara.buffer:buffer-local buffer :injections-kept)))
                 (true job "~a: coloured in the background" how)
                 (when job
                   (ecase how
                     (:edited
                      ;; a line put in at the top, and the text drawn again once the work is done:
                      ;; the colours of the text before are let go
                      (tuatara.buffer:buffer-insert buffer 0 (format nil "# new~%"))
                      (sb-thread:join-thread (tuatara.syntax::injected-parse-thread job) :timeout 30 :default nil)
                      (true (tuatara.syntax::injected-parse-finished job))
                      (docstring-middle-colours buffer)
                      (false (eq job (tuatara.syntax::injections-kept-job kept)))
                      (is = 0 placed "colours kept"))
                     (:killed
                      (tuatara.buffer:kill-buffer buffer)
                      (setf killed t)
                      (false (tuatara.buffer:buffer-local buffer :injections-kept))
                      (false (tuatara.syntax::injections-kept-job kept))
                      (sb-thread:join-thread (tuatara.syntax::injected-parse-thread job) :timeout 30 :default nil)
                      (true (tuatara.syntax::injected-parse-finished job))
                      (is = 0 placed "colours kept"))))))
          (unless killed (tuatara.buffer:kill-buffer buffer)))))
    (sb-int:unencapsulate 'tuatara.syntax::keep-placed 'counted)))

(define-test (syntax failed-colours-said-and-tried-again)
  ;; the colours of a text failing in the background the first time: said in
  ;; the debug log, not kept as final, worked out again and shown
  (let ((tuatara.syntax::*quick-matches-time* 0.005)
        (debug tuatara.runtime::*debug-on*)
        (buffer (python-docstring-buffer))
        (failing t) (said 0))
    ;; debug mode on for the thread doing the work too
    (setf tuatara.runtime::*debug-on* t)
    (sb-int:encapsulate 'tuatara.syntax::later-colours 'failing
                        (lambda (function &rest arguments)
                          (when (shiftf failing nil) (error "a failure made by the test"))
                          (apply function arguments)))
    ;; the failure said in the debug log, debug mode on
    (sb-int:encapsulate 'tuatara.runtime::queue-debug-report 'counted
                        (lambda (function topic &rest arguments)
                          (declare (ignore function arguments))
                          (when (eq topic :job) (incf said))))
    (unwind-protect
         (multiple-value-bind (colours later) (docstring-coloured-later buffer)
           (false failing)
           (true later)
           (true colours "coloured once tried again")
           (true (plusp said) "the failure said"))
      (sb-int:unencapsulate 'tuatara.syntax::later-colours 'failing)
      (sb-int:unencapsulate 'tuatara.runtime::queue-debug-report 'counted)
      (setf tuatara.runtime::*debug-on* debug)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax trees-let-go-when-work-fails)
  ;; work in the background that fails after parsing texts lets go of the
  ;; trees it made
  (let* ((rope (tuatara.text:string->rope (format nil "x = 1~%y = 2~%")))
         (grammar (tuatara.syntax:find-grammar "python"))
         (helper (tuatara.syntax:kept-helper :shared))
         (parse (tuatara.syntax::make-layer-work :grammar grammar :ranges (list (cons 0 6)) :key (list "python" 0)))
         (colour (tuatara.syntax::make-layer-work :grammar grammar :ranges (list (cons 6 12)) :key (list "python" 6)))
         (made '()) (freed '()))
    (sb-int:encapsulate 'tuatara.syntax::parse-texts 'made
                        (lambda (function &rest arguments)
                          (let ((trees (apply function arguments)))
                            (loop for (tree) in trees when tree do (push tree made))
                            trees)))
    (sb-int:encapsulate 'tuatara.syntax:free-tree 'freed
                        (lambda (function tree) (push tree freed) (funcall function tree)))
    (sb-int:encapsulate 'tuatara.syntax::later-colours 'failing
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (error "a failure made by the test")))
    (unwind-protect
         (progn
           (fail (tuatara.syntax::injected-results (tuatara.syntax::make-injected-parse 0 helper rope nil)
                                                   rope (list (list parse) (list colour nil 6 12)) helper))
           (true made "a text parsed")
           (true (every (lambda (tree) (member tree freed)) made) "its tree let go"))
      (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'made)
      (sb-int:unencapsulate 'tuatara.syntax:free-tree 'freed)
      (sb-int:unencapsulate 'tuatara.syntax::later-colours 'failing))))

(define-test (syntax texts-kept-for-one-syntax-tree)
  ;; what is kept for the texts in other languages of a buffer is for its
  ;; syntax tree as it was: another tree, whose generations count afresh,
  ;; finds none of it
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*one-tree*") :text "x")))
    (unwind-protect
         (flet ((table-count ()
                  (tuatara.syntax:call-with-injections-kept
                   buffer 0 (lambda (round) (declare (ignore round))
                              (hash-table-count tuatara.syntax::*injected-trees*)))))
           (is = 0 (table-count))
           (setf (gethash (list "python" '((0 . 1))) (tuatara.syntax::injections-kept-table
                                                      (tuatara.buffer:buffer-local buffer :injections-kept)))
                 :kept)
           (is = 1 (table-count))
           (setf (tuatara.buffer:buffer-local buffer :syntax) (tuatara.syntax::%make-syntax nil nil nil))
           (is = 0 (table-count) "a new syntax tree, generation 0 again"))
      (setf (tuatara.buffer:buffer-local buffer :syntax) nil)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax texts-kept-for-one-kind-of-count)
  ;; what is kept for the texts in other languages of a buffer counted by its
  ;; tree's generations is not used for its versions, nor the other way round
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*one-kind*") :text "x")))
    (unwind-protect
         (flet ((table-count (kind)
                  (tuatara.syntax:call-with-injections-kept
                   buffer 0 (lambda (round) (declare (ignore round))
                              (hash-table-count tuatara.syntax::*injected-trees*))
                   :kind kind)))
           (is = 0 (table-count :tree))
           (setf (gethash (list "python" '((0 . 1))) (tuatara.syntax::injections-kept-table
                                                      (tuatara.buffer:buffer-local buffer :injections-kept)))
                 :kept)
           (is = 1 (table-count :tree))
           (is = 0 (table-count :version) "counted by versions"))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax failed-parse-taken-in-for-its-text)
  ;; texts that failed to parse in the background, taken in for the text as it
  ;; is: noted as failed for the buffer and kept as not parsed
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*failed-parse*") :text "x"))
         (kept (tuatara.syntax::buffer-injections buffer))
         (grammar (tuatara.syntax::make-grammar "no-such-grammar-made-by-a-test" #() #()))
         (key (list "nosuch" '((0 . 1))))
         (job (tuatara.syntax::make-injected-parse 0 nil (tuatara.buffer:buffer-text buffer) nil)))
    (unwind-protect
         (progn
           (setf (tuatara.syntax::injected-parse-items job)
                 (list (list (tuatara.syntax::make-layer-work :grammar grammar :key key :ranges '((0 . 1))))))
           (with-functions-replaced ((tuatara.syntax::parse-texts (lambda (&rest arguments)
                                                                    (declare (ignore arguments))
                                                                    (error 'storage-condition))))
             (true (tuatara.syntax::start-injected-parse kept job))
             (true (tuatara.syntax::take-in-injected-parse kept 0 :wait 5)))
           (multiple-value-bind (tree known) (gethash key (tuatara.syntax::injections-kept-table kept))
             (false tree)
             (true known))
           (true (member "no-such-grammar-made-by-a-test" (tuatara.syntax::faulted-names buffer) :test #'equal)))
      (tuatara.buffer:kill-buffer buffer))))

(defun asked-once (helper)
  "The status of one request asked of HELPER (CALL-SEND), :DEAD when it
ended, or NIL when no connection to it could be had."
  (tuatara.syntax::with-call (call helper tuatara.syntax::+op-has-error+)
    (tuatara.syntax::call-u32 call 1)
    (tuatara.syntax::call-send call)))

(define-test (syntax helper-of-another-protocol-not-used)
  ;; a helper just started is known by the protocol it wrote first, read once
  ;; its first reply comes: another number, or none, and the reply is not
  ;; taken, the helper ended as stale and its program not started again until
  ;; written anew, unless the time it was written is not known
  (with-test-directory (directory)
    (let ((program (merge-pathnames "tuatara-syntax-helper" directory))
          (gone (merge-pathnames "gone" directory))
          (version (lambda (protocol) (words 4 0 tuatara.syntax::+op-version+ protocol)))
          (before tuatara.syntax::**stale-helper-programs**))
      (with-open-file (o program :direction :output) (write-string "" o))
      (unwind-protect
           (dolist (case (list (list (funcall version tuatara.syntax::+helper-protocol+) 0 program)
                               (list (funcall version (1+ tuatara.syntax::+helper-protocol+)) :dead program)
                               (list nil :dead program)
                               (list nil :dead gone)))
             (destructuring-bind (first expected path) case
               (setf tuatara.syntax::**stale-helper-programs** before)
               (call-with-fake-helper
                (lambda (fd how body) (declare (ignore how body)) (fake-send fd 1 0 (words 0)))
                (lambda (helper)
                  (setf (tuatara.syntax::helper-program helper) path)
                  (is eql expected (asked-once helper) "~s" case)
                  (is eq (if (eql expected 0) nil :stale) (tuatara.syntax:helper-ended helper))
                  (is eq (and (eql expected :dead) (eq path program))
                      (tuatara.syntax::stale-helper-program-p path)))
                :first-message first)))
        (setf tuatara.syntax::**stale-helper-programs** before)))))

(define-test (syntax helper-not-stale-without-a-reply)
  ;; no connection to be had to a helper just started: nothing is asked, and
  ;; it is not taken for one of another protocol
  (let ((before tuatara.syntax::**stale-helper-programs**))
    (call-with-fake-helper
     (lambda (fd how body) (declare (ignore how body)) (fake-send fd 1 0 (words 0)))
     (lambda (helper)
       (sb-int:encapsulate 'tuatara.syntax::take-call 'none (constantly nil))
       (unwind-protect
            (progn (false (asked-once helper))
                   (true (tuatara.syntax:helper-alive helper))
                   (true (eq before tuatara.syntax::**stale-helper-programs**)))
         (sb-int:unencapsulate 'tuatara.syntax::take-call 'none)))
     :first-message nil)))

(define-test (syntax ended-helper-not-taken-for-stale)
  ;; a helper ended before its first reply was checked: its first connection,
  ;; closed and its number perhaps another's, is not read, and its program not
  ;; taken for one of another protocol
  (with-test-directory (directory)
    (let ((program (merge-pathnames "tuatara-syntax-helper" directory))
          (before tuatara.syntax::**stale-helper-programs**))
      (with-open-file (o program :direction :output) (write-string "" o))
      (unwind-protect
           (call-with-fake-helper
            (lambda (fd how body) (declare (ignore how body)) (fake-send fd 1 0 (words 0)))
            (lambda (helper)
              (setf (tuatara.syntax::helper-program helper) program)
              (tuatara.syntax::end-helper helper :stopped)
              (false (tuatara.syntax::helper-protocol-checked-p helper))
              (false (tuatara.syntax::stale-helper-program-p program)))
            :first-message nil)
        (setf tuatara.syntax::**stale-helper-programs** before)))))

(define-test (syntax own-helper-started-without-asking)
  ;; a helper started on a thread that must not wait, as the editor's own, is
  ;; asked nothing there as it starts
  (let ((here sb-thread:*current-thread*) (asked-here 0) (helper nil)
        (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
    (sb-int:encapsulate 'tuatara.syntax::call-send 'counted
                        (lambda (function &rest arguments)
                          (when (eq sb-thread:*current-thread* here) (incf asked-here))
                          (apply function arguments)))
    (unwind-protect
         (progn
           (loop repeat 50
                 do (setf helper (tuatara.syntax::start-own-helper :at-once t))
                 until (tuatara.syntax::helper-p helper)
                 do (sleep 0.1))
           (true (tuatara.syntax::helper-p helper))
           (is = 0 asked-here))
      (sb-int:unencapsulate 'tuatara.syntax::call-send 'counted)
      (when (tuatara.syntax::helper-p helper)
        (tuatara.syntax::stop-helper helper)))))

(define-test (syntax periodic-matches-held-to-their-time)
  ;; the same short line two million times, every one a match: the matches of
  ;; the whole text stop at their time, the clock read every few matches as
  ;; well as by the cursor's own checks, which may all fall on matches
  (let ((noted 0))
    (multiple-value-bind (tree rope parser)
        (parse-string "python" (with-output-to-string (s) (dotimes (i 2000000) (write-line "a" s))))
      (sb-int:encapsulate 'tuatara.syntax::too-many-matches 'counted
                          (lambda (function &rest arguments) (incf noted) (apply function arguments)))
      (unwind-protect
           (let* ((query (tuatara.syntax:compile-query (tuatara.syntax:find-grammar "python") "(identifier) @name"))
                  (octets (tuatara.text:rope-octet-length rope))
                  ;; the time given: half the editor's wait, a second a megabyte more
                  (given (/ (tuatara.syntax::matches-limits (+ 0.2 (/ octets (* 1024 1024)))) 1000))
                  (started (get-internal-real-time)))
             (true tree)
             (let ((tuatara.syntax:*syntax-helper-wait* 0.2))
               (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                   (declare (ignore pattern captures count)))
                                                 query tree rope 0 octets :partial t))
             (is = 1 noted "the matches stopped at their time")
             (true (< (tuatara.runtime:seconds-since started) (+ given 1)) "~,1f s for ~,1f s given"
                   (tuatara.runtime:seconds-since started) given)
             (true (tuatara.syntax:helper-alive (tuatara.syntax::tree-helper tree))))
        (sb-int:unencapsulate 'tuatara.syntax::too-many-matches 'counted)
        (release-parse tree parser)))))

(define-test (syntax helper-ended-without-waiting-on-the-editors-thread)
  ;; a helper found dead by a question asked on the editor's thread is ended there, its end waited for elsewhere
  (let ((waits '())
        (process (sb-ext:run-program (tuatara.io:find-program "sleep") '("20") :wait nil))
        (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)
                                                     'tuatara.syntax:host-say-helper-ended (constantly nil))))
    (sb-int:encapsulate 'tuatara.io:end-sandbox 'noted
                        (lambda (function process &rest keys)
                          (push (getf keys :wait t) waits)
                          (apply function process keys)))
    (unwind-protect
         (multiple-value-bind (fd other) (sb-posix:pipe)
           (sb-posix:close other)
           (tuatara.syntax::end-helper (tuatara.syntax::%make-helper process fd '() :own) :crashed)
           (is equal '(nil) waits)
           (true (tuatara.runtime:wait-until (lambda () (not (sb-ext:process-alive-p process))) 5)))
      (sb-int:unencapsulate 'tuatara.io:end-sandbox 'noted)
      (ignore-errors (sb-ext:process-kill process sb-unix:sigkill)))))

(define-test (syntax one-helper-for-a-buffer)
  ;; threads asking at once for a buffer's helper all get the one helper
  (let ((buffer (tuatara.buffer:make-buffer "*one-helper*" :text "fn main() {}"))
        (got '()) (lock (sb-thread:make-mutex)))
    (unwind-protect
         (let ((threads (loop repeat 4
                              collect (sb-thread:make-thread
                                       (lambda ()
                                         (let ((helper (tuatara.syntax:buffer-helper buffer)))
                                           (sb-thread:with-mutex (lock) (push helper got))))))))
           (mapc #'sb-thread:join-thread threads)
           (is = 4 (length got))
           (is = 1 (length (remove-duplicates got)))
           (is = 1 (count buffer tuatara.syntax::**helpers** :key #'tuatara.syntax::helper-buffer)))
      (tuatara.buffer:kill-buffer buffer))
    ;; killed, its helper ends, and none is started for it after
    (is = 0 (count buffer tuatara.syntax::**helpers** :key #'tuatara.syntax::helper-buffer))
    (false (tuatara.syntax:buffer-helper buffer))))

(define-test (syntax a-file-counts-once-however-often-opened)
  ;; a grammar going wrong on one file opened again and again is still one
  ;; text, not one more each time: no language is turned off for all by it
  (let ((grammar (tuatara.syntax:find-grammar "rust"))
        (buffers '()))
    (clrhash tuatara.syntax::**grammar-faults**)
    (unwind-protect
         (progn
           (dotimes (i 4)
             (let ((buffer (tuatara.buffer:make-buffer (format nil "*same-file-~d*" i) :text "fn main() {}")))
               (setf (tuatara.buffer:buffer-file buffer) "/nonexistent/evidence/same.rs")
               (push buffer buffers)
               (tuatara.syntax::grammar-went-wrong grammar buffer :crashed)))
           (false (tuatara.syntax:grammar-faulted grammar))
           (true (every (lambda (buffer) (tuatara.syntax::grammar-off-p grammar buffer)) buffers)))
      (mapc #'tuatara.buffer:kill-buffer buffers)
      (clrhash tuatara.syntax::**grammar-faults**)
      (setf (tuatara.syntax:grammar-faulted grammar) nil))))

(define-test (syntax one-kept-helper-of-a-kind)
  ;; threads asking at once for the helper kept for all start one of it
  (with-test-directory (directory)
    (let* ((directories (cons (namestring directory) (tuatara.syntax:grammar-directories)))
           (got '()) (lock (sb-thread:make-mutex)))
      (unwind-protect
           (let ((threads (loop repeat 4
                                collect (sb-thread:make-thread
                                         (lambda ()
                                           (let* ((tuatara.syntax:*grammar-directories* directories)
                                                  (helper (tuatara.syntax:kept-helper :shared)))
                                             (sb-thread:with-mutex (lock) (push helper got))))))))
             (mapc #'sb-thread:join-thread threads)
             (is = 1 (length (remove-duplicates got)))
             (is = 1 (count-if (lambda (helper) (and (eq :shared (tuatara.syntax:helper-kind helper))
                                                     (equal directories (tuatara.syntax::helper-directories helper))))
                               tuatara.syntax::**helpers**)))
        (dolist (helper (copy-list tuatara.syntax::**helpers**))
          (when (equal directories (tuatara.syntax::helper-directories helper))
            (tuatara.syntax::stop-helper helper)))))))

(define-test (syntax editor-thread-never-waits-for-a-start)
  ;; on a thread that must not wait, a helper kept for all that is not
  ;; running is started in the background, NIL given at once meanwhile
  (with-test-directory (directory)
    (let ((directories (cons (namestring directory) (tuatara.syntax:grammar-directories))))
      (unwind-protect
           (let ((tuatara.syntax:*grammar-directories* directories))
             (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)))
                   (asking sb-thread:*current-thread*)
                   (started-by '()))
               ;; where each start is made: never on the thread that asked
               (sb-int:encapsulate 'tuatara.syntax::start-helper 'note-thread
                                   (lambda (function &rest arguments)
                                     (push sb-thread:*current-thread* started-by)
                                     (apply function arguments)))
               (unwind-protect
                    (progn
                      (false (tuatara.syntax:kept-helper :rules))
                      (true (loop repeat 500
                                  thereis (tuatara.syntax::known-kept-helper (cons :rules directories))
                                  do (sleep 0.01)))
                      (true started-by)
                      (false (member asking started-by)))
                 (sb-int:unencapsulate 'tuatara.syntax::start-helper 'note-thread))))
        (dolist (helper (copy-list tuatara.syntax::**helpers**))
          (when (equal directories (tuatara.syntax::helper-directories helper))
            (tuatara.syntax::stop-helper helper)))))))

(define-test (syntax a-link-lends-no-trust)
  ;; a file reached through a link inside a project you trust is parsed as
  ;; the file it really is, outside it
  (with-test-directory (trusted)
    (with-test-directory (elsewhere)
      (let ((tuatara-user:*untrusted-directories* '())
            (inside (namestring (merge-pathnames "inside.rs" trusted)))
            (outside (namestring (merge-pathnames "evidence.rs" elsewhere)))
            (link (namestring (merge-pathnames "link.rs" trusted))))
        (ensure-directories-exist (merge-pathnames ".git/" trusted))
        (dolist (path (list inside outside)) (with-open-file (o path :direction :output) (write-line "fn f() {}" o)))
        (sb-posix:symlink outside link)
        (flet ((trusted-p (path)
                 (let ((buffer (tuatara.buffer:make-buffer (format nil "*trust ~a*" path) :text "")))
                   (unwind-protect
                        (progn (setf (tuatara.buffer:buffer-file buffer) path)
                               (tuatara.defaults::buffer-in-trusted-project-p buffer))
                     (tuatara.buffer:kill-buffer buffer)))))
          (true (trusted-p inside))
          (false (trusted-p link)))))))

(define-test (syntax counts-checked-before-anything-made)
  ;; a reply to compiling rules naming more captures than the rules have,
  ;; or a grammar of more node types than tree-sitter can number, is
  ;; refused before anything is made of it
  (let ((grammar (tuatara.syntax:find-grammar "rust")))
    (dolist (case (list (list :rules (words 0 #x7ffffff)) (list :grammar (words 1 #x7ffffff))))
      (destructuring-bind (kind reply) case
        (let (ended (before (bytes-consed)))
          (call-with-fake-helper
           (lambda (fd how body) (declare (ignore how body)) (fake-send fd 1 0 reply))
           (lambda (helper)
             (let ((tuatara.syntax:*grammar-directories* (list "/nonexistent/fake-counts/")))
               (sb-thread:with-mutex (tuatara.syntax::**helpers-lock**)
                 (push (cons (cons :rules (tuatara.syntax:grammar-directories)) helper)
                       tuatara.syntax::**kept-helpers**))
               (unwind-protect
                    (handler-case (if (eq kind :rules)
                                      (tuatara.syntax::compile-query-text grammar "(identifier) @name")
                                      (tuatara.syntax::load-grammar "fake"))
                      (tuatara.syntax:query-error () nil))
                 (sb-thread:with-mutex (tuatara.syntax::**helpers-lock**)
                   (setf tuatara.syntax::**kept-helpers** (remove helper tuatara.syntax::**kept-helpers** :key #'cdr)))))
             (setf ended (tuatara.syntax:helper-ended helper))))
          (is eq :broken ended "~s" kind)
          (true (< (- (bytes-consed) before) (* 64 1024 1024)) "~s" kind))))))

(define-test (syntax reset-refused-while-parsing)
  ;; a parser is not reset, nor deleted under it, while it parses on
  ;; another connection
  (call-with-misbehaving-grammar
   (lambda (grammar directory)
     (declare (ignore directory))
     (let ((tuatara.syntax:*syntax-helper-wait* 1))
       (call-with-own-helper
        (lambda (helper)
          (let* ((parser (tuatara.syntax:make-parser grammar helper))
                 (parsing (sb-thread:make-thread
                           (lambda ()
                             (tuatara.syntax:parse-rope parser (tuatara.text:string->rope "abc !l def") :limit 2)))))
            (sleep 0.3)
            (tuatara.syntax::with-call (call helper tuatara.syntax::+op-reset+)
              (tuatara.syntax::call-u32 call (tuatara.syntax::parser-number parser))
              (is eql 1 (tuatara.syntax::call-send call)))
            (sb-thread:join-thread parsing :default nil))))))))

(define-test (syntax helpers-in-use-not-ended-for-room)
  ;; past *syntax-helpers-most*, a helper whose buffer is shown or parsing
  ;; is left running, the helpers going past the most
  (let ((buffers (loop for i below 3
                       collect (tuatara.buffer:make-buffer (format nil "*in-use-~d*" i) :text "fn f() {}"))))
    (unwind-protect
         (let ((tuatara.syntax::*syntax-helpers-most* 1)
               (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-buffer-shown-p
                                                            (lambda (buffer) (member buffer buffers)))))
           (let ((helpers (mapcar #'tuatara.syntax:buffer-helper buffers)))
             (true (every #'tuatara.syntax:helper-alive helpers))))
      (mapc #'tuatara.buffer:kill-buffer buffers))))

(define-test (syntax no-sandbox-nothing-pending)
  ;; without the sandbox a grammar not yet loaded is not waited for: no
  ;; helper is started again and again, no thread made for each redraw
  (let ((starts 0) (kept (gethash "toml" tuatara.syntax::**grammars**)))
    (call-without-sandbox
     (lambda ()
       (tuatara.io:sandbox-status :again t)
       (sb-int:encapsulate 'tuatara.syntax::start-helper 'counted
                           (lambda (function &rest arguments) (incf starts) (apply function arguments)))
       (remhash "toml" tuatara.syntax::**grammars**)
       (let ((buffer (tuatara.buffer:make-buffer "*pending.toml*" :text "a = 1"))
             (tuatara.syntax::*syntax-helper-unconfined* nil)
             (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
         (unwind-protect
              (let ((threads (length (sb-thread:list-all-threads))))
                (tuatara.modes:set-major-mode buffer 'tuatara.defaults::toml-mode)
                (dotimes (i 20) (tuatara.defaults::syntax-refresh-tick nil))
                (false (tuatara.syntax:grammar-pending-p "toml"))
                (false (tuatara.buffer:buffer-local buffer :syntax-pending))
                (is = 0 starts)
                (true (<= (length (sb-thread:list-all-threads)) (+ threads 1))))
           (sb-int:unencapsulate 'tuatara.syntax::start-helper 'counted)
           (tuatara.buffer:kill-buffer buffer)))))
    (if kept (setf (gethash "toml" tuatara.syntax::**grammars**) kept) (remhash "toml" tuatara.syntax::**grammars**))))

(define-test (syntax grammar-ending-its-loader-given-up)
  ;; a grammar whose loading ends the program loading it is tried a few
  ;; times, then given up on as missing: no helper started without end
  (with-test-directory (directory)
    (let ((source (merge-pathnames "crashy.c" directory))
          (library (merge-pathnames "crashy.so" directory))
          (rules 0))
      (with-open-file (o source :direction :output)
        (format o "#include <stdlib.h>~%const void *tree_sitter_crashy(void) { abort(); }~%"))
      (multiple-value-bind (output error code)
          (uiop:run-program (list "cc" "-shared" "-fPIC" "-o" (namestring library) (namestring source))
                            :output :string :error-output :output :ignore-error-status t)
        (declare (ignore error))
        (is = 0 code "~a" output))
      (sb-int:encapsulate 'tuatara.syntax::start-helper 'counted
                          (lambda (function directories kind)
                            (when (eq kind :rules) (incf rules))
                            (funcall function directories kind)))
      (unwind-protect
           (let ((tuatara.syntax:*grammar-directories* (cons (namestring directory)
                                                             (tuatara.syntax:grammar-directories))))
             (remhash "crashy" tuatara.syntax::**grammar-load-deaths**)
             (dotimes (i 10) (false (tuatara.syntax:find-grammar "crashy")))
             (true (<= rules (1+ tuatara.syntax::*grammar-load-deaths-most*)) "~d starts" rules)
             (false (tuatara.syntax:grammar-pending-p "crashy")))
        (sb-int:unencapsulate 'tuatara.syntax::start-helper 'counted)
        (remhash "crashy" tuatara.syntax::**grammars**)
        (remhash "crashy" tuatara.syntax::**grammar-load-deaths**)
        (dolist (helper (copy-list tuatara.syntax::**helpers**))
          (when (member (namestring directory) (tuatara.syntax::helper-directories helper) :test #'equal)
            (tuatara.syntax::stop-helper helper)))))))

(defun compiled-with-tree-sitter (program sources &rest flags)
  "Compile the C files SOURCES, names in the checkout or absolute, with
tree-sitter into the file PROGRAM, with the compiler FLAGS given, from the
sources a build fetches; true when it is made. A fresh checkout has none of
them: NIL then, the test skipped."
  (let ((ts (namestring (asdf:system-relative-pathname :tuatara "build/grammar-sources/tree-sitter/"))))
    (if (not (probe-file (concatenate 'string ts "lib/src/lib.c")))
        (skip "build/grammar-sources is not there" (true nil))
        (multiple-value-bind (output error code)
            (uiop:run-program (append (list "cc" "-O1" "-std=c11" "-DNDEBUG" "-D_POSIX_C_SOURCE=200112L"
                                            "-D_DEFAULT_SOURCE")
                                      flags
                                      (list (format nil "-I~alib/include" ts) (format nil "-I~alib/src" ts)
                                            (format nil "~alib/src/lib.c" ts))
                                      (loop for source in sources
                                            collect (if (uiop:absolute-pathname-p source)
                                                        source
                                                        (namestring (asdf:system-relative-pathname :tuatara source))))
                                      (list "-rdynamic" "-lpthread" "-ldl" "-o" program))
                              :output :string :error-output :output :ignore-error-status t)
          (declare (ignore error))
          (is = 0 code "~a" output)
          (eql 0 code)))))

(define-test (syntax memory-short-on-two-threads-at-once)
  ;; two allocations of tree-sitter's fail at once: both are made again once the memory kept aside is given back,
  ;; though only one of them gave it
  (with-test-directory (directory)
    (let ((program (namestring (merge-pathnames "short" directory)))
          (source (namestring (merge-pathnames "short.c" directory))))
      (with-open-file (out source :direction :output)
        (write-string "#include <pthread.h>
#include <stdbool.h>
#include <stddef.h>
extern void *(*ts_current_malloc)(size_t);
void *__real_malloc(size_t size);
static pthread_barrier_t both;
static _Thread_local bool failing;
/* the first of each thread's fails, once the other's has too */
void *__wrap_malloc(size_t size) {
  if (!failing) return __real_malloc(size);
  failing = false;
  pthread_barrier_wait(&both);
  return NULL;
}
static void *run(void *unused) {
  failing = true;
  return ts_current_malloc(100);
}
int main(void) {
  pthread_t threads[2];
  void *made[2];
  pthread_barrier_init(&both, NULL, 2);
  for (int i = 0; i < 2; i++) pthread_create(&threads[i], NULL, run, NULL);
  for (int i = 0; i < 2; i++) pthread_join(threads[i], &made[i]);
  return made[0] && made[1] ? 0 : 1;
}
" out))
      (when (compiled-with-tree-sitter program (list "syntax/syntax.c" source) "-Wl,--wrap=malloc")
        (is = 0 (nth-value 2 (uiop:run-program (list program) :ignore-error-status t)))))))

(define-test (syntax parser-of-a-refused-language-let-go)
  ;; a language tree-sitter refuses leaves no parser behind in the program asked for one; built here to refuse all
  (with-test-directory (directory)
    (let ((program (namestring (merge-pathnames "tuatara-syntax-helper" directory)))
          (source (namestring (merge-pathnames "refuse.c" directory))))
      (with-open-file (out source :direction :output)
        (format out "int __wrap_ts_parser_set_language(void *parser, const void *language) { return 0; }~%"))
      (when (compiled-with-tree-sitter program (list "syntax/syntax.c" "syntax/helper.c" source)
                                       "-Wl,--wrap=ts_parser_set_language")
        (let* ((tuatara.syntax:*grammar-directories* (cons (namestring directory) (tuatara.syntax:grammar-directories)))
               (grammar (tuatara.syntax:find-grammar "json"))
               (helper (tuatara.syntax::start-helper (tuatara.syntax:grammar-directories) :own)))
          (unwind-protect
               (progn
                 (fail (tuatara.syntax:make-parser grammar helper))
                 (let ((held (held-in-helper helper)))
                   (dotimes (i 200) (fail (tuatara.syntax:make-parser grammar helper)))
                   (is = held (held-in-helper helper))))
            (when helper (tuatara.syntax::stop-helper helper))))))))

(define-test (syntax reply-too-large-refused-cleanly)
  ;; a helper whose reply would be past its most refuses it whole, writes
  ;; nothing past it, and goes on; built here with a small most
  (with-test-directory (directory)
    (let ((program (namestring (merge-pathnames "tuatara-syntax-helper" directory))))
      (when (compiled-with-tree-sitter program '("syntax/syntax.c" "syntax/helper.c") "-DREPLY_MOST=16384u")
        (let* ((tuatara.syntax:*grammar-directories*
                 (cons (namestring directory) (tuatara.syntax:grammar-directories)))
               (helper (tuatara.syntax::start-helper (tuatara.syntax:grammar-directories) :own))
               (grammar (tuatara.syntax:find-grammar "rust"))
               (query (tuatara.syntax:compile-query grammar "(identifier) @name"))
               (rope (tuatara.text:string->rope (format nil
                                                        "~{fn f~d(a: i32, b: i32) -> i32 { a + b }~%~}"
                                                        (loop for i below 400 collect i)))))
          (unwind-protect
               (let* ((parser (tuatara.syntax:make-parser grammar helper))
                      (tree (tuatara.syntax:parse-rope parser rope))
                      (seen 0) (began (get-internal-real-time)))
                 (true tree)
                 (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                     (declare (ignore pattern captures count))
                                                     (incf seen))
                                                   query tree rope 0 (tuatara.text:rope-octet-length rope) :partial t)
                 (is = 0 seen)
                 (true (< (tuatara.runtime:seconds-since began) 1))
                 (true (tuatara.syntax:helper-alive helper))
                 ;; and a small one is answered as before
                 (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                                     (declare (ignore pattern captures count))
                                                     (incf seen))
                                                   query tree rope 0 40 :partial t)
                 (true (plusp seen))
                 (true (tuatara.syntax:helper-alive helper))
                 ;; text in another language whose matches are too many: its trees let go
                 (let ((held (tuatara.syntax:helper-memory helper)))
                   (dotimes (i 5)
                     (let ((size (tuatara.text:rope-octet-length rope)))
                       (tuatara.syntax::parse-texts rope (list (tuatara.syntax::make-text-parse
                                                                grammar (list (cons 0 size)) nil
                                                                (list (list query 0 size)) 2 nil))
                                                    (lambda (trees) (declare (ignore trees)))
                                                    :helper helper)))
                   ;; trees are deleted by a thread of the helper's own, just after they are let go
                   (true (held-falls-to helper (+ held (* 64 1024))) "~d held, ~d before"
                         (tuatara.syntax:helper-memory helper) held)))
            (when helper (tuatara.syntax::stop-helper helper))))))))

(define-test (syntax showing-text-never-waits-for-its-helper)
  ;; on the editor's own thread, a buffer's helper is set going at once when
  ;; nothing holds it up; while another start does, none is given at once,
  ;; its helper started in the background
  (tuatara.io:sandbox-status)
  (let ((buffer (tuatara.buffer:make-buffer "*soon*" :text "fn main() {}"))
        (holding (sb-thread:make-semaphore)))
    (unwind-protect
         (let* ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)))
               (letting-go (sb-thread:make-semaphore))
               (given-up nil)
               (holder (sb-thread:make-thread
                        (lambda ()
                          (sb-thread:with-mutex (tuatara.syntax::**room-lock**)
                            (sb-thread:signal-semaphore holding)
                            (unless (sb-thread:wait-on-semaphore letting-go :timeout 10)
                              (setf given-up t)))))))
           (sb-thread:wait-on-semaphore holding)
           (false (tuatara.syntax:buffer-helper-soon buffer))
           ;; given up on while the start was still held up, not after waiting for it
           (false given-up)
           (sb-thread:signal-semaphore letting-go)
           (sb-thread:join-thread holder)
           (true (loop repeat 500
                       thereis (let ((own (tuatara.buffer:buffer-local buffer :syntax-helper)))
                                 (and own (tuatara.syntax:helper-alive own)))
                       do (sleep 0.01))))
      (tuatara.buffer:kill-buffer buffer)))
  ;; nothing holding it up: set going at once
  (let ((buffer (tuatara.buffer:make-buffer "*soon-now*" :text "fn main() {}")))
    (unwind-protect
         (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)))
               (tuatara.io::*at-once-wait* 30))
           (true (tuatara.syntax:buffer-helper-soon buffer)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax program-that-parses-looked-for-once)
  ;; with no program that parses, or one of another protocol, showing text looks for it once, however many buffers and
  ;; looks there are, and starts no thread; it is looked for again once its directories are others, a grammar is
  ;; turned on, or the program of another protocol is written anew
  (tuatara.io:sandbox-status)
  (let ((buffers (loop for name in '("*no-program-1*" "*no-program-2*" "*no-program-3*")
                       collect (tuatara.buffer:make-buffer name :text "fn main() {}")))
        (there (tuatara.syntax:grammar-directories))
        (before tuatara.syntax::**stale-helper-programs**)
        (looks 0) (threads 0))
    (with-test-directory (empty)
      (flet ((look-often (waits)
               (setf looks 0 threads 0)
               (dolist (trusted '(nil t))
                 (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-trusted-text-p (constantly trusted)
                                                                    'tuatara.syntax:host-must-not-wait-p
                                                                    (if waits (constantly nil) (this-thread-only)))))
                   (false (loop repeat 50
                                thereis (some #'tuatara.syntax:buffer-helper-soon buffers))))))
             (own-helper-p (buffer)
               (tuatara.runtime:wait-until (lambda () (tuatara.syntax:buffer-helper-soon buffer)) 20)))
        (sb-int:encapsulate 'tuatara.syntax:syntax-helper-program 'counted
                            (lambda (function &rest arguments) (incf looks) (apply function arguments)))
        (sb-int:encapsulate 'tuatara.syntax::start-in-background 'counted
                            (lambda (function &rest arguments) (incf threads) (apply function arguments)))
        (unwind-protect
             (let ((tuatara.syntax:*grammar-directories* (list empty)))
               (setf tuatara.syntax::**no-helper-program** nil)
               ;; whether the sandbox is known yet or not
               (dolist (unknown '(nil t))
                 (setf tuatara.syntax::**no-helper-program** nil)
                 (when unknown (sb-int:encapsulate 'tuatara.io:sandbox-status-now 'unknown (constantly :unknown)))
                 (unwind-protect (look-often nil)
                   (when unknown (sb-int:unencapsulate 'tuatara.io:sandbox-status-now 'unknown)))
                 (is = 1 looks "unknown ~a" unknown)
                 (is = 0 threads "unknown ~a" unknown))
               (look-often t)
               (is = 0 looks)
               ;; no memory for a look that knows there is none
               (let ((start (bytes-consed)))
                 (loop repeat 100000 do (tuatara.syntax::helper-program-missing-p))
                 (let ((made (- (bytes-consed) start)))
                   (true (< made 100000) "~d octets" made)))
               ;; a grammar turned on: once more
               (tuatara.defaults::grammars-changed)
               (look-often nil)
               (is = 1 looks)
               ;; one of another protocol, then written anew
               (let ((program (merge-pathnames tuatara.syntax::*helper-program* empty)))
                 (put-file program "")
                 (tuatara.syntax::note-stale-helper program 0)
                 (tuatara.syntax:grammar-directories :fresh t)
                 (look-often nil)
                 (is = 1 looks)
                 (is = 0 threads)
                 (true (tuatara.syntax::helper-program-missing-p))
                 (sb-posix:utimes program 1000000000 1000000000)
                 (false (tuatara.syntax::helper-program-missing-p))
                 (sb-posix:unlink program))
               (tuatara.syntax:grammar-directories :fresh t)
               (look-often nil)
               ;; one put there meanwhile: found once the seconds after which it is looked for again are over
               (let ((tuatara.syntax::*helper-look-again* 1/20)
                     (program (merge-pathnames tuatara.syntax::*helper-program* empty)))
                 (tuatara.syntax:grammar-directories :fresh t)
                 (false (tuatara.syntax::usable-helper-program (tuatara.syntax:grammar-directories)))
                 (put-file program "")
                 ;; not written when the one of another protocol was
                 (sb-posix:utimes program 1000000001 1000000001)
                 (true (tuatara.runtime:wait-until (lambda () (not (tuatara.syntax::helper-program-missing-p))) 20))
                 (true (tuatara.syntax::usable-helper-program (tuatara.syntax:grammar-directories)))
                 (false (tuatara.syntax::helper-program-missing-p))
                 (sb-posix:unlink program))
               (tuatara.syntax:grammar-directories :fresh t)
               (look-often nil)
               ;; the directories changed to those that have it
               (setf tuatara.syntax:*grammar-directories* there)
               (false (tuatara.syntax::helper-program-missing-p))
               (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
                 (true (own-helper-p (first buffers)))))
          (sb-int:unencapsulate 'tuatara.syntax:syntax-helper-program 'counted)
          (sb-int:unencapsulate 'tuatara.syntax::start-in-background 'counted)
          (setf tuatara.syntax::**stale-helper-programs** before
                tuatara.syntax::**no-helper-program** nil)
          (mapc #'tuatara.buffer:kill-buffer buffers))))))

(define-test (syntax buffer-killed-while-its-helper-starts)
  ;; a buffer killed while its helper starts leaves none behind
  (let ((buffer (tuatara.buffer:make-buffer "*killed-starting*" :text "fn main() {}")))
    (let ((killer nil))
      ;; killed from another thread while the start is under way
      (sb-int:encapsulate 'tuatara.syntax::start-helper 'kill-meanwhile
                          (lambda (function &rest arguments)
                            (setf killer (sb-thread:make-thread (lambda () (tuatara.buffer:kill-buffer buffer))))
                            (sleep 0.2)
                            (apply function arguments)))
      (unwind-protect
           (tuatara.syntax:buffer-helper buffer)
        (sb-int:unencapsulate 'tuatara.syntax::start-helper 'kill-meanwhile)
        (when killer (sb-thread:join-thread killer :default nil :timeout 10))))
    (false (find-if (lambda (helper) (and (eq buffer (tuatara.syntax::helper-buffer helper))
                                          (tuatara.syntax:helper-alive helper)))
                    tuatara.syntax::**helpers**))))

(define-test (syntax killing-never-waits-for-helper-starts)
  ;; on the editor's own thread, a buffer with a helper is killed at once while another helper's
  ;; start holds the room for helpers; its helper is ended all the same, its process with it
  (let* ((buffer (tuatara.buffer:make-buffer "*killed-while-busy*" :text "fn main() {}"))
         (helper (tuatara.syntax:buffer-helper buffer))
         (process (tuatara.syntax::helper-process helper))
         (holding (sb-thread:make-semaphore))
         (letting-go (sb-thread:make-semaphore))
         (holder (sb-thread:make-thread (lambda ()
                                          (sb-thread:with-mutex (tuatara.syntax::**room-lock**)
                                            (sb-thread:signal-semaphore holding)
                                            (sb-thread:wait-on-semaphore letting-go :timeout 10))))))
    (true (tuatara.syntax:helper-alive helper))
    (sb-thread:wait-on-semaphore holding)
    (unwind-protect
         (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)))
               (began (get-internal-real-time)))
           (tuatara.buffer:kill-buffer buffer)
           ;; the room is held for 10 s: a kill that waited for it would take that long, one that did not
           ;; takes well under 2 s even on a loaded machine
           (true (< (tuatara.runtime:seconds-since began) 2)))
      (sb-thread:signal-semaphore letting-go)
      (sb-thread:join-thread holder :default nil))
    (false (tuatara.syntax:helper-alive helper))
    (true (loop repeat 500
                thereis (not (sb-ext:process-alive-p process))
                do (sleep 0.01)))))

(define-test (syntax start-finishing-for-killed-buffer-ends-its-helper)
  ;; a buffer killed while a start for it holds the room for helpers, before it stops being live:
  ;; the helper that start then makes is ended, not kept for it
  (let ((buffer (tuatara.buffer:make-buffer "*killed-before-start-ends*" :text "fn main() {}")))
    (unwind-protect
         (sb-thread:with-mutex (tuatara.syntax::**room-lock**)
           (tuatara.syntax::forget-killed-buffer-helper buffer)
           (true (tuatara.buffer:live-buffer-p buffer))
           (false (tuatara.syntax::start-own-helper-now nil buffer nil))
           (false (tuatara.buffer:buffer-local buffer :syntax-helper)))
      (tuatara.buffer:kill-buffer buffer))
    (false (find-if (lambda (helper) (and (eq buffer (tuatara.syntax::helper-buffer helper))
                                          (tuatara.syntax:helper-alive helper)))
                    tuatara.syntax::**helpers**))))

(define-test (syntax trusted-text-ends-its-own-helper)
  ;; a file's project trusted after its own helper started: on the editor's own thread its text is
  ;; given to the shared helper, and its own one ended
  (let ((buffer (tuatara.buffer:make-buffer "*trusted-later*" :text "fn main() {}")))
    (unwind-protect
         (let ((own (tuatara.syntax:buffer-helper buffer)))
           (true (tuatara.syntax:helper-alive own))
           (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-trusted-text-p
                                                              (lambda (other) (eq other buffer))
                                                              'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
             (tuatara.syntax:buffer-helper-soon buffer))
           (false (tuatara.syntax:helper-alive own))
           (false (tuatara.buffer:buffer-local buffer :syntax-helper)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax helper-ended-with-its-starting-thread)
  ;; the thread programs are started from ending ends the helpers it started, as the editor
  ;; ends: they are known to be ended, and the next parser is made in one started afresh
  (let ((helper (tuatara.syntax:kept-helper :shared)))
    (true helper)
    (tuatara.io::end-starters)
    (false (tuatara.syntax:helper-alive helper))
    (let ((parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar "c")
                                              (tuatara.syntax:kept-helper :shared))))
      (true parser)
      (tuatara.syntax:delete-parser parser))))

(define-test (syntax start-with-no-thread-asked-again)
  ;; a helper's start in the background that gets no thread lets go of its mark at once, so that it is asked for
  ;; again, and nothing is signalled to the editor's thread
  (let ((cell (assoc :rules tuatara.syntax::**kept-starting**))
        (tuatara.syntax:*grammar-directories* (list "/nonexistent/no-thread-grammars/"))
        (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
    (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'none
                        (lambda (original function &rest arguments &key name)
                          (if (search "syntax helper" name)
                              (error "Could not create new OS thread.")
                              (apply original function arguments))))
    (unwind-protect
         (progn
           (setf (cdr cell) nil)
           (is eq nil (handler-case (tuatara.syntax:kept-helper :rules) (error () :signalled)))
           (false (cdr cell) "the start may be asked for again"))
      (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'none)
      (setf (cdr cell) nil))))

(define-test (syntax helper-connections-closed-when-ending-fails)
  ;; ending a helper's process failing (no thread to be had to wait for its end): the helper is
  ;; ended and its connection closed all the same
  (let* ((helper (tuatara.syntax::start-helper (tuatara.syntax:grammar-directories) :own))
         (fd (tuatara.syntax::helper-fd helper))
         (process (tuatara.syntax::helper-process helper)))
    (sb-int:encapsulate 'tuatara.io:end-sandbox 'failing (lambda (function &rest arguments)
                                                           (declare (ignore function arguments))
                                                           (error "No thread to wait for the end")))
    (unwind-protect
         (finish (tuatara.syntax::stop-helper helper :wait nil))
      (sb-int:unencapsulate 'tuatara.io:end-sandbox 'failing))
    (false (tuatara.syntax:helper-alive helper))
    (fail (sb-posix:fcntl fd sb-posix:f-getfd))
    (tuatara.io:end-sandbox process)))

(define-test (syntax honest-helpers-not-blamed)
  ;; tests of a long captured text past what they may read do not pass, the
  ;; helper left alone; a whole text's matches taking long are slow, not a
  ;; fault of the buffer's text; reading it again tries its grammars again
  (let* ((grammar (tuatara.syntax:find-grammar "rust"))
         (query (tuatara.syntax:compile-query grammar "((string_literal) @s (#match? @s \"x\"))"))
         (text (format nil "fn f() { let s = \"~a\"; }~%" (make-string (* 3 1024 1024) :initial-element #\x)))
         (rope (tuatara.text:string->rope text)))
    (call-with-own-helper
     (lambda (helper)
       (let* ((parser (tuatara.syntax:make-parser grammar helper))
              (tree (tuatara.syntax:parse-rope parser rope))
              (seen 0))
         (true tree)
         (tuatara.syntax:map-query-matches (lambda (pattern captures count)
                                             (declare (ignore pattern captures count))
                                             (incf seen))
                                           query tree rope 0 20 :partial t)
         (is = 0 seen)
         (true (tuatara.syntax:helper-alive helper))))))
  (let ((buffer (tuatara.buffer:make-buffer "*slow-whole*" :text "fn main() {}"))
        (tuatara.syntax:*syntax-helper-wait* 0.5))
    (unwind-protect
         (progn
           (call-with-fake-helper
            :never
            (lambda (helper)
              (setf (tuatara.syntax::helper-buffer helper) buffer)
              (let ((query (tuatara.syntax:compile-query (tuatara.syntax:find-grammar "rust") "(identifier) @x")))
                (setf (gethash (tuatara.syntax::query-number query) (tuatara.syntax::helper-queries helper)) t)
                (tuatara.syntax:map-query-matches (lambda (&rest r) (declare (ignore r)))
                                                  query (tuatara.syntax::%make-tree helper 1)
                                                  (tuatara.buffer:buffer-text buffer) 0 12 :partial t))
              (is eq :slow (tuatara.syntax:helper-ended helper))))
           (false (tuatara.syntax::grammar-off-p (tuatara.syntax:find-grammar "rust") buffer))
           (tuatara.syntax::note-faulted buffer :all)
           (true (tuatara.syntax::grammar-off-p (tuatara.syntax:find-grammar "rust") buffer))
           (tuatara.defaults::parse-afresh buffer)
           (false (tuatara.syntax::grammar-off-p (tuatara.syntax:find-grammar "rust") buffer)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax a-text-counted-once-whatever-it-is-called)
  ;; one file reached by a link and by its own path, one text pasted twice,
  ;; one note exported again and again: each one text
  (with-test-directory (directory)
    (let* ((real (namestring (merge-pathnames "real.rs" directory)))
           (link (namestring (merge-pathnames "link.rs" directory))))
      (with-open-file (o real :direction :output) (write-line "fn f() {}" o))
      (sb-posix:symlink real link)
      (is equal (tuatara.syntax:text-key :file real) (tuatara.syntax:text-key :file link))
      (let ((a (tuatara.buffer:make-buffer "*pasted-a*" :text "fn g() {}"))
            (b (tuatara.buffer:make-buffer "*pasted-b*" :text "fn g() {}"))
            (c (tuatara.buffer:make-buffer "*pasted-c*" :text "fn h() {}")))
        (unwind-protect
             (progn
               (is equal (tuatara.syntax::text-identity a) (tuatara.syntax::text-identity b))
               (false (equal (tuatara.syntax::text-identity a) (tuatara.syntax::text-identity c))))
          (mapc #'tuatara.buffer:kill-buffer (list a b c))))
      (is equal (tuatara.syntax:text-key :file nil :text "* a note") (tuatara.syntax:text-key :text "* a note")))))

(define-test (syntax replies-held-to-what-was-asked)
  ;; a reply to a parse longer than a parse's reply can be ends its helper
  (let (ended)
    (call-with-fake-helper
     (lambda (fd how body) (declare (ignore how body)) (fake-send fd 1 0 (apply #'words (loop repeat 25 collect 1))))
     (lambda (helper)
       (tuatara.syntax:parse-rope (tuatara.syntax::%make-parser helper 5 (tuatara.syntax:find-grammar "rust"))
                                  (tuatara.text:string->rope "fn f() {}"))
       (setf ended (tuatara.syntax:helper-ended helper))))
    (is eq :broken ended)))

(define-test (syntax grammar-unanswered-asked-again)
  ;; a grammar asked for while no connection to the helper loading grammars
  ;; can be had is asked for again later, not taken as missing
  (let ((kept (gethash "toml" tuatara.syntax::**grammars**)))
    (remhash "toml" tuatara.syntax::**grammars**)
    (unwind-protect
         (progn
           (tuatara.syntax:kept-helper :rules)
           (sb-int:encapsulate 'tuatara.syntax::take-call 'none
                               (lambda (function helper) (declare (ignore function helper)) nil))
           (unwind-protect (false (tuatara.syntax:find-grammar "toml"))
             (sb-int:unencapsulate 'tuatara.syntax::take-call 'none))
           (false (gethash "toml" tuatara.syntax::**grammars**))
           (true (tuatara.syntax:find-grammar "toml")))
      (if kept (setf (gethash "toml" tuatara.syntax::**grammars**) kept) (remhash "toml" tuatara.syntax::**grammars**)))))

(define-test (syntax slow-grammar-load-not-waited-for)
  ;; a grammar slow to load does not hold the editor's thread: loaded in the background, asked for once however often
  ;; it is looked for meanwhile, and there once it has come
  (uiop:with-temporary-file (:pathname file :type "so")
    (let* ((name "loadingslowly") (gate (sb-thread:make-semaphore)) (asked 0)
           (tuatara.syntax:*grammar-directories* (list (uiop:native-namestring (uiop:pathname-directory-pathname file))))
           (there (merge-pathnames (format nil "~a.so" name) file))
           (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only))))
      (unwind-protect
           (progn
             (put-file there "")
             (tuatara.syntax:grammar-directories :fresh t)
             (sb-int:encapsulate 'tuatara.syntax:kept-helper 'there (constantly t))
             (sb-int:encapsulate 'tuatara.syntax::load-grammar 'slow
                                 (lambda (function name)
                                   (declare (ignore function))
                                   (incf asked)
                                   (sb-thread:wait-on-semaphore gate :timeout 20)
                                   (tuatara.syntax::make-grammar name (vector) (vector))))
             (let ((began (get-internal-real-time)))
               (loop repeat 3 do (false (tuatara.syntax:find-grammar name)))
               (true (< (- (get-internal-real-time) began) (* 10 internal-time-units-per-second))))
             (true (tuatara.syntax:grammar-pending-p name))
             (is = 1 asked)
             (sb-thread:signal-semaphore gate)
             (true (tuatara.runtime:wait-until (lambda () (tuatara.syntax:find-grammar name)) 20))
             (is = 1 asked)
             (false (tuatara.syntax:grammar-pending-p name)))
        (sb-thread:signal-semaphore gate 3)
        (sb-int:unencapsulate 'tuatara.syntax::load-grammar 'slow)
        (sb-int:unencapsulate 'tuatara.syntax:kept-helper 'there)
        (remhash name tuatara.syntax::**grammars**)
        (uiop:delete-file-if-exists there)))))

(define-test (syntax slow-grammar-load-not-counted)
  ;; a grammar slow to load is given up on this time, not counted against it
  ;; nor taken as missing
  (remhash "slowly" tuatara.syntax::**grammar-load-deaths**)
  (call-with-fake-helper
   :never
   (lambda (helper)
     (let ((tuatara.syntax:*grammar-directories* (list "/nonexistent/fake-slow/"))
           (tuatara.syntax::*grammar-load-wait* 0.2))
       (sb-thread:with-mutex (tuatara.syntax::**helpers-lock**)
         (push (cons (cons :rules (tuatara.syntax:grammar-directories)) helper) tuatara.syntax::**kept-helpers**))
       (unwind-protect
            (is eq :unknown (tuatara.syntax::load-grammar "slowly"))
         (sb-thread:with-mutex (tuatara.syntax::**helpers-lock**)
           (setf tuatara.syntax::**kept-helpers** (remove helper tuatara.syntax::**kept-helpers** :key #'cdr)))))
     (is eq :slow (tuatara.syntax:helper-ended helper))))
  (false (gethash "slowly" tuatara.syntax::**grammar-load-deaths**)))

(define-test (syntax start-at-once-never-waits)
  ;; on the editor's own thread a start that would wait (another under way,
  ;; or the program slow to set going) is left to the background at once,
  ;; no helper ended for room by it
  (tuatara.io:sandbox-status)
  (let ((other (tuatara.buffer:make-buffer "*room-other*" :text "fn f() {}"))
        (buffer (tuatara.buffer:make-buffer "*at-once*" :text "fn main() {}")))
    (unwind-protect
         (let ((tuatara.syntax::*syntax-helpers-most* 1)
               (tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-must-not-wait-p (this-thread-only)))
               (tuatara.io::*at-once-wait* 0.05)
               (holding (sb-thread:make-semaphore)))
           (let ((first (tuatara.syntax:buffer-helper other))
                 (holder (sb-thread:make-thread
                          (lambda ()
                            (sb-thread:with-mutex (tuatara.io::**starting**)
                              (sb-thread:signal-semaphore holding)
                              (sleep 0.5))))))
             (sb-thread:wait-on-semaphore holding)
             ;; the start busy: given up on at once, nothing ended for room
             (let ((began (monotonic-seconds)))
               (is eq :busy (tuatara.syntax::start-own-helper :buffer buffer :at-once t))
               (true (< (- (monotonic-seconds) began) 0.05)))
             (true (tuatara.syntax:helper-alive first))
             (sb-thread:join-thread holder))
           ;; set going slowly: given up on at once, started in the background
           (tuatara.syntax:forget-buffer-helper buffer)
           (sb-int:encapsulate 'tuatara.io:sandbox-start 'slow (lambda (function &rest arguments)
                                                                (sleep 0.3)
                                                                (apply function arguments)))
           (unwind-protect
                (let ((began (monotonic-seconds)))
                  (false (tuatara.syntax:buffer-helper-soon buffer))
                  (true (< (- (monotonic-seconds) began) 0.2)))
             (sb-int:unencapsulate 'tuatara.io:sandbox-start 'slow))
           (true (loop repeat 500
                       thereis (let ((own (tuatara.buffer:buffer-local buffer :syntax-helper)))
                                 (and own (tuatara.syntax:helper-alive own)))
                       do (sleep 0.01)))
           (sleep 0.5)
           (is = 1 (count-if (lambda (helper) (and (eq buffer (tuatara.syntax::helper-buffer helper))
                                                   (tuatara.syntax:helper-alive helper)))
                             tuatara.syntax::**helpers**)))
      (tuatara.buffer:kill-buffer buffer)
      (tuatara.buffer:kill-buffer other))))

(define-test (syntax start-given-up-closes-what-it-held)
  ;; a start given up on before it was ever taken closes the helper's end of
  ;; its socket: no descriptor left open by it
  (tuatara.io:sandbox-status)
  (flet ((open-descriptors () (length (directory "/proc/self/fd/*" :resolve-symlinks nil))))
    (let ((before (open-descriptors)))
      (let ((tuatara.io::*at-once-wait* 0))
        (dotimes (i 5)
          (let ((helper (tuatara.syntax::start-helper (tuatara.syntax:grammar-directories) :own :at-once t)))
            (when (tuatara.syntax:helper-p helper) (tuatara.syntax::stop-helper helper)))))
      (sleep 1)
      (true (<= (open-descriptors) before) "~d open, ~d before" (open-descriptors) before))))

(define-test (syntax revert-forgets-faults-once-it-reads-again)
  ;; reading a text again forgets what went wrong in it, with the export's
  ;; count of its file too; answering no to reading it again forgets nothing
  (with-test-directory (directory)
    (let ((path (namestring (merge-pathnames "note.rs" directory)))
          (answer nil) (buffer nil) (kept-after-no nil))
      (with-open-file (o path :direction :output) (write-line "fn f() {}" o))
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'answer
                          (lambda (function prompt) (declare (ignore function prompt)) answer))
      (unwind-protect
           (run-keys (list (lambda ()
                             (setf buffer (tuatara.command:current-buffer))
                             (tuatara.syntax::note-faulted buffer :all)
                             (tuatara.syntax::note-faulted (tuatara.syntax:text-key :file path) "rust")
                             (tuatara.buffer:buffer-insert buffer 0 " "))
                           "M-x r e v e r t - b u f f e r RET"
                           (lambda ()
                             (setf kept-after-no (and (tuatara.syntax::faulted-names buffer) t)
                                   answer t))
                           "M-x r e v e r t - b u f f e r RET")
                     :file path)
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'answer))
      (true kept-after-no)
      (false (tuatara.syntax::faulted-names buffer))
      (false (tuatara.syntax::faulted-names (tuatara.syntax:text-key :file path))))))

(define-test (syntax spent-text-budget-keeps-tests-that-read-nothing)
  ;; once the text matches' tests may read is spent, a test that reads none
  ;; still passes as it would: a not-equal of texts of other lengths
  (let ((rope (tuatara.text:string->rope "abc"))
        (captures (make-array 4 :element-type 'fixnum :initial-contents '(0 0 3 0)))
        (tuatara.syntax::*capture-text-left* -1))
    (true (tuatara.syntax::text-test-passes-p :eq 0 (tuatara.text:string-octets "longer text") t rope captures 1))))

(define-test (syntax looping-scanner-ended-at-its-deadline)
  ;; a scanner that never returns ("!l") cannot be stopped from inside: the
  ;; program parsing is ended when its time is up, and the editor carries on
  (call-with-misbehaving-grammar
   (lambda (grammar directory)
     (declare (ignore directory))
     (let ((tuatara.syntax:*syntax-helper-wait* 1))
       (call-with-own-helper
        (lambda (helper)
          (let ((parser (tuatara.syntax:make-parser grammar helper))
                (began (get-internal-real-time)))
            (multiple-value-bind (tree why) (tuatara.syntax:parse-rope parser (tuatara.text:string->rope "abc !l def")
                                                                       :limit 0.5)
              (false tree)
              (is eq :hung why)
              (is eq :hung (tuatara.syntax:helper-ended helper))
              (true (< (tuatara.runtime:seconds-since began) 5))
              (false (loop repeat 200
                           while (sb-ext:process-alive-p (tuatara.syntax::helper-process helper))
                           do (sleep 0.01)
                           finally (return (sb-ext:process-alive-p (tuatara.syntax::helper-process helper)))))
              (true (parses-elsewhere))))))))))

(define-test (syntax runaway-scanner-held-to-its-memory)
  ;; a scanner taking address space without end ("!r") gets no more than
  ;; the program parsing is held to, and the editor carries on
  (call-with-misbehaving-grammar
   (lambda (grammar directory)
     (declare (ignore directory))
     (let ((tuatara.syntax:*syntax-helper-memory* (* 512 1024 1024))
           (editor-before (sb-kernel:dynamic-usage)))
       (call-with-own-helper
        (lambda (helper)
          (let ((parser (tuatara.syntax:make-parser grammar helper)))
            (multiple-value-bind (tree why) (tuatara.syntax:parse-rope parser (tuatara.text:string->rope "abc !r def"))
              (declare (ignore why))
              (when (eq :ready (tuatara.io:sandbox-status-now))
                ;; held to its memory: what it may still take is less than one more step
                (multiple-value-bind (held back left) (tuatara.syntax:helper-memory helper)
                  (declare (ignore held back))
                  (true (and left (<= 0 left (* 64 1024 1024))) "~s left" left)))
              (when tree (tuatara.syntax:free-tree tree))))))
       (true (< (- (sb-kernel:dynamic-usage) editor-before) (* 256 1024 1024)))
       (true (parses-elsewhere))))))

(define-test (syntax long-read-back-given-up-as-slow)
  ;; a parse reading its text many times over is given no more and given up
  ;; as too slow: no fault of the grammar, its helper left running
  (let ((tuatara.syntax::*read-back-times* 0)
        (tuatara.syntax::*read-back-more* 1000)
        (tuatara.syntax::*given-text-most* 0)
        (grammar (tuatara.syntax:find-grammar "rust")))
    (call-with-own-helper
     (lambda (helper)
       (let ((parser (tuatara.syntax:make-parser grammar helper)))
         (multiple-value-bind (tree why)
             (tuatara.syntax:parse-rope parser (tuatara.text:string->rope
                                                (format nil
                                                        "~{fn f~d() { (\"[<'\") }~%~}"
                                                        (loop for i below 3000 collect i))))
           (false tree)
           (is eq :slow why)
           (true (tuatara.syntax:helper-alive helper))
           (false (tuatara.syntax::grammar-off-p grammar helper))))
       ;; text in another language read many times over (asked for, not sent with the request): the same
       (multiple-value-bind (tree why)
           (tuatara.syntax::parse-rope-ranges grammar (tuatara.text:string->rope
                                                       (format nil "~{fn g~d() {}~%~}"
                                                               (loop for i below 3000 collect i)))
                                              (list (cons 0 30000)) :helper helper)
         (false tree)
         (is eq :slow why (format nil "~s" (tuatara.syntax:helper-ended helper)))
         (true (tuatara.syntax:helper-alive helper)))))))

(define-test (syntax scanner-cannot-fill-memory-files)
  ;; a scanner writing into /dev/shm, memory no limit counts, is ended by
  ;; the limit on files it may write (none): the editor carries on
  (call-with-misbehaving-grammar
   (lambda (grammar directory)
     (declare (ignore directory))
     (when (eq :ready (tuatara.io:sandbox-status))
       (call-with-own-helper
        (lambda (helper)
          (let ((parser (tuatara.syntax:make-parser grammar helper)))
            (multiple-value-bind (tree why)
                (tuatara.syntax:parse-rope parser (tuatara.text:string->rope "abc !w/dev/shm/tuatara-shm-probe def"))
              (false tree)
              (is eq :crashed why)
              (false (tuatara.syntax:helper-alive helper))))))
       (true (parses-elsewhere))))))

(define-test (syntax no-helper-unless-named)
  ;; text parsed with no helper named is not parsed, never sent to the
  ;; shared one; Org's source blocks are parsed in their buffer's own
  (let ((tuatara.syntax:*helper* :none))
    (false (tuatara.syntax::current-helper))
    (false (tuatara.syntax:make-parser (tuatara.syntax:find-grammar "rust")))
    (false (tuatara.syntax:language-highlights (tuatara.defaults::injection-resolver :rich 3) "rust"
                                               (list (cons 0 12)) (tuatara.text:string->rope "fn main() {}") 0 12)))
  (is eq :none (symbol-value 'tuatara.syntax:*helper*))
  (let* ((text (format nil "#+begin_src rust~%fn main() {}~%#+end_src~%"))
         (buffer (tuatara.buffer:make-buffer "*org-blocks*" :text text))
         (helpers '()))
    (sb-int:encapsulate 'tuatara.syntax::parse-texts 'which
                        (lambda (function &rest arguments)
                          (push (tuatara.syntax::current-helper) helpers)
                          (apply function arguments)))
    (unwind-protect
         (progn
           ;; its own helper started, then the blocks coloured
           (true (tuatara.syntax:buffer-helper buffer))
           (true (tuatara.defaults::org-src-highlights buffer (tuatara.buffer:buffer-text buffer)
                                                       (list (list "rust" 17 30)) 0 (length text)))
           (true helpers)
           (true (every (lambda (helper) (and helper (eq :own (tuatara.syntax:helper-kind helper))
                                              (eq helper (tuatara.syntax:buffer-helper buffer))))
                        helpers)))
      (sb-int:unencapsulate 'tuatara.syntax::parse-texts 'which)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax scanner-cannot-write-files)
  ;; a scanner writing a file ("!w" and a path) is refused by the sandbox:
  ;; the file is not made, and the parse goes on
  (call-with-misbehaving-grammar
   (lambda (grammar directory)
     (let ((path (uiop:native-namestring (merge-pathnames "written-by-scanner" directory))))
       (call-with-own-helper
        (lambda (helper)
          (let ((parser (tuatara.syntax:make-parser grammar helper)))
            (let ((tree (tuatara.syntax:parse-rope parser (tuatara.text:string->rope (format nil "abc !w~a def" path)))))
              (true tree)
              (when tree (tuatara.syntax:free-tree tree))))))
       ;; without the sandbox the program is only a process of its own, and may write
       (is eq (not (eq :ready (tuatara.io:sandbox-status-now))) (and (probe-file path) t))))))

(define-test (syntax scanner-writing-past-its-buffer-faults)
  ;; a scanner writing past the buffer for its state, a little or much,
  ;; faults on the page after it before it reaches anything else, ending the
  ;; program parsing; in a buffer the grammar is turned off, and the editor
  ;; carries on, other text parsed by another
  (call-with-misbehaving-grammar
   (lambda (grammar directory)
     (declare (ignore directory))
     (dolist (text '("abc !o def" "abc !O def"))
       (let ((parser (tuatara.syntax:make-parser grammar (tuatara.syntax:kept-helper :shared))))
         (multiple-value-bind (tree why unusable) (tuatara.syntax:parse-rope parser (tuatara.text:string->rope text))
           (false tree)
           (is eq :crashed why "~s" text)
           (true unusable)
           (false (tuatara.syntax:helper-alive (tuatara.syntax::parser-helper parser)))))
       (let ((said nil))
         (unwind-protect
              (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.syntax:host-say-syntax-fault
                                                                 (lambda (syntax) (setf said syntax)))))
                (multiple-value-bind (buffer syntax) (parse-in-buffer grammar text)
                  (unwind-protect
                       (progn
                         (is eq syntax said)
                         (true (tuatara.syntax::grammar-off-p grammar (tuatara.syntax::syntax-helper syntax)) "~s" text)
                         (true (tuatara.syntax:syntax-broken syntax))
                         ;; editing goes on, and another language still parses
                         (tuatara.buffer:buffer-insert buffer 0 "more ")
                         (let ((parser (tuatara.syntax:make-parser (tuatara.syntax:find-grammar "json")
                                                                   (tuatara.syntax:kept-helper :shared))))
                           (unwind-protect
                                (let ((tree (tuatara.syntax:parse-rope parser (tuatara.text:string->rope "[1, 2]"))))
                                  (true tree)
                                  (when tree (tuatara.syntax:free-tree tree)))
                             (tuatara.syntax:delete-parser parser))))
                    (tuatara.syntax:detach-syntax buffer)
                    (tuatara.buffer:kill-buffer buffer))))
           (setf (tuatara.syntax:grammar-faulted grammar) nil)))))))

(define-test (syntax parse-ends-when-memory-runs-out-reading)
  ;; memory running out as a reply is read finishes the parse, given up as memory
  ;; running short, so the next is asked for and nothing waits for it
  (let ((buffer (tuatara.buffer:make-buffer "*syntax-short*" :text "fn main() {}")))
    (sb-int:encapsulate 'tuatara.syntax::parse-rope 'short
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (error 'storage-condition)))
    (unwind-protect
         (let* ((syntax (tuatara.syntax:attach-syntax buffer (tuatara.syntax:find-grammar "rust")))
                (tuatara.syntax:*syntax-wait* 5)
                (began (get-internal-real-time)))
           (false (tuatara.syntax:syntax-ready-tree syntax))
           (true (< (- (get-internal-real-time) began) (* 4 internal-time-units-per-second)))
           (false (tuatara.syntax::syntax-job syntax))
           (is eq :short (tuatara.syntax:syntax-broken syntax)))
      (sb-int:unencapsulate 'tuatara.syntax::parse-rope 'short)
      (tuatara.syntax:detach-syntax buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax connection-cut-short-not-used-again)
  ;; a connection whose reply was not read whole is closed, not given to the next call,
  ;; which would read the rest of that reply as its own
  (let ((grammar (tuatara.syntax:find-grammar "rust"))
        (failed nil))
    (sb-int:encapsulate 'tuatara.io:foreign-transfer 'short
                        (lambda (function fd sap size direction deadline)
                          (if (and (eq direction :read) (>= size 16) (not failed))
                              (progn (setf failed t) (error 'storage-condition))
                              (funcall function fd sap size direction deadline))))
    (unwind-protect
         (handler-case (tuatara.syntax:compile-query grammar "(identifier) @cut.short")
           (storage-condition () nil))
      (sb-int:unencapsulate 'tuatara.io:foreign-transfer 'short))
    (true failed)
    (let ((helper (tuatara.syntax::kept-helper :rules)))
      (true (notany #'tuatara.syntax::call-open (tuatara.syntax::helper-idle helper))))
    (true (tuatara.syntax:compile-query grammar "(identifier) @read.whole"))))

(define-test (syntax refresh-tick-asks-for-the-soonest-retry)
  ;; with two buffers waiting for their grammar, the tick asks to be called at the nearer retry whichever it
  ;; reads last
  (let ((slow (tuatara.buffer:make-buffer "*slow*" :text "a"))
        (quick (tuatara.buffer:make-buffer "*quick*" :text "a"))
        (awaited (copy-structure (language-named 'rust)))
        (now (get-internal-real-time)))
    (unwind-protect
         (progn
           (setf (slot-value awaited 'tuatara.defaults::grammar) "nobodyanswers")
           (loop for (buffer seconds) in (list (list slow 100) (list quick 2))
                 do (setf (tuatara.buffer:buffer-local buffer :syntax-pending) awaited
                          (tuatara.buffer:buffer-local buffer :syntax-pending-next)
                          (+ now (* seconds internal-time-units-per-second))))
           (dolist (order (list (list slow quick) (list quick slow)))
             (let ((wait (let ((tuatara.buffer:*buffers* order))
                           (tuatara.defaults::syntax-refresh-tick nil))))
               (true (and wait (< wait 3)) "~a" wait))))
      (tuatara.buffer:kill-buffer slow)
      (tuatara.buffer:kill-buffer quick))))

;; The first tick after a grammar's load, which wakes the editor, starts the parse of a buffer that waits for it,
;; though the pause between two tries is not over.
(define-test (syntax grammar-loaded-parses-at-the-next-tick)
  (with-test-buffer (b "*grammar-awaited*" :text "fn main() {}")
    (tuatara.modes:set-major-mode b 'tuatara.defaults::rust-mode)
    (true (tuatara.syntax:find-grammar "rust"))
    (tuatara.syntax:detach-syntax b)
    (let ((tuatara.buffer:*buffers* (list b)))
      (setf (tuatara.buffer:buffer-local b :syntax-pending) (language-named 'rust)
            (tuatara.buffer:buffer-local b :syntax-pending-tries) 6
            (tuatara.buffer:buffer-local b :syntax-pending-next)
            (+ (get-internal-real-time) (* 100 internal-time-units-per-second)))
      (tuatara.defaults::syntax-refresh-tick nil)
      (true (tuatara.syntax:buffer-syntax b))
      (false (tuatara.buffer:buffer-local b :syntax-pending)))))

(define-test (syntax faults-noted-at-once-all-kept)
  ;; grammars gone wrong noted on several threads at once, for a helper and for a buffer, are
  ;; every one kept
  (let ((helper (tuatara.syntax::%make-helper nil -1 '() :own))
        (buffer (tuatara.buffer:make-buffer " faults-at-once")))
    (unwind-protect
         (let ((threads (loop for n below 4
                              collect (let ((n n))
                                        (sb-thread:make-thread
                                         (lambda ()
                                           (dotimes (i 500)
                                             (let ((name (format nil "grammar-~d-~d" n i)))
                                               (tuatara.syntax::note-faulted helper name)
                                               (tuatara.syntax::note-faulted buffer name)))))))))
           (mapc #'sb-thread:join-thread threads)
           (is = 2000 (length (tuatara.syntax::faulted-names helper)))
           (is = 2000 (length (tuatara.syntax::faulted-names buffer))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (syntax offset-too-large-for-a-request-refused)
  ;; a number that does not fit the octets a request gives it, an offset past 4 GiB in a 32-bit field, is
  ;; refused, nothing added, never cut to its low bits
  (multiple-value-bind (mine theirs) (tuatara.io::socket-pair)
    (let* ((helper (tuatara.syntax::%make-helper nil mine '() :own))
           (call (tuatara.syntax::make-call helper mine)))
      (unwind-protect
           (let ((size (tuatara.syntax::call-out-size call)))
             (fail (tuatara.syntax::call-u32 call (expt 2 32)))
             (is = size (tuatara.syntax::call-out-size call))
             (tuatara.syntax::call-u32 call (1- (expt 2 32)))
             (tuatara.syntax::call-u64 call (expt 2 32))
             (is = (+ size 12) (tuatara.syntax::call-out-size call)))
        (tuatara.syntax::close-call call)
        (tuatara.runtime:close-fd-quietly theirs)))))

(define-test (syntax reply-waited-for-without-waking)
  ;; a call that asks nothing while it waits for its reply sleeps until the reply or its deadline,
  ;; not waking every few milliseconds
  (multiple-value-bind (mine theirs) (tuatara.io::socket-pair)
    (let* ((helper (tuatara.syntax::%make-helper nil mine '() :own))
           (call (tuatara.syntax::make-call helper mine))
           (polls 0))
      (unwind-protect
           (progn
             (sb-int:encapsulate 'tuatara.io:poll-fd 'count
                                 (lambda (original &rest arguments) (incf polls) (apply original arguments)))
             (unwind-protect
                  (is eq :late (tuatara.syntax::call-reply call (tuatara.runtime:deadline-in 0.3) 1024 :late :drop))
               (sb-int:unencapsulate 'tuatara.io:poll-fd 'count))
             (true (< polls 6) "~d looks in 0.3 s" polls))
        (tuatara.syntax::close-call call)
        (tuatara.runtime:close-fd-quietly theirs)))))

(define-test (syntax start-in-the-background-names-its-buffer)
  ;; a helper started in the background for one buffer has the editor paint the frames showing that buffer alone
  (let* ((named '())
         (tuatara.runtime:*host* (make-answering-host 'tuatara.runtime:host-wake
                                                      (lambda (buffers ranges)
                                                        (declare (ignore ranges))
                                                        (push buffers named)))))
    (tuatara.syntax::start-in-background (constantly nil) (constantly nil) '(:a-buffer))
    (true (wait-until (lambda () named) 10))
    (is equal '((:a-buffer)) named)))

(define-test (syntax own-helper-started-names-its-buffer)
  ;; a buffer whose own helper is started in the background, the sandbox not yet known, is the one named
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*own-helper*") :text "x"))
         (named '())
         (tuatara.runtime:*host* (make-answering-host 'tuatara.runtime:host-wake
                                                      (lambda (buffers ranges)
                                                        (declare (ignore ranges))
                                                        (push buffers named)))))
    (unwind-protect
         (with-functions-replaced ((tuatara.syntax::waiting-allowed-p (constantly nil))
                                   (tuatara.syntax::buffer-text-trusted-p (constantly nil))
                                   (tuatara.syntax::helpers-refused-p (constantly nil))
                                   (tuatara.syntax::helper-program-missing-p (constantly nil))
                                   (tuatara.syntax::usable-helper-program (constantly t))
                                   (tuatara.io:sandbox-status-now (constantly :unknown))
                                   (tuatara.syntax::buffer-helper (constantly nil)))
           (false (tuatara.syntax::buffer-helper-soon buffer))
           (true (wait-until (lambda () named) 10))
           (is equal (list (list buffer)) named))
      (tuatara.buffer:kill-buffer buffer))))
