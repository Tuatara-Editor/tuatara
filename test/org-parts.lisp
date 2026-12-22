;;;; test/org-parts.lisp --- An Org buffer in parts: kept up with each change, read as the whole parse reads.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun org-parts-corpus ()
  "The Org texts of test/org/, each once as written, once with letters of
more than one octet in it, and once with its lines ending in CR LF."
  (loop for name in '("headlines" "blocks" "lists" "tables" "objects" "edge" "found")
        for text = (uiop:read-file-string (asdf:system-relative-pathname :tuatara (format nil "test/org/~a.org" name)))
        collect (cons text nil)
        collect (cons (substitute #\å #\a (substitute #\ö #\o text)) nil)
        collect (cons (cl-ppcre:regex-replace-all (string #\Newline) text (format nil "~c~%" #\Return)) t)))

(defun org-parts-buffer (text crlf)
  "A new buffer holding TEXT, its lines ending in CR LF when CRLF is true."
  (let ((buffer (org-internals-buffer text)))
    (when crlf (setf (tuatara.buffer:buffer-local buffer :line-ending) :crlf))
    buffer))

(defun org-parts-summary (buffer)
  "BUFFER's parts as data: (START LEVEL TODO-LINES) for each, and the TODO keywords."
  (let ((parts (tuatara.defaults::org-buffer-parts buffer)))
    (list (loop for i below (tuatara.defaults::org-parts-count parts)
                for part = (tuatara.defaults::org-part-at parts i)
                collect (list (tuatara.defaults::org-part-start parts i) (tuatara.defaults::org-part-level part)
                              (tuatara.defaults::org-part-todo-lines part)))
          (tuatara.defaults::org-parts-todo-keywords parts))))

(defun org-parts-afresh (buffer)
  "BUFFER's parts as ORG-PARTS-SUMMARY has them, found again from nothing."
  (let ((kept (tuatara.buffer:buffer-local buffer 'tuatara.defaults::org-parts)))
    (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::org-parts) nil)
    (prog1 (org-parts-summary buffer)
      (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::org-parts) kept))))

(defun org-parts-whole-view (buffer)
  "An ORG-VIEW of all of BUFFER from its whole parse, as ORG-PARSE reads it:
the carriage returns before newlines left out only where lines end in CR LF."
  (multiple-value-bind (text returns) (if (tuatara.defaults::buffer-crlf-p buffer)
                                          (tuatara.defaults::org-strip-returns (tuatara.buffer:buffer-string buffer))
                                          (values (tuatara.buffer:buffer-string buffer) nil))
    (tuatara.defaults::make-org-view (tuatara.defaults::org-parse text) text 0
                                     (tuatara.buffer:buffer-size buffer) returns t)))

(defun org-parts-colours (buffer views)
  "The colours of all of BUFFER from VIEWS, in order of where they begin (code in its language's colours left out)."
  (let ((size (tuatara.buffer:buffer-size buffer)))
    (with-functions-replaced ((tuatara.defaults::org-src-cached-highlights (lambda (&rest arguments)
                                                                             (declare (ignore arguments)) nil)))
      (stable-sort (loop for view in views
                         append (apply #'append (tuatara.defaults::org-view-colours buffer view 0 size nil)))
                   #'< :key #'first))))

(define-test (org-internals parts-colour-as-the-whole-parse)
  ;; the colours and hidden parts of links read from the parts are those the parse of the whole text gives,
  ;; letters of more octets than one and lines ending in CR LF too
  (dolist (entry (org-parts-corpus))
    (destructuring-bind (text . crlf) entry
      (let ((buffer (org-parts-buffer text crlf)))
        (unwind-protect
             (let* ((size (tuatara.buffer:buffer-size buffer))
                    (whole (org-parts-whole-view buffer))
                    (parts (tuatara.defaults::org-views buffer 0 size))
                    (expected (org-parts-colours buffer (list whole))))
               (true expected)
               (is equal expected (org-parts-colours buffer parts))
               ;; and read from the whole parse, once one is made
               (let ((tuatara.defaults::*org-parse-at-once* most-positive-fixnum))
                 (tuatara.defaults::org-buffer-parse buffer))
               (let ((from-whole (tuatara.defaults::org-views buffer 0 size)))
                 (true (every #'tuatara.defaults::org-view-root from-whole))
                 (is equal expected (org-parts-colours buffer from-whole)))
               (is equal (loop for (s e text) in (tuatara.defaults::org-hidden-chars
                                                   (tuatara.defaults::org-view-tree whole)
                                                   0 (length (tuatara.defaults::org-view-text whole)))
                               collect (list (tuatara.defaults::org-view-byte buffer whole s)
                                             (tuatara.defaults::org-view-byte buffer whole e)
                                             text nil))
                   (tuatara.defaults::org-hidden-ranges buffer 0 size :cache nil)))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (org-internals parts-kept-as-made-afresh)
  ;; after each of many changes, the parts kept up are those found again from nothing, and each part's parse
  ;; that of its text: stars typed and taken away, lines joined and split, a #+TODO: line written, many changes at once
  (let ((*random-state* (sb-ext:seed-random-state 2026))
        (pieces (list "* " "** " "*" " "
                      (string #\Newline)
                      (format nil "~%* New~%")
                      (format nil "#+TODO: NEXT | DONE~%")
                      "NEXT " "é" "x" (format nil "~%~%") ":END:" "#+begin_src")))
    (dolist (entry (org-parts-corpus))
      (destructuring-bind (text . crlf) entry
        (unless crlf
          (let ((buffer (org-parts-buffer text nil)))
            (unwind-protect
                 (dotimes (step 120)
                   (let* ((rope (tuatara.buffer:buffer-text buffer))
                          (size (tuatara.text:rope-octet-length rope))
                          (edits (sort (loop repeat (1+ (random 3))
                                             collect (let* ((start (tuatara.text:rope-char-start rope
                                                                                                 (random (1+ size))))
                                                            (end (if (zerop (random 3))
                                                                     (tuatara.text:rope-char-start rope
                                                                                                   (min size
                                                                                                        (+
                                                                                                         start
                                                                                                         (random 12))))
                                                                     start)))
                                                       (tuatara.text:make-edit start end (tuatara.text:string-octets (nth (random (length pieces)) pieces)))))
                                       #'< :key #'tuatara.text:edit-start))
                          ;; apart, as a batch takes them
                          (edits (loop with last = -1
                                       for e in edits
                                       when (> (tuatara.text:edit-start e) last)
                                         collect e and do (setf last (tuatara.text:edit-end e)))))
                     (tuatara.buffer:buffer-edit buffer (coerce edits 'vector))
                     ;; every other change taken in at once, the rest two at a time
                     (when (or (evenp step) (= step 119))
                       (let ((kept (org-parts-summary buffer)))
                         (is equal (org-parts-afresh buffer) kept)
                         ;; each part's parse of its text as it is now
                         (dolist (view (tuatara.defaults::org-views buffer 0 (tuatara.buffer:buffer-size buffer)))
                           (is string=
                               (tuatara.buffer:buffer-string buffer :start (tuatara.defaults::org-view-from view)
                                                                    :end (tuatara.defaults::org-view-to view))
                               (tuatara.defaults::org-view-text view))
                           (is equalp (org-tree-data (tuatara.defaults::org-parse (tuatara.defaults::org-view-text view)
                                                                                  :todo-keywords (second kept)))
                               (org-tree-data (tuatara.defaults::org-view-tree view))))))))
              (tuatara.buffer:kill-buffer buffer))))))))

(defun org-tree-data (node)
  "NODE and what is under it as data: type, positions and children, to compare two parses."
  (list (tuatara.defaults::org-node-type node)
        (tuatara.defaults::org-node-begin node)
        (tuatara.defaults::org-node-end node)
        (tuatara.defaults::org-node-contents-begin node) (tuatara.defaults::org-node-contents-end node)
        (tuatara.defaults::org-property node :todo-keyword)
        (mapcar #'org-tree-data (tuatara.defaults::org-node-children node))))

(defun org-typing-garbage (octets keys)
  "The octets consed while KEYS letters are typed in the middle of an Org text OCTETS long and drawn after each."
  (let* ((one (format nil "* TODO Heading~%Some *bold* text, a [[https://example.org][link]] and =code=.~%- an item~%- [ ] a box~%~%"))
         (text (with-output-to-string (out) (loop repeat (ceiling octets (length one)) do (write-string one out))))
         (middle (1+ (position #\Newline text :start (floor (length text) 2))))
         (before 0) (consed 0))
    ;; each change's colours made before the next key, however large the text: no parse in the background to wait for
    (let ((tuatara.defaults::*org-parse-at-once* most-positive-fixnum))
      (run-keys (list "M-x o r g - m o d e RET"
                      (lambda () (setf (tuatara.buffer:buffer-point (session-buffer tuatara.command:*editor*)) middle))
                      "i x" :tick
                      (lambda () (setf before (bytes-consed)))
                      (format nil "~{~a~^ ~}" (make-list keys :initial-element "y"))
                      (lambda () (setf consed (- (bytes-consed) before)))
                      "C-g")
                :text text :width 100 :height 30))
    consed))

(define-test (org-internals typing-costs-the-part-not-the-file)
  ;; a key typed in a large Org file makes the garbage of the part it is typed in, not of the file:
  ;; the whole file was parsed again for each, 2.5 MB of garbage for each key more for each 100 KB more of file
  (flet ((per-key (octets)
           (/ (- (loop repeat 2 minimize (org-typing-garbage octets 30))
                 (loop repeat 2 minimize (org-typing-garbage octets 10)))
              20)))
    (let ((per-100-kb (/ (- (per-key 400000) (per-key 100000)) 3)))
      (true (< per-100-kb 20000) "~:d octets for each key, for each 100 KB more of file" (round per-100-kb)))))

(define-modal-test (org typed-headlines-coloured-at-once)
  ;; a headline typed in the middle of a note is coloured as one at once; its star taken away, the line is text again
  (let ((text (with-output-to-string (out)
                (dotimes (i 40) (format out "* Heading ~d~%Text of ~d.~%" i i)))))
    (flet ((after (at keys)
             (let ((tuatara-user:*org-bullets* nil) (tuatara-user:*org-startup-indented* nil))
               (run-keys (list "M-x o r g - m o d e RET"
                               (lambda ()
                                 (setf (tuatara.buffer:buffer-point (session-buffer tuatara.command:*editor*))
                                       (search at text)))
                               keys)
                         :text text :width 80 :height 12)))
           (row-of (f words)
             (loop for row below 11 when (search words (tuatara.frontend.fake:fake-screen-line f row)) return row)))
      (let* ((f (after "Text of 20." "i * * SPC N e w RET C-g"))
             (row (row-of f "** New")))
        (true row)
        (true (org-faces-include f row "** New" :org-level-2)))
      (let* ((f (after "* Heading 20" "d"))
             (row (row-of f "Heading 20")))
        (true row)
        (true (loop for (nil face) in (org-row-faces f row) never (eq (if (listp face) (first face) face) :org-level-1)))
        (true (org-faces-include f (- row 2) "* Heading 19" :org-level-1))))))

(defun org-node-full-data (node)
  "NODE and everything under it as data, every slot and property (a
headline's title objects too), to tell two parses apart."
  (list (tuatara.defaults::org-node-type node)
        (tuatara.defaults::org-node-begin node)
        (tuatara.defaults::org-node-end node)
        (tuatara.defaults::org-node-contents-begin node) (tuatara.defaults::org-node-contents-end node)
        (tuatara.defaults::org-node-post-blank node) (tuatara.defaults::org-node-post-affiliated node)
        (loop for (key value) on (tuatara.defaults::org-node-properties node) by #'cddr
              unless (eq key :children-vector)
                collect key and collect (if (eq key :title) (mapcar #'org-node-full-data value) value))
        (mapcar #'org-node-full-data (tuatara.defaults::org-node-children node))))

(defun org-parts-random-edits (buffer pieces)
  "Make one batch of one to three random edits in BUFFER, each putting one of PIECES somewhere."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (size (tuatara.text:rope-octet-length rope))
         (edits (sort (loop repeat (1+ (random 3))
                            collect (let* ((start (tuatara.text:rope-char-start rope (random (1+ size))))
                                           (end (if (zerop (random 3))
                                                    (tuatara.text:rope-char-start rope (min size (+ start (random 12))))
                                                    start)))
                                      (tuatara.text:make-edit start end (tuatara.text:string-octets (nth (random (length pieces)) pieces)))))
                      #'< :key #'tuatara.text:edit-start)))
    (tuatara.buffer:buffer-edit buffer (coerce (loop with last = -1
                                                     for e in edits
                                                     when (> (tuatara.text:edit-start e) last)
                                                       collect e and do (setf last (tuatara.text:edit-end e)))
                                               'vector))))

(define-test (org-internals whole-parse-made-of-parts)
  ;; the whole parse commands read, made of the parts' parses, is the parse of the whole text, node for node,
  ;; and where its text lost its carriage returns as they are: after each of many changes, CR LF too
  (let ((*random-state* (sb-ext:seed-random-state 2027))
        (tuatara.defaults::*org-parse-at-once* most-positive-fixnum)
        (pieces (list "* " "** " "*" "*	" " "
                      (string #\Newline)
                      (format nil "~%* New~%")
                      (format nil "#+TODO: NEXT | DONE~%")
                      "NEXT " "COMMENT " "é" "x"
                      (format nil "~%~%") ":END:"
                      (format nil "~%:PROPERTIES:~%:ID: 1~%:END:~%")
                      "#+begin_src" (format nil "~%#+end_src~%") "[[a][b]] *bold* "))
        (compared 0))
    (dolist (entry (org-parts-corpus))
      (destructuring-bind (text . crlf) entry
        (let ((buffer (org-parts-buffer text crlf)))
          (unwind-protect
               (dotimes (step 60)
                 (when (plusp step)
                   (if crlf
                       ;; lines kept ending in CR LF: no newline typed alone
                       (org-parts-random-edits buffer
                                               (list "* " "x" "é" "*" " " (format nil "~c~%* N~c~%" #\Return #\Return)))
                       (org-parts-random-edits buffer pieces)))
                 (when (or (evenp step) (= step 59))
                   (let* ((parse (tuatara.defaults::org-buffer-parse buffer))
                          (tree (tuatara.defaults::org-parse-tree parse))
                          (tree-text (tuatara.defaults::org-parse-text parse)))
                     (multiple-value-bind (whole returns) (tuatara.defaults::org-strip-returns (tuatara.buffer:buffer-string buffer))
                       (incf compared)
                       (is string= whole tree-text)
                       (is equal (org-node-full-data (tuatara.defaults::org-parse whole)) (org-node-full-data tree))
                       (when crlf
                         (is equalp returns
                             (tuatara.defaults::org-state-returns (tuatara.defaults::org-buffer-state buffer)))
                         (is equalp returns (tuatara.defaults::org-parts-returns buffer)))))))
            (tuatara.buffer:kill-buffer buffer)))))
    (true (< 600 compared))))

(define-test (org-internals blocks-key-follows-the-blocks)
  ;; what language servers see of a note is worked out again when its blocks change, not for text typed elsewhere
  (let ((buffer (org-parts-buffer (format nil "* A~%Prose here.~%#+begin_src python~%x = 1~%#+end_src~%* B~%More prose.~%") nil)))
    (unwind-protect
         (flet ((key () (tuatara.defaults::org-blocks-key buffer))
                (insert (at text) (tuatara.buffer:buffer-edit buffer (vector (tuatara.text:make-edit at at (tuatara.text:string-octets text))))))
           (let ((before (key)))
             (insert 6 "Words ")
             (insert (search "More" (tuatara.buffer:buffer-string buffer)) "Even ")
             (is equal before (key))
             (insert (search "python" (tuatara.buffer:buffer-string buffer)) "r")
             (false (equal before (key)))
             (let ((again (key)))
               (insert (search "#+end_src" (tuatara.buffer:buffer-string buffer)) "x")
               (false (equal again (key))))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals large-part-typed-in-without-lag)
  ;; typing in a note of one large part (no headlines): its parse in the background is put off while typing goes
  ;; on, not made again for each key, so that the garbage of each key stays small; it is parsed once typing pauses
  (let* ((text (with-output-to-string (out)
                 (dotimes (i 6000) (format out "- item ~d with *bold* and a [[https://x.org][link]]~%" i))))
         (middle (1+ (position #\Newline text :start (floor (length text) 2))))
         (before 0) (consed 0) (view nil))
    (labels ((buffer () (session-buffer tuatara.command:*editor*))
             (settled ()
               (loop repeat 400
                     until (let ((v (tuatara.defaults::org-view-at (buffer) middle)))
                             (and v (tuatara.defaults::org-view-current v)))
                     do (sleep 0.01))))
      (run-keys (append (list "M-x o r g - m o d e RET"
                              (lambda () (setf (tuatara.buffer:buffer-point (buffer)) middle))
                              "i x" :tick #'settled
                              (lambda () (setf before (bytes-consed))))
                        ;; fifty keys a second
                        (loop repeat 40 append (list "y" (lambda () (sleep 0.02))))
                        (list (lambda () (setf consed (- (bytes-consed) before)))
                              (lambda () (sleep 0.3)) :tick #'settled
                              (lambda () (setf view (tuatara.defaults::org-view-at (buffer) middle)))
                              "C-g"))
                :text text :width 100 :height 30))
    ;; each key's parse was 6 MB of garbage
    (true (< (/ consed 40) 300000) "~:d octets for each key" (round consed 40))
    (true (tuatara.defaults::org-view-current view))))

(define-test (org-internals whole-parse-after-a-change-parses-the-part)
  ;; the whole parse a command reads, after a key typed in a large note, parses only the part typed in:
  ;; the whole text was parsed again, 1.9 s for 10 MB
  (let* ((one (format nil "* Heading~%Some *bold* text and a [[https://x.org][link]].~%- an item~%~%"))
         (text (with-output-to-string (out) (loop repeat 6000 do (write-string one out))))
         (buffer (org-parts-buffer text nil))
         (parsed 0)
         (parse (fdefinition 'tuatara.defaults::org-parse)))
    (unwind-protect
         (let ((tuatara.defaults::*org-parse-at-once* most-positive-fixnum))
           (tuatara.defaults::org-buffer-parse buffer)
           (tuatara.buffer:buffer-edit buffer
                                       (vector (tuatara.text:make-edit 200000 200000 (tuatara.text:string-octets "x"))))
           (with-functions-replaced ((tuatara.defaults::org-parse (lambda (text &rest arguments)
                                                                     (incf parsed (length text))
                                                                     (apply parse text arguments))))
             (let* ((parse (tuatara.defaults::org-buffer-parse buffer))
                    (tree (tuatara.defaults::org-parse-tree parse))
                    (whole (tuatara.defaults::org-parse-text parse)))
               (true tree)
               (is = (1+ (length text)) (length whole))))
           (true (< 0 parsed 1000) "~:d characters parsed" parsed))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals returns-found-again-for-the-part-changed)
  ;; where a CR LF note's text lost its carriage returns, after a change: found again in the part changed, not
  ;; in the whole text
  (let* ((one (format nil "* Heading~c~%Some text.~c~%~c~%" #\Return #\Return #\Return))
         (text (with-output-to-string (out) (loop repeat 20000 do (write-string one out))))
         (buffer (org-parts-buffer text t))
         (read 0)
         (find (fdefinition 'tuatara.defaults::org-returns-in-rope)))
    (unwind-protect
         (progn
           (tuatara.defaults::org-returns-of buffer)
           (tuatara.buffer:buffer-edit buffer
                                       (vector (tuatara.text:make-edit 200000 200000 (tuatara.text:string-octets "x"))))
           (with-functions-replaced ((tuatara.defaults::org-returns-in-rope
                                      (lambda (rope &rest arguments &key
                                                                      (start 0)
                                                                      (end (tuatara.text:rope-octet-length rope)))
                                        (incf read (- end start))
                                        (apply find rope arguments))))
             (is equalp (nth-value 1 (tuatara.defaults::org-strip-returns (tuatara.buffer:buffer-string buffer)))
                 (tuatara.defaults::org-returns-of buffer)))
           (true (< read 1000) "~:d octets read" read))
      (tuatara.buffer:kill-buffer buffer))))

(defun org-parts-many (count)
  "A text of COUNT short parts, a headline and a line under each."
  (with-output-to-string (out)
    (dotimes (i count) (format out "* H~d~%text~%" i))))

(define-test (org-internals edits-in-a-batch-cost-alike-however-many-parts)
  ;; a batch of many edits (a replacement of every match) is taken in at once: each edit costs alike whatever
  ;; the number of parts, where each moved every part after it (110 µs an edit at 100,000 parts)
  (flet ((seconds (parts edits)
           (let* ((text (org-parts-many parts))
                  (buffer (org-parts-buffer text nil)))
             (unwind-protect
                  (progn
                    (tuatara.defaults::org-buffer-parts buffer)
                    (let ((step (floor (length text) edits)))
                      (tuatara.buffer:buffer-edit buffer (coerce (loop for i below edits
                                                                       collect (tuatara.text:make-edit (+ 3 (* i step))
                                                                                                       (+ 3 (* i step))
                                                                                                       (tuatara.text:string-octets "y")))
                                                                 'vector)))
                    (let ((start (monotonic-seconds)))
                      (tuatara.defaults::org-buffer-parts buffer)
                      (- (monotonic-seconds) start)))
               (tuatara.buffer:kill-buffer buffer)))))
    (let ((per-edit (/ (- (seconds 80000 8000) (seconds 80000 2000)) 6000)))
      (true (< per-edit 2/100000) "~,1f µs for each edit more, at 80,000 parts" (* 1000000 per-edit)))))

(define-test (org-internals whole-parse-holds-the-parts)
  ;; once the whole parse is made, the parts are read from it: no part keeps a parse of its own, nothing is
  ;; held twice, and a large part is not parsed again
  (let* ((big (with-output-to-string (out) (dotimes (i 600) (format out "- item ~d with *bold* text~%" i))))
         (text (concatenate 'string (format nil "* A~%") big (org-parts-many 50)))
         (buffer (org-parts-buffer text nil))
         (parsed 0)
         (parse (fdefinition 'tuatara.defaults::org-parse)))
    (unwind-protect
         (let ((tuatara.defaults::*org-parse-at-once* 8192))
           (tuatara.defaults::org-views buffer 0 (tuatara.buffer:buffer-size buffer))
           (let ((tuatara.defaults::*org-parse-at-once* most-positive-fixnum))
             (tuatara.defaults::org-buffer-parse buffer))
           (let ((parts (tuatara.defaults::org-buffer-parts buffer)))
             (true (loop for i below (tuatara.defaults::org-parts-count parts)
                         never (tuatara.defaults::org-part-parse (tuatara.defaults::org-part-at parts i)))))
           (with-functions-replaced ((tuatara.defaults::org-parse (lambda (text &rest arguments)
                                                                     (incf parsed (length text))
                                                                     (apply parse text arguments))))
             (let ((views (tuatara.defaults::org-views buffer 0 (tuatara.buffer:buffer-size buffer))))
               (true (every #'tuatara.defaults::org-view-current views))
               (true (every #'tuatara.defaults::org-view-root views))))
           (is = 0 parsed))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals block-specs-follow-the-files-open)
  ;; what language servers see of a note is worked out again when a file is opened, a block written to a
  ;; file open in a buffer being seen by the note's own name
  (let ((note (org-parts-buffer (format nil "#+begin_src python :tangle x.py~%x = 1~%#+end_src~%") nil)))
    (unwind-protect
         (let ((before (tuatara.lsp::org-block-specs-key note))
               (other (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "x.py"))))
           (unwind-protect
                (progn (setf (tuatara.buffer:buffer-file other) #p"/tmp/x.py")
                       ;; as visiting a file tells of it, by the hook the editor puts it on
                       (tuatara.lsp::open-files-changed other)
                       (false (equal before (tuatara.lsp::org-block-specs-key note))))
             (tuatara.buffer:kill-buffer other)))
      (tuatara.buffer:kill-buffer note))))

(define-test (org-internals prose-ranges-kept-for-part-and-whole)
  ;; telling prose from the whole parse and from a part's, one after the other, works each out once
  (let* ((buffer (org-parts-buffer (org-parts-many 30) nil))
         (worked 0)
         (laid-out (fdefinition 'tuatara.defaults::org-laid-out-ranges)))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::org-mode)
           (with-functions-replaced ((tuatara.defaults::org-laid-out-ranges (lambda (&rest arguments)
                                                                               (incf worked)
                                                                               (apply laid-out arguments))))
             (dotimes (i 3)
               (funcall (tuatara.defaults::prose-test buffer) 20)
               (tuatara.defaults::org-prose-p buffer 20)))
           (true (<= worked 2) "worked out ~d times" worked))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals parts-found-in-time-with-their-number)
  ;; the parts of a note with many headlines and blocks are found in time growing with them alone: each part
  ;; looked through all the block lines of the text, 0.9 s for a note of 10 MB
  (flet ((seconds (count)
           (let ((buffer (org-parts-buffer (with-output-to-string (out)
                                             (dotimes (i count)
                                               (format out "* H~d~%#+begin_src lisp~%(f)~%#+end_src~%" i)))
                                           nil)))
             (unwind-protect
                  (loop repeat 2
                        minimize (progn
                                   (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::org-parts) nil)
                                   (let ((start (monotonic-seconds)))
                                     (tuatara.defaults::org-buffer-parts buffer)
                                     (- (monotonic-seconds) start))))
               (tuatara.buffer:kill-buffer buffer)))))
    (let ((per-thousand (/ (- (seconds 32000) (seconds 8000)) 24)))
      (true (< per-thousand 5/1000) "~,2f ms for each thousand parts more" (* 1000 per-thousand)))))

(define-test (org-internals older-whole-parse-keeps-newer-part-parse)
  ;; a whole parse asked for before a change in a large part, taken in after that part's own newer parse:
  ;; the newer parse stays, the part coloured from it, not let go until it is parsed again
  (let* ((tuatara.defaults::*org-parse-at-once* 500)
         (body (with-output-to-string (o) (dotimes (i 100) (format o "line ~d with *bold*~%" i))))
         (text (format nil "* Q~%q~%* P~%~a* R~%r~%" body))
         (buffer (org-parts-buffer text nil))
         (at (+ (search "* P" text) 10)))
    (unwind-protect
         (flet ((edit (start string)
                  (tuatara.buffer:buffer-edit buffer
                                              (vector (tuatara.text:make-edit start start
                                                                              (tuatara.text:string-octets string)))))
                (view () (tuatara.defaults::org-view-at buffer at)))
           (loop repeat 500
                 until (every #'tuatara.defaults::org-view-current
                              (tuatara.defaults::org-views buffer 0 (tuatara.buffer:buffer-size buffer)))
                 do (sleep 0.005))
           (loop repeat 500
                 do (tuatara.defaults::org-buffer-parse buffer)
                 until (tuatara.defaults::org-parse-current-p buffer)
                 do (sleep 0.005))
           ;; a change elsewhere, its whole parse asked for in the background
           (edit 3 "x")
           (let ((tuatara.defaults::*org-parse-wait* 0)) (tuatara.defaults::org-buffer-parse buffer))
           ;; then a change in the large part, its own parse made and taken
           (edit (1+ at) "y")
           (loop repeat 500 until (let ((v (view))) (and v (tuatara.defaults::org-view-current v))) do (sleep 0.005))
           (true (tuatara.defaults::org-view-current (view)))
           ;; the older whole parse taken in
           (let* ((state (tuatara.defaults::org-buffer-state buffer))
                  (parts (tuatara.defaults::org-buffer-parts buffer))
                  (part-state (tuatara.defaults::org-part-state
                               (tuatara.defaults::org-part-at parts (tuatara.defaults::org-part-index parts at)))))
             (loop repeat 500
                   until (let ((r (tuatara.defaults::org-state-result state))) (and r (sixth r)))
                   do (sleep 0.005))
             (tuatara.defaults::org-take-parse state)
             (true (tuatara.defaults::org-state-tree part-state)))
           ;; coloured at once, as for a part whose parse takes longer than colouring waits
           (let* ((tuatara.defaults::*org-parse-wait* 0)
                  (v (view)))
             (true v)
             (true (and v (tuatara.defaults::org-view-current v)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals deep-headlines-parsed-as-the-whole)
  ;; headlines nested deeper than a parse reads, pasted into a note: the whole parse made of the parts is the
  ;; parse of the whole text, cut where that is cut, never deeper
  (let* ((tuatara.defaults::*org-parse-at-once* most-positive-fixnum)
         (chain (with-output-to-string (o)
                  (loop for i from 1 to 400 do (format o "~a h~d~%" (make-string i :initial-element #\*) i))))
         (buffer (org-parts-buffer (format nil "* top~%x~%* end~%") nil)))
    (unwind-protect
         (flet ((depth (tree)
                  (labels ((d (n)
                             (1+ (reduce #'max (mapcar #'d (tuatara.defaults::org-node-children n)) :initial-value 0))))
                    (d tree))))
           (tuatara.defaults::org-buffer-parse buffer)
           (tuatara.buffer:buffer-edit buffer (vector (tuatara.text:make-edit 6 6 (tuatara.text:string-octets chain))))
           (let ((made (tuatara.defaults::org-parse-tree (tuatara.defaults::org-buffer-parse buffer)))
                 (whole (tuatara.defaults::org-parse (tuatara.buffer:buffer-string buffer))))
             (is = (depth whole) (depth made))
             (is equal (org-node-full-data whole) (org-node-full-data made))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals blocks-key-costs-little-for-each-part)
  ;; asked again after a letter typed in one part, what blocks there are is read again from
  ;; that part alone: some 16 octets made for each part more, where reading every part's lines
  ;; again made some 330
  (flet ((asked (count)
           (let ((buffer (tuatara.buffer:make-buffer (format nil "key-~a-~a" count (random 1000000))
                                                     :text (with-output-to-string (out)
                                                             (dotimes (n count)
                                                               (format out "* Heading ~d~%~%#+begin_src python~%  x = ~d~%#+end_src~%~%" n n))))))
             (unwind-protect
                  (progn
                    (tuatara.defaults::org-blocks-key buffer)
                    (loop repeat 3
                          do (tuatara.buffer:buffer-insert buffer (- (tuatara.buffer:buffer-size buffer) 2) "y")
                          minimize (let ((before (bytes-consed)))
                                     (tuatara.defaults::org-blocks-key buffer)
                                     (- (bytes-consed) before))))
               (tuatara.buffer:kill-buffer buffer)))))
    (let* ((small (asked 2000)) (large (asked 4000))
           (each (/ (- large small) 2000.0)))
      (true (< each 100) "~,1f octets made for each part more" each))))

(define-test (org-internals failed-parse-read-as-plain)
  ;; a text the parser cannot read is read as holding nothing, at once or in the background, said in
  ;; the debug log; never a parse of nothing taken as done
  (let ((kept tuatara.runtime:*debug-reports*)
        (on tuatara.runtime:*debug-on*)
        (text (format nil "* One~%body~%* Two~%")))
    (unwind-protect
         (progn
           ;; for the parser's thread too
           (setf tuatara.runtime:*debug-reports* (sb-concurrency:make-queue)
                 tuatara.runtime:*debug-on* t)
           (with-functions-replaced ((tuatara.defaults::org-parse (lambda (text &rest arguments)
                                                                     (declare (ignore text arguments))
                                                                     (error "a parser fault"))))
             (dolist (at-once (list most-positive-fixnum 0))
               (let ((buffer (org-internals-buffer text))
                     (tuatara.defaults::*org-parse-at-once* at-once)
                     (tuatara.defaults::*org-parse-wait* 5))
                 (unwind-protect
                      (let* ((parse (tuatara.defaults::org-buffer-parse buffer))
                             (tree (tuatara.defaults::org-parse-tree parse))
                             (whole (tuatara.defaults::org-parse-text parse)))
                        (true (tuatara.defaults::org-node-p tree) "~a characters at once" at-once)
                        (is equal text whole)
                        (false (tuatara.defaults::org-headlines tree))
                        (is eql (tuatara.buffer:buffer-version buffer)
                            (tuatara.defaults::org-state-version (tuatara.defaults::org-buffer-state buffer)))
                        (true (search "a parser fault" (tuatara.defaults::org-state-failed (tuatara.defaults::org-buffer-state buffer)))))
                   (tuatara.buffer:kill-buffer buffer)))))
           (is = 2 (count-if (lambda (report) (search "was not parsed" (fourth report)))
                             (sb-concurrency:list-queue-contents tuatara.runtime:*debug-reports*)))
           ;; read again once the parser can, the fault forgotten
           (let ((buffer (org-internals-buffer text)))
             (unwind-protect
                  (progn
                    (with-functions-replaced ((tuatara.defaults::org-parse (lambda (&rest arguments)
                                                                              (declare (ignore arguments))
                                                                              (error "a parser fault"))))
                      (tuatara.defaults::org-buffer-parse buffer))
                    (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) (format nil "* Three~%"))
                    (is = 3 (length (tuatara.defaults::org-headlines (tuatara.defaults::org-parse-tree (tuatara.defaults::org-buffer-parse buffer)))))
                    (false (tuatara.defaults::org-state-failed (tuatara.defaults::org-buffer-state buffer))))
               (tuatara.buffer:kill-buffer buffer))))
      (setf tuatara.runtime:*debug-reports* kept
            tuatara.runtime:*debug-on* on))))

(define-test (org-internals mapped-file-parts-assembled)
  ;; a file mapped from disk gives the whole parse a copy of a part changed since the one before
  (let ((buffer (org-internals-buffer (format nil "* One~%body~%* Two~%more~%"))))
    (setf (tuatara.buffer:buffer-mapping buffer) :mapped)
    (unwind-protect
         (let ((tuatara.defaults::*org-parse-at-once* most-positive-fixnum))
           (is = 2 (length (tuatara.defaults::org-headlines (tuatara.defaults::org-parse-tree (tuatara.defaults::org-buffer-parse buffer)))))
           (tuatara.buffer:buffer-insert buffer
                                         (search "more" (tuatara.buffer:buffer-string buffer))
                                         (format nil "** Three~%"))
           (let* ((parse (tuatara.defaults::org-buffer-parse buffer))
                  (tree (tuatara.defaults::org-parse-tree parse))
                  (text (tuatara.defaults::org-parse-text parse)))
             (is equal '("One" "Two" "Three")
                 (mapcar (lambda (h) (tuatara.defaults::org-property h :raw-value))
                         (tuatara.defaults::org-headlines tree)))
             (is equal (tuatara.buffer:buffer-string buffer) text)
             (false (tuatara.defaults::org-state-failed (tuatara.defaults::org-buffer-state buffer)))))
      (setf (tuatara.buffer:buffer-mapping buffer) nil)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals colours-kept-between-frames)
  ;; frames with nothing changed colour the text once; a change, or another style, colours it again
  (let ((buffer (org-parts-buffer (format nil "* TODO A *bold* line~%Some =code= and [[https://a.org][a link]]~%") nil)))
    (unwind-protect
         (let ((view (org-parts-whole-view buffer))
               (size (tuatara.buffer:buffer-size buffer)))
           (flet ((walks (&rest levels)
                    ;; the nodes walked to colour the text (ORG-FONTIFY is called for each)
                    (nth-value 1 (counting-calls (tuatara.defaults::org-fontify)
                                   (dolist (level levels)
                                     (true (first (tuatara.defaults::org-view-colours buffer view 0 size level))))))))
             (let ((once (walks nil)))
               (true (plusp once))
               (is = 0 (walks nil nil nil))
               (is = once (walks 2))
               (is = 0 (walks 2 nil 2))
               (tuatara.buffer:buffer-insert buffer size "more")
               (true (plusp (walks nil)))
               (is = 0 (walks nil)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals list-signs-make-no-garbage-for-each-item)
  ;; the signs of list items are found by reading the text in place, no string cut from it for each item
  (let ((tuatara-user:*org-list-bullets* '(("-" . "•")))
        (tuatara-user:*org-checkbox-signs* '(("[ ]" . "☐") ("[X]" . "☑"))))
    (flet ((octets-for (items)
             (let ((buffer (org-internals-buffer
                            (with-output-to-string (s)
                              (format s "* Tasks~%")
                              (dotimes (i items) (format s "- [~:[ ~;X~]] item ~d with words after it~%" (evenp i) i))))))
               (unwind-protect
                    (progn
                      (tuatara.modes:set-major-mode buffer 'tuatara.defaults::org-mode)
                      (let ((size (tuatara.buffer:buffer-size buffer)))
                        (is = (* 2 items) (length (tuatara.defaults::org-item-signs buffer 0 size)))
                        (octets-per-call (lambda () (tuatara.defaults::org-item-signs buffer 0 size)) 20)))
                 (tuatara.buffer:kill-buffer buffer)))))
      (let ((each (/ (- (octets-for 400) (octets-for 100)) 300)))
        (true (< each 600) "~,1f octets for each item" each)))))

(define-modal-test (org-internals tab-in-normal-state-goes-through-the-depths)
  ;; TAB again and again on an empty item goes through the same depths in NORMAL state as in INSERT
  (flet ((depths (first)
           (loop for times from 1 to 4
                 collect (let ((text (session-text
                                      (nth-value 1 (run-keys (format nil "M-x o r g - m o d e RET M-> ~a ~{~a~^ ~}" first
                                                                     (loop repeat times collect "TAB"))
                                                             :text (format nil "- a~%  - b~%    - c~%    - "))))))
                           (- (length text) (1+ (position #\Newline text :from-end t)) 2)))))
    (is equal '(6 2 0 4) (depths "i"))
    (is equal '(6 2 0 4) (depths ""))))
