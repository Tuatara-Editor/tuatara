;;;; test/many-places.lisp --- Editing at many places: split, cursors, rectangles, banks, a paste over a selection.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test many-places
  :description "The kinds of editing at many places, f's matches, t's cursors, a rectangle's rows, banked lines and a paste over a selection, delete, ask, report, find, kill, wrap and undo alike.")

(defun many-text (keys text)
  "The text after KEYS are typed on TEXT, each turn of KEYS (a list) once the
work in the background the one before began is done."
  (session-text (nth-value 1 (run-keys-in-turns (if (listp keys) keys (list keys)) :text text :width 100 :height 10))))

(defun many-frame (keys text)
  "The frontend after KEYS are typed on TEXT, as MANY-TEXT types them."
  (run-keys-in-turns (if (listp keys) keys (list keys)) :text text :width 100 :height 10))

(defun many-said (keys text)
  "What *Messages* gained while KEYS were typed on TEXT, as MANY-FRAME types
them: every message said, also one a later message replaced on the screen.
A full log drops its oldest lines as new ones come, so what was said is
found after a line of its own written first, not after the size the log had."
  (let ((marker (format nil "many-said begins ~d" (random most-positive-fixnum))))
    (tuatara.command:log-message marker)
    (many-frame keys text)
    (let ((log (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
      (subseq log (or (search marker log :from-end t) (length log))))))

(define-modal-test (many-places one-question-past-the-limit)
  ;; t and c on a rectangle ask the one question past their limits, with one setting
  (let ((tuatara-user:*split-limit-ask* t)
        (tuatara-user:*cursors-limit* 2)
        (lines (format nil "abc~%abc~%abc~%abc~%")))
    (true (tuatara.frontend.fake:fake-frame-showing
           (many-frame "V j j j t" lines)
           "Hold all 4 cursors? (y or n)"))
    (true (tuatara.frontend.fake:fake-frame-showing
           (many-frame "m v j j j c" lines)
           "Hold all 4 cursors? (y or n)"))
    ;; yes holds them all, no those in sight, and every one is written either way
    (dolist (answer '("y" "n"))
      (is string= (format nil "Xabc~%Xabc~%Xabc~%Xabc~%")
          (many-text (list (format nil "V j j j t ~a i X C-g" answer) "") lines) "t, ~a" answer)
      (is string= (format nil "Xbc~%Xbc~%Xbc~%Xbc~%")
          (many-text (list (format nil "m v j j j c ~a X C-g" answer) "") lines) "c on a rectangle, ~a" answer))))

(define-modal-test (many-places change-is-one-undo)
  ;; c empties and types at many places as one change: one u takes both back
  (let ((two (format nil "foo bar~%foo baz~%")))
    (is string= two (many-text "% s f o o RET c X C-g u" two))
    (is string= two (many-text "t c X C-g u" two))
    (is string= two (many-text "t m w c X C-g u" two))
    (is string= two (many-text "m v j l c X C-g C-g u" two))))

(define-modal-test (many-places one-kill-of-parts)
  ;; a rectangle's kill goes in as a block by C-y and by p, and a row to each of as many cursors
  (let ((two (format nil "ab~%cd~%")) (block (format nil "bab~%dcd~%")))
    (is string= block (many-text "l m v j M-w g g C-y" two))
    (is string= block (many-text "l m v j M-w g g p" two))
    (is string= block (many-text "l m v j M-w g g t p" two))
    (multiple-value-bind (parts shape)
        (tuatara.defaults::kill-parts (first (tuatara.command:editor-kill-ring (nth-value 1
                                                                                          (run-keys "l m v j M-w"
                                                                                                    :text two)))))
      (is equal '("b" "d") parts)
      (is eq :block shape)))
  ;; a kill made at as many cursors gives each its own part, and is one text at one place
  (let ((three (format nil "ab~%cd~%ef~%")))
    (is string= (format nil "abab~%cdcd~%efef~%") (many-text "t t m w y g l p" three))
    (is string= (format nil "ab~%cd~%ef~%ab~%cd~%ef") (many-text "t t m w y C-g C-g g e C-y" three))
    (is string= (format nil "ab~%cd~%ef~%ab~%cd~%ef") (many-text "t t m w y C-g C-g g e p" three))
    (multiple-value-bind (parts shape)
        (tuatara.defaults::kill-parts (first (tuatara.command:editor-kill-ring (nth-value 1
                                                                                          (run-keys "t t m w y"
                                                                                                    :text three)))))
      (is equal '("ab" "cd" "ef") parts)
      (is eq :pieces shape))
    ;; the kill's text is one copy where the parts agree, whole lines together, else one a line
    (is string= "x" (tuatara.defaults::parts-kill-text '("x" "x")))
    (is string= (format nil "a~%b~%") (tuatara.defaults::parts-kill-text (list (format nil "a~%") (format nil "b~%"))))
    (is string= (format nil "a~%b") (tuatara.defaults::parts-kill-text '("a" "b")))
    (false (tuatara.defaults::parts-kill-text '("" "")))))

(define-modal-test (many-places wrap-and-unwrap-alike)
  ;; a wrap key wraps, and again takes the pair off, at every kind of place
  (let ((two (format nil "ab~%ab~%")) (wrapped (format nil "(ab)~%(ab)~%")))
    (is string= (format nil "(ab)~%ab~%") (many-text "m w (" two))
    (is string= wrapped (many-text "% s a b RET ( C-g" two))
    (is string= wrapped (many-text "t m w (" two))
    (is string= wrapped (many-text "m v j l (" two))
    (is string= two (many-text "l m w (" (format nil "(ab)~%ab~%")))
    (is string= two (many-text "% s a b RET ( C-g" wrapped))
    (is string= two (many-text "l t m w (" wrapped))
    (is string= two (many-text "l m v j l (" wrapped))
    ;; a rectangle over much text unwraps in the background, decided by the rows in sight
    (let ((tuatara.defaults::*rewrite-threshold* 0))
      (is string= two (many-text '("l m v j l (" "") wrapped))
      (is string= wrapped (many-text '("m v j l (" "") two)))
    ;; a row not wrapped: every row is wrapped again
    (is string= (format nil "((ab))~%x(ab)~%") (many-text "l m v j l (" (format nil "(ab)~%xab~%")))))

(define-test (many-places one-deletion)
  ;; every kind refuses a buffer that may not be written, one way, and changes nothing
  (let ((two (format nil "foo~%foo~%")))
    (dolist (keys '("% s f o o RET d" "t d" "t m w d" "m v j l d" "m l j m l d" "y m w p" "m l y j m l p"))
      (multiple-value-bind (f editor)
          (run-keys (format nil "M-x r e a d - o n l y - m o d e RET ~a" keys) :text two :width 80 :height 10)
        (is string= two (session-text editor) "~a" keys)
        (true (tuatara.frontend.fake:fake-frame-showing f "read-only") "~a says so" keys))))
  ;; the deletion itself: in order and apart, one change, positions after each
  (let ((b (tuatara.buffer:make-buffer "*many-places*" :text "abcdef")))
    (unwind-protect
         (progn
           (is equalp #(1 2) (tuatara.defaults::delete-spans b '((0 . 1) (2 . 4)) :replacements '("X" "")))
           (is string= "Xbef" (tuatara.buffer:buffer-string b))
           (tuatara.buffer:buffer-undo b)
           (is string= "abcdef" (tuatara.buffer:buffer-string b))
           (false (tuatara.defaults::delete-spans b '((1 . 1)))))
      (tuatara.buffer:kill-buffer b))))

(define-modal-test (many-places one-matcher)
  ;; s, r r and :s find a pattern one way
  (flet ((kind (pattern &rest keys)
           (tuatara.defaults::matcher-kind (apply #'tuatara.defaults::make-pattern-matcher pattern keys))))
    (is eq :literal (kind "foo" :regex t))
    (is eq :regex (kind "f.o" :regex t))
    (is eq :regex (kind "foo" :regex t :compiled t))
    (is eq :literal (kind "f.o"))
    ;; literal text with letters beyond ASCII, case ignored: only the regular expression knows their other case
    (is eq :regex (kind "ä"))
    (is eq :literal (kind "Ä"))
    (multiple-value-bind (matcher problem) (tuatara.defaults::make-pattern-matcher "(" :regex t)
      (false matcher)
      (is string= "incomplete" problem)))
  (let ((text (format nil "Äpfel äpfel~%")))
    (true (tuatara.frontend.fake:fake-frame-showing (many-frame "% s ä RET" text) "Split: 2 cursors"))
    (is string= (format nil "Xpfel Xpfel~%") (many-text "C-x h M-x r e p l a c e - r e g e x p RET ä RET X RET" text))
    (is string= (format nil "Xpfel Xpfel~%") (many-text "% r r ä / X RET" text))))

(define-modal-test (many-places one-words-for-jobs)
  ;; every job at many places says what it does from one table
  (is string= "Pasting the rectangle's 2 rows" (tuatara.defaults::job-words :paste :doing "the rectangle's 2 rows"))
  (is string= "Writing at the other lines" (tuatara.defaults::job-words :type :doing "the other lines"))
  (is string= "Unwrapping" (tuatara.defaults::job-words :unwrap :doing))
  (is string= "cut the rectangle" (tuatara.defaults::job-words :cut :verb "the rectangle"))
  ;; and as they start, in the background; a fast job's end may replace these words on the screen at once, and
  ;; *Messages* may be full, as late in a whole run
  (loop repeat tuatara.command:*messages-kept* for n from 0
        do (tuatara.command:log-message (format nil "filler ~d ~a" n (make-string 200 :initial-element #\x))))
  (let ((text (format nil "one two~%one two~%")))
    (let ((tuatara-user:*cursors-limit* 1))
      (true (search "Deleting the other lines in the background" (many-said '("V j t d" "") text))))
    (let ((tuatara.defaults::*rewrite-threshold* 0))
      (true (search "Pasting the rectangle's 2 rows in the background" (many-said '("l m v j y g g P" "") text)))
      (true (search "Pasting the rectangle's 2 rows in the background"
                    (many-said '("l m v j y g g m v j P" "") text))))
    ;; and how they ended, one way
    (true (tuatara.frontend.fake:fake-frame-showing (many-frame '("% s z RET" "") text) "Nothing matched z"))
    (let ((tuatara.defaults::*rewrite-threshold* 0))
      (true (tuatara.frontend.fake:fake-frame-showing (many-frame '("l m v j d" "") text)
                                                      "Cut the rectangle's 2 rows in")))))

(define-modal-test (many-places last-line-copied-as-a-line)
  ;; V y of a last line without a line end copies it as a whole line: p puts it in as one
  (is string= (format nil "three~%one~%two~%three") (many-text "g e V y g g p" (format nil "one~%two~%three")))
  (is string= (format nil "two~%one~%two~%three") (many-text "j V y g g p" (format nil "one~%two~%three"))))

(define-test (many-places position-kept-without-anchors)
  ;; a command that leaves point where it was makes no new anchor for the place it was
  (flet ((anchors (keys)
           (let ((made 0))
             (sb-int:encapsulate 'tuatara.text:make-anchor 'count-anchors
                                 (lambda (real &rest arguments) (incf made) (apply real arguments)))
             (unwind-protect (run-keys keys :text "kia ora")
               (sb-int:unencapsulate 'tuatara.text:make-anchor 'count-anchors))
             made)))
    (let ((few (anchors "C-l")) (many (anchors (format nil "~{~a~^ ~}" (make-list 41 :initial-element "C-l")))))
      (true (< (- many few) 5) "~d anchors more for 40 commands" (- many few)))))

(defun octets-kept-typing (places keys)
  "The octets still held after a full collection once KEYS characters are
typed at PLACES cursors, s's matches of a, all in sight."
  (let ((tuatara-user:*cursors-limit* places) (before 0) (kept 0))
    (run-keys (append (list "% s a RET C-g" :tick
                            (lambda () (loop while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)
                                             do (sleep 0.005)))
                            "i"
                            (lambda () (sb-ext:gc :full t) (setf before (sb-kernel:dynamic-usage))))
                      (make-list keys :initial-element "x")
                      (list (lambda () (sb-ext:gc :full t) (setf kept (- (sb-kernel:dynamic-usage) before)))))
              :text (tuatara.defaults::repeated-text (format nil "a a a a a a a a a a~%") (floor places 10))
              :width 150 :height 220 :keep-history nil)
    kept))

(define-modal-test (many-places typing-keeps-little-a-place)
  ;; a key typed at many cursors keeps its undo in a few vectors, not a record for each place: what one
  ;; more key keeps, at 2,000 places, is a few numbers a place (75 octets a place before)
  (let* ((few (octets-kept-typing 2000 20))
         (many (octets-kept-typing 2000 60))
         (each (/ (- many few) 40.0 2000)))
    (true (< each 36) "~,1f octets kept a place for each key" each)))

(defun octets-made-typing (places keys)
  "The octets made, on average, by each of KEYS characters typed at PLACES
places of a buffer as a command types them: the edits made and BUFFER-EDIT,
nothing drawn."
  (let ((x (tuatara.text:string-octets "x")) (made 0))
    (with-test-buffer (b "*typed*" :text (make-string places :initial-element #\a))
      (flet ((key ()
               (let ((at -1))
                 (tuatara.buffer:buffer-edit
                  b (coerce (loop for k below places collect (tuatara.text:make-edit (incf at 1) at x))
                            'simple-vector)))))
        (key)
        (let ((before (bytes-consed)))
          (dotimes (i keys) (key))
          (setf made (- (bytes-consed) before)))))
    (/ made keys 1.0)))

(define-test (many-places typing-makes-little-a-place)
  ;; what a key typed at many places makes for one more place, nothing drawn: its edit, of five slots in
  ;; 48 octets (64 where an instance's header has no room for its layout, as on ARM), and its share of the
  ;; change kept and the text made, about 106 octets with an edit of 48
  (measures :garbage)
  (let ((edit (if (member :compact-instance-header sb-impl:+internal-features+) 48 64)))
    (is = edit (sb-ext:primitive-object-size (tuatara.text:make-edit 0 0 (tuatara.text:string-octets "x"))))
    (let* ((few (octets-made-typing 1000 40))
           (many (octets-made-typing 2000 40))
           (each (/ (- many few) 1000.0)))
      (true (< each (+ 112 (- edit 48))) "~,1f octets made a place for each key" each))))

(defun places-come-into-sight-garbage (n)
  "The fewest octets, of three runs, that 200 more looks for places come into
sight make while typing at a split of N places all in sight, and what the last
of them found."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10))
        (tuatara-user:*cursors-limit* nil)
        (result nil))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text (tuatara.defaults::repeated-text (format nil "a~%") n))
    (tuatara.frontend.fake:fake-queue-keys f "% s a RET i")
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (let ((split tuatara.defaults::*split*) (typing tuatara.defaults::*split-typing*))
           (tuatara.defaults::places-come-into-sight split typing)
           (let ((found nil))
             (setf result (list (tuatara.bench::least-garbage
                                 (lambda () (setf found (tuatara.defaults::places-come-into-sight split typing)))
                                 :times 200)
                                found))))))
    (tuatara.frontend.fake:fake-queue-keys f "C-g")
    (without-grammar-questions
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                    :buffer (tuatara.buffer:find-buffer "*scratch*")))
    (values-list result)))

(define-modal-test (many-places typing-looks-only-for-places-new-in-sight)
  ;; a key typed at a split's places looks only for those come into sight since the last: its cost does not
  ;; grow with the places already in sight
  (multiple-value-bind (small found-small) (places-come-into-sight-garbage 2000)
    (multiple-value-bind (large found-large) (places-come-into-sight-garbage 20000)
      (false found-small)
      (false found-large)
      ;; under 100 octets a look more at ten times the places
      (true (< (- large small) 20000) "~:d octets at 2,000 places, ~:d at 20,000, 200 looks each" small large))))

(define-test (many-places counts-past-the-limit-refused)
  ;; a count past what may be inserted at once is refused by C-x 8 RET and C-x 8 ' alike, with the rectangle
  ;; paste and the paste of a block; a count of 0 types nothing
  (let ((tuatara-user:*modal-editing* nil)
        (tuatara.defaults::*insert-count-limit* 5)
        (tuatara.defaults::*rewrite-threshold* 20))
    (flet ((shows (keys text message)
             (multiple-value-bind (f editor) (run-keys keys :text text :width 100 :height 12)
               (true (tuatara.frontend.fake:fake-frame-showing f message) "~a: ~a" keys message)
               (session-text editor))))
      ;; refused once the answer is given, so that its keys never reach the text
      (is string= "" (shows "C-u 9 C-x 8 RET # x e 9 RET" "" "more than can be inserted"))
      (is string= "ab" (shows "C-SPC C-f C-u 9 C-x 8 & < <" "ab" "more than can be inserted"))
      (is string= "" (shows "C-u 9 C-x 8 & e '" "" "more than can be inserted"))
      (is string= "" (session-text (nth-value 1 (run-keys "C-u 0 C-x 8 RET # x e 9 RET" :text "" :width 100))))
      (is string= "ééé" (session-text (nth-value 1 (run-keys "C-u 3 C-x 8 & e '" :text "" :width 100))))
      (setf tuatara.defaults::*killed-rectangle* (list "ab" "cd"))
      (is string= (format nil "x~%y~%") (shows "C-u 9 C-x r y" (format nil "x~%y~%") "at once")))))

(define-modal-test (many-places paste-over-banked-lines-all-hidden)
  ;; banked lines that search filters then hide are no lines to paste over: said, the text left as it was
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "a~%b~%c~%d~%"))
    (declare (ignore f))
    (let* ((tuatara.command:*editor* editor)
           (b (tuatara.command:current-buffer)))
      (tuatara.defaults::bank-span b (cons 2 4))
      (tuatara.display:hide-ranges b (make-array 2 :element-type 'fixnum :initial-contents '(1 3)))
      (setf (tuatara.command:editor-kill-ring editor) (list "x"))
      (funcall (tuatara.command:find-command 'tuatara.defaults::yank-over-selection))
      (is string= (format nil "a~%b~%c~%d~%") (tuatara.buffer:buffer-string b)))))
