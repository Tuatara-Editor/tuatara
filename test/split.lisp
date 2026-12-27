;;;; test/split.lisp --- Split (f) and cursors in a column (t T).
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test split
  :description "f holds every match of a regexp in the selection and i a c d w act at all of them, what is typed at one written at all; t and T make cursors in a column, where motions, selections, typing, deleting, copying and pasting happen at every cursor.")

(defun split-text (keys text)
  "The text after KEYS are typed on TEXT."
  (session-text (nth-value 1 (run-keys keys :text text :width 60 :height 10))))

(defun split-run (keys text)
  "The frontend after KEYS are typed on TEXT."
  (run-keys keys :text text :width 60 :height 10))

(defun split-echo (keys text)
  "The echo row after KEYS are typed on TEXT."
  (tuatara.frontend.fake:fake-screen-line (split-run keys text) 9))

(define-modal-test (split split-verbs)
  ;; i types before every match, a after, c empties them first, d deletes them
  (is string= "Xfoo bar Xfoo" (split-text "s f o o RET i X C-g" "foo bar foo"))
  (is string= "foo! bar foo!" (split-text "s f o o RET a ! C-g" "foo bar foo"))
  (is string= "baz bar baz" (split-text "s f o o RET c b a z C-g" "foo bar foo"))
  (is string= " bar " (split-text "s f o o RET d" "foo bar foo"))
  ;; what c and d take is one kill: one copy where the matches agree, one a line where not
  (is string= "foo" (first (tuatara.command:editor-kill-ring (nth-value 1 (run-keys-in-turns '("s f o o RET" "d") :text "foo bar foo")))))
  (is string= (format nil "12~%22~%333")
      (first (tuatara.command:editor-kill-ring (nth-value 1
                                                          (run-keys-in-turns '("s [ 0 - 9 ] + RET" "d")
                                                                             :text "12 22 333")))))
  ;; matches that differ: a types at each one's end
  (is string= "12x 22x 333x" (split-text "s [ 0 - 9 ] + RET a x C-g" "12 22 333"))
  ;; the report says what was done
  (true (search "Split: typed before 2 cursors" (split-echo "s f o o RET i X C-g C-g" "foo bar foo")))
  (true (search "Split: deleted 2 cursors" (split-echo "s f o o RET d C-g" "foo bar foo")))
  ;; the writing is one change for undo
  (is string= "foo bar foo" (split-text "s f o o RET i X Y C-g u" "foo bar foo"))
  ;; DEL at a place's start takes the character before every place, the same one
  (is string= "1 1" (split-text "s 1 RET i DEL C-g" "a1 a1")))

(define-modal-test (split dash-and-percent-are-text)
  ;; - and % at the start of a pattern are text for f, s, r r and r q; \- in a regexp is a plain -
  (is string= "Y-x Y-x" (split-text (format nil "s ~a RET i Y C-g" (key-string "-x")) "-x -x"))
  (is string= (format nil "aY%bY%~%%") (split-text "s % RET i Y C-g" (format nil "a%b%~%%")))
  (is string= (format nil "aY%bY%~%Y%") (split-text "% s % RET i Y C-g" (format nil "a%b%~%%")))
  (is string= "-x Y-x" (split-text (format nil "f ~a RET i Y C-g" (key-string "\\-x")) "-x -x"))
  (is string= "-x Y-x" (split-text (format nil "f ~a RET i Y C-g" (key-string "-x")) "-x -x"))
  (is string= "X X" (split-text (format nil "r r ~a RET" (key-string "-a/X")) "-a -a"))
  (is string= "X -a" (split-text (format nil "r q ~a RET y q" (key-string "-a/X")) "-a -a")))

(define-modal-test (split jump-to-the-next-match)
  ;; f on the line: point goes to the start of the next match after it, round to the line's first, nothing
  ;; selected, whatever the match's length; f again goes on
  (is string= "abXab" (split-text "f a RET i X C-g" "abab"))
  (is string= "aXbab" (split-text "f b RET i X C-g" "abab"))
  (is string= "xnay" (split-text "f a n RET d" "xanay"))
  (is string= "xXanay" (split-text "f a n RET i X C-g" "xanay"))
  (is string= "anxanxXan" (split-text "f a n RET f a n RET i X C-g" "anxanxan"))
  (is string= "Xab ab" (split-text "g l f a RET i X C-g" "ab ab"))
  (is string= (format nil "Xa~%b") (split-text "f b RET i X C-g" (format nil "a~%b")))
  (true (search "No match for b on this line" (split-echo "f b RET" (format nil "a~%b"))))
  ;; a selection made otherwise than by v or V: the next match in it after point, or its first; f again goes
  ;; on in it
  (is string= "ab b ab" (split-text "l l l m w f a RET d" "ab ab ab"))
  (is string= "ab b ab" (split-text "% f a RET d" "ab ab ab"))
  (is string= "ab ab b" (split-text "% f a RET f a RET d" "ab ab ab"))
  (is string= "ab b ab" (split-text "% f a b RET d" "ab ab ab"))
  (is string= "Xab ab ab" (split-text "% f a RET f a RET f a RET i X C-g" "ab ab ab"))
  (true (search "No match for z in the selection" (split-echo "m w f z RET" "ab ab")))
  ;; a rectangle's block and banked lines alike, f again going on in them
  (let ((text (format nil "ab ab~%ab ab~%ab ab")))
    (is string= (format nil "ab b~%ab ab~%ab ab") (split-text "l m v j l l f a RET d" text))
    (is string= (format nil "ab Xab~%ab ab~%ab ab") (split-text "m l j j m l g g f a RET i X C-g" text))
    (is string= (format nil "ab ab~%ab ab~%ab Xab") (split-text "m l j j m l g g f a RET f a RET f a RET i X C-g" text))
    (is string= (format nil "ab ab~%ab ab~%ab Xab")
        (split-text "m l j j m l g g f a b RET f a b RET f a b RET i X C-g" text)))
  ;; cursors: each moves to the next match on its own line, or in its own selection, one without is dropped
  (let ((text (format nil "ab ab~%ab ab~%xx")))
    (is string= (format nil "aXb ab~%aXb ab~%xx") (split-text "t t f b RET i X C-g" text))
    (is string= (format nil "ab aXb~%ab aXb~%xx") (split-text "t t f b RET f b RET i X C-g" text)))
  (let ((text (format nil "ab ab~%ab ab~%ab ab")))
    (is string= (format nil "aXb ab~%aXb ab~%ab ab") (split-text "t m w f b RET i X C-g" text))
    (is string= (format nil "ab aXb~%ab aXb~%ab ab") (split-text "w t m w f b RET i X C-g" text))
    (true (search "Moved 2 of 2 cursors" (split-echo "t m w f b RET" text)))))

(define-modal-test (split cursors-without-a-match-are-dropped)
  ;; f at cursors drops those with no match on their line, saying how many moved and how many were dropped
  (let ((text (format nil "ab ab~%ab ab~%xx")))
    (is string= (format nil "aXb ab~%aXb ab~%xx") (split-text "t t f b RET i X C-g" text))
    (true (search "f b: 2 of 3 cursors moved, 1 without a match dropped" (split-echo "t t f b RET" text)))
    ;; with no match at any cursor nothing changes
    (is string= (format nil "Xab ab~%Xab ab~%Xxx") (split-text "t t f z RET i X C-g" text))
    (true (search "No match at any cursor" (split-echo "t t f z RET" text)))))

(define-modal-test (split jump-repeated-at-cursors)
  ;; . after f at cursors asks for the regexp again and jumps once more at the cursors left
  (let ((text (format nil "ab ab~%ab ab~%xx")))
    (is string= (format nil "ab aXb~%ab aXb~%xx") (split-text "t t f b RET . b RET i X C-g" text))
    (false (search "Nothing to repeat" (split-echo "t t f b RET . b RET" text)))))

(define-modal-test (split dropped-cursors-come-back)
  ;; R brings back the cursors as they stood before the motion that dropped some, after they ended too, and
  ;; is no change for undo
  (let ((text (format nil "ab ab~%ab ab~%xx")))
    (is string= (format nil "Xab ab~%Xab ab~%Xxx") (split-text "t t f b RET R i X C-g" text))
    (is string= (format nil "Xab ab~%Xab ab~%Xxx") (split-text "t t f b RET C-g C-g R i X C-g" text))
    (is string= text (split-text "t t i Y C-g f b RET R u" text))
    (true (search "3 cursors back" (split-echo "t t f b RET R" text)))
    (true (search "No cursors were dropped here" (split-echo "R" text))))
  ;; the same with modal editing off, under C-z
  (is string= (format nil "Xab ab~%Xab ab~%Xxx")
      (modal-off-text "C-z t C-z t C-z f b RET C-z R X" (format nil "ab ab~%ab ab~%xx"))))

(define-modal-test (split selections-without-a-target-drop-their-cursors)
  ;; a selection that finds nothing at a cursor drops it, refused there (m i) or saying so (m I); at none,
  ;; every cursor stays
  (let ((text (format nil "(ab)~%(cd)~%ef")))
    (is string= (format nil "()~%()~%ef") (split-text "l t t m i ( d C-g" text))
    (true (search "m i: 2 of 3 cursors moved, 1 without a match dropped" (split-echo "l t t m i (" text)))
    (is string= (format nil "()~%()~%ef") (split-text "l t t m I d C-g" text))
    (is string= (format nil "(b)~%(d)~%e") (split-text "l t t m i [ d C-g" text))
    (true (search "No match at any cursor" (split-echo "l t t m i [" text)))))

;; Lines beginning with these characters make CURSOR-FINDING-TEST-COMMAND refuse (#), type ! then refuse (!),
;; say it found nothing (?), or move a character on (-); on any other it types x.
(tuatara.command:define-command cursor-finding-test-command ()
  "Do at point what the first character of its line says, for the tests of cursors a command finds nothing at."
  (let* ((b (tuatara.command:current-buffer))
         (here (tuatara.defaults::point))
         (first (tuatara.buffer:buffer-char-at b (tuatara.buffer:buffer-line-start b here))))
    (case first
      (#\# (tuatara.runtime:refuse "Not here"))
      (#\! (tuatara.buffer:buffer-insert b here "!") (tuatara.runtime:refuse "Not here either"))
      (#\? (tuatara.defaults::note-nothing-found))
      (#\- (tuatara.defaults::goto (1+ here)))
      (t (tuatara.buffer:buffer-insert b here "x")))))

(define-modal-test (split refusals-at-cursors-are-not-dropped)
  ;; a command not known to be a motion that is refused at a cursor is refused at all, every cursor kept
  (let ((cmd (format nil "M-x ~a RET" (key-string "cursor-finding-test-command"))))
    (is string= (format nil "X-a~%X#a~%X-a") (split-text (format nil "t t ~a i X C-g" cmd) (format nil "-a~%#a~%-a"))))
  ;; a motion run at the cursors that changed text and was refused at one is taken back everywhere, a refusal
  ;; anywhere counting, not only at the last cursor that found nothing
  (let ((tuatara.defaults::*cursor-replayed-commands*
          (cons 'cursor-finding-test-command tuatara.defaults::*cursor-replayed-commands*))
        (cmd (format nil "M-x ~a RET" (key-string "cursor-finding-test-command"))))
    (is string= (format nil "ab~%!b~%cd") (split-text (format nil "t t ~a" cmd) (format nil "ab~%!b~%cd")))
    (is string= (format nil "ab~%#b~%?b") (split-text (format nil "t t ~a" cmd) (format nil "ab~%#b~%?b")))))

(define-modal-test (split mark-run-step-back-brings-dropped-cursors-back)
  ;; a step back in a mark run at the cursors brings back the cursors its step dropped: v runs the test
  ;; command in the run here, which finds nothing on the line beginning with ?
  (let ((tuatara.defaults::*cursor-run-replayed-commands*
          (cons 'cursor-finding-test-command tuatara.defaults::*cursor-run-replayed-commands*))
        (tuatara.defaults::*mark-run-bindings*
          (substitute '("v" cursor-finding-test-command) "v" tuatara.defaults::*mark-run-bindings*
                      :key #'first :test #'equal)))
    (unwind-protect
         (progn
           (tuatara.command:define-key tuatara.defaults::*mark-run-keymap* "v" 'cursor-finding-test-command)
           (is string= (format nil "- b~%? b") (split-text "t M v u d C-g" (format nil "-a b~%?a b"))))
      (tuatara.command:define-key tuatara.defaults::*mark-run-keymap* "v" 'tuatara.defaults::mark-run-refuse))))

(define-modal-test (split fewer-matches-at-any-cursor)
  ;; with a count, f at cursors says when no cursor has that many matches
  (true (search "Fewer than 3 matches at any cursor" (split-echo "t C-u 3 f a RET" (format nil "a a~%a")))))

(define-modal-test (split split-at-every-match)
  ;; s holds every match on the line at point, in a selection, banked lines, the whole buffer after %, each
  ;; cursor's line or selection
  (let ((text (format nil "a a~%a a~%a a")))
    (is string= (format nil "Xa Xa~%a a~%a a") (split-text "s a RET i X C-g" text))
    (is string= (format nil "Xa Xa~%Xa Xa~%a a") (split-text "V j s a RET i X C-g" text))
    (is string= (format nil "Xa Xa~%Xa a~%a a") (split-text "v j l s a RET i X C-g" text))
    (is string= (format nil "Xa Xa~%Xa Xa~%Xa Xa") (split-text "% s a RET i X C-g" text))
    (is string= (format nil "Xa Xa~%a a~%Xa Xa") (split-text "m l j j m l s a RET i X C-g" text))
    (is string= (format nil "Xa Xa~%Xa Xa~%a a") (split-text "t s a RET i X C-g" text))
    (is string= (format nil "a Xa~%a Xa~%a a") (split-text "w t m w s a RET i X C-g" text))))

(define-modal-test (split split-selects-its-matches)
  ;; each match held is selected from its start, the cursor at its end, an empty one an empty selection, so
  ;; that moving on grows the selection past it; C-g lets go of the selections and keeps the cursors; with
  ;; *split-selects-matches* false each cursor stands at its match's start, selecting nothing
  (let ((text (format nil "xanay~%xanay")))
    (true (search "4 cursors selecting" (split-echo "V j s a RET" text)))
    (true (search "2 cursors selecting" (split-echo "V j s a n RET" text)))
    (is string= (format nil "xy~%xy") (split-text "V j s a n RET l d C-g" text))
    (is string= (format nil "xany~%xany") (split-text "V j s a n RET C-g d C-g" text))
    (let ((tuatara-user:*split-selects-matches* nil))
      (true (search "2 cursors;" (split-echo "V j s a n RET" text)))
      (is string= (format nil "xnay~%xnay") (split-text "V j s a n RET d C-g" text))))
  ;; a delimiter wraps what a cursor selects, or the character under one selecting nothing, the cursor still
  ;; on it, and again takes the pair off; a cursor at its line's end wraps nothing
  (is string= (format nil "(a)b~%(a)b") (split-text "t (" (format nil "ab~%ab")))
  (is string= "(Xa) (Xa)" (split-text "s a RET ( i X C-g" "a a"))
  (let ((tuatara-user:*split-selects-matches* nil))
    (is string= "(a)b (a)b" (split-text "s a RET (" "ab ab")))
  (is string= (format nil "ab~%ab") (split-text "t ( (" (format nil "ab~%ab")))
  (is string= (format nil "a(b)~%a") (split-text "l t (" (format nil "ab~%a")))
  ;; c empties every match and types over it
  (is string= "X X X" (split-text "s [ 0 - 9 ] + RET c X C-g" "1 22 333"))
  ;; an empty match is an empty selection: c types there, taking nothing, and a delimiter wraps nothing
  (is string= (format nil "XYab~%XYab") (split-text "V j s ^ RET c X Y C-g" (format nil "ab~%ab")))
  (is string= (format nil "ab~%ab") (split-text "V j s $ RET (" (format nil "ab~%ab"))))

(define-modal-test (split replace-every-match-in-scope)
  ;; r r replaces every match on the line at point, in a selection, a rectangle's block, banked lines, each
  ;; cursor's line or selection, the whole buffer after %; r q asks at each, on the line from point on
  (flet ((replaced (keys pattern text)
           (split-text (format nil "~a ~a RET" keys (key-string pattern)) text)))
    (let ((text (format nil "ab ab~%ab ab~%ab ab")))
      (is string= (format nil "Xb Xb~%ab ab~%ab ab") (replaced "l r r" "a/X" text))
      (is string= (format nil "ab Xb~%Xb ab~%ab ab") (replaced "l l l v j r r" "a/X" text))
      (is string= (format nil "ab Xb~%ab Xb~%ab ab") (replaced "l m v j l l r r" "a/X" text))
      (is string= (format nil "Xb Xb~%ab ab~%Xb Xb") (replaced "m l j j m l r r" "a/X" text))
      (is string= (format nil "Xb Xb~%Xb Xb~%ab ab") (replaced "t r r" "a/X" text))
      (is string= (format nil "ab aX~%ab aX~%ab ab") (replaced "w t m w r r" "b/X" text))
      (is string= (format nil "Xb Xb~%Xb Xb~%Xb Xb") (replaced "% r r" "a/X" text)))
    (is string= "ab Xb Xb" (split-text (format nil "l l l r q ~a RET y y" (key-string "a/X")) "ab ab ab"))
    (is string= "Xb Xb ab" (split-text (format nil "v l l l l r q ~a RET y y" (key-string "a/X")) "ab ab ab"))
    (true (search "No match on this line" (split-echo (format nil "r r ~a RET" (key-string "z/X")) "ab ab")))))

(define-modal-test (split escape-in-a-split)
  ;; Escape does at the cursors what C-g does: it ends the typing, lets go of the selections,
  ;; then ends the cursors, with *escape-quits* or without
  (dolist (quits '(t nil))
    (let ((tuatara-user:*escape-quits* quits))
      (is string= "N bar N" (split-text "s f o o RET c N ESC" "foo bar foo"))
      (true (search "Split: changed 2 cursors" (split-echo "s f o o RET c N ESC ESC" "foo bar foo")))
      (true (search "Split ended: 2 cursors left alone" (split-echo "s f o o RET ESC ESC" "foo bar foo")))
      (is string= (run-keys-text "i N C-g M") (run-keys-text "i N ESC M")))))

(define-modal-test (split deletions-beside-places)
  ;; a deletion beside a cursor f made takes as many characters at the others, as at any cursors;
  ;; a command that deletes as far as it reaches runs at every cursor and reaches as far there
  (let ((text (format nil "a foo bar~%c foo bazooka")))
    (is string= (format nil "a foo~%c foo") (split-text "% s f o o RET a C-k C-g" text))
    (is string= (format nil "a foor~%c foor") (split-text "% s f o o RET a M-z r C-g"
                                                          (format nil "a foo bar~%c foo bazookar")))
    ;; where it cannot run at one cursor, it changes nothing at any
    (is string= text (split-text "% s f o o RET a M-z r C-g" text))
    (is string= (format nil "a foo~%c fooooka") (split-text "% s f o o RET a C-d C-d C-d C-d C-g" text))
    (is string=
        (format nil "a foobar~%c foob  zooka")
        (split-text "% s f o o RET a M-\\ C-g" (format nil "a foo   bar~%c foo b  zooka")))
    (is string=
        (format nil "a foo~%c bazofoo")
        (split-text "% s f o o RET i DEL DEL DEL DEL C-g" (format nil "a bar foo~%c bazooka foo")))
    (is string= "1 1" (split-text "s 1 RET i DEL C-g" "a1 b1"))
    ;; what came before the deletion stays written at every cursor, one change for undo with it
    (is string= (format nil "a fooX~%c fooX") (split-text "% s f o o RET a X C-k C-g" text))
    (is string= text (split-text "% s f o o RET a X C-k C-g u" text))
    (is string= (format nil "a foo~%c foo") (split-text "% s f o o RET a C-k C-g"
                                                        (format nil "a foo bar~%c foo bar")))
    (is string=
        (format nil "a foobar~%c foobar")
        (split-text "% s f o o RET a M-\\ C-g" (format nil "a foo   bar~%c foo   bar")))))

(defun split-file-session (keys text &key (name "split.txt"))
  "Type KEYS on a file holding TEXT; return the buffer's text, the file's, and
whether the buffer has changes not saved; the frontend fourth."
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames name dir) text)))
      (multiple-value-bind (f editor) (run-keys keys :file path :width 100 :height 10)
        (let ((b (session-buffer editor)))
          (unwind-protect
               (values (session-text editor) (file-text path) (tuatara.buffer:buffer-modified-p b) f)
            (tuatara.buffer:kill-buffer b)))))))

(define-modal-test (split split-read-again)
  ;; the file read again while typing at a split: the split ends first, what was
  ;; typed one step for undo and the reading again one of its own; Y typed once it is read
  (let* ((text (format nil "foo bar foo baz~%"))
         (read (lambda ()
                 (wait-until (lambda ()
                               (tuatara.defaults::files-tick tuatara.command:*editor*)
                               (notany #'tuatara.defaults::reload-job-p tuatara.runtime:*jobs*))
                             5)))
         (keys (list "s f o o RET a X M-x r e v e r t - b u f f e r RET y RET" read "Y")))
    (multiple-value-bind (now file modified f) (split-file-session keys text)
      (declare (ignore file modified))
      (is = 1 (count #\Y now))
      (false (find #\X now))
      (true (tuatara.frontend.fake:fake-frame-showing f "Read split.txt again; the split typed at ended first")))
    (is string= (format nil "fooX bar fooX baz~%") (split-file-session (append keys (list "C-g u u")) text))
    (is string= text (split-file-session (append keys (list "C-g u u u")) text))))

(define-modal-test (split split-saved-whole)
  ;; not saved while typing at a split, nor while it writes in the background
  (let ((text (format nil "foo bar foo baz~%")))
    (multiple-value-bind (now file modified f) (split-file-session "s f o o RET a X C-x C-s" text)
      (is string= (format nil "fooX bar fooX baz~%") now)
      (is string= text file)
      (true modified)
      (true (tuatara.frontend.fake:fake-frame-showing f "Not saved: the split is still being typed at")))
    (multiple-value-bind (now file modified) (split-file-session "s f o o RET a X C-g C-x C-s" text)
      (is string= now file)
      (false modified)))
  ;; nor while cursors past their limit are written on the lines out of sight
  (with-test-directory (dir)
    (let* ((text (format nil "abc~%abc~%a~%abc~%"))
           (path (put-file (merge-pathnames "s.txt" dir) text)))
      (multiple-value-bind (f editor during)
          (cursors-write-held-session path "l v j j j t i X C-g C-g C-x C-s"
                                      (lambda ()
                                        (values (file-text path)
                                                (tuatara.buffer:buffer-modified-p (tuatara.command:current-buffer))))
                                      "C-x C-s")
        (let ((b (session-buffer editor)))
          (unwind-protect
               (progn
                 (true (tuatara.frontend.fake:fake-frame-showing f "Not saved: the split is still writing at the other lines"))
                 (is string= text (first during))
                 (true (second during))
                 ;; once done, saved whole
                 (loop while (tuatara.io:saves-running) do (sleep 0.01))
                 (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (file-text path)))
            (tuatara.buffer:kill-buffer b)))))))

(defun cursors-write-held-session (path keys during after)
  "Run the editor on the file at PATH with *CURSORS-LIMIT* 2, type KEYS, then
call DURING, a function of no arguments, while the cursors' writing on the
lines out of sight is held; let it go on, wait for every job to end, and type
AFTER. Returns the fake frontend, the editor and DURING's values as a list."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10))
        (release nil)
        (seen '()))
    (let ((tuatara-user:*cursors-limit* 2)
          (tuatara.defaults::*rewrite-piece-hook* (lambda () (loop until release do (sleep 0.01)))))
      (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
      (tuatara.buffer:make-buffer "*scratch*" :text "")
      (tuatara.frontend.fake:fake-queue-keys f keys)
      (tuatara.frontend.fake:fake-queue-event
       f (lambda ()
           (setf seen (multiple-value-list (funcall during))
                 release t)
           (loop while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)
                 do (sleep 0.01))))
      (tuatara.frontend.fake:fake-queue-keys f "")
      (tuatara.frontend.fake:fake-queue-keys f after)
      (values f
              (tuatara.command:run-editor f :files (list path) :setup #'tuatara.defaults:install-defaults
                                            :buffer (tuatara.buffer:find-buffer "*scratch*"))
              seen))))

(define-modal-test (split cursors-writing-goes-on-after-quit)
  ;; C-g while the cursors past their limit are written on the lines out of sight lets the writing finish:
  ;; every line gets what was typed
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "q.txt" dir) (format nil "abc~%abc~%a~%abc~%"))))
      (let ((b (session-buffer (nth-value 1 (cursors-write-held-session path "l v j j j t i X C-g C-g C-g"
                                                                        (constantly nil) "")))))
        (unwind-protect
             (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (tuatara.buffer:buffer-string b))
          (tuatara.buffer:kill-buffer b))))))

(define-modal-test (split cursors-writing-stopped-by-kill)
  ;; the buffer killed while the cursors past their limit are written out of sight: the writing stops, the
  ;; file is left as it was, and no job is left running
  (with-test-directory (dir)
    (let* ((text (format nil "abc~%abc~%a~%abc~%"))
           (path (put-file (merge-pathnames "k.txt" dir) text)))
      (multiple-value-bind (f editor during)
          (cursors-write-held-session path "l v j j j t i X C-g C-g"
                                      (lambda () (tuatara.buffer:kill-buffer (tuatara.command:current-buffer)))
                                      "")
        (declare (ignore f during))
        (false (tuatara.buffer:find-buffer "k.txt"))
        (false (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))
        (is string= text (file-text path))
        (true editor)))))

(define-modal-test (split cursors-typing-refused-where-not-writable)
  ;; the typing verbs at cursors in a buffer that may not be written, and in a file opened safely, change
  ;; nothing
  (let ((two (format nil "foo~%foo~%")))
    (dolist (verb '("i X" "a X" "c X" "o X"))
      (multiple-value-bind (f editor)
          (run-keys (format nil "M-x r e a d - o n l y - m o d e RET % s f o o RET ~a C-g C-g" verb)
                    :text two :width 80 :height 10)
        (is string= two (session-text editor) "~a in read-only" verb)
        (true (tuatara.frontend.fake:fake-frame-showing f "read-only") "~a says so" verb)))
    (with-test-directory (dir)
      (let ((path (namestring (put-file (merge-pathnames "safe.txt" dir) two))))
        (dolist (verb '("i X" "a X" "c X" "o X"))
          (let ((editor (nth-value 1 (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET % s f o o RET ~a C-g C-g"
                                                       (key-string path) verb)
                                               :width 80 :height 10))))
            (is string= two (session-text editor) "~a in a safe visit" verb)
            (tuatara.buffer:kill-buffer (session-buffer editor))))
        (is string= two (file-text path))))))

(define-modal-test (split split-wrapping)
  ;; a delimiter wraps every place, the split staying for more
  (is string= "(foo) bar (foo)" (split-text "s f o o RET ( C-g" "foo bar foo"))
  (is string= "([foo]) bar ([foo])" (split-text "s f o o RET ( [ C-g" "foo bar foo"))
  ;; and takes the pair off where it stands outside every place
  (is string= "foo bar foo" (split-text "s f o o RET ( ( C-g" "foo bar foo"))
  ;; then a verb
  (is string= "(foo!) bar (foo!)" (split-text "s f o o RET ( a ! C-g" "foo bar foo"))
  ;; C-g before a delimiter lets go of the cursors: nothing wrapped
  (is string= "foo bar foo" (split-text "s f o o RET C-g" "foo bar foo")))

(define-modal-test (split split-scope)
  ;; with nothing selected, the line at point
  (is string= (format nil "Xa Xa~%a a") (split-text "s a RET i X C-g" (format nil "a a~%a a")))
  ;; the selection
  (is string= (format nil "Xa Xa~%Xa a") (split-text "v j l s a RET i X C-g" (format nil "a a~%a a")))
  ;; % first: the whole buffer
  (is string= (format nil "Xa Xa~%Xa Xa") (split-text "% s a RET i X C-g" (format nil "a a~%a a")))
  ;; empty matches: ^ holds the start of every line
  (is string= (format nil "#a~%#b~%#c") (split-text "% s ^ RET i # C-g" (format nil "a~%b~%c")))
  ;; matches that touch, none, or nothing to split on
  (true (message-says (split-run "s a RET" "aaa")
                      "Matches touch on line 1 (aa): matches that touch cannot each hold a cursor"))
  (true (search "Matches touch on line 2 (xyxy)" (split-echo "% s x y RET" (format nil "ab~%xyxy"))))
  (true (search "Nothing matched" (split-echo "s z RET" "aaa")))
  ;; a key the cursors have none of their own for runs at every cursor, the cursors staying: moving to another
  ;; line does, deleting does
  (is string= (format nil "ab~%Xab~%Xab") (split-text "t j i X C-g" (format nil "ab~%ab~%ab")))
  (false (search "Split ended" (split-echo "s f o o RET C-d" (format nil "foo foo~%x"))))
  (is string= "foofoox" (split-text "s f o o RET C-d" (format nil "foo foo~%x")))
  (false (search "Split ended" (split-echo "s f o o RET j" (format nil "foo foo~%x"))))
  ;; a move while typing moves every cursor: C-e takes both to the line's end, where they are one
  (is string= "fooX bar fooXY" (split-text "s f o o RET a X C-e Y C-g" "foo bar foo")))

(define-modal-test (split split-typing-in-sight)
  ;; typing at a split of matches writes each key where it can be seen, the
  ;; places out of sight once the typing ends: one change for undo all the same
  ;; (the keys after f are typed once its search in the background is done, as a person's would be)
  (let ((tuatara.defaults::*split-sight-octets* 16)
        (text (format nil "~{foo ~d~%~}" (loop for i below 300 collect i))))
    (flet ((lines (editor) (uiop:split-string (session-text editor) :separator '(#\Newline))))
      ;; still typing: those in sight written, the far ones not yet
      (multiple-value-bind (f editor) (run-keys-in-turns '("% s f o o RET" "i X Y") :text text :width 80 :height 10)
        (is string= "XYfoo 0" (first (lines editor)))
        (is string= "foo 299" (nth 299 (lines editor)))
        (true (tuatara.frontend.fake:fake-frame-showing f "those out of sight as you finish")))
      ;; the typing over: every place
      (let ((editor (nth-value 1 (run-keys-in-turns '("% s f o o RET" "i X Y C-g") :text text :width 80 :height 10))))
        (true (every (lambda (line) (or (string= line "") (string= "XYfoo" line :end2 5))) (lines editor))))
      ;; and one u takes it all back
      (is string= text (session-text (nth-value 1 (run-keys-in-turns '("% s f o o RET" "i X Y C-g u") :text text :width 80 :height 10))))
      ;; a deletion past the places' edges is written at every place at once
      (let ((editor (nth-value 1 (run-keys-in-turns '("% s o o SPC RET" "i DEL C-g")
                                                    :text text :width 80 :height 10))))
        (is string= "oo 0" (first (lines editor)))
        (is string= "oo 299" (nth 299 (lines editor))))
      (let ((editor (nth-value 1
                               (run-keys-in-turns '("% s [ 0 - 9 ] + RET" "i DEL Z C-g")
                                                  :text text
                                                  :width 80
                                                  :height 10))))
        (is string= "fooZ0" (first (lines editor)))
        (is string= "fooZ299" (nth 299 (lines editor))))
      ;; a move while typing: every place brought up first, then every cursor moved
      (let* ((text (format nil "foo foo~%~{foo ~d~%~}" (loop for i below 300 collect i)))
             (editor (nth-value 1 (run-keys-in-turns '("% s f o o RET" "a X C-e Y C-g")
                                                     :text text :width 80 :height 10))))
        (is string= "fooX fooXY" (first (lines editor)))
        (is string= "fooX 299Y" (nth 300 (lines editor)))))))

(define-modal-test (split typing-after-an-edge-deletion-in-sight)
  ;; after a deletion past the places' edges, or a move of every cursor, each key is still
  ;; written only at the places in sight, the others as the typing ends
  (let ((tuatara.defaults::*split-sight-octets* 16)
        (tuatara-user:*cursors-limit* nil)
        (text (format nil "~{foo ~d~%~}" (loop for i below 3000 collect i)))
        (written 0))
    (flet ((counted (keys)
             (list (lambda ()
                     (setf written 0)
                     (sb-int:encapsulate 'tuatara.defaults::place-edit 'written
                                         (lambda (fn &rest arguments) (incf written) (apply fn arguments))))
                   keys
                   (lambda () (sb-int:unencapsulate 'tuatara.defaults::place-edit 'written))))
           (lines (editor) (uiop:split-string (session-text editor) :separator '(#\Newline))))
      (let ((editor (nth-value 1 (run-keys (append '("% s o o SPC RET i DEL") (counted "X") '("C-g"))
                                           :text text :width 80 :height 10))))
        (true (< written 300) "~:d places written for one key" written)
        (is string= "Xoo 0" (first (lines editor)))
        (is string= "Xoo 2999" (nth 2999 (lines editor))))
      (let ((editor (nth-value 1 (run-keys (append '("% s f o o RET a X C-e") (counted "Y") '("C-g"))
                                           :text (format nil "foo foo~%~a" text) :width 80 :height 10))))
        (true (< written 300) "~:d places written for one key" written)
        (is string= "fooX fooXY" (first (lines editor)))
        (is string= "fooX 2999Y" (nth 3000 (lines editor)))))))

(define-test (split spans-met)
  ;; a stretch meets a span it touches at either end, whether a point or longer
  (let ((spans (vector '(2 . 4) '(8 . 10))))
    (is equal '(nil t t t nil nil)
        (mapcar (lambda (stretch) (tuatara.defaults::spans-meet-p spans (car stretch) (cdr stretch)))
                '((5 . 7) (4 . 4) (7 . 8) (0 . 20) (11 . 12) (0 . 1))))
    (false (tuatara.defaults::spans-meet-p #() 0 5))))

(defun background-split (turns text)
  "Type TURNS on TEXT, each once the work in the background the one before
began is done, with every split's search going to the background in pieces of
8 octets; return the frontend and the editor."
  (let ((tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece* 8))
    (run-keys-in-turns turns :text text :width 100 :height 10)))

(defun every-match-text (turns text &key background)
  "The text after TURNS typed on TEXT, each once the work in the background the
one before began is done; with BACKGROUND, the search too goes to the
background."
  (let ((tuatara.defaults::*rewrite-threshold* (if background 0 tuatara.defaults::*rewrite-threshold*)))
    (session-text (nth-value 1 (run-keys-in-turns (append turns '("")) :text text :width 120 :height 10)))))

(defun one-cursor-over-all (&rest turns)
  "Turns that leave one cursor selecting the whole buffer, then TURNS."
  (list* "g g s ^ RET" "V M->" turns))

(define-modal-test (split every-match-at-a-cursor-in-the-background)
  ;; every match in a cursor's selection, held at once and searched in the background in pieces that begin
  ;; inside lines, the same each way
  (let* ((filler (format nil "~{z~d~%~}" (loop for i below 300 collect i)))
         (text (format nil "a a~%a a~%~aa a~%a a" filler))
         (wanted (format nil "Xa Xa~%Xa Xa~%~aXa Xa~%Xa Xa" filler)))
    (is string= wanted (every-match-text (one-cursor-over-all "s a RET i X C-g") text))
    (is string= wanted (every-match-text (one-cursor-over-all "s a RET" "i X C-g") text :background t))
    (is string= wanted (session-text (nth-value 1 (background-split (one-cursor-over-all "s a RET" "i X C-g" "")
                                                                    text))))))

(define-modal-test (split matches-across-a-seam)
  ;; a match running over a line end is held whole, at once and in pieces that start on the line it ends on
  (let ((text (format nil "xa~%b a~%b~%q a~%b"))
        (wanted (format nil "xXa~%b Xa~%b~%q Xa~%b"))
        (keys (one-cursor-over-all (format nil "s ~a RET" (key-string "a\\nb")) "i X C-g")))
    (is string= wanted (every-match-text keys text))
    (let ((tuatara.defaults::*rewrite-piece* 1))
      (is string= wanted (every-match-text keys text :background t)))))

(define-modal-test (split counts-what-is-taken)
  ;; the count before the prompt is what will be taken: every match on the line or in what is selected, for
  ;; the jump and the split alike
  (dolist (case '(("f a" "a a a a" "4      Regex jump to: a")
                  ("g l f a" "a a a a" "4      Regex jump to: a")
                  ("s a" "a a a a" "4      Regex split on: a")
                  ("% s a" "a a~%a a" "4      Regex split on: a")
                  ("% f a" "a a~%a a" "4      Regex jump to: a")))
    (destructuring-bind (keys text shown) case
      (let ((f (run-keys (list keys (lambda () (sleep 0.2)) :tick "C-g") :text (format nil text) :width 80)))
        (true (tuatara.frontend.fake:fake-frame-showing f shown) "~a" keys))))
  (let ((f (run-keys (list (format nil "% s ~a" (key-string "a\\nb")) (lambda () (sleep 0.2)) :tick "C-g")
                     :text (format nil "a~%b a~%b a~%b") :width 80)))
    (true (tuatara.frontend.fake:fake-frame-showing f "3      Regex split on: a\\nb")))
  ;; in a cursor's selection every match, one over a line end too
  (let ((f (run-keys (list "g g s ^ RET V M->" (format nil "s ~a" (key-string "a\\nb")) (lambda () (sleep 0.2))
                           :tick "C-g")
                     :text (format nil "a~%b a~%b a~%b") :width 80)))
    (true (tuatara.frontend.fake:fake-frame-showing f "3      Regex split on: a\\nb"))))

(define-modal-test (split pattern-judged-at-the-prompt)
  ;; a pattern that cannot be used says why and waits to be mended, a leading - or % as text in it
  (let ((f (run-keys (format nil "f ~a RET C-g" (key-string "-+*a")) :text "a a" :width 120)))
    (true (tuatara.frontend.fake:fake-frame-showing f "[invalid: nothing for * to repeat]: -+*a"))))

(define-modal-test (split jump-with-a-count)
  ;; 3 f a: the third a after point on the line, going round; with fewer on the line, point stays and the echo
  ;; says so
  (is string= "a a a Xa" (split-text "C-u 3 f a RET i X C-g" "a a a a"))
  (is string= "Xa a a a" (split-text "C-u 4 f a RET i X C-g" "a a a a"))
  (is string= "Xa a a a" (split-text "C-u 5 f a RET i X C-g" "a a a a"))
  (true (search "Fewer than 5 matches for a on this line" (split-echo "C-u 5 f a RET" "a a a a"))))

(define-modal-test (split prefix-count-gone-after-repeat)
  ;; a repeat gives a command the argument it had and whether that was typed as a number: f given C-u alone
  ;; jumps to the next match when repeated, though a count was typed in between
  (is string= "a a a a a Xa a a a a"
      (split-text "C-u f a RET C-u 3 . a RET . a RET i X C-g" "a a a a a a a a a a"))
  ;; and a count typed is a count when repeated
  (is string= "a a a a a a Xa a a a" (split-text "C-u 3 f a RET . a RET i X C-g" "a a a a a a a a a a")))

(define-modal-test (split rectangles-read-as-they-come)
  ;; a rectangle over more than *rewrite-threshold* is searched a row at a time,
  ;; in the background: the matches in its columns only
  (let ((text (format nil "ab ab~%ab ab~%ab ab~%")))
    (let ((tuatara.defaults::*rewrite-threshold* 0))
      (is string= (format nil "ab Xab~%ab Xab~%ab Xab~%")
          (session-text (nth-value 1
                                   (run-keys-in-turns '("l l l m v j j l s a RET" "i X C-g")
                                                      :text text
                                                      :width 80
                                                      :height 10)))))))

(define-modal-test (split universal-argument-leaves-s-in-the-block)
  ;; C-u before s takes no rectangle's rows whole, on a small rectangle and on one searched a row at a time:
  ;; s holds the matches in the block, and C-u r r replaces in the rows' whole lines
  (let ((text (format nil "ab ab~%ab ab~%ab ab~%")))
    (flet ((typed (threshold &rest turns)
             (let ((tuatara.defaults::*rewrite-threshold* threshold))
               (session-text (nth-value 1 (run-keys-in-turns (append turns '("")) :text text :width 80 :height 10))))))
      (dolist (threshold (list tuatara.defaults::*rewrite-threshold* 0))
        (is string= (format nil "ab Xab~%ab Xab~%ab Xab~%")
            (typed threshold "l l l m v j j l C-u s a RET" "i X C-g")
            "s over ~d octets" threshold)
        (is string= (format nil "Xab Xab~%Xab Xab~%Xab Xab~%")
            (typed threshold (format nil "l l l m v j j l C-u r r ~a RET" (key-string "a/Xa")))
            "r r over ~d octets" threshold)))))

;; The matches in a rectangle are the same however they are looked for: those a split of a small one takes, a
;; row's stretch at a time, those of a large one, and those \\<normal>\\[jump-to-match] steps through in each.
(define-test (split rectangle-matches-alike)
  (let ((*random-state* (sb-ext:seed-random-state 11)) (checked 0))
    (flet ((one (text crlf left right)
             (with-test-buffer (b (tuatara.buffer:unique-buffer-name "block") :text text)
               (tuatara.command:with-buffer-current (b)
                 (setf (tuatara.buffer:buffer-line-ending b) (if crlf :crlf :lf))
                 (let* ((rope (tuatara.buffer:buffer-text b)) (size (tuatara.text:rope-octet-length rope))
                        (block (tuatara.defaults::make-block-scope 0 size left right nil crlf
                                                                   (tuatara.display:tab-width-of b)))
                        (rows (loop for line below (tuatara.buffer:buffer-line-count b)
                                    for at = (tuatara.buffer:buffer-goto-line b line)
                                    while (< at size)
                                    collect (multiple-value-bind (s e)
                                                (tuatara.display:buffer-screen-slice b at left right)
                                              (cons s e)))))
                   (dolist (pattern '("a" "b$" "^a" "^" "$" "x*" "\\s" "(?<=a)b" "a(?!b)" "\\bab" "\\Aa" "b\\z"
                                      "(?<=\\n)a" "[^a]+" "\\w+" "\\n" "a|b" "é"
                                      ;; looking back past the line before, and at two characters
                                      "(?<=[ab]\\s)\\w" "(?<=b\\n.)a" "(?<!b\\n)a" "(?<=x\\n)a" "(?<=\\n\\n)a"))
                     (let* ((small (tuatara.defaults::split-matcher pattern nil))
                            (expected (values (tuatara.defaults::split-search
                                               small (remove-if (lambda (row) (= (car row) (cdr row))) rows))))
                            (large (mapcar (lambda (match) (cons (first match) (second match)))
                                           (tuatara.defaults::block-matches
                                            rope (tuatara.defaults::split-matcher pattern t) block
                                            (list (cons 0 size))))))
                       (incf checked)
                       (is equal expected large "~s in columns ~d-~d of ~s" pattern left right text)
                       (dolist (scope (list rows block))
                         (is equal expected
                             (loop with from = -1 and last = nil
                                   for match = (tuatara.defaults::nth-match-after b small scope from 1 nil last)
                                   while (and match (> (car match) from))
                                   collect match
                                   do (setf from (car match) last (cdr match)))
                             "jumping to ~s in columns ~d-~d of ~s" pattern left right text)))))))))
      (one (format nil "aaba中~%") nil 3 5)
      (one (format nil "ab~%ax~%~%aa~%") nil 0 1)
      (dotimes (i 60)
        (let* ((crlf (zerop (random 3))) (end (if crlf (format nil "~c~%" #\Return) (format nil "~%")))
               (left (random 5)))
          (one (with-output-to-string (o)
                 (dotimes (row (1+ (random 5)))
                   (dotimes (k (random 9))
                     (write-string (aref #("a" "b" "ab" "é" "x" " " "中" "	") (random 8)) o))
                   (write-string end o)))
               crlf left (+ left 1 (random 5))))))
    (true (plusp checked))))

(define-test (split pieces-between-stretches)
  ;; the pieces of a scope of several stretches cover the text between them too,
  ;; searched for nothing, so that the text written in their place is whole
  (let* ((rope (tuatara.text:octets->rope (tuatara.text:string-octets "foo foo foo foo")))
         (groups (tuatara.defaults::scope-groups rope '((0 . 3) (8 . 11))))
         (pieces (loop for group in groups append (cdr group))))
    (is equal '((0 . 3) nil (8 . 11)) (mapcar #'car groups))
    (is = 0 (tuatara.defaults::rewrite-piece-start (first pieces)))
    (is = 11 (tuatara.defaults::rewrite-piece-end (car (last pieces))))
    (true (loop for (a b) on pieces while b
                always (= (tuatara.defaults::rewrite-piece-end a) (tuatara.defaults::rewrite-piece-start b))))
    (let ((found '()))
      (dolist (piece pieces)
        (tuatara.defaults::piece-matches (lambda (s e m g) (declare (ignore m g)) (push (cons s e) found) nil)
                                         rope
                                         (tuatara.defaults::make-pattern-matcher "foo" :regex t :compiled t)
                                         '((0 . 3) (8 . 11)) groups
                                         (tuatara.defaults::rewrite-piece-start piece)
                                         (tuatara.defaults::rewrite-piece-end piece)
                                         (constantly nil)))
      (is equal '((0 . 3) (8 . 11)) (reverse found)))))

(define-modal-test (split seams-in-the-background)
  ;; in pieces of 8 octets, a pattern whose matches run over line ends and past a piece's end
  ;; holds the same places as one scan finds them, and a wrap writes at them all
  ;; (none of these has matches that touch, which a split refuses)
  (let ((text (format nil "a1  b~%~%~%2c d   ~%  e~%~%f3~%")))
    (dolist (pattern '("\\s+" "\\n\\n+" "[^a]+" "\\D(?!\\D)" "b[\\s\\S]*?e"))
      (let ((turns (list (format nil "% s ~a RET" (key-string pattern)) "i X C-g")))
        (is string= (session-text (nth-value 1 (run-keys-in-turns turns :text text :width 100 :height 10)))
            (session-text (nth-value 1 (background-split turns text)))
            "~a held" pattern))
      (let ((tuatara.defaults::*rewrite-piece* 8))
        (is string= (cl-ppcre:regex-replace-all pattern text "<\\&>")
            (every-match-text (list (format nil "% s ~a RET" (key-string pattern)) "<" "C-g") text
                              :background t)
            "~a written" pattern)))))

(define-modal-test (split split-in-the-background)
  (let ((text (format nil "foo bar~%foo baz~%foo~%")))
    ;; a large text is searched in the background, the mode line saying how far,
    ;; and the split stands when the search ends; each piece takes a moment, so that
    ;; a frame is drawn while it goes on
    (multiple-value-bind (f editor) (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.05))))
                                      (background-split '("% s f o o RET" "i X C-g") text))
      (true (tuatara.frontend.fake:fake-frame-showing f "Searching the selection for foo in the background"))
      (true (processing-shown f "TUATARA["))
      (false (tuatara.frontend.fake:fake-frame-showing f "TUATARA[" "Searching"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Split: 3 cursors selecting"))
      (is string= (format nil "Xfoo bar~%Xfoo baz~%Xfoo~%") (session-text editor)))
    ;; the empty matches, found by the pieces at their starts and at the end
    (is string= (format nil "#foo bar~%#foo baz~%#foo~%")
        (session-text (nth-value 1 (background-split '("% s ^ RET" "i # C-g") text))))
    (is string= (format nil "foo bar;~%foo baz;~%foo;~%")
        (session-text (nth-value 1 (background-split '("% s $ RET" "i ; C-g") text))))
    ;; nothing found, and too many
    (true (tuatara.frontend.fake:fake-frame-showing (background-split '("% s q u x RET" "") text)
                                                    "Nothing matched qux"))
    (let ((tuatara-user:*cursors-limit* 2))
      (multiple-value-bind (f editor) (background-split '("% s f o o RET" "") text)
        (true (tuatara.frontend.fake:fake-frame-showing f "More than 2 matches"))
        (is string= text (session-text editor))))
    ;; with no limit, still no more than the memory has room for
    (let ((tuatara-user:*cursors-limit* nil)
          (tuatara.defaults::*split-budget* (* 2 tuatara.defaults::+split-place-octets+)))
      (true (tuatara.frontend.fake:fake-frame-showing (background-split '("% s f o o RET" "") text)
                                                      "More than 2 matches")))
    ;; the text changed while it searched, or the buffer was left: nothing held
    (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
      (multiple-value-bind (f editor) (background-split '("% s f o o RET i Y C-g" "j") text)
        (true (tuatara.frontend.fake:fake-frame-showing f "Not held: *scratch* changed while s searched it"))
        (is string= (format nil "Yfoo bar~%foo baz~%foo~%") (session-text editor)))
      (true (tuatara.frontend.fake:fake-frame-showing
             (background-split '("% s f o o RET C-x b o t h e r C-j" "") text)
             "Not held: *scratch* was left while s searched it"))
      ;; a verb typed while it searches acts at the cursor, never on the whole selection searched
      (multiple-value-bind (f editor) (background-split '("% s f o o RET c Q W C-g" "") text)
        (declare (ignore f))
        (true (search "foo baz" (session-text editor)) "~s" (session-text editor)))
      ;; M-x stop-job stops it, after asking
      (true (tuatara.frontend.fake:fake-frame-showing
             (background-split '("% s f o o RET M-x s t o p - j o b RET y RET" "") text)
             "Stopped: nothing held")))
    ;; moving about meanwhile: the cursors come all the same, the real one the first match at
    ;; or after where point was moved
    (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
      (multiple-value-bind (f editor) (background-split '("% s f o o RET j l" "i X C-g") text)
        (true (tuatara.frontend.fake:fake-frame-showing f "Split: 3 cursors selecting"))
        (is string= (format nil "Xfoo bar~%Xfoo baz~%Xfoo~%") (session-text editor)))
      (multiple-value-bind (f editor) (background-split '("% s f o o RET j l" "") text)
        (declare (ignore f))
        (is = 19 (session-point editor))))
    ;; cursors armed between commands run the next key at every one of them
    (multiple-value-bind (f editor) (background-split '("% s f o o RET" "C-d") text)
      (false (tuatara.frontend.fake:fake-frame-showing f "Split ended"))
      (is string= (format nil "foobar~%foobaz~%foo") (session-text editor)))))

(define-modal-test (split ended-cursors-brought-back)
  ;; cursors that end, by C-g or by going to another buffer, are one entry of the position ring: S brings
  ;; every one back, and the keys act at them all again
  (let ((three (format nil "abc~%abc~%abc")))
    (is string= (format nil "ac~%ac~%ac") (split-text "l t t C-x b RET C-x b RET S d" three))
    (is string= (format nil "ac~%ac~%ac") (split-text "l t t C-g S d" three))
    (true (search "3 cursors back" (split-echo "l t t C-g S" three)))))

(define-modal-test (split split-cursors)
  (let ((three (format nil "abc~%abc~%abc")))
    ;; t adds a cursor below at the column, and keys act at every cursor
    (is string= (format nil "ac~%ac~%ac") (split-text "l t t d" three))
    (is string= (format nil "aXbc~%aXbc~%aXbc") (split-text "l t t i X C-g" three))
    (is string= (format nil "abc!~%abc!~%abc!") (split-text "t t A ! C-g" three))
    ;; T adds above
    (is string= (format nil "Xabc~%Xabc~%abc") (split-text "j T I X C-g" three))
    ;; the column is the one on the screen, as moving a line down keeps it: a wide
    ;; character two, a tab to its stop; never inside a character's combining marks
    (is string= (format nil "あいWう~%abcdWefgh~%") (split-text "l l t i W C-g" (format nil "あいう~%abcdefgh~%")))
    (is string=
        (format nil "a~aWb~%abcdWefghijk~%" #\Tab)
        (split-text "l l t i W C-g" (format nil "a~ab~%abcdefghijk~%" #\Tab)))
    (let ((marks (format nil "e~a~a" (code-char #x301) (code-char #x301))))
      (is string= (format nil "~axyWz~%abcWdefgh~%abcWdefgh~%" marks)
          (split-text "j j l l l T T i W C-g" (format nil "~axyz~%abcdefgh~%abcdefgh~%" marks)))
      (is string= (format nil "~aWxyz~%aWbcdefgh~%" marks)
          (split-text "l t i W C-g" (format nil "~axyz~%abcdefgh~%" marks))))
    ;; lines selected take the screen column too
    (is string= (format nil "あいWう~%abcdWefgh~%") (split-text "l l v j t i W C-g" (format nil "あいう~%abcdefgh~%")))
    ;; DEL takes back the cursor added last
    (is string= (format nil "bc~%bc~%abc") (split-text "t t DEL d" three))
    ;; a V selection gives a cursor on every line
    (is string= (format nil "#abc~%#abc~%#abc") (split-text "V j j t i # C-g" three))
    ;; selections at every cursor, and one kill for what they take
    (multiple-value-bind (f editor) (run-keys "t t v l l d" :text three :width 60 :height 10)
      (declare (ignore f))
      (is string= (format nil "c~%c~%c") (session-text editor))
      (is string= "ab" (first (tuatara.command:editor-kill-ring editor))))
    ;; y then p puts back at each cursor
    (is string= (format nil "abcabc~%abcabc~%abcabc") (split-text "t t m w y g l p" three))
    ;; o opens a line below every cursor
    (is string= (format nil "abc~%X~%abc~%X") (split-text "t o X C-g" (format nil "abc~%abc")))
    ;; u keeps the cursors
    (is string= (format nil "bc~%bc~%bc") (split-text "t t d d u" three))
    ;; = lines the cursors up under the real one
    (is string= (format nil "aXbc~%aXbc") (split-text "t h l = i X C-g" (format nil "abc~%abc")))
    ;; f from the cursors searches each cursor's line
    (is string= (format nil "ac~%ac~%ac") (split-text "t t s b RET d" three))
    ;; a key the cursors have none of their own for runs at every one: j moves them all down
    (multiple-value-bind (f editor) (run-keys "t j d" :text three :width 60 :height 10)
      (declare (ignore f))
      (is string= (format nil "abc~%bc~%bc") (session-text editor)))
    ;; not past the text
    (true (search "Only 2 lines below" (split-echo "C-u 3 t" three))))
  ;; the case keys at every cursor
  (is string= (format nil "ABC~%ABC") (split-text "t M-u" (format nil "abc~%abc")))
  (is string= (format nil "Don't go~%Don't go") (split-text "t M-c" (format nil "don't go~%don't go")))
  ;; a mark run at every cursor
  (let ((words (format nil "ab cd ef~%ab cd ef")))
    (is string= (format nil " ef~% ef") (split-text "t M w d" words))
    ;; u and U step every selection back and forward, as in a run at one cursor
    (is string= (format nil " cd ef~% cd ef") (split-text "t M w u d" words))
    (is string= (format nil " ef~% ef") (split-text "t M w u U d" words))
    ;; v refuses in a run, as at one cursor, keeping the selections
    (is string= (format nil " ef~% ef") (split-text "t M w v d" words))
    ;; C-g ends the run, keeping the cursors with their own keys: V selects
    ;; their lines, and u undoes rather than stepping a run
    (false (search "not run at the cursors" (split-echo "t M w C-g V" words)))
    (true (search "selecting" (split-echo "t M w C-g V" words)))
    (is string= (format nil "AB cd ef~%AB cd ef") (split-text "t M w C-g M-u" words))
    (is string= words (split-text "t M w C-g M-u u" words)))
  ;; the other cursors are drawn
  (let ((f (run-keys "l t" :text (format nil "abc~%abc") :width 60 :height 10)))
    (true (find :split-cursor (aref (tuatara.frontend.fake:fake-spans f) 1) :key #'third))))

;; the faces the other cursors were last drawn in, as the session left them
(defun split-cursor-look (keys &key (theme 'tuatara.defaults::ao-dark))
  "The face the other cursors of a split stand in at row 1 once KEYS are typed on two lines of abc, in THEME,
and that face's colours and underline as a list (:fg :bg :reverse :underline :underline-colour)."
  (let ((tuatara.defaults::*startup-theme* theme)
        (tuatara.display:*user-face-settings* '()))
    (unwind-protect
         (let* ((f (run-keys keys :text (format nil "abc~%abc") :width 60 :height 10))
                (face (find-if (lambda (face) (member face '(:split-cursor :split-cursor-insert)))
                               (aref (tuatara.frontend.fake:fake-spans f) 1) :key #'third)))
           (list (third face)
                 (loop for key in '(:fg :bg :reverse :underline :underline-colour)
                       collect (tuatara.display:face-attribute (third face) key))))
      (tuatara.display:apply-theme nil))))

(define-modal-test (split split-cursors-take-the-real-ones-look)
  ;; the other cursors take the real cursor's shape in the state at hand, in a softer shade of its colour:
  ;; ao-dark's cursor is its text, #dadada, on the ground #080d15
  (let ((shade (tuatara.display:mix-colours "#dadada" "#080d15" 2/5))
        (tuatara-user:*tuatara-insert-cursor-shape* :bar))
    ;; NORMAL: a block in the shade, the text on it whichever of text and ground has the greater contrast ratio with
    ;; it: the shade is mid grey, the dark ground stands further from it
    (is equal (list :split-cursor (list "#080d15" shade nil nil nil)) (split-cursor-look "l t"))
    ;; INSERT: a bar, drawn in a terminal as an underline in the shade
    (is equal (list :split-cursor-insert (list nil nil nil :bar shade)) (split-cursor-look "l t i"))
    (let ((tuatara-user:*tuatara-insert-cursor-shape* :underline))
      (is equal (list :split-cursor-insert (list nil nil nil t shade)) (split-cursor-look "l t i")))
    ;; the shade follows the real cursor's colour: orange gives a softer orange, light text on it
    (let ((tuatara-user:*cursor-colour* "#ff9000"))
      (is equal (list :split-cursor (list "#dadada" (tuatara.display:mix-colours "#ff9000" "#080d15" 2/5) nil nil nil))
          (split-cursor-look "l t")))
    ;; the settings win over the real cursor's look
    (let ((tuatara-user:*split-cursor-shape* :underline) (tuatara-user:*split-cursor-colour* "#00ff00"))
      (is equal (list :split-cursor (list nil nil nil t "#00ff00")) (split-cursor-look "l t")))
    (let ((tuatara-user:*split-cursor-colour* "#00ff00"))
      (is equal (list :split-cursor-insert (list nil nil nil :bar "#00ff00")) (split-cursor-look "l t i")))
    ;; no colours: reverse video, as the face is defined
    (is equal (list :split-cursor (list nil nil t nil nil)) (split-cursor-look "l t" :theme 'tuatara.defaults::plain))
    ;; a face set by hand is left as set
    (let ((tuatara.defaults::*startup-theme* 'tuatara.defaults::ao-dark))
      (unwind-protect
           (progn (tuatara.display:apply-theme 'tuatara.defaults::ao-dark)
                  (tuatara.display:set-user-face :split-cursor :bg "#123456")
                  (run-keys "l t" :text (format nil "abc~%abc") :width 60 :height 10)
                  (is equal "#123456" (tuatara.display:face-attribute :split-cursor :bg)))
        (setf tuatara.display:*user-face-settings* '())
        (tuatara.display:apply-theme nil)))))

(define-test (split split-cursor-look-without-colours)
  ;; a terminal of eight colours or fewer, or a theme without colours, shows the face as the theme has it
  (unwind-protect
       (progn
         (tuatara.display:apply-theme 'tuatara.defaults::ao-dark)
         (is equal '(:fg "#f3f4f6" :bg "#2c5484" :reverse nil :underline nil :underline-colour nil)
             (tuatara.command::split-cursor-attributes :split-cursor :block nil nil))
         (is equal (list :fg nil :bg nil :reverse nil :underline :bar
                         :underline-colour (tuatara.display:mix-colours "#123456" "#080d15" 2/5))
             (tuatara.command::split-cursor-attributes :split-cursor :bar "#123456" t))
         (let ((tuatara-user:*split-cursor-colour* "#00ff00"))
           (is equal '(:fg nil :bg "#540b0c" :reverse nil :underline nil :underline-colour nil)
               (tuatara.command::split-cursor-attributes :split-cursor-insert :block nil nil))))
    (tuatara.display:apply-theme nil))
  (let ((f (tuatara.frontend.fake:make-fake-frontend :colours 8)))
    (false (tuatara.command::colours-shown-p (tuatara.command:make-editor f)))
    (true (tuatara.command::colours-shown-p (tuatara.command:make-editor (tuatara.frontend.fake:make-fake-frontend))))))

(define-modal-test (split split-cursor-look-makes-nothing-each-frame)
  ;; once worked out, the other cursors' look is only compared at each frame
  (let ((made nil))
    (run-keys (list "l t" (lambda ()
                            (let ((editor tuatara.command:*editor*))
                              (tuatara.command::split-cursor-face editor)
                              (setf made (loop repeat 3
                                               minimize (let ((before (bytes-consed)))
                                                          (tuatara.command::split-cursor-face editor)
                                                          (- (bytes-consed) before)))))))
              :text (format nil "abc~%abc") :width 60 :height 10)
    (is = 0 made)))

(define-modal-test (split cursors-run-any-command)
  ;; a command the cursors have no key of their own for runs at every cursor, from its keys or from M-x
  (is string= "FOO bar FOO" (split-text "s f o o RET C-x C-u" "foo bar foo"))
  (is string= "FOO bar FOO" (split-text "s f o o RET M-x u p c a s e - r e g i o n RET" "foo bar foo"))
  (is string= (format nil "ABC~%ABC") (split-text "t M-x u p c a s e - w o r d RET" (format nil "abc~%abc")))
  (is string= (format nil "ab cd~%ab cd") (split-text "t M w C-x C-l" (format nil "AB cd~%AB cd")))
  ;; a motion takes every cursor off its line, the cursors staying
  (is string= (format nil "ab~%AB~%AB") (split-text "t C-n M-u" (format nil "ab~%ab~%ab")))
  ;; what a command asks in the minibuffer is asked once and given at every cursor
  (is string= (format nil "éab~%éab") (split-text "t C-x 8 RET e 9 C-j" (format nil "ab~%ab")))
  ;; undo by M-x is the cursors' own: one change taken back once
  (is string= (format nil "abc~%abc") (split-text "t M-u M-x u n d o RET" (format nil "abc~%abc")))
  ;; a toggle runs once, not once a cursor, and the cursors stay
  (multiple-value-bind (f editor) (run-keys "t M-x t o g g l e - l i n e - n u m b e r s RET M-u"
                                            :text (format nil "abc~%abc") :width 60 :height 10)
    (declare (ignore f))
    (is eq :absolute (tuatara.defaults::line-numbers-mode (session-buffer editor)))
    (is string= (format nil "ABC~%ABC") (session-text editor)))
  ;; saving runs once and the cursors stay
  (multiple-value-bind (now file) (split-file-session "t C-x C-s M-u" (format nil "ab~%ab"))
    (is string= (format nil "AB~%AB") now)
    (true (search "ab" file))
    (false (search "AB" file)))
  ;; a command that goes to another buffer ends the cursors
  (is string= (format nil "ABC~%abc") (split-text "t C-x b RET C-x b RET M-u" (format nil "abc~%abc"))))

(define-modal-test (split cursors-run-any-command-while-typing)
  ;; while typing at the cursors, a command whose change the typing cannot copy runs at every cursor: a case
  ;; change past what was typed, C-k killing each line's own tail
  (is string= (format nil "ABC~%ABC") (split-text "t i M-u C-g" (format nil "abc~%abc")))
  (is string= (format nil "XAB cd~%XAB cd") (split-text "t i X M-u C-g" (format nil "ab cd~%ab cd")))
  (is string= (format nil "~%") (split-text "t i C-k C-g" (format nil "abc~%abcdef")))
  ;; typing goes on at every cursor after it, and the cursors stay
  (is string= (format nil "ABCY~%ABCY") (split-text "t i M-u Y C-g" (format nil "abc~%abc")))
  (false (search "Split ended" (split-echo "t i M-u" (format nil "abc~%abc"))))
  ;; typed text and a move within it, as before
  (is string= (format nil "YXab~%YXab") (split-text "t i X C-b Y C-g" (format nil "ab~%ab")))
  ;; the typing and the commands in it are one change: one u takes them all back
  (is string= (format nil "abc~%abc") (split-text "t i X M-u C-g u" (format nil "abc~%abc"))))

(define-modal-test (split cursors-keep-marks-while-typing)
  ;; while typing at the cursors, a mark set at each is kept through the typing, as at one cursor
  (let ((three (format nil "foo~%foo~%foo")))
    (is string= (format nil "ABCfoo~%ABCfoo~%ABCfoo") (split-text "t t i a b c C-SPC M-b C-x C-u C-g" three))
    ;; what is typed after the mark is in the region at every cursor
    (is string= (format nil "abXYfoo~%abXYfoo~%abXYfoo") (split-text "t t i a b C-SPC x y C-x C-u C-g" three))
    ;; the typing, the marks and the case change are one change for undo
    (is string= three (split-text "t t i a b c C-SPC M-b C-x C-u C-g u" three))
    ;; C-g lets go of the marks with the typing: typed at again, the cursors select nothing
    (is string= (format nil "abfoo~%abfoo~%abfoo") (split-text "t t i a b C-SPC M-b C-g i C-x C-u C-g" three))))

(define-modal-test (split cursors-mode-line-shows-real-cursor)
  ;; a scroll at the cursors leaves them where they stand, and the mode line gives the real cursor's line and
  ;; column, not point's in the lines scrolled to
  (let* ((text (format nil "~{line ~d~%~}" (loop for i from 1 to 200 collect i)))
         (f (run-keys "t t t l l C-v C-v" :text text :width 60 :height 10)))
    (let ((mode-line (tuatara.frontend.fake:fake-screen-line f 8)))
      (true (search "L1 C3" mode-line) "~a" mode-line))
    (false (search "line 1 " (format nil "~a " (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f 0)))))
    ;; the cursors type where they stood
    (is string= (format nil "liQne 1~%liQne 2~%liQne 3~%liQne 4~%line 5")
        (subseq (split-text "t t t l l C-v C-v i Q C-g" text) 0 38))))

;; commands for the tests of running at every cursor
(defvar *cursors-test-runs* 0
  "How many times the cursors' test commands have run.")

(tuatara.command:define-command cursors-test-each ()
  "Count a run: at every cursor while there are cursors."
  (incf *cursors-test-runs*))

(tuatara.command:define-command cursors-test-once (:cursors :once)
  "Count a run: once while there are cursors."
  (incf *cursors-test-runs*))

(tuatara.command:define-command-alias 'cursors-test-once-again 'cursors-test-once)

(tuatara.command:define-command cursors-test-narrow (:cursors :once)
  "Show only the first line of the buffer."
  (let ((b (tuatara.command:current-buffer)))
    (tuatara.defaults::narrow-to b 0 (tuatara.buffer:buffer-line-end b 0))))

(tuatara.command:define-command cursors-test-ask ()
  "Insert the answer to a question that names where point is."
  (let ((answer (tuatara.command:read-string (format nil "At ~d: " (tuatara.defaults::point)))))
    (tuatara.defaults::goto
     (tuatara.buffer:buffer-insert (tuatara.command:current-buffer) (tuatara.defaults::point) answer))))

(define-modal-test (split cursors-run-any-command-edges)
  (let ((two (format nil "ab~%ab")))
    ;; a command runs at every cursor unless made to run once; an alias runs as its command does
    (flet ((runs (keys) (setf *cursors-test-runs* 0) (split-text keys two) *cursors-test-runs*))
      (is = 2 (runs "t M-x c u r s o r s - t e s t - e a c h RET"))
      (is = 1 (runs "t M-x c u r s o r s - t e s t - o n c e RET"))
      (is = 1 (runs "t M-x c u r s o r s - t e s t - o n c e - a g a i n RET")))
    ;; a question asked differently at a cursor is asked there anew
    (is string= (format nil "xab~%yab") (split-text "t M-x c u r s o r s - t e s t - a s k RET x RET y RET" two))
    ;; a narrowing that hides some cursors ends them
    (true (search "Split ended" (split-echo "t M-x c u r s o r s - t e s t - n a r r o w RET" two)))
    ;; a command that goes to another buffer runs at the real cursor
    (is string= (format nil "abc~%abc~%Xabc")
        (split-text "j j T T M-x l i s p - s c r a t c h RET C-x b RET i X C-g" (format nil "abc~%abc~%abc")))
    ;; what the cursors kill is one kill of a part a cursor, a second kill joined to each part
    (multiple-value-bind (f editor) (run-keys "t M-x k i l l - s e x p RET M-x k i l l - s e x p RET"
                                              :text (format nil "aa bb x~%cc dd x") :width 60 :height 10)
      (declare (ignore f))
      (let ((kill (first (tuatara.command:editor-kill-ring editor))))
        (is string= (format nil "aa bb~%cc dd") kill)
        (is equal '("aa bb" "cc dd") (tuatara.defaults::kill-parts kill))))
    ;; a selected line grows by whole lines, and d takes them
    (is string= "ef" (split-text "t V j d" (format nil "ab~%ab~%cd~%ef")))
    ;; what one cursor says is shown though another says nothing
    (is string= (format nil "ab~%a") (split-text "t M-x d e l e t e - p a i r RET" (format nil "ab~%(a)")))
    (true (search "Not before" (split-echo "t M-x d e l e t e - p a i r RET" (format nil "ab~%(a)"))))
    ;; a command that fails is not what . runs again
    (is string= (format nil "AB CD~%AB CD")
        (split-text "t M-u M-x z a p - t o - c h a r RET q ." (format nil "ab cd~%ab cd")))
    ;; cursors that meet are said to be one
    (true (search "cursors that met are one" (split-echo "t M->" two)))))

(defun every-line-text (turns text &key (limit 2) crlf)
  "The text after TURNS typed on TEXT, each once the work in the background the
one before began is done, no more than LIMIT cursors made; CRLF has the buffer
end its lines with a carriage return and a newline."
  (let ((tuatara-user:*cursors-limit* limit))
    (session-text (nth-value 1 (run-keys-in-turns (append turns '("")) :text text :width 150 :height 10 :crlf crlf)))))

(define-modal-test (split cursors-paste-pieces)
  (let ((four (format nil "aaa~%bbb~%ccc~%ddd~%")))
    ;; p over a line selected at every cursor replaces it as whole lines, as at one cursor
    (is string= (format nil "ddd~%ddd~%ddd~%ddd~%") (split-text "j j j V y g g t t V p" four))
    (is string= (format nil "aaa~%bbb~%aaa~%bbb~%aaa~%bbb~%ddd~%") (split-text "t V y C-g g g t t V p" four))
    ;; lines copied at the cursors go back one each
    (is string= four (split-text "t t V y V p" four))
    ;; a kill made at as many cursors gives each its own piece back; a cursor on an empty line killed its
    ;; line break, as at one cursor, and p puts the line break back
    (is string= four (split-text "t t D p" four))
    (is string= (format nil "aaa~%bbb~%~%ddd~%") (split-text "t t D p" (format nil "aaa~%bbb~%~%ddd~%")))
    ;; there the cursor below comes to stand where it stood and they are one, so with fewer cursors than
    ;; pieces p pastes the whole kill at each
    (is string= (format nil "aaa~%~%~%ccc~%aaa~%~%~%ccc~%ddd~%")
        (split-text "t t D p" (format nil "aaa~%~%ccc~%ddd~%")))
    (is string= (format nil "zz~%zz~%zz~%ddd~%") (split-text "t t D p" (format nil "zz~%zz~%zz~%ddd~%")))
    ;; another kill with as many lines as there are cursors: a line to each, as DONKEY pastes
    (is string= four (split-text "V j j y g g t t V p" four))
    ;; with another number of lines, the whole kill at every cursor
    (is string= (format nil "aaa~%bbb~%aaa~%bbb~%aaa~%bbb~%ddd~%")
        (split-text "V j y g g t t V p" four))))

(define-modal-test (split cursors-kill-line-takes-line-break)
  ;; with only blanks left before the line's end, D kills the line break at every cursor, as at one cursor
  (is string= "foofoofooend" (split-text "t t w D D" (format nil "foo one~%foo two~%foo three~%end")))
  (is string= "foofoofooend" (split-text "t t w C-k C-k" (format nil "foo one~%foo two~%foo three~%end")))
  (is string= "foofoofooend" (split-text "t t l l l D" (format nil "foo  ~%foo ~c~%foo  ~%end" #\Tab)))
  ;; a cursor with more than blanks after it kills only to its line's end
  (is string= (format nil "foofoo~%fooend") (split-text "t t l l l D" (format nil "foo  ~%foo x~%foo  ~%end"))))

(define-modal-test (split cursors-past-the-limit)
  ;; more lines selected than cursors are made for: the cursors in sight stand,
  ;; as many as the limit, and the others are written in the background as each
  ;; verb is done, at the cursors' column, a shorter line at its end
  (let ((text (format nil "abc~%abc~%a~%abc~%")))
    (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l v j j j t i X C-g") text))
    (is string= (format nil "abXc~%abXc~%aX~%abXc~%") (every-line-text '("l v j j j t a X C-g") text))
    (is string= (format nil "Xabc~%Xabc~%Xa~%Xabc~%") (every-line-text '("l v j j j t I X C-g") text))
    (is string= (format nil "abcX~%abcX~%aX~%abcX~%") (every-line-text '("l v j j j t A X C-g") text))
    (is string= (format nil "aXc~%aXc~%aX~%aXc~%") (every-line-text '("l v j j j t c X C-g") text))
    (is string= (format nil "ac~%ac~%a~%ac~%") (every-line-text '("l v j j j t d") text))
    ;; T the same; a visual-line selection at each line's start
    (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l v j j j T i X C-g") text))
    (is string= (format nil "#abc~%#abc~%#a~%#abc~%") (every-line-text '("V j j j t i # C-g") text))
    ;; a deletion just before the cursors, written out of sight too
    (is string= (format nil "Xbc~%Xbc~%X~%Xbc~%") (every-line-text '("l v j j j t i DEL X C-g") text))
    ;; the cursors stay for the next verb, at the column the typing left them
    (is string= (format nil "aXYbc~%aXYbc~%aXY~%aXYbc~%") (every-line-text '("l v j j j t i X C-g" "i Y C-g") text))
    ;; one change for undo, in sight and out of it
    (is string= text (every-line-text '("l v j j j t d" "u") text))
    (is string= text (every-line-text '("l v j j j t i X C-g" "u") text))
    ;; lines ending with a carriage return and a newline
    (let ((crlf (format nil "abc~c~%a~c~%abc~c~%" #\Return #\Return #\Return)))
      (is string= (format nil "abcX~c~%aX~c~%abcX~c~%" #\Return #\Return #\Return)
          (every-line-text '("V j j t A X C-g") crlf :crlf t))
      (is string= (format nil "ac~c~%a~c~%ac~c~%" #\Return #\Return #\Return)
          (every-line-text '("l v j j t d") crlf :crlf t))
      ;; a deletion back over the line end at every cursor: the carriage return and newline one step
      (is string= (format nil "aabbccdd~c~%" #\Return)
          (every-line-text '("j t t I DEL C-g")
                           (format nil "aa~c~%bb~c~%cc~c~%dd~c~%" #\Return #\Return #\Return #\Return)
                           :crlf t :limit 5)))
    ;; what the echo area says; any key the cursors past the limit do not have ends them
    (let ((tuatara-user:*cursors-limit* 2))
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "l v j j j t" :text text :width 150 :height 10)
                                                      "Split: 2 cursors of 4, those out of sight written in the background")))
    (is string= text (every-line-text '("l v j j j t j") text))
    ;; a rectangle whose corner is at a line's start: that line is one of its rows, and gets a cursor
    (is string=
        (format nil "Xabcd~%Xabcd~%Xabcd~%abcd")
        (split-text "l l l m v j j g h t i X C-g" (format nil "abcd~%abcd~%abcd~%abcd")))
    ;; a negative count: moves out of sight as in sight; refused where those out of sight would differ
    (is string= (format nil "Xabc~%Xabc~%Xa~%Xabc~%") (every-line-text '("l l v j j j t C-u - 2 l i X C-g") text))
    (is string= text (every-line-text '("l v j j j t C-u - 1 d") text))
    ;; no more lines than the limit: cursors, as ever
    (is string= (format nil "aXbc~%aXbc~%a~%abc~%") (every-line-text '("l v j t i X C-g") text))
    ;; a count past the limit holds those in sight too, below or above, taking
    ;; in the cursors already made when they stand alone on lines one after another
    (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l C-u 3 t i X C-g") text))
    (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("j j j l C-u 3 T i X C-g") text))
    (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l t C-u 2 t i X C-g") text))
    (is string= (format nil "abc~%aXbc~%aX~%aXbc~%") (every-line-text '("j l C-u 2 t i X C-g") text))
    (let ((tuatara-user:*cursors-limit* 2))
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "l C-u 3 t" :text text :width 150 :height 10)
                                                      "Split: 2 cursors of 4, those out of sight written in the background"))
      ;; more than there are lines, and cursors that are selections, are refused
      (true (search "Only 3 lines below" (split-echo "C-u 5 t" text)))
      (true (search "No line above" (split-echo "C-u 5 T" text)))
      (true (search "4 cursors would pass *cursors-limit* (2)" (split-echo "l t m w C-u 2 t" text))))
    ;; with no limit, no more than the memory has room for
    (let ((tuatara-user:*cursors-limit* nil)
          (tuatara.defaults::*split-budget* (* 2 tuatara.defaults::+split-place-octets+)))
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "l v j j j t" :text text :width 150 :height 10)
                                                      "Split: 2 cursors of 4"))
      (true (tuatara.frontend.fake:fake-frame-showing (run-keys "l C-u 3 t" :text text :width 150 :height 10)
                                                      "Split: 2 cursors of 4")))
    ;; asked, not held in sight only: y makes every cursor
    (let ((tuatara-user:*split-limit-ask* t))
      (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l v j j j t y i X C-g") text))
      (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l v j j j t n i X C-g") text))
      (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l C-u 3 t y i X C-g") text))
      (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text '("l C-u 3 t n i X C-g") text)))))

(define-modal-test (split split-thorough)
  ;; s misses a match that needs text more than 4 KB past where the scan looks;
  ;; split-selection-thorough holds it, and writes there
  (let* ((filler (with-output-to-string (o) (dotimes (i 3000) (format o "y~%"))))
         (block (with-output-to-string (o) (dotimes (i 6000) (format o "x~%"))))
         (text (concatenate 'string filler "BEGIN" (string #\Newline) block "END" (string #\Newline)))
         (pattern (key-string "BEGIN[\\s\\S]*?END")))
    (true (search "Nothing matched" (split-echo (format nil "% s ~a RET" pattern) text)))
    ;; and says that it may have
    (dolist (threshold '(33554432 0))
      (let ((tuatara.defaults::*rewrite-threshold* threshold))
        (dolist (verb '("split-selection" "jump-to-match"))
          (unless (and (zerop threshold) (string= verb "jump-to-match"))
            (true (search "a long match may be missed: split-selection-thorough finds it"
                          (session-message
                           (nth-value 1 (run-keys-in-turns (list (format nil "% M-x ~a RET ~a RET"
                                                                         (key-string verb) pattern)
                                                                 "")
                                                           :text text))))
                  "~a, threshold ~d" verb threshold)))))
    (multiple-value-bind (f editor)
        (run-keys (format nil "% M-x ~a RET ~a RET c Z C-g" (key-string "split-selection-thorough") pattern)
                  :text text
                  :width 80
                  :height 10)
      (true (tuatara.frontend.fake:fake-frame-showing f "Thorough regex split on: "))
      (is string= (format nil "~aZ~%" filler) (session-text editor))))
  ;; how many matches the regexp has in what is split, before the prompt, as it is typed
  (dolist (case '(("% f o" "6      Regex jump to: o")
                  ("s o" "4      Regex split on: o")
                  ("f o" "4      Regex jump to: o")
                  ("% s o" "6      Regex split on: o")))
    (multiple-value-bind (f editor)
        (run-keys (list (first case) (lambda () (sleep 0.2)) :tick "C-g") :text (format nil "foo foo~%foo") :width 80)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f (second case)) "~a" (first case)))))

(define-modal-test (split cursor-typing-in-sight)
  ;; typing at cursors writes each key where it can be seen, the cursors out
  ;; of sight once the typing ends: one change for undo all the same
  (let ((tuatara.defaults::*split-sight-octets* 16)
        (tuatara-user:*cursors-limit* 1000)
        (text (format nil "~{foo ~d~%~}" (loop for i below 300 collect i))))
    (flet ((lines (editor) (uiop:split-string (session-text editor) :separator '(#\Newline))))
      (multiple-value-bind (f editor) (run-keys "V g e t i X Y" :text text :width 80 :height 10)
        (is string= "XYfoo 299" (nth 299 (lines editor)))
        (is string= "foo 0" (first (lines editor)))
        (true (tuatara.frontend.fake:fake-frame-showing f "those out of sight as you finish")))
      (let ((editor (nth-value 1 (run-keys "V g e t i X Y C-g" :text text :width 80 :height 10))))
        (true (every (lambda (line) (or (string= line "") (string= "XYfoo" line :end2 5))) (lines editor))))
      (is string= text (session-text (nth-value 1 (run-keys "V g e t i X Y C-g u" :text text :width 80 :height 10)))))))

(define-modal-test (split changing-case)
  ;; M-u M-l M-c change the case of words, moving over them
  (multiple-value-bind (f editor) (run-keys "M-u" :text "hello world")
    (declare (ignore f))
    (is string= "HELLO world" (session-text editor))
    (is = 5 (session-point editor)))
  (is string= "HELLO WORLD" (split-text "C-u 2 M-u" "hello world"))
  (is string= "hello World" (split-text "w M-c" "hello WORLD"))
  ;; a word stops at an apostrophe
  (is string= "Don'T stop" (split-text "M-c" "DON'T stop"))
  ;; a negative count changes the words before point, which stays
  (multiple-value-bind (f editor) (run-keys "w w C-u - 1 M-u" :text "hello world")
    (declare (ignore f))
    (is string= "hello WORLD" (session-text editor))
    (is = 11 (session-point editor)))
  ;; the region
  (is string= "HElLO" (split-text "v l l C-x C-u" "helLO"))
  (is string= "hello" (split-text "% C-x C-l" "HELLO")))

(define-modal-test (split tutor)
  ;; every command the tutor names is a command
  (let ((names (cl-ppcre:all-matches-as-strings "\\\\\\[[a-z-]+\\]" tuatara.defaults::*tuatara-tutor-text*)))
    (true (plusp (length names)))
    (dolist (name (remove-duplicates names :test #'string=))
      (true (tuatara.command:find-command (subseq name 2 (1- (length name)))) "No command ~a" name)))
  (multiple-value-bind (f editor) (run-keys "M-x t u a t a r a - t u t o r RET" :text "" :width 100 :height 40)
    (let* ((b (session-buffer editor))
           (text (session-text editor)))
      (is string= "*Tutor*" (tuatara.buffer:buffer-name b))
      (is = 0 (search "Tuatara tutor" text))
      ;; the keys are the ones you have
      (true (search "h left    j down    k up    l right" text))
      (true (search "d   delete the character" text))
      (true (search "SPC i & asks for two keys" text))
      ;; nothing left to substitute, and nothing to undo or save
      (false (search "\\[" text))
      (false (search "\\`" text))
      (false (tuatara.buffer:buffer-modified-p b))
      (is eq nil (tuatara.buffer:buffer-undo-stack b))
      ;; keys, states and arrows in faces of their own
      (true (some (lambda (spans) (find :tutor-key spans :key #'third)) (tuatara.frontend.fake:fake-spans f)))
      (true (some (lambda (spans) (find :tutor-state spans :key #'third)) (tuatara.frontend.fake:fake-spans f)))))
  ;; coming back finds it as it was left
  (multiple-value-bind (f editor) (run-keys "M-x t u a t a r a - t u t o r RET d C-x b RET M-x t u a t a r a - t u t o r RET"
                                            :text "" :width 100 :height 40)
    (declare (ignore f))
    (is = 0 (search "uatara tutor" (session-text editor)))))

(define-modal-test (split tutor-exercises)
  ;; M over a rectangle lets it go and marks the word at point
  (is string= "four" (selection-after "m v j l M" (format nil "one two three~%four five six")))
  ;; % in a mark run selects the whole text, and the run goes on
  (multiple-value-bind (f editor) (run-keys "M %" :text "one two")
    (declare (ignore f))
    (is eq tuatara.defaults::*mark-run-keymap* (tuatara.command:editor-transient-map editor)))
  ;; a run adopts a v selection, and w grows it to the end of its word
  (is string= "beta" (selection-after "w l v l l l M w" "alpha beta gamma delta"))
  ;; at the cursors a delimiter wraps each selection, and again takes it off
  (let ((flowers (format nil "rose~%iris~%lily")))
    (is string= (format nil "\"rose\"~%\"iris\"~%\"lily\"") (split-text "t t m w \"" flowers))
    (is string= flowers (split-text "t t m w \" \"" flowers)))
  ;; lesson 9: a suffix on every row from a block of no width at the line's end
  (is string= (format nil "aaaaa ;~%bbbbb ;~%ccccc ;")
      (split-text "g l m v j j c SPC ; C-g C-g" (format nil "aaaaa~%bbbbb~%ccccc")))
  ;; lesson 16: M at the cursors, then c
  (is string= (format nil "fresh apple~%fresh pear~%fresh plum")
      (split-text "t t M w c f r e s h C-g C-g" (format nil "old red apple~%old green pear~%old blue plum"))))

(define-modal-test (split tutor-commands-have-normal-keys)
  ;; every command the tutor names by \[command] has a key where NORMAL state looks for one, which is what it shows
  ;; (list-digraphs and tuatara-tutor are named by M-x on purpose)
  (let ((names (remove-duplicates
                (cl-ppcre:all-matches-as-strings "\\\\\\[[a-z-]+\\]" tuatara.defaults::*tuatara-tutor-text*)
                :test #'string=))
        (keymaps (tuatara.command::key-keymaps tuatara.defaults:*tuatara-normal-keymap*))
        (unbound '()))
    (dolist (name names)
      (let ((command (tuatara.command:command-symbol (subseq name 2 (1- (length name))))))
        (unless (or (member (symbol-name command) '("LIST-DIGRAPHS" "TUATARA-TUTOR") :test #'string=)
                    (tuatara.command:command-key command keymaps))
          (push name unbound))))
    (is equal '() (sort unbound #'string<))))

(define-modal-test (split tutor-lessons-do-what-they-say)
  ;; the cursor exercise of Lesson 16, its lines and its echo messages taken from the tutor: f drops the cursor of
  ;; the line without the character, R brings it back
  (let* ((tutor (tuatara.defaults::tutor-text))
         (start (search "----> apple pie" tutor :from-end t))
         (lines (and start (format nil "~{~a~%~}"
                                   (mapcar (lambda (line) (cl-ppcre:regex-replace "^\\s*----> " line ""))
                                           (subseq (cl-ppcre:split "\\n" tutor :start start) 0 3)))))
         (dropped "2 of 3 cursors moved, 1 without a match dropped"))
    (true start "the exercise is in the tutor")
    (true (search dropped (cl-ppcre:regex-replace-all "\\s+" tutor " ")))
    (true (search dropped (split-echo "t t f p RET" lines)))
    (true (search "3 cursors back" (split-echo "t t f p RET R" lines)))
    (is string= (format nil "*apple pie~%*plum tart~%*cherry cake~%") (split-text "t t f p RET R I * C-g C-g" lines)))
  ;; the statements the review found wrong are gone
  (let ((tutor (tuatara.defaults::tutor-text)))
    (false (search "fails at one cursor is undone" tutor))
    (false (search "donkey" tutor))
    (true (search "selects three words and deletes them" tutor)))
  ;; Lesson 17: \[repeat] does the last change again, \[undo] and \[redo] take it back and put it back
  (is string= "def" (split-text "d . ." "abcdef"))
  (is string= "cdef" (split-text "d . . u" "abcdef"))
  (is string= "def" (split-text "d . . u U" "abcdef"))
  ;; Lesson 18: from the comma to the end of the line
  (is string= "keep this part" (split-text "f , RET D" "keep this part, and lose the rest"))
  ;; Lesson 19: to the first line and back
  (is = 0 (session-point (nth-value 1 (run-keys ": 1 RET" :text (format nil "one~%two~%three~%")
                                                           :width 60 :height 10))))
  (is = 8 (session-point (nth-value 1 (run-keys "j j : 1 RET S" :text (format nil "one~%two~%three~%")
                                                                 :width 60 :height 10))))
  ;; Lesson 20: a count answers the column
  (is string= (format nil "   Short lines that were~%   broken by hand and want to~%   be one paragraph again.~%")
      (split-text "C-u 3 0 g Q"
                  (format nil "   Short lines~%   that were~%   broken by hand~%   and want to be~%   one paragraph again.~%"))))

(define-modal-test (split opening-lines)
  ;; o with a count: the cursor on the first new line, the rest blank below it
  (multiple-value-bind (f editor) (run-keys "C-u 3 o x C-g" :text (format nil "a~%b"))
    (declare (ignore f))
    (is string= (format nil "a~%x~%~%~%b") (session-text editor)))
  ;; O with a count: the blanks above, the cursor beside the line it came from
  (is string= (format nil "a~%~%~%x~%b") (split-text "j C-u 3 O x C-g" (format nil "a~%b")))
  ;; one undo takes them all back
  (is string= (format nil "a~%b") (split-text "C-u 3 o C-g u" (format nil "a~%b"))))

(define-modal-test (split cursors-past-the-limit-move-alike)
  ;; % t on more lines than there may be cursors, then motions that move every cursor alike:
  ;; those out of sight follow, a shorter line done at its end
  (let ((text (format nil "abcd~%abcd~%ab~%abcd~%abcd~%")))
    (is string= (format nil "aXbcd~%aXbcd~%aXb~%aXbcd~%aXbcd~%") (every-line-text '("% t l i X C-g") text))
    (is string= (format nil "abXcd~%abXcd~%abX~%abXcd~%abXcd~%") (every-line-text '("% t l l l h i X C-g") text))
    (is string= (format nil "abcdX~%abcdX~%abX~%abcdX~%abcdX~%") (every-line-text '("% t g l i X C-g") text))
    (is string= (format nil "Xabcd~%Xabcd~%Xab~%Xabcd~%Xabcd~%") (every-line-text '("% t l l g h i X C-g") text))
    ;; a count
    (is string= (format nil "abXcd~%abXcd~%abX~%abXcd~%abXcd~%") (every-line-text '("% t C-u 2 l i X C-g") text))
    ;; a motion that would take each its own way is refused, the cursors kept, all of them
    (is string= (format nil "Yabcd~%Yabcd~%Yab~%Yabcd~%Yabcd~%") (every-line-text '("% t w i Y C-g") text))
    (let ((tuatara-user:*cursors-limit* 2))
      (let ((f (run-keys (format nil "% t w") :text text :width 150 :height 10)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Cursors past the limit move only alike"))))))

(define-modal-test (split count-before-f-at-cursors)
  ;; a count before f takes each cursor to that match on its line, going round it; one with none is dropped
  (is string= (format nil "a1 a2 Qa3 a4~%b a b Qa b a~%no~%Qa x a~%")
      (split-text "t t t C-u 2 f a RET i Q C-g" (format nil "a1 a2 a3 a4~%b a b a b a~%no~%a x a~%"))))

(define-modal-test (split once-command-reads-the-real-cursors-selection)
  ;; a command run once at the cursors that reads the selection takes the real cursor's
  (multiple-value-bind (f editor)
      (run-keys (format nil "t V M-x ~a RET" (key-string "narrow-to-region"))
                :text (format nil "(+ 1 2)~%(+ 3 4)~%(+ 5 6)~%") :width 60 :height 10)
    (false (tuatara.frontend.fake:fake-frame-showing f "No selection"))
    (true (tuatara.buffer:buffer-narrowing (session-buffer editor)))))

(define-modal-test (split yank-at-cursors-gives-each-its-part)
  ;; C-y after a kill at the cursors gives each cursor its own part back, as p does, and so while typing
  (let ((text (format nil "aa bb~%cc dd~%ee ff~%")))
    (is string= text (split-text "t t m w C-w C-y" text))
    (is string= text (split-text "t t m w C-w i C-y C-g" text))))

(define-modal-test (split past-limit-command-named-as-by-its-key)
  ;; a command named at M-x with cursors past their limit is answered as its key is: refused, the cursors
  ;; kept, all of them
  (let ((text (format nil "abc~%abc~%a~%abc~%"))
        (named (format nil "M-x ~a RET" (key-string "upcase-word"))))
    (is string= (format nil "aXbc~%aXbc~%aX~%aXbc~%") (every-line-text (list "l C-u 3 t" named "i X C-g") text))
    (let ((tuatara-user:*cursors-limit* 2))
      (let ((f (run-keys (list "l C-u 3 t" named) :text text :width 150 :height 10)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Cursors past the limit move only alike"))))))

(define-test (split neighbours-sharing-a-delimiter-unwrapped)
  ;; one delimiter between two stretches closes the first and opens the second: it is taken off once
  (let ((b (tuatara.buffer:make-buffer "*shared delimiter*" :text "|a|b|")))
    (unwind-protect
         (multiple-value-bind (positions off) (tuatara.defaults::wrap-spans b '((1 2) (3 4)) #\| #\|)
           (true off)
           (is string= "ab" (tuatara.buffer:buffer-string b))
           (is equalp #(0 1 1 2) positions))
      (tuatara.buffer:kill-buffer b))))

(define-test (split past-limit-lookup-makes-nothing)
  ;; asking whether a command named is answered as by its key, as every key asks, makes no garbage
  (dolist (command '(forward-char upcase-word cursors-undo))
    (tuatara.defaults::past-limit-named-p command)
    (is = 0 (let ((before (bytes-consed)))
              (dotimes (i 1000) (tuatara.defaults::past-limit-named-p command))
              (- (bytes-consed) before))
        "~a" command)))

(define-test (split run-at-cursors-refuses-paragraphs-where-bound)
  ;; a paragraph key moved elsewhere is refused in a mark run at the cursors where it is now
  (let* ((normal tuatara.defaults::*tuatara-normal-keymap*)
         (keys (tuatara.frontend:parse-key-sequence "m q"))
         (old (tuatara.command:lookup-key normal keys :parents nil)))
    (tuatara.command:define-key normal "m q" 'tuatara.defaults::select-paragraph)
    (unwind-protect
         (progn (tuatara.defaults::make-cursor-keymaps)
                (is eq 'tuatara.defaults::cursors-run-refuse
                    (tuatara.command:lookup-key tuatara.defaults::*cursor-run-keymap* keys :parents nil)))
      (tuatara.command:define-key normal "m q" old)
      (tuatara.defaults::make-cursor-keymaps))))

(define-test (split delimiter-keys-where-free)
  (flet ((bound (keymap char) (tuatara.command:lookup-key keymap (list (list char)))))
    (let ((tuatara-user:*pair-delimiters* '((#\( . #\)) (#\< . #\>) (#\" . #\")))
          (keymap (tuatara.command:make-keymap :name "delimiters")))
      (tuatara.command:define-key keymap (list (list #\<)) 'ignore)
      (tuatara.defaults::bind-free-delimiter-keys keymap 'wrap-it)
      (is eq 'wrap-it (bound keymap #\())
      (is eq 'wrap-it (bound keymap #\)))
      (is eq 'wrap-it (bound keymap #\"))
      (is eq 'wrap-it (bound keymap #\>))
      (is eq 'ignore (bound keymap #\<)))))

(define-modal-test (split cursors-below-and-above-alike)
  (flet ((typed (keys) (session-text (nth-value 1 (run-keys keys :text (format nil "a~%b~%c~%d~%e"))))))
    (is string= (format nil "a~%Xb~%Xc~%Xd~%e") (typed "j j t T i X C-g"))
    (is string= (format nil "a~%b~%Xc~%Xd~%Xe") (typed "j j C-u 2 t i X C-g"))
    (is string= (format nil "Xa~%Xb~%Xc~%d~%e") (typed "j j C-u 2 T i X C-g"))
    ;; a negative count goes the other way
    (is string= (format nil "a~%Xb~%Xc~%d~%e") (typed "j j C-u - 1 t i X C-g"))
    (is string= (format nil "a~%b~%Xc~%Xd~%e") (typed "j j C-u - 1 T i X C-g"))
    ;; more added below the last and above the first
    (is string= (format nil "Xa~%Xb~%Xc~%Xd~%Xe") (typed "j j t t T T i X C-g"))))

(define-modal-test (split cursor-typing-said-where)
  ;; as the cursors end, the echo row says where the text went
  (let ((three (format nil "abc~%abc~%abc")))
    (flet ((said (keys) (string-trim " " (split-echo keys three))))
      (is string= "Split: typed before 3 cursors" (said "l t t i X C-g C-g"))
      (is string= "Split: typed after 3 cursors" (said "l t t a X C-g C-g"))
      (is string= "Split: typed at the line starts of 3 cursors" (said "l t t I X C-g C-g"))
      (is string= "Split: typed at the line ends of 3 cursors" (said "l t t A X C-g C-g"))
      (is string= "Split: typed on new lines below 3 cursors" (said "t t o X C-g C-g"))
      (is string= "Split: typed on new lines above 3 cursors" (said "t t O X C-g C-g")))))

(define-test (split no-line-below-is-a-refusal)
  ;; the words for "no line below" are a refusal, told whole while a secret is at hand
  (let ((b (tuatara.buffer:make-buffer "spots-refusal" :text "only")))
    (unwind-protect
         (let ((condition (handler-case (tuatara.defaults::cursor-spots b 0 0 2 nil)
                            (error (e) e))))
           (true (typep condition 'tuatara.runtime:refusal) "~a" condition))
      (tuatara.buffer:kill-buffer b))))

(define-test (split keymaps-made-again-only-after-a-binding)
  ;; starting cursors makes their keys again only once a key was bound since
  (tuatara.defaults::build-cursor-keymaps)
  (let ((generation tuatara.command::*keymaps-generation*)
        (cursors tuatara.defaults::*cursor-keymap*))
    (tuatara.defaults::build-cursor-keymaps)
    (is = generation tuatara.command::*keymaps-generation*)
    (is eq cursors tuatara.defaults::*cursor-keymap*)
    (tuatara.command:define-key (tuatara.command:make-keymap) "x" 'ignore)
    (tuatara.defaults::build-cursor-keymaps)
    (isnt eq cursors tuatara.defaults::*cursor-keymap*)))

(define-modal-test (split reminder-made-once-while-it-stands)
  ;; the split's reminder is worked out again only when what it says changes, not after every command
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10))
        (result nil))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text (format nil "ab~%ab~%ab~%"))
    (tuatara.frontend.fake:fake-queue-keys f "% s a RET")
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (let* ((split tuatara.defaults::*split*)
                (first (tuatara.defaults::split-hint split))
                (before (bytes-consed)))
           (dotimes (i 10) (tuatara.defaults::split-hint split))
           (setf result (list first (- (bytes-consed) before) (tuatara.defaults::split-hint split))))))
    (tuatara.frontend.fake:fake-queue-keys f "C-g")
    (without-grammar-questions
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                    :buffer (tuatara.buffer:find-buffer "*scratch*")))
    (destructuring-bind (first consed again) result
      (true (search "Split: 3 cursors selecting;" first))
      (is eq first again)
      (true (< consed 2000) "~:d octets for ten reminders" consed))))

(defun settling-garbage (n)
  "The octets one settling of N cursors, one a line, makes once they stand."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10))
        (tuatara-user:*cursors-limit* nil)
        (result nil))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text (tuatara.defaults::repeated-text (format nil "ab~%") (1+ n)))
    (tuatara.frontend.fake:fake-queue-keys f (format nil "C-u ~{~a~^ ~} t" (coerce (princ-to-string (1- n)) 'list)))
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (let ((split tuatara.defaults::*split*))
           (tuatara.defaults::settle-cursors split)
           (let ((before (bytes-consed)))
             (tuatara.defaults::settle-cursors split)
             (setf result (list (- (bytes-consed) before) (length (tuatara.defaults::split-places split))))))))
    (tuatara.frontend.fake:fake-queue-keys f "C-g")
    (without-grammar-questions
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                    :buffer (tuatara.buffer:find-buffer "*scratch*")))
    (values-list result)))

(define-modal-test (split cursors-settled-without-garbage)
  ;; settling cursors that keep their order and lines makes nothing anew, at a hundred cursors or at thousands
  (multiple-value-bind (small small-count) (settling-garbage 100)
    (multiple-value-bind (large large-count) (settling-garbage 5000)
      (is = 100 small-count)
      (is = 5000 large-count)
      (true (< (- large small) 20000) "~:d octets at 100 cursors, ~:d at 5,000" small large))))

(defun frame-garbage-at-cursors (lines)
  "The octets one frame's look at the cursors makes, for ten cursors that select nothing on each of LINES
lines in sight: a list of those SPLIT-HIGHLIGHTS makes, those SPLIT-CURSOR-POSITIONS makes, each the least of
three, and how many cursors stand."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height (+ lines 10)))
        (result nil))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text (format nil "~v@{~a~%~:*~}" lines "a a a a a a a a a a"))
    (tuatara.frontend.fake:fake-queue-keys f "% s a RET C-g")
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (let* ((editor tuatara.command:*editor*)
                (window (tuatara.command:current-window))
                (rows (tuatara.display:window-rows window)))
           (flet ((least (function)
                    (loop repeat 3
                          minimize (let ((before (bytes-consed)))
                                     (funcall function editor window rows)
                                     (- (bytes-consed) before)))))
             (setf result (list (least #'tuatara.defaults::split-highlights)
                                (least #'tuatara.defaults::split-cursor-positions)
                                (length (tuatara.defaults::split-places tuatara.defaults::*split*))))))))
    (tuatara.frontend.fake:fake-queue-keys f "C-g")
    (without-grammar-questions
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                    :buffer (tuatara.buffer:find-buffer "*scratch*")))
    result))

(define-modal-test (split frame-makes-little-for-each-cursor)
  ;; a frame looks at the cursors in sight without a list of their places: nothing is made for a cursor that
  ;; selects nothing where selections are lit, and one cons where the cursors are drawn
  (destructuring-bind (lit-few drawn-few few) (frame-garbage-at-cursors 20)
    (destructuring-bind (lit-many drawn-many many) (frame-garbage-at-cursors 80)
      (is = 200 few)
      (is = 800 many)
      (true (< (/ (- lit-many lit-few) 600) 8) "~:d octets lit at 200 cursors, ~:d at 800" lit-few lit-many)
      (true (< (/ (- drawn-many drawn-few) 600) 24)
            "~:d octets drawn at 200 cursors, ~:d at 800" drawn-few drawn-many))))

(define-modal-test (split cursors-held-to-what-is-done-at-once)
  ;; what the cursors' selections hold together is read for the kill ring only up to what is done at once on
  ;; the editor's thread; more is refused, nothing changed
  (let ((three (format nil "abc~%abc~%abc"))
        (tuatara.defaults::*rewrite-threshold* 4))
    (multiple-value-bind (f editor) (run-keys "t t v l l d" :text three :width 100 :height 10)
      (is string= three (session-text editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Deleting at every cursor works on at most")))
    (multiple-value-bind (f editor) (run-keys "t t v l l y" :text three :width 100 :height 10)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Copying at every cursor works on at most")))))

(define-test (split cursors-selecting-looked-over-once)
  ;; whether any cursor selects is looked over again only once one's selection comes or goes, not at each key
  (let* ((buffer (tuatara.buffer:make-buffer "cursors-selecting"
                                             :text (format nil "~{~a~%~}" (make-list 50 :initial-element "abc"))))
         (split (tuatara.defaults::make-split buffer 0))
         (places (coerce (loop for line below 50
                               for at = (tuatara.buffer:buffer-goto-line buffer line)
                               collect (let ((place (tuatara.defaults::%make-place
                                                     (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer) at)
                                                     (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer) at))))
                                         place))
                         'simple-vector))
         (looked 0))
    (setf (tuatara.defaults::split-places split) places)
    (sb-int:encapsulate 'tuatara.defaults::cursor-selecting-p 'counted
                        (lambda (function &rest arguments) (incf looked) (apply function arguments)))
    (unwind-protect
         (progn
           (false (tuatara.defaults::cursors-selecting-p split))
           (setf looked 0)
           (false (tuatara.defaults::cursors-selecting-p split))
           (is = 0 looked)
           (tuatara.defaults::set-cursor buffer (aref places 3) 1 0 nil nil)
           (true (tuatara.defaults::cursors-selecting-p split)))
      (sb-int:unencapsulate 'tuatara.defaults::cursor-selecting-p 'counted)
      (tuatara.buffer:kill-buffer buffer))))

(define-modal-test (split paste-count-zero)
  ;; a count of 0 pastes one copy at each cursor, as at one cursor: the selections are not
  ;; simply deleted
  (let ((four (format nil "aaa~%bbb~%ccc~%ddd~%")))
    (is string= four (split-text "t t V y V C-u 0 p" four))))

(define-modal-test (split slow-pattern-in-background)
  ;; a pattern slow on the text, one call of it taking longer than a key may wait, has its
  ;; search carried on in the background, the editor answering keys meanwhile
  (let ((started nil))
    (sb-int:encapsulate 'tuatara.defaults::start-split-search 'seen
                        (lambda (function &rest arguments) (setf started t) (apply function arguments)))
    (unwind-protect
         (split-text (format nil "s ~a RET" (key-string "a*[^a\\n]"))
                     (format nil "~a~%" (make-string 8000 :initial-element #\a)))
      (sb-int:unencapsulate 'tuatara.defaults::start-split-search 'seen))
    (true started)))

(defun session-lines (editor)
  "The lines of the text of EDITOR's session."
  (uiop:split-string (session-text editor) :separator '(#\Newline)))

(define-modal-test (split pending-places-judged-each-alone)
  ;; as the typing ends, each cursor out of sight is judged alone: a deletion beside the others
  ;; takes as many characters there, whatever they are
  (let ((tuatara.defaults::*split-sight-octets* 16)
        (text (format nil "~{afoo ~d~%~}bfoo~%~{afoo ~d~%~}"
                      (loop for i below 300 collect i) (loop for i from 300 below 600 collect i))))
    (multiple-value-bind (f editor)
        (run-keys-in-turns '("% s f o o RET" "i DEL X C-g") :text text :width 100 :height 10)
      (declare (ignore f))
      (let ((lines (session-lines editor)))
        (is string= "Xfoo 0" (first lines))
        (is string= "Xfoo 299" (nth 299 lines))
        (is string= "Xfoo" (nth 300 lines))
        (is string= "Xfoo 599" (nth 600 lines)))))
  ;; cursors too: the one on the first line has no line end before it to delete
  (let ((tuatara.defaults::*split-sight-octets* 16)
        (tuatara-user:*cursors-limit* 1000)
        (text (format nil "~{foo ~d~%~}" (loop for i below 300 collect i))))
    ;; every line joined to the one before it, the last line's end left
    (is = 1 (count #\Newline (session-text (nth-value 1 (run-keys "V g e t i DEL C-g"
                                                                     :text text :width 100 :height 10)))))))

(define-modal-test (split edge-deletion-reaching-the-place-before)
  ;; a deletion before the place typed at that reaches the place before it ends the split, as one
  ;; at another place does: the later place is not typed at as if the two were still apart
  (let ((text (format nil "z~%ab~%ab~%ab")))
    (is string= (format nil "z~%ab~%abXab") (split-text "j j j T m w i DEL X C-g" text))
    (true (message-says (split-run "j j j T m w i DEL" text)
                          "Split ended: an edit beside a place could not be made at every place"))
    ;; the place typed at the earlier one, as before
    (true (message-says (split-run "j j t m w i DEL" text)
                          "Split ended: an edit beside a place could not be made at every place"))))

(define-modal-test (split cursors-kept-to-the-part-shown)
  ;; in a narrowed buffer t and T find no line outside the part shown
  (let ((text (format nil "a~%b~%c~%d")))
    (true (search "No line below" (split-echo "V j C-x x n j t" text)))
    (is string= (format nil "a~%bX~%c~%d") (split-text "V j C-x x n j t i X C-g" text))
    (true (search "No line above" (split-echo "j j V j C-x x n g g T" text)))
    (true (search "Only 1 line below" (split-echo "V j C-x x n g g C-u 2 t" text)))
    ;; the lines inside it take cursors as ever
    (is string= (format nil "Xa~%Xb~%c~%d") (split-text "V j C-x x n g g t i X C-g" text))
    ;; a count past the limit counts the lines of the part shown only
    (let ((tuatara-user:*cursors-limit* 1))
      (true (search "Only 1 line below" (split-echo "V j C-x x n g g C-u 3 t" text))))
    ;; a buffer narrowed while cursors stand: no verb acts at a cursor outside
    (dolist (keys '("i" "A" "c" "o" "d"))
      (multiple-value-bind (f editor)
          (run-keys (list "t t"
                          (lambda () (tuatara.buffer:narrow-buffer (tuatara.command:current-buffer) 0 3))
                          keys)
                    :text text :width 100 :height 10)
        (true (tuatara.frontend.fake:fake-frame-showing f "Some cursors are outside the part of *scratch* shown")
              "~a refused" keys)
        (is string= text (session-text editor) "~a changed nothing" keys)))))

(define-modal-test (split search-ending-leaves-what-was-made-meanwhile)
  ;; a selection, a rectangle or cursors made while f searches in the background stay as the
  ;; search ends: its matches are not held over them
  (let ((text (format nil "foo bar~%foo baz~%foo~%"))
        (tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
    (dolist (keys '("v l" "m v j" "t"))
      (multiple-value-bind (f editor) (background-split (list (format nil "% s f o o RET ~a" keys) "") text)
        (true (tuatara.frontend.fake:fake-frame-showing f "Not held: *scratch* was busy when s finished searching it")
              "~a kept" keys)
        (false (tuatara.frontend.fake:fake-frame-showing f "Split: 3 cursors selecting") "~a kept" keys)
        (is string= text (session-text editor))))
    ;; the selection is still there to act on
    (is string= (format nil "oo bar~%foo baz~%foo~%")
        (session-text (nth-value 1 (background-split '("% s f o o RET v l" "d") text))))))

(define-modal-test (split keys-go-with-the-cursors-past-the-limit)
  ;; ending cursors past their limit takes their keys down with them: the keys after are NORMAL
  ;; state's again, not refused as the cursors' own
  (let ((text (format nil "abc~%abc~%a~%abc~%")))
    (is = 1 (count #\X (every-line-text '("l v j j j t C-g i X C-g") text)))
    (multiple-value-bind (f editor)
        (let ((tuatara-user:*cursors-limit* 2)) (run-keys "l v j j j t C-g h" :text text :width 150 :height 10))
      (false (tuatara.frontend.fake:fake-frame-showing f "Cursors past the limit move only alike"))
      (false (tuatara.command:editor-transient-map editor)))
    ;; and after c on a rectangle taller than its limit
    (let ((tuatara-user:*cursors-limit* 2))
      (multiple-value-bind (f editor)
          (run-keys-in-turns '("m v j j j c Q C-g" "C-g i X C-g" "") :text text :width 150 :height 10)
        (declare (ignore f))
        (is = 1 (count #\X (session-text editor)))
        (false (tuatara.command:editor-transient-map editor))))))

(define-modal-test (split undo-while-typing-reaches-every-place)
  ;; an undo while typing at places, some out of sight, takes the typing back at every one, not
  ;; only at those in sight with the others then written; a redo makes it again at them all
  (let ((tuatara.defaults::*split-sight-octets* 16)
        (tuatara-user:*cursors-limit* 1000)
        (text (format nil "~{foo ~d~%~}" (loop for i below 300 collect i))))
    (flet ((typed-p (editor)
             (every (lambda (line) (or (string= line "") (string= "XYfoo" line :end2 5))) (session-lines editor))))
      (is string= text (session-text (nth-value 1 (run-keys "V g e t i X Y C-x u" :text text :width 80 :height 10))))
      (true (typed-p (nth-value 1 (run-keys "V g e t i X Y C-x u C-g U" :text text :width 80 :height 10))))
      (multiple-value-bind (f editor)
          (run-keys-in-turns '("% s f o o RET" "i X Y C-x u") :text text :width 80 :height 10)
        (is string= text (session-text editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Split ended: what was typed at its places is one change")))
      (true (typed-p (nth-value 1 (run-keys-in-turns '("% s f o o RET" "i X Y C-x u C-g U")
                                                     :text text :width 80 :height 10)))))))

(define-modal-test (split line-selected-cursors-followed-through-an-edit)
  ;; C at cursors that select their lines: each cursor stays at the character it was at, not as
  ;; many octets into a line the comment sign has moved along
  (flet ((commented (text)
           (session-text (nth-value 1 (run-keys-in-turns '("l l t V C i X C-g") :text text :width 60 :height 10
                                                                                :mode 'tuatara.defaults::lisp-mode)))))
    (is string= (format nil ";; ééXé~%;; ééXé") (commented (format nil "ééé~%ééé")))
    (is string= (format nil ";; abXc~%;; abXc") (commented (format nil "abc~%abc")))))

(define-modal-test (split cursors-count-characters-as-read)
  ;; d, c with a count and a at the cursors take a letter with its accent as one character, as
  ;; they do at one cursor
  (let ((text (format nil "e~cx~%e~cx~%" (code-char #x301) (code-char #x301))))
    (is string= (format nil "x~%x~%") (split-text "t d" text))
    (is string= (format nil "Zx~%Zx~%") (split-text "t c Z C-g" text))
    (is string= (format nil "e~cZx~%e~cZx~%" (code-char #x301) (code-char #x301)) (split-text "t a Z C-g" text))
    (is string= (split-text "d" text) (format nil "x~%e~cx~%" (code-char #x301)))
    ;; and on the lines out of sight past the limit
    (let ((wide (format nil "~{b~a~cy~%~}" (loop repeat 3 collect "e" collect (code-char #x301)))))
      (is string= (format nil "by~%by~%by~%") (every-line-text '("l v j j t d") wide)))))

(define-modal-test (split refused-cursor-begins-nothing)
  ;; t or T with no line that way is refused before a cursor is made: no split of one cursor is
  ;; left standing with the cursors' keys up
  (dolist (keys '("t" "T" "C-u 3 t"))
    (multiple-value-bind (f editor) (run-keys keys :text "only" :width 80 :height 10)
      (true (tuatara.frontend.fake:fake-frame-showing f "No line"))
      (false (tuatara.command:editor-transient-map editor) "~a left the cursors' keys up" keys))))

(define-modal-test (split lines-opened-at-every-cursor-or-none)
  ;; o that cannot open a line at one cursor takes back the lines opened at the others and
  ;; leaves the cursors where they were, as a command run at every cursor does
  (let ((text (format nil "a~%b~%c")) (calls 0))
    (unwind-protect
         (multiple-value-bind (f editor)
             (run-keys (list "t t"
                             (lambda ()
                               (sb-int:encapsulate 'tuatara.defaults::newline 'failing
                                                   (lambda (function &rest arguments)
                                                     (when (= (incf calls) 2)
                                                       (tuatara.defaults::refuse "No line opened here"))
                                                     (apply function arguments))))
                             "o"
                             (lambda () (sb-int:unencapsulate 'tuatara.defaults::newline 'failing))
                             "i X C-g")
                       :text text :width 100 :height 10)
           (is = 2 calls)
           (true (tuatara.frontend.fake:fake-frame-showing f "No line opened here"))
           (is string= (format nil "Xa~%Xb~%Xc") (session-text editor)))
      (sb-int:unencapsulate 'tuatara.defaults::newline 'failing))))

;;; f holds no more matches than there may be cursors

(defun capped-frame (cap turns text &rest keys)
  "The frontend and the editor after TURNS are typed on TEXT with *CURSORS-LIMIT* at CAP, each turn once the
work in the background the one before began is done; KEYS go to RUN-KEYS-IN-TURNS."
  (let ((tuatara-user:*cursors-limit* cap))
    (apply #'run-keys-in-turns (append turns '("")) :text text :width 120 :height 10 keys)))

(defun past-cap-words (cap &optional folds)
  "What f says past CAP matches with something to replace in: both replacements by key and command, and the
key that brings the pattern back; with FOLDS, that folds hide matches."
  (format nil "More than ~:d matches: r r (replace-regexp) or r q (query-replace-regexp), then <up>, replaces them~
~:[~;, in folds too~]"
          cap folds))

(define-modal-test (split f-past-the-cap-holds-nothing)
  ;; one match more than there may be cursors: nothing held, the text and the selection as they were, and
  ;; the words say where to go
  (multiple-value-bind (f editor) (capped-frame 3 '("% s a RET") "a a a a")
    (true (tuatara.frontend.fake:fake-frame-showing f (past-cap-words 3)))
    (false tuatara.defaults::*split*)
    (is string= "a a a a" (session-text editor)))
  (is string= "" (session-text (nth-value 1 (capped-frame 3 '("% s a RET d") "a a a a"))))
  ;; every match of a cursor's selection counts the same
  (true (tuatara.frontend.fake:fake-frame-showing (capped-frame 2 (one-cursor-over-all "s a RET")
                                                                (format nil "a a~%a~%a"))
                                                  "More than 2 matches"))
  ;; and so it is when the search went to the background
  (let ((tuatara.defaults::*rewrite-threshold* 0))
    (multiple-value-bind (f editor) (capped-frame 3 '("% s a RET") "a a a a")
      (true (tuatara.frontend.fake:fake-frame-showing f (past-cap-words 3)))
      (is string= "a a a a" (session-text editor)))))

(define-modal-test (split f-at-the-cap-holds-all)
  ;; exactly as many matches as there may be cursors are all held, at once and from the background
  (is string= "Xa Xa Xa Xa" (session-text (nth-value 1 (capped-frame 4 '("% s a RET i X C-g") "a a a a"))))
  (let ((tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece* 1))
    (is string= (format nil "Xa Xa~%Xa Xa")
        (session-text (nth-value 1 (capped-frame 4 '("% s a RET" "i X C-g") (format nil "a a~%a a")))))))

(define-modal-test (split f-job-stops-past-the-cap)
  ;; a large scope with matches everywhere: the search in the background ends at the match past the cap,
  ;; having read a small part of it
  (let ((text (format nil "~{~a~}" (make-list 200000 :initial-element (format nil "a~%"))))
        (pieces '())
        (tuatara.defaults::*rewrite-threshold* 0))
    (sb-int:encapsulate 'tuatara.defaults::run-piece 'noted
                        (lambda (function job piece)
                          (push (cons piece (tuatara.defaults::rewrite-piece-start piece)) pieces)
                          (funcall function job piece)))
    (unwind-protect
         (true (tuatara.frontend.fake:fake-frame-showing (capped-frame 3 '("% s a RET") text)
                                                         "More than 3 matches"))
      (sb-int:unencapsulate 'tuatara.defaults::run-piece 'noted))
    (let ((read (loop for (piece . start) in pieces sum (- (tuatara.defaults::rewrite-piece-done piece) start))))
      (true (< read 40000) "~:d octets of ~:d read" read (length text)))))

(define-modal-test (split f-cross-line-count-exact)
  ;; matches that each run over a piece's end, the pieces a line each: exactly the cap are held, one more
  ;; are not
  (let ((text (format nil "xa~%b a~%b a~%b"))
        (keys (list (format nil "% s ~a RET" (key-string "a\\nb")) "i X C-g"))
        (tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece* 1))
    (is string= (format nil "xXa~%b Xa~%b Xa~%b") (session-text (nth-value 1 (capped-frame 3 keys text))))
    (multiple-value-bind (f editor) (capped-frame 2 (list (first keys)) text)
      (true (tuatara.frontend.fake:fake-frame-showing f "More than 2 matches"))
      (is string= text (session-text editor)))))

(define-modal-test (split cross-line-verdict-after-mending)
  ;; a pattern each piece alone finds more matches of than one scan does: the count that decides is the
  ;; one after the pieces are joined
  (let ((text (format nil "~{~a~}" (make-list 3 :initial-element (format nil "x~%~%~%~%y~%"))))
        (keys (list (format nil "% s ~a RET" (key-string "\\n\\n+")) "i X C-g"))
        (tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece* 1))
    (is = 3 (count #\X (session-text (nth-value 1 (capped-frame 3 keys text)))))
    (multiple-value-bind (f editor) (capped-frame 2 (list (first keys)) text)
      (true (tuatara.frontend.fake:fake-frame-showing f "More than 2 matches"))
      (is string= text (session-text editor)))))

(define-modal-test (split refusal-names-folds)
  ;; a fold hides a match, which f leaves out and a replacement does not: the words say so
  (true (tuatara.frontend.fake:fake-frame-showing
         (capped-frame 2 '("% s b RET") (format nil "b~%a~%b~%c~%b b b~%") :folds '((3 . 5)))
         (past-cap-words 2 t))))

(define-modal-test (split f-minus-past-the-cap-keeps-cursors)
  ;; from cursors, more matches on their lines than there may be cursors: the cursors stay as they are
  (multiple-value-bind (f editor) (capped-frame 3 '("t t s a RET" "i X C-g") (format nil "a a~%a a~%a a"))
    (true (tuatara.frontend.fake:fake-frame-showing f "More than 3 matches"))
    (false (tuatara.frontend.fake:fake-frame-showing f "r r, then up"))
    (is string= (format nil "Xa a~%Xa a~%Xa a") (session-text editor))))

(define-modal-test (split f-job-result-held-by-its-cursors)
  ;; from cursors, a search that goes to the background: its matches are held when it ends, the cursors
  ;; standing as they stood
  (let ((tuatara.defaults::*rewrite-threshold* 0))
    ;; each piece takes a moment, so that a frame is drawn while the search goes on
    (multiple-value-bind (f editor) (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.05))))
                                      (capped-frame 10 '("t t s a RET" "i X C-g") (format nil "a a~%a a~%a a")))
      (true (tuatara.frontend.fake:fake-frame-showing f "Searching the cursors' lines for a in the background"))
      (is string= (format nil "Xa Xa~%Xa Xa~%Xa Xa") (session-text editor)))
    ;; cursors moved meanwhile are something made meanwhile: nothing is held over them
    (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2))))
      (multiple-value-bind (f editor)
          (capped-frame 10 '("t t s a RET l" "i X C-g") (format nil "a a~%a a~%a a"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Not held: *scratch* was busy"))
        (is string= (format nil "aX a~%aX a~%aX a") (session-text editor))))))

(define-modal-test (split job-refusal-gives-the-selection-back)
  ;; a search in the background lets the selection go while it runs; refused, it makes it active again
  (let ((tuatara.defaults::*rewrite-threshold* 0)
        (text (format nil "foo foo~%foo foo~%foo foo~%")))
    (is string= (format nil "foo foo~%")
        (session-text (nth-value 1 (capped-frame 3 '("V j s f o o RET" "d") text))))
    ;; and the pattern comes back in a replacement, which changes the selection alone
    (is string= (format nil "X X~%X X~%foo foo~%")
        (session-text (nth-value 1 (capped-frame 3 '("V j s f o o RET" "r r M-p / X RET") text))))))

(define-modal-test (split job-holding-nothing-gives-the-selection-back)
  ;; a search in the background that finds nothing makes the selection it let go active again, a rectangle
  ;; a rectangle, as a search done at once leaves them
  (dolist (threshold (list tuatara.defaults::*rewrite-threshold* 0))
    (let ((tuatara.defaults::*rewrite-threshold* threshold))
      (is string= (format nil "foo foo~%")
          (session-text (nth-value 1 (capped-frame 10 '("V j s z RET" "d")
                                                   (format nil "foo foo~%foo foo~%foo foo~%"))))
          "the selection, threshold ~d" threshold)
      (is string= (format nil "ab ~%ab ~%ab ~%")
          (session-text (nth-value 1 (capped-frame 10 '("l l l m v j j l s z RET" "d")
                                                   (format nil "ab ab~%ab ab~%ab ab~%"))))
          "the rectangle, threshold ~d" threshold))))

(define-modal-test (split f-try-keeps-to-its-budget)
  ;; on a text just under what goes to the background at once, a pattern with no match is searched for on
  ;; the editor's thread no longer than its budget, then in the background; with cursors standing too
  (let ((text (format nil "~{~a~}"
                      (make-list 460000 :initial-element
                                 (format nil "foo bar baz qux quux corge grault garply waldo fred plugh xyzzy thud~%"))))
        (longest 0))
    (sb-int:encapsulate 'tuatara.defaults::hold-matches 'timed
                        (lambda (function &rest arguments)
                          (let ((start (monotonic-seconds)))
                            (multiple-value-prog1 (apply function arguments)
                              (setf longest (max longest (- (monotonic-seconds) start)))))))
    (unwind-protect
         (dolist (keys (list (format nil "% s ~a RET" (key-string "z[qj]+k"))
                             (format nil "% s ~a RET" (key-string "\\bzq\\w"))
                             (format nil "t t % s ~a RET" (key-string "z[qj]+k"))))
           (setf longest 0)
           (true (tuatara.frontend.fake:fake-frame-showing (capped-frame 1000 (list keys) text) "Nothing matched")
                 "~a" keys)
           (true (< longest 1/10)
                 "~a held the editor for ~d ms" keys (round (* 1000 longest))))
      (sb-int:unencapsulate 'tuatara.defaults::hold-matches 'timed))))

(define-modal-test (split jump-keeps-to-the-search-budget)
  ;; on one long line with no match, the jump and the cursors' move to the next match look no longer than a
  ;; search may on the editor's thread, say so and move nothing
  (let ((text (format nil "~{~a~}" (make-list 250000 :initial-element "ab ab ab ")))
        (longest 0))
    (sb-int:encapsulate 'tuatara.defaults::jump-moves 'timed
                        (lambda (function &rest arguments)
                          (let ((start (monotonic-seconds)))
                            (multiple-value-prog1 (apply function arguments)
                              (setf longest (max longest (- (monotonic-seconds) start)))))))
    (unwind-protect
         (dolist (cursors '(nil (0 9)))
           (setf longest 0)
           (multiple-value-bind (f editor)
               (let ((keys (format nil "f ~a RET" (key-string "a+z"))))
                 (if cursors
                     (shared-line-session cursors keys text)
                     (run-keys keys :text text :width 100 :height 10)))
             (true (tuatara.frontend.fake:fake-frame-showing
                    f (format nil "Stopped looking for a+z ~:[on this line~;on the cursors' lines~]: it took too long"
                              cursors))
                   "cursors ~a" cursors)
             (is = 0 (tuatara.buffer:buffer-point (session-buffer editor)) "cursors ~a: point" cursors))
           (true (< 0 longest 1/10)
                 "cursors ~a: the editor was held for ~d ms" cursors
                 (round (* 1000 longest))))
      (sb-int:unencapsulate 'tuatara.defaults::jump-moves 'timed))))

(define-modal-test (split f-finishes-with-a-key-waiting)
  ;; a key typed ahead does not cut f short, on a small text: the jump, the cursors' move to the next match
  ;; and the matches s and % s hold are made before that key is read
  (let ((searching nil)
        (names '(tuatara.defaults::jump-moves tuatara.defaults::hold-matches)))
    (dolist (name names)
      (sb-int:encapsulate name 'searching
                          (lambda (function &rest arguments)
                            (let ((before searching))
                              (setf searching t)
                              (unwind-protect (apply function arguments)
                                (setf searching before))))))
    (sb-int:encapsulate 'tuatara.command::key-waiting-p 'waiting
                        (lambda (function) (or searching (funcall function))))
    (unwind-protect
         (progn
           (is string= "a Xb" (split-text "f b RET i X C-g" "a b"))
           (is string= (format nil "a Xb~%a Xb") (split-text "t f b RET i X C-g" (format nil "a b~%a b")))
           (is string= "a Xb Xb" (split-text "s b RET i X C-g" "a b b"))
           (is string= (format nil "a Xb Xb~%Xb") (split-text "% s b RET i X C-g" (format nil "a b b~%b"))))
      (sb-int:unencapsulate 'tuatara.command::key-waiting-p 'waiting)
      (dolist (name names)
        (sb-int:unencapsulate name 'searching)))))

(define-modal-test (split t-past-cursors-limit-rows-in-sight)
  ;; as standard, a cursor on each of 2,001 lines is one more than are made: those in sight are held
  (true (tuatara.frontend.fake:fake-frame-showing
         (run-keys "% t" :text (format nil "~{~a~}" (make-list 2001 :initial-element (format nil "a~%")))
                         :width 150 :height 10)
         "Split: 2,000 cursors of 2,001, those out of sight written in the background")))

(define-modal-test (split cursors-past-the-limit-found-in-one-walk)
  ;; once the rows out of sight are written, the cursors in sight are found in the text written by one walk
  ;; over each stretch of the job's matches, not by a walk for each cursor, so that the key after costs no more
  ;; with rows out of sight than without
  (let ((walks 0) (editor-thread sb-thread:*current-thread*))
    (sb-int:encapsulate 'tuatara.defaults::rewrite-walk 'counted
                        (lambda (function &rest arguments)
                          (when (eq sb-thread:*current-thread* editor-thread) (incf walks))
                          (apply function arguments)))
    (unwind-protect
         (let ((tuatara-user:*cursors-limit* 100))
           (is string= (format nil "~v@{~a~%~:*~}" 400 "aZYd efgh")
               (session-text (nth-value 1 (run-keys-in-turns '("l m v C-u 3 9 9 j l c Z Y <escape>" "h l" "")
                                                             :text (format nil "~v@{~a~%~:*~}" 400 "abcd efgh")
                                                             :width 100 :height 10)))))
      (sb-int:unencapsulate 'tuatara.defaults::rewrite-walk 'counted))
    (true (< walks 20) "~:d walks over the job's matches for 100 cursors" walks)))

(define-modal-test (split line-start-typed-at-past-the-limit)
  ;; with cursors past their limit standing at their lines' ends, typing at the lines' starts writes there,
  ;; at the rows in sight and out of it, as it does with every cursor held
  (flet ((typed (limit &rest turns)
           (let ((tuatara-user:*cursors-limit* limit))
             (session-text (nth-value 1 (run-keys-in-turns (append (cons "V C-u 3 9 9 j t" turns) '(""))
                                                           :text (format nil "~v@{~a~%~:*~}" 400 "abcd efgh")
                                                           :width 100 :height 10))))))
    (dolist (limit '(20 nil))
      (is string= (format nil "~v@{~a~%~:*~}" 400 "Yabcd efgh") (typed limit "g l" "I Y <escape>")
          "g l, then I, limit ~a" limit)
      (is string= (format nil "~v@{~a~%~:*~}" 400 "Yabcd efghX") (typed limit "A X <escape>" "I Y <escape>")
          "A, then I, limit ~a" limit))))

(define-modal-test (split past-limit-keys-give-the-same-text)
  ;; the keys cursors past their limit answer give one text whether the rows are past the limit or all held
  (flet ((typed (limit)
           (let ((tuatara-user:*cursors-limit* limit))
             (session-text
              (nth-value 1 (run-keys-in-turns '("l m v C-u 1 4 9 9 j l l" "c" "Z" "Y" "<escape>" "l" "h" "i" "Q"
                                                "<escape>" "d" "")
                                              :text (format nil "~v@{~a~%~:*~}" 1500 "abcd efgh")
                                              :width 150 :height 50))))))
    (let ((held (typed 10000)))
      (is string= (format nil "~v@{~a~%~:*~}" 1500 "aZYQefgh") held)
      (is string= held (typed 1000)))))

;;; A pattern typed comes back in another question as that question reads it

(define-modal-test (split refused-pattern-comes-back-in-r-r)
  ;; s refused over the whole buffer: r r, the pattern brought back, then /X replaces what s counted
  (multiple-value-bind (f editor)
      (capped-frame 2 '("% s f o o RET" "r r M-p / X RET") (format nil "foo foo foo~%foo"))
    (true (tuatara.frontend.fake:fake-frame-showing f (past-cap-words 2)))
    (is string= (format nil "X X X~%X") (session-text editor))))

(define-modal-test (split slash-pattern-comes-back-escaped)
  ;; a slash in a pattern typed where it is no separator is escaped where it would be one
  (is string= "X X" (split-text "% s a / b RET C-g r r M-p / X RET" "a/b a/b"))
  (true (tuatara.frontend.fake:fake-frame-showing
         (run-keys "% s a / b RET C-g r r M-p" :text "a/b a/b" :width 120 :height 10) ": a\\/b"))
  (is string= "X X" (split-text "C-s a / b RET g h r r M-p / X RET" "a/b a/b"))
  (true (tuatara.frontend.fake:fake-frame-showing
         (run-keys "C-s a / b RET g h r r M-p" :text "a/b a/b" :width 120 :height 10) ": a\\/b")))

(define-modal-test (split plain-text-pattern-comes-back-quoted)
  ;; a pattern typed as plain text is still that text in a question that reads a regular expression
  (is string= "X axb" (split-text "s M-r a . b RET C-g r r M-p / X RET" "a.b axb"))
  (is string= "Y axb Y" (split-text "M-% a . b / Y RET ! g g r r M-p RET" "a.b axb a.b"))
  ;; and its replacement is plain text there too
  (is string= "& axb" (split-text "M-% a . b / & RET ! u r r M-p RET" "a.b axb")))

(define-modal-test (split text-question-offers-text-only)
  ;; a question asking for plain text is offered the patterns typed as text, as they are, and none typed as
  ;; a regular expression, which cannot be written so
  (flet ((brought-back (keys)
           (let ((typed nil))
             (setf tuatara.defaults::*pattern-history* '())
             (run-keys (list keys
                             (lambda ()
                               (setf typed (tuatara.command:editor-minibuffer-text tuatara.command:*editor*)))
                             "C-g")
                       :text "a.b x")
             typed)))
    (is string= "a.b" (brought-back "f M-r a . b RET C-g f x + RET C-g M-% M-p"))
    (is string= "" (brought-back "f x + RET C-g M-% M-p"))))

(define-modal-test (split pattern-as-text-reads-two-escapes)
  ;; s and f switched to plain text read \/ as a slash and \\ as a backslash, as a replacement's plain text does;
  ;; any other backslash is itself
  (flet ((found (pattern text)
           (split-text (format nil "s M-r ~a RET i Q C-g" (key-string pattern)) text)))
    (is string= "Qa/b a\\/b" (found "a\\/b" "a/b a\\/b"))
    (is string= "Qa\\b a\\\\b" (found "a\\\\b" "a\\b a\\\\b"))
    (is string= "Qa\\b a\\\\b" (found "a\\b" "a\\b a\\\\b")))
  ;; and what was typed there means the same brought back in M-%
  (is string= "X a\\/b"
      (split-text (format nil "f M-r ~a RET C-g M-% M-p / X RET !" (key-string "a\\/b")) "a/b a\\/b")))

(define-test (split plain-text-comes-back-as-it-was-meant)
  ;; plain text kept among the patterns is written, for a question that reads pattern/replacement and for one
  ;; that reads a pattern alone, so that it reads back as the same text: a slash, a backslash, a - or a % in
  ;; front, a line break and a tab
  (dolist (text (list "a/b" "a\\b" "a\\/b" "a\\\\b" "-x" "%y" "\\-z" (format nil "a~%b~cc" #\Tab)))
    (let ((entry (tuatara.defaults::make-pattern-entry text nil)))
      (loop for (asking reading) in '(((:parsed t) ()) ((:escapes t) (:replacing nil)))
            do (let* ((asked (apply #'tuatara.defaults::pattern-as-asked entry :regex nil asking))
                      (line (apply #'tuatara.defaults::parse-search-line asked nil reading)))
                 (is string= text (tuatara.defaults::search-line-pattern line) "~s, offered as ~s" text asked)
                 (false (tuatara.defaults::search-line-replacement line)
                        "~s, offered as ~s: a replacement" text asked)))))
  ;; a line break is offered as the line break, not as a backslash and a letter
  (is string= (format nil "a~%b")
      (tuatara.defaults::pattern-as-asked (tuatara.defaults::make-pattern-entry (format nil "a~%b") nil)
                                          :regex nil :parsed t)))

;;; Cursors that share a line

(defun shared-line-session (positions keys text &key mode selections)
  "The frontend and the editor after cursors are put at POSITIONS of TEXT, the
real one at the first, and KEYS typed (a string, or a list as RUN-KEYS takes).
With SELECTIONS, each cursor selects from its position to the one there, and
the cursors are settled. MODE names the buffer's major mode. The cursors must
stand as many as were put, or as many as SELECTIONS's :LEFT says are left."
  (run-keys (append (list (lambda ()
                            (let ((b (tuatara.defaults::current-buffer)))
                              (when mode (tuatara.defaults::set-major-mode b mode))
                              (tuatara.defaults::goto (first positions))
                              (let ((split (tuatara.defaults::start-cursors 0)))
                                (tuatara.defaults::add-cursors split (rest positions))
                                (loop for place across (tuatara.defaults::split-places split)
                                      for to in (remove :left (remove-if #'consp selections))
                                      do (tuatara.defaults::set-cursor
                                          b place to (tuatara.defaults::cursor-position b place) nil nil))
                                (tuatara.defaults::settle-cursors split)
                                (is = (or (cdr (find-if #'consp selections)) (length positions))
                                    (length (tuatara.defaults::split-places split)))))))
                    (if (listp keys) keys (list keys)))
            :text text :width 100 :height 10))

(defun shared-line-text (positions keys text &rest options)
  "The text SHARED-LINE-SESSION leaves."
  (session-text (nth-value 1 (apply #'shared-line-session positions keys text options))))

(define-modal-test (split shared-line-verbs)
  ;; a verb that reaches rightwards stops at the next cursor on the line, and one reaching leftwards at
  ;; the one before: no cursor changes another's part
  (multiple-value-bind (f editor) (shared-line-session '(1 4) "D" "abcdefgh")
    (declare (ignore f))
    (is string= "a" (session-text editor))
    (is equal '("bcd" "efgh")
        (tuatara.defaults::kill-parts (first (tuatara.command:editor-kill-ring editor)) 2)))
  (is string= "agh" (shared-line-text '(1 3) "C-u 3 d" "abcdefgh"))
  (is string= "aXeX" (shared-line-text '(1 5) "C-u 3 c X C-g" "abcdefgh"))
  ;; the cursors a change brings together are one
  (is string= "aXgh" (shared-line-text '(1 3) "C-u 3 c X C-g" "abcdefgh"))
  (is string= "AB CD EF gh" (shared-line-text '(0 3) "C-u 2 M-u" "ab cd ef gh"))
  (is string= "defgh" (shared-line-text '(2 3) "C-u - 2 d" "abcdefgh"))
  ;; on lines of their own the cursors reach as they did
  (is string= (format nil "a~%e") (shared-line-text '(1 6) "C-u 3 d" (format nil "abcd~%efgh"))))

(define-modal-test (split shared-line-once-a-line)
  ;; what works on whole lines is done once a line, however many cursors are on it
  (let ((text (format nil "ab cd~%ef")))
    (is string= (format nil "ab cd~%X~%ef~%X") (shared-line-text '(0 3 6) "o X C-g" text))
    (is string= (format nil "X~%ab cd~%X~%ef") (shared-line-text '(0 3 6) "O X C-g" text))
    (is string= (shared-line-text '(0 6) "C" text :mode 'tuatara.defaults::lisp-mode)
        (shared-line-text '(0 3 6) "C" text :mode 'tuatara.defaults::lisp-mode))
    (isnt string= text (shared-line-text '(0 3 6) "C" text :mode 'tuatara.defaults::lisp-mode))
    (is string= (format nil "(a~% b c)") (shared-line-text '(3 5) ">" (format nil "(a~%b c)")
                                                           :mode 'tuatara.defaults::lisp-mode))
    (flet ((banked (keys)
             (multiple-value-bind (f editor) (shared-line-session '(0 3 6) keys text)
               (declare (ignore f))
               (tuatara.defaults::banked-line-count (session-buffer editor)))))
      (is = 2 (banked "m l"))
      (is = 0 (banked "m l m l"))
      (is = 0 (banked "m l m u")))
    ;; a line's cursors come to one place and are one before the typing begins
    (is string= (format nil "Xab cd~%Xef") (shared-line-text '(0 3 6) "I X C-g" text))
    (is string= (format nil "ab cdX~%efX") (shared-line-text '(0 3 6) "A X C-g" text))
    ;; = brings every cursor to one column, where a line's cursors are one
    (is string= (format nil "aXb cd~%eXf") (shared-line-text '(1 3 6) "= i X C-g" text))))

(define-modal-test (split case-change-keeps-every-cursor)
  ;; a case change that stops at the next cursor leaves every cursor, each before the one it stopped at
  (is string= "AX QAY QAZQ" (shared-line-text '(0 3 6) "C-u 2 M-u i Q C-g" "ax ay az")))

(define-modal-test (split once-a-line-verb-lets-go-of-every-selection)
  ;; a verb run once a line lets go of the selection of every cursor on the line, not of the first alone
  (let ((selecting :none))
    (shared-line-session '(3 5)
                         (list ">" (lambda ()
                                     (setf selecting (count-if #'tuatara.defaults::cursor-selecting-p
                                                               (tuatara.defaults::split-places
                                                                tuatara.defaults::*split*)))))
                         (format nil "(a~%b c)") :mode 'tuatara.defaults::lisp-mode :selections '(4 6))
    (is eql 0 selecting)))

(define-modal-test (split ranges-give-a-line-once)
  ;; a search or a replacement from cursors sharing lines sees each line once
  (let ((text (format nil "a a a~%a a")))
    (is string= (format nil "  ~% ") (shared-line-text '(0 2 6) "s a RET d" text))
    (is string= (format nil "XX XX XX~%XX XX") (shared-line-text '(0 2 6) "r r a / X X RET" text))))

(define-modal-test (split meeting-selections-are-their-union)
  ;; three selections that overlap in turn are one cursor selecting all they selected
  (is string= "h" (shared-line-text '(0 2 4) "d" "abcdefgh" :selections '(3 5 7 (:left . 1))))
  ;; selections with a character between them stay two
  (is string= "cf" (shared-line-text '(0 3) "d" "abcdef" :selections '(2 5)))
  ;; a cursor at a selection's end has met it
  (is string= "c" (shared-line-text '(0 2) "d" "abc" :selections '(2 2 (:left . 1)))))

(define-modal-test (split settle-with-nothing-to-join)
  ;; settling cursors that share lines and do not meet makes no garbage
  (let ((consed nil))
    (shared-line-session '(0 2 4 6 8)
                         (list (lambda ()
                                 (let ((split tuatara.defaults::*split*)
                                       (before (bytes-consed)))
                                   (dotimes (i 1000) (tuatara.defaults::settle-cursors split))
                                   (setf consed (- (bytes-consed) before)))))
                         (format nil "a b c~%d e"))
    (is = 0 consed)))

(define-modal-test (split selection-across-lines-moves)
  ;; a cursor selecting across lines grows and shrinks within the lines its selection reaches into
  (let ((text (format nil "az~%fb~%cd")))
    (is string= (format nil "a~%cd") (shared-line-text '(1) "l d" text :selections '(4)))
    (is string= (format nil "afb~%cd") (shared-line-text '(1) "h d" text :selections '(4)))
    ;; and no further than those lines
    (is string= (format nil "a~%cd") (shared-line-text '(1) "l l l d" text :selections '(4)))))

;;; The matches f holds are cursors

(define-modal-test (split f-cursors-share-a-line)
  ;; every match on a line is a cursor on it, and what is typed at one is typed at each
  (is string= "Xa Xa Xa" (split-text "s a RET i X C-g" "a a a"))
  (is string= "aX aX aX" (split-text "s a RET a X C-g" "a a a"))
  (multiple-value-bind (f editor) (run-keys "s a RET" :text "a a a" :width 100)
    (declare (ignore editor))
    (true (tuatara.defaults::split-p tuatara.defaults::*split*))
    (is = 3 (length (tuatara.defaults::split-places tuatara.defaults::*split*)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Split: 3 cursors selecting;")))
  ;; the cursors' keys answer, and the cursors stay once the typing is over
  (is string= "A b A b" (split-text "s a RET M-u" "a b a b"))
  (is string= "XYa b XYa b" (split-text "s a RET i X C-g i Y C-g" "a b a b"))
  ;; a delimiter wraps the matches, and again takes the pair off
  (is string= "(a) (a)" (split-text "s a RET (" "a a"))
  (is string= "a a" (split-text "s a RET ( (" "a a")))

(define-modal-test (split cursors-that-meet-are-one)
  ;; selections grown until they overlap are one cursor; cursors a line each stay as many
  (is string= "Xa a a" (split-text "s a RET g h i X C-g" "a a a"))
  (is string= (format nil "Xab~%Xab~%Xab") (split-text "l t t g h i X C-g" (format nil "ab~%ab~%ab"))))

(define-modal-test (split f-cursors-typing-is-one-undo)
  ;; what is typed at the cursors f made is one change for undo
  (is string= "a a a" (split-text "s a RET i X Y C-g u" "a a a"))
  (is string= "a a a" (split-text "s a RET c X Y C-g u" "a a a")))

;;; Replacing in a large rectangle

(defun block-rows-session (turns rows &key (row "ab ab") (cap 1000))
  "The frontend and the editor after TURNS are typed on ROWS lines of ROW, a
rectangle over columns 3 and 4 of every line made first, one too large to
read at once; no more than CAP cursors are made."
  (let ((tuatara.defaults::*rewrite-threshold* 0)
        (tuatara-user:*cursors-limit* cap)
        (keys (format nil "l l l m v C-u ~{~a~^ ~} j l " (coerce (princ-to-string (1- rows)) 'list))))
    (run-keys-in-turns (append (cons (format nil "~a~a" keys (first turns)) (rest turns)) '(""))
                       :text (format nil "~v@{~a~%~:*~}" rows row) :width 100 :height 10)))

(define-modal-test (split r-r-on-a-large-rectangle)
  ;; a rectangle too large to read at once is replaced in, within its columns: the rows in sight at
  ;; once, the others in the background
  (flet ((rows (n row) (format nil "~v@{~a~%~:*~}" n row)))
    (is string= (rows 300 "ab Xb")
        (session-text (nth-value 1 (block-rows-session '("r r a / X RET") 300))))
    (is string= (rows 300 "aa XX aa")
        (session-text (nth-value 1 (block-rows-session '("r r a / X RET") 300 :row "aa aa aa"))))
    ;; one undo takes back what was replaced in sight and out of it
    (is string= (rows 300 "ab ab")
        (session-text (nth-value 1 (block-rows-session '("r r a / X RET" "u") 300))))
    ;; asked at each match, then all the rest at once
    (is string= (format nil "ab Xb~%ab ab~%~a" (rows 298 "ab Xb"))
        (session-text (nth-value 1 (block-rows-session '("r q a RET X RET y n !") 300))))))

(define-modal-test (split r-q-on-a-block-reads-as-asked)
  ;; asking at each match in a large rectangle reads its rows as it comes to them, never the block ahead
  (let ((tuatara.defaults::*block-asking-octets* 12)
        (editor-thread sb-thread:*current-thread*)
        (furthest 0))
    (sb-int:encapsulate 'tuatara.defaults::piece-matches 'noted
                        (lambda (function &rest arguments)
                          (when (eq sb-thread:*current-thread* editor-thread)
                            (setf furthest (max furthest (seventh arguments))))
                          (apply function arguments)))
    (unwind-protect
         (is string= (format nil "ab Xb~%ab Xb~%~v@{~a~%~:*~}" 298 "ab ab")
             (session-text (nth-value 1 (block-rows-session '("r q a RET X RET y y q") 300))))
      (sb-int:unencapsulate 'tuatara.defaults::piece-matches 'noted))
    (true (< 0 furthest 60) "rows read as far as octet ~:d of 1,800" furthest)))

(define-modal-test (split r-q-the-rest-joins-the-answers)
  ;; ! with rows of a large rectangle not yet read: what the answers replaced, what is left on the rows read
  ;; and what the job replaces are one change for undo, and the report counts them all, with the rest all
  ;; in sight and with most of it out of sight
  (flet ((rows (n row) (format nil "~v@{~a~%~:*~}" n row)))
    (let ((tuatara.defaults::*block-asking-octets* 12))
      (dolist (sight (list tuatara.defaults::*split-sight-octets* 24))
        (let ((tuatara.defaults::*split-sight-octets* sight))
          (multiple-value-bind (f editor) (block-rows-session '("r q a RET X RET y n !") 300)
            (is = 299 (count #\X (session-text editor)))
            (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 299 occurrences in the block")))
          (is string= (rows 300 "ab ab")
              (session-text (nth-value 1 (block-rows-session '("r q a RET X RET y n !" "u") 300))))
          (is string= (rows 300 "ab ab")
              (session-text (nth-value 1 (block-rows-session '("r q a RET X RET !" "u") 300)))))))
    ;; the same outside a rectangle, when more matches are left than memory may hold at once
    (let ((tuatara.defaults::*replacement-budget* 2000))
      (multiple-value-bind (f editor)
          (run-keys-in-turns '("% r q a RET X RET y n !" "") :text (rows 300 "ab ab") :width 100 :height 10)
        (is = 599 (count #\X (session-text editor)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 599 occurrences in the selection")))
      (is string= (rows 300 "ab ab")
          (session-text (nth-value 1 (run-keys-in-turns '("% r q a RET X RET y n !" "u" "")
                                                        :text (rows 300 "ab ab") :width 100 :height 10)))))))

(define-modal-test (split waiting-block-job-shades-its-columns)
  ;; a replacement in a large rectangle that waits its turn shades what it will replace, within the block's
  ;; columns only
  (let ((tuatara.defaults::*rewrite-threshold* 0)
        (tuatara.defaults::*rewrite-piece* 40)
        (tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.01))))
    (loop for (pattern . wanted) in '(("o" (3 4) (4 5) (15 16) (16 17) (27 28) (28 29)))
          do (let ((shaded :none))
               (multiple-value-bind (f editor)
                   (run-keys (list* "% r r o o o / Z RET"
                                    (format nil "g g l l l m v C-u 2 9 9 j l l r r ~a / X RET" pattern)
                                    (lambda ()
                                      (let ((job (car (last (tuatara.defaults::queued-in
                                                             (tuatara.buffer:find-buffer "*scratch*"))))))
                                        (when job
                                          (setf shaded (funcall (tuatara.defaults::queued-job-shade job)
                                                                (tuatara.defaults::queued-positions job) 0 36)))))
                                    ;; the job running ends, the one waiting is started by the editor, and ends
                                    (loop repeat 3
                                          append (list (lambda ()
                                                         (loop while (find-if #'tuatara.runtime:job-running-p
                                                                              tuatara.runtime:*jobs*)
                                                               do (sleep 0.01)))
                                                       :tick "")))
                             :text (format nil "~v@{~a~%~:*~}" 300 "oo oo o ooo") :width 120 :height 10)
                 (declare (ignore f))
                 (is equal wanted shaded "the shade of r r ~a" pattern)
                 (true (search "X" (session-text editor)) "r r ~a replaced" pattern))))))

(define-modal-test (split s-on-a-large-rectangle-names-r-r)
  ;; s past the cap on a large rectangle names the replacement, which then takes the block
  (multiple-value-bind (f editor) (block-rows-session '("s a RET" "r r M-p / X RET") 300 :cap 5)
    (true (tuatara.frontend.fake:fake-frame-showing f (past-cap-words 5)))
    (is string= (format nil "~v@{~a~%~:*~}" 300 "ab Xb") (session-text editor))))

(define-modal-test (split cursors-quit-ends-every-cursor)
  ;; cursors-quit, on C-g, ends the cursors of t and those f made, a selection let go first
  (tuatara.defaults::build-cursor-keymaps)
  (is eq 'tuatara.defaults::cursors-quit
      (tuatara.command:lookup-key tuatara.defaults::*cursor-keymap* (tuatara.frontend:parse-key-sequence "C-g")))
  (is eq 'tuatara.defaults::cursors-quit
      (tuatara.command:lookup-key tuatara.defaults::*virtual-cursor-keymap*
                                  (tuatara.frontend:parse-key-sequence "C-g")))
  (is string= (format nil "Xa~%b~%c") (split-text "t C-g i X C-g" (format nil "a~%b~%c")))
  (is string= "aX a a" (split-text "s a RET C-g C-g i X C-g" "a a a"))
  ;; the verbs of the split of matches are gone, with no other names
  (dolist (name '("split-insert" "split-append" "split-change" "split-delete" "split-quit"))
    (false (tuatara.command:find-command name) "~a is still a command" name)))

(defun split-selections-painted (keys text)
  "How the selections stand after KEYS are typed on TEXT: the real cursor's
span as a list of its start and end, whether the buffer's mark is active, and
the spans painted in :region or :region-secondary, each (START END FACE), in
order."
  (let ((result nil))
    (flet ((look ()
             (let* ((editor tuatara.command:*editor*)
                    (window (tuatara.command:current-window))
                    (buffer (tuatara.display:window-buffer window))
                    (split tuatara.defaults::*split*)
                    (rows (tuatara.display:window-rows window))
                    (layers (tuatara.command::window-highlights-for editor window rows)))
               (setf result
                     (list (and split (multiple-value-list (tuatara.defaults::place-bounds
                                                            buffer (tuatara.defaults::split-primary split))))
                           (tuatara.buffer:buffer-mark-active-p buffer)
                           (sort (loop for layer in layers
                                       nconc (loop for (start end face) in layer
                                                   when (member face '(:region :region-secondary))
                                                     collect (list start end face)))
                                 #'< :key #'first))))))
      (run-keys (list keys #'look "C-g C-g C-g") :text text :width 60 :height 10))
    result))

(define-modal-test (split selections-painted-in-region-faces)
  ;; after f, and at cursors made by t selecting characters or lines or made from a rectangle, the real
  ;; cursor's selection is painted once, in :region, and every other cursor's in :region-secondary, in NORMAL
  ;; state and in INSERT state
  (let ((text (format nil "abc abc~%abc abc~%abc abc~%"))
        (matches '((0 2) nil ((0 2 :region) (4 6 :region-secondary))))
        (characters '((0 1) nil ((0 1 :region) (8 9 :region-secondary) (16 17 :region-secondary))))
        (lines '((0 7) nil ((0 7 :region) (8 15 :region-secondary) (16 23 :region-secondary)))))
    (loop for (keys expected) in `(("s a b RET" ,matches) ("s a b RET i" ,matches)
                                   ("t t v l" ,characters) ("t t v l i" ,characters)
                                   ("t t V" ,lines) ("t t V i" ,lines)
                                   ("m v j j l t v l" ((18 19) nil ((2 3 :region-secondary) (10 11 :region-secondary)
                                                                    (18 19 :region)))))
          do (is equal expected (split-selections-painted keys text) "~a" keys))))

(defun split-selections-painted-in-sight (lines)
  "What one frame's look at the selections of the cursors makes, with ten
cursors that select on each of LINES lines and twenty lines in sight: the
octets SPLIT-HIGHLIGHTS makes, the least of three, and how many ranges it
gives."
  (let ((result nil))
    (flet ((look ()
             (let* ((editor tuatara.command:*editor*)
                    (window (tuatara.command:current-window))
                    (rows (tuatara.display:window-rows window)))
               (setf result
                     (list (loop repeat 3
                                 minimize (let ((before (bytes-consed)))
                                            (tuatara.defaults::split-highlights editor window rows)
                                            (- (bytes-consed) before)))
                           (length (tuatara.defaults::split-highlights editor window rows)))))))
      (let ((tuatara-user:*cursors-limit* 100000))
        (run-keys (list "% s a b RET" #'look "C-g C-g")
                  :text (format nil "~v@{~a~%~:*~}" lines "ab ab ab ab ab ab ab ab ab ab") :width 100 :height 22)))
    result))

(define-modal-test (split selections-painted-only-in-sight)
  ;; the selections painted in a frame are those of the lines in sight: a buffer twenty times as long makes
  ;; the same ranges and no more garbage
  (destructuring-bind (octets-few ranges-few) (split-selections-painted-in-sight 100)
    (destructuring-bind (octets-many ranges-many) (split-selections-painted-in-sight 2000)
      (true (<= 100 ranges-few 220) "~d ranges painted" ranges-few)
      (is = ranges-few ranges-many)
      (true (< (abs (- octets-many octets-few)) 512) "~:d octets at 100 lines, ~:d at 2,000" octets-few octets-many))))



(define-modal-test (split f-grows-a-selection-being-made)
  ;; after v or V, at one cursor or at cursors, f moves as a motion does, on the line, the selection
  ;; following; a selection made otherwise (m w, s) is where f looks
  (let ((text (format nil "xb ab ab~%xb ab ab")))
    (is string= (format nil "ab ab~%xb ab ab") (split-text "v f a RET d" text))
    (is string= (format nil "ab~%xb ab ab") (split-text "v f a RET f a RET d" text))
    (is string= "xb ab ab" (split-text "V f a RET d" text))
    (is string= (format nil "ab ab~%ab ab") (split-text "t v f a RET d" text))
    (is string= (format nil "ab~%ab") (split-text "t v f a RET f a RET d" text))
    (is string= "" (split-text "t V f a RET d" text))
    (is string= (format nil " ab ab~%xb ab ab") (split-text "m w f a RET d" text))
    (true (search "No match at any cursor" (split-echo "t m w f a RET" text)))))

(define-modal-test (split f-looks-in-a-selection-after-cursors-let-go)
  ;; v at cursors, then C-g C-g: a selection made after with C-SPC and motions is where f looks, not one it grows
  (let ((text "xb ab ab"))
    (is string= "xb b ab" (split-text "s b RET v C-g C-g g h C-SPC l l l l f a RET d" text))))

(define-modal-test (split cursors-keep-their-own-goal-column)
  ;; each cursor keeps the column it aims for down the lines, so that j and j again keep their formation
  (let ((tuatara-user:*split-selects-matches* nil)
        (text (format nil "ab cd~%xxxxx~%xxxxx~%xxxxx")))
    (is string= (format nil "ab cd~%xxxxx~%XxxxXxx~%xxxxx") (split-text "s [ a c ] RET j j i X C-g" text))
    (is string= (format nil "ab cd~%xxxxx~%xxxxx~%XxxxXxx") (split-text "s [ a c ] RET j j j i X C-g" text))))

(define-modal-test (split jump-back-steps-the-cursors-back)
  ;; S at cursors puts every one back where its last move took it from, and S again one move further back,
  ;; whatever moved them
  (let ((five (format nil "abc~%abc~%abc~%abc~%abc")))
    (is string= (format nil "abc~%Xabc~%Xabc~%Xabc~%abc") (split-text "t t j j S i X C-g" five))
    (is string= (format nil "Xabc~%Xabc~%Xabc~%abc~%abc") (split-text "t t j j S S i X C-g" five))
    (is string= (format nil "abc~%Xabc~%Xabc~%Xabc~%abc") (split-text "t t j l S i X C-g" five))))

(define-modal-test (split jump-back-after-cursors-jumped)
  ;; f at cursors keeps where they stood, and S brings them back there; cursors a search let go come back too
  (let ((text (format nil "ab ab~%ab ab~%ab ab")))
    (is string= (format nil "Xab ab~%Xab ab~%Xab ab") (split-text "t t f b RET S i X C-g" text))
    (is string= (format nil "Xab ab~%Xab ab~%Xab ab") (split-text "t t C-s b RET S i X C-g" text))))

(define-modal-test (split jump-back-after-cursors-were-dropped)
  ;; f at cursors that drops some keeps where all of them stood, and S brings every one back there, the dropped
  ;; ones too, from t alone or from t over selected lines
  (let ((text (format nil "ab ab~%ab ab~%xx")))
    (is string= (format nil "Xab ab~%Xab ab~%Xxx") (split-text "t t f b RET S i X C-g" text))
    (true (search "3 cursors back" (split-echo "t t f b RET S" text)))
    (is string= (format nil "Xab ab~%Xab ab~%Xxx") (split-text "V J J t f b RET S i X C-g" text))))

(define-modal-test (split add-cursor-over-lines-the-cursors-select)
  ;; t or T over lines the cursors select puts a cursor on every one of those lines in place of the cursors there
  ;; were, as it does over lines point selects (a v selection takes no line it ends at the start of); with no more
  ;; than a line selected it adds one below or above
  (let ((text (format nil "a1~%a2~%a3~%a4~%a5~%a6")))
    (is string= (format nil "Xa1~%Xa2~%Xa3~%Xa4~%a5~%a6") (split-text "t V C-g V J J t i X C-g" text))
    (is string= (format nil "Xa1~%Xa2~%Xa3~%Xa4~%a5~%a6") (split-text "t V J J t i X C-g" text))
    (is string= (format nil "Xa1~%Xa2~%Xa3~%Xa4~%a5~%a6") (split-text "t V C-g V J J T i X C-g" text))
    (is string= (format nil "Xa1~%Xa2~%Xa3~%a4~%a5~%a6") (split-text "t V C-g t i X C-g" text))
    (is string= (format nil "Xa1~%Xa2~%a3~%a4~%a5~%a6") (split-text "t v j t i X C-g" text))
    ;; cursors each selecting one line are lines selected too
    (is string= (format nil "Xa1~%Xa2~%Xa3~%Xa4~%a5~%a6") (split-text "t t t V t i X C-g" text))))

(define-modal-test (split pressed-again-at-every-cursor-as-at-one)
  ;; a command that goes on from its own last run, or from a mark left before, does at every cursor what it does
  ;; at one: the first line changed alone, then every line with the same keys at three cursors
  (loop for (keys line . after)
          in '(("M-SPC" "a      b") ("M-SPC M-SPC" "a      b") ("M-SPC M-SPC M-SPC" "a      b")
               ("M-SPC M-SPC M-SPC M-SPC" "a      b") ("M-SPC x M-SPC" "a      b")
               ("C-e M-/" "fo" "foobar" "foobaz") ("C-e M-/ M-/" "fo" "foobar" "foobaz")
               ("C-e M-/ M-/ M-/ M-/" "fo" "foobar" "foobaz")
               ("C-M-SPC C-M-SPC C-w" "x (a) (b) c")
               ("C-SPC C-f C-f C-SPC C-SPC C-SPC C-f C-w" "abcdefg")
               ("C-SPC C-f C-f C-SPC C-u C-SPC C-u C-SPC Z" "abcdefg")
               ;; run again by repeat
               ("M-SPC C-x z" "a      b") ("M-SPC C-x z z" "a      b") ("M-SPC C-x z z z" "a      b")
               ("C-e M-/ C-x z" "fo" "foobar" "foobaz") ("C-d C-x z z" "abcdefg") ("M-f C-x z C-d" "ab cd ef gh"))
        do (dolist (insert '(nil t))
             (flet ((run (keys count)
                      (split-text keys (format nil "~{~a~^~%~}" (append (loop repeat count collect line) after)))))
               (let* ((keys (format nil "l ~:[~;i ~]~a" insert (if insert keys (substitute #\i #\Z keys))))
                      (one (run keys 1))
                      (cut (position #\Newline one)))
                 (is string= (format nil "~v@{~a~%~:*~}~*~@[~a~]" 3 (subseq one 0 cut)
                                     (and cut (subseq one (1+ cut))))
                     (format nil "~a~:[~%~;~]" (run (format nil "t t ~a" keys) 3) cut)
                     "~a" keys))))))

(define-modal-test (split selection-made-again-by-repeat-at-every-cursor)
  ;; at cursors typed at, with the selection the command acted on made again at each
  (let ((text (format nil "abcdefgh~%abcdefgh")))
    (is string= (format nil "afgh~%afgh") (split-text "l t i C-SPC C-f C-f C-w C-x z C-g" text))
    (is string= (format nil "ah~%ah") (split-text "l t i C-SPC C-f C-f C-w C-x z z C-g" text))
    (is string= (format nil "  d~%  d") (split-text "l t i M-x s e l e c t - w o r d RET C-w C-x z C-g"
                                                    (format nil "ab c d~%ab c d")))
    ;; recorded keys played again run their own commands
    (is string= (format nil "ah~%ah") (split-text "l t i C-x ( C-d C-d C-x ) C-x e C-x z C-g" text))))

(define-modal-test (split one-undo-takes-back-a-word-tried-at-every-cursor)
  (let ((text (format nil "fo~%fo~%foobar~%foobaz")))
    (is string= text (split-text "A C-g t A C-g M-/ M-/ u" text))
    (is string= text (split-text "A C-g t A M-/ M-/ C-g u" text))
    (is string= text (split-text "A M-/ M-/ C-g u" text))))

(define-modal-test (split undo-after-a-word-tried-takes-back-the-last-command-alone)
  ;; the words tried at the cursors are over once another command runs there
  (let ((text (format nil "fo~%fo~%foobar~%foobaz")))
    (dolist (keys '("C" "h C" "M-SPC" "i x C-g" "i x M-SPC C-g"))
      (is string= (split-text (if (search "M-SPC C-g" keys) "t A M-/ C-g" "t A M-/ C-g") text)
          (session-text (nth-value 1 (run-keys-in-turns (list (format nil "t A M-/ C-g ~a u" keys))
                                                        :text text :mode 'tuatara.defaults::lisp-mode)))
          "~a" keys))))

(defun versions-after-each (steps text)
  "The buffer's version after each of STEPS, key sequences typed one after another in a Lisp buffer holding TEXT,
that before the first of them first."
  (let ((versions '()))
    (flet ((note () (push (tuatara.buffer:buffer-version (tuatara.defaults::current-buffer)) versions)))
      (run-keys-in-turns (cons #'note (loop for step in steps collect step collect #'note))
                         :text text :mode 'tuatara.defaults::lisp-mode))
    (nreverse versions)))

(defun version-string (version)
  "The text of VERSION, a buffer's version."
  (tuatara.text:rope-string (tuatara.text:version-rope version)))

(defun first-undo-gone-wrong (steps versions)
  "The number, text wanted and text found of the first u among STEPS that did not leave the text as it was before
the last change not yet undone, VERSIONS those after each step (VERSIONS-AFTER-EACH); NIL when each did. The words
tried by M-/ one after another are one change."
  (loop with before-changes = '() and trying = nil
        for (before after) on versions
        for step in steps
        for number from 1
        for changed = (not (eq before after))
        do (cond ((string= step "u")
                  (let ((wanted (version-string (if before-changes (pop before-changes) before)))
                        (found (version-string after)))
                    (unless (string= wanted found) (return (list number wanted found)))))
                 ((and changed (not trying)) (push before before-changes))
                 ((and changed (string/= step "M-/")) (push before before-changes)))
           (setf trying (and (string= step "M-/") (or trying changed)))))

(define-modal-test (split random-commands-at-the-cursors-undo-one-by-one)
  ;; commands that go on from their own last run among others that do not, at one to four cursors
  (let ((random (sb-ext:seed-random-state 24)) (text (format nil "fo  a~%fo  b~%fo  c~%fo  d~%foobar~%foobaz")))
    (flet ((steps (choices count) (loop repeat count collect (nth (random (length choices) random) choices)))
           (texts (steps) (mapcar #'version-string (versions-after-each steps text))))
      (loop repeat 150
            for steps = (append '("l") (loop repeat (random 4 random) collect "t")
                                (steps '("M-/" "M-/" "M-/" "M-SPC" "M-SPC" "C" "i x C-g" "h" "l" "u" "t" "DEL") 14))
            do (false (first-undo-gone-wrong steps (versions-after-each steps text)) "~{~a~^ ~}" steps))
      ;; one cursor left of two does what no cursors do, but that undo leaves it where it is: the undos come last
      (loop repeat 100
            for steps = (append (steps '("M-/" "M-/" "M-SPC" "M-SPC" "C" "i x C-g" "h" "l") 10)
                                (loop repeat 8 collect "u"))
            do (is equal (texts (cons "l" steps)) (cddr (texts (list* "l" "t" "DEL" steps))) "~{~a~^ ~}" steps)))))

(define-modal-test (split deletion-takes-the-selection-at-every-cursor)
  ;; in INSERT too, where DEL and <delete> are typed once for all the cursors
  (let ((text (format nil "abcd~%abcd")))
    (dolist (key '("DEL" "<delete>"))
      (is string= (format nil "ad~%ad") (split-text (format nil "l t i C-SPC C-f C-f ~a C-g" key) text) "~a" key)
      (is string= (format nil "aXd~%aXd") (split-text (format nil "l t i C-SPC C-f C-f ~a X C-g" key) text) "~a" key)
      (is string= text (split-text (format nil "l t i C-SPC C-f C-f ~a C-g u" key) text) "~a" key))))

(define-modal-test (split kill-before-the-newest-at-every-cursor)
  ;; a kill made at the cursors, one kill older now, pasted by its number: each cursor its own part again
  (let ((text (format nil "ab~%cd")))
    (is string= text
        (session-text (nth-value 1 (run-keys-in-turns
                                    (list "t i C-k" (lambda () (tuatara.defaults::kill-text "zz" :append nil))
                                          "C-u 2 C-y C-g")
                                    :text text))))))

(define-modal-test (split first-copy-of-a-session-at-every-cursor)
  ;; M-w at the cursors with nothing on the kill ring yet
  (is string= (format nil "abab~%cdcd") (split-text "t i C-SPC C-e M-w C-y C-g" (format nil "ab~%cd"))))

(define-modal-test (split snippet-put-in-whole-at-every-cursor)
  ;; at several cursors a snippet goes in filled in as it gives it, at each, with no field to go through
  (with-snippets (("fundamental-mode" "loop" (format nil "# key: lo~%# --~%for ${1:item} { $1 }")))
    (let ((tuatara.defaults::*modal-editing* t))
      (is string= (format nil "a for item { item }x~%b for item { item }x")
          (split-text "t A SPC l o TAB x C-g" (format nil "a~%b"))))))

(define-modal-test (split empty-item-set-in-again-at-every-cursor)
  ;; TAB again on an empty Org item goes on from where the item was, at each cursor
  (flet ((run (keys)
           (session-text (nth-value 1 (run-keys-in-turns (list keys) :text (format nil "- a~%  - ~%  - ") :point 4
                                                                     :mode 'tuatara.defaults::org-mode)))))
    (is string= (format nil "- a~%  - ~%    - ") (run "t A TAB"))
    (is string= (format nil "- a~%  - ~%- ") (run "t A TAB TAB"))))

;;; Indenting, redoing, banking, and cursors that touch

(defun cursor-states (text turns &key mode crlf)
  "TEXT as it stands after each of TURNS, key sequences typed one after another
on it in MODE, the lines ending in CR LF with CRLF."
  (let ((states '()))
    (with-modal-layer
      (run-keys-in-turns (loop for keys in turns
                               collect keys
                               collect (lambda ()
                                         (push (tuatara.buffer:buffer-string (session-buffer tuatara.command:*editor*))
                                               states)))
                         :text text :mode mode :crlf crlf))
    (reverse states)))

(define-modal-test (split cursors-indent)
  ;; > indents every cursor's line as the mode does, all of it one change
  (let ((before (format nil "(let ((a 1))~%foo~%bar~% a)"))
        (after (format nil "(let ((a 1))~%  foo~%  bar~% a)")))
    (is equal (list after before after)
        (cursor-states before '("j t >" "u" "U") :mode 'tuatara.defaults::lisp-mode)))
  ;; on an empty buffer, and in a read-only one, nothing changes
  (is string= "" (split-text "t >" ""))
  (is string= (format nil "(a~%b)") (first (cursor-states (format nil "(a~%b)") '("C-x C-q t >")
                                                          :mode 'tuatara.defaults::lisp-mode))))

(define-modal-test (split cursors-redo)
  ;; typing and deleting at the cursors are undone and redone at them all, and the cursors stay
  (let* ((text (format nil "abc~%中~cx~%cafe" #\Tab))
         (typed (format nil "XYabc~%XY中~cx~%XYcafe" #\Tab))
         (cut (format nil "Yabc~%Y中~cx~%Ycafe" #\Tab)))
    (is equal (list typed cut typed text typed cut cut)
        (cursor-states text '("t t i X Y C-g" "g h d" "u" "u" "U" "U" "U")))
    (is equal (list cut text cut) (cursor-states text '("t t i X Y C-g g h d" "C-u 2 u" "C-u 2 U")))
    ;; the cursors are there after a redo, to type at again
    (is string= (format nil "ZXYabc~%ZXY中~cx~%ZXYcafe" #\Tab)
        (split-text "t t i X Y C-g u U g h i Z C-g" text)))
  (true (search "Nothing to redo" (split-echo "t U" (format nil "a~%b")))))

(define-modal-test (split cursors-bank-and-unbank)
  (let ((text (format nil "aa~%bb~%cc~%dd")))
    ;; m l banks every cursor's line, for d once the cursors end, the whole lines
    (is string= (format nil "cc~%dd") (split-text "t m l C-g d" text))
    ;; the last line, with no newline, among them
    (is string= (format nil "aa~%bb~%") (split-text "j j t m l C-g d" text))
    ;; m l again takes them all out, and d deletes a character
    (is string= (format nil "a~%bb~%cc~%dd") (split-text "t m l m l C-g d" text))
    ;; m u takes the cursors' lines out and no other: lines 1 to 3 banked, then 2 and 3 released
    (is string= (format nil "bb~%cc~%dd") (split-text "t t m l C-g j t g k k j m u C-g d" text))
    (true (search "Unbanked at 2 cursors (0 banked in all)" (split-echo "t m l m u" text)))))

(define-modal-test (split cursors-that-touch)
  ;; matches that touch are refused, so that no two cursors stand against each other to begin with
  (true (search "Matches touch on line 1" (split-echo "s a RET" "aaa")))
  ;; selections grown until they touch are one cursor, which deletes and types once
  (is string= "a" (split-text "s a RET v l l l d" "abcabc"))
  (is string= "aXbcabc" (split-text "s a RET v l l l i X C-g" "abcabc"))
  ;; matches at the start and the end of the text, the last line with no newline and newlines at both ends
  (is equal (list "Xa b Xa" "a b a") (cursor-states "a b a" '("s a RET i X C-g" "u")))
  (let ((lines (format nil "~%ab~%~%ab")))
    (is equal (list (format nil "~%ab!~%~%ab!") lines) (cursor-states lines '("% s a b RET a ! C-g" "u"))))
  (is equal (list "X中 X中" "中 中") (cursor-states "中 中" '("s 中 RET i X C-g" "u")))
  ;; cursors at the ends of lines, the last with no newline: what is typed goes there, d takes nothing
  (is string= (format nil "ab!~%cd!") (split-text "g l t i ! C-g" (format nil "ab~%cd")))
  (is string= (format nil "ab~%cd") (split-text "g l t d" (format nil "ab~%cd")))
  ;; CR LF line ends stay whole
  (is equal (list (format nil "Xab~%Xcd~%"))
      (cursor-states (format nil "ab~%cd~%") '("t i X C-g") :crlf t))
  ;; in a read-only buffer nothing is typed or deleted
  (is string= (format nil "ab~%cd") (split-text "C-x C-q t d" (format nil "ab~%cd"))))
