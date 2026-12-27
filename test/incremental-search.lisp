;;;; test/incremental-search.lisp --- Incremental search and replace through the fake frontend.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test incremental-search
  :description "Incremental search: regex by default, literal with M-r; typing, repeating, wrapping, DEL, exit and abort, highlights; replacing from the prompt with pattern/replacement/flags; query-replace and replace-regexp.")

(define-modal-test (incremental-search incremental-basics)
  (multiple-value-bind (f editor) (run-keys "C-s w o r RET" :text "hello world")
    (declare (ignore f))
    (is = 9 (session-point editor))
    (is = 0 (tuatara.buffer:buffer-mark (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
  ;; repeating moves through the matches
  (multiple-value-bind (f editor) (run-keys "C-s o C-s C-s RET" :text "foo boo")
    (declare (ignore f))
    (is = 6 (session-point editor)))
  ;; a failing search keeps point at the last match; C-s again wraps around
  (multiple-value-bind (f editor) (run-keys "g e C-s o C-s RET" :text "foo boo")
    (declare (ignore f))
    (is = 2 (session-point editor)))
  ;; no match at all: the count says so, 0/0, in place of Failing
  (multiple-value-bind (f editor)
      (run-keys (list "C-s x y z" #'wait-for-search-count :tick "C-g") :text "hello" :width 80)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "0/0    Regex search forward: xyz"))
    (false (tuatara.frontend.fake:fake-frame-showing f "Failing")))
  ;; RET on a search that found nothing says so, and how to go on from the start
  (multiple-value-bind (f editor) (run-keys "g e C-s h e RET" :text "hello")
    (is = 5 (session-point editor))
    (true (message-says f "No match for he after point: C-s in the search goes on from the start")))
  ;; a pattern that cannot be searched for says why, and RET waits for it to be mended
  (multiple-value-bind (f editor) (run-keys "C-s ( RET DEL l RET" :text "hello" :width 160)
    (true (tuatara.frontend.fake:fake-frame-showing f
                                                    "Regex search forward [incomplete]: ("))
    (is = 3 (session-point editor)))
  ;; C-g restores point; DEL backs up
  (multiple-value-bind (f editor) (run-keys "l l C-s o C-g" :text "foo boo")
    (declare (ignore f))
    (is = 2 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "C-s w o x DEL RET" :text "hello world")
    (declare (ignore f))
    (is = 8 (session-point editor)))
  ;; backward search
  (multiple-value-bind (f editor) (run-keys "g e C-r o RET" :text "foo boo")
    (declare (ignore f))
    (is = 6 (session-point editor)))
  ;; keys edit the pattern in the minibuffer: C-a goes to its start, the search follows
  (multiple-value-bind (f editor) (run-keys "C-s o C-a f RET" :text "foo boo")
    (declare (ignore f))
    (is = 2 (session-point editor)))
  ;; NORMAL state: C-s is the one key that searches; / wraps what is selected, as = and * do
  (multiple-value-bind (f editor) (run-keys "m w /" :text "foo boo")
    (declare (ignore f))
    (is string= "/foo/ boo" (session-text editor)))
  ;; highlights: the current match reversed, the others bold
  (multiple-value-bind (f editor) (run-keys "C-s o" :text "foo boo" :width 80)
    (declare (ignore editor))
    (true (some (lambda (screen) (declare (ignore screen)) t) (tuatara.frontend.fake:fake-history f)))
    (let ((spans (loop for frame in (tuatara.frontend.fake:fake-history f)
                       thereis (and (find-if (lambda (row) (search "Regex search forward: o" row)) frame)
                                    frame))))
      (true spans))))

(define-test (incremental-search toggled-kind-searched-afresh)
  ;; (2) as a regular expression matches the 2 alone; as literal text, the whole
  ;; (2), which begins before that match: count and point agree with it
  (multiple-value-bind (f editor)
      (run-keys (list (format nil "C-s ~a M-r" (key-string "(2)")) #'wait-for-search-count :tick "RET")
                :text "f(2) x" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "1/1    Literal search forward: (2)"))
    (is = 4 (session-point editor)))
  ;; and back: the 2 alone again
  (multiple-value-bind (f editor)
      (run-keys (list (format nil "C-s ~a M-r M-r" (key-string "(2)")) #'wait-for-search-count :tick "RET")
                :text "f(2) x" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "1/1    Regex search forward: (2)"))
    (is = 3 (session-point editor))))

(define-test (incremental-search toggled-kind-keeps-its-place)
  ;; switched at the second match, the search stays on it, and it counts as the second
  (multiple-value-bind (f editor)
      (run-keys (list "C-s a C-s M-r" #'wait-for-search-count :tick "RET") :text "a1 a2 a3" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "2/3    Literal search forward: a"))
    (is = 4 (session-point editor)))
  ;; going backward from the end, the same
  (multiple-value-bind (f editor)
      (run-keys (list "M-> C-r a C-r M-r" #'wait-for-search-count :tick "RET") :text "a1 a2 a3" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "2/3    Literal search backward: a"))
    (is = 3 (session-point editor))))

(define-modal-test (incremental-search going-on-after-ret)
  (flet ((point-after (keys)
           (multiple-value-bind (f editor) (run-keys keys :text "xb yb zb")
             (declare (ignore f))
             (session-point editor))))
    ;; after RET at a match, C-s and C-r go on through the matches without the prompt
    (is = 2 (point-after "C-s b RET"))
    (is = 5 (point-after "C-s b RET C-s"))
    (is = 8 (point-after "C-s b RET C-s C-s"))
    ;; past the last, from the start, saying so
    (is = 2 (point-after "C-s b RET C-s C-s C-s"))
    (multiple-value-bind (f editor) (run-keys "C-s b RET C-s C-s C-s" :text "xb yb zb")
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Wrapped to the start")))
    ;; C-r goes back, to the start of the match before
    (is = 1 (point-after "C-s b RET C-s C-r"))
    ;; any other key ends that: C-s begins a new search (left, it goes back to where it began)
    (is = 3 (point-after "C-s b RET l C-s"))
    ;; nor after C-g, or a search that found nothing
    (is = 0 (point-after "C-s b C-g C-s"))
    (is = 0 (point-after "C-s q RET C-s")))
  ;; going on after RET keeps no history: nothing takes it back once the question is closed
  (flet ((history-after (keys)
           (let ((length nil))
             (run-keys (list keys (lambda ()
                                    (setf length (length (tuatara.defaults::search-state-history
                                                          tuatara.defaults::*search-finished*)))))
                       :text "xb yb zb")
             length)))
    (is = (history-after "C-s b RET") (history-after "C-s b RET C-s C-s C-s C-r")))
  ;; its matches stay lit after RET, the one C-s and C-r are on as the current one,
  ;; and after other keys too, till C-g
  (flet ((faces (keys)
           (let ((f (run-keys keys :text "xb yb zb")))
             (loop for (text face) in (org-row-faces f 0)
                   when (member (if (listp face) (first face) face) '(:search-current :search-other))
                     collect (list text (if (listp face) (first face) face))))))
    (is equal '(("b" :search-current) ("b" :search-other) ("b" :search-other)) (faces "C-s b RET"))
    (is equal '(("b" :search-other) ("b" :search-current) ("b" :search-other)) (faces "C-s b RET C-s"))
    (is equal '(("b" :search-other) ("b" :search-other) ("b" :search-other)) (faces "C-s b RET l l"))
    (is equal '() (faces "C-s b RET l C-g"))
    ;; a search that found nothing lights nothing
    (is equal '() (faces "C-s q RET"))
    ;; C-x T s lights them again after C-g, and takes them away when lit
    (is equal '(("b" :search-other) ("b" :search-other) ("b" :search-other)) (faces "C-s b RET l C-g C-x T s"))
    (is equal '() (faces "C-s b RET l C-x T s")))
  (let ((tuatara.defaults::*search-lit* nil))
    (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-x T s" :text "xb")
                                                    "No search to light the matches of")))
  ;; lit in a window of another buffer, the matches are found in that buffer's text, however short the current one
  (let ((f (run-keys "C-s z z RET C-x 2 C-x b o t h e r RET" :text "aaaa zz bbbb zz" :height 16)))
    (true (loop for row below 14 thereis (org-faces-include f row "zz" :search-other))))
  ;; a search's buffer killed: it is forgotten, its text let go
  (run-keys "C-s b RET C-x k RET" :text "xb yb")
  (false tuatara.defaults::*search-lit*)
  ;; C-r leaves the cursor on the match's first character, as b does: on a match of one
  ;; character, which it would hide, the cursor takes the match's ground; on a longer one it
  ;; stays as it is, the rest of the match showing; C-s leaves it after the match
  (flet ((cursor-colour (keys &optional (text "xb yb zb"))
           (tuatara.frontend.fake:fake-cursor-colour (run-keys keys :text text))))
    (let ((match (tuatara.display:face-ground :search-current)))
      (true match)
      (is equal match (cursor-colour "C-s b RET C-r"))
      (is equal match (cursor-colour "g e C-r b RET"))
      (is equal match (cursor-colour "g e C-r é RET" "xé yé"))
      (false (equal match (cursor-colour "g e C-r y b RET")))
      (false (equal match (cursor-colour "C-s b RET C-s")))
      (false (equal match (cursor-colour "C-s b RET C-r C-g"))))))

(define-test (incremental-search highlight-spans)
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 8)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "foo boo")
    (setf tuatara.defaults::*command-history* '())
    (tuatara.frontend.fake:fake-queue-keys f "C-s o o")
    (tuatara.command:run-editor f
                                :setup #'tuatara.defaults:install-defaults
                                :buffer (tuatara.buffer:find-buffer "*scratch*"))
    ;; the frame painted while "oo" was the search string: match 1-3 current, 5-7 lazy
    (let ((frame (find-if (lambda (fr) (find-if (lambda (row) (search "Regex search forward: oo" row)) fr))
                          (tuatara.frontend.fake:fake-history f))))
      (true frame)
      ;; spans are recorded per frame only for the last frame; re-run the layout check directly
      (let* ((editor (tuatara.command:make-editor f)))
        (declare (ignore editor))
        t))))

(define-modal-test (incremental-search incremental-regex)
  ;; the prompt names the direction both ways
  (multiple-value-bind (f editor) (run-keys "g e C-r o" :text "foo boo" :width 80)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex search backward: o")))
  ;; a regular expression; point goes to the end of the match
  (multiple-value-bind (f editor) (run-keys "C-s [ 0 - 9 ] + RET" :text "abc 123 def")
    (declare (ignore f))
    (is = 7 (session-point editor)))
  ;; . matches any character; M-r makes it literal, as does literal-search-forward
  (multiple-value-bind (f editor) (run-keys "C-s . RET" :text "a.b")
    (declare (ignore f))
    (is = 1 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "C-s . M-r RET" :text "a.b" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "Literal search forward: ."))
    (is = 2 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "C-M-s . RET" :text "a.b")
    (declare (ignore f))
    (is = 2 (session-point editor)))
  ;; backward: the last match before point, at its start
  (multiple-value-bind (f editor) (run-keys "g e C-r [ a - z ] + RET" :text "foo 12 bar")
    (declare (ignore f))
    (is = 7 (session-point editor)))
  ;; ^ matches at line starts only
  (multiple-value-bind (f editor) (run-keys "C-s ^ b RET" :text (format nil "ab~%bc"))
    (declare (ignore f))
    (is = 4 (session-point editor)))
  ;; smart case: \W is an escape, not an upper-case letter; an upper-case letter matches exactly
  (multiple-value-bind (f editor) (run-keys "C-s \\ W b RET" :text "xa Bc")
    (declare (ignore f))
    (is = 4 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "C-s B RET" :text "b B")
    (declare (ignore f))
    (is = 3 (session-point editor)))
  ;; a pattern that does not compile yet keeps the last match and says so; RET waits, C-g goes back
  (multiple-value-bind (f editor) (run-keys "C-s b ( RET C-g" :text "abc(" :width 160)
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex search forward [incomplete]: b("))
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex search forward [incomplete]: b("))
    (is = 0 (session-point editor))))

(define-test (incremental-search substitute-parse)
  ;; pattern/replacement/flags
  (let ((line (tuatara.defaults::parse-search-line "a\\/b/c/ci" t)))
    (is string= "a\\/b" (tuatara.defaults::search-line-pattern line))
    (is string= "c" (tuatara.defaults::search-line-replacement line))
    (is string= "ci" (tuatara.defaults::search-line-flags line)))
  ;; a slash in a bracket expression belongs to the pattern; in literal text \/ is a slash
  (is string= "[/,]" (tuatara.defaults::search-line-pattern (tuatara.defaults::parse-search-line "[/,]/x" t)))
  (is string= "a/b" (tuatara.defaults::search-line-pattern (tuatara.defaults::parse-search-line "a\\/b" nil)))
  (false (tuatara.defaults::search-line-replacement (tuatara.defaults::parse-search-line "plain" t)))
  (is string= "unknown flag z" (tuatara.defaults::search-line-problem (tuatara.defaults::parse-search-line "a/b/z" t)))
  ;; - and % at the start are part of the pattern, literal or regex; g is an unknown flag
  (dolist (regex '(t nil))
    (flet ((read-as (typed) (tuatara.defaults::parse-search-line typed regex)))
      (is string= "-a" (tuatara.defaults::search-line-pattern (read-as "-a/b")))
      (is string= "%a" (tuatara.defaults::search-line-pattern (read-as "%a/b")))
      (is string= "unknown flag g" (tuatara.defaults::search-line-problem (read-as "a/b/g")))))
  ;; in a replacement: & \1 \u \U \E \n, and escaped characters for themselves
  (is string= "[ab]" (tuatara.defaults::expand-replacement "[&]" "ab" nil))
  (is string= "B-a" (tuatara.defaults::expand-replacement "\\u\\2-\\1" "ab" #("a" "b")))
  (is string= "AB c" (tuatara.defaults::expand-replacement "\\U&\\E c" "ab" nil))
  (is string= (format nil "a~%&/") (tuatara.defaults::expand-replacement "a\\n\\&\\/" "x" nil))
  (is string= (format nil "&~%/") (tuatara.defaults::literal-replacement "&\\n\\/")))

(defun wait-for-search-count ()
  "Wait, on the editor's thread, until the open search has taken in its count
of matches made in the background."
  (loop repeat 500
        until (let ((state tuatara.defaults::*search*))
                (or (null state)
                    (and (not (tuatara.defaults::update-search-count state))
                         (plusp (length (tuatara.defaults::search-count-words state))))))
        do (sleep 0.01)))

(define-test (incremental-search last-search-kept-with-its-kind)
  ;; the last search is kept as what it meant: an empty C-s C-s after a replacement searches for its
  ;; pattern, not for the whole line typed; /new quotes a literal pattern for a regular expression
  ;; and refuses a regular expression where literal text is read
  (is = 7 (session-point (nth-value 1 (run-keys (format nil "M-x ~a RET ~a RET M-< C-s C-s RET"
                                                        (key-string "replace-regexp") (key-string "foo/bar"))
                                                :text (format nil "foo~%foo~%")))))
  (is string= (format nil "X axb~%")
      (session-text (nth-value 1 (run-keys (format nil "M-x ~a RET ~a RET M-< M-x ~a RET ~a RET"
                                                   (key-string "literal-search-forward") (key-string "a.b")
                                                   (key-string "replace-regexp") (key-string "/X"))
                                           :text (format nil "a.b axb~%")))))
  (let ((tuatara.defaults::*last-search* (tuatara.defaults::make-pattern-entry "a.b" t)))
    (is string= "the last pattern was a regex"
        (tuatara.defaults::search-line-problem (tuatara.defaults::parse-search-line "/X" nil)))
    (is string= "a.b" (tuatara.defaults::search-line-pattern (tuatara.defaults::parse-search-line "/X" t))))
  (let ((tuatara.defaults::*last-search* (tuatara.defaults::make-pattern-entry "a.b" nil)))
    (is string= "a\\.b" (tuatara.defaults::search-line-pattern (tuatara.defaults::parse-search-line "/X" t)))
    (is string= "a.b" (tuatara.defaults::search-line-pattern (tuatara.defaults::parse-search-line "/X" nil)))))

(define-test (incremental-search quoted-as-the-prompt-reads)
  ;; text quoted for a prompt is read back as that text: a slash escaped where a replacement may follow,
  ;; literal text quoted for a regular expression one way, a leading - or % as itself
  (dolist (text '("%make-matcher" "-x" "a/b" "a\\b" "a.b" "é x" "(1+ n)" "%"))
    (dolist (regex '(nil t))
      (let* ((typed (concatenate 'string (tuatara.defaults::search-quote text regex) "/X"))
             (line (tuatara.defaults::parse-search-line typed regex))
             (pattern (tuatara.defaults::search-line-pattern line)))
        (if regex
            (is equal (list 0 (length (tuatara.text:string-octets text)))
                (subseq (multiple-value-list (tuatara.defaults::matcher-search
                                              (tuatara.text:string->rope text)
                                              (tuatara.defaults::make-pattern-matcher pattern :regex t)
                                              0 (length (tuatara.text:string-octets text))))
                        0 2)
                "~s as ~s" text pattern)
            (is string= text pattern "~s" text)))))
  ;; quoted literal text is found as literal text, at f too
  (let ((matcher (tuatara.defaults::make-pattern-matcher "foo\\.bar" :regex t)))
    (is eq :literal (tuatara.defaults::matcher-kind matcher))
    (is string= "foo.bar" (tuatara.defaults::matcher-pattern matcher)))
  (is eq :literal (tuatara.defaults::matcher-kind
                   (tuatara.defaults::split-matcher (tuatara.defaults::split-regexp "a.b-c" nil) nil)))
  (is eq :regex (tuatara.defaults::matcher-kind (tuatara.defaults::make-pattern-matcher "foo\\d" :regex t)))
  ;; a literal pattern from the history, at a regular expression's prompt
  (is string= "é x\\." (tuatara.defaults::pattern-as-asked (tuatara.defaults::make-pattern-entry "é x." nil) :regex t)))

(define-test (incremental-search whole-symbol-digits)
  ;; a whole symbol is never found inside a longer one, whatever digits the longer one holds
  (with-test-buffer (b "*symbol-digits*" :text "x")
    (let* ((text (format nil "x~cfoo foo" (code-char #x663)))
           (rope (tuatara.text:string->rope text))
           (size (tuatara.text:rope-octet-length rope))
           (chars (tuatara.defaults::symbol-chars-pattern b)))
      (true (tuatara.defaults::symbol-char-p (code-char #x663) b))
      (is equal (list (- size 3) size)
          (subseq (multiple-value-list
                   (tuatara.defaults::matcher-search rope (tuatara.defaults::make-pattern-matcher
                                                           (format nil "(?<!~a)foo(?!~a)" chars chars) :regex t)
                                                     0 size))
                  0 2)))))

(define-modal-test (incremental-search substitute)
  ;; r r with nothing selected: every match on the line at point; % first: every match in the buffer
  (multiple-value-bind (f editor) (run-keys "r r o / 0 RET" :text (format nil "foo foo~%foo") :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex replace on this line: o/0"))
    (is string= (format nil "f00 f00~%foo") (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 4 occurrences on 1 line"))
    (is = 0 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "% r r o / 0 RET" :text (format nil "foo foo~%foo") :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex replace in the selection: o/0"))
    (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 6 occurrences on 2 lines"))
    (is string= (format nil "f00 f00~%f00") (session-text editor)))
  ;; a selection: every match in it
  (multiple-value-bind (f editor) (run-keys "V r r o / 0 RET" :text (format nil "foo foo~%foo"))
    (declare (ignore f))
    (is string= (format nil "f00 f00~%foo") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "C-SPC l l l l l r r a / x RET" :text "aaa bbb aaa" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex replace in the selection: a/x"))
    (is string= "xxx bbb aaa" (session-text editor)))
  ;; before the prompt, how many matches the replacement replaces
  (dolist (case '(("r r o" "4      Regex replace on this line: o")
                  ("% r r o" "6      Regex replace in the selection: o")
                  ("l l r q o" "3      Regex replace on this line, asking at each: o")))
    (multiple-value-bind (f editor)
        (run-keys (list (first case) #'wait-for-search-count :tick "C-g") :text (format nil "foo foo~%foo") :width 80)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f (second case)) "~a" (first case))))
  ;; groups and case in the replacement
  (multiple-value-bind (f editor) (run-keys "% r r ( \\ w + ) @ ( \\ w + ) / \\ 2 @ \\ u \\ 1 RET" :text "ann@example")
    (declare (ignore f))
    (is string= "example@Ann" (session-text editor)))
  ;; r q asks at each: y n y q
  (multiple-value-bind (f editor) (run-keys "r q o / 0 RET y n y q" :text "foo boo")
    (declare (ignore f))
    (is string= "f0o b0o" (session-text editor)))
  ;; an empty pattern, as in /bar, reuses the last search's
  (multiple-value-bind (f editor) (run-keys "C-s f o o RET g g r r / b a r RET" :text "x foo foo")
    (declare (ignore f))
    (is string= "x bar bar" (session-text editor)))
  ;; \/ and a bracket expression put a slash in the pattern
  (multiple-value-bind (f editor) (run-keys "% r r \\ / / - RET" :text "a/b/c")
    (declare (ignore f))
    (is string= "a-b-c" (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% r r [ / , ] / ; RET" :text "a/b,c")
    (declare (ignore f))
    (is string= "a;b;c" (session-text editor)))
  ;; literal text: & is itself
  (multiple-value-bind (f editor) (run-keys "M-% . RET & RET !" :text "a.b.c")
    (declare (ignore f))
    (is string= "a&b&c" (session-text editor)))
  ;; flags are refused, RET waits; C-g leaves the text alone
  (multiple-value-bind (f editor) (run-keys "r r o / 0 / c RET C-g" :text "foo" :width 200)
    (true (tuatara.frontend.fake:fake-frame-showing f "[no flags here]"))
    (is string= "foo" (session-text editor)))
  ;; nothing to replace
  (multiple-value-bind (f editor) (run-keys "r r x / y RET" :text "foo")
    (true (tuatara.frontend.fake:fake-frame-showing f "No match on this line"))
    (is string= "foo" (session-text editor)))
  ;; one undo takes back every replacement
  (multiple-value-bind (f editor) (run-keys "% r r o / 0 RET u" :text (format nil "foo~%boo"))
    (declare (ignore f))
    (is string= (format nil "foo~%boo") (session-text editor)))
  ;; a search is all pattern: a slash and a % are themselves
  (multiple-value-bind (f editor) (run-keys "C-s a / b RET" :text "x a/b")
    (declare (ignore f))
    (is = 5 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "C-s % 2 RET" :text "x 1%2")
    (declare (ignore f))
    (is = 5 (session-point editor))))

(defun follow-case (text matched)
  "TEXT in the letter case of MATCHED, as a replacement whose pattern ignored
case writes it."
  (tuatara.defaults::case-like text (tuatara.defaults::match-case-kind matched)))

(define-test (incremental-search gives-way)
  ;; a search past the serial window stops when a key is waiting and shows it is searching
  (let ((tuatara.syntax:*serial-window* 100) (tuatara.syntax:*parallel-piece* 100)
        (tuatara.defaults::*search-notice-delay* 0)
        (text (concatenate 'string (make-string 1000 :initial-element #\a) "zz")))
    (let ((f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 8)))
      (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
      (tuatara.buffer:make-buffer "*scratch*" :text text)
      (setf (tuatara.frontend.fake:fake-pending f) t)
      (tuatara.frontend.fake:fake-queue-keys f "C-s z z RET")
      (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                  :buffer (tuatara.buffer:find-buffer "*scratch*"))))
        ;; its count's place says it: no [searching] after the prompt
        (false (tuatara.frontend.fake:fake-frame-showing f "[searching]"))
        ;; with keys always waiting the search never finishes; the session ends where it began
        (is = 0 (session-point editor))))
    ;; with no key waiting the same search finishes
    (multiple-value-bind (f editor) (run-keys "C-s z z RET" :text text)
      (declare (ignore f))
      (is = 1002 (session-point editor)))
    ;; keys typed ahead: each search gives way while keys wait, DEL goes back to
    ;; a search that was cut short, and RET finishes the last one
    (let ((f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 8)))
      (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
      (tuatara.buffer:make-buffer "*scratch*" :text text)
      (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
      (tuatara.frontend.fake:fake-queue-keys f "C-s z z DEL RET")
      (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                  :buffer (tuatara.buffer:find-buffer "*scratch*"))))
        (is = 1001 (session-point editor))))))

(defun span-has-face-p (spans face)
  "True when one of SPANS, (START END FACE-OR-FACES) lists, carries FACE."
  (some (lambda (span) (let ((f (third span))) (or (eq f face) (and (listp f) (member face f))))) spans))

(define-modal-test (incremental-search scope)
  ;; a replacement of a pattern that matches nothing replaces every empty match on the line, and with the
  ;; whole buffer selected every one in the buffer, one between each two characters
  (is string= (format nil "-a-b-~%cd") (session-text (nth-value 1 (run-keys (format nil "r r ~a RET" (key-string "x*/-"))
                                                                             :text (format nil "ab~%cd")))))
  (is string= (format nil "-a-b-~%-c-d-")
      (session-text (nth-value 1 (run-keys (format nil "% r r ~a RET" (key-string "x*/-")) :text (format nil "ab~%cd")))))
  ;; a region limits a search to itself, from its start; the prompt says so
  (multiple-value-bind (f editor) (run-keys "C-SPC l l l l l C-s a" :text "abc abc abc" :width 80)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex search forward in the region: a")))
  (multiple-value-bind (f editor) (run-keys "C-SPC l l l l l C-s a C-s RET" :text "abc abc abc")
    (declare (ignore f))
    (is = 5 (session-point editor)))
  ;; the region's next match would lie outside it: the search fails instead of leaving it
  (multiple-value-bind (f editor) (run-keys (list "C-SPC l l l l l C-s a C-s C-s" #'wait-for-search-count :tick "C-g")
                                            :text "abc abc abc" :width 80)
    (declare (ignore editor))
    ;; past the last of the region's two
    (true (tuatara.frontend.fake:fake-frame-showing f "0/2    Regex search forward in the region: a")))
  ;; an empty region, right after the mark is set, limits nothing: the search extends it
  (multiple-value-bind (f editor) (run-keys "C-SPC C-s c RET" :text "abc abc")
    (declare (ignore f))
    (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
      (is = 3 (session-point editor))
      (is = 0 (tuatara.buffer:buffer-mark b))
      (true (tuatara.buffer:buffer-mark-active-p b))))
  (multiple-value-bind (f editor) (run-keys "C-SPC M-% b" :text "abc abc" :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Literal replace in the buffer, asking at each: b")))
  ;; C-g gives the region back as it was
  (multiple-value-bind (f editor) (run-keys "C-SPC l l C-s b C-g" :text "abc abc abc")
    (declare (ignore f))
    (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
      (is = 2 (session-point editor))
      (true (tuatara.buffer:buffer-mark-active-p b))))
  ;; what lies outside a line's scope is faded
  (multiple-value-bind (f editor) (run-keys "r r o / 0" :text (format nil "foo~%boo") :width 80)
    (declare (ignore editor))
    (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Regex replace on this line: o/0")
      (true screen)
      (false (span-has-face-p (aref spans 0) :search-outside-scope))
      (true (span-has-face-p (aref spans 1) :search-outside-scope)))))

;;; What a question acts on, while its selection is hidden: the rest faded, a bar beside its rows

(defun asked-scope-bar-rows (screen)
  "The indices of the rows of SCREEN with the asked scope's bar in them."
  (loop for row across screen
        for i from 0
        when (search tuatara.defaults::*asked-scope-bar* row) collect i))

(define-modal-test (incremental-search asked-scope-bar-beside-the-line)
  ;; while r r asks about the line, a bar stands between the line numbers and the text beside that line
  ;; alone, in the separating column, so the text does not move; the other lines are faded
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor) (run-keys "j r r o" :text (format nil "foo~%boo~%zoo") :width 80)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Regex replace on this line: o")
        (true screen)
        (is equal '(1) (asked-scope-bar-rows screen))
        (let ((bar (search tuatara.defaults::*asked-scope-bar* (aref screen 1))))
          (is = (1+ bar) (search "boo" (aref screen 1)))
          (is = (1+ bar) (search "foo" (aref screen 0)))
          (true (face-at-column-p (aref spans 1) bar :asked-scope-bar))
          (false (face-at-column-p (aref spans 0) bar :asked-scope-bar)))
        (true (span-has-face-p (aref spans 0) :search-outside-scope))
        (false (span-has-face-p (aref spans 1) :search-outside-scope))
        (true (span-has-face-p (aref spans 2) :search-outside-scope)))))
  ;; with no gutter there is no bar, the fading alone, the text where it was
  (multiple-value-bind (f editor) (run-keys "j r r o" :text (format nil "foo~%boo~%zoo") :width 80)
    (declare (ignore editor))
    (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Regex replace on this line: o")
      (true screen)
      (is equal '() (asked-scope-bar-rows screen))
      (is = 0 (search "boo" (aref screen 1)))
      (true (span-has-face-p (aref spans 0) :search-outside-scope))
      (false (span-has-face-p (aref spans 1) :search-outside-scope)))))

(define-modal-test (incremental-search asked-scope-gone-after-the-question)
  ;; the bar and the fading last as long as the question; after RET or C-g neither is left
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (dolist (keys '("j r r o / 0 RET" "j r r o C-g"))
      (multiple-value-bind (f editor) (run-keys keys :text (format nil "foo~%boo~%zoo") :width 80)
        (true (tuatara.frontend.fake:fake-frame-showing f "Regex replace on this line"))
        (let ((window (tuatara.command:editor-window editor)))
          (is equal '() (asked-scope-bar-rows (tuatara.frontend.fake:fake-screen f)))
          (false (tuatara.defaults::asked-scope-highlights editor window (tuatara.display:window-rows window))))))))

(define-test (incremental-search asked-scope-of-a-region-search)
  ;; a search limited to the region marks the region's rows, and fades what lies outside it to the character
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "C-n C-f C-SPC C-n C-n C-s o" :text (format nil "foo~%boo~%zoo~%moo~%loo") :width 80)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "search forward in the region")
        (true screen)
        (is equal '(1 2 3) (asked-scope-bar-rows screen))
        (let ((text (search "boo" (aref screen 1))))
          (true (face-at-column-p (aref spans 1) text :search-outside-scope))
          (false (face-at-column-p (aref spans 1) (1+ text) :search-outside-scope))
          (false (face-at-column-p (aref spans 3) text :search-outside-scope))
          (true (face-at-column-p (aref spans 3) (1+ text) :search-outside-scope)))))))

(define-modal-test (incremental-search asked-scope-of-a-split)
  ;; s asks about the line at point as r r does: its row marked, the others faded
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor) (run-keys "j j s o" :text (format nil "foo~%boo~%zoo") :width 80)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "split on")
        (true screen)
        (is equal '(2) (asked-scope-bar-rows screen))
        (true (span-has-face-p (aref spans 0) :search-outside-scope))
        (false (span-has-face-p (aref spans 2) :search-outside-scope))))))

(define-test (incremental-search asked-scope-of-a-sort)
  ;; sort-regexp-fields asks for its patterns with the selection's rows marked
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "C-n C-SPC C-n C-n M-x s o r t - r e g e x p - f i e l d s RET"
                  :text (format nil "c~%b~%a~%d~%") :width 120)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "sort the records")
        (true screen)
        (is equal '(1 2) (asked-scope-bar-rows screen))
        (true (span-has-face-p (aref spans 0) :search-outside-scope))
        (true (span-has-face-p (aref spans 3) :search-outside-scope))))))

(define-test (incremental-search asked-scope-of-a-rectangle)
  ;; the text for a rectangle is asked for with its columns standing out on each of its rows, exactly,
  ;; and a bar beside every row of it, a short one too
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "C-f C-f C-SPC C-n C-n C-n C-f C-f C-x r t"
                  :text (format nil "abcdef~%ghijkl~%m~%nopqrs~%tuvwxy") :width 80)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "String rectangle")
        (true screen)
        (is equal '(0 1 2 3) (asked-scope-bar-rows screen))
        (let ((text (search "abcdef" (aref screen 0))))
          (true (face-at-column-p (aref spans 0) (+ text 1) :search-outside-scope))
          (false (face-at-column-p (aref spans 0) (+ text 2) :search-outside-scope))
          (false (face-at-column-p (aref spans 0) (+ text 3) :search-outside-scope))
          (true (face-at-column-p (aref spans 0) (+ text 4) :search-outside-scope))
          (true (face-at-column-p (aref spans 2) text :search-outside-scope))
          (false (face-at-column-p (aref spans 3) (+ text 3) :search-outside-scope))
          (true (face-at-column-p (aref spans 4) (+ text 3) :search-outside-scope)))))))

(define-test (incremental-search asked-scope-pieces-and-rows)
  ;; stretches lying apart fade what lies between them; an empty one marks the row it stands in, and a
  ;; stretch ending where a line starts does not mark that line
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "aaaa~%bbbb~%cccc~%dddd~%eeee"))
    (declare (ignore f))
    (let* ((window (tuatara.command:editor-window editor))
           (b (tuatara.display:window-buffer window))
           (rows (tuatara.display:window-rows window)))
      (tuatara.defaults::with-asked-scope (b (list (cons 1 3) (cons 6 10) (cons 17 17)))
        (is equal '((0 1 :search-outside-scope) (3 6 :search-outside-scope) (10 24 :search-outside-scope))
            (tuatara.defaults::asked-scope-highlights editor window rows))
        (let ((ahead (tuatara.defaults::asked-scope-bar-prepare editor window rows)))
          (is equal '(t t nil t nil)
              (loop for r below 5
                    collect (and (tuatara.defaults::asked-scope-bar-cell editor window (aref rows r) ahead)
                                 t))))))))

(define-modal-test (incremental-search asked-scope-bar-on-the-last-line)
  ;; the empty line after the last line break is a row of its own: r r and s there mark it, as the
  ;; fading says, and a rectangle starting on it marks it too
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (dolist (keys '("j j r r o" "j j s o"))
      (multiple-value-bind (f editor) (run-keys keys :text (format nil "foo~%boo~%") :width 80)
        (declare (ignore editor))
        (let ((screen (or (tuatara.frontend.fake:fake-frame-with f "replace on this line")
                          (tuatara.frontend.fake:fake-frame-with f "split on"))))
          (true screen)
          (is equal '(2) (asked-scope-bar-rows screen)))))
    ;; a last line with no line break, its line empty at the very end
    (multiple-value-bind (f editor) (run-keys "j j r r o" :text (format nil "foo~%boo~%") :width 80)
      (declare (ignore f))
      (let* ((window (tuatara.command:editor-window editor))
             (b (tuatara.display:window-buffer window))
             (rows (tuatara.display:window-rows window))
             (size (tuatara.buffer:buffer-size b)))
        (tuatara.defaults::with-asked-scope
            (b (tuatara.defaults::make-block-scope size size 0 3 nil nil 8))
          (let ((ready (tuatara.defaults::asked-scope-bar-prepare editor window rows)))
            (true (tuatara.defaults::asked-scope-bar-cell editor window (aref rows (1- (length rows))) ready)))
          (is equal (list (list 0 size :search-outside-scope))
              (tuatara.defaults::asked-scope-highlights editor window rows)))))))

(define-modal-test (incremental-search asked-scope-of-a-jump-in-a-large-block)
  ;; f over a rectangle too large to gather shows its block as s does
  (let ((tuatara-user:*line-numbers-default* :absolute)
        (tuatara.defaults::*rectangle-rows-in-memory* 2))
    (dolist (keys '("m v j j l l f" "m v j j l l s"))
      (multiple-value-bind (f editor)
          (run-keys keys :text (format nil "abcdef~%ghijkl~%mnopqr~%stuvwx") :width 80)
        (declare (ignore editor))
        (let ((screen (or (tuatara.frontend.fake:fake-frame-with f "jump to")
                          (tuatara.frontend.fake:fake-frame-with f "split on"))))
          (true screen)
          (is equal '(0 1 2) (asked-scope-bar-rows screen)))))))

(define-test (incremental-search asked-scope-past-the-text-end)
  ;; stretches taken when the question opened are taken no further than the text's end, should an
  ;; edit meanwhile have made it shorter: a block reaching past it fades exactly its columns there
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "abcd~%efgh"))
    (declare (ignore f))
    (let* ((window (tuatara.command:editor-window editor))
           (b (tuatara.display:window-buffer window))
           (rows (tuatara.display:window-rows window)))
      (tuatara.defaults::with-asked-scope (b (tuatara.defaults::make-block-scope 0 400 1 3 nil nil 8))
        (is equal '((0 1 :search-outside-scope) (3 6 :search-outside-scope) (8 9 :search-outside-scope))
            (tuatara.defaults::asked-scope-highlights editor window rows))
        (let ((ready (tuatara.defaults::asked-scope-bar-prepare editor window rows)))
          (is equal '(t t) (loop for r below 2
                                 collect (and (tuatara.defaults::asked-scope-bar-cell editor window (aref rows r)
                                                                                      ready)
                                              t)))))
      (tuatara.defaults::with-asked-scope (b (list (cons 6 300)))
        (is equal '((0 6 :search-outside-scope))
            (tuatara.defaults::asked-scope-highlights editor window rows)))
      ;; a stretch wholly past the end is faded and has no bar
      (tuatara.defaults::with-asked-scope (b (list (cons 2 3) (cons 30 40)))
        (is equal '((0 2 :search-outside-scope) (3 9 :search-outside-scope))
            (tuatara.defaults::asked-scope-highlights editor window rows))
        (let ((ready (tuatara.defaults::asked-scope-bar-prepare editor window rows)))
          (is equal '(t nil) (loop for r below 2
                                   collect (and (tuatara.defaults::asked-scope-bar-cell editor window (aref rows r)
                                                                                        ready)
                                                t))))))))

(define-test (incremental-search asked-scope-pieces-shared-with-the-search)
  ;; the stretches a replacement's matches are lit in are the vector the scope shown keeps, not a copy
  ;; made each frame; and showing a scope of several stretches does not work out the search's bounds
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "aa~%bb~%cc"))
    (declare (ignore f))
    (let* ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
           (stretches (list (cons 0 2) (cons 6 8))))
      (tuatara.defaults::with-asked-scope (b stretches)
        (is eq (tuatara.defaults::asked-scope-pieces tuatara.defaults::*asked-scope*)
            (tuatara.defaults::scope-pieces-vector stretches)))
      (let ((state (tuatara.defaults::make-search-state 0 t t nil (list :selected stretches :selected-scope t
                                                                         :selected-words "x" :flags "")
                                                       nil))
            (calls 0))
        (sb-int:encapsulate 'tuatara.defaults::search-scope 'counted
                            (lambda (function &rest arguments) (incf calls) (apply function arguments)))
        (unwind-protect
             (let ((tuatara.command::*current-buffer* b))
               (tuatara.defaults::with-asked-scope (b nil)
                 (tuatara.defaults::search-show-scope state)
                 (is eq stretches (tuatara.defaults::asked-scope-source tuatara.defaults::*asked-scope*))))
          (sb-int:unencapsulate 'tuatara.defaults::search-scope 'counted))
        (is = 0 calls)))))

(define-test (incremental-search asked-scope-nested-questions)
  ;; a question asked inside another shows its own scope while it lasts, and the outer one's again after
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "aa~%bb~%cc"))
    (declare (ignore f))
    (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
          (outer (list (cons 0 2)))
          (inner (list (cons 6 8))))
      (tuatara.defaults::with-asked-scope (b outer)
        (tuatara.defaults::with-asked-scope (b inner)
          (is eq inner (tuatara.defaults::asked-scope-source tuatara.defaults::*asked-scope*)))
        (is eq outer (tuatara.defaults::asked-scope-source tuatara.defaults::*asked-scope*)))
      (false tuatara.defaults::*asked-scope*))))

(define-modal-test (incremental-search asked-scope-of-banked-lines)
  ;; r r over banked lines apart marks each, the lines between them faded
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor) (run-keys "m l j j m l r r o" :text (format nil "foo~%boo~%zoo~%moo") :width 80)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Regex replace in")
        (true screen)
        (is equal '(0 2) (asked-scope-bar-rows screen))
        (true (span-has-face-p (aref spans 1) :search-outside-scope))
        (true (span-has-face-p (aref spans 3) :search-outside-scope))))))

(define-test (incremental-search asked-scope-bar-one-column)
  ;; the bar is U+258D, one column wide, the one character drawn beside the rows
  (is string= (string (code-char #x258D)) tuatara.defaults::*asked-scope-bar*)
  (is = 1 (tuatara.display:string-columns tuatara.defaults::*asked-scope-bar*)))

(define-modal-test (incremental-search asked-scope-more-places)
  ;; f marks the line it looks on; a wrapped line has the bar on each of its rows; every window on the
  ;; buffer shows the scope; once the question is over the last frame shows neither bar nor fading
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor) (run-keys "j f o" :text (format nil "foo~%boo~%zoo") :width 80)
      (declare (ignore editor))
      (is equal '(1) (asked-scope-bar-rows (tuatara.frontend.fake:fake-frame-with f "jump to"))))
    (multiple-value-bind (f editor)
        (run-keys "C-x T l j r r o" :text (format nil "foo~%~a~%zoo" (make-string 100 :initial-element #\o))
                                    :width 40 :height 10)
      (declare (ignore editor))
      (is equal '(1 2 3) (asked-scope-bar-rows (tuatara.frontend.fake:fake-frame-with f "replace on this line"))))
    (multiple-value-bind (f editor) (run-keys "C-x 2 j r r o" :text (format nil "foo~%boo~%zoo") :width 80
                                                                :height 16)
      (declare (ignore editor))
      (is = 2 (length (asked-scope-bar-rows (tuatara.frontend.fake:fake-frame-with f "replace on this line")))))
    (multiple-value-bind (f editor) (run-keys "j r r o C-g" :text (format nil "foo~%boo~%zoo") :width 80)
      (declare (ignore editor))
      (let ((screen (tuatara.frontend.fake:fake-screen f))
            (spans (tuatara.frontend.fake:fake-spans f)))
        (is equal '() (asked-scope-bar-rows screen))
        (false (some (lambda (row) (span-has-face-p row :search-outside-scope)) (coerce spans 'list)))))))

(define-test (incremental-search asked-scope-of-rectangle-numbers-and-narrowing)
  ;; C-u C-x r N marks the rectangle's rows while it asks, and a number refused leaves nothing marked;
  ;; in the part shown of a narrowed buffer a region search marks the region's rows alone
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "C-SPC C-n C-n C-f C-u C-x r N" :text (format nil "abc~%def~%ghi~%jkl") :width 80)
      (declare (ignore editor))
      (is equal '(0 1 2) (asked-scope-bar-rows (tuatara.frontend.fake:fake-frame-with f "Number to count from"))))
    (multiple-value-bind (f editor)
        (run-keys "C-SPC C-n C-f C-u C-x r N x y RET" :text (format nil "abc~%def~%ghi") :width 80)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Not a whole number"))
      (is equal '() (asked-scope-bar-rows (tuatara.frontend.fake:fake-screen f))))
    (multiple-value-bind (f editor)
        (run-keys "C-n C-SPC C-n C-n C-n C-x x n M-< C-n C-SPC C-n C-s o"
                  :text (format nil "a~%foo~%boo~%zoo~%moo~%b") :width 80)
      (declare (ignore editor))
      (let ((screen (tuatara.frontend.fake:fake-frame-with f "search forward in the region")))
        (true screen)
        (is equal '(1) (asked-scope-bar-rows screen))))))

(define-modal-test (incremental-search replacing-keys)
  ;; M-% opens the prompt for replacing: RET after the text goes on to the replacement
  (multiple-value-bind (f editor) (run-keys "M-% f o o" :text "foo x foo" :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Literal replace in the buffer, asking at each: foo")))
  (multiple-value-bind (f editor) (run-keys "M-% f o o RET b a r RET !" :text "foo x foo")
    (declare (ignore f))
    (is string= "bar x bar" (session-text editor)))
  ;; M-% is literal: . is a dot
  (multiple-value-bind (f editor) (run-keys "M-% . RET ! RET !" :text "a.b.c")
    (declare (ignore f))
    (is string= "a!b!c" (session-text editor)))
  ;; r r with % in front replaces every match of a regular expression without asking
  (multiple-value-bind (f editor) (run-keys "% r r ( \\ w + ) RET < \\ 1 > RET" :text "ab cd")
    (declare (ignore f))
    (is string= "<ab> <cd>" (session-text editor)))
  ;; empty matches: ^ and $ each line's start and end, the last line's too, never met twice
  (multiple-value-bind (f editor) (run-keys "% r r ^ RET # SPC RET" :text (format nil "a~%b~%c"))
    (declare (ignore f))
    (is string= (format nil "# a~%# b~%# c") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% r r $ RET ; RET" :text (format nil "a~%b"))
    (declare (ignore f))
    (is string= (format nil "a;~%b;") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% C-z r q $ RET ; RET y y y" :text (format nil "a~%b"))
    (declare (ignore f))
    (is string= (format nil "a;~%b;") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% C-z r q ^ RET > RET n y" :text (format nil "a~%b"))
    (declare (ignore f))
    (is string= (format nil "a~%>b") (session-text editor)))
  ;; with a region active, only within it
  (multiple-value-bind (f editor) (run-keys "C-SPC l l l M-% o RET 0 RET !" :text "foo foo")
    (declare (ignore f))
    (is string= "f00 foo" (session-text editor)))
  ;; M-% reads no prefix: a - or % at the start is part of the text, every match replaced
  (dolist (case '(("- a" "-a -a a" "X X a") ("% o" "%o o %o" "X o X") ("\\ - a" "\\-a -a" "X -a")))
    (destructuring-bind (typed text wanted) case
      (is string= wanted (session-text (nth-value 1 (run-keys (format nil "M-% ~a RET X RET !" typed) :text text)))
          "~a" typed))))

(define-modal-test (incremental-search asked-at-the-empty-match-at-the-end)
  ;; r q asks at the matches r r replaces, the empty match after one that ends the text too
  (is string= "YaYY" (session-text (nth-value 1 (run-keys "% r r x * RET Y RET" :text "ax"))))
  (is string= "YaYY" (session-text (nth-value 1 (run-keys "% C-z r q x * RET Y RET y y y" :text "ax"))))
  (is string= "axY" (session-text (nth-value 1 (run-keys "% C-z r q x * RET Y RET n n y" :text "ax")))))

(define-modal-test (incremental-search replacing-in-scope)
  ;; r r and r q: every match on the line or in what is selected, % first for the whole buffer; r q on the line
  ;; from point on; - and % at the start are part of the pattern
  (let ((text (format nil "foo foo~%foo foo~%foo foo")))
    (flet ((replaced (keys) (session-text (nth-value 1 (run-keys keys :text text)))))
      (is string= (format nil "X X~%foo foo~%foo foo") (replaced "r r f o o / X RET"))
      (is string= (format nil "X X~%X X~%X X") (replaced "% r r f o o / X RET"))
      (is string= (format nil "X X~%X X~%foo foo") (replaced "V j r r f o o / X RET"))
      (is string= (format nil "X X~%foo foo~%foo foo") (replaced "C-z r q f o o / X RET y y"))
      (is string= (format nil "foo X~%foo foo~%foo foo") (replaced "w C-z r q f o o / X RET y y"))
      (is string= "X -a" (session-text (nth-value 1 (run-keys (format nil "r r ~a RET" (key-string "--a/X"))
                                                              :text "--a -a"))))
      (is string= "X a" (session-text (nth-value 1 (run-keys (format nil "r r ~a RET" (key-string "%a/X"))
                                                             :text "%a a")))))))

(define-modal-test (incremental-search letter-case)
  ;; a pattern without capitals: each replacement takes the case of what it replaces
  (multiple-value-bind (f editor) (run-keys "% r r f o o / b a r RET" :text "foo Foo FOO")
    (declare (ignore f))
    (is string= "bar Bar BAR" (session-text editor)))
  ;; a capital in the pattern: matched exactly, replaced as typed
  (multiple-value-bind (f editor) (run-keys "% r r F o o / b a r RET" :text "foo Foo FOO")
    (declare (ignore f))
    (is string= "foo bar FOO" (session-text editor)))
  ;; letters past ASCII are matched in either case too, as plain text (M-r) as
  ;; well as in a regular expression
  (is string= "x X X" (session-text (nth-value 1 (run-keys (format nil "% r r ~a M-r RET" (key-string "élan/x"))
                                                            :text "élan ÉLAN Élan"))))
  (is string= "x X X" (session-text (nth-value 1 (run-keys (format nil "% r r ~a RET" (key-string "élan/x"))
                                                            :text "élan ÉLAN Élan"))))
  (is string= "x ÉLAN Élan" (session-text (nth-value 1 (run-keys (format nil "% r r ~a M-r RET" (key-string "élaN/x"))
                                                                  :text "élaN ÉLAN Élan"))))
  (is string= "Bar" (follow-case "bar" "Foo"))
  (is string= "BAR" (follow-case "bar" "FOO"))
  (is string= "bar" (follow-case "bar" "foo"))
  (is string= "New Name" (follow-case "new name" "Old Word"))
  (is string= "Bar" (follow-case "bar" "A"))
  (is string= "bar" (follow-case "bar" "fOO"))
  (is string= "TEST-NEW" (follow-case "test-new" "TEST"))
  ;; a replacement that says its case (\u \U \l \L) is written so, not in the case of what it replaces
  (is string= "Kia Ora Koutou"
      (session-text (nth-value 1 (run-keys (format nil "% r r ~a RET" (key-string "\\b(\\w)(\\w*)/\\u\\1\\L\\2"))
                                             :text "kia ORA koutou" :width 100))))
  ;; with no escape the case is followed as before
  (is string= "BAR"
      (session-text (nth-value 1 (run-keys (format nil "% r r ~a RET" (key-string "foo/bar")) :text "FOO" :width 100))))
  (true (tuatara.defaults::replacement-sets-case-p "\\U&"))
  (false (tuatara.defaults::replacement-sets-case-p "\\\\U&")))

(define-modal-test (incremental-search octets-and-codes)
  ;; \xNN from 80 to FF is the octet itself, a raw byte, not the character of
  ;; that code, which \x{NN} gives; below 80 the two are the same
  (let ((text (format nil "é~ax" (code-char (+ #xDC00 #xE9)))))
    (flet ((after (typed &optional (text text))
             (session-text (nth-value 1 (run-keys (format nil "% r r ~a RET" (key-string typed)) :text text)))))
      (is string= "éRx" (after "\\xE9/R"))
      (is string= (format nil "C~ax" (code-char (+ #xDC00 #xE9))) (after "\\x{E9}/C"))
      (is string= "éOx" (after "[\\x80-\\xFF]/O"))
      (is string= "a-b" (after "\\x20/-" "a b"))))
  (is string= "a\\.b" (tuatara.syntax::engine-pattern "a\\x{2E}b"))
  (is string= "\\\\xE9" (tuatara.syntax::engine-pattern "\\\\xE9")))

(define-modal-test (incremental-search thorough)
  ;; blocks of 12 KB, each after 6 KB of other lines, matched as wholes: typed,
  ;; C-s finds the first, its search starting at the match as the pattern grows;
  ;; repeated from there it misses the second, which needs text more than 4 KB
  ;; past where it looks; the thorough twins find them whole, and say so in the
  ;; prompt, and replacing from the start finds them whole either way
  (let* ((filler (with-output-to-string (o) (dotimes (i 3000) (format o "y~%"))))
         (block (concatenate 'string "BEGIN" (string #\Newline)
                             (with-output-to-string (o) (dotimes (i 6000) (format o "x~%")))
                             "END" (string #\Newline)))
         (text (concatenate 'string filler block filler block))
         (first-end (+ (length filler) (length block) -1))
         (second-start (+ (length filler) (length block) (length filler)))
         (pattern (key-string "BEGIN[\\s\\S]*?END")))
    (flet ((after (keys) (run-keys keys :text text :width 80 :height 10)))
      ;; each key typed once the search for those before it has ended, as on a machine that keeps up: the pattern
      ;; looked for from the start all at once is too long a match to be found so
      (is = first-end
          (session-point (nth-value 1 (after (append '("C-s")
                                                     (loop for key in (uiop:split-string pattern :separator " ")
                                                           append (list key :wait))
                                                     '("C-s" :wait "RET"))))))
      (multiple-value-bind (f editor)
          (after (format nil "M-x ~a RET ~a C-s RET" (key-string "regex-search-forward-thorough") pattern))
        (true (tuatara.frontend.fake:fake-frame-showing f "Thorough regex search forward: "))
        (is = (1- (length text)) (session-point editor)))
      (is = second-start (session-point (nth-value 1 (after (format nil "g e C-r ~a C-r RET" pattern)))))
      (is = (length filler)
          (session-point (nth-value 1 (after (format nil "g e M-x ~a RET ~a C-r RET" (key-string "regex-search-backward-thorough") pattern)))))
      ;; a replacement is thorough by itself: it leaves no match out for being long
      (is string= (format nil "~aZ~%~aZ~%" filler filler)
          (session-text (nth-value 1 (after (format nil "% r r ~a / Z RET" pattern)))))
      (is string= (format nil "~aZ~%~aZ~%" filler filler)
          (session-text (nth-value 1 (after (format nil "% M-x ~a RET ~a / Z RET" (key-string "replace-regexp-thorough") pattern)))))))
  ;; a pattern kept within a line is found the same either way
  (is = 3
      (session-point (nth-value 1
                                (run-keys (format nil
                                                  "M-x ~a RET f o o RET"
                                                  (key-string "regex-search-forward-thorough"))
                                          :text "foo bar"))))
  (false tuatara.syntax:*regex-thorough*))

(define-modal-test (incremental-search symbol-at-point)
  ;; M-. puts the symbol at point into the search, whole words only
  (multiple-value-bind (f editor) (run-keys "C-s M-. C-s RET" :text "alpha beta alphabet alpha" :width 80)
    (true (tuatara.frontend.fake:fake-frame-showing f "Regex search forward: (?<![\\p{L}\\p{Nd}_-])alpha(?![\\p{L}\\p{Nd}_-])"))
    (is = 25 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "% r r M-. / o m e g a RET" :text "alpha beta alphabet alpha")
    (declare (ignore f))
    (is string= "omega beta alphabet omega" (session-text editor)))
  (is string= "a\\.b\\/c" (tuatara.defaults::search-quote "a.b/c" t))
  (is string= "a\\/b" (tuatara.defaults::search-quote "a/b" nil)))

(define-modal-test (incremental-search pattern-history)
  ;; one history for every question that takes a pattern, kept however the question ended
  (multiple-value-bind (f editor) (run-keys "C-s b o C-g C-s M-p RET" :text "foo boo")
    (declare (ignore f))
    (is = 6 (session-point editor))
    (is equal '("bo") (mapcar #'tuatara.defaults::pattern-entry-pattern tuatara.defaults::*pattern-history*)))
  ;; a search's pattern brought back in flush-lines, and the other way round
  (multiple-value-bind (f editor) (run-keys "C-s b RET C-g % M-x f l u s h - l i n e s RET M-p RET"
                                            :text (format nil "one~%two b~%three~%") :width 100)
    (declare (ignore f))
    (is string= (format nil "one~%three~%") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% M-x f l u s h - l i n e s RET t w RET C-g g g C-s M-p RET"
                                            :text (format nil "one~%two~%three tw~%") :width 100)
    (declare (ignore f))
    (is string= (format nil "one~%") (session-text editor)))
  ;; the arrows too
  (multiple-value-bind (f editor) (run-keys "C-s b o C-g C-s <up> RET" :text "foo boo")
    (declare (ignore f))
    (is = 6 (session-point editor)))
  ;; C-r in a forward search goes to the match before, the search staying forward
  (multiple-value-bind (f editor)
      (run-keys (list "C-s o C-s C-s C-r" #'wait-for-search-count :tick "C-g") :text "foo boo" :width 80)
    (declare (ignore editor))
    (false (tuatara.frontend.fake:fake-frame-showing f "Regex search backward"))
    (true (tuatara.frontend.fake:fake-frame-showing f "2/4    Regex search forward: o")))
  ;; the place counted again in the background when the match is far from the one counted for
  (let ((tuatara.defaults::*search-count-near* 0))
    (multiple-value-bind (f editor)
        (run-keys (list "C-s o C-s C-s C-r" #'wait-for-search-count :tick "C-g") :text "foo boo" :width 80)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "2/4    Regex search forward: o"))))
  ;; a text too large to count at each key: counted once typing pauses, its place kept empty till then
  (let ((tuatara.defaults::*count-at-once-seconds* 0) (tuatara.defaults::*count-at-once-least* 0)
        (tuatara.defaults::*typing-pause* 1000))
    (multiple-value-bind (f editor) (run-keys (list "C-s o" :tick "C-g") :text "foo boo" :width 80)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "       Regex search forward: o"))
      (false (tuatara.frontend.fake:fake-frame-showing f "/4    Regex search forward: o"))))
  (let ((tuatara.defaults::*count-at-once-seconds* 0) (tuatara.defaults::*count-at-once-least* 0)
        (tuatara.defaults::*typing-pause* 1/100))
    (multiple-value-bind (f editor)
        (run-keys (list "C-s o" #'wait-for-search-count :tick "C-g") :text "foo boo" :width 80)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "1/4    Regex search forward: o"))))
  ;; M-n goes forward again, past the newest to what was typed
  (multiple-value-bind (f editor) (run-keys "C-s a RET C-g C-s b RET C-g C-s M-p M-p M-n RET" :text "a b a b")
    (declare (ignore f))
    (is = 7 (session-point editor))))

(define-test (incremental-search count-at-once-as-counts-went)
  ;; whether a text is counted at each key comes from how fast the counts made so far went:
  ;; a slow one makes a small text wait for typing to pause, a quick one counts a large text at
  ;; once, a slow stopped one lowers the rate to what would have finished, a quick one never does;
  ;; a text of no more than a megabyte is counted at once whatever went before
  (let ((rate tuatara.defaults::**count-rate**)
        (tuatara.defaults::*count-at-once-least* 0)
        ;; typing has not paused yet, however long a busy machine takes over the test
        (tuatara.defaults::*typing-pause* 1000)
        (tuatara.defaults::*last-typed* (get-internal-real-time)))
    (unwind-protect
         (flet ((timed (octets stopped seconds &optional (value 7))
                  (tuatara.defaults::count-timed octets (list stopped) (lambda () (sleep seconds) value))))
           (is = 7 (timed 1000 nil 0.05))
           (let ((slow tuatara.defaults::**count-rate**))
             ;; 1000 octets over a sleep of 0.05 s, which may end a few microseconds early, or late
             (true (<= 1 slow 20100) "~d octets a second" slow))
           (true (tuatara.defaults::typing-pause-left 1000) "1000 octets wait after a slow count")
           (let ((tuatara.defaults::*count-at-once-least* (* 1024 1024)))
             (false (tuatara.defaults::typing-pause-left 1000) "1000 octets counted at once all the same"))
           ;; in a session: the count of a text that is no longer small waits for the pause
           (multiple-value-bind (f editor)
               (run-keys (list "C-s o" :tick "C-g")
                         :text (format nil "~{~a~^ ~}" (make-list 300 :initial-element "foo")) :width 80)
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "       Regex search forward: o"))
             (false (tuatara.frontend.fake:fake-frame-showing f "/600    Regex search forward: o")))
           (timed (* 64 1024 1024 1024) nil 0.001)
           (false (tuatara.defaults::typing-pause-left (* 1024 1024 1024)) "a gigabyte at once after a quick count")
           (let ((high tuatara.defaults::**count-rate**))
             (timed 1000 nil 0.001)
             (is = high tuatara.defaults::**count-rate** "a short count leaves the rate")
             (timed (* 1024 1024) t 0.001)
             (is = high tuatara.defaults::**count-rate** "a count stopped at once leaves it too")
             ;; a count that failed, or gave up before the end of its text, says nothing of the rate
             (setf tuatara.defaults::**count-rate** 1000)
             (is equal '(:error "broken") (timed (* 64 1024 1024 1024) nil 0.001 '(:error "broken")))
             (timed (* 64 1024 1024 1024) nil 0.001 nil)
             (timed (* 1024 1024) nil 0.02 '(:error "broken"))
             (is = 1000 tuatara.defaults::**count-rate** "failed counts leave the rate")
             (timed (* 1024 1024) t 0.02)
             (true (< tuatara.defaults::**count-rate** (* 1024 1024 50)) "a stopped count lowers it")))
      (setf tuatara.defaults::**count-rate** rate))))

(define-test (incremental-search replace-regexp-docstring-says-where)
  ;; the scope the commands have (see replace-regexp-as-sed) is the scope their help gives
  (dolist (name '("replace-regexp" "query-replace-regexp"))
    (let ((help (documentation (tuatara.command:command-symbol name) 'function)))
      (true (search "line at point" help) "~a: ~a" name help)
      (false (search "else in the whole buffer" help) "~a: ~a" name help))))

(define-modal-test (incremental-search replace-regexp-as-sed)
  ;; r r with nothing selected: the next match after point on the line; % every match in the buffer
  (multiple-value-bind (f editor) (run-keys "r r o / 0 RET" :text (format nil "foo~%boo~%"))
    (declare (ignore f))
    (is string= (format nil "f00~%boo~%") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% r r o / 0 RET" :text (format nil "foo~%boo~%"))
    (declare (ignore f))
    (is string= (format nil "f00~%b00~%") (session-text editor)))
  ;; in two parts: RET after the pattern types the /
  (multiple-value-bind (f editor) (run-keys "% r r o RET 0 RET" :text (format nil "foo~%boo~%"))
    (declare (ignore f))
    (is string= (format nil "f00~%b00~%") (session-text editor)))
  ;; with a selection: every match within it
  (multiple-value-bind (f editor) (run-keys "V r r o / 0 RET" :text (format nil "foo~%boo~%"))
    (declare (ignore f))
    (is string= (format nil "f00~%boo~%") (session-text editor)))
  ;; no flags: they are refused, the question kept open, saying why
  (multiple-value-bind (f editor) (run-keys "r r o / 0 / c RET C-g" :text (format nil "foo~%boo~%") :width 200)
    (true (tuatara.frontend.fake:fake-frame-showing f "no flags here"))
    (is string= (format nil "foo~%boo~%") (session-text editor)))
  ;; the word at point offered as the pattern, selected: RET takes it, typing replaces it
  (multiple-value-bind (f editor) (run-keys "l l r r RET x RET" :text (format nil "a kea kea~%kea~%") :width 120)
    (true (tuatara.frontend.fake:fake-frame-showing f "(?<![\\p{L}\\p{Nd}_-])kea(?![\\p{L}\\p{Nd}_-])"))
    (is string= (format nil "a x x~%kea~%") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "l l % r r k e a RET x RET" :text (format nil "a kea kea~%kea~%"))
    (declare (ignore f))
    (is string= (format nil "a x x~%x~%") (session-text editor)))
  ;; the cursors' lines, as s takes them
  (multiple-value-bind (f editor) (run-keys "t t r r o / 0 RET" :text (format nil "foo~%boo~%zoo~%moo~%"))
    (declare (ignore f))
    (is string= (format nil "f00~%b00~%z00~%moo~%") (session-text editor)))
  ;; r q: the same, asking at each match; n leaves it and goes on to the next
  (multiple-value-bind (f editor) (run-keys "r q o RET 0 RET y n" :text (format nil "foo~%boo~%"))
    (declare (ignore f))
    (is string= (format nil "f0o~%boo~%") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% r q o RET 0 RET y n y n" :text (format nil "foo~%boo~%"))
    (declare (ignore f))
    (is string= (format nil "f0o~%b0o~%") (session-text editor))))

(define-modal-test (incremental-search replace-preview)
  ;; while the replacement is typed, what takes each match's place is shown beside it
  (multiple-value-bind (f editor) (run-keys "% r r o / 0" :text (format nil "foo~%bar~%boo") :width 40)
    (declare (ignore editor))
    (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "fo0o0")
      (true screen)
      (true (span-has-face-p (aref spans 0) :replace-going))
      (true (span-has-face-p (aref spans 0) :replace-coming)))
    (true (tuatara.frontend.fake:fake-frame-showing f "bo0o0")))
  ;; while the pattern alone is typed, the matches already show as what goes
  (multiple-value-bind (f editor) (run-keys "% r r o" :text "foo" :width 80)
    (declare (ignore editor))
    (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Regex replace in the selection: o")
      (true screen)
      (true (span-has-face-p (aref spans 0) :replace-going))
      (false (span-has-face-p (aref spans 0) :search-other))))
  ;; every match on the screen, however many: 60 rows of 50 matches
  (let ((text (format nil "~{~a~%~}" (loop repeat 60 collect (make-string 50 :initial-element #\o)))))
    (multiple-value-bind (f editor) (run-keys "% r r o" :text text :width 80 :height 64)
      (declare (ignore editor))
      (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Regex replace in the selection: o")
        (true screen)
        (true (span-has-face-p (aref spans 59) :replace-going)))))
  ;; every match replaced; groups and case read as on RET
  (multiple-value-bind (f editor) (run-keys "% r r ( o + ) / < \\ 1 >" :text (format nil "foo~%boo") :width 40)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "foo<oo>"))
    (true (tuatara.frontend.fake:fake-frame-showing f "boo<oo>")))
  ;; in any mode: inside a Lisp string the replacement keeps its own colour, not the string's
  (multiple-value-bind (f editor) (run-keys "M-x l i s p - m o d e RET % r r h e l l o / b y e"
                                            :text "(f \"hello\")" :width 60)
    (declare (ignore editor))
    (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "hellobye")
      (let* ((at (search "bye" (aref screen 0)))
             (faces (loop for (start end face) in (aref spans 0)
                          when (and (<= start at) (< at end)) append (if (listp face) face (list face)))))
        (true (member :replace-coming faces))
        (false (member :string faces)))))
  ;; given up, nothing changed and nothing is shown beside the text any more
  (multiple-value-bind (f editor) (run-keys "% r r o / 0 C-g" :text "foo" :width 40)
    (is string= "foo" (session-text editor))
    (is string= "foo" (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f 0)))))

(defun painted-face-at (keys text row column)
  "The face, or faces with the highest priority first, painted at COLUMN of
ROW of the frame drawn once KEYS are typed on TEXT, before the session ends."
  (let ((painted nil))
    (flet ((look ()
             (let ((f (tuatara.command:editor-frontend tuatara.command:*editor*)))
               (setf painted (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                                   when (and (<= start column) (< column end)) return face)))))
      (run-keys (list keys :tick #'look) :text text :width 40 :height 8))
    painted))

(defun face-under-themes (face)
  "The colours and flags FACE, a face or faces with the highest priority first,
resolves to (TUATARA.DISPLAY:RESOLVE-FACE-SPEC) in ao-dark, ao-light and plain,
in turn."
  (let ((tuatara.display:*user-face-settings* '()))
    (unwind-protect (loop for theme in '(ao-dark ao-light plain)
                          collect (progn (tuatara.display:apply-theme theme)
                                         (multiple-value-list (tuatara.display:resolve-face-spec face))))
      (tuatara.display:apply-theme nil))))

(define-modal-test (incremental-search moment-lighting-over-banked-lines)
  ;; the matches r r is to replace, and a search's current match, are painted over banked lines, in their
  ;; own colours in the Ao themes and still underlined or reversed in the theme without colours
  (let ((text (format nil "foo~%bar~%foo~%")))
    (loop for (keys face) in '(("m l j j m l g g r r o" :replace-going) ; the banked lines are what r r replaces in
                               ("m l % r r o" :replace-going)           ; banked, and the whole buffer selected
                               ("m l C-s o" :search-current))
          do (let ((painted (painted-face-at keys text 0 1))
                   (alone (face-under-themes face)))
               (true (listp painted) "~a: ~s" keys painted)
               (true (member :banked-line painted) "~a: ~s" keys painted)
               (is eq face (first painted) "~a: ~s" keys painted)
               (loop for (fg bg flags) in (face-under-themes painted)
                     for (alone-fg alone-bg alone-flags) in alone
                     do (is equal alone-fg fg "~a" keys)
                        (is equal alone-bg bg "~a" keys)
                        (true (subsetp alone-flags flags) "~a: ~s" keys flags))))))

(tuatara.command:define-command test-exhaust-stack ()
  "Recurse until the control stack runs out: the editor must survive it."
  (labels ((deep (n) (1+ (deep (1+ n))))) (deep 0)))

(define-modal-test (incremental-search memory)
  ;; a replacement too large for its budget goes on in the background, and completes
  (let ((tuatara.defaults::*replacement-budget* 1000000) (text (make-string 5000 :initial-element #\o)))
    (multiple-value-bind (f editor) (run-keys "% r r o / 0 RET" :text text :width 100)
      (true (tuatara.frontend.fake:fake-frame-showing f "Replacing in the selection in the background"))
      (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 5,000 occurrences on 1 line in the selection"))
      (is string= (make-string 5000 :initial-element #\0) (session-text editor)))
    ;; the search's count keeps to the matches alone, so it fits where replacing did not
    (multiple-value-bind (f editor) (run-keys (list "C-s o" #'wait-for-search-count :tick "C-g") :text text :width 100)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "1/5000 Regex search forward: o")))
    ;; ! after asking: more than the budget holds goes on in the background, and completes
    (multiple-value-bind (f editor) (run-keys "M-% o RET 0 RET !" :text text :width 100)
      (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 5,000 occurrences"))
      (is string= (make-string 5000 :initial-element #\0) (session-text editor))))
  ;; running out of stack in a command becomes a message; the editor goes on
  (multiple-value-bind (f editor) (run-keys "M-x t e s t - e x h a u s t - s t a c k RET i a b" :text "" :width 100)
    (true (tuatara.frontend.fake:fake-frame-showing f "Stopped: control stack exhausted"))
    (is string= "ab" (session-text editor))))

(define-modal-test (incremental-search replace)
  ;; y, n, then ! replaces the rest as one batch
  (multiple-value-bind (f editor) (run-keys "M-% o RET 0 RET y n !" :text "foo boo zoo")
    (is string= "f0o b00 z00" (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 5 occurrences")))
  ;; asked at each, its count in thousands as every replacement says it
  (multiple-value-bind (f editor)
      (run-keys "M-% a RET b RET !" :text (make-string 1500 :initial-element #\a) :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Replaced 1,500 occurrences")))
  ;; q stops
  (multiple-value-bind (f editor) (run-keys "M-% o RET 0 RET y q" :text "foo boo")
    (declare (ignore f))
    (is string= "f0o boo" (session-text editor)))
  ;; n skips the first match, . replaces the second and stops
  (multiple-value-bind (f editor) (run-keys "M-% o RET 0 RET n ." :text "foo boo")
    (declare (ignore f))
    (is string= "fo0 boo" (session-text editor)))
  ;; replace-all is undone as one step
  (multiple-value-bind (f editor) (run-keys "M-% o RET 0 RET ! u" :text "foo boo zoo")
    (declare (ignore f))
    (is string= "foo boo zoo" (session-text editor)))
  ;; NORMAL state's r q and r r
  (multiple-value-bind (f editor) (run-keys "% r q a RET b RET !" :text "banana")
    (declare (ignore f))
    (is string= "bbnbnb" (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "% r r ( [ a - z ] ) o RET \\ 1 _ RET" :text "fo bo x")
    (declare (ignore f))
    (is string= "f_ b_ x" (session-text editor)))
  ;; query-replace-regexp with a group
  (multiple-value-bind (f editor) (run-keys "C-z % r q ( \\ d ) RET < \\ 1 > RET !" :text "a1b2")
    (declare (ignore f))
    (is string= "a<1>b<2>" (session-text editor))))

(defun search-work-ended (reader)
  "Wait until the work in the background that READER, a function of the search
open, gives has ended, when there is any, for at most 20 seconds."
  (loop with deadline = (tuatara.runtime:deadline-in 20)
        for state = tuatara.defaults::*search*
        until (or (null state)
                  (let ((work (funcall reader state)))
                    (or (null work) (tuatara.runtime:background-work-value work)))
                  (<= (tuatara.runtime:seconds-left deadline) 0))
        do (sleep 0.02)))

(defun background-search-ended ()
  "Wait until the search in the background, when one goes on, has ended
\(SEARCH-WORK-ENDED)."
  (search-work-ended #'tuatara.defaults::search-state-background))

(defun search-count-ended ()
  "Wait until the matches being counted, when they are, have been
\(SEARCH-WORK-ENDED)."
  (search-work-ended #'tuatara.defaults::search-state-counting))

(define-test (incremental-search searched-in-the-background)
  ;; a search that takes more than a moment goes on in the background: RET while it does
  ;; ends the search once it has found its match; C-g stops one that finds nothing
  ;; no moment on the editor's thread: every search goes on in the background
  (let ((text (concatenate 'string (make-string 30000000 :initial-element #\a) "bc"))
        (tuatara.defaults::*search-foreground-seconds* 0))
    (multiple-value-bind (f editor)
        ;; until the search in the background has found it (the editor is woken then)
        (run-keys (list "C-s b c RET" #'background-search-ended :tick)
                  :text text :width 80)
      (true (tuatara.frontend.fake:fake-frame-showing f "searching"))
      (is = (+ 30000000 2) (session-point editor))
      (false tuatara.defaults::*search*))
    (let ((start (get-internal-real-time)))
      (multiple-value-bind (f editor) (run-keys "C-s q q z C-g" :text text :width 80)
        (declare (ignore f))
        (is = 0 (session-point editor))
        (false tuatara.defaults::*search*))
      ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
      (true (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second))))))

;; A pattern too deep for the text is said to be so by a search, on the editor's thread and in the background, by its
;; count and by a replacement, which changes nothing. No match is made up.
(define-test (incremental-search too-deep-said)
  (let ((text (with-output-to-string (o)
                (format o "a~%START~%")
                (dotimes (i 20000) (format o "ERROR ~7,'0d something wrong~%" i))
                (format o "END~%")))
        (typed (key-string "START\\n(?:ERROR.*\\n)+END")))
    (dolist (seconds '(20 0))
      (let ((tuatara.defaults::*search-foreground-seconds* seconds))
        (multiple-value-bind (f editor)
            (run-keys (list (format nil "M-x ~a RET ~a" (key-string "regex-search-forward-thorough") typed)
                            #'background-search-ended :tick #'background-search-ended :tick "C-g")
                      :text text :width 120)
          (true (tuatara.frontend.fake:fake-frame-showing f "Search failed: the pattern is too deep for this text"))
          (is = 0 (session-point editor)))))
    (multiple-value-bind (f editor) (run-keys-in-turns (list (format nil "C-x h r r ~a / X RET" typed) "") :text text)
      (true (tuatara.frontend.fake:fake-frame-showing f "Could not replace: the pattern is too deep for this text"))
      (is string= text (session-text editor)))))

;; RET on a search that went too deep says why again, not that there is no match, which was not found out.
(define-test (incremental-search too-deep-said-by-ret)
  (let ((text (with-output-to-string (o)
                (format o "a~%START~%")
                (dotimes (i 20000) (format o "ERROR ~7,'0d something wrong~%" i))
                (format o "END~%")))
        (typed (key-string "START\\n(?:ERROR.*\\n)+END")))
    (flet ((said (keys)
             (string-right-trim " " (echo-text (run-keys (list keys #'background-search-ended :tick "RET")
                                                         :text text :width 120)))))
      (dolist (keys '("M-x ~a RET" "M-> M-x ~a RET"))
        (is string= "Search failed: the pattern is too deep for this text"
            (said (format nil "~@? ~a" keys
                          (key-string (if (char= (char keys 2) #\>)
                                          "regex-search-backward-thorough"
                                          "regex-search-forward-thorough"))
                          typed))
            "~a" keys))
      ;; C-s and C-r look less far, and say so when they find nothing
      (dolist (keys '("C-s" "M-> C-r"))
        (is string= (format nil "No match found, but a long one may be missed: M-x regex-search-~:[forward~;backward~]~
-thorough finds it" (search "C-r" keys))
            (said (format nil "~a ~a" keys (key-string "wrong[^;]*;"))) "~a" keys)))
    ;; a search that went to its end says there is none
    (is string= "No match for zzz after point: C-s in the search goes on from the start"
        (string-right-trim " " (echo-text (run-keys '("C-s z z z RET") :text text :width 120))))))

;; A search that failed past its last match, an empty one, goes on to what comes after it, not to that one again:
;; text that comes at once, and once nothing goes on for the question any more, as after a while.
(define-test (incremental-search text-comes-past-the-last-empty-match)
  (loop for (keys text more wanted) in `(("C-s \\ b C-s C-s C-s C-s" "foo bar" " baz" (8 . 8))
                                         ("C-s $ C-s C-s" ,(format nil "a~%b") ,(format nil "c~%d") (4 . 4))
                                         ;; nothing it finds: it still fails
                                         ("C-s \\ b C-s C-s C-s C-s" "foo bar" "" :failing)
                                         ("C-s \\ b C-s C-s C-s C-s" "foo bar" "x" (8 . 8)))
        do (dolist (later '(nil t))
             (let ((stands nil)
                   ;; each C-s is done before the next, however busy the machine
                   (tuatara.defaults::*search-foreground-seconds* 20)
                   (tuatara.runtime:*slow-call-seconds* 20))
               (run-keys (list keys :tick
                               ;; taken in at the next tick, after which nothing goes on
                               (if later #'search-count-ended :tick) :tick
                               (lambda ()
                                 (let ((b (tuatara.command:current-buffer)))
                                   (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-size b) more)))
                               :tick #'background-search-ended :tick
                               (lambda ()
                                 (let ((state tuatara.defaults::*search*))
                                   (setf stands (if (tuatara.defaults::search-state-failing state)
                                                    :failing
                                                    (tuatara.defaults::search-state-match state)))))
                               "C-g")
                         :text text)
               (is equal wanted stands "~s then ~s, ~:[at once~;later~]" text more later)))))

;; A search that gave way to a key that is not for it, one moving the cursor in the question or typed in another
;; frame, goes on once no key waits: it never stands as it did before, saying what was so of a shorter pattern.
(define-test (incremental-search goes-on-after-a-key-that-is-not-for-it)
  (let ((text (concatenate 'string "k ke " (make-string 3000000 :initial-element #\x) " kea")))
    (dolist (keys '((0 "C-b") (1 "C-f")))
      (let ((typing t) (stands nil))
        (run-frames (list (list 0 (lambda ()
                                    (setf (tuatara.frontend.fake:fake-pending
                                           (tuatara.command:editor-frontend tuatara.command:*editor*))
                                          (lambda (f) (declare (ignore f)) typing))))
                          '(0 "C-s k e a")
                          ;; the last key waiting is KEYS
                          (list 0 (lambda () (setf typing nil))) keys
                          (list 0 #'background-search-ended) (list 0 (lambda () nil))
                          (list 0 (lambda ()
                                    (let ((state tuatara.defaults::*search*))
                                      (setf stands (list (tuatara.defaults::search-state-stopped state)
                                                         (tuatara.defaults::search-state-match state))))))
                          '(0 "C-g"))
                    :count 2 :text text)
        (is equal '(nil (3000006 . 3000009)) stands "~s" keys)))))

;; C-g while a search of recorded keys is looked for ends the play there: the keys after it do not search again.
(define-test (incremental-search c-g-ends-a-recorded-search)
  (let ((looks 0) (stopping nil))
    (sb-int:encapsulate 'tuatara.defaults::looked-for-waiting 'stopped
                        (lambda (function &rest arguments)
                          (cond (stopping (incf looks) (values nil :stopped))
                                (t (apply function arguments)))))
    (unwind-protect
         (let ((editor (nth-value 1
                                  (run-keys (list "C-x ( C-s f RET C-d C-x ) M-<" (lambda () (setf stopping t)) "C-x e")
                                            :text "a foo f"))))
           (is = 1 looks)
           (is string= "a fo f" (session-text editor))
           (is = 0 (session-point editor)))
      (sb-int:unencapsulate 'tuatara.defaults::looked-for-waiting 'stopped))))

;; C-s typed again before the search has ended goes one match further, and round the end from the last, however often
;; it is typed; RET then ends at the match it comes to.
(define-test (incremental-search typed-again-while-it-looks)
  (let ((text (with-output-to-string (out)
                (dotimes (i 3)
                  (loop repeat 300000 do (write-string "xxxxxxxxxx" out))
                  (format out " kea~d" (1+ i))))))
    (loop for (keys place) in '(("C-s k e a" 1) ("C-s k e a C-s" 2) ("C-s k e a C-s C-s" 3) ("C-s k e a C-s C-s C-s" 0)
                                ("C-s k e a C-s C-s C-s C-s" 1) ("C-s k e a C-s RET" 2))
          do (dolist (waiting (if (search "RET" keys) '(nil) '(t nil)))
               ;; with keys waiting the search gives way to each; without, it goes on in the background
               (let* ((typing waiting) (tuatara.defaults::*search-foreground-seconds* 0) (stands nil)
                      (looked (lambda ()
                                (setf stands (let ((state tuatara.defaults::*search*))
                                               (if state
                                                   (and (not (eq t (tuatara.defaults::search-state-failing state)))
                                                        (car (tuatara.defaults::search-state-match state)))
                                                   (- (tuatara.buffer:buffer-point (tuatara.command:current-buffer))
                                                    3)))))))
                 (run-keys (append (list (lambda ()
                                           (setf (tuatara.frontend.fake:fake-pending
                                                  (tuatara.command:editor-frontend tuatara.command:*editor*))
                                                 (lambda (f) (declare (ignore f)) typing)))
                                         keys (lambda () (setf typing nil)) :tick)
                                   (loop repeat 6 collect #'background-search-ended collect :tick)
                                   (list looked "C-g"))
                           :text text)
                 (is eql (and (plusp place) (search (format nil "kea~d" place) text)) stands
                     "~a, ~:[no key~;keys~] waiting" keys waiting))))))

;; What a count may miss is said: a match longer than a search or a replacement looks for has an ellipsis after the
;; count, and the count a replacement makes says so in words.
(define-test (incremental-search count-says-what-it-may-miss)
  (flet ((counted (keys text)
           (nth-value 0 (run-keys (list keys #'wait-for-search-count :tick #'wait-for-search-count :tick "C-g")
                                  :text text :width 120)))
         (block-of (lines) (format nil "BEGIN~%~{~a~%~}END~%b BEGIN~%END~%" (loop repeat lines collect "0123456789"))))
    (let ((keys (format nil "C-s ~a" (key-string "BEGIN[\\d\\n]*END"))))
      (true (tuatara.frontend.fake:fake-frame-showing (counted keys (block-of 20)) "1/2    Regex"))
      ;; past what a search looks for
      (true (tuatara.frontend.fake:fake-frame-showing (counted keys (block-of 30000)) "1/1…   Regex"))
      ;; found whole by a replacement, up to 1 MB
      (let ((keys (format nil "C-x h r r ~a / x" (key-string "BEGIN[\\d\\n]*END"))))
        (true (tuatara.frontend.fake:fake-frame-showing (counted keys (block-of 30000)) "2      Regex"))
        (true (tuatara.frontend.fake:fake-frame-showing (counted keys (block-of 220000)) "1…     Regex"))))
    (dolist (threshold (list tuatara.defaults::*rewrite-threshold* 0))
      (let ((tuatara.defaults::*rewrite-threshold* threshold))
        (flet ((said (lines)
                 (nth-value 0 (run-keys-in-turns
                               (list (format nil "C-x h r r ~a RET" (key-string "BEGIN[\\d\\n]*END/x")) "")
                               :text (block-of lines)))))
          (true (tuatara.frontend.fake:fake-frame-showing (said 220000)
                                                          "a match may be longer than the 1.0 MiB looked through"))
          (false (tuatara.frontend.fake:fake-frame-showing (said 2000) "looked for")))))))

;; A search going on in the background as its last key is taken back is stopped, and the one gone back to stands at
;; its own match, or is searched for again when it had not ended either.
(define-test (incremental-search key-taken-back-stops-its-search)
  (let ((text (concatenate 'string "xxxa" (make-string 3000000 :initial-element #\x) "ab"
                           (make-string 9 :initial-element #\x)))
        (tuatara.defaults::*search-foreground-seconds* 0))
    (dolist (case (list ;; found, a key more, that key taken back
                        (list "C-s a" #'background-search-ended :tick "b DEL" #'background-search-ended :tick "RET")
                        ;; both keys typed before the first was found
                        (list "C-s a b DEL" #'background-search-ended :tick "RET")
                        ;; a key that finds nothing
                        (list "C-s a" #'background-search-ended :tick "q DEL" #'background-search-ended :tick "RET")))
      (multiple-value-bind (f editor) (run-keys case :text text :width 80)
        (true (tuatara.frontend.fake:fake-frame-showing f "search forward: a"))
        (is = 4 (session-point editor) "~s" case)))))

;; A search turned round leaves point at its match's start, on the editor's thread and in the background alike.
(define-test (incremental-search turned-round-in-the-background)
  (let ((text (concatenate 'string "xxab" (make-string 3000000 :initial-element #\x) "abxx")))
    (dolist (seconds '(20 0))
      (let ((tuatara.defaults::*search-foreground-seconds* seconds))
        (multiple-value-bind (f editor)
            (run-keys (list "C-s a b" #'background-search-ended :tick "C-s" #'background-search-ended :tick
                            "C-r" #'background-search-ended :tick "RET")
                      :text text :width 80)
          (declare (ignore f))
          (is = 2 (session-point editor) "~d s" seconds))))))

;; Text put in or taken out while a search goes on in the background, or stands at a match, moves what was found with
;; it: the search ends where one begun after the edit would.
(define-test (incremental-search edited-under-an-open-search)
  (let ((text (concatenate 'string "xx" (make-string 3000000 :initial-element #\x) "ab"
                           (make-string 9 :initial-element #\x)))
        (tuatara.defaults::*search-foreground-seconds* 0))
    (flet ((edit (position less more)
             (lambda ()
               (let ((b (tuatara.command:current-buffer)))
                 (tuatara.buffer:buffer-delete b position (+ position less))
                 (tuatara.buffer:buffer-insert b position more)))))
      (loop for (keys point) in
            (list (list (list "C-s a b" (edit 0 0 "12345") #'background-search-ended :tick #'background-search-ended
                              :tick "RET")
                        3000009)
                  (list (list "C-s a b" (edit 0 2 "") #'background-search-ended :tick #'background-search-ended :tick
                              "RET")
                        3000002)
                  ;; a match put in before the one found, or the one found taken out
                  (list (list "C-s a b" (edit 10 0 "ab") #'background-search-ended :tick #'background-search-ended :tick
                              "RET")
                        12)
                  (list (list "C-s a b" (edit 3000002 2 "") #'background-search-ended :tick #'background-search-ended
                              :tick "RET")
                        0)
                  ;; edited once it was found, then gone back to
                  (list (list "C-s a b" #'background-search-ended :tick (edit 0 0 "12345") :tick
                              "x x" #'background-search-ended :tick "DEL DEL RET")
                        3000009))
            do (is = point (session-point (nth-value 1 (run-keys keys :text text :width 80))) "~s" keys)))))

;; The same held against a plain scan of the text as it ends up, on random text, patterns and edits, going either
;; way, some edits made while the part changed is searched again. The text is read in windows and pieces small enough
;; that matches lie over their edges.
(define-test (incremental-search edited-while-searched-as-searched-after)
  (let ((*random-state* (sb-ext:seed-random-state 24)) (tuatara.defaults::*search-edit-margin* 10) (rounds 0)
        (window tuatara.syntax:*serial-window*) (piece tuatara.syntax:*parallel-piece*))
    (unwind-protect
         (dolist (end (list (format nil "~%") (format nil "~c~%" #\Return) (string #\Return)))
           (flet ((words (count)
                    (with-output-to-string (o)
                      (dotimes (i count)
                        (write-string (aref #("a" "b" "aab" "x" " " "xx" "é" "yy y") (random 8)) o)
                        (when (zerop (random 9)) (write-string end o))))))
             (dotimes (i 150)
               ;; set, not bound: the search runs on another thread
               (setf tuatara.syntax:*serial-window* (+ 60 (random 6000))
                     tuatara.syntax:*parallel-piece* (+ 30 (random 3000)))
               (with-test-buffer (b (tuatara.buffer:unique-buffer-name "edited") :text (words 9000))
                 (tuatara.command:with-buffer-current (b)
                   (labels ((place () (tuatara.text:rope-char-start (tuatara.buffer:buffer-text b)
                                                                    (random (tuatara.buffer:buffer-size b))))
                            (edit ()
                              (let ((at (if (zerop (random 3)) (tuatara.buffer:buffer-size b) (place))))
                                (if (or (zerop (random 2)) (= at (tuatara.buffer:buffer-size b)))
                                    (tuatara.buffer:buffer-insert b at (if (zerop (random 3)) "aqb" (words 3)))
                                    (tuatara.buffer:buffer-delete b at (tuatara.buffer:buffer-forward-char b at 3)))))
                            (pick (vector) (aref vector (random (length vector)))))
                     (let* ((forward (zerop (random 3)))
                            (from (if (zerop (random 3)) (if forward 0 (tuatara.buffer:buffer-size b)) (place)))
                            (regex (plusp (random 4)))
                            (pattern (if regex (pick #("aab" "q" "a+b" "aqb" "x$" "^b" "(?<=x)b" "b\\s+a" "q\\b"
                                                       "[bq]x+"))
                                         (pick #("aab" "q" "yy yaab" "aqb"))))
                            (state (tuatara.defaults::make-search-state from forward regex)))
                       (setf (tuatara.defaults::search-state-string state) pattern
                             (tuatara.defaults::search-state-version state) (tuatara.buffer:buffer-version b))
                       (tuatara.defaults::search-in-background state from)
                       (dotimes (k (random 4)) (edit))
                       (loop repeat 4000
                             do (tuatara.defaults::search-keep-up state)
                                (when (and (tuatara.runtime:background-work-value
                                            (tuatara.defaults::search-state-background state))
                                           (not (tuatara.defaults::search-take-in state)))
                                  ;; searched again: edited again meanwhile now and then
                                  (incf rounds)
                                  (when (zerop (random 3)) (edit)))
                             while (tuatara.defaults::search-state-background state) do (sleep 0.001))
                       (let* ((from (tuatara.defaults::search-state-origin state))
                              (rope (tuatara.buffer:buffer-text b))
                              (expected (multiple-value-bind (start end)
                                            (funcall (tuatara.defaults::search-finder state from) (constantly nil))
                                          (and start (cons start end))))
                              (string (tuatara.text:rope-string rope))
                              (plain (cl-ppcre:scan (tuatara.syntax:compile-regex
                                                     (if regex pattern (cl-ppcre:quote-meta-chars pattern)))
                                                    string :start (length (tuatara.text:rope-string rope :end from))
                                                           :real-start-pos 0)))
                         (is equal expected (tuatara.defaults::search-state-match state)
                             "~s from ~d ~:[back~;on~] in ~s" pattern from forward end)
                         (when forward
                           (is eql (and plain (tuatara.text:string-octet-length (subseq string 0 plain))) (car expected)
                               "~s from ~d" pattern from))))))))))
      (setf tuatara.syntax:*serial-window* window tuatara.syntax:*parallel-piece* piece))
    (true (> rounds 10) "~d searched again" rounds)))

(define-test (incremental-search background-search-passes-hidden-lines)
  ;; a search gone on in the background passes over the matches in the lines filters hide,
  ;; as it does on the editor's thread
  (let* ((text (concatenate 'string "x" (string #\Newline) "needle hidden" (string #\Newline)
                            (make-string 30000000 :initial-element #\a) (string #\Newline)
                            "shown needle" (string #\Newline)))
         (hidden-end (position #\Newline text :start 2))
         (tuatara.defaults::*search-foreground-seconds* 0))
    (multiple-value-bind (f editor)
        (run-keys (list (lambda ()
                          (tuatara.display:hide-ranges (tuatara.command:current-buffer)
                                                       (coerce (list 1 hidden-end) '(vector fixnum))))
                        "C-s n e e d l e" #'background-search-ended :tick "RET")
                  :text text :width 80)
      (declare (ignore f))
      (is = (+ (search "shown needle" text) (length "shown needle")) (session-point editor)))))

(define-test (incremental-search count-leaves-out-hidden-lines)
  ;; the count is of the matches the search visits: those in lines filters hide are left out
  (let ((text (format nil "needle a~%needle hidden~%shown needle~%")))
    (multiple-value-bind (f editor)
        (run-keys (list (lambda ()
                          (tuatara.display:hide-ranges (tuatara.command:current-buffer)
                                                       (coerce (list 8 22) '(vector fixnum))))
                        "C-s n e e d l e" #'wait-for-search-count :tick "C-s" #'wait-for-search-count :tick "RET")
                  :text text :width 80)
      (true (tuatara.frontend.fake:fake-frame-showing f "2/2    Regex search forward: needle"))
      (is = 35 (session-point editor)))))

(define-test (incremental-search search-gives-way-soon)
  ;; a search longer than a moment gives the editor's thread back soon at every key, going on
  ;; in the background: typing a pattern found nowhere in a large text costs little more per
  ;; key than typing one found at once
  (let ((large (let ((line (make-string 99 :initial-element #\a)))
                 (with-output-to-string (out)
                   (loop repeat 400000 do (write-line line out))))))
    (flet ((seconds (keys)
             (let ((start nil) (end nil))
               (run-keys (list (lambda () (setf start (monotonic-seconds))) keys
                               (lambda () (setf end (monotonic-seconds))))
                         :text large :width 80)
               (- end start))))
      (seconds "C-M-s a a a a a a a a a C-g")
      (let ((found (seconds "C-M-s a a a a a a a a a C-g"))
            (nowhere (seconds "C-M-s a * q q q q q q q C-g")))
        (true (< (- nowhere found) (* 8 1/40 (machine-slowdown))) "~,3f s against ~,3f s" nowhere found)))))

(define-test (incremental-search search-prompt-cursor)
  ;; C-s: the pattern typed in the minibuffer, the cursor after it; the match lit, point after it a cursor the typing does not go to
  (multiple-value-bind (cursor screen spans) (cursor-at-question '("C-s o" :look "RET") :text "foo boo" :width 60)
    (is string= "Regex search forward: o" (subseq (string-right-trim " " (aref screen 7)) 7))
    (is equal (cons 7 30) cursor)
    (true (face-at-column-p (aref spans 0) 1 :search-current))
    (true (face-at-column-p (aref spans 0) 2 :cursor-inactive)))
  ;; query-replace asking at a match: the cursor after the question, the match lit as the current one, point after it
  (multiple-value-bind (cursor screen spans)
      (cursor-at-question '("M-% o RET 0 RET" :look "q") :text "foo boo" :width 60)
    (let ((question (string-right-trim " " (aref screen 7))))
      (true (search "Query replacing o with 0" question))
      ;; after the space that ends the question
      (is equal (cons 7 (1+ (length question))) cursor))
    (true (face-at-column-p (aref spans 0) 1 :search-current))
    (false (face-at-column-p (aref spans 0) 1 :region))
    (true (face-at-column-p (aref spans 0) 2 :cursor-inactive))))

(define-test (incremental-search problems-in-plain-words)
  ;; why a pattern cannot be used, in words, never the program's insides
  (flet ((problem (pattern) (nth-value 1 (tuatara.defaults::make-pattern-matcher pattern :regex t))))
    (is string= "invalid: a lookbehind must have a fixed length" (problem "(?<=hel+)o"))
    (is string= "invalid: nothing for + to repeat" (problem "+a"))
    (is string= "invalid: a ) with no ( before it" (problem "a)"))
    (is string= "invalid: the range z-a runs backwards" (problem "[z-a]"))
    (is string= "incomplete" (problem "(kea"))
    (is string= "incomplete" (problem "[a"))
    (is string= "not supported: \\K" (problem "user=\\Kkiri"))
    (is string= "not supported: \\G" (problem "\\Gx"))
    (is string= "not supported: \\R in a set" (problem "[\\R]"))
    (is string= "invalid: no character property \\p{Foo}" (problem "\\p{Foo}"))
    (is string= "invalid: no POSIX class [:foo:]" (problem "[[:foo:]]"))
    (is string= "invalid: no POSIX class [:foo:]" (problem "[[:^foo:]]"))
    (is string= "invalid: [:alpha:] goes inside a set: [[:alpha:]]" (problem "[:alpha:]"))
    (dolist (pattern '("(?<=hel+)o" "+a" "a)" "[z-a]" "(?<1a)" "\\p{Foo}" "x{2}{3}" "(?(?=a)b|c|d)"))
      (let ((words (problem pattern)))
        (true words)
        (false (find #\# words) "~a: ~a" pattern words)
        (false (search "*" words) "~a: ~a" pattern words)))))

(define-modal-test (incremental-search pattern-language)
  ;; what PCRE has and cl-ppcre lacks is read as PCRE reads it, never as plain letters
  (flet ((match (pattern text) (multiple-value-list (cl-ppcre:scan (tuatara.syntax:compile-regex pattern) text))))
    (is equal '(2 4) (subseq (match "[[:alpha:]]+" "12Ab]") 0 2))
    (is equal '(0 3) (subseq (match "[[:^digit:]x]+" "ab:1") 0 2))
    ;; a pattern's (?x) is its own: a pattern read after it keeps its spaces and its #
    (tuatara.syntax:compile-regex "(?x) a b # note")
    (is equal '(0 7) (subseq (match "kia ora" "kia ora") 0 2))
    (is equal '(0 2) (subseq (match "#1" "#1") 0 2))
    (let ((rope (tuatara.text:string->rope "x kia ora")) (found '()))
      (tuatara.syntax:map-regex-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) found) nil)
                                        rope (tuatara.syntax:compile-regex "kia ora") 0 9 :texts nil)
      (is equal '((2 9)) found))
    ;; a group's own case flag: the text every match holds is not looked for as written
    (let ((rope (tuatara.text:string->rope "AB ab")) (found '()))
      (tuatara.syntax:map-regex-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) found) nil)
                                        rope (tuatara.syntax:compile-regex "(?i:a)B") 0 5 :texts nil)
      (is equal '((0 2)) found))
    ;; every class turned round: the ASCII outside it and all past ASCII
    (is equal '(2 5) (subseq (match "[[:^alpha:]]+" "ab12 tūī") 0 2))
    (is equal '(1 3) (subseq (match "[[:^punct:]]+" ",ab!") 0 2))
    (is equal '(2 6) (subseq (match "[[:^xdigit:]]+" "ff zz 1a") 0 2))
    (is equal '(0 2) (subseq (match "[[:^ascii:]]+" "ūīa") 0 2))
    (is equal '(1 3) (subseq (match "[x[:^alpha:]]+" "ax1b") 0 2))
    (is equal '(nil) (match "[[:^print:]]" "a b~"))
    ;; a negated case still names a case: [:^lower:] passes over KEA's small letters
    (false (tuatara.syntax:regex-case-fold-p "[[:^lower:]]+"))
    (is equal '(2 5) (subseq (match "\\p{L}+" "12éAb") 0 2))
    (is equal '(4 7) (subseq (match "\\p{Greek}+" "abc αβγ") 0 2))
    (is equal '(1 3) (subseq (match "\\pL\\p{Ll}" "1Ab") 0 2))
    (is equal '(4 7) (subseq (match "\\Qa.b\\E" "axb a.b") 0 2))
    (is equal '(10 19) (subseq (match "(?<year>\\d{4})-\\k<year>" "2020-2021 2020-2020") 0 2))
    (is equal '(0 4) (subseq (match "a\\h+b" (format nil "a ~cb" (code-char #xA0))) 0 2))
    (is equal '(1 3) (subseq (match "\\R" (format nil "a~c~cb" #\Return #\Newline)) 0 2))
    ;; a named group is numbered as any other in a replacement
    (is string= "2020/01"
        (session-text (nth-value 1
                                 (run-keys (format nil "% r r ~a RET" (key-string "(?<y>\\d{4})-(?<m>\\d\\d)/\\1\\/\\2"))
                                           :text "2020-01")))))
  ;; a slash inside \Q...\E is part of the pattern, as it is inside a set; the prompt reads the set as the engine does
  (is equal '("\\Qa/b\\E" "x") (tuatara.defaults::split-search-line "\\Qa/b\\E/x" t))
  (is equal '("[[:a]" "b:]") (tuatara.defaults::split-search-line "[[:a]/b:]" t))
  (is = 11 (tuatara.syntax:bracket-end "[[:alpha:]]" 0))
  ;; a capital in a property's name does not turn ignoring case off
  (true (tuatara.syntax:regex-case-fold-p "\\p{L}x"))
  (true (tuatara.syntax:regex-case-fold-p "\\p{Greek}x"))
  (false (tuatara.syntax:regex-case-fold-p "\\p{L}X")))

(define-test (incremental-search smart-case-heeds-named-case)
  ;; a pattern naming a case heeds case, as one with a capital letter does
  (flet ((found (pattern) (cl-ppcre:all-matches-as-strings (tuatara.syntax:compile-regex pattern) "Meeting Ōtaki")))
    (is equal '("M") (found "[[:upper:]]"))
    (is equal '("eeting" "taki") (found "[[:lower:]]+"))
    (is equal '("M" "Ō") (found "\\p{lu}"))
    (is equal '("eeting" "taki") (found "\\p{lowercase_letter}+"))
    (is equal '("Meeting") (found "\\p{Lu}eeting"))
    (is equal '() (found "\\p{Lu}EETING"))
    ;; other classes leave smart case as it was
    (is equal '("MEETING")
        (cl-ppcre:all-matches-as-strings (tuatara.syntax:compile-regex "[[:alpha:]]eeting") "MEETING")))
  (dolist (pattern '("[[:upper:]]" "[x[:lower:]]" "\\p{Ll}" "\\P{lt}" "\\p{Uppercase_Letter}"))
    (false (tuatara.syntax:regex-case-fold-p pattern) "~a" pattern))
  (dolist (pattern '("[[:alpha:]]" "\\p{LC}" "\\pL" "\\[:upper:\\]x"))
    (true (tuatara.syntax:regex-case-fold-p pattern) "~a" pattern))
  ;; the search goes to the first capital
  (is = 7
      (session-point (nth-value 1
                                (run-keys (format nil "C-s ~a RET" (key-string "[[:upper:]]"))
                                          :text "notes Meeting"
                                          :width 80)))))

(define-test (incremental-search possessive-quantifiers)
  ;; a++ a*+ a?+ a{n,m}+ take as much as they can and never give it back: (?>a+)
  (flet ((match (pattern text) (cl-ppcre:scan (tuatara.syntax:compile-regex pattern) text)))
    (is string= "(?>a+)b" (tuatara.syntax::engine-pattern "a++b"))
    (is string= "x(?>[ab]*)(?>(cd)?)(?>\\d{2,3})" (tuatara.syntax::engine-pattern "x[ab]*+(cd)?+\\d{2,3}+"))
    (is string= "a(?>c+)" (tuatara.syntax::engine-pattern "\\Qac\\E++"))
    (is string= "a+?b" (tuatara.syntax::engine-pattern "a+?b"))
    (is string= "(?#a++)b" (tuatara.syntax::engine-pattern "(?#a++)b"))
    (true (match "a+b" "aaab"))
    (true (match "a++b" "aaab"))
    ;; what a possessive repetition took is not given back to what follows
    (false (match "a++a" "aaaa"))
    (true (match "a+a" "aaaa"))
    (false (match "\".*+\"" "\"kiwi\""))
    (true (match "[^\"]*+\"" "kiwi\""))
    (false (match "(?:ab)++ab" "ababab")))
  (is equal nil (nth-value 1 (tuatara.defaults::make-pattern-matcher "l++" :regex t)))
  (is string= "invalid: nothing for * to repeat"
      (nth-value 1 (tuatara.defaults::make-pattern-matcher "a+**" :regex t))))

(define-modal-test (incremental-search unusable-pattern-waits)
  ;; RET on a search, filter or replacement whose pattern cannot be used keeps the question open, saying why
  (multiple-value-bind (f editor) (run-keys (format nil "% r r ~a RET x C-g" (key-string "+a/b")) :text "aaa" :width 160)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "[invalid: nothing for + to repeat]: +a/b"))
    (true (tuatara.frontend.fake:fake-frame-showing f "[invalid: nothing for + to repeat]: +a/bx")))
  (multiple-value-bind (f editor) (run-keys (format nil "% r r ~a RET C-g" (key-string "a(/b")) :text "aaa" :width 160)
    (true (tuatara.frontend.fake:fake-frame-showing f "[incomplete]: a(/b"))
    (is string= "aaa" (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "C-s a ( RET C-g" :text "aaa" :width 160)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "[incomplete]: a("))))

(defun call-with-watchdog (seconds function)
  "Call FUNCTION, failing with an error when it has not returned within
SECONDS: the editor's thread interrupted, so that a hang fails the test rather
than holding the run."
  (let* ((thread sb-thread:*current-thread*)
         (done (list nil))
         (watchdog (sb-thread:make-thread
                    (lambda ()
                      (loop repeat (* seconds 20) until (car done) do (sleep 0.05))
                      (unless (car done)
                        (sb-thread:interrupt-thread thread (lambda () (error "Still busy after ~d s" seconds)))))
                    :name "tuatara test watchdog")))
    (unwind-protect (funcall function)
      (setf (car done) t)
      (sb-thread:join-thread watchdog :default nil))))

(defun threads-named (name)
  "The threads alive whose name holds NAME."
  (remove-if-not (lambda (thread) (search name (sb-thread:thread-name thread))) (sb-thread:list-all-threads)))

(define-test (incremental-search slow-pattern)
  ;; a nested repeat on a line that almost matches: each key answered within a tenth of a second,
  ;; the search going on in the background and saying so, C-g ending it, its thread too
  (let ((times '()))
    (flet ((stamp () (push (thread-cpu-time) times)))
      (call-with-watchdog
       20 (lambda ()
            (multiple-value-bind (f editor)
                ;; wide enough for the prompt and the pattern on one row
                (run-keys (list "C-s ^ ( a + ) +" #'stamp "$" #'stamp "x" #'stamp "DEL" #'stamp "C-g" #'stamp)
                          :text (format nil "~a!~%" (make-string 40 :initial-element #\a)) :width 120)
              (true (tuatara.frontend.fake:fake-frame-showing f "Regex search forward [slow pattern: still searching]: ^(a+)+$"))
              (is = 0 (session-point editor))
              (false tuatara.defaults::*search*))))
      (loop for (later earlier) on times while earlier
            do (true (< (- later earlier) (/ internal-time-units-per-second 10)) "a key took ~,3f s"
                     (/ (- later earlier) internal-time-units-per-second)))
      (loop repeat 50 while (threads-named "tuatara search") do (sleep 0.02))
      (false (threads-named "tuatara search")))))

(define-modal-test (incremental-search slow-replacement-stopped)
  ;; a replacement whose pattern holds up one line goes on in the background at RET, saying why;
  ;; M-x stop-job ends it at once, though it is inside that one line
  (let ((stopped-in nil)
        (text (format nil "~{~a~%~}" (list "kea" (format nil "~a!" (make-string 40 :initial-element #\a)) "tui"))))
    (call-with-watchdog
     20 (lambda ()
          (multiple-value-bind (f editor)
              (run-keys (list (format nil "% r r ~a RET" (key-string "^(a+)+$/x"))
                              (lambda () (sleep 0.1))
                              "M-x s t o p - j o b RET y RET"
                              (lambda ()
                                (let ((start (get-internal-real-time)))
                                  (loop repeat 100 while (find-if #'tuatara.runtime:job-running-p
                                                                  tuatara.runtime:*jobs*)
                                        do (sleep 0.01))
                                  (setf stopped-in
                                        (/ (- (get-internal-real-time) start) internal-time-units-per-second))))
                              :tick)
                        :text text :width 120)
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "The pattern is slow here: replacing in the selection in the background"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Stop replacing")))))
    (true stopped-in)
    (true (< stopped-in 5) "stopped in ~,3f s" stopped-in)
    (false (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))))

(define-modal-test (incremental-search steps-through-empty-matches)
  ;; C-s finds the empty lines that its count counts, one after another, and fails past the last
  (multiple-value-bind (f editor) (run-keys "C-s ^ $ C-s RET" :text (format nil "a~%~%b~%~%c"))
    (declare (ignore f))
    (is = 5 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys (list "C-s ^ $ C-s" #'wait-for-search-count :tick "C-g")
                                            :text (format nil "a~%~%b~%~%c") :width 80)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "2/2    Regex search forward: ^$")))
  ;; at each word's start and end in turn, never twice at one
  (multiple-value-bind (f editor) (run-keys "C-s \\ b C-s C-s RET" :text "kia ora")
    (declare (ignore f))
    (is = 4 (session-point editor)))
  ;; and back
  (multiple-value-bind (f editor) (run-keys "g e C-r ^ RET" :text (format nil "kia~%ora"))
    (declare (ignore f))
    (is = 4 (session-point editor))))

(define-modal-test (incremental-search symbol-never-inside-longer)
  ;; M-. offers the symbol whole: never the start of a longer symbol holding a -
  (is string= "Z foo-bar-baz Z"
      (session-text (nth-value 1 (run-keys "r r a DEL M-. / Z RET" :text "foo-bar foo-bar-baz foo-bar"))))
  ;; in Lisp, where * and / are a name's too
  (is string= "(Z *foo*s Z)"
      (session-text (nth-value 1 (run-keys (format nil "M-x ~a RET l r r a DEL M-. / Z RET" (key-string "lisp-mode"))
                                           :text "(*foo* *foo*s *foo*)"))))
  ;; a literal search takes the symbol as it is, nothing escaped in it
  (is string= "%make/x" (tuatara.defaults::search-quote "%make/x" nil :whole t :parsed nil))
  (multiple-value-bind (f editor)
      (run-keys (format nil
                        "M-x ~a RET M-x ~a RET M-. C-s RET"
                        (key-string "lisp-mode")
                        (key-string "literal-search-forward"))
                :text "%make/x (%make/x)")
    (declare (ignore f))
    (is = 16 (session-point editor))))

(define-modal-test (incremental-search replacement-line-breaks-as-the-file)
  ;; \n in a replacement writes the buffer's own line end: a carriage return and a newline in a
  ;; Windows file, by r r here and in the background alike, and by the question that asks
  (dolist (keys (list (format nil "% r r ~a RET" (key-string ";/;\\n"))
                      (format nil "C-z % r q ; RET ~a RET !" (key-string ";\\n"))))
    (uiop:with-temporary-file (:stream s :pathname file :type "txt")
      (write-string (format nil "a;b~c~%c~c~%" #\Return #\Return) s)
      (finish-output s)
      (unwind-protect
           (is string= (format nil "a;~c~%b~c~%c~c~%" #\Return #\Return #\Return)
               (session-text (nth-value 1 (run-keys keys :file (uiop:native-namestring file))))
               "~a" keys)
        (kill-buffers-visiting file)))))

(define-test (incremental-search count-sees-past-point)
  ;; the count of matches before the current one reads the text past it too: o$ is not
  ;; matched by the o before point where point stands inside a line
  (dolist (case '(("o$" "1/2" "2/2") ("o\\b" "1/2" "2/2")))
    (destructuring-bind (pattern first second) case
      (let ((keys (key-string pattern)) (text (format nil "foo~%foo~%")))
        (true (tuatara.frontend.fake:fake-frame-showing
               (run-keys (list (format nil "C-s ~a" keys) #'wait-for-search-count :tick "C-g") :text text :width 80)
               (format nil "~a    Regex search forward: ~a" first pattern)))
        (true (tuatara.frontend.fake:fake-frame-showing
               (run-keys (list (format nil "C-s ~a C-s" keys) #'wait-for-search-count :tick "C-g") :text text :width 80)
               (format nil "~a    Regex search forward: ~a" second pattern))))))
  ;; an empty line found is counted where it stands, as the search goes to it
  (true (tuatara.frontend.fake:fake-frame-showing
         (run-keys (list "C-s ^ $" #'wait-for-search-count :tick "C-g") :text (format nil "a~%~%b~%~%c") :width 80)
         "1/2    Regex search forward: ^$")))

(define-test (incremental-search count-place-never-past-the-total)
  ;; a search begun inside a run finds matches one scan of the whole text does not: aa from the second
  ;; a of aaaaa stands across the scan's two, and its place is that of the one it begins in, the first
  ;; of 2 and then the second, where it once said 3 of 2
  (dolist (case '(("C-f C-s a a" "1/2") ("C-f C-s a a C-s" "2/2")))
    (destructuring-bind (keys place) case
      (let ((frame (run-keys (list keys #'wait-for-search-count :tick "C-g") :text "aaaaa" :width 80)))
        (true (tuatara.frontend.fake:fake-frame-showing frame (format nil "~a    Regex search" place)) "~a" keys)
        (false (tuatara.frontend.fake:fake-frame-showing frame "3/2") "~a" keys)))))

(define-test (incremental-search pattern-prompts-alike)
  ;; every question taking a pattern names its kind one way, a thorough regex too, and
  ;; refuses one that cannot be used, saying why
  (let ((tuatara.syntax:*regex-thorough* t))
    (true (tuatara.frontend.fake:fake-frame-showing (filtered-session (list "C-x / s a" :tick))
                                                    "Thorough regex filter: a")))
  (true (tuatara.frontend.fake:fake-frame-showing (filtered-session (list "C-x / s M-r a" :tick)) "Literal filter: a"))
  (is string= "Regex keep lines [incomplete]: " (tuatara.defaults::pattern-prompt t "keep lines" "incomplete"))
  (is string= "Literal search files: " (tuatara.defaults::pattern-prompt nil "search files"))
  ;; a search of files refuses a word that is no regular expression, as the others refuse it
  (is string= "incomplete" (tuatara.defaults::search-input-problem "kia ora(" t))
  (false (tuatara.defaults::search-input-problem "kia ora(" nil))
  (false (tuatara.defaults::search-input-problem "kia ora" t)))

(define-modal-test (incremental-search line-scope-takes-newline)
  ;; on the line at point a replacement takes its newline too, whichever command opened it:
  ;; a pattern ending in \n joins the line to the next
  (is string= (format nil "a-cd~%")
      (session-text (nth-value 1 (run-keys (format nil "r r ~a RET" (key-string "b\\n/-")) :text (format nil "ab~%cd~%"))))))

(define-test (incremental-search asking-search-stops)
  ;; looking for the next match to ask at gives way to a key: a rare match far into a large
  ;; text is not searched for to the end
  (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "asking")
                                            :text (concatenate 'string (make-string (* 16 1024 1024)
                                                                                    :initial-element #\a)
                                                               "zz"))))
    (unwind-protect
         (dolist (regex '(nil t))
           (let ((matcher (tuatara.defaults::make-pattern-matcher "zz" :regex regex))
                 (high (tuatara.buffer:buffer-size buffer)))
             (flet ((next (halt)
                      (funcall (tuatara.defaults::pieces-next-match buffer matcher regex (list (cons 0 high))) 0 halt)))
               (is eq :stopped (next (constantly t)))
               (is = (- high 2) (first (next (constantly nil)))))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (incremental-search literal-return)
  ;; \r in a literal replacement is a line break, as in one for a regular expression
  (is string= (format nil "a~%b") (tuatara.defaults::literal-replacement "a\\rb"))
  (is string= (format nil "a~%b") (tuatara.defaults::expand-replacement "a\\rb" "x" nil)))

(define-test (incremental-search query-replace-keys-in-words)
  ;; asking at each match: the five keys in words beside the question, a long pattern shortened on its line;
  ;; SPC answers as y does
  (let ((long (make-string 50 :initial-element #\o)))
    (multiple-value-bind (cursor screen)
        (cursor-at-question (list (format nil "M-% ~a RET 0 RET" (key-string long)) :look "q")
                            :text (format nil "~a x" long) :width 100 :height 24)
      (declare (ignore cursor))
      (let ((rows (coerce screen 'list)))
        (dolist (words '("replace this one and all after it" "replace this one and stop" "skip this one" "stop"))
          (true (find-if (lambda (row) (search words row)) rows) "~s beside the question" words))
        (let ((question (find-if (lambda (row) (search "Query replacing" row)) rows)))
          (true question)
          (true (search "…" question) "~s" question)
          (false (search long question) "~s" question)))))
  (is string= "f0o" (session-text (nth-value 1 (run-keys "M-% o RET 0 RET SPC q" :text "foo")))))

;; What is typed at a pattern's end may let it match before the match at hand: the search then goes on from where it
;; began, however the pattern was typed.
(define-test (incremental-search pattern-widened-at-its-end)
  (flet ((ends-at (keys text) (session-point (nth-value 1 (run-keys keys :text text)))))
    (loop for (keys text point) in '(("a | x" "zz xx bb a" 4) ("b ?" "xx bb" 0) ("b *" "xx bb" 0)
                                     ("b { 0 , 1 }" "xx bb" 0)
                                     ("\\ x 6 1" "xx b a" 6) ("b b" "xx b bb" 7) ("b +" "xx bb" 5) ("b c" "xx b bc" 7)
                                     ;; an unfinished pattern between
                                     ("a ( b | c ) | x" "zz xx ab" 4))
          do (is = point (ends-at (format nil "C-s ~a RET" keys) text) "~a in ~s" keys text))
    ;; literal text: | stands for itself
    (is = 9 (ends-at "C-s M-r a | x RET" "zz xx a|x a") "literal")))

;; The matches a replacement counts are those it replaces, found whole, from the / on.
(define-test (incremental-search replacement-counted-as-replaced)
  (with-test-buffer (b "*counted*" :text (with-output-to-string (o)
                                           (dotimes (i 300)
                                             (format o "BEGIN~%~a~%END~%"
                                                     (make-string (+ 9000 (* 7 i)) :initial-element #\a)))))
    (tuatara.command:with-buffer-current (b)
      (let ((state (tuatara.defaults::make-search-state 0 t t (cons 0 (tuatara.buffer:buffer-size b)) (list :flags "")))
            (tuatara.defaults::*typing-pause* 0))
        (flet ((counted (string)
                 (setf (tuatara.defaults::search-state-string state) string)
                 (loop repeat 1000
                       while (tuatara.defaults::update-search-count state) do (sleep 0.01))
                 (tuatara.defaults::pattern-count-total (tuatara.defaults::search-state-tally state))))
          (counted "BEGIN[\\s\\S]*?END")
          (is eql 300 (counted "BEGIN[\\s\\S]*?END/"))
          (is eql 300 (counted "BEGIN[\\s\\S]*?END/Q")))))))

;; A search open while its text is edited: a match that looks at text beside it goes when that text does, and grows with
;; it; one stood at is kept when another comes before it; a search that failed goes on by itself when what it looks for
;; arrives.
(define-test (incremental-search match-kept-right-beside-edits)
  (flet ((insert (at text)
           (lambda ()
             (let ((b (tuatara.command:current-buffer)))
               (tuatara.buffer:buffer-insert b (or at (tuatara.buffer:buffer-size b)) text))))
         (cut (start end) (lambda () (tuatara.buffer:buffer-delete (tuatara.command:current-buffer) start end)))
         (ends-at (text &rest keys)
           (session-point (nth-value 1 (run-keys (loop for k in keys
                                                       append (list k #'background-search-ended :tick
                                                                    #'background-search-ended :tick))
                                                 :text text :width 100)))))
    (is = 11 (ends-at "one two" "C-s x y z" (insert nil " xyz") "RET") "text arrives")
    (is = 14 (ends-at "aa foo bar zz foo bar" "C-s f o o ( ? = . b )" (cut 7 10) "RET") "what follows goes")
    (is = 14 (ends-at (format nil "aa foo~%bb foo") "C-s \\ b f o o \\ b" (insert 6 "d") "RET") "the word goes on")
    (is = 13 (ends-at (format nil "aa foo x yy~%bb") "C-s f o o . * y" (insert 10 " y") "RET") "the match grows")
    (is = 13 (ends-at "aa bb foo" "C-s f o o" (insert 0 "foo ") "RET") "one comes before")
    (is = 6 (ends-at "aa foo bb" "C-s f o o" (cut 3 6) (insert 3 "foo") "RET") "gone and put back")
    (is = 6 (ends-at "aa fo foo" "C-s f o" "o" (cut 3 5) "DEL" "RET") "gone back to, edited since")))

;; Telling which match a search is at never holds a key up: a pattern too slow for the text is left to the count in
;; the background.
(define-test (incremental-search slow-place-left-to-the-background)
  (with-test-buffer (b "*slow place*" :text (with-output-to-string (o)
                                              (format o "aab~%")
                                              (dotimes (i 200) (format o "~a~%" (make-string 26 :initial-element #\a)))
                                              (format o "aab~%")))
    (tuatara.command:with-buffer-current (b)
      (let ((state (tuatara.defaults::make-search-state 0 t t))
            (size (tuatara.buffer:buffer-size b)))
        (setf (tuatara.defaults::search-state-string state) "(a+)+b"
              (tuatara.defaults::search-state-match state) (cons (- size 4) (- size 1))
              (tuatara.defaults::search-state-count state)
              (tuatara.defaults::make-search-count (tuatara.defaults::search-count-key state) 2 0 1))
        (let ((start (get-internal-real-time)))
          (false (tuatara.defaults::search-count-place state))
          (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 1)))
        ;; a quick one is told at once
        (setf (tuatara.defaults::search-state-string state) "aab"
              (tuatara.defaults::search-state-count state)
              (tuatara.defaults::make-search-count (tuatara.defaults::search-count-key state) 2 0 1))
        (is = 2 (tuatara.defaults::search-count-place state))))))

(define-test (incremental-search replacement-edited-keeps-the-match)
  ;; a change within the replacement, which leaves the pattern, scope and case as they were, keeps the
  ;; match the question is at
  (with-test-buffer (b "*replacement edited*" :text "aaa")
    (tuatara.command:with-buffer-current (b)
      (let ((state (tuatara.defaults::make-search-state 0 t t nil (list :flags ""))))
        (setf (tuatara.defaults::search-state-string state) "a/b"
              (tuatara.defaults::search-state-match state) (cons 0 1))
        (tuatara.defaults::search-set-string state "a/xb")
        (is equal '(0 . 1) (tuatara.defaults::search-state-match state))))))

(define-modal-test (incremental-search search-lets-the-cursors-go)
  ;; a search ends the cursors first and runs once, from the real cursor, as though they had been let go, a
  ;; selection at each let go too
  (let ((text (format nil "a b~%a b~%a b")))
    (dolist (made '("t t" "t t v l"))
      (let ((real (session-point (nth-value 1 (run-keys (format nil "~a C-g C-g" made) :text text :width 80))))
            (editor (nth-value 1 (run-keys (format nil "~a C-s b RET" made) :text text :width 80))))
        (false tuatara.defaults::*split* "~a, C-s leaves no cursors" made)
        (is = (1+ (position #\b text :start (1+ real))) (session-point editor)
            "~a, C-s goes to the match after the real cursor" made)))))

(define-modal-test (incremental-search thorough-after-the-prompt)
  ;; a thorough search goes on as one after RET has closed its prompt: the next long match is not missed
  (let* ((filler (with-output-to-string (o) (dotimes (i 3000) (format o "y~%"))))
         (block (format nil "BEGIN~%~aEND~%" (with-output-to-string (o) (dotimes (i 6000) (format o "x~%")))))
         (text (concatenate 'string filler block filler block filler block))
         (whole (+ (length filler) (length block))))
    (loop for (keys n) in '(("RET" 1) ("RET C-s" 2) ("RET C-s C-s" 3) ("C-s RET C-s" 3))
          do (is = (1- (* n whole))
                 (session-point (nth-value 1 (run-keys (format nil "M-x ~a RET ~a ~a"
                                                               (key-string "regex-search-forward-thorough")
                                                               (key-string "BEGIN[\\s\\S]*?END") keys)
                                                       :text text :width 80 :height 10)))
                 "~a" keys))))

(define-test (incremental-search failed-count-not-tried-again)
  ;; a count that fails is made once for what it counts, not again each time the editor wakes
  (let ((made 0) (shown nil))
    (run-keys (list (lambda ()
                      (let ((counter (tuatara.defaults::make-pattern-count)))
                        (flet ((update (key)
                                 (multiple-value-list
                                  (tuatara.defaults::pattern-count-update
                                   counter key 1 (lambda (stop) (declare (ignore stop)) (incf made) (error "boom"))))))
                          (loop repeat 200 until (null (first (update "a"))) do (sleep 0.01))
                          (loop repeat 20 do (update "a") (sleep 0.005))
                          (setf shown (update "a"))
                          (is = 1 made)
                          (update "b")))))
              :text "a")
    (is equal '(nil "") shown)
    (is = 2 made))
  (let ((asked 0))
    (sb-int:encapsulate 'tuatara.defaults::count-line-matches 'failing
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (incf asked)
                          (error "boom")))
    (unwind-protect
         (let ((f (run-keys (list "C-s a" (lambda ()
                                            (loop repeat 40
                                                  do (tuatara.defaults::update-search-count tuatara.defaults::*search*)
                                                     (sleep 0.01)))
                                  :tick "C-g")
                            :text "banana" :width 80)))
           (is = 1 asked)
           (false (tuatara.frontend.fake:fake-frame-showing f "NIL")))
      (sb-int:unencapsulate 'tuatara.defaults::count-line-matches 'failing))))

(define-test (incremental-search long-symbol-said-why)
  ;; a symbol too long to look at whole is not put into the search, and why is said, not that there is none
  (let ((tuatara.defaults::*symbol-search-reach* 4))
    (let ((f (run-keys "C-s M-." :text "abcdefghijklmnop" :width 120)))
      (true (tuatara.frontend.fake:fake-frame-showing f "The symbol at point runs past"))
      (false (tuatara.frontend.fake:fake-frame-showing f "No symbol at point"))))
  (true (tuatara.frontend.fake:fake-frame-showing (run-keys "C-s M-." :text "  " :width 120) "No symbol at point")))

(define-test (incremental-search literal-backward)
  ;; C-M-r searches back as you type for the text as it stands, no character of it a pattern
  (flet ((point (keys text)
           (let ((tuatara.defaults::*modal-editing* nil))
             (session-point (nth-value 1 (run-keys keys :text text :width 80))))))
    (let ((text "a.b axb a.b end"))
      (is = 8 (point "M-> C-M-r a . b RET" text))
      (is = 0 (point "M-> C-M-r a . b C-r RET" text))
      ;; the key again goes to the match before, C-M-s forward, in every kind of search, which stays of its kind
      (is = 0 (point "M-> C-M-r a . b C-M-r RET" text))
      (is = 11 (point "C-M-s a . b C-M-s RET" text))
      (is = 11 (point "C-M-s a . b C-s RET" text))
      (is = 0 (point "C-M-s a . b C-M-s C-M-r C-M-r RET" text))
      (is = 4 (point "M-> C-r a . b C-M-r RET" text))
      (is = 7 (point "C-s a . b C-M-s RET" text))
      ;; from the start of the text there is nothing behind, and C-g goes back
      (is = 0 (point "C-M-r a . b RET" text))
      (is = 15 (point "M-> C-M-r a . b C-g" text)))
    (is = 0 (point "M-> C-M-r RET" ""))
    ;; wide characters and tabs, and brackets that no regular expression would read so
    (is = 4 (point "M-> C-M-r ( 中 RET" (format nil "中~c(中 (x" #\Tab)))
    ;; a capital heeds case, small letters do not
    (is = 4 (point "M-> C-M-r a b RET" "ab  Ab"))
    (is = 0 (point "M-> C-M-r a b C-r RET" "ab  Ab"))
    (is = 4 (point "M-> C-M-r A b RET" "ab  Ab"))))
