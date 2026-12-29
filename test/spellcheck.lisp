;;;; test/spellcheck.lisp --- Words spelt wrong marked as shown, corrected, kept.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test spellcheck
  :description "The words found to spell, what is checked by the text's colours, the marks in a window once the speller answers, going to and correcting a word, and word lists kept by enchant in the tests' own directory.")

(defun speller-idle ()
  "Wait until every word asked about is answered."
  (loop repeat 500
        until (loop for table being the hash-values of tuatara.defaults::*spelling-answers*
                    never (loop for v being the hash-values of table thereis (eq v :asked)))
        do (sleep 1/100)))

(defun spellcheck-keys (&rest keys)
  "KEYS with spellcheck turned on first, and the speller waited for before
each of them and at the end, the editor woken to redraw."
  (append (list "M-x s p e l l c h e c k - m o d e RET" #'speller-idle :tick)
          (loop for k in keys append (list k #'speller-idle :tick))
          (list #'speller-idle :tick)))

(defun spelt-wrong (frontend)
  "The words FRONTEND's last frame shows in the :spellcheck face."
  (let ((screen (tuatara.frontend.fake:fake-screen frontend))
        (spans (tuatara.frontend.fake:fake-spans frontend))
        (words '()))
    (loop for row across screen
          for row-spans across spans
          do (loop for (start end face) in row-spans
                   when (if (listp face) (member :spellcheck face) (eq face :spellcheck))
                     do (push (subseq row start end) words)))
    (nreverse words)))

(defun lisp-colouring-ready ()
  "Wait until Lisp's rules for colouring are compiled, which tell its comments
and strings from its code; true when they are, the first run of the tests in
a fresh process too."
  (tuatara.defaults::rules-at-hand (tuatara.defaults::find-language 'lisp) :wait 60))

(define-test (spellcheck words-found)
  (let ((words (mapcar #'third (tuatara.defaults::spelling-words
                                "Teh fox's den, http://x.org/wrnog a_b me@x.org x86abc don't I e-mail" 0 :text))))
    (is equal '("Teh" "fox's" "den" "don't" "mail") words))
  ;; octets counted: a word after a two-octet letter starts where its octets do
  (is equal
      '((0 3 "éa") (4 6 "bc"))
      (mapcar (lambda (w) (subseq w 0 3)) (tuatara.defaults::spelling-words "éa bc" 0 :text)))
  ;; in code, camelCase is a name, not a word to spell
  (is equal '("plain") (mapcar #'third (tuatara.defaults::spelling-words "fooBar plain" 0 :code)))
  (true (tuatara.defaults::face-among-p :markup.raw.block '(:markup.raw)))
  (true (tuatara.defaults::face-among-p '(:bold :org-code) '(:org-code)))
  (false (tuatara.defaults::face-among-p :markup.rawish '(:markup.raw))))

(define-test (spellcheck marked-as-shown)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US")))
        ;; text: the word spelt wrong underlined, the others not
        (let ((f (run-keys (spellcheck-keys) :text (format nil "The cat sat on teh mat.~%") :width 60 :height 6)))
          (is equal '("teh") (spelt-wrong f)))
        ;; Org: code and links left alone
        (let ((f (run-keys (append (list "M-x o r g - m o d e RET") (spellcheck-keys))
                           :text (format nil "* Hedding~%Some ~~wrnogcode~~ and [[https://x.org][a lnik]] wrod.~%")
                           :width 70 :height 6)))
          (is equal '("Hedding" "wrod") (spelt-wrong f)))
        ;; code: only comments and strings
        (true (lisp-colouring-ready))
        (let ((f (run-keys (append (list "M-x l i s p - m o d e RET") (spellcheck-keys))
                           :text (format nil "(defun badnaem () \"A strnig.\") ; a comentt~%") :width 70 :height 6)))
          (is equal '("strnig" "comentt") (spelt-wrong f))))))

(define-test (spellcheck by-mode)
  ;; *spellcheck-modes* turns it on by major mode, and says what in code: comments, strings, both, or all
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US"))
            (text (format nil "(defun badnaem () \"A strnig.\") ; a comentt~%")))
        (true (lisp-colouring-ready))
        (flet ((marked (modes &optional (keys "M-x l i s p - m o d e RET"))
                 (let ((tuatara.defaults::*spellcheck-modes* modes))
                   (spelt-wrong (run-keys (list keys #'speller-idle :tick #'speller-idle :tick)
                                          :text text
                                          :width 70
                                          :height 6)))))
          (is equal '("strnig" "comentt") (marked '((lisp-mode . t))))
          (is equal '("comentt") (marked '((prog-mode . :comments))))
          (is equal '("strnig") (marked '((lisp-mode . :strings))))
          (is equal '("defun" "badnaem" "strnig" "comentt") (marked '((lisp-mode . :all))))
          ;; off for the mode: nothing, though on for the modes it is made from
          (is equal '() (marked '((prog-mode . t) (lisp-mode . nil))))
          ;; a mode of text takes any value as on
          (is equal '("teh") (let ((text (format nil "Not teh same.~%")))
                               (declare (ignorable text))
                               (let ((tuatara.defaults::*spellcheck-modes* '((text-mode . :comments))))
                                 (spelt-wrong (run-keys (list "M-x t e x t - m o d e RET" #'speller-idle
                                                              :tick #'speller-idle
                                                              :tick)
                                                        :text (format nil "Not teh same.~%") :width 70 :height 6)))))))))

(define-test (spellcheck said-when-on)
  ;; turned on, it says what it checks: every word in text, comments and strings in code
  (let ((tuatara.defaults::*spellcheck-languages* '("en_US")))
    (flet ((said (mode words)
             (true (tuatara.frontend.fake:fake-frame-showing
                    (run-keys (list (format nil
                                            "M-x ~{~a~^ ~} RET M-x s p e l l c h e c k - m o d e RET"
                                            (coerce mode 'list))
                                    #'speller-idle :tick)
                              :text (format nil "Some words.~%") :width 70 :height 6)
                    words))))
      (said "text-mode" "Spellcheck every word")
      (said "lisp-mode" "Spellcheck comments and strings"))))

(define-modal-test (spellcheck going-and-correcting)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US")))
        ;; z n goes to the next word spelt wrong, also past the window; z p back
        (multiple-value-bind (f editor)
            (run-keys (spellcheck-keys "z n")
                      :text (format nil
                                    "Good words here.~%~{~a~%~}A mistaek at the end.~%"
                                    (loop repeat 30 collect "Fine line."))
                      :width 60 :height 6)
          (declare (ignore f))
          (is = (search "mistaek" (session-text editor)) (session-point editor)))
        (multiple-value-bind (f editor) (run-keys (spellcheck-keys "g e z p")
                                                  :text (format nil "A wrnog one.~%Right.~%")
                                                  :width 60
                                                  :height 6)
          (declare (ignore f))
          (is = 2 (session-point editor)))
        ;; z = with the first suggestion taken
        (multiple-value-bind (f editor) (run-keys (spellcheck-keys "z =" "RET")
                                                  :text (format nil "The cat sat on teh mat.~%")
                                                  :width 60
                                                  :height 12)
          (declare (ignore f))
          (is string= (format nil "The cat sat on the mat.~%") (session-text editor)))
        ;; or kept while the editor runs: the mark goes
        (multiple-value-bind (f editor)
            (run-keys (spellcheck-keys "z =" "K e e p RET") :text (format nil "A word: qwzxyk.~%") :width 60 :height 12)
          (is string= (format nil "A word: qwzxyk.~%") (session-text editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "is taken as right while the editor runs"))
          (is equal '() (spelt-wrong f))))))

(define-modal-test (spellcheck word-lists)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US"))
            (directory (uiop:getenv "ENCHANT_CONFIG_DIR")))
        ;; the tests never write to the developer's own lists
        (true (and directory (search "test" directory)))
        ;; z g adds the word at point to the language's list, kept on disk
        (multiple-value-bind (f editor) (run-keys (spellcheck-keys "z g")
                                                  :text (format nil "zqxwvlist here~%")
                                                  :width 60
                                                  :height 6)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "Added “zqxwvlist” to the en_US word list"))
          (is equal '() (spelt-wrong f)))
        (true (search "zqxwvlist" (alexandria:read-file-into-string (merge-pathnames "en_US.dic" (uiop:ensure-directory-pathname directory))))))))

(define-test (spellcheck never-safe)
  ;; a file opened safely is never checked, even with spellcheck on everywhere
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "evidence.txt" dir))))
      (alexandria:write-string-into-file (format nil "teh wrnog~%") file)
      (let ((tuatara.defaults::*global-spellcheck-mode* t))
        (multiple-value-bind (f editor) (run-keys (list (format nil "C-u C-x C-f C-a C-k ~a RET" (key-string file)) #'speller-idle :tick)
                                                  :width 60 :height 6)
          (true (tuatara.io:safe-visit-p (session-buffer editor)))
          (is equal '() (spelt-wrong f)))))))

(define-test (spellcheck newest-first-and-bounded)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((languages '("en_US")) (tuatara.defaults::*spelling-backlog* 1))
        ;; the speller busy: of the lots asked meanwhile only the newest waits; the older are dropped,
        ;; to be asked again when shown again
        (speller-idle)
        (clrhash tuatara.defaults::*spelling-answers*)
        (tuatara.defaults::speller-run (lambda () (sleep 3/10)))
        (tuatara.defaults::spelling-ask languages '("olda" "oldb"))
        (tuatara.defaults::spelling-ask languages '("newer"))
        (tuatara.defaults::spelling-ask languages '("newest" "teh"))
        (speller-idle)
        (sleep 1/2)
        (is eq :wrong (tuatara.defaults::spelling-known languages "teh"))
        (false (gethash "olda" (tuatara.defaults::spelling-table languages)))
        (false (gethash "newer" (tuatara.defaults::spelling-table languages)))
        ;; asked again, answered
        (tuatara.defaults::spelling-ask languages '("olda"))
        (sleep 1/2)
        (true (tuatara.defaults::spelling-known languages "olda"))
        ;; the answers kept are bounded: past the limit they are dropped, the words asked again
        (let ((tuatara.defaults::*spelling-answers-limit* 2))
          (tuatara.defaults::spelling-ask languages '("cat" "dog" "cow"))
          (speller-idle)
          (tuatara.defaults::spelling-ask languages '("hen"))
          (true (<= (hash-table-count (tuatara.defaults::spelling-table languages)) 2))))))

;; answers are shown in the buffers whose words waited for them, whoever asked, and in no other
(define-test (spellcheck answers-shown-where-words-waited)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((languages '("en_US")) (named '()) (asked '())
            (buffers (loop for name in '("spelt-a" "spelt-b" "spelt-c") collect (tuatara.buffer:make-buffer name))))
        (destructuring-bind (a b c) buffers
          (flet ((settle ()
                   (true (wait-until (lambda ()
                                       (not (or tuatara.defaults::*spelling-draining*
                                                tuatara.defaults::*spelling-waiting*)))
                                     10))
                   (shiftf named '())))
            (settle)
            (sb-int:encapsulate 'tuatara.runtime:host-wake 'noted
                                (lambda (function host &optional (buffers t) ranges)
                                  (declare (ignore function host ranges))
                                  (push buffers named)
                                  nil))
            (unwind-protect
                 (let ((go (sb-thread:make-semaphore)))
                   (tuatara.defaults::speller-run (lambda () (sb-thread:wait-on-semaphore go :timeout 10)))
                   ;; two buffers wait for one word, a third for nothing
                   (push (tuatara.defaults::spelling-ask languages '("kiwiq") a) asked)
                   (push (tuatara.defaults::spelling-ask languages '("kiwiq") b) asked)
                   (sb-thread:signal-semaphore go)
                   (let ((wakes (settle)))
                     (is equal '(nil t) asked)
                     (is = 1 (length wakes) "~s" wakes)
                     (is equal '() (set-exclusive-or (list a b) (first wakes))))
                   ;; a word answered between its being found unknown and asked about: its buffer is shown it too
                   (false (tuatara.defaults::spelling-ask languages '("kiwiq") c))
                   (is equal (list (list c)) (settle)))
              (sb-int:unencapsulate 'tuatara.runtime:host-wake 'noted)
              (mapc #'tuatara.buffer:kill-buffer buffers)))))))

(define-test (spellcheck word-added-shown-in-every-frame)
  ;; a word taken as right may be marked wrong in any frame: all are painted again
  (let ((tuatara.defaults::*spelling-answers* (make-hash-table :test 'equal :synchronized t))
        (before tuatara.command:*display-generation*))
    (tuatara.defaults::spelling-add '("xx_ADDED") "kia" "xx_ADDED" :session t)
    (true (/= before tuatara.command:*display-generation*))))

;; a lot cut short by what is no error (the speller's memory exhausted) leaves its words to be asked again
(define-test (spellcheck lot-cut-short-asked-again)
  (let ((table (make-hash-table :test 'equal :synchronized t)))
    (setf (gethash "cutword" table) :asked (gethash "otherword" table) :asked)
    (let ((tuatara.defaults::*spelling-wanted* (list (list* '("xx_CUT") table nil '("cutword" "otherword"))))
          (tuatara.defaults::*spelling-draining* t))
      (sb-int:encapsulate 'tuatara.defaults::spelling-of 'cut (lambda (function &rest arguments)
                                                                 (declare (ignore function arguments))
                                                                 (throw 'cut nil)))
      (unwind-protect (catch 'cut (tuatara.defaults::spelling-drain))
        (sb-int:unencapsulate 'tuatara.defaults::spelling-of 'cut))
      (false tuatara.defaults::*spelling-draining*))
    (false (gethash "cutword" table))
    (false (gethash "otherword" table))))

(define-test (spellcheck decrypted-words-kept-apart)
  ;; the answers for the words of decrypted text are kept with its buffer, not for the session, and go with it
  (let ((secret (tuatara.buffer:make-buffer "spelling secret" :text "cipherword"))
        (plain (tuatara.buffer:make-buffer "spelling plain" :text "plainword")))
    (unwind-protect
         (progn
           (setf (tuatara.io:buffer-plaintext-p secret) t)
           (setf (gethash "cipherword" (tuatara.defaults::spelling-table '("xx_SECRET") secret)) :wrong
                 (gethash "plainword" (tuatara.defaults::spelling-table '("xx_SECRET") plain)) :wrong)
           (is eq :wrong (tuatara.defaults::spelling-known '("xx_SECRET") "cipherword" secret))
           (false (gethash "cipherword" (tuatara.defaults::spelling-table '("xx_SECRET"))))
           (is eq :wrong (tuatara.defaults::spelling-known '("xx_SECRET") "plainword"))
           ;; a word taken as right is right in the buffer's own answers too
           (tuatara.defaults::spelling-add '("xx_SECRET") "cipherword" "xx_SECRET" :session t :buffer secret)
           (is eq :right (tuatara.defaults::spelling-known '("xx_SECRET") "cipherword" secret))
           (false (gethash "cipherword" (tuatara.defaults::spelling-table '("xx_SECRET"))))
           (tuatara.defaults::spelling-forget-buffer secret)
           (false (tuatara.buffer:buffer-local secret :spelling-answers)))
      (remhash "xx_SECRET" tuatara.defaults::*spelling-answers*)
      (tuatara.buffer:kill-buffer secret)
      (tuatara.buffer:kill-buffer plain))))

(define-modal-test (spellcheck file-word-list)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US")))
        ;; the file's own list, a LocalWords: line, takes its words as right there
        (let ((f (run-keys (append (list "M-x o r g - m o d e RET") (spellcheck-keys))
                           :text (format nil "Qwzxk and Vrbltz met teh team.~%~%# LocalWords: Qwzxk Vrbltz~%")
                           :width 70 :height 6)))
          (is equal '("teh") (spelt-wrong f)))
        ;; z = offers to keep the word in the file: written at its end as a comment of the language
        (multiple-value-bind (f editor)
            (run-keys (append (list "M-x o r g - m o d e RET") (spellcheck-keys "z =" "t h i s SPC f i l e RET"))
                      :text (format nil "Ask Qwzxk.~%") :width 70 :height 12)
          (is string= (format nil "Ask Qwzxk.~%# LocalWords: Qwzxk~%") (session-text editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "Kept “Qwzxk” in this file's word list"))
          (is equal '() (spelt-wrong f)))
        ;; z f adds the word at point to the list there, on its line while it fits; in Lisp after ;;
        (multiple-value-bind (f editor)
            (run-keys (spellcheck-keys "z f")
                      :text (format nil "Vrbltz here.~%LocalWords: Qwzxk~%") :width 70 :height 6)
          (declare (ignore f))
          (is string= (format nil "Vrbltz here.~%LocalWords: Qwzxk Vrbltz~%") (session-text editor)))
        (multiple-value-bind (f editor)
            (run-keys (append (list "M-x l i s p - m o d e RET") (spellcheck-keys "l l l l z f"))
                      :text (format nil "; a Vrbltz~%(x)") :width 70 :height 6)
          (declare (ignore f))
          (is string= (format nil "; a Vrbltz~%(x)~%;; LocalWords: Vrbltz~%") (session-text editor)))
        ;; a word the list has already is not added again
        (multiple-value-bind (f editor)
            (run-keys (spellcheck-keys "z f" "z f")
                      :text (format nil "Vrbltz here.~%") :width 70 :height 6)
          (is string= (format nil "Vrbltz here.~%LocalWords: Vrbltz~%") (session-text editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "Already kept “Vrbltz” in this file's word list")))
        ;; where the language has no comments to hold the list, nothing is written into the data
        (multiple-value-bind (f editor)
            (run-keys (append (list "M-x c s v - m o d e RET") (spellcheck-keys "z f"))
                      :text (format nil "Vrbltz,here~%") :width 120 :height 6)
          (is string= (format nil "Vrbltz,here~%") (session-text editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "has no comments to keep a word list in"))))))

(define-test (spellcheck file-word-list-not-exported)
  ;; the list is a comment: neither export prints it
  (let ((note (format nil "#+title: N~%Ask Qwzxk.~%~%# LocalWords: Qwzxk~%")))
    (false (search "LocalWords" (org-latex-of note :enhanced t)))
    (with-test-directory (dir)
      (false (search "LocalWords" (docx-text (tuatara.defaults::org-docx-document note :file (namestring (merge-pathnames "n.org" dir)))))))))

(define-modal-test (spellcheck indented-view)
  ;; an Org file shown indented: the columns before the text under a headline stand for no
  ;; character, and are left out (an empty line there shows nothing else); the words after them
  ;; are checked, at the end of the file (g e) as at its start
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (with-test-directory (dir)
        (let ((file (namestring (merge-pathnames "note.org" dir)))
              (tuatara.defaults::*spellcheck-languages* '("en_US")))
          (alexandria:write-string-into-file (format nil "* Head~%Some teh text.~%~%** Sub~%  More wrnog here.~%~%") file)
          (with-messages-said (said)
            (multiple-value-bind (f editor) (run-keys (spellcheck-keys "g e" "k" "g g") :file file :width 70 :height 8)
              (declare (ignore editor))
              (true (search "  Some teh" (tuatara.frontend.fake:fake-screen-line f 1)) "shown indented")
              (is equal '("teh" "wrnog") (spelt-wrong f))
              ;; nothing failed to draw in this session, whatever sessions before it said
              (false (search "could not be drawn" (said)))))
          ;; the window's first row an empty line under a headline, as after g e in a longer note
          (multiple-value-bind (f editor)
              (run-keys (list (lambda ()
                                (let* ((w (tuatara.command:editor-window tuatara.command:*editor*))
                                       (b (tuatara.display:window-buffer w))
                                       (blank (search (format nil "~%~%") (tuatara.buffer:buffer-string b))))
                                  (unless (tuatara.defaults::spellcheck-p b) (tuatara.defaults::spellcheck-mode))
                                  (setf (tuatara.display:window-start w) (1+ blank)
                                        (tuatara.buffer:buffer-point b)
                                        (search "More" (tuatara.buffer:buffer-string b)))))
                              #'speller-idle :tick #'speller-idle :tick)
                        :file file :width 70 :height 8)
            (declare (ignore editor))
            (true (search "    More wrnog" (tuatara.frontend.fake:fake-screen-line f 2)) "the empty line first")
            (is equal '("wrnog") (spelt-wrong f)))))))

(define-test (spellcheck speller-failing)
  ;; a lot of words the speller fails on: taken as right, the next lot answered, spelling still on
  (let ((tuatara.defaults::*spelling-wanted* '())
        (tuatara.defaults::*spelling-draining* t)
        (table (make-hash-table :test 'equal)))
    (setf (gethash "boom" table) :asked (gethash "fine" table) :asked)
    (sb-int:encapsulate 'tuatara.defaults::spelling-of 'test-failing
                        (lambda (function languages word)
                          (if (string= word "boom") (error "the speller failed") (funcall function languages word))))
    (unwind-protect
         (progn
           (setf tuatara.defaults::*spelling-wanted*
                 (list (list* '() table nil '("boom")) (list* '() table nil '("fine"))))
           (tuatara.defaults::spelling-drain)
           (is eq :right (gethash "boom" table))
           (is eq :right (gethash "fine" table))
           (false tuatara.defaults::*spelling-draining*))
      (sb-int:unencapsulate 'tuatara.defaults::spelling-of 'test-failing))))

(define-test (spellcheck words-of-every-script)
  ;; a decomposed accent is part of its word; scripts without spaces give no words to spell
  (flet ((words (text) (mapcar #'third (tuatara.defaults::spelling-words text 0 :prose))))
    (is equal
        (list (format nil "cafe~c" (code-char #x301)) "noir")
        (words (format nil "cafe~c noir" (code-char #x301))))
    (is equal '() (words "東京タワー"))
    (is equal '() (words "สวัสดีครับ"))
    (is equal '("hello") (words "hello 世界")))
  ;; a word a row cuts short is spelt whole
  (let ((b (tuatara.buffer:make-buffer "spell-reach" :text "one misspelt two")))
    (unwind-protect
         (multiple-value-bind (start end) (tuatara.defaults::whole-words-segment b 6 9)
           (is = 4 start)
           (is = 12 end))
      (tuatara.buffer:kill-buffer b)))
  ;; the reach either side ends on a character, never inside one of two octets
  (let* ((text (format nil "~a kupu ~a" (make-string 300 :initial-element #\LATIN_SMALL_LETTER_A_WITH_MACRON)
                       (make-string 300 :initial-element #\LATIN_SMALL_LETTER_A_WITH_MACRON)))
         (b (tuatara.buffer:make-buffer "spell-reach-macrons" :text text))
         (kupu (tuatara.text:string-octet-length text :end (search "kupu" text))))
    (unwind-protect
         (progn
           (multiple-value-bind (start end) (tuatara.defaults::whole-words-segment b (+ kupu 2) (+ kupu 2))
             (is = kupu start)
             (is = (+ kupu 4) end))
           (is string= "kupu" (third (tuatara.defaults::spelling-word-at b (+ kupu 2)))))
      (tuatara.buffer:kill-buffer b)))
  ;; a word added to one language's list is right where that language is asked, not in another's
  (let ((tuatara.defaults::*spelling-answers* (make-hash-table :test 'equal :synchronized t))
        (tuatara.defaults::*speller* (cons sb-thread:*current-thread* (sb-concurrency:make-mailbox))))
    (setf (gethash "kia" (tuatara.defaults::spelling-table '("en_NZ"))) :wrong
          (gethash "kia" (tuatara.defaults::spelling-table '("de_DE"))) :wrong)
    (tuatara.defaults::spelling-add '("en_NZ") "kia" "en_NZ")
    (is eq :right (gethash "kia" (tuatara.defaults::spelling-table '("en_NZ"))))
    (is eq :wrong (gethash "kia" (tuatara.defaults::spelling-table '("de_DE"))))))

(define-test (spellcheck missing-dictionary-said)
  ;; a language with no dictionary here: said once, by the speller, without the editor asking again and again
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("xx_NOPE"))
            (tuatara.defaults::*spelling-reports* (make-hash-table :test 'equal)))
        (let ((f (run-keys (append (spellcheck-keys) (list (lambda () (sleep 0.3)) ""))
                           :text (format nil "Some words.~%")
                           :width 100
                           :height 6)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Spellcheck: no dictionary for xx_NOPE"))))))

(define-test (spellcheck file-word-list-kept-past-edits-above)
  ;; an edit further up leaves the file's own word list as read, nothing of its end copied;
  ;; an edit to the list is read
  (let ((b (tuatara.buffer:make-buffer "*local words*"
                                       :text (format nil
                                                     "~a~%LocalWords: Qwzxk~%"
                                                     (make-string 200000 :initial-element #\a)))))
    (unwind-protect
         (flet ((consed-after-edit (reach)
                  (let ((tuatara.defaults::*local-words-reach* reach))
                    (tuatara.defaults::local-words b)
                    (loop repeat 3
                          minimize (progn (tuatara.buffer:buffer-insert b 0 "b")
                                          (nth-value 2 (tuatara.bench::measuring (tuatara.defaults::local-words b))))))))
           (true (gethash "Qwzxk" (tuatara.defaults::local-words b)))
           (let ((per-octet (/ (- (consed-after-edit 65536) (consed-after-edit 16384)) 49152.0)))
             (true (< per-octet 0.05) "~,3f octets consed for each octet of the end looked at" per-octet))
           (true (gethash "Qwzxk" (tuatara.defaults::local-words b)))
           (tuatara.buffer:buffer-insert b (1- (tuatara.buffer:buffer-size b)) " Vrbltz")
           (true (gethash "Vrbltz" (tuatara.defaults::local-words b)))
           (tuatara.buffer:buffer-insert b 0 "c")
           (true (gethash "Vrbltz" (tuatara.defaults::local-words b))))
      (tuatara.buffer:kill-buffer b))))

(define-test (spellcheck shown-rows-read-after-waiting)
  ;; the window's rows are read again once the speller has answered: a redraw meanwhile
  ;; fills the rows it showed before with other text
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "Some words.~%") :width 60 :height 6)
    (declare (ignore f))
    (let* ((tuatara.command:*editor* editor)
           (window (tuatara.command:editor-window editor))
           (redrawn (vector))
           (read '()))
      (sb-int:encapsulate 'tuatara.defaults::spelling-in-rows 'rows-read
                          (lambda (function buffer rows syntax)
                            (declare (ignore function buffer syntax))
                            (push rows read)
                            (values '() (if (rest read) '() (list (list 0 4 "Some"))) '("en_US"))))
      (sb-int:encapsulate 'tuatara.defaults::spelling-ask 'rows-read (lambda (function &rest arguments)
                                                                        (declare (ignore function arguments))))
      (sb-int:encapsulate 'tuatara.command:wait-until-interruptibly 'rows-read
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (setf (tuatara.display:window-rows window) redrawn)
                            t))
      (unwind-protect (tuatara.defaults::spelling-answered-in window)
        (sb-int:unencapsulate 'tuatara.defaults::spelling-in-rows 'rows-read)
        (sb-int:unencapsulate 'tuatara.defaults::spelling-ask 'rows-read)
        (sb-int:unencapsulate 'tuatara.command:wait-until-interruptibly 'rows-read))
      (is = 2 (length read))
      (is eq redrawn (first read)))))

(define-test (spellcheck shown-words-kept-while-unchanged)
  ;; the cursor moving over text that stays as it was finds its words spelt wrong once, not
  ;; at every redraw; a change to the text finds them again
  (let ((tuatara.defaults::*spellcheck-languages* '("xx_KEPT"))
        (tuatara.defaults::*modal-editing* nil)
        (table (tuatara.defaults::spelling-table '("xx_KEPT")))
        (calls 0) (moving nil))
    (dolist (word '("Some" "words" "here" "more")) (setf (gethash word table) :right))
    (setf (gethash "wrnog" table) :wrong)
    (sb-int:encapsulate 'tuatara.defaults::spelling-words 'counted
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect
         (let ((f (run-keys (list "M-x s p e l l c h e c k - m o d e RET" :tick (lambda () (setf calls 0))
                                  "C-f" :tick "C-f" :tick "C-f" :tick "C-b" :tick
                                  (lambda () (setf moving calls calls 0))
                                  "M-> m o r e" :tick)
                            :text (format nil "Some wrnog words here.~%") :width 60 :height 6)))
           (is equal '("wrnog") (spelt-wrong f))
           (true (<= moving 1) "words read ~d times for four moves" moving)
           (true (plusp calls)))
      (sb-int:unencapsulate 'tuatara.defaults::spelling-words 'counted)
      (remhash "xx_KEPT" tuatara.defaults::*spelling-answers*))))

(define-test (spellcheck secret-lot-failing-told-by-its-kind)
  ;; a lot of words of a secret text the speller fails on: the debug log says the kind of failure only
  (let ((tuatara.defaults::*spelling-wanted* '())
        (tuatara.defaults::*spelling-draining* t)
        (table (make-hash-table :test 'equal)))
    (setf (gethash "kiwi" table) :asked)
    (drain-debug-reports)
    (sb-int:encapsulate 'tuatara.defaults::spelling-of 'test-failing
                        (lambda (function languages word)
                          (declare (ignore function languages))
                          (error "the speller failed on ~a words" word)))
    (unwind-protect
         (progn
           (tuatara.runtime:set-debug t)
           (setf tuatara.defaults::*spelling-wanted* (list (list* '() table t '("kiwi"))))
           (tuatara.defaults::spelling-drain)
           (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                              while report collect (princ-to-string (fourth report)))))
             (true (find "a simple-error" texts :test #'search) "~s" texts)
             (false (find "kiwi" texts :test #'search) "~s" texts)))
      (sb-int:unencapsulate 'tuatara.defaults::spelling-of 'test-failing)
      (drain-debug-reports))))

(define-test (spellcheck local-words-in-crlf-text)
  ;; in a file whose lines end with a carriage return and a newline, the list's last word is read
  ;; without the carriage return, and a new list line ends as the others do
  (let ((b (tuatara.buffer:make-buffer "*crlf words*"
                                       :text (format nil "Some text.~c~%# LocalWords: Qwzxk Vrbltz~c~%"
                                                     #\Return #\Return))))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-line-ending b) :crlf)
           (tuatara.modes:set-major-mode b 'tuatara.defaults::bash-mode)
           (true (gethash "Vrbltz" (tuatara.defaults::local-words b)))
           (is eq :listed (tuatara.defaults::add-local-word b "Vrbltz"))
           (let ((tuatara-user:*fill-column* 20))
             (tuatara.defaults::add-local-word b "Plongth"))
           (is string= (format nil "Some text.~c~%# LocalWords: Qwzxk Vrbltz~c~%# LocalWords: Plongth~c~%"
                               #\Return #\Return #\Return)
               (tuatara.buffer:buffer-string b)))
      (tuatara.buffer:kill-buffer b))))

(define-test (spellcheck local-words-before-the-end-of-a-comment)
  ;; a word added to a list in a comment that ends on its line goes before the comment's end
  (loop for (mode text expected) in '((tuatara.defaults::c-mode "/* LocalWords: foo */" "/* LocalWords: foo Otaki */")
                                      (tuatara.defaults::c-mode "/* LocalWords: foo*/" "/* LocalWords: foo Otaki */")
                                      (tuatara.defaults::c-mode "// LocalWords: foo  " "// LocalWords: foo Otaki  ")
                                      (tuatara.defaults::text-mode "LocalWords: foo" "LocalWords: foo Otaki"))
        do (let ((b (tuatara.buffer:make-buffer "*list in a comment*" :text (format nil "~a~%" text))))
             (unwind-protect
                  (progn (tuatara.modes:set-major-mode b mode)
                         (tuatara.defaults::add-local-word b "Otaki")
                         (is string= (format nil "~a~%" expected) (tuatara.buffer:buffer-string b))
                         (true (gethash "Otaki" (tuatara.defaults::local-words b))))
               (tuatara.buffer:kill-buffer b)))))

(define-test (spellcheck local-words-cost-little-a-key)
  ;; each key typed in a small file looks for its word list again, and makes next to nothing doing so
  (let ((b (tuatara.buffer:make-buffer "*small file*"
                                       :text (format nil "~a~%LocalWords: Qwzxk~%" (make-string 60000 :initial-element #\a)))))
    (unwind-protect
         (progn
           (tuatara.defaults::local-words b)
           (true (< (loop repeat 5
                          minimize (progn (tuatara.buffer:buffer-insert b 10 "b")
                                          (nth-value 2 (tuatara.bench::measuring (tuatara.defaults::local-words b)))))
                    8192))
           (true (gethash "Qwzxk" (tuatara.defaults::local-words b)))
           (tuatara.buffer:buffer-insert b (- (tuatara.buffer:buffer-size b) 1) " Vrbltz")
           (true (gethash "Vrbltz" (tuatara.defaults::local-words b))))
      (tuatara.buffer:kill-buffer b))))

(define-test (spellcheck search-stopped)
  ;; C-g while the speller is waited for stops the search at once, and nothing is claimed of the words
  (let ((waits 0) (tuatara-user:*modal-editing* nil))
    (with-functions-replaced ((tuatara.defaults::enchant-p (lambda () t))
                              (tuatara.defaults::spelling-ask (lambda (&rest arguments) (declare (ignore arguments)) nil))
                              (tuatara.command:wait-until-interruptibly
                               (lambda (&rest arguments) (declare (ignore arguments)) (incf waits) nil)))
      (loop for (command from) in '(("n e x t" "M-<") ("p r e v i o u s" "M->") ("c o r r e c t" "M->"))
            do (setf waits 0)
               (let ((f (run-keys (format nil "~a M-x s p e l l c h e c k - ~a RET" from command)
                                  :text (format nil "~{~a~%~}" (loop repeat 300 collect "wrongg wordd heree"))
                                  :width 80)))
                 (true (<= waits 1) "~a: ~d waits" command waits)
                 (false (tuatara.frontend.fake:fake-frame-showing f "No word spelt wrong") "~a" command))))))

(define-test (spellcheck dictionary-error-marks-nothing)
  ;; a word the dictionary fails on is not said to be wrong
  (loop for (answer right) in '((0 t) (1 nil) (-1 t))
        do (with-functions-replaced ((tuatara.defaults::%enchant-check
                                      (lambda (&rest arguments) (declare (ignore arguments)) answer)))
             (is eq right (and (tuatara.defaults::enchant-right-p nil "word") t) "~d" answer))))

(define-test (spellcheck locale-languages-made-once)
  ;; the locale's languages are worked out once, not at every frame: the environment is not read again
  (let ((reads 0))
    (tuatara.defaults::locale-languages)
    (sb-int:encapsulate 'tuatara.runtime:own-variable 'count
                        (lambda (function name) (incf reads) (funcall function name)))
    (unwind-protect
         (is eq (tuatara.defaults::locale-languages) (tuatara.defaults::locale-languages))
      (sb-int:unencapsulate 'tuatara.runtime:own-variable 'count))
    (is = 0 reads)))

(define-test (spellcheck enchant-missing-said-without-a-key)
  ;; without enchant, what is said once is said from a mark of its own: no key made for the languages each frame
  (let ((keys 0) (tuatara.defaults::*enchant-missing-said* t))
    (sb-int:encapsulate 'tuatara.defaults::enchant-p 'missing (lambda (function) (declare (ignore function)) nil))
    (sb-int:encapsulate 'tuatara.defaults::languages-key 'count
                        (lambda (function languages) (incf keys) (funcall function languages)))
    (unwind-protect
         (dotimes (i 3) (tuatara.defaults::spelling-note-languages '("en_NZ")))
      (sb-int:unencapsulate 'tuatara.defaults::languages-key 'count)
      (sb-int:unencapsulate 'tuatara.defaults::enchant-p 'missing))
    (is = 0 keys)))

(define-test (spellcheck nothing-spelt-without-enchant)
  ;; without enchant the rows are not read again at every frame, and no word is marked as asked
  (let ((read 0))
    (sb-int:encapsulate 'tuatara.defaults::enchant-p 'missing (lambda (function) (declare (ignore function)) nil))
    (sb-int:encapsulate 'tuatara.defaults::spelling-in-rows 'counted
                        (lambda (function &rest arguments) (incf read) (apply function arguments)))
    (unwind-protect
         (progn
           (run-keys (list "M-x s p e l l c h e c k - m o d e RET" :tick :tick "a b" :tick)
                     :text (format nil "Qwzxk wrods here~%") :width 60)
           (is = 0 read)
           (false (tuatara.defaults::spelling-ask '("en_US") '("Qwzxk"))))
      (sb-int:unencapsulate 'tuatara.defaults::spelling-in-rows 'counted)
      (sb-int:unencapsulate 'tuatara.defaults::enchant-p 'missing))))

(define-test (spellcheck next-with-a-negative-count)
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US")) (text (format nil "qwzxk here zxqwv here wzqxk~%")))
        (flet ((at (point command)
                 (session-point (nth-value 1 (session-in :text-mode text (format nil "C-u - 1 M-x ~{~a~^ ~} RET"
                                                                                 (map 'list #'string command))
                                                         :point point)))))
          (is = 11 (at 22 "spellcheck-next"))
          (is = 11 (at 0 "spellcheck-previous"))))))

(define-test (spellcheck corrected-where-the-word-is-now)
  ;; text that comes in before the word while its correction is asked for: the word is corrected where it is
  ;; then, and nothing is when it is gone
  (if (not (tuatara.defaults::enchant-p))
      (skip "enchant is not installed" (true nil))
      (let ((tuatara.defaults::*spellcheck-languages* '("en_US")))
        (flet ((corrected (change)
                 (session-text (nth-value 1 (run-keys-in-turns
                                             (list "M-x s p e l l c h e c k - c o r r e c t RET"
                                                   (lambda () (funcall change (tuatara.buffer:find-buffer "*scratch*")))
                                                   "f i n e RET")
                                             :text (format nil "here qwzxk here~%")
                                             :mode 'tuatara.defaults::text-mode)))))
          (is string= (format nil "more words here fine here~%")
              (corrected (lambda (b) (tuatara.buffer:buffer-insert b 0 "more words "))))
          (is string= (format nil "here  here~%")
              (corrected (lambda (b) (tuatara.buffer:buffer-delete b 5 10))))))))
