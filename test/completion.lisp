;;;; test/completion.lisp --- Matching in any order, the completion minibuffer, key hints.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test completion
  :description "Matching in any order and sorting, completing reads through the fake frontend, the key-hint panel.")

(define-test (completion word-start-by-a-capital)
  ;; what is typed found at a word's start ranks and counts alike, the word begun by a separator or by a capital
  (flet ((score (folded string) (multiple-value-list (tuatara.command::component-score folded string nil))))
    (is equal '(104 0) (score "buffer" "killBuffer"))
    (is equal '(105 0) (score "buffer" "kill-buffer"))
    (is equal '(105 0) (score ".em" "conf/.emacs") "a separator after another")
    (is equal '(155 1) (score "uffer" "kil-Buffer") "inside a word")))

(define-test (completion hints-only-of-keys-that-can-be-typed)
  ;; under a prefix that one keymap has and the next runs a command on, or takes away, the keymaps after are not
  ;; reached by typing: their keys are not hinted
  (flet ((keymap (keys binding)
           (let ((map (tuatara.command:make-keymap :name "a test's")))
             (tuatara.command:define-key map keys binding)
             map))
         (hints (&rest maps) (tuatara.command:prefix-entries maps (tuatara.frontend:parse-key-sequence "g"))))
    (let ((first (keymap "g a" 'forward-char)) (last (keymap "g x" 'backward-char)))
      (is equal '(("a" . "forward-char") ("x" . "backward-char")) (hints first last))
      (is equal '(("a" . "forward-char")) (hints first (keymap "g" 'undo) last))
      (is equal '(("a" . "forward-char")) (hints first (keymap "g" :undefined) last)))))

(define-test (completion matching)
  (is eq :prefix (tuatara.command:component-match "for" "forward-char"))
  (is eq :substring (tuatara.command:component-match "ward" "forward-char"))
  (is eq :initialism (tuatara.command:component-match "fc" "forward-char"))
  (is eq :initialism (tuatara.command:component-match "sbke" "save-buffers-kill-editor"))
  (is eq :flex (tuatara.command:component-match "fwdc" "forward-char"))
  (false (tuatara.command:component-match "xyz" "forward-char"))
  ;; upper case makes a component case-sensitive
  (is eq :prefix (tuatara.command:component-match "for" "Forward"))
  (false (tuatara.command:component-match "For" "forward"))
  (let* ((names '("forward-char" "backward-char" "end-of-buffer" "beginning-of-buffer" "find-file"))
         (cands (mapcar #'tuatara.command:make-candidate names)))
    (flet ((strings (input &optional history)
             (map 'list #'tuatara.command:candidate-string
                  (tuatara.command:filter-candidates input cands :history history))))
      ;; components in any order, all must match
      (is equal '("end-of-buffer" "beginning-of-buffer") (strings "buffer of"))
      (is equal '("end-of-buffer") (strings "of end"))
      ;; empty input matches everything, shorter first
      (is = 5 (length (strings "")))
      ;; prefix matches rank before substring matches, shorter before longer
      (is equal '("forward-char" "backward-char") (strings "char"))
      (is equal '("find-file" "forward-char") (subseq (strings "f") 0 2))
      ;; history comes first
      (is equal '("backward-char" "forward-char") (strings "char" '("backward-char")))))
  ;; the name typed exactly comes before history, ranks and better-placed matches
  (flet ((strings (input names &rest keys)
           (map 'list #'tuatara.command:candidate-string
                (apply #'tuatara.command:filter-candidates input (mapcar #'tuatara.command:make-candidate names) keys))))
    (is equal '("g.txt" "long.txt") (strings "g.txt" '("g.txt" "long.txt") :history '("long.txt")))
    (is equal '("emo.txt" "emo2.txt") (strings "emo.txt" '("emo2.txt" "emo.txt") :history '("emo2.txt")))
    (is equal '("emo" "emo2.txt" "demo") (strings "emo" '("demo" "emo2.txt" "emo") :history '("emo2.txt" "demo")))
    (is equal '("ab" "xab") (strings "ab" '("xab" "ab") :keep-order t))
    ;; a closer match before history and ranks, which order those matching as closely
    (is equal '("latex-templates/" "docx-templates/")
        (strings "lat" '("docx-templates/" "latex-templates/") :history '("docx-templates/")))
    (is equal '("docx-templates/" "latex-templates/")
        (strings "tem" '("latex-templates/" "docx-templates/") :history '("docx-templates/")))
    (is equal '("latex-templates/" "docx-templates/" "note-templates/")
        (map 'list #'tuatara.command:candidate-string
             (tuatara.command:filter-candidates
              "lat" (list (tuatara.command:make-candidate "note-templates/")
                          (tuatara.command:make-candidate "docx-templates/" :rank 0)
                          (tuatara.command:make-candidate "latex-templates/")))))
    (is equal '("my-latex.tex" "latest.org")
        (strings "lat" '("latest.org" "my-latex.tex") :history '("my-latex.tex")))
    ;; every entry of the history before a ranked candidate, whatever its place and the rank
    (is equal '("cc" "bb" "aa")
        (map 'list #'tuatara.command:candidate-string
             (tuatara.command:filter-candidates
              "" (list (tuatara.command:make-candidate "aa" :rank 0)
                       (tuatara.command:make-candidate "bb")
                       (tuatara.command:make-candidate "cc"))
              :history '("x1" "cc" "bb"))))
    (is equal "ab" (tuatara.command:candidate-string
                    (aref (tuatara.command:filter-candidates
                           "ab" (list (tuatara.command:make-candidate "ab")
                                      (tuatara.command:make-candidate "abc" :rank 0)))
                          0))))
  ;; among file names, those with most of what is typed in one piece and nearest the start first
  (is equal '("report-2026.org" "old-report.org" "draft-rep.org" "ripe-pears.org")
      (map 'list #'tuatara.command:candidate-string
           (tuatara.command:filter-candidates "rep" (mapcar #'tuatara.command:make-candidate
                                                            '("ripe-pears.org"
                                                              "draft-rep.org"
                                                              "old-report.org"
                                                              "report-2026.org"))))))

(define-modal-test (completion m-x-and-buffers)
  ;; partial, out-of-order input selects end-of-buffer; RET runs it
  (multiple-value-bind (f editor) (run-keys "M-x b u f SPC e n d RET" :text "abc")
    (declare (ignore f))
    (is = 3 (session-point editor)))
  ;; C-n moves to the next candidate: "forward-" matches forward-char first,
  ;; then forward-sexp, which moves over the whole word
  (multiple-value-bind (f editor) (run-keys "M-x f o r w a r d - RET" :text "abc")
    (declare (ignore f))
    (is = 1 (session-point editor)))
  (multiple-value-bind (f editor) (run-keys "M-x f o r w a r d - C-n RET" :text "abc")
    (declare (ignore f))
    (is = 3 (session-point editor)))
  ;; the panel shows candidates with annotations while the minibuffer is open
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 20)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "x")
    (setf tuatara.defaults::*command-history* '())
    (tuatara.frontend.fake:fake-queue-keys f "M-x e n d SPC o f SPC b u f")
    (tuatara.command:run-editor f
                                :setup #'tuatara.defaults:install-defaults
                                :buffer (tuatara.buffer:find-buffer "*scratch*"))
    (multiple-value-bind (screen spans row-faces) (tuatara.frontend.fake:fake-frame-with f "M-x end of buf")
      (declare (ignore spans))
      (is eq :completion-selected (aref row-faces (position-if (lambda (row) (search "end-of-buffer" row)) screen))))
    (true (tuatara.frontend.fake:fake-frame-showing f "end-of-buffer" "Move point to the end"))
    (true (tuatara.frontend.fake:fake-frame-showing f "end-of-buffer" "M->"))
    (true (tuatara.frontend.fake:fake-frame-showing f "M-x end of buf")))
  ;; switching buffers by a fragment of the name (the current buffer is not offered)
  (multiple-value-bind (f editor) (run-keys "C-x b o t h e r C-j C-x b s c r RET i z C-g" :text "")
    (declare (ignore f))
    (is string= "*scratch*"
        (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
    (is string= "z" (session-text editor))
    (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "other")))
  ;; C-j submits the typed text as a new buffer name even though candidates exist
  (multiple-value-bind (f editor) (run-keys "C-x b n e w b u f C-j" :text "")
    (declare (ignore f))
    (is string= "newbuf"
        (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
    (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "newbuf"))))

(define-test (completion completing-files)
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "tuatara-fc-~a/" (random 1000000)) (uiop:temporary-directory)))))
    (ensure-directories-exist (merge-pathnames "sub/" dir))
    (with-open-file (o (merge-pathnames "alpha.txt" dir) :direction :output) (write-string "A" o))
    (with-open-file (o (merge-pathnames "beta.txt" dir) :direction :output) (write-string "B" o))
    (unwind-protect
         (progn
           ;; type the directory, then "bet" to narrow, RET opens beta.txt
           (let ((keys (format nil "C-x C-f C-a C-k ~{~a ~}b e t RET"
                               (map 'list (lambda (c) (string c)) (namestring dir)))))
             (multiple-value-bind (f editor) (run-keys keys :text "")
               (declare (ignore f))
               (is string= "B" (session-text editor))))
           ;; TAB on a directory candidate descends into it
           (let ((keys (format nil
                               "C-x C-f C-a C-k ~{~a ~}s u TAB"
                               (map 'list (lambda (c) (string c)) (namestring dir)))))
             (let ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 12)))
               (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
                 (when scratch (tuatara.buffer:kill-buffer scratch)))
               (tuatara.buffer:make-buffer "*scratch*" :text "")
               (tuatara.frontend.fake:fake-queue-keys f keys)
               (tuatara.command:run-editor f
                                           :setup #'tuatara.defaults:install-defaults
                                           :buffer (tuatara.buffer:find-buffer "*scratch*"))
               (true (tuatara.frontend.fake:fake-frame-showing f (concatenate 'string (namestring dir) "sub/"))))))
      (dolist (b (remove-if-not (lambda (b) (and (tuatara.buffer:buffer-file b)
                                                 (search (namestring dir) (namestring (tuatara.buffer:buffer-file b)))))
                                tuatara.buffer:*buffers*))
        (tuatara.buffer:kill-buffer b))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(define-modal-test (completion key-hints)
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 140 :height 20)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "")
    (tuatara.frontend.fake:fake-queue-keys f "C-x")
    (tuatara.command:run-editor f
                                :setup #'tuatara.defaults:install-defaults
                                :buffer (tuatara.buffer:find-buffer "*scratch*"))
    (true (tuatara.frontend.fake:fake-frame-showing f "C-f find-file"))
    (true (tuatara.frontend.fake:fake-frame-showing f "C-s save-buffer"))
    (true (tuatara.frontend.fake:fake-frame-showing f "C-x-")))
  ;; the NORMAL-state prefix g shows its entries too
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 12)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "")
    (tuatara.frontend.fake:fake-queue-keys f "g")
    (tuatara.command:run-editor f
                                :setup #'tuatara.defaults:install-defaults
                                :buffer (tuatara.buffer:find-buffer "*scratch*"))
    (true (tuatara.frontend.fake:fake-frame-showing f "j join-selected-lines"))))

(define-test (completion counting-candidates)
  ;; before the prompt: the selected candidate's place and how many match, as typed
  (multiple-value-bind (f editor) (run-keys "M-x e n d - o f - b u f" :text "abc" :width 80 :height 12)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "1/1    M-x end-of-buf")))
  (multiple-value-bind (f editor) (run-keys "M-x f o r w a r d - C-n" :text "abc" :width 80 :height 12)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "2/12   M-x forward-")))
  ;; nothing matches: ! where a match is needed, * where the text typed will do
  (multiple-value-bind (f editor) (run-keys "M-x z q x q z" :text "abc" :width 80 :height 12)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "!/0    M-x zqxqz")))
  (multiple-value-bind (f editor) (run-keys "C-x b z q x q z" :text "abc" :width 80 :height 12)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "*/0    Switch to buffer: zqxqz")))
  (let ((tuatara-user:*show-completion-count* nil))
    (multiple-value-bind (f editor) (run-keys "M-x z q x q z" :text "abc" :width 80 :height 12)
      (declare (ignore editor))
      (false (tuatara.frontend.fake:fake-frame-showing f "!/0")))))

(define-test (completion the-panel-layout)
  ;; the prompt comes right under the mode line, the candidates under it, the
  ;; selected one first: the mode line and the selection never touch
  (multiple-value-bind (f editor) (run-keys "M-x e n d SPC o f SPC b u f" :text "abc" :width 80 :height 16)
    (declare (ignore editor))
    (multiple-value-bind (screen spans row-faces) (tuatara.frontend.fake:fake-frame-with f "M-x end of buf")
      (declare (ignore spans))
      (let ((prompt (position-if (lambda (row) (search "M-x end of buf" row)) screen))
            (selected (position :completion-selected row-faces)))
        (is eq :mode-line (aref row-faces (1- prompt)))
        (is = (1+ prompt) selected)
        ;; the annotation ends at the last column but one, the documentation in the
        ;; right half, its keys before it
        (let ((row (aref screen selected)))
          (is = 79 (length row))
          (is = 40 (search "Move point to the end of the buffer." row))
          ;; the keys in brackets right after the name
          (is = 0 (search "end-of-buffer (" row))
          (true (< (search "M->" row) 40))))))
  ;; with *prompt-above-candidates* NIL, the prompt is on the bottom row, under them
  (let ((tuatara-user:*prompt-above-candidates* nil))
    (multiple-value-bind (f editor) (run-keys "M-x e n d SPC o f SPC b u f" :text "abc" :width 80 :height 16)
      (declare (ignore editor))
      (multiple-value-bind (screen spans row-faces) (tuatara.frontend.fake:fake-frame-with f "M-x end of buf")
        (declare (ignore spans))
        (is = 15 (position-if (lambda (row) (search "M-x end of buf" row)) screen))
        (true (< (position :completion-selected row-faces) 15))))))

;; fitting fields to a row writes each one's control characters out once, however often it is measured
(define-test (completion fields-written-out-once)
  (let ((written 0)
        (fields (list (format nil "a~cb" #\Tab) (list (format nil "c~cd" #\Tab) :list-size -8)
                      (list (format nil "e~cf" #\Tab) :list-date 1/2))))
    (sb-int:encapsulate 'tuatara.display:escape-controls 'counting
                        (lambda (function text &rest more)
                          (let ((shown (apply function text more)))
                            (unless (eq shown text) (incf written))
                            shown)))
    (unwind-protect (tuatara.command:fit-fields fields 20 :row-width 40)
      (sb-int:unencapsulate 'tuatara.display:escape-controls 'counting))
    (is = 3 written)))

;; a question asked while another is open is refused, the open one keeping its candidates
(define-test (completion a-second-question-leaves-the-first-its-candidates)
  (let ((outer nil) (after nil) (refused nil))
    (run-keys (list "M-x"
                    (lambda ()
                      (let ((editor tuatara.command:*editor*))
                        (setf outer (tuatara.command:editor-completion editor))
                        (handler-case (tuatara.command:completing-read "Other: " '("zzz"))
                          (tuatara.runtime:refusal () (setf refused t)))
                        (setf after (tuatara.command:editor-completion editor))))
                    "C-g"))
    (true refused)
    (true outer)
    (is eq outer after)))

;; the commands bound to the keys that end a question do so when called as commands
(define-test (completion minibuffer-commands-act-when-called)
  (let ((quit nil) (answer nil) (keymap (tuatara.command:make-keymap)))
    (tuatara.command:define-key keymap "C-c" 'tuatara.command::minibuffer-submit-input)
    (run-keys (list "M-x"
                    (lambda ()
                      (handler-case (funcall (tuatara.command::find-command 'tuatara.command::minibuffer-cancel))
                        (tuatara.runtime:quit () (setf quit t))))
                    "C-g"
                    (lambda () (setf answer (tuatara.command:read-string "Name: " :initial "typed" :keymap keymap)))
                    "C-c"))
    (true quit)
    (is string= "typed" answer)))

(tuatara.command:define-command question-key-fails-test-command ()
  "Fail, as a command a question's own key runs may."
  (error "failed for a test"))

;; a key of a question whose command fails says so, and the question goes on
(define-test (completion failing-key-leaves-the-question-asked)
  (let ((answer nil) (keymap (tuatara.command:make-keymap)))
    (tuatara.command:define-key keymap "C-c" 'question-key-fails-test-command)
    (run-keys (list (lambda () (setf answer (tuatara.command:read-string "Name: " :initial "typed" :keymap keymap)))
                    "C-c" "a" "RET"))
    (is string= "typeda" answer)))

;; a key sequence begun in a question and left unfinished when it ends is not taken up after it
(define-test (completion question-leaves-no-keys-pending)
  (let ((pending :unread) (keymap (tuatara.command:make-keymap)))
    (tuatara.command:define-key keymap "C-c x" 'tuatara.command::minibuffer-submit-input)
    (run-keys (list (lambda ()
                      (handler-case (tuatara.command:read-string "Name: " :keymap keymap)
                        (tuatara.runtime:quit () nil))
                      (setf pending (tuatara.command::editor-pending tuatara.command:*editor*)))
                    "C-c"))
    (is eq nil pending)))

;; C-y over the text a question offers, selected, takes its place
(define-test (completion paste-replaces-the-offered-text)
  (let ((answer nil)
        (f (tuatara.frontend.fake:make-fake-frontend :width 40 :height 8)))
    (setf (tuatara.frontend.fake:fake-clipboard f) "pasted")
    (tuatara.frontend.fake:fake-queue-event
     f (lambda () (setf answer (tuatara.command:read-string "Name: " :initial "offered" :select-initial t))))
    (tuatara.frontend.fake:fake-queue-keys f "C-y RET")
    (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)
    (is string= "pasted" answer)))

(define-test (completion groups-and-highlights)
  ;; each group's candidates come together, where its best one comes
  (let ((cands (vector (tuatara.command:make-candidate "a1" :group "A")
                       (tuatara.command:make-candidate "b1" :group "B")
                       (tuatara.command:make-candidate "a2" :group "A"))))
    (is equal '("a1" "a2" "b1") (map 'list #'tuatara.command:candidate-string (tuatara.command:group-candidates cands)))
    (let ((plain (vector (tuatara.command:make-candidate "x"))))
      (is eq plain (tuatara.command:group-candidates plain))))
  ;; the parts the words typed match, each word in its face
  (is equal '((0 3 :completion-match-1) (7 10 :completion-match-0))
      (tuatara.command:match-spans '("buf" "end") "end-of-buffer"))
  ;; initials and scattered letters are shown where they matched
  (is equal '((0 1 :completion-match-0) (8 9 :completion-match-0))
      (tuatara.command:match-spans '("fc") "forward-char"))
  (is equal '((0 1 :completion-match-0) (4 5 :completion-match-0))
      (tuatara.command:match-spans '("fa") "forward"))
  (is equal '() (tuatara.command:match-spans '("zz") "forward")))

(define-test (completion fitting-rows)
  ;; a name with keys after it, wider than a narrow row, and an annotation
  (dolist (width '(20 30 40))
    (true (stringp (first (tuatara.command::candidate-row
                           (tuatara.command:make-candidate "a-command-with-a-rather-long-name" :suffix '("(C-x C-f)"))
                           nil width '() nil "Does something or other that is long")))))
  ;; a prompt in a frame too narrow to leave any room for the answer
  (is string= "" (nth-value 1 (tuatara.command::prompt-broken "Open file: " 15 -3)))
  ;; cut at the end, or in the middle keeping the directory and the name
  (is string= "abcde…" (tuatara.display:fit-columns "abcdefghij" nil 6))
  (is string= "abcdefghij" (tuatara.display:fit-columns "abcdefghij" nil 10))
  (is string= "/hom…s/file.txt" (tuatara.display:fit-columns "/home/user/documents/file.txt" nil 15 :middle t))
  ;; the ellipsis given stands for the middle cut out too
  (is string= "a...hij" (tuatara.display:fit-columns "abcdefghij" nil 7 :middle t :ellipsis "..."))
  (multiple-value-bind (string spans) (tuatara.display:fit-columns "abcdefghij" '((0 3 :a) (8 10 :b)) 7 :middle t)
    (is string= "ab…ghij" string)
    (is equal '((0 2 :a) (5 7 :b)) spans))
  ;; a long text cut to a few columns is looked at only as far as the cut, not to its end; a mark after the cut
  ;; still joins the last character kept
  (let ((long (make-string 50000000 :initial-element #\a :element-type 'base-char)) (start (monotonic-seconds)))
    (dotimes (i 10)
      (is = 10 (tuatara.display:chars-in-columns long 10))
      (is string= "abcdefghi…" (tuatara.display:fit-columns (replace long "abcdefghij") nil 10)))
    (true (< (- (monotonic-seconds) start) 1/10)))
  (is = 4 (tuatara.display:chars-in-columns (format nil "abc~c" (code-char #x301)) 3))
  (is = 2 (tuatara.display:chars-in-columns (format nil "abc~c" (code-char #x301)) 2))
  ;; a wide character takes two columns
  (is = 6 (tuatara.command:panel-columns (format nil "a~a~ab" (code-char #x4E2D) (code-char #x6587))))
  ;; control, direction and invisible characters written out as everywhere else, their widths counted so
  (destructuring-bind (string face spans)
      (tuatara.command::candidate-row (tuatara.command:make-candidate (format nil "tab~cname~cgnp" #\Tab (code-char #x202E)))
                                      nil 40 nil '("name") (list (format nil "zw~csp" (code-char #x200B))))
    (declare (ignore face))
    (is string= "tab^Iname<202E>gnp" (subseq string 0 18))
    (is = 39 (tuatara.command:panel-columns string))
    (is string= "zw<200B>sp" (subseq string 29))
    (is equal '(5 9 :completion-match-0) (first spans)))
  (is string= (format nil "~a <200B> " (make-string 4 :initial-element tuatara.command::*group-line-character*))
      (subseq (first (tuatara.command::group-title-row (string (code-char #x200B)) 20)) 0 12))
  ;; fields at the right give way from the left when there is no room
  (let ((fields '(("-rw-r--r--" nil) ("1.0 kB" :list-size -8) ("2 days ago" :list-date -12))))
    (is string= "-rw-r--r--    1.0 kB    2 days ago" (tuatara.command:fit-fields fields 40))
    (is string= "  1.0 kB    2 days ago" (tuatara.command:fit-fields fields 24))
    (is string= "  2 days ago" (tuatara.command:fit-fields fields 13)))
  ;; a share of the row takes what the others leave it
  (let ((fields '(("C-x f" :completion-key)
                  ("Set the column lines are filled to, as it is." :completion-annotation 1/2))))
    (is string= "C-x f  Set the column lines are fil…" (tuatara.command:fit-fields fields 36 :row-width 80))
    (is string= "C-x f  Set the column lines are filled to, as it is.  "
        (tuatara.command:fit-fields fields 80 :row-width 94)))
  ;; the first sentence of a docstring, on one line
  (is string= "Insert the text." (tuatara.command:first-sentence (format nil "Insert the text.  More here.")))
  (is string= "Line one continues here."
      (tuatara.command:first-sentence (format nil "Line one~%continues here. Second.")))
  (is string= "No stop" (tuatara.command:first-sentence (format nil "No stop~%~%New paragraph")))
  (is string= "Uses v1.2 today." (tuatara.command:first-sentence "Uses v1.2 today. Then."))
  (is string= "" (tuatara.command:first-sentence nil)))

(define-test (completion beside-files)
  (let ((now (encode-universal-time 0 0 12 28 9 2026)))
    (flet ((ago (seconds)
             (tuatara.defaults::age-words (* (- now seconds tuatara.dates:+unix-epoch+) 1000000000) now)))
      (is string= "42 s ago" (ago 42))
      (is string= "1 min ago" (ago 90))
      (is string= "3 h ago" (ago (* 3 3600)))
      (is string= "1 day ago" (ago 86400))
      (is string= "2 days ago" (ago (* 2 86400)))
      (is string= "8 Sep 12:00" (ago (* 20 86400)))
      (is string= "28 Sep 2025" (ago (* 365 86400)))
      (let ((tuatara-user:*relative-age-limit* 0))
        (is string= "28 Sep 11:59" (ago 60)))))
  (flet ((modes (mode) (first (tuatara.defaults::mode-field mode))))
    (is string= "drwxr-xr-x" (modes #o40755))
    (is string= "-rw-r--r--" (modes #o100644))
    (is string= "-rwsr-xr-x" (modes #o104755))
    (is string= "drwxrwxrwt" (modes #o41777))
    (is string= "lrwxrwxrwx" (modes #o120777)))
  (is equal '((0 1 :completion-mode-directory) (1 2 :completion-mode-read) (2 3 :completion-mode-write)
              (3 4 :completion-mode-exec) (4 5 :completion-mode-read) (5 6 :completion-mode-none))
      (subseq (second (tuatara.defaults::mode-field #o40755)) 0 6)))

(define-test (completion candidates-tall)
  ;; M-t: as many candidates as the frame has room for, the window above down to a row and
  ;; its mode line; again, as many as usual
  (flet ((mode-line-row (keys)
           (let ((row nil))
             (run-keys (append (list "M-x") keys
                               (list (lambda ()
                                       (tuatara.command::redisplay tuatara.command:*editor*)
                                       (let ((f (tuatara.command:editor-frontend tuatara.command:*editor*)))
                                         (setf row (loop for r from 0 below 40
                                                         when (search "*scratch*"
                                                                      (tuatara.frontend.fake:fake-screen-line f r))
                                                           return r))))))
                       :text "" :width 100 :height 40)
             row)))
    (let ((usual (mode-line-row '())) (tall (mode-line-row '("M-t"))) (back (mode-line-row '("M-t" "M-t"))))
      (true (> usual 25))
      (is = 1 tall)
      (is = usual back))))

(define-test (completion candidates-tall-in-a-lower-frame)
  ;; a tall list of candidates open as the frame is made lower takes no more than the room there is now, the
  ;; height counted and drawn alike; made higher again, it is as tall as it was
  (let ((seen '()))
    (flet ((note ()
             (let ((editor tuatara.command:*editor*))
               (push (list (tuatara.command:editor-height editor) (length (tuatara.command:panel-rows editor))
                           (tuatara.command::panel-height editor))
                     seen)))
           (sized (height)
             (lambda ()
               (tuatara.command::resize tuatara.command:*editor* 100 height))))
      (run-keys (list "M-x M-t" #'note (sized 12) #'note "a" #'note "DEL" (sized 40) #'note "C-g")
                :text "" :width 100 :height 40))
    (is equal '((40 38 38) (12 10 10) (12 10 10) (40 38 38)) (reverse seen))))

(define-test (completion long-prompt-leaves-the-windows-their-rows)
  ;; a question too long for its row takes several: the candidates have what is left of the frame, tall or not, a
  ;; row of a window and its mode line kept, and the question is whole on the screen
  (dolist (tall '(nil t))
    (dolist (height '(8 12))
      (let ((seen nil) 
            (question "A question a good deal longer than the thirty columns of this frame, so that it breaks: "))
        (run-keys (list (lambda ()
                          (setf (tuatara.command:editor-deferred tuatara.command:*editor*)
                                (list (lambda ()
                                        (tuatara.command:completing-read
                                         question (loop for i below 60 collect (format nil "c~d" i)))))))
                        (if tall "M-t" "C-n")
                        (lambda ()
                          (tuatara.command::resize tuatara.command:*editor* 30 height)
                          (setf seen (list (tuatara.command::panel-height tuatara.command:*editor*)
                                           (length (tuatara.command:panel-rows tuatara.command:*editor*)))))
                        "C-g")
                  :text "one" :width 30 :height 40)
        (is equal (list (- height 2) (- height 2)) seen "tall ~a, ~d rows" tall height)))))

(define-test (completion selected-stays-among-the-same-names)
  ;; more candidates come while the second of two that read the same is selected: it stays selected; in a table
  ;; made anew, one that reads the same is
  (let* ((one (tuatara.command:make-candidate "kea" :value 1)) (two (tuatara.command:make-candidate "kea" :value 2))
         (table (list one two)) (seen '()))
    (flet ((selected ()
             (tuatara.command:candidate-value
              (tuatara.command::selected-candidate (tuatara.command:editor-completion tuatara.command:*editor*))))
           (now (new)
             (let ((completion (tuatara.command:editor-completion tuatara.command:*editor*)))
               (setf table new
                     (tuatara.command::completion-stale completion) t)
               (tuatara.command::update-candidates tuatara.command:*editor*))))
      (run-keys (list (lambda ()
                        (setf (tuatara.command:editor-deferred tuatara.command:*editor*)
                              (list (lambda ()
                                      (tuatara.command:completing-read
                                       "Bird: " (lambda (input) (declare (ignore input)) table) :keep-order t)))))
                      "C-n"
                      (lambda () (push (selected) seen))
                      (lambda ()
                        (now (append table (list (tuatara.command:make-candidate "kiwi"))))
                        (push (selected) seen))
                      (lambda ()
                        (now (list (tuatara.command:make-candidate "kea" :value 3)))
                        (push (selected) seen))
                      "C-g")))
    (is equal '(2 2 3) (reverse seen))))

(define-modal-test (completion narrow-panel)
  ;; in a frame 40 columns by 8 rows the panel leaves a window's row and its
  ;; mode line, and no row runs past the edge: keys give way whole from the end
  (let (rows)
    (run-keys (list "M-x r" (lambda () (setf rows (tuatara.command:panel-rows tuatara.command:*editor*))))
              :text "abc" :width 40 :height 8)
    (true (<= (length rows) 6))
    (dolist (row rows)
      (true (<= (tuatara.command:panel-columns (first row)) 39) "~s fits in 39 columns" (first row)))
    (true (find-if (lambda (row) (search "recenter (z z, …)  " (first row))) rows)))
  (flet ((fit (columns)
           (tuatara.command::fit-key-list "undo (u, C-/, C-_)" '((5 18 :completion-key)) columns 4)))
    (is string= "undo (u, C-/, C-_)" (fit 18))
    (is string= "undo (u, C-/, …)" (fit 17))
    (is string= "undo (u, …)" (fit 12))
    (is string= "undo" (fit 10))
    (is string= "un…" (fit 3))
    (is equal '((5 11 :completion-key)) (nth-value 1 (fit 12)))))

(defvar *menu-test-given* :none
  "What the test menu's action was given, MENU-ARGUMENTS when it ran.")

(tuatara.command:define-command menu-test-act ()
  "Keep the arguments of the open menu, for the menu tests."
  (setf *menu-test-given* (tuatara.command:menu-arguments)))

(tuatara.command:define-command menu-test-hidden ()
  "An action the test menu leaves out."
  (setf *menu-test-given* :hidden))

(defun menu-test-shows-p (entry)
  "The test menu shows every entry but MENU-TEST-HIDDEN."
  (not (eq (tuatara.command:menu-entry-command entry) 'menu-test-hidden)))

(tuatara.command:define-menu menu-test-menu (:title "Test menu" :show menu-test-shows-p)
  "Open the menu the tests use."
  ("Do" ("a" "Act" menu-test-act) ("z" "Hidden" menu-test-hidden))
  ("Switches" ("- f" "Force" :switch "--force") ("= d" "Depth" :option "--depth=")))

(defmacro define-test-tall-menu ()
  "Define the menu of 24 switches the menu tests use, taller than the key hints."
  `(tuatara.command:define-menu menu-test-tall-menu (:title "Tall test menu")
     "Open the tall menu the tests use."
     ("Switches" ,@(loop for i from 1 to 24
                         collect (list (format nil "- ~a" (char "abcdefghijklmnopqrstuvwx" (1- i)))
                                       (format nil "Switch number ~d" i) :switch (format nil "--switch-~d" i))))))

(define-test-tall-menu)

(define-test (completion menu-switches-by-name)
  ;; a switch is on only as itself: --force is not given by --force-with-lease, nor --sign by --signoff;
  ;; an option is given by its flag with any value
  (let ((force (tuatara.command::make-menu-entry "- F" "Force" :switch "--force"))
        (sign (tuatara.command::make-menu-entry "- S" "Sign" :switch "--sign"))
        (depth (tuatara.command::make-menu-entry "= d" "Depth" :option "--depth="))
        (search (tuatara.command::make-menu-entry "= S" "Changes the count of" :option "-S")))
    (false (tuatara.command::menu-given force '("--force-with-lease")))
    (is equal "--force" (tuatara.command::menu-given force '("--force-with-lease" "--force")))
    (false (tuatara.command::menu-given sign '("--signoff")))
    (is equal "--depth=3" (tuatara.command::menu-given depth '("--depth=3")))
    (is equal "-Sfoo" (tuatara.command::menu-given search '("-Sfoo")))))

(define-test (completion menus)
  ;; a switch and an option typed keep the menu open; the action gets them and closes it
  (setf *menu-test-given* :none)
  (let ((f (run-keys "M-x m e n u - t e s t - m e n u RET - f = d 3 RET" :width 100 :height 16)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Test menu"))
    (true (tuatara.frontend.fake:fake-frame-showing f "a Act"))
    (true (tuatara.frontend.fake:fake-frame-showing f "- f Force (--force)"))
    (true (tuatara.frontend.fake:fake-frame-showing f "= d Depth (--depth=3)"))
    (false (tuatara.frontend.fake:fake-frame-showing f "Hidden")))
  (run-keys "M-x m e n u - t e s t - m e n u RET - f = d 3 RET a" :width 100 :height 16)
  (is equal '("--force" "--depth=3") *menu-test-given*)
  ;; a switch typed twice is off again; an option typed again loses its value
  (run-keys "M-x m e n u - t e s t - m e n u RET - f - f = d 3 RET = d a" :width 100 :height 16)
  (is equal '() *menu-test-given*)
  ;; the action closes the menu: a key after it is the buffer's own
  (multiple-value-bind (f editor) (run-keys "M-x m e n u - t e s t - m e n u RET a x" :width 100 :height 16)
    (declare (ignore f))
    (is equal nil (tuatara.command:editor-menu editor)))
  ;; C-g closes it, the action not run
  (setf *menu-test-given* :none)
  (run-keys "M-x m e n u - t e s t - m e n u RET C-g a" :width 100 :height 16)
  (is eq :none *menu-test-given*)
  ;; the key of an entry it leaves out says so, runs nothing and keeps it open
  (multiple-value-bind (f editor) (run-keys "M-x m e n u - t e s t - m e n u RET z" :width 100 :height 16)
    (true (tuatara.frontend.fake:fake-frame-showing f "Hidden (z) is left out of this menu now"))
    (true (tuatara.command:editor-menu editor))
    (is eq :none *menu-test-given*))
  ;; run by M-x, an action gets no arguments
  (run-keys "M-x m e n u - t e s t - a c t RET" :width 100 :height 16)
  (is equal '() *menu-test-given*)
  ;; with - or = typed, the menu stays in the panel with its labels
  (let ((f (run-keys "M-x m e n u - t e s t - m e n u RET -" :width 100 :height 16)))
    (true (tuatara.frontend.fake:fake-frame-showing f "- f Force (--force)"))
    (false (tuatara.frontend.fake:fake-frame-showing f "menu-toggle-switch")))
  ;; a menu taller than the key hints takes the rows the frame has; cut, it says C-h lists it all, whole
  (let ((f (run-keys "M-x m e n u - t e s t - t a l l - m e n u RET" :width 60 :height 30)))
    (true (tuatara.frontend.fake:fake-frame-showing f "- x Switch number 24"))
    (false (tuatara.frontend.fake:fake-frame-showing f "lists all")))
  (let ((f (run-keys "M-x m e n u - t e s t - t a l l - m e n u RET" :width 60 :height 10)))
    (true (tuatara.frontend.fake:fake-frame-showing f "... C-h lists all"))
    (false (tuatara.frontend.fake:fake-frame-showing f "- x Switch number 24")))
  ;; the menu's own commands are not offered by M-x, and reached by a key with no menu open they say where they work
  (let ((f (run-keys "M-x m e n u - t o g g l e" :width 100 :height 16)))
    (false (tuatara.frontend.fake:fake-frame-showing f "menu-toggle-switch")))
  (unwind-protect
       (let ((f (run-keys (format nil
                                  "M-: ~a RET C-c z"
                                  (key-string "(bind-key \"C-c z\" 'tuatara.command::menu-toggle-switch)"))
                          :width 120 :height 16)))
         (true (tuatara.frontend.fake:fake-frame-showing f "menu-toggle-switch works in an open menu only")))
    ;; the key given back, for the tests after
    (tuatara-user:unbind-key "C-c z")))

(tuatara.command:define-command menu-test-cannot ()
  "An action that cannot do what it was asked, and keeps the menu open."
  (tuatara.command:keep-menu-open)
  (tuatara.command:message "Cannot do that"))

(tuatara.command:define-menu menu-test-keeping-menu (:title "Keeping menu")
  "Open the menu whose action keeps it open, for the menu tests."
  ("Do" ("c" "Cannot" menu-test-cannot) ("a" "Act" menu-test-act))
  ("Switches" ("- f" "Force" :switch "--force")))

(define-test (completion menus-kept-open-by-their-action)
  ;; an action that cannot do what it was asked keeps the menu open, what was set kept
  (setf *menu-test-given* :none)
  (multiple-value-bind (f editor) (run-keys "M-x m e n u - t e s t - k e e p i n g - m e n u RET - f c"
                                            :width 100 :height 16)
    (true (tuatara.frontend.fake:fake-frame-showing f "Cannot do that"))
    (true (tuatara.command:editor-menu editor)))
  (run-keys "M-x m e n u - t e s t - k e e p i n g - m e n u RET - f c a" :width 100 :height 16)
  (is equal '("--force") *menu-test-given*))

;;; A menu opened with values, its option asked again, a summary under it, a switch that comes with a value.

(defun menu-test-read-again (prompt &key initial)
  "Read the test menu's option again, INITIAL offered."
  (tuatara.command:read-string prompt :initial (or initial "")))

(defun menu-test-summary (arguments)
  "The test menu's summary of its ARGUMENTS."
  (list (format nil "Summed: ~{~a~^ ~}" arguments)))

(defun menu-test-filled-shows-p (entry)
  "The filled test menu shows its deep switch only once a depth is given."
  (or (not (equal (tuatara.command:menu-entry-argument entry) "--deep"))
      (find-if (lambda (a) (uiop:string-prefix-p "--depth=" a)) (tuatara.command:menu-arguments))))

(tuatara.command:define-menu menu-test-filled-menu
  (:title "Filled menu" :show menu-test-filled-shows-p :summary menu-test-summary)
  "Open the filled menu the tests use."
  ("Do" ("a" "Act" menu-test-act))
  ("Options" ("= d" "Depth" :option "--depth=" :read menu-test-read-again :replace t) ("- e" "Deep" :switch "--deep")))

(tuatara.command:define-command menu-test-open-filled ()
  "Open the filled test menu with a name given."
  (tuatara.command:open-menu (tuatara.command:menu-named 'menu-test-filled-menu) :arguments '("--name=kea")))

(define-test (completion menus-asked-again-and-summed)
  ;; opened with values, they are its arguments, its summary under its entries
  (setf *menu-test-given* :none)
  (let ((f (run-keys "M-x m e n u - t e s t - o p e n - f i l l e d RET" :width 100 :height 16)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Summed: --name=kea")))
  ;; a switch the menu has only with a value: left out, then there
  (multiple-value-bind (f editor)
      (run-keys "M-x m e n u - t e s t - o p e n - f i l l e d RET - e" :width 100 :height 16)
    (true (tuatara.frontend.fake:fake-frame-showing f "Deep (- e) is left out of this menu now"))
    (true (tuatara.command:editor-menu editor)))
  (run-keys "M-x m e n u - t e s t - o p e n - f i l l e d RET = d 3 RET - e a" :width 100 :height 16)
  (is equal '("--name=kea" "--depth=3" "--deep") *menu-test-given*)
  ;; an option asked again shows its value and takes the new one; an empty answer takes it away
  (let ((f (run-keys "M-x m e n u - t e s t - o p e n - f i l l e d RET = d 3 RET = d DEL 5 RET"
                     :width 100
                     :height 16)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Summed: --name=kea --depth=5")))
  (run-keys "M-x m e n u - t e s t - o p e n - f i l l e d RET = d 3 RET = d DEL RET a" :width 100 :height 16)
  (is equal '("--name=kea") *menu-test-given*))

(define-test (completion key-hint-layout-linear)
  ;; laying out key hints costs the same for each hint however many there are
  (flet ((seconds-per-hint (n)
           (let ((entries (loop for i below n collect (cons (format nil "k~d" i) (format nil "command-~d" i))))
                 (start (thread-cpu-time))
                 (calls 0))
             (loop do (tuatara.command::key-hint-rows entries 200 n) (incf calls)
                   until (> (- (thread-cpu-time) start) (* 1/5 internal-time-units-per-second)))
             (/ (- (thread-cpu-time) start) internal-time-units-per-second calls n))))
    (let ((small (seconds-per-hint 500))
          (large (seconds-per-hint 10000)))
      (true (< large (* 3 small)) "~,3e against ~,3e s per hint" large small))))

;; M-p and M-n go through the earlier answers a completing question is given
(define-test (completion history-stepped-through)
  (let ((got nil))
    (run-keys (list (lambda ()
                      (setf got (ignore-errors
                                 (tuatara.command:completing-read "Pick: " '("alpha" "beta" "gamma")
                                                                  :history '("beta" "alpha")))))
                    "M-p M-p M-n M-p RET")
              :width 60 :height 12)
    (is equal "alpha" got)))

;; a table given by a function narrows as the input goes on: a key looks again only at what matched before
(define-test (completion function-table-narrowed-as-typed)
  (let ((looked '()) (got nil)
        (names (cons "abc" (loop for i below 200 collect (format nil "x~d" i)))))
    (sb-int:encapsulate 'tuatara.command::filter-candidates 'looked
                        (lambda (function input candidates &rest keys)
                          (push (length candidates) looked)
                          (apply function input candidates keys)))
    (unwind-protect
         (run-keys (list (lambda ()
                           (setf got (ignore-errors
                                      (tuatara.command:completing-read
                                       "Pick: " (lambda (input) (declare (ignore input)) names)))))
                         "a b RET")
                   :width 60 :height 12)
      (sb-int:unencapsulate 'tuatara.command::filter-candidates 'looked))
    (is equal "abc" got)
    ;; the first look takes all of them, b only the one a matched
    (is = 201 (car (last looked)))
    (is = 1 (first looked))))

;; the windows are laid out for the panel's height without its rows made: no candidate annotated
(define-test (completion panel-counted-without-making-rows)
  (let ((annotated 0) (during nil) (heights '()))
    (flet ((note-height ()
             (let ((editor tuatara.command:*editor*))
               (push (list (tuatara.command::panel-height editor)
                           (length (tuatara.command::panel-rows editor)))
                     heights))))
      (run-keys (list (lambda ()
                        (ignore-errors
                         (tuatara.command:completing-read
                          "Pick: " (loop for i below 30 collect (format nil "item-~d" i))
                          :annotate (lambda (c) (declare (ignore c)) (incf annotated) "note"))))
                      (lambda ()
                        (note-height)
                        (setf annotated 0)
                        (tuatara.command:fit-windows tuatara.command:*editor*)
                        (setf during annotated))
                      "C-g" "C-x" #'note-height "C-g"
                      "M-x m e n u - t e s t - o p e n - f i l l e d RET" #'note-height "C-g")
                :width 100 :height 16))
    (is = 0 during)
    (is = 3 (length heights))
    (loop for (height rows) in heights do (is = rows height))))

(define-test (completion menu-panel-counted-as-laid-out)
  ;; a menu's panel is as tall as its rows, also where groups are left out for want of room, and
  ;; a frame works out its summary once
  (let ((heights '()) (summed 0))
    (sb-int:encapsulate 'menu-test-summary 'counted
                        (lambda (function &rest arguments) (incf summed) (apply function arguments)))
    (unwind-protect
         (dolist (height '(5 6 7 8 16))
           (run-keys (list "M-x m e n u - t e s t - o p e n - f i l l e d RET"
                           (lambda ()
                             (let ((editor tuatara.command:*editor*))
                               (push (list (tuatara.command::panel-height editor)
                                           (length (tuatara.command::panel-rows editor)))
                                     heights)
                               (setf summed 0)
                               (tuatara.command::redisplay editor)
                               (push (list summed 1) heights)))
                           "C-g")
                     :width 60 :height height))
      (sb-int:unencapsulate 'menu-test-summary 'counted))
    (is = 10 (length heights))
    (loop for (height rows) in heights do (is = rows height))))

(define-test (completion menu-planned-once-a-frame)
  ;; a frame drawn with a menu open lays the menu out once, its height and its rows alike, and marks a
  ;; switch on where its cell stands, a label holding another's text or not
  (let ((shown 0) (planned 0) (again 0) (marked nil))
    (sb-int:encapsulate 'menu-test-shows-p 'counted
                        (lambda (function &rest arguments) (incf shown) (apply function arguments)))
    (unwind-protect
         (run-keys (list "M-x m e n u - t e s t - m e n u RET - f"
                         (lambda ()
                           (let ((editor tuatara.command:*editor*))
                             (setf shown 0)
                             ;; as a frame is drawn: the panel's height counted, then its rows
                             (tuatara.command::panel-height editor)
                             (setf planned shown shown 0)
                             (setf marked (loop for (string nil spans) in (tuatara.command::panel-rows editor)
                                                append (loop for (start end face) in spans
                                                             when (and (listp face) (member :menu-argument-on face))
                                                               collect (subseq string start end))
                                                append (loop for (start end face) in spans
                                                             when (eq face :menu-argument-on)
                                                               collect (subseq string start end)))
                                   again shown)))
                         "C-g")
                   :width 60 :height 16)
      (sb-int:unencapsulate 'menu-test-shows-p 'counted))
    (true (plusp planned))
    (is = 0 again)
    (is equal '("(--force)") marked)))

(define-test (completion key-hint-groups-line-up)
  ;; groups laid out one under another with one column width have their columns at the same places
  (let* ((short '(("a" . "act") ("b" . "back") ("c" . "cut")))
         (long '(("x" . "a much longer name") ("y" . "why") ("z" . "zed")))
         (column (tuatara.command::key-hint-column-width short long)))
    (flet ((second-column (rows) (search "  " (first (first rows)) :from-end nil)))
      (let ((one (tuatara.command::key-hint-rows short 60 1 :column-width column))
            (two (tuatara.command::key-hint-rows long 60 1 :column-width column)))
        (is = (search "b back" (first (first one))) (search "y why" (first (first two))))
        (true (second-column one)))))
  ;; a menu's groups line up: the second column of the filled test menu's options under its action's
  (let ((f (run-keys "M-x m e n u - t e s t - o p e n - f i l l e d RET = d 3 RET" :width 100 :height 16)))
    (let ((rows (loop for i below 16 collect (tuatara.frontend.fake:fake-screen-line f i))))
      (true (find-if (lambda (row) (search "= d Depth (--depth=3)" row)) rows)))))

(define-test (completion key-hint-columns-by-width)
  ;; a name of wide characters takes two columns each: the next column of hints starts past it on the screen
  (let* ((entries '(("a" . "名前名前") ("b" . "back")))
         (column (tuatara.command::key-hint-column-width entries))
         (row (first (first (tuatara.command::key-hint-rows entries 60 1)))))
    (is = 12 column)
    (is = column (tuatara.command::panel-columns row :end (search "b back" row)))))

(define-test (completion flat-spans-by-runs)
  ;; spans laid flat: later ones' faces first, runs of the same faces joined
  (is equal '((0 2 :a) (2 4 (:b :a)) (4 6 :b))
      (tuatara.command::flatten-spans '((0 4 :a) (2 6 :b)) 10))
  (is equal '((0 2 :a) (2 6 :b)) (tuatara.command::flatten-spans '((0 4 :a) (2 6 :b)) 10 :last t))
  (is equal '((0 6 :a)) (tuatara.command::flatten-spans '((0 3 :a) (3 6 :a)) 10))
  (is equal '((0 3 :a)) (tuatara.command::flatten-spans '((-2 3 :a) (12 14 :b)) 10))
  ;; the work goes by spans, not by characters
  (flet ((consed (length)
           (nth-value 2 (tuatara.bench::measuring
                          (tuatara.command::flatten-spans (list (list 0 length :a) (list 5 (- length 5) :b)) length)))))
    (true (< (consed 1000) 2000))
    (true (< (consed 100000) 2000))))

(define-test (completion one-walk-for-match-and-places)
  ;; the places a word typed lights up are those its match is made of, found by the same walk
  (let ((names '("forward-char" "save-buffers-kill-editor" "Forward" "kill-region" "describe-key-briefly"
                 "find-file-other-window" "org-agenda" "OrgMode" "x" "")))
    (dolist (string names)
      (dolist (component '("for" "ward" "fc" "sbke" "fwdc" "xyz" "For" "kr" "dkb" "ffow" "oa" "OM" "x" "e"))
        (let ((kind (tuatara.command:component-match component string))
              (places (tuatara.command::component-positions component string)))
          (is eq (and kind t) (and places t) "~s in ~s" component string)
          (when places
            (is = (length component) (length places))
            (true (apply #'< places))
            (true (every (lambda (c p) (char-equal c (char string p))) component places)))
          (when (member kind '(:prefix :substring))
            (is equal (loop for i from (nth-value 1 (tuatara.command:component-match component string))
                            repeat (length component) collect i)
                places))))))
  ;; and it goes faster than a plain search for the word over the names
  (let ((candidates (loop for i below 3000 collect (tuatara.command:make-candidate (format nil "kea-~d-mountain-parrot-of-the-alps" i)))))
    (flet ((fastest (function)
             (loop repeat 5
                   minimize (let ((start (monotonic-seconds)))
                              (funcall function)
                              (- (monotonic-seconds) start)))))
      (let ((filter (fastest (lambda () (tuatara.command:filter-candidates "kmpz" candidates))))
            (search (fastest (lambda ()
                               (dolist (c candidates)
                                 (search "kmpz" (tuatara.command:candidate-string c) :test #'char-equal))))))
        (true (< filter search) "filtering took ~,2f ms, searching ~,2f ms" (* 1000 filter) (* 1000 search))))))

(define-test (completion filtering-makes-no-garbage-for-each-candidate)
  ;; filtering and sorting many candidates makes only the vector of those matching:
  ;; octets for each candidate more, as the difference between two sizes
  (flet ((made (count input &rest keys)
           (let ((candidates (loop for i below count collect (tuatara.command:make-candidate (format nil "file-~d.txt" i)))))
             (apply #'tuatara.command:filter-candidates input candidates keys)
             (let ((before (bytes-consed)))
               (apply #'tuatara.command:filter-candidates input candidates keys)
               (- (bytes-consed) before)))))
    (made 40000 "f")
    (dolist (case '(("f") ("le 1") ("" :keep-order :until-typed)))
      (let ((each (/ (- (apply #'made 40000 case) (apply #'made 20000 case)) 20000.0)))
        ;; 8 octets for each, for the vector returned
        (true (< each 16) "~s: ~,1f octets for each candidate" case each)))))

(define-test (completion sorted-alike-with-many-candidates)
  ;; the order is the one documented, however many there are
  (let* ((names (loop for i below 5000 collect (format nil "~:[note~;Note~]-~d" (evenp i) (mod (* i 7919) 5000))))
         (sorted (map 'list #'tuatara.command:candidate-string
                      (tuatara.command:filter-candidates "note" (mapcar #'tuatara.command:make-candidate names)))))
    (is = 5000 (length sorted))
    ;; all match at a word's start alike: shorter first, then by characters' codes
    (true (loop for (a b) on sorted while b
                always (or (< (length a) (length b)) (and (= (length a) (length b)) (string<= a b)))))))

(define-test (completion exact-buffer-name-wins-over-longer-names)
  ;; a buffer's name typed whole and RET switches to that buffer, though other names hold it
  (flet ((switched-to (current keys)
           (let ((made (mapcar (lambda (name) (tuatara.buffer:make-buffer name :text name))
                               '("a.txt" "*Conflict: a.txt*" "*Diff: a.txt*" "b.txt"))))
             (unwind-protect
                  (multiple-value-bind (f editor)
                      (run-keys (format nil "C-x b ~a RET ~a" (key-string current) keys) :text "")
                    (declare (ignore f))
                    (tuatara.buffer:buffer-name (session-buffer editor)))
               (mapc #'tuatara.buffer:kill-buffer made)))))
    (is string= "a.txt" (switched-to "*Diff: a.txt*" "C-x b a . t x t RET"))
    (is string= "a.txt" (switched-to "b.txt" "C-x b a . t x t RET"))
    ;; the buffer shown already is no candidate: the name typed is taken as typed
    (is string= "a.txt" (switched-to "a.txt" "C-x b a . t x t RET"))))

(tuatara.command:define-menu menu-test-default-reader-menu (:title "Default reader menu")
  "Open the menu whose option uses the standard reader."
  ("Options" ("= d" "Depth" :option "--depth=" :replace t)))

(define-test (completion menu-option-asked-again-with-the-standard-reader)
  ;; an option asked again with its value, read as any text is: the value is the text to start from
  (multiple-value-bind (f editor)
      (run-keys "M-x m e n u - t e s t - d e f a u l t - r e a d e r - m e n u RET = d 3 RET = d 4 RET"
                :width 100 :height 16)
    (declare (ignore f))
    (is equal '("--depth=34") (tuatara.command::menu-state-arguments (tuatara.command:editor-menu editor)))))

(define-test (completion menu-summary-cut-to-columns)
  ;; a summary line of wide characters is cut to the panel's columns, not to as many characters
  (let* ((menu (tuatara.command::make-menu 'menu-test-wide "Wide" '()
                                           :summary (lambda (arguments)
                                                      (declare (ignore arguments))
                                                      (list (make-string 10 :initial-element (code-char #x6F22))))))
         (row (first (first (tuatara.command::menu-summary-rows menu '() 6)))))
    (true (plusp (length row)))
    (true (<= (tuatara.command::panel-columns row) 6) "~s takes ~d columns" row (tuatara.command::panel-columns row))))

(define-test (completion menu-taller-than-its-room-says-where-the-rest-is)
  ;; a group's title is not shown with none of its keys: the last row kept says C-h lists them all
  (let ((f (run-keys "M-x m e n u - t e s t - t a l l - m e n u RET" :width 80 :height 8)))
    (true (tuatara.frontend.fake:fake-frame-showing f "lists all"))))

(define-test (completion annotations-made-for-the-rows-drawn)
  ;; M-x makes the annotation of a command only when its row is drawn, not for each of the thousand it lists
  (let ((made 0))
    (sb-int:encapsulate 'tuatara.defaults::documentation-field 'count-made
                        (lambda (function &rest arguments) (incf made) (apply function arguments)))
    (unwind-protect
         (let ((f (run-keys "M-x e n d - o f - b u f" :text "abc" :width 100 :height 12)))
           (true (tuatara.frontend.fake:fake-frame-showing f "end-of-buffer"))
           (true (tuatara.frontend.fake:fake-frame-showing f "Move point to the end of the buffer"))
           (true (plusp made))
           (true (< made 50) "~d annotations made" made))
      (sb-int:unencapsulate 'tuatara.defaults::documentation-field 'count-made))))

(define-test (completion annotation-function-that-fails)
  ;; an annotation or suffix function that signals is answered NIL, once: the row is still drawn, nothing retried
  (let* ((calls 0)
         (candidate (tuatara.command:make-candidate "bad" :annotation (lambda () (incf calls) (error "no annotation"))
                                                          :suffix (lambda () (incf calls) (error "no suffix")))))
    (false (tuatara.command:candidate-annotation candidate))
    (false (tuatara.command:candidate-annotation candidate))
    (false (tuatara.command:candidate-suffix candidate))
    (false (tuatara.command:candidate-suffix candidate))
    (is = 2 calls)))

(define-test (completion ranked-candidate-keeps-annotation-unmade)
  ;; ranking a candidate again makes no annotation: it is made, for the copy, when its row is drawn
  (let* ((calls 0)
         (candidate (tuatara.command:make-candidate "a" :annotation (lambda () (incf calls) "note")))
         (ranked (tuatara.command:candidate-ranked candidate 5)))
    (is = 0 calls)
    (is = 5 (tuatara.command:candidate-rank ranked))
    (is equal "note" (tuatara.command:candidate-annotation ranked))))

(define-test (completion case-matched-as-search-matches)
  ;; a word typed matches case when it holds an upper-case letter, as a search does: one rule for
  ;; completion, search and a search of names
  (dolist (word '("kea" "Kea" "École" "école" "k1" "_x" "aBc"))
    (let ((folded (tuatara.syntax:case-fold-p word)))
      (is eq folded (and (tuatara.command::component-match word (string-upcase word)) t) "~a" word))))

(define-test (completion rows-kept-while-drawn-alike)
  ;; moving the selection makes again only the rows it leaves and comes to
  (let ((made 0) (counting nil))
    (sb-int:encapsulate 'tuatara.command::candidate-row 'counted
                        (lambda (function &rest arguments)
                          (when counting (incf made))
                          (apply function arguments)))
    (unwind-protect
         (run-keys (list "M-x f o r w a r d -" (lambda () (setf counting t)) "C-n"
                         (lambda () (setf counting nil)) "C-g")
                   :text "abc" :width 80 :height 30)
      (sb-int:unencapsulate 'tuatara.command::candidate-row 'counted))
    (true (<= 1 made 2) "~d rows made for one move" made)))
