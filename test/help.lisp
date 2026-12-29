;;;; test/help.lisp --- Help commands and the read-only *Help* buffer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test help
  :description "describe-key, describe-command, describe-variable, apropos and describe-bindings in a read-only *Help* buffer that q leaves; apropos's list in *Apropos*, each name a link to its description.")

(defun help-text (editor)
  "The text of the *Help* buffer if it is shown, else the current buffer's."
  (session-text editor))

(define-modal-test (help describe)
  (multiple-value-bind (f editor) (run-keys "C-h k C-x C-f" :text "")
    (declare (ignore f))
    (let ((text (help-text editor)))
      (true (search "C-x C-f runs the command find-file" text))
      (true (search "Visit a file" text))
      (true (search "lisp/files/visiting.lisp" text))))
  ;; the question goes once the help shows
  (false (screen-showing (run-keys "C-h k C-x C-f" :text "") "Describe key:"))
  (multiple-value-bind (f editor) (run-keys "C-h f e n d - o f - b u f f e r RET" :text "")
    (declare (ignore f))
    (let ((text (help-text editor)))
      (true (search "end-of-buffer is a command" text))
      (true (search "M->" text))
      (true (search "Move point to the end of the buffer" text))))
  (multiple-value-bind (f editor) (run-keys "C-h v s e r i a l - w i n d o w RET" :text "")
    (declare (ignore f))
    (true (search "tuatara.syntax::*serial-window*" (help-text editor)))
    (true (search "Value: 4194304" (help-text editor))))
  (multiple-value-bind (f editor) (run-keys "C-h a b u f f e r SPC e n d RET" :text "")
    (declare (ignore f))
    (true (search "end-of-buffer" (help-text editor)))
    (false (search "forward-char" (help-text editor))))
  (multiple-value-bind (f editor) (run-keys "? " :text "")
    (declare (ignore f))
    (true (search "C-x C-f" (help-text editor)))
    (true (search "delete-selection-or-char" (help-text editor)))))

(define-test (help symbol-at-point-offered)
  ;; C-h f in a Lisp buffer: the operator named at point selected first, RET describes it
  (multiple-value-bind (f editor)
      (run-keys-in-turns '("C-h f RET") :text "mapcar #'1+ list" :mode 'tuatara.defaults::lisp-mode)
    (declare (ignore f))
    (true (search "mapcar is a function" (help-text editor))))
  ;; elsewhere the first one shown
  (multiple-value-bind (f editor) (run-keys-in-turns '("C-h f RET") :text "mapcar #'1+ list")
    (declare (ignore f))
    (false (search "mapcar is a function" (help-text editor)))))

(define-test (help commands-of-every-mode)
  ;; C-h x offers the commands made for another kind of buffer too: rimu-open in a text buffer
  (multiple-value-bind (f editor) (run-keys "C-h x r i m u - o p e n RET" :text "")
    (declare (ignore f))
    (true (search "rimu-open is a command" (help-text editor)))))

(define-test (help apropos-links)
  ;; C-h a lists what it finds in *Apropos*, each name a link: RET on one (TAB
  ;; goes to the next) shows its description in *Help*, the list staying
  (flet ((shown (editor) (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
         (link (buffer text)
           ;; the button over TEXT in BUFFER
           (find-if (lambda (button)
                      (string= text (tuatara.buffer:buffer-string buffer :start (first button) :end (second button))))
                    (tuatara.buffer:buffer-local buffer :buttons))))
    (multiple-value-bind (f editor) (run-keys "C-h a b u f f e r SPC e n d RET" :text "" :width 100 :height 30)
      (declare (ignore f))
      (let ((buffer (shown editor)))
        (is string= "*Apropos*" (tuatara.buffer:buffer-name buffer))
        (true (search "end-of-buffer" (tuatara.buffer:buffer-string buffer)))
        ;; a command's link, and a variable's
        (let ((command (link buffer "end-of-buffer")))
          (true command)
          (when command
            (let ((tuatara.command:*editor* editor)) (funcall (third command)))
            (true (search "end-of-buffer is a command"
                          (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))))))
    (multiple-value-bind (f editor) (run-keys "C-h a s e r i a l - w i n d o w RET" :text "" :width 100 :height 30)
      (declare (ignore f))
      (let ((variable (link (shown editor) "tuatara.syntax::*serial-window*")))
        (true variable)
        (when variable
          (let ((tuatara.command:*editor* editor)) (funcall (third variable)))
          (true (search "Value: 4194304" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*")))))))
    ;; the keys: TAB to the first link, RET on it; *Help* shows it beside the
    ;; list, which stays selected for the next
    (multiple-value-bind (f editor) (run-keys "C-h a b u f f e r SPC e n d RET TAB RET" :text "" :width 100 :height 30)
      (declare (ignore f))
      (is string= "*Apropos*" (tuatara.buffer:buffer-name (shown editor)))
      (true (search "is a command" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*")))))))

(define-test (help source-file-a-link)
  ;; where a command, a key's command or a variable is defined is a link: RET on it shows the
  ;; definition in another window, the cursor on it, as M-. does
  (let ((tuatara.defaults::*help-window-select* t))
    (flet ((followed (keys)
             (let* ((editor (nth-value 1 (run-keys (format nil "~a TAB RET" keys) :text "" :width 100 :height 30)))
                    (b (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
                    (point (tuatara.buffer:buffer-point b))
                    (line (tuatara.buffer:buffer-string b :start point :end (tuatara.buffer:buffer-line-end b point))))
               (list (tuatara.buffer:buffer-name b) line))))
      (destructuring-bind (name line) (followed "C-h x d e s c r i b e - c o m m a n d RET")
        (is string= "help.lisp" name)
        (true (uiop:string-prefix-p "(define-command describe-command " line) "~a" line))
      (destructuring-bind (name line) (followed "C-h k C-x C-f")
        (is string= "visiting.lisp" name)
        (true (uiop:string-prefix-p "(define-command find-file " line) "~a" line))
      (destructuring-bind (name line)
          (followed "C-h v t u a t a r a . d e f a u l t s : : * h e l p - c o l u m n * RET")
        (true (search "(defparameter *help-column* " line) "~a ~a" name line)))))

(define-test (help docstrings-split-one-way)
  ;; help and the completion popup cut a docstring into the same paragraphs, items and examples
  (dolist (doc (list (format nil "The buffer called NAME,~%made when there is none.~%~%  example~%Done.")
                     (format nil "Keys:~%- C-x b goes to a buffer~%- q~%  leaves it~%1. one more~%~%  (set in)~%After the list, words~%run on.")
                     (format nil "One line.")
                     (format nil "First paragraph of a few words that need filling to fit the~%column given here.~%~%Second~%~%~%Third.")))
    (dolist (column '(18 30 72))
      (is equal (tuatara.command::wrap-text doc column)
          (uiop:split-string (string-right-trim '(#\Newline)
                                                (with-output-to-string (out)
                                                  (tuatara.defaults::write-documentation out doc :column column)))
                             :separator '(#\Newline))
          "~s at ~d" doc column))))

(define-modal-test (help char-named-as-shown)
  ;; a control character named as the screen shows it, a raw octet's codes in hexadecimal
  (is equal (loop for code in '(0 1 9 27 31 127) collect (format nil "^~c" (code-char (logxor code 64))))
      (loop for code in '(0 1 9 27 31 127) collect (tuatara.defaults::char-shown-as (code-char code))))
  (is string= "SPC" (tuatara.defaults::char-shown-as #\Space))
  (is string= "(a raw octet, not UTF-8, #xe9)" (tuatara.defaults::char-codes-text (code-char (+ #xDC00 #xE9))))
  (flet ((described (keys)
           (run-keys keys :text (format nil "€~c" (code-char (+ #xDC00 #xFF))) :width 100 :height 30)
           (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))
    (true (search "octets       #xe2 #x82 #xac" (described "C-u C-x =")))
    (true (search "is an octet that is not UTF-8, #xff." (described "l C-u C-x =")))))

(define-modal-test (help what-is-at-point)
  ;; C-x =: the character at point, its codes, and where point is
  (multiple-value-bind (f editor) (run-keys "C-x =" :text "héllo" :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "Char: h (104, #o150, #x68) point=1 of 5 (0%) octet=0 column=1")))
  (multiple-value-bind (f editor) (run-keys "l C-x =" :text "héllo" :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f
                                                    "Char: é (233, #o351, #xe9) point=2 of 5 (20%) octet=1 column=2")))
  (multiple-value-bind (f editor) (run-keys "M-> C-x =" :text "héllo" :width 100)
    (declare (ignore editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "point=6 of 5 (100%) octet=6 column=6")))
  ;; C-u C-x =: all of it in *Help*
  (multiple-value-bind (f editor) (run-keys "l C-u C-x =" :text "héllo" :width 100 :height 30)
    (declare (ignore f editor))
    (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))
      (true (search "U+00E9, LATIN SMALL LETTER E WITH ACUTE" text))
      (true (search "code         233, #o351, #xe9" text))
      (true (search "kind         a lower-case letter (Ll)" text))
      (true (search "octets       #xc3 #xa9" text))))
  ;; in a buffer parsed with tree-sitter: the syntax node, and the rules colouring it
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "main.rs" dir) (format nil "fn main() {}~%"))))
      (multiple-value-bind (f editor) (run-keys "C-u C-x =" :file (namestring path) :width 100 :height 30)
        (declare (ignore f editor))
        (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))
          (true (search "syntax node  \"fn\", in function_item, in source_file" text) "~a" text)
          (true (search "rules        @keyword" text) "~a" text)
          (true (search "the colour shown" text))
          (true (search "mode         rust-mode, the language rust" text))))
      (let ((b (tuatara.buffer:find-buffer "main.rs"))) (when b (tuatara.buffer:kill-buffer b))))))

(define-modal-test (help buffer-is-read-only-and-q-returns)
  (multiple-value-bind (f editor) (run-keys "i x C-g C-h f u n d o RET i y C-g" :text "")
    (declare (ignore f))
    ;; typing in *Help* is refused with a message; q brings the previous buffer back
    (is string= "*Help*"
        (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
    (true (search "undo is a command" (session-text editor)))
    (false (search "y" (subseq (session-text editor) 0 1))))
  (multiple-value-bind (f editor) (run-keys "i x C-g C-h f u n d o RET q" :text "")
    (declare (ignore f))
    (is string= "*scratch*"
        (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
    (is string= "x" (session-text editor))))

(define-test (help which-tuatara)
  ;; M-x version (tuatara-version): the version, what it was built from and
  ;; when, the SBCL it runs on and where it shows; C-u puts it at point
  (let ((sbcl (subseq (lisp-implementation-version) 0 (or (position #\- (lisp-implementation-version))
                                                          (length (lisp-implementation-version))))))
    (let ((tuatara:*build* nil))
      (is string= (format nil "Tuatara ~a (from its sources) on SBCL ~a" (tuatara:version) sbcl)
          (tuatara:version-line)))
    (let ((tuatara:*build* '("a1b2c3d" nil "2026-10-02")))
      (is string= (format nil "Tuatara ~a (a1b2c3d, built 2026-10-02) on SBCL ~a, in the terminal (kitty)" (tuatara:version) sbcl)
          (tuatara:version-line "in the terminal (kitty)")))
    (let ((tuatara:*build* '("a1b2c3d" t "2026-10-02")))
      (true (search "(a1b2c3d+, built 2026-10-02)" (tuatara:version-line))))
    (multiple-value-bind (f editor) (run-keys "M-x t u a t a r a - v e r s i o n RET" :text "x" :width 120)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f (format nil "Tuatara ~a" (tuatara:version)))))
    (multiple-value-bind (f editor) (run-keys "C-u M-x t u a t a r a - v e r s i o n RET" :text "" :width 120)
      (declare (ignore f))
      (true (search (format nil "Tuatara ~a" (tuatara:version)) (session-text editor))))))

(defun readme-credit-names ()
  "The names the README's Credits credit, each the words of an item before its ::."
  (let ((lines (uiop:read-file-lines (asdf:system-relative-pathname :tuatara "README.org")))
        (items '()))
    (loop for line in (rest (member "* Credits" lines :test #'string=))
          until (uiop:string-prefix-p "* " line)
          do (cond ((uiop:string-prefix-p "- " line) (push (subseq line 2) items))
                   ((and items (uiop:string-prefix-p "  " line))
                    (setf (first items) (format nil "~a ~a" (first items) (string-trim " " line))))))
    (mapcar (lambda (item) (subseq item 0 (search " ::" item))) (nreverse items))))

(define-test (help credits-as-in-the-readme)
  ;; M-x credits and the README's Credits name the same projects, in the same order
  (is equal (readme-credit-names) (mapcar #'first tuatara.defaults::*credits*))
  ;; a name too long for its column has its lines below it, never run into them
  (multiple-value-bind (f editor) (run-keys "M-x d e s c r i b e - c r e d i t s RET" :text "x" :width 120 :height 40)
    (declare (ignore f))
    (let ((text (tuatara.buffer:buffer-string
                 (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
      (true (search (format nil "  dired-du, by Tino Calancha; dired-git-info, by Clemens Radermacher; and dired-duplicates, by Harald Judt~%                        Rimu's sizes") text))
      (true (search (format nil "  SBCL                  the Common Lisp") text)))))

(define-test (help buttons-kept-in-order)
  ;; buttons given in any order are kept by their starts; the one holding a place is found by halves
  (let ((buffer (tuatara.buffer:make-buffer "*buttons*" :text "")))
    (unwind-protect
         (let ((a (lambda () :a)) (b (lambda () :b)) (c (lambda () :c)))
           (tuatara.defaults::set-made-text buffer "one two three"
                                            :buttons (list (list 8 13 c) (list 0 3 a) (list 4 7 b)))
           (is equal '(0 4 8) (map 'list #'first (tuatara.buffer:buffer-local buffer :buttons)))
           (is eq a (third (tuatara.defaults::button-at buffer 0)))
           (is eq b (third (tuatara.defaults::button-at buffer 6)))
           (false (tuatara.defaults::button-at buffer 7))
           (is eq c (third (tuatara.defaults::button-at buffer 12)))
           (false (tuatara.defaults::button-at buffer 13))
           (tuatara.defaults::set-made-text buffer "none")
           (false (tuatara.buffer:buffer-local buffer :buttons)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (help about-and-license)
  ;; C-h C-a: *About Tuatara*, the version, the license and the ways in, each a
  ;; button: RET on one opens what it names, TAB goes to the next
  (flet ((shown (editor) (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
         (octets-to (text string)
           ;; where STRING begins in TEXT, in octets as point counts them
           (length (tuatara.text:string-octets (subseq text 0 (search string text))))))
    (multiple-value-bind (f editor) (run-keys "C-h C-a" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (let* ((buffer (shown editor)) (text (tuatara.buffer:buffer-string buffer)))
        (is string= "*About Tuatara*" (tuatara.buffer:buffer-name buffer))
        (true (search (format nil "Tuatara ~a" (tuatara:version)) text))
        (true (search "GNU General Public License" text))
        (true (search "absolutely no warranty" text))
        (true (search "The tutor" text))
        (true (search "C-h C-c" text))
        ;; every paragraph above the ways in broken evenly: no line past 80 columns
        (is equal '() (remove-if (lambda (line) (<= (length line) 80))
                                 (uiop:split-string (subseq text 0 (search "Ways in" text))
                                                    :separator '(#\Newline))))
        ;; point on the first button, the license
        (is = (octets-to text "GNU General Public License") (tuatara.buffer:buffer-point buffer))
        (true (search "Its sources: https://github.com/Tuatara-Editor/tuatara; report a fault there." text))
        (is = 11 (length (tuatara.buffer:buffer-local buffer :buttons)))))
    ;; the second button, TAB from the first, then RET: no warranty's part of the license
    (multiple-value-bind (f editor) (run-keys "C-h C-a TAB RET" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (let ((text (tuatara.buffer:buffer-string (shown editor))))
        (is string= "*No Warranty*" (tuatara.buffer:buffer-name (shown editor)))
        (true (search "15. Disclaimer of Warranty." text))
        (true (search "17. Interpretation of Sections 15 and 16." text))
        (false (search "END OF TERMS AND CONDITIONS" text))
        (false (search "0. Definitions." text))))
    ;; the third, the credits: where the ideas come from
    (multiple-value-bind (f editor) (run-keys "C-h C-a TAB TAB RET" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (let ((text (tuatara.buffer:buffer-string (shown editor))))
        (is string= "*Credits*" (tuatara.buffer:buffer-name (shown editor)))
        (true (search "GNU Emacs" text))
        (true (search "Denote" text))
        (true (search "github.com/YardQuit/donkey" text))))
    ;; the fourth, the sources' address, then reporting a fault
    (multiple-value-bind (f editor) (run-keys "C-h C-a TAB TAB TAB" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (let ((buffer (shown editor)))
        (is = (octets-to (tuatara.buffer:buffer-string buffer) "https://github.com/Tuatara-Editor/tuatara")
            (tuatara.buffer:buffer-point buffer))))
    ;; the sixth, the tutor; S-TAB back round to the last, the self-check's
    (multiple-value-bind (f editor) (run-keys "C-h C-a TAB TAB TAB TAB TAB RET" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (is string= "*Tutor*" (tuatara.buffer:buffer-name (shown editor))))
    (multiple-value-bind (f editor) (run-keys "C-h C-a S-TAB" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (let ((buffer (shown editor)))
        (is = (octets-to (tuatara.buffer:buffer-string buffer) "Self-check")
            (tuatara.buffer:buffer-point buffer))))
    ;; C-h C-c: all of the license
    (multiple-value-bind (f editor) (run-keys "C-h C-c" :text "x" :width 120 :height 40)
      (declare (ignore f))
      (let ((text (tuatara.buffer:buffer-string (shown editor))))
        (is string= "*GNU General Public License*" (tuatara.buffer:buffer-name (shown editor)))
        (true (search "GNU GENERAL PUBLIC LICENSE" text))
        (true (search "END OF TERMS AND CONDITIONS" text))))))


(define-modal-test (help keys-under-a-prefix)
  ;; C-h after a prefix lists every key under it, a prefix's keys under its name
  (run-keys "C-x C-h" :text "" :width 100 :height 30)
  (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*"))))
    (true (search "Keys under C-x" text))
    (true (cl-ppcre:scan "C-x C-f +find-file" text))
    (true (cl-ppcre:scan "C-x n +\\+notes" text))
    (true (cl-ppcre:scan "    C-x n f +find-file-formatted" text))
    (false (search "C-h k" text)))
  ;; after the leader too
  (run-keys "SPC C-h" :text "" :width 100 :height 30)
  (true (search "Keys under SPC" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Help*")))))

(define-test (help key-hints-cut-short)
  ;; the key hints take the rows the frame has, as a menu does; more keys than
  ;; rows: the last row says so, and how to see them all
  (flet ((screen (keys rows)
           (let ((tuatara-user:*key-hint-rows* rows))
             (run-keys keys :text "" :width 100 :height 40))))
    (false (tuatara.frontend.fake:fake-frame-showing (screen "C-x" nil) "C-h lists all"))
    (true (tuatara.frontend.fake:fake-frame-showing (screen "C-x" 4) "... C-h lists all"))
    (false (tuatara.frontend.fake:fake-frame-showing (screen "C-x" 4) "M-t"))
    ;; M-t is no key after a prefix
    (true (tuatara.frontend.fake:fake-frame-showing (screen "C-x M-t" nil) "C-x M-t is undefined")))
  ;; taller hints with *key-hint-rows*: the window above them shorter, its mode line higher
  (flet ((mode-line-row (rows)
           (let ((tuatara-user:*key-hint-rows* rows))
             (let ((f (run-keys "C-x" :text "" :width 100 :height 40)))
               (loop for r from 0 below 40
                     when (search "*scratch*" (tuatara.frontend.fake:fake-screen-line f r))
                       return r)))))
    (let ((short (mode-line-row 4)) (tall (mode-line-row 20)))
      (true short)
      (true tall)
      (is = 16 (- short tall)))))

(define-test (help key-hints-titled-only-with-room)
  ;; the keys for what the cursor is on have a title of their own only where a key can be shown under it, and
  ;; one of the others under that; with less room the title gives way, those keys first
  (flet ((hints (rows)
           (let ((shown nil))
             (let ((tuatara-user:*key-hint-rows* rows)
                   (tuatara.command:*key-hint-focus-functions*
                     (list (lambda (editor pending) (declare (ignore editor pending)) '("link" "C-f")))))
               (run-keys (list "C-x" (lambda ()
                                       (setf shown (mapcar #'first (tuatara.command::key-hint-panel-rows
                                                                    tuatara.command:*editor* 100)))))
                         :text "" :width 100 :height 40))
             shown)))
    (is = 0 (length (hints 1)))
    (loop for rows from 2 to 3
          for shown = (hints rows)
          do (is = (1- rows) (length shown))
             (is eql 0 (search "C-f " (first shown)) "~s" shown)
             (true (search "C-h lists all" (car (last shown))) "~s" shown))
    (let ((shown (hints 4)))
      (is = 3 (length shown))
      (true (search " link " (first shown)))
      (is eql 0 (search "C-f " (second shown))))))

(define-test (help key-hints-let-a-killed-buffer-go)
  ;; the entries kept for the key hints do not hold the buffer they were made for: killed, its text can be collected
  (let ((held nil))
    (run-keys (list "C-x b k e a C-j" "C-x"
                    (lambda ()
                      (setf held (sb-ext:make-weak-pointer (tuatara.buffer:find-buffer "kea")))
                      (tuatara.command::key-hint-entries tuatara.command:*editor*))
                    "C-g"))
    (true (sb-ext:weak-pointer-value held))
    (flet ((reaches-p (thing)
             (labels ((walk (part)
                        (cond ((consp part) (or (walk (car part)) (walk (cdr part))))
                              (t (typep part 'tuatara.buffer:buffer)))))
               (walk thing))))
      (true tuatara.command::*key-hint-entries-kept*)
      (false (reaches-p tuatara.command::*key-hint-entries-kept*)))
    (let ((buffer (tuatara.buffer:find-buffer "kea")))
      (when buffer (tuatara.buffer:kill-buffer buffer)))))

(define-test (help key-hints-follow-what-may-run)
  ;; the same keys typed again after something changed what may run: those whose commands cannot run now are dimmed
  (let ((seen '()) (refused nil))
    (flet ((look () (push (nth-value 1 (tuatara.command::key-hint-entries tuatara.command:*editor*)) seen)))
      (let ((tuatara.defaults::*command-refusal-functions*
              (list (lambda (command buffer) (declare (ignore command buffer)) (and refused "not now")))))
        (run-keys (list "C-x" #'look "C-g" (lambda () (setf refused t)) "C-x" #'look #'look
                        (lambda () (setf refused nil)) "C-g")
                  :text "tui")))
    (destructuring-bind (again after before) seen
      (true (> (length after) (length before)) "~s after ~s" after before)
      (is eq after again "kept while the keys wait"))))

(define-test (help prefix-keys-leave-the-echo)
  ;; C-x C-h shows its keys in *Help*, the echo row no longer saying C-x-
  (multiple-value-bind (f editor) (run-keys "C-x C-h" :text "" :width 100 :height 30)
    (declare (ignore f))
    (false (search "C-x-" (or (tuatara.command:editor-message editor) "")))))

(define-test (help documentation-filled)
  ;; a command's or a variable's documentation is filled to *help-column*, as the
  ;; settings' help is: no line past it, a key written in never split over two lines
  (let ((tuatara.command:*editor* (nth-value 1 (run-keys "" :text ""))))
    (flet ((widest (pieces)
             (reduce #'max
                     (mapcar #'length
                             (uiop:split-string (tuatara.defaults::pieces-text pieces :keys t)
                                                :separator '(#\Newline))))))
      (true (<= (widest (tuatara.defaults::describe-function-pieces 'tuatara.defaults::insert-link))
              tuatara.defaults::*help-column*))
      (true (<= (widest (tuatara.defaults::describe-variable-pieces 'tuatara-user::*auto-save-directory*))
              tuatara.defaults::*help-column*))
      (true (search "C-x a l" (tuatara.defaults::pieces-text (tuatara.defaults::describe-function-pieces 'tuatara.defaults::insert-link) :keys t)))))
  ;; a list item's lines filled under its words; a line set in kept as written
  (is string= (format nil "Text one two.~%- an item that~%  goes on~%    | kept |  as is~%")
      (with-output-to-string (out)
        (tuatara.defaults::write-documentation out (format nil "Text~%one two.~%- an item~%  that goes on~%    | kept |  as is") :column 14))))

(define-test (help filled-on-asking)
  ;; show-help with :fill writes a text as documentation is written: paragraphs filled
  ;; to *help-column*, lines set in kept as they are, the keys named written in
  (let ((text (format nil "A report~%~%~{~a ~}\\[find-file] opens a file.~%~%Settings~%  *a-setting*        t~%  *another-setting*  nil~%"
                      (loop repeat 30 collect "word"))))
    (multiple-value-bind (f editor)
        (run-keys (list (lambda () (tuatara.defaults::show-help text :fill t))) :text "" :width 120)
      (declare (ignore f editor))
      (let* ((help (tuatara.buffer:find-buffer "*Help*"))
             (lines (uiop:split-string (tuatara.buffer:buffer-string help) :separator '(#\Newline))))
        (true (every (lambda (line) (<= (length line) tuatara.defaults::*help-column*)) lines))
        (true (< 1 (count-if (lambda (line) (search "word word" line)) lines)))
        (true (member "  *a-setting*        t" lines :test #'string=))
        (true (search "C-x C-f opens a file." (tuatara.buffer:buffer-string help)))))))

(defvar *shown-probe* nil
  "A variable the tests of values shown give a value.")

(define-test (help variable-value-cut-short)
  ;; a variable holding a great deal is shown cut short, said so, never printed whole
  (let* ((*shown-probe* (loop repeat 100000 collect (make-string 100 :initial-element #\x)))
         (text (tuatara.defaults::variable-value-text '*shown-probe*)))
    (true (<= (length text) (+ tuatara.defaults::*variable-value-shown* 20)))
    (true (search "(cut short)" text)))
  (let ((*shown-probe* (list 1 2 3)))
    (is string= "(1 2 3)" (tuatara.defaults::variable-value-text '*shown-probe*))))

(define-test (help secret-variable-never-shown)
  ;; a variable marked secret: help and the box beside completions say only whether it is set, and the
  ;; debug log leaves out the texts it holds, a call cut short in the middle of one too
  (let* ((tuatara.runtime::*secret-variables* '())
         (secret "tok\"en-of-the-post")
         (*shown-probe* (list (cons "host" secret))))
    (flet ((described ()
             (tuatara.defaults::pieces-text (tuatara.defaults::describe-variable-pieces '*shown-probe*)))
           (logged (text)
             (let ((tuatara.runtime:*debug-reports* (sb-concurrency:make-queue)) (tuatara.runtime::*debug-log-path* nil)
                   (tuatara.runtime::*debug-log-stream* (make-string-output-stream)))
               (tuatara.runtime::queue-debug-report :error text)
               (list (fourth (sb-concurrency:dequeue tuatara.runtime:*debug-reports*))
                     (get-output-stream-string tuatara.runtime::*debug-log-stream*)))))
      (true (search "en-of-the-post" (described)))
      (is eq '*shown-probe* (tuatara:mark-secret '*shown-probe*))
      (true (search "Value: (secret, set)" (described)))
      (true (search "= (secret, set)" (tuatara.defaults::lisp-name-documentation '*shown-probe*)))
      (dolist (text (list (format nil "sent ~a off" secret) (format nil "called with ~s" secret)))
        (dolist (kept (logged text))
          (false (search "en-of-the-post" kept) "~s" kept)
          (true (search "(secret)" kept) "~s" kept)))
      (is equal "nothing to hide" (first (logged "nothing to hide")))
      (let ((*shown-probe* (make-string 400 :initial-element #\q)))
        (labels ((given (text) (prog1 (tuatara.runtime:backtrace-lines) (length text))))
          (declare (notinline given))
          (false (some (lambda (line) (search "qqqq" line)) (given *shown-probe*)))))
      (let ((*shown-probe* nil))
        (true (search "Value: (secret, not set)" (described)))))))

(define-test (help secret-not-in-an-errors-words)
  ;; an error that holds the value of a variable marked secret is told without it, a secret of several lines too, in
  ;; the echo area, the debug log and the report on the init file; a text under eight characters is not looked for
  (let ((tuatara.runtime::*secret-variables* '()))
    (tuatara:mark-secret '*shown-probe*)
    (flet ((told (secret &optional (control "no ~a here"))
             (let* ((*shown-probe* secret)
                    (failure (make-condition 'simple-error :format-control control :format-arguments (list secret))))
               (list (tuatara.runtime:failure-words failure :said t)
                     (tuatara.runtime:failure-words failure)
                     (tuatara.defaults::init-form-failure-words failure)
                     (tuatara.defaults::init-form-failure-words (princ-to-string failure))))))
      (dolist (secret (list "sesame-open" "two  spaces  in it"
                            (format nil "-----BEGIN KEY-----~%bGluZSBvbmU~%bGluZSB0d28~%-----END KEY-----")))
        (dolist (words (append (told secret) (told secret "no ~s here")))
          (true (search "(secret)" words) "~s" words)
          (dolist (part '("sesame" "spaces" "bGlu" "KEY"))
            (false (search part words) "~s" words))))
      (dolist (words (told "reading"))
        (is string= "no reading here" words))
      ;; a value of the wrong type says itself
      (let* ((*shown-probe* "sesame-open")
             (failure (make-condition 'type-error :datum *shown-probe* :expected-type 'integer))
             (words (tuatara.runtime:failure-words failure :said t)))
        (true (search "(secret)" words) "~s" words)
        (false (search "sesame" words) "~s" words)))
    ;; a package the package manager looks for in the init file, its load-package failing as it is evaluated
    (with-test-directory (dir)
      (let* ((*shown-probe* "sesame-open")
             (form "(load-package \"scan-probe\" :source (error \"no ~a here\" tuatara.tests::*shown-probe*))")
             (file (namestring (put-file (merge-pathnames "init.lisp" dir) form)))
             (outcome (fourth (first (tuatara.packages::scan-init-file-packages file)))))
        (is string= "failed: no (secret) here" outcome)))
    ;; a package that fails as it loads
    (let ((*shown-probe* "sesame-open") (said '()) (kept nil))
      (sb-int:encapsulate 'tuatara.packages::note-package-failure 'kept
                          (lambda (function name words) (declare (ignore function name)) (setf kept words)))
      (unwind-protect
           (gathering-messages (said)
             (tuatara.packages::package-load-ended "probe" "/nowhere/" 0 nil
                                                   (make-condition 'simple-error :format-control "no sesame-open")))
        (sb-int:unencapsulate 'tuatara.packages::note-package-failure 'kept))
      (is string= "no (secret)" kept)
      (is equal '("Loading package probe...failed: no (secret)") said))))

(define-test (help variable-value-printed-only-as-shown)
  ;; a text of millions of characters is printed only as far as it is shown, not whole and then cut
  (let* ((*shown-probe* (list (make-string (* 20 1000 1000) :initial-element #\x)))
         (before (bytes-consed))
         (text (tuatara.defaults::variable-value-text '*shown-probe*))
         (made (- (bytes-consed) before)))
    (true (< made (* 1024 1024)) "~:d octets made" made)
    (true (search "(cut short)" text))
    (true (uiop:string-prefix-p "(\"xxx" text))))

(define-test (help editor-variables-listed)
  ;; the variables of the editor's packages, your settings in TUATARA-USER too
  (let ((variables (tuatara.defaults::tuatara-variables)))
    (true (member 'tuatara-user:*no-file-directory* variables))
    (true (member 'tuatara.defaults::*org-link-descriptive* variables))
    (false (member '*print-base* variables))
    (true (every (lambda (s) (let ((p (symbol-package s)))
                               (or (eq p (find-package :tuatara-user)) (member p (tuatara.defaults::editor-packages)))))
                 variables))))

(define-test (help buttons-in-the-colour-of-links)
  (true (tuatara.display::face-attribute :link :fg))
  (is equal (tuatara.display::face-attribute :link :fg) (tuatara.display::face-attribute :button :fg)))

(define-test (help source-paths-from-the-tree)
  ;; where a command is defined is named within the source tree, never by the directories the
  ;; program was built in, and the license is found or said missing without the tree known
  (let ((words (tuatara.defaults::pieces-text (tuatara.defaults::source-location-pieces 'tuatara.defaults::search-again :function))))
    (true (search "Defined in lisp/search/incremental.lisp" words) "~a" words)
    (false (search "//" words)))
  (is string= "src/syntax/search.lisp"
      (tuatara.defaults::source-file-words "/home/ann/work/tuatara/src/syntax/search.lisp"))
  (is string= "notes.lisp" (tuatara.defaults::source-file-words "/tmp/notes.lisp"))
  (let ((tuatara.runtime:*source-tree* nil))
    (finish (tuatara.defaults::license-file))))

;; a release's program records the directory it was built in, which is gone when it runs
(define-test (help source-found-though-built-elsewhere)
  (let* ((top (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "tuatara-source-test-~a" (random 1000000000)) (uiop:temporary-directory))))
         (copy (merge-pathnames "lisp/selecting/selecting.lisp" top))
         (recorded "/tmp/tuatara-release-build.Test/src/lisp/selecting/selecting.lisp"))
    (unwind-protect
         (let ((tuatara.runtime:*source-tree* top))
           (ensure-directories-exist copy)
           (with-open-file (out copy :direction :output) (write-line "(defun a ())" out))
           (is string= (namestring (truename copy)) (tuatara.defaults::source-file-here recorded))
           (is string= "lisp/selecting/selecting.lisp" (tuatara.defaults::source-file-words recorded))
           ;; a file with no copy keeps the name recorded
           (is string= "/gone/lisp/none.lisp" (tuatara.defaults::source-file-here "/gone/lisp/none.lisp")))
      (uiop:delete-directory-tree top :validate t :if-does-not-exist :ignore))))

(define-test (help columns-by-the-screen)
  ;; what a list of keys and the self-check report line up after a wide character starts at the
  ;; same column of the screen as after narrow ones: padded by the screen's columns
  (flet ((column-of (line what) (tuatara.defaults::text-columns (subseq line 0 (search what line)))))
    (is = 22 (column-of (with-output-to-string (out) (tuatara.defaults::key-line out "" "漢字" "runs")) "runs"))
    (is = 22 (column-of (with-output-to-string (out) (tuatara.defaults::key-line out "" "C-x" "runs")) "runs"))
    (let ((tuatara.defaults::*self-check-pieces* '()))
      (tuatara.defaults::self-check-cell "漢字" 10)
      (tuatara.defaults::self-check-put "next")
      (is = 11 (column-of (tuatara.defaults::pieces-text (reverse tuatara.defaults::*self-check-pieces*)) "next")))))

(define-test (help notifications-kept-in-bounds)
  ;; what is told is kept on one line, cut where it is long; the desktop's words escaped, its
  ;; program reading markup; the buffer keeps as many lines as *Messages*
  (is string= "Mail from Hamilton: hello there"
      (tuatara.defaults::notification-text (format nil "Mail from Hamilton:~%~chello there" #\Tab)))
  (true (<= (length (tuatara.defaults::notification-text (make-string 5000 :initial-element #\a)))
            tuatara.defaults::*notification-columns*))
  (is equal '("--app-name=Tuatara" "--" "Title" "&lt;a href=&quot;x&quot;&gt;link&lt;/a&gt; &amp; more")
      (tuatara.defaults::notify-arguments "Title" "<a href=\"x\">link</a> & more")))

(define-test (help notifications)
  ;; notify keeps a line with the date, time and who told it in *Notifications*, which C-h N
  ;; shows, its end followed; said on another thread, the line is added on the editor's
  (let ((old (tuatara.buffer:find-buffer "*Notifications*"))) (when old (tuatara.buffer:kill-buffer old)))
  (multiple-value-bind (f editor) (run-keys "C-h N" :text "" :width 80 :height 20)
    (declare (ignore f))
    (let* ((tuatara.command:*editor* editor)
           (buffer (tuatara.buffer:find-buffer "*Notifications*"))
           (window (tuatara.command:editor-window editor)))
      (is eq buffer (tuatara.display:window-buffer window))
      (true (tuatara.buffer:buffer-local buffer :read-only))
      (false (tuatara.defaults::notify "Inbox" "3 new messages" :source "Mail" :desktop nil))
      (let ((text (tuatara.buffer:buffer-string buffer)))
        (true (cl-ppcre:scan (format nil "^~a  Mail  Inbox · 3 new messages\\n$" *stamp-pattern*) text) "~s" text))
      (is = (tuatara.buffer:buffer-size buffer) (tuatara.display:window-point window))
      (false (tuatara.buffer:buffer-modified-p buffer))
      ;; set, not bound: the thread made here sees it
      (setf tuatara.command::*running-editor* (cons editor sb-thread:*current-thread*))
      (unwind-protect
           (progn
             (sb-thread:join-thread
              (sb-thread:make-thread (lambda () (tuatara.defaults::notify "Later" nil :source "Mail" :desktop nil))))
             (false (search "Later" (tuatara.buffer:buffer-string buffer)))
             (tuatara.command::take-in-thread-messages editor)
             (loop for event = (pop (tuatara.command:editor-deferred editor))
                   while event when (functionp event) do (funcall event)))
        (setf tuatara.command::*running-editor* nil))
      (true (cl-ppcre:scan "  Mail  Later\\n$" (tuatara.buffer:buffer-string buffer)))
      (is = (tuatara.buffer:buffer-size buffer) (tuatara.display:window-point window))))
  ;; on the desktop by the program, given -- before the title; a program not there said once
  (uiop:with-temporary-file (:pathname out)
    (uiop:with-temporary-file (:pathname program :type "sh")
      (put-program program (format nil "#!/bin/sh~%printf '%s|' \"$@\" >> '~a'~%" (namestring out)))
      (let ((tuatara.defaults::*notify-program* (namestring program)))
        (true (tuatara.defaults::notify "-rf /" "words"))
        (loop repeat 100 until (search "words" (uiop:read-file-string out)) do (sleep 0.05))
        (is string= "--app-name=Tuatara|--|-rf /|words|" (uiop:read-file-string out)))))
  (let ((tuatara.defaults::*notify-program* "no-such-notifier-here")
        (said tuatara.defaults::**notify-missing-said**)
        (old (tuatara.buffer:find-buffer "*Messages*")))
    (when old (tuatara.buffer:kill-buffer old))
    (setf tuatara.defaults::**notify-missing-said** nil)
    (unwind-protect
         (progn
           (false (tuatara.defaults::notify "One" nil))
           (false (tuatara.defaults::notify "Two" nil))
           (is = 1 (count-matches "no-such-notifier-here is not installed"
                                  (tuatara.buffer:buffer-string (tuatara.command:messages-buffer))))
           (true (search "Two" (tuatara.buffer:buffer-string (tuatara.defaults::notifications-buffer)))))
      (setf tuatara.defaults::**notify-missing-said** said))))

(defun hanging-offsets (f height first-text)
  "Where FIRST-TEXT starts on the row of the fake frontend F that shows it, and
where the text of the row after it starts, past its wrap mark; NIL for the
second when that row does not go on from it."
  (let* ((rows (loop for row below height
                     collect (tuatara.frontend.fake:fake-screen-line f row)))
         (at (position-if (lambda (row) (search first-text row)) rows))
         (next (and at (nth (1+ at) rows))))
    (values (and at (search first-text (nth at rows)))
            (and next (uiop:string-prefix-p "↪" next)
                 (position-if-not (lambda (c) (char= c #\Space)) next :start 1)))))

(define-test (help credits-hang-under-their-text)
  ;; a credit's wrapped rows continue under its own text, at 60, 80 and 120 columns
  (dolist (width '(60 80 120))
    (let ((f (run-keys "M-x d e s c r i b e - c r e d i t s RET" :width width :height 70)))
      (multiple-value-bind (text-column next) (hanging-offsets f 70 "the state of a git")
        (is = 26 text-column)
        (is eql text-column next))))
  ;; a window too narrow for the hang keeps half its row for the text
  (let* ((f (run-keys "M-x d e s c r i b e - c r e d i t s RET" :width 30 :height 60))
         (rows (loop for row below 60
                     for line = (tuatara.frontend.fake:fake-screen-line f row)
                     when (uiop:string-prefix-p "↪" line) collect line)))
    (true rows)
    (true (every (lambda (line) (<= (position-if-not (lambda (c) (char= c #\Space)) line :start 1) 17)) rows))))

(define-test (help help-buffers-hang-under-their-text)
  ;; the rows of an item or a table's second column in a help buffer continue under their own text
  (let ((buffer (tuatara.defaults::buffer-in-mode "*hang-help*" 'tuatara.defaults::help-mode))
        (text (format nil "  Name   what it is~%- item words~%plain~%")))
    (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-end buffer) text)
    (is string= "         " (tuatara.defaults::hanging-prefix buffer 0 t))
    (is string= "  " (tuatara.defaults::hanging-prefix buffer (1+ (position #\Newline text)) t))
    (false (tuatara.defaults::hanging-prefix buffer (1+
                                                     (position #\Newline text :from-end t :end (1- (length text)))) t))
    (true (tuatara.defaults::soft-wrap-p buffer))
    (tuatara.buffer:kill-buffer buffer)))

(define-test (help table-lists-hang-under-their-last-column)
  ;; a table whose last column has no width has its wrapped rows start where that column does
  (let ((buffer (tuatara.buffer:make-buffer "*hang-test*" :text "")))
    (tuatara.defaults::render-table-list buffer '(("Name" :width 6) ("Note")) '(("abc" "x y z"))
                                         (lambda (item mark section) (declare (ignore mark section)) item))
    (progn
      (is string= "       " (tuatara.defaults::hanging-prefix buffer 0 t))
      (false (tuatara.defaults::hanging-prefix buffer 0 nil)))
    ;; a single column, or a last column with a width, hangs nowhere
    (tuatara.defaults::render-table-list buffer
                                         '(("Name" :width 6))
                                         '(("abc"))
                                         (lambda (item mark section) (declare (ignore mark section)) item))
    (false (tuatara.defaults::hanging-prefix buffer 0 t))
    (tuatara.buffer:kill-buffer buffer)))

(define-test (help hanging-columns-of-lines)
  (let ((hang #'tuatara.defaults::hanging-columns))
    (is = 0 (funcall hang "plain words"))
    (is = 2 (funcall hang "  indented"))
    (is = 2 (funcall hang "- item"))
    (is = 9 (funcall hang "  1. [X] done"))
    (is = 8 (funcall hang "  - [x] done"))
    (is = 2 (funcall hang "• item"))
    (is = 3 (funcall hang "a) item"))
    (is = 6 (funcall hang "  ab  cd" :cells t))
    (is = 2 (funcall hang "  ab cd ef" :cells t))
    (is = 0 (funcall hang "sentence.  Next one" :cells t))
    (is = 30 (funcall hang (format nil "~40a x" "") :cells t))))


(define-test (help variable-values-shown)
  ;; C-h v shows the values a setting takes on a line of their own, under its value; a
  ;; variable that is no setting has no such line
  (let ((tuatara.command:*editor* (nth-value 1 (run-keys "" :text ""))))
    (let ((lines (uiop:split-string (tuatara.defaults::pieces-text
                                     (tuatara.defaults::describe-variable-pieces
                                      'tuatara-user:*package-check-signatures*))
                                    :separator '(#\Newline))))
      (is string= "Values: t, nil"
          (second (member "Value: " lines :test (lambda (head line) (uiop:string-prefix-p head line))))
          "~s" lines)
      (true (find "- nil: nothing is checked." lines :test #'uiop:string-prefix-p)
            "~s" lines))
    (false (search "Values:" (tuatara.defaults::pieces-text
                              (tuatara.defaults::describe-variable-pieces 'tuatara.defaults::*help-column*))))))

(define-test (help summary-costs-the-first-sentence-only)
  ;; the one line beside a candidate is made from the first sentence, however long the documentation
  (flet ((seconds (size)
           (let ((doc (format nil "First sentence with \\[find-file].~%~%~a"
                              (apply #'concatenate 'string
                                     (loop repeat size collect "More words, and the key \\[save-buffer] again. ")))))
             (let ((start (monotonic-seconds)))
               (dotimes (i 5) (tuatara.defaults::documentation-field doc 1/2))
               (- (monotonic-seconds) start)))))
    (let ((small (seconds 200)) (large (seconds 20000)))
      (true (< large (+ 0.005 (* 10 small))) "~,4f s for 20000 repeats, ~,4f s for 200" large small))))

(define-test (help candidates-made-once)
  ;; the candidates of describe-function and describe-variable are made once, and again only when a
  ;; definition comes or goes
  (let ((made 0))
    (tuatara.defaults::function-candidates)
    (tuatara.defaults::variable-candidates)
    (sb-int:encapsulate 'tuatara.defaults::documentation-field 'counted
                        (lambda (function &rest arguments) (incf made) (apply function arguments)))
    (unwind-protect
         (progn
           (true (tuatara.defaults::function-candidates))
           (true (tuatara.defaults::variable-candidates))
           (is = 0 made)
           (let ((symbol (intern "HELP-CANDIDATES-TEST-FUNCTION" :tuatara-user)))
             (setf (fdefinition symbol) (lambda () nil))
             (unwind-protect
                  (true (find symbol (tuatara.defaults::function-candidates) :key #'tuatara.command:candidate-value))
               (fmakunbound symbol)
               (unintern symbol :tuatara-user))))
      (sb-int:unencapsulate 'tuatara.defaults::documentation-field 'counted))))

(define-test (help native-paths-read-as-written)
  ;; a directory or source file whose name holds * [ or ? is looked at as it is named, never as a pattern
  (with-test-directory (dir)
    (let ((odd (concatenate 'string (namestring dir) "grammars[1]*")))
      (tuatara.io:make-directory odd)
      (let ((words (tuatara.defaults::directory-words (list odd (concatenate 'string odd "/")))))
        (false (search "not there" words) "~a" words)
        (false (search ", " words) "~a" words))
      (true (search "not there" (tuatara.defaults::directory-words (list (concatenate 'string odd "/none?")))))
      (is string= "/no/such/s*rc/lisp/x.lisp" (tuatara.defaults::source-file-here "/no/such/s*rc/lisp/x.lisp")))))

(define-test (help made-again-when-read-again)
  ;; the help of a command, a function and a key is made again by revert-buffer, the keys as they are then
  (let ((made 0))
    (sb-int:encapsulate 'tuatara.defaults::describe-command-pieces 'counted
                        (lambda (old symbol) (incf made) (funcall old symbol)))
    (sb-int:encapsulate 'tuatara.defaults::describe-function-pieces 'counted
                        (lambda (old symbol) (incf made) (funcall old symbol)))
    (unwind-protect
         (dolist (keys '("M-x d e s c r i b e - c o m m a n d RET h e x - m o d e RET"
                         "M-x d e s c r i b e - f u n c t i o n RET h e x - m o d e RET"
                         "M-x d e s c r i b e - k e y RET C-x C-s"))
           (multiple-value-bind (f editor) (run-keys keys :text "" :width 100 :height 30)
             (declare (ignore f))
             (let ((help (tuatara.buffer:find-buffer "*Help*"))
                   (before made))
               (true help)
               (when help
                 (let ((tuatara.command:*editor* editor))
                   (funcall (tuatara.buffer:buffer-local help :refill) help))
                 (is > before made "~a" keys)))))
      (sb-int:unencapsulate 'tuatara.defaults::describe-command-pieces 'counted)
      (sb-int:unencapsulate 'tuatara.defaults::describe-function-pieces 'counted))))
