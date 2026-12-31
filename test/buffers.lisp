;;;; test/buffers.lisp --- The buffer list and the SPC leader.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test buffers
  :description "SPC , selects a buffer with completion; C-x C-b lists buffers as a support buffer with mark, kill, save, visit and quit.")

(defun current-name (editor)
  "Name of the editor's current buffer."
  (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))

(defun fresh-list-session (keys &key (width 40) (height 8))
  "Run KEYS with no *Buffers* buffer left over from an earlier session, so the
list starts on its first line, on a screen WIDTH by HEIGHT."
  (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l)))
  (run-keys keys :text "abc" :width width :height height))

(define-modal-test (buffers leader-selector)
  ;; SPC , in NORMAL opens the buffer selector; C-j takes the typed name
  (multiple-value-bind (f editor) (run-keys "SPC , n o t e s C-j" :text "")
    (declare (ignore f))
    (is string= "notes" (current-name editor))
    (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "notes")))
  ;; in INSERT, SPC is still a space
  (multiple-value-bind (f editor) (run-keys "i a SPC b C-g" :text "")
    (declare (ignore f))
    (is string= "a b" (session-text editor)))
  ;; the key hints show the leader entries
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 60 :height 10)))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*"))) (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "")
    (tuatara.frontend.fake:fake-queue-keys f "SPC")
    (tuatara.command:run-editor f
                                :setup #'tuatara.defaults:install-defaults
                                :buffer (tuatara.buffer:find-buffer "*scratch*"))
    (true (tuatara.frontend.fake:fake-frame-showing f ", switch-to-buffer"))))

(define-modal-test (buffers leader-list)
  ;; SPC I opens the list of buffers
  (multiple-value-bind (f editor) (run-keys "SPC I" :text "" :width 100 :height 20)
    (declare (ignore f))
    (is string= "*Buffers*" (current-name editor))))

(define-modal-test (buffers free-keys)
  ;; as in every list, moves by word and selections but by lines are free keys, V selecting lines; w is the
  ;; buffer list's own, for the wheel
  (dolist (key (remove "w" tuatara.defaults::*list-free-keys* :test #'string=))
    (multiple-value-bind (f editor) (fresh-list-session (format nil "C-x C-b ~a" key))
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f (format nil "~a is undefined" key)))))
  (is eq :undefined (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::jobs-mode)
                                                (tuatara.frontend:parse-key-sequence "w")))
  (false (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::buffers-mode)
                                     (tuatara.frontend:parse-key-sequence "V")))
  (is eq 'tuatara.defaults::buffer-wheel-toggle
      (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::buffers-mode)
                                  (tuatara.frontend:parse-key-sequence "w")))
  ;; making another client the one that stays is C-c K alone
  (flet ((key (keys) (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::buffers-mode)
                                                 (tuatara.frontend:parse-key-sequence keys))))
    (false (key "K"))
    (is eq 'tuatara.defaults::buffers-keep-client (key "C-c K")))
  (is eq 'tuatara.defaults::list-fold-heading
      (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::buffers-mode)
                                  (tuatara.frontend:parse-key-sequence "h"))))

(define-test (buffers h-folds-a-heading-and-moves-nothing)
  (let ((list (tuatara.buffer:make-buffer "sections for h" :text "")))
    (unwind-protect
         (labels ((draw (buffer)
                  (multiple-value-bind (entries pieces)
                      (tuatara.defaults::sectioned-pieces
                       buffer '((:a "one") (:b "two"))
                       (lambda (section) (string-capitalize section))
                       (lambda (member section)
                         (declare (ignore section))
                         (list (format nil "  ~a~%" member))))
                    (tuatara.defaults::render-pieces buffer pieces :entries entries :redraw #'draw))))
           (draw list)
           (run-keys (list (lambda ()
                             (tuatara.display:set-window-buffer (tuatara.command:editor-window tuatara.command:*editor*) list)
                             ;; on the line of a member: not folded, the cursor where it was
                             (setf (tuatara.buffer:buffer-point list) (tuatara.buffer:buffer-goto-line list 2))
                             (let ((at (tuatara.buffer:buffer-point list)))
                               (tuatara.defaults::list-fold-heading)
                               (false (tuatara.defaults::list-folded list))
                               (is = at (tuatara.buffer:buffer-point list)))
                             ;; on a heading: folded, and pressed again it stays folded
                             (setf (tuatara.buffer:buffer-point list) 0)
                             (tuatara.defaults::list-fold-heading)
                             (is equal '(:a) (tuatara.defaults::list-folded list))
                             (tuatara.defaults::list-fold-heading)
                             (is equal '(:a) (tuatara.defaults::list-folded list))))))
      (tuatara.buffer:kill-buffer list))))

(define-test (buffers section-note-in-the-colour-of-warnings)
  ;; only the words after the heading take it, and only a section given words has them
  (let* ((list (tuatara.buffer:make-buffer "sections with a note" :text ""))
         (pieces (nth-value 1 (tuatara.defaults::sectioned-pieces
                               list '((:a "one") (:b "two"))
                               (lambda (section) (string-capitalize section))
                               (lambda (member section)
                                 (declare (ignore section))
                                 (list (format nil "  ~a~%" member)))
                               :section-note (lambda (section) (and (eq section :a) "(persistent)"))))))
    (unwind-protect
         (progn
           (is equal '((" (persistent)" . :warning))
               (remove-if-not (lambda (piece) (and (consp piece) (eq (cdr piece) :warning))) pieces))
           (true (find '("▾ A (1)" . :heading) pieces :test #'equal)))
      (tuatara.buffer:kill-buffer list))))

(define-modal-test (buffers list)
  ;; start from a known set of buffers: earlier tests may have left some behind
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (let ((extra (tuatara.buffer:make-buffer "extra" :text "12345")))
    (unwind-protect
         (progn
           ;; the list shows the other buffers with sizes; d marks, x kills; q returns
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b")
             (is string= "*Buffers*" (current-name editor))
             (true (search "TUATARA[S]"
                           (tuatara.frontend.fake:fake-screen-line f (- (tuatara.command:editor-height editor) 2))))
             (let ((text (session-text editor)))
               (true (search "extra" text)) (true (search "*scratch*" text)) (true (search "5 Fundamental" text))))
           ;; find a buffer's line by searching for its name, then l (or RET) opens it
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s e x t r a RET l")
             (declare (ignore f))
             (is string= "extra" (current-name editor)))
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s \\ * s c r RET RET")
             (declare (ignore f))
             (is string= "*scratch*" (current-name editor)))
           ;; o shows it in another window, the list staying in its own
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s e x t r a RET o" :width 100 :height 16)
             (declare (ignore f))
             (is string= "extra" (current-name editor))
             (true (find "*Buffers*" (tuatara.command:editor-windows editor)
                         :key (lambda (w) (tuatara.buffer:buffer-name (tuatara.display:window-buffer w)))
                         :test #'string=)))
           ;; opened again, the list starts on its first buffer as well
           (multiple-value-bind (f editor)
               (fresh-list-session "C-x C-b j j q C-x b e x t r a RET C-x C-b" :width 100 :height 16)
             (declare (ignore f))
             (let ((list (tuatara.buffer:find-buffer "*Buffers*")))
               (is = (1+ tuatara.defaults::*buffers-title-lines*)
                   (tuatara.buffer:buffer-line-number list (session-point editor)))
               (true (tuatara.defaults::list-member-at list))))
           ;; h and q go back
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b q")
             (declare (ignore f))
             (is string= "*scratch*" (current-name editor)))
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b q")
             (declare (ignore f))
             (is string= "*scratch*" (current-name editor)))
           ;; d marks the line's buffer, x kills it
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s e x t r a RET d x")
             (declare (ignore f))
             (true (search "Killed 1 buffer" (or (tuatara.command:editor-message editor) "")))
             (false (tuatara.buffer:find-buffer "extra")))
           ;; m marks, as ibuffer's does, and D kills the marked buffers after asking;
           ;; m and d take each other's place, u and U unmark, x leaves the marked
           (let ((one (tuatara.buffer:make-buffer "one" :text "1"))
                 (two (tuatara.buffer:make-buffer "two" :text "2")))
             (flet ((line (editor name)
                      (find-if (lambda (l) (search name l))
                               (uiop:split-string (session-text editor) :separator '(#\Newline)))))
               (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s t w o RET m m" :width 100 :height 16)
                 (declare (ignore f))
                 (true (uiop:string-prefix-p "  >" (line editor "one")))
                 (true (uiop:string-prefix-p "  >" (line editor "two"))))
               (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s o n e RET m k d" :width 100 :height 16)
                 (declare (ignore f))
                 (true (uiop:string-prefix-p "  D" (line editor "one"))))
               (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s t w o RET m m U" :width 100 :height 16)
                 (declare (ignore f))
                 (false (uiop:string-prefix-p "  >" (line editor "one")))
                 (false (uiop:string-prefix-p "  >" (line editor "two"))))
               (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s o n e RET m x" :width 100 :height 16)
                 (declare (ignore f))
                 (true (tuatara.buffer:find-buffer "one"))
                 (true (search "No buffers marked for deletion" (or (tuatara.command:editor-message editor) ""))))
               (multiple-value-bind (f editor)
                   (fresh-list-session "C-x C-b C-s t w o RET m m D y RET" :width 100 :height 16)
                 (true (tuatara.frontend.fake:fake-frame-showing f "Kill the 2 buffers?"))
                 (true (search "Killed 2 buffers" (or (tuatara.command:editor-message editor) "")))
                 (false (tuatara.buffer:find-buffer "one"))
                 (false (tuatara.buffer:find-buffer "two")))
               ;; marked entries a search filter hides are said in the question
               (setf one (tuatara.buffer:make-buffer "one" :text "1")
                     two (tuatara.buffer:make-buffer "two" :text "2"))
               (multiple-value-bind (f editor)
                   (fresh-list-session "C-x C-b C-s t w o RET m m C-x / s t w o RET D" :width 100 :height 16)
                 (declare (ignore editor))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Kill the 2 buffers?"))
                 (true (tuatara.frontend.fake:fake-frame-showing f "1 of them is hidden by the filter."))))
             (dolist (b (list one two)) (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b)))))
      (when (find extra tuatara.buffer:*buffers*) (tuatara.buffer:kill-buffer extra))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))))

(define-modal-test (buffers columns-and-colours)
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (let ((notes (tuatara.buffer:make-buffer "notes" :text "12345"))
        (long (tuatara.buffer:make-buffer "a-name-longer-than-the-column.lisp" :text "(x)")))
    (setf (tuatara.buffer:buffer-local long :read-only) t)
    (unwind-protect
         (flet ((line-of (text name)
                  (find-if (lambda (l) (search name l)) (uiop:split-string text :separator '(#\Newline))))
                (faces-on (f text)
                  ;; the faces the last frame painted over the first cell showing TEXT
                  (loop for row from 0 below (length (tuatara.frontend.fake:fake-screen f))
                        for column = (search text (tuatara.frontend.fake:fake-screen-line f row))
                        when column
                          return (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
                                       when (and (<= start column) (< column end))
                                         append (if (listp face) face (list face))))))
           ;; notes changed and seen last: first, with * in the M column
           (multiple-value-bind (f editor)
               (fresh-list-session "C-x b n o t e s RET i x C-g C-x C-b" :width 100 :height 16)
             (let* ((text (session-text editor))
                    (lines (uiop:split-string text :separator '(#\Newline))))
               (is string= (format nil "   MR   W ~18a ~9@a ~16a Filename/Process" "Name" "Size" "Mode") (first lines))
               (is string= (format nil "   --   - ~18a ~9@a ~16a ----------------" "----" "----" "----") (second lines))
               ;; the buffers in no project under their heading
               (true (uiop:string-prefix-p "▾ No project" (third lines)))
               (true (uiop:string-prefix-p (format nil "   *      ~18a ~9@a Fundamental" "notes" "6") (fourth lines)))
               ;; read-only: %; a long name cut to its column
               (true (uiop:string-prefix-p (format nil "    %     ~a ~9@a Fundamental" "a-name-longer-t..." "3")
                                           (line-of text "a-name-longer")))
               ;; the sum at the end
               (true (search " buffers" (car (last lines 2))))
               (true (search "No files, no projects" (car (last lines 2)))))
             ;; the colours: titles as header lines, names in stars as Tuatara's own, read-only as such
             (true (member :header-line (faces-on f "MR ")))
             (true (member :list-special (faces-on f "*scratch*")))
             (true (member :list-read-only (faces-on f "a-name-longer")))
             (false (faces-on f "notes ")))
           ;; a name marked for deletion, and a marked one, each in a face of its own
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s n o t e s RET d" :width 100 :height 16)
             (true (uiop:string-prefix-p "  D" (line-of (session-text editor) "notes")))
             (true (member :list-deletion (faces-on f "notes "))))
           (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s n o t e s RET m" :width 100 :height 16)
             (true (uiop:string-prefix-p "  >" (line-of (session-text editor) "notes")))
             (true (member :list-marked (faces-on f "notes ")))))
      (dolist (b (list notes long)) (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b)))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))))

(define-test (buffers list-commands-stay-in-the-list)
  ;; the buffer list's own commands do nothing to another buffer: M-x does not offer
  ;; them there, and the text stays as it was
  (multiple-value-bind (f editor) (run-keys "M-x b u f f e r s - s a v e RET C-g" :text "my text")
    (declare (ignore f))
    (is string= "my text" (session-text editor))
    (false (tuatara.buffer:buffer-local (session-buffer editor) :read-only)))
  ;; reached by a key all the same, they say where they work
  (multiple-value-bind (f editor)
      (run-keys (format nil "M-: ~a RET C-c z" (key-string "(bind-key \"C-c z\" 'tuatara.defaults::buffers-save)"))
                :text "my text" :width 120)
    (is string= "my text" (session-text editor))
    (true (tuatara.frontend.fake:fake-frame-showing f "buffers-save works in the buffer list (C-x C-b) only")))
  ;; the same for the list of fonts' and *Help*'s, and keeping a client
  (true (gethash 'tuatara.defaults::buffers-keep-client tuatara.defaults::*mode-commands*))
  (true (gethash 'tuatara.defaults::font-list-use tuatara.defaults::*mode-commands*))
  (true (gethash 'tuatara.defaults::push-button tuatara.defaults::*mode-commands*)))

(define-test (buffers home-by-either-name)
  ;; a home reached through a link (/home to /var/home) is written ~ by either name
  (let* ((base (merge-pathnames (format nil "tuatara-home-~d/" (random 1000000)) (uiop:temporary-directory)))
         (real (merge-pathnames "real/" base))
         (link (merge-pathnames "link" base))
         (old (uiop:getenv "HOME")))
    (ensure-directories-exist real)
    (sb-posix:symlink (namestring real) (namestring link))
    (unwind-protect
         (progn
           (sb-posix:setenv "HOME" (namestring link) 1)
           (is string= "~/notes.org" (tuatara.defaults::abbreviated-path (merge-pathnames "notes.org" real)))
           (is string= "~/notes.org" (tuatara.defaults::abbreviated-path (format nil "~a/notes.org" (namestring link))))
           (is string= "~/" (tuatara.command:abbreviated-path (namestring real)))
           (is string= "/elsewhere/x" (tuatara.command:abbreviated-path "/elsewhere/x")))
      (sb-posix:setenv "HOME" old 1)
      (uiop:delete-directory-tree base :validate t :if-does-not-exist :ignore))))

(define-modal-test (buffers support-keys-read-and-select)
  ;; every support buffer moves, selects and copies as NORMAL state does, its own keys first
  (flet ((in-help (keys)
           (multiple-value-bind (f editor)
               (run-keys (format nil "C-h f u n d o RET C-x o ~a" keys) :text "" :width 80 :height 24)
             (declare (ignore f))
             editor)))
    (let* ((editor (in-help "g e"))
           (help (session-text editor))
           (end (session-point editor)))
      ;; *Help* is one buffer for every session: each point is read before the next session
      (is string= "*Help*" (current-name editor))
      (is = (length (tuatara.text:string-octets help)) end)
      (is = 0 (session-point (in-help "g e g g")))
      (is = end (session-point (in-help "g e")))
      (is = (position #\Newline help) (session-point (in-help "g l")))
      ;; v w y copies what was selected, from the start of the text
      (let ((kill (first (tuatara.command:editor-kill-ring (in-help "v w y")))))
        (true (stringp kill))
        (true (plusp (length kill)))
        (is eql 0 (search kill help)))
      ;; the mode's own q still quits; keys that would edit do nothing
      (is string= "*scratch*" (current-name (in-help "q")))
      (is string= help (session-text (in-help "i x p D")))))
  ;; in the buffer list, g begins the motions, r refreshes, d still marks
  (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l)))
  (multiple-value-bind (f editor) (run-keys "C-x C-b g e" :text "abc" :width 100 :height 16)
    (declare (ignore f))
    (is = (length (tuatara.text:string-octets (session-text editor))) (session-point editor)))
  (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l)))
  (multiple-value-bind (f editor) (run-keys "C-x C-b r" :text "abc" :width 100 :height 16)
    (declare (ignore f))
    (is string= "*Buffers*" (current-name editor))
    ;; still on the first buffer, under its section's heading
    (is = 3 (tuatara.buffer:buffer-line-number (session-buffer editor) (session-point editor))))
  (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))

(define-test (buffers kept-current)
  ;; a buffer killed while *Buffers* is shown leaves the list at once, and a
  ;; buffer killed is never shown again
  (let ((other (or (tuatara.buffer:find-buffer "kept-current-other")
                   (tuatara.buffer:make-buffer "kept-current-other" :text "x"))))
    (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l)))
    (multiple-value-bind (f editor)
        (run-keys (format nil "C-x C-b C-x 2 C-x o C-x b ~a RET C-x k" (key-string "kept-current-other"))
                  :text "abc" :width 100 :height 24)
      (declare (ignore f))
      (let ((list (tuatara.buffer:find-buffer "*Buffers*")))
        (true list)
        (false (tuatara.command:live-buffer-p other))
        (false (search "kept-current-other" (tuatara.buffer:buffer-string list)))
        (false (find other (tuatara.buffer:buffer-local list 'tuatara.defaults::list-entries))))
      (let ((tuatara.command:*editor* editor))
        (fail (tuatara.command:show-buffer other))))))

(define-test (buffers last-one-killed)
  ;; with no other buffer left, the one made to show is *lisp-scratch* as at
  ;; startup, in its mode with its first text: *lisp-scratch* killed last too
  (dolist (keep '("*scratch*" "*lisp-scratch*"))
    (multiple-value-bind (f editor)
        (run-keys (format nil "C-x b ~a RET" (key-string keep)) :text "abc" :width 100 :height 12)
      (declare (ignore f))
      (let ((tuatara.command:*editor* editor))
        (dolist (b (remove (tuatara.buffer:find-buffer keep) (copy-list tuatara.buffer:*buffers*)))
          (tuatara.buffer:kill-buffer b))
        (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer keep))
        (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.command:live-buffer-p b))
          (is string= "*lisp-scratch*" (tuatara.buffer:buffer-name b))
          (true (typep (tuatara.modes:buffer-major-mode b) 'tuatara.defaults::lisp-interaction-mode))
          (true (search ";; Lisp to try out:" (tuatara.buffer:buffer-string b)))
          (is = 1
              (count "*lisp-scratch*" tuatara.buffer:*buffers* :key #'tuatara.buffer:buffer-name :test #'string=)))))))

(define-test (buffers reading-again-what-has-no-source)
  ;; r in *Messages*: said plainly, nothing changed
  (multiple-value-bind (f editor) (run-keys "C-h e r" :text "x")
    (declare (ignore editor))
    (true (message-says f "*Messages* shows what was said or made then: nothing to read again"))))

(define-test (buffers names-on-one-line)
  ;; a name with a newline in it shows on one line, the newline escaped: d on
  ;; that line marks that buffer, and x kills it, *Messages* left alone
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (tuatara.command:messages-buffer)
  (let ((odd (tuatara.buffer:make-buffer (format nil "nl~%name.txt") :text "x")))
    (unwind-protect
         (progn
           (true (search "nl^Jname.txt"
                         (session-text (nth-value 1 (fresh-list-session "C-x C-b" :width 100 :height 16)))))
           (fresh-list-session "C-x C-b C-s n l RET d x" :width 100 :height 16)
           (false (tuatara.buffer:live-buffer-p odd))
           (true (tuatara.buffer:find-buffer "*Messages*")))
      (when (tuatara.buffer:live-buffer-p odd) (tuatara.buffer:kill-buffer odd))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l)))))
  (is string= "a^Ib^Mc" (tuatara.display:escape-controls (format nil "a~cb~cc" #\Tab #\Return)))
  ;; one function for it, the display's, which the package API names as the display does
  (is eq 'tuatara.display:escape-controls (find-symbol "ESCAPE-CONTROLS" :tuatara))
  (true (search "tuatara.display:escape-controls"
                (uiop:read-file-string (asdf:system-relative-pathname :tuatara "lisp/api.lisp"))))
  ;; a question in the echo area writes them out as a message does: a name in it hides nothing
  (let ((tuatara.command:*editor* (nth-value 1 (run-keys ""))))
    (tuatara.command::echo "Delete ~a? " (format nil "nl~%name~c.txt" (code-char #x202E)))
    (is string= "Delete nl^Jname<202E>.txt? " (tuatara.command:editor-message tuatara.command:*editor*)))
  (is string= "rtl<202E>gnp.exe<2066>\\x85"
      (tuatara.display:escape-controls (format nil
                                               "rtl~cgnp.exe~c~c"
                                               (code-char #x202E)
                                               (code-char #x2066)
                                               (code-char #x85))))
  (is string= "zw<200B>sp<FEFF>"
      (tuatara.display:escape-controls (format nil "zw~csp~c" (code-char #x200B) (code-char #xFEFF))))
  ;; joiners stay, for the emoji and scripts they build
  (let ((family (format nil "~c~c~c" (code-char #x1F468) (code-char #x200D) (code-char #x1F469))))
    (is eq family (tuatara.display:escape-controls family)))
  (multiple-value-bind (text spans) (tuatara.display:escape-controls (format nil "a~cbc" #\Tab) '((0 1 :x) (2 4 :y)))
    (is string= "a^Ibc" text)
    (is equal '((0 1 :x) (3 5 :y)) spans))
  (let ((plain "plain")) (is eq plain (tuatara.display:escape-controls plain))))

(define-test (buffers marks-take-a-count)
  ;; C-u 2 m marks two buffers, C-u 2 u unmarks them again
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (let ((made (loop for name in '("one" "two" "three") collect (tuatara.buffer:make-buffer name :text "1"))))
    (unwind-protect
         (flet ((marked (editor)
                  (count-if (lambda (l) (uiop:string-prefix-p "  >" l))
                            (uiop:split-string (session-text editor) :separator '(#\Newline)))))
           (is = 2 (marked (nth-value 1 (fresh-list-session "C-x C-b C-u 2 m" :width 100 :height 16))))
           (is = 0 (marked (nth-value 1 (fresh-list-session "C-x C-b C-u 2 m C-p C-p C-u 2 u" :width 100 :height 16)))))
      (dolist (b made) (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b)))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))))

(define-test (buffers marks-toggled)
  ;; t marks every entry not marked and unmarks those marked, as in rimu; one marked for deletion stays so
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (let ((made (loop for name in '("one" "two" "three") collect (tuatara.buffer:make-buffer name :text "1"))))
    (unwind-protect
         (flet ((marked (keys sign)
                  (count-if (lambda (l) (uiop:string-prefix-p (concatenate 'string "  " sign) l))
                            (uiop:split-string (session-text (nth-value 1
                                                                        (fresh-list-session keys
                                                                                            :width 100
                                                                                            :height 16)))
                                               :separator '(#\Newline)))))
           (let ((all (marked "C-x C-b t" ">")))
             (true (>= all 4))
             (is = 0 (marked "C-x C-b t t" ">"))
             (is = (- all 2) (marked "C-x C-b m d t" ">"))
             (is = 1 (marked "C-x C-b m d t" "D"))))
      (dolist (b made) (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b)))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))))

(define-test (buffers messages-come-back-in-their-mode)
  ;; *Messages* killed from the list comes back as it was, in special mode
  (multiple-value-bind (f editor) (fresh-list-session "C-x C-b C-s M e s s a g RET d x" :width 100 :height 16)
    (declare (ignore f editor))
    (let ((messages (tuatara.buffer:find-buffer "*Messages*")))
      (true messages)
      (true (typep (tuatara.modes:buffer-major-mode messages) 'tuatara.defaults::special-mode))
      (true (tuatara.buffer:buffer-local messages :read-only))))
  (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))

(define-test (buffers sections-with-lines-of-their-own)
  ;; a member may take several lines with entries of their own, a heading may
  ;; count other than the members shown and lines may follow them; every such
  ;; line belongs to its section, and a folded section is a heading alone
  (let ((list (tuatara.buffer:make-buffer "sections with lines of their own" :text "")))
    (labels ((draw (buffer)
               (multiple-value-bind (entries pieces)
                   (tuatara.defaults::sectioned-pieces
                    buffer '((:a "one" "two") (:b "three"))
                    (lambda (section) (string-capitalize section))
                    (lambda (member section)
                      (values (list (format nil "  ~a~%" member) (format nil "    more of ~a~%" member))
                              (list (list :own member section) (list :own member section))))
                    :count (lambda (section members) (if (eq section :a) 5 (length members)))
                    :after (lambda (section members)
                             (declare (ignore members))
                             (when (eq section :a) (values (list (format nil "  ...~%")) (list (list :more section))))))
                 (tuatara.defaults::render-pieces buffer pieces :entries entries :redraw #'draw)))
             (section-of-line (line)
               (setf (tuatara.buffer:buffer-point list) (tuatara.buffer:buffer-goto-line list line))
               (tuatara.defaults::list-section-at list)))
      (unwind-protect
           (progn
             (draw list)
             (is string= (format nil "▾ A (5)~%  one~%    more of one~%  two~%    more of two~%  ...~%~%▾ B (1)~%  three~%    more of three~%")
                 (tuatara.buffer:buffer-string list))
             (is eq :a (section-of-line 4))
             (is eq :a (section-of-line 5))
             (is eq nil (section-of-line 6))
             (is eq :b (section-of-line 9))
             (tuatara.defaults::list-toggle-section list :a)
             (is string= (format nil "▸ A (5)~%▾ B (1)~%  three~%    more of three~%")
                 (tuatara.buffer:buffer-string list)))
        (tuatara.buffer:kill-buffer list)))))

(define-test (buffers project-sections)
  ;; the buffers of each project under its heading, those in none last; TAB folds a section,
  ;; D on its heading kills its buffers, C-x p k those of the current buffer's project
  (with-test-directory (dir)
    (let ((one (merge-pathnames "one/" dir)) (two (merge-pathnames "two/" dir)))
      (ensure-directories-exist (merge-pathnames ".project/" one))
      (ensure-directories-exist (merge-pathnames ".git/" two))
      (dolist (file (list (merge-pathnames "a.txt" one)
                          (merge-pathnames "sub/b.txt" one)
                          (merge-pathnames "c.txt" two)))
        (alexandria:write-string-into-file "x" (ensure-directories-exist file)))
      (flet ((open-files ()
               (dolist (file (list (merge-pathnames "c.txt" two)
                                   (merge-pathnames "sub/b.txt" one)
                                   (merge-pathnames "a.txt" one)))
                 (tuatara.io:visit-file (tuatara.io:native file))))
             (lines (editor) (uiop:split-string (session-text editor) :separator '(#\Newline)))
             (live (name) (tuatara.buffer:find-buffer name)))
        (open-files)
        (multiple-value-bind (f editor) (fresh-list-session "C-x C-b" :width 120 :height 24)
          (declare (ignore f))
          (let ((lines (lines editor)))
            (true (uiop:string-prefix-p "▾ one (" (third lines)))
            (true (search "(2)" (third lines)))
            (true (find-if (lambda (l) (uiop:string-prefix-p "▾ two (" l)) lines))
            (true (find-if (lambda (l) (uiop:string-prefix-p "▾ No project" l)) lines))
            (true (search "2 projects" (car (last lines 2))))
            ;; the heading has the project's name alone; where it is shows by its files
            (is string= "▾ one (2)" (string-right-trim " " (third lines)))))
        ;; a rimu list of the project: under its heading, its directory in the last column
        (let ((tuatara-user:*rimu-preview* nil))
          (multiple-value-bind (f editor)
              (fresh-list-session (format nil
                                          "C-x d C-a C-k ~a C-j C-x C-b"
                                          (rimu-typed (namestring (merge-pathnames "sub/" one))))
                                  :width 140 :height 24)
            (declare (ignore f))
            (let ((row (find-if (lambda (l) (search "sub/" l :end2 (min 30 (length l)))) (lines editor))))
              (true row)
              (true (search (tuatara.command::abbreviated-path (tuatara.io:native (merge-pathnames "sub/" one))) row)))
            (true (search "▾ one (3)" (session-text editor))))
          (rimu-forget))
        ;; TAB on a buffer's line folds its section, its buffers hidden
        (multiple-value-bind (f editor) (fresh-list-session "C-x C-b TAB" :width 120 :height 24)
          (declare (ignore f))
          (true (uiop:string-prefix-p "▸ one (" (third (lines editor))))
          (false (search "a.txt" (session-text editor))))
        ;; the cursor goes to the folded section's heading, so a second TAB unfolds it
        (multiple-value-bind (f editor) (fresh-list-session "C-x C-b TAB TAB" :width 120 :height 24)
          (declare (ignore f))
          (true (uiop:string-prefix-p "▾ one (" (third (lines editor))))
          (true (find-if (lambda (l) (uiop:string-prefix-p "▾ two (" l)) (lines editor)))
          (is = 2 (tuatara.buffer:buffer-line-number (tuatara.buffer:find-buffer "*Buffers*") (session-point editor))))
        ;; D on the heading kills the project's buffers after asking
        (fresh-list-session "C-x C-b C-p D y e s RET" :width 120 :height 24)
        (false (live "a.txt"))
        (false (live "b.txt"))
        (true (live "c.txt"))
        ;; C-x p k from a buffer of a project
        (open-files)
        (run-keys "C-x b a . t x t RET C-x p k y e s RET" :text "" :width 120 :height 24)
        (false (live "a.txt"))
        (false (live "b.txt"))
        (true (live "c.txt"))
        (multiple-value-bind (f editor) (run-keys "C-x p k" :text "" :width 120 :height 24)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "is in no project")))
        ;; off every section of the list the message names the list's lines, not the list as a project
        (multiple-value-bind (f editor) (fresh-list-session "C-x C-b M-< C-x p k" :width 120 :height 24)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "The cursor is in no section of the list"))
          (false (tuatara.frontend.fake:fake-frame-showing f "*Buffers* is in no project")))))))

(define-test (buffers project-kept-with-the-buffer)
  ;; a buffer's project is looked for once while it stands in the same directory, again in another
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one/" dir)))
          (none (namestring (merge-pathnames "none/" dir)))
          (b (tuatara.buffer:make-buffer "project-kept" :text "")))
      (ensure-directories-exist (merge-pathnames ".git/" one))
      (ensure-directories-exist none)
      (unwind-protect
           (progn
             (setf (tuatara.buffer:buffer-local b :directory) one)
             (let ((root (tuatara.defaults::buffer-project b)))
               (true (stringp root))
               (uiop:delete-empty-directory (merge-pathnames ".git/" one))
               (is equal root (tuatara.defaults::buffer-project b)))
             (setf (tuatara.buffer:buffer-local b :directory) none)
             (is eq :none (tuatara.defaults::buffer-project b)))
        (tuatara.buffer:kill-buffer b)))))

(define-test (buffers saving-none-with-a-file-said)
  ;; s on marked buffers none of which has a file says so, in words that mean it
  (let ((a (tuatara.buffer:make-buffer "nofile-one" :text "x"))
        (b (tuatara.buffer:make-buffer "nofile-two" :text "y")))
    (unwind-protect
         (multiple-value-bind (f editor)
             (fresh-list-session "C-x C-b C-s n o f i l e - RET m m s" :width 100)
           (declare (ignore f))
           (is string= "None of them has a file" (tuatara.command:editor-message editor)))
      (tuatara.buffer:kill-buffer a)
      (tuatara.buffer:kill-buffer b))))

(define-test (buffers in-order-of-use)
  ;; the buffers used most recently first, those never shown after them, the list itself left out
  (let* ((a (tuatara.buffer:make-buffer "order-a" :text ""))
         (b (tuatara.buffer:make-buffer "order-b" :text ""))
         (c (tuatara.buffer:make-buffer "order-c" :text ""))
         (tuatara.command:*buffer-order* (list b a)))
    (unwind-protect
         (let ((order (tuatara.defaults::buffers-in-order a)))
           (is eq b (first order))
           (false (member a order))
           (true (member c order))
           (is = (1- (length tuatara.buffer:*buffers*)) (length order)))
      (dolist (x (list a b c)) (tuatara.buffer:kill-buffer x)))))

(define-test (buffers switching-list)
  ;; C-x b names the file a buffer shows, a picture's too, and keeps its columns under a long mode name
  (let ((picture (tuatara.buffer:make-buffer "pic.png" :text ""))
        (lisp (tuatara.buffer:make-buffer "long-mode" :text "")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local picture :viewed-file) "/nowhere/pictures/pic.png"
                 (tuatara.buffer:buffer-local picture :mode-name) "Org"
                 (tuatara.buffer:buffer-local lisp :mode-name) "Lisp Interaction Long")
           (let* ((f (run-keys "C-x b" :text "" :width 140 :height 20))
                  (screen (tuatara.frontend.fake:fake-frame-with f "/nowhere/pictures/pic.png"))
                  (picture-row (and screen (find "/nowhere/pictures/pic.png" screen :test #'search)))
                  (lisp-row (and screen (find "Lisp Interaction Long" screen :test #'search))))
             (true picture-row)
             (true lisp-row)
             (when (and picture-row lisp-row)
               (is = (search "Org" picture-row) (search "Lisp Interaction Long" lisp-row)))))
      (tuatara.buffer:kill-buffer picture)
      (tuatara.buffer:kill-buffer lisp))))

(define-test (buffers section-titles-as-named)
  ;; a project's directory named with *, ? or \ is titled as it is named, not read as a pattern
  (is string= "a*b" (tuatara.defaults::buffer-section-title "/work/a*b/"))
  (is string= "back\\slash [old]" (tuatara.defaults::buffer-section-title "/work/back\\slash [old]/"))
  (is string= "notes" (tuatara.defaults::buffer-section-title "/work/notes/")))

(define-test (buffers marks-named-as-shown)
  ;; the help of the lists says the mark they show: > for marked (LIST-MARK-SIGN), never *
  (is string= ">" (tuatara.defaults::list-mark-sign :marked))
  (dolist (text (list (documentation 'tuatara.defaults::*buffers-columns* 'variable)
                      (documentation 'tuatara.defaults::buffer-manager 'function)
                      (documentation 'tuatara.defaults::*auto-saves-columns* 'variable)
                      (documentation 'tuatara.defaults::bookmark-manager 'function)
                      (documentation 'tuatara.defaults::*trash-columns* 'variable)))
    (true text)
    (false (and text (or (search "(* marked" text) (search "(* or D" text) (search "marks (*" text))) "~a" text)))

(define-test (buffers sections-within-sections)
  ;; a section may hold sections: each heading set in under its own, folded on its own, hidden with the one
  ;; holding it, which counts what they hold; point on a line hidden goes to the outermost folded heading
  (let ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "sections within sections") :text "")))
    (labels ((draw (buffer)
               (multiple-value-bind (entries pieces)
                   (tuatara.defaults::sectioned-pieces
                    buffer '((:a :sections ((:a . 1) "one" "two") ((:a . 2) "three")) (:b "four"))
                    (lambda (section) (if (consp section) (format nil "A~d" (cdr section)) (string section)))
                    (lambda (member section) (declare (ignore section)) (list (format nil "  ~a~%" member))))
                 (tuatara.defaults::render-pieces buffer pieces :entries entries :redraw #'draw)))
             (text () (tuatara.buffer:buffer-string list))
             (goto (line) (setf (tuatara.buffer:buffer-point list) (tuatara.buffer:buffer-goto-line list line)))
             (line () (tuatara.buffer:buffer-line-number list (tuatara.buffer:buffer-point list))))
      (unwind-protect
           (progn
             (draw list)
             (is string= (format nil "▾ A (3)~%  ▾ A1 (2)~%    one~%    two~%~%  ▾ A2 (1)~%    three~%~%▾ B (1)~%  four~%")
                 (text))
             (goto 6)
             (is equal '(:a . 2) (tuatara.defaults::list-section-at list))
             (is equal '(:section (:a . 2) :a)
                 (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 5)))
             ;; an inner section folds on its own
             (tuatara.defaults::list-toggle-section list '(:a . 1))
             (is string= (format nil "▾ A (3)~%  ▸ A1 (2)~%  ▾ A2 (1)~%    three~%~%▾ B (1)~%  four~%") (text))
             ;; the outer folded hides them, point on a line of theirs going to its heading
             (goto 3)
             (is equal '(:a . 2) (tuatara.defaults::list-section-at list))
             (tuatara.defaults::fold-list-sections list (cons :a (tuatara.defaults::list-folded list)))
             (is string= (format nil "▸ A (3)~%▾ B (1)~%  four~%") (text))
             (is = 0 (line))
             ;; unfolded again, the inner keeps its fold
             (tuatara.defaults::list-toggle-section list :a)
             (is string= (format nil "▾ A (3)~%  ▸ A1 (2)~%  ▾ A2 (1)~%    three~%~%▾ B (1)~%  four~%") (text))
             ;; every section, inner ones too, folded and unfolded together
             (is equal '(:a (:a . 1) (:a . 2) :b) (tuatara.buffer:buffer-local list 'tuatara.defaults::list-sections))
             (is equal '("one" "two" "three") (tuatara.defaults::section-members
                                               '((:a :sections ((:a . 1) "one" "two") ((:a . 2) "three"))) :a))
             (is equal '("three") (tuatara.defaults::section-members
                                   '((:a :sections ((:a . 1) "one" "two") ((:a . 2) "three"))) '(:a . 2))))
        (tuatara.buffer:kill-buffer list)))))

(define-test (buffers marks-kept-within-sections)
  ;; a table in sections within sections keeps the marks of their members over a redraw and a fold
  (let ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "marks within sections") :text ""))
        (columns '((" M" :width 2) ("Name"))))
    (labels ((draw (buffer)
               (tuatara.defaults::render-table-list
                buffer columns '((:a :sections ((:a . 1) "one" "two") ((:a . 2) "three")) (:b "four"))
                (lambda (item mark section)
                  (declare (ignore section))
                  (list (tuatara.defaults::list-mark-sign mark) item))
                :sections t :section-title (lambda (section) (princ-to-string section)) :redraw #'draw :point :keep))
             (row (name)
               (find-if (lambda (line) (search name line))
                        (uiop:split-string (tuatara.buffer:buffer-string list) :separator '(#\Newline)))))
      (unwind-protect
           (progn
             (draw list)
             (tuatara.defaults::set-entry-mark list "three" :marked)
             (tuatara.defaults::set-entry-mark list "four" :deletion)
             (draw list)
             (true (uiop:string-prefix-p "    >" (row "three")))
             (is eq :marked (tuatara.defaults::entry-mark list "three"))
             (is eq :deletion (tuatara.defaults::entry-mark list "four"))
             (tuatara.defaults::list-toggle-section list :a)
             (false (row "three"))
             (tuatara.defaults::list-toggle-section list :a)
             (true (uiop:string-prefix-p "    >" (row "three")))
             (is eq :marked (tuatara.defaults::entry-mark list "three")))
        (tuatara.buffer:kill-buffer list)))))

;; a large table is made a piece at a time between keys: its first rows shown at once, then the whole table,
;; as it reads drawn at once, each row asked once, a mark given meanwhile kept, a fold meanwhile drawing it
;; afresh
(define-test (buffers large-table-made-between-keys)
  (let ((columns '((" M" :width 2) ("Name" :width 8) ("Size" :width 5 :right t)))
        (items (loop for s below 12 collect (cons s (loop for k below 6 collect (format nil "r~d-~d" s k)))))
        (asked 0) (list nil) (whole nil) (head-text nil) (asked-at-once 0) (filling-at-once nil)
        (asked-whole 0))
    (labels ((draw (buffer &optional (point :first-entry))
               (tuatara.defaults::render-table-list
                buffer columns items
                (lambda (item mark section)
                  (incf asked)
                  (list (tuatara.defaults::list-mark-sign mark) (cons item :bold) (princ-to-string section)))
                :sections t :section-title (lambda (s) (format nil "section ~d" s))
                :section-detail (lambda (s) (format nil "detail of ~d" s))
                :point point :refill (lambda (buffer) (draw buffer :keep))))
             (fresh (name)
               (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name name) :text "")))
                 (tuatara.modes:set-major-mode buffer 'tuatara.defaults::sectioned-list-mode)
                 buffer))
             (settle ()
               (loop repeat 2000 while (tuatara.defaults::table-filling-p list)
                     do (tuatara.defaults::table-fill-tick tuatara.command:*editor*)
                        (sleep 0.001) (tuatara.runtime:take-in-jobs))))
      (let ((tuatara.defaults::*table-list-rows-at-once* 20) (tuatara.defaults::*table-list-head* 10))
        (run-keys (list (lambda ()
                          (setf list (fresh "large table"))
                          (tuatara.command:show-buffer list)
                          (draw list)
                          (setf asked-at-once asked filling-at-once (tuatara.defaults::table-filling-p list)
                                head-text (tuatara.buffer:buffer-string list)))
                        :tick
                        (lambda ()
                          (settle)
                          (setf asked-whole asked)
                          (setf whole (fresh "large table drawn at once"))
                          (let ((tuatara.defaults::*table-list-rows-at-once* 10000)) (draw whole))
                          (is string= (tuatara.buffer:buffer-string whole) (tuatara.buffer:buffer-string list))
                          (is equal (tuatara.defaults::made-spans-list whole) (tuatara.defaults::made-spans-list list))
                          (is equal (tuatara.buffer:buffer-local whole 'tuatara.defaults::list-sections)
                              (tuatara.buffer:buffer-local list 'tuatara.defaults::list-sections))
                          (let ((entries (tuatara.buffer:buffer-local list 'tuatara.defaults::list-entries)))
                            (is equal "r3-2" (tuatara.defaults::list-table-cell
                                              list (find "r3-2" entries :test #'equal
                                                                        :key (lambda (entry)
                                                                               (and (consp entry) (second entry))))
                                              1)))
                          ;; a mark given while it is made again is shown once it is whole
                          (draw list :keep)
                          (true (tuatara.defaults::table-filling-p list))
                          (tuatara.defaults::set-entry-mark list "r11-5" :marked)
                          (tuatara.defaults::redraw-table-rows list '("r11-5"))
                          (settle)
                          (true (search ">  r11-5" (tuatara.buffer:buffer-string list)))
                          ;; a section folded while it is made again: drawn afresh, folded
                          (draw list :keep)
                          (tuatara.defaults::list-toggle-section list 7)
                          (settle)
                          (false (search "r7-0" (tuatara.buffer:buffer-string list)))
                          (true (search "r8-0" (tuatara.buffer:buffer-string list)))))
                  :width 60 :height 20))
      (true filling-at-once)
      (true (<= asked-at-once 10) "~d rows asked at once" asked-at-once)
      ;; the first rows shown at once are not asked again for the whole table
      (is = 72 asked-whole)
      (true (search "r0-0" head-text))
      (false (search "r11-5" head-text))
      (dolist (buffer (list list whole)) (when buffer (tuatara.buffer:kill-buffer buffer))))))

;; a large table whose rows' function fails on a row stops being made there, said once, never asked again;
;; one drawn again while its text is being made has that job stopped
(define-test (buffers large-table-failing-and-dropped)
  (let ((columns '(("Name" :width 8))) (asked 0) (failed nil) (old-job nil) (list nil))
    (labels ((draw (buffer fail)
               (tuatara.defaults::render-table-list
                buffer columns (loop for i below 60 collect (format nil "r~d" i))
                (lambda (item mark section)
                  (declare (ignore mark section))
                  (incf asked)
                  (when (and fail (string= item "r40")) (error "no cells for r40"))
                  (list item))))
             (ticks (n)
               (loop repeat n do (tuatara.defaults::table-fill-tick tuatara.command:*editor*))))
      (let ((tuatara.defaults::*table-list-rows-at-once* 20) (tuatara.defaults::*table-list-head* 10))
        (run-keys (list (lambda ()
                          (setf list (tuatara.buffer:make-buffer "*failing table*" :text ""))
                          (tuatara.modes:set-major-mode list 'tuatara.defaults::marked-list-mode)
                          (with-messages-said (said)
                            (draw list t)
                            (ticks 5)
                            (let ((after asked))
                              (ticks 5)
                              (setf failed (list (tuatara.defaults::table-filling-p list) (= after asked)
                                                 (count-matches "no cells for r40" (said))))))
                          ;; drawn afresh, then again while its text is being made: the first job stopped
                          (draw list nil)
                          (loop repeat 100 until (tuatara.defaults::table-fill-job
                                                   (tuatara.buffer:buffer-local list 'tuatara.defaults::table-fill))
                                do (ticks 1))
                          (setf old-job (tuatara.defaults::table-fill-job
                                         (tuatara.buffer:buffer-local list 'tuatara.defaults::table-fill)))
                          (draw list nil)))
                  :width 60 :height 20)
        (destructuring-bind (filling same said) failed
          (false filling)
          (true same "the failing row asked again")
          (is = 1 said))
        (true old-job)
        (true (car (tuatara.runtime:job-cancel old-job)) "the dropped fill's job asked to stop")
        (tuatara.buffer:kill-buffer list)))))

(define-test (buffers list-table-cells-made-when-asked-for)
  ;; a list's cells given by a function: asked for an entry once, its first cell looked at; NIL for one with none,
  ;; asked for once too
  (let ((list (tuatara.buffer:make-buffer "cells later")) (asked '()))
    (tuatara.defaults::keep-list-table list #("Name" "Size")
                                       (lambda (entry)
                                         (push entry asked)
                                         (and (stringp entry) (vector entry (princ-to-string (length entry)))))
                                       #("first" "5"))
    (is equal '(("Name" 0 "first") ("Size" 1 "5")) (tuatara.defaults::list-table-columns list))
    (is equal '() asked)
    (let ((entry "second"))
      (is equal "6" (tuatara.defaults::list-table-cell list entry 1))
      (is equal "second" (tuatara.defaults::list-table-cell list entry 0))
      (is equal nil (tuatara.defaults::list-table-cell list entry 2))
      (is equal (list entry) asked)
      (is equal nil (tuatara.defaults::list-table-cell list :heading 0))
      (is equal nil (tuatara.defaults::list-table-cell list :heading 1))
      (is equal (list :heading entry) asked))
    (tuatara.defaults::keep-list-table list nil nil nil)
    (is equal nil (tuatara.defaults::list-table-columns list))
    (is equal nil (tuatara.defaults::list-table-cell list "second" 0))
    (tuatara.buffer:kill-buffer list)))

;; a list redrawn row by row reads, and shows its faces, as it would drawn whole
(define-test (buffers table-rows-redrawn-in-place)
  (let ((labels (make-hash-table :test 'equal)) (made 0)
        (columns '((" M" :width 2) ("Name" :width 8) ("Labels")))
        (lists '()))
    (labels ((draw (buffer)
               (tuatara.defaults::render-table-list
                buffer columns '((:a :sections ((:a . 1) "one" "two") ((:a . 2) "three")) (:b "four" "five"))
                (lambda (item mark section)
                  (declare (ignore section))
                  (incf made)
                  (list (tuatara.defaults::list-mark-sign mark) (cons item :bold)
                        (cons (gethash item labels "") :warning)))
                :sections t :section-title #'princ-to-string :redraw #'draw :point :keep))
             (fresh (&optional marked)
               (let ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "rows drawn whole")
                                                         :text "")))
                 (push buffer lists)
                 (tuatara.modes:set-major-mode buffer 'tuatara.defaults::sectioned-list-mode)
                 (dolist (key marked) (tuatara.defaults::set-entry-mark buffer key :marked))
                 (draw buffer)
                 buffer))
             (same (list &optional marked)
               (let ((whole (fresh marked)))
                 (is string= (tuatara.buffer:buffer-string whole) (tuatara.buffer:buffer-string list))
                 (is equal (tuatara.defaults::made-spans-list whole) (tuatara.defaults::made-spans-list list)))))
      (unwind-protect
           (let ((list (fresh)))
             (setf (gethash "two" labels) "work, later, someday")
             (tuatara.defaults::redraw-table-rows list '("two"))
             (same list)
             (setf (gethash "two" labels) "" (gethash "five" labels) "x")
             (tuatara.defaults::redraw-table-rows list '("two" "five"))
             (same list)
             (is string= "x" (tuatara.defaults::list-table-cell list "five" 2))
             ;; a row made again as long as its spans were: those kept moved where they are, none copied
             (setf (gethash "two" labels) "ab")
             (tuatara.defaults::redraw-table-rows list '("two"))
             (let* ((made (tuatara.buffer:buffer-local list 'tuatara.defaults::made-spans))
                    (data (tuatara.defaults::made-spans-spans made))
                    (text (tuatara.buffer:buffer-string list))
                    (three (tuatara.text:string-octet-length text :end (search "three" text)))
                    (later (remove-if (lambda (span) (< (first span) three)) (tuatara.defaults::made-spans-list list)))
                    (count (tuatara.defaults::made-spans-count made)))
               (setf (gethash "two" labels) "abcd")
               (tuatara.defaults::redraw-table-rows list '("two"))
               (same list)
               (let ((after (tuatara.buffer:buffer-local list 'tuatara.defaults::made-spans)))
                 (is eq made after)
                 (is eq data (tuatara.defaults::made-spans-spans after))
                 (is = count (tuatara.defaults::made-spans-count after))
                 (true (plusp (length later)))
                 (true (every (lambda (span) (find span (tuatara.defaults::made-spans-list list) :test #'eq)) later)
                       "the spans after the row are the ones kept, moved")))
             ;; a mark makes the one row again, not the list
             (let ((text (tuatara.buffer:buffer-string list)))
               (setf (tuatara.buffer:buffer-point list)
                     (tuatara.text:string-octet-length text :end (search "four" text))))
             (setf made 0)
             (tuatara.defaults::mark-entries (tuatara.defaults::buffer-major-mode list) list :marked 1)
             (is = 1 made)
             (is eq :marked (tuatara.defaults::entry-mark list "four"))
             (same list '("four")))
        (mapc #'tuatara.buffer:kill-buffer lists)))))

(define-test (buffers sections-of-one-level-as-before)
  ;; a list of one level is drawn as it always was, piece by piece, its entries the same
  (let ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "one level") :text "")))
    (unwind-protect
         (multiple-value-bind (entries pieces)
             (tuatara.defaults::sectioned-pieces list '((:a "one" "two") (:b "three"))
                                                 #'string-downcase
                                                 (lambda (member section)
                                                   (declare (ignore section))
                                                   (list (format nil "  ~a~%" member))))
           (is equal '((:section :a) (:member "one" :a) (:member "two" :a) nil (:section :b) (:member "three" :b))
               entries)
           (is equal (list '("▾ a (2)" . :heading) (string #\Newline) (format nil "  one~%") (format nil "  two~%")
                           (string #\Newline) '("▾ b (1)" . :heading) (string #\Newline) (format nil "  three~%"))
               pieces)
           (is equal '(:a :b) (tuatara.buffer:buffer-local list 'tuatara.defaults::list-sections))
           (is equal '() (tuatara.buffer:buffer-local list 'tuatara.defaults::list-section-parents)))
      (tuatara.buffer:kill-buffer list))))

;;; A daemon's list: a group for each client, a section for each project within

(defun as-daemon-client (client others)
  "A step of RUN-KEYS making its editor one running in the background (its
idle frontend another fake one), its frame CLIENT's, CLIENT and OTHERS among
its clients. The buffer shown stays every client's, as those a daemon has
before its first client do."
  (lambda ()
    (let ((editor tuatara.command:*editor*))
      (tuatara.command:keep-for-every-client (list (tuatara.command:selected-window-buffer editor)))
      (setf (tuatara.command:editor-idle-frontend editor) (tuatara.frontend.fake:make-fake-frontend)
            (tuatara.command:editor-clients editor)
            (append (tuatara.command:editor-clients editor) (cons client others))
            (tuatara.command:frame-client (tuatara.command::editor-frame editor)) client))))

(defun call-with-two-clients-projects (function)
  "Call FUNCTION with a function that opens the files of two projects, one
and two, for two clients of a daemon (a.txt, b.txt of one and c.txt of two
client 2's, d.txt and e.txt of one client 3's), the two clients, and the
root of project one. The files' buffers are killed after, no client left to
end."
  (with-test-directory (dir)
    (let ((one (merge-pathnames "one/" dir)) (two (merge-pathnames "two/" dir))
          (c2 (tuatara.command:make-client :number 2 :remote t))
          (c3 (tuatara.command:make-client :number 3 :remote t))
          (tuatara.defaults::*clients-without-buffers* '())
          (tuatara.defaults::*client-chosen-to-keep* nil))
      (ensure-directories-exist (merge-pathnames ".git/" one))
      (ensure-directories-exist (merge-pathnames ".git/" two))
      (flet ((open-files ()
               (loop for (directory name client) in (list (list one "a.txt" c2) (list one "b.txt" c2)
                                                       (list two "c.txt" c2) (list one "d.txt" c3)
                                                       (list one "e.txt" c3))
                     for path = (merge-pathnames name directory)
                     do (unless (probe-file path) (alexandria:write-string-into-file "x" path))
                        (let ((b (or (tuatara.buffer:find-buffer name)
                                     (tuatara.io:visit-file (tuatara.io:native path)))))
                          (setf (tuatara.buffer:buffer-local b :clients) (list client))))))
        (open-files)
        (funcall function #'open-files c2 c3
                 (tuatara.defaults::buffer-project (tuatara.buffer:find-buffer "a.txt")))))))

(define-test (buffers client-groups-hold-projects)
  ;; in a daemon's list each client's group holds a section for each project, set in under it; a client
  ;; whose buffers are all in one project shows them straight under its heading
  (call-with-two-clients-projects
   (lambda (open-files c2 c3 one)
     (declare (ignore open-files))
     (let ((sections nil))
       (multiple-value-bind (f editor)
           (fresh-list-session (list (as-daemon-client c2 (list c3)) "C-x C-b"
                                     (lambda ()
                                       (setf sections (tuatara.defaults::buffer-sections
                                                       (tuatara.defaults::buffers-in-order
                                                        (tuatara.command:current-buffer))))
                                       (tuatara.defaults::list-toggle-section (tuatara.command:current-buffer) c3)))
                               :width 120 :height 30)
         (declare (ignore f))
         (let* ((lines (uiop:split-string (session-text editor) :separator '(#\Newline)))
                (mine (position-if (lambda (l) (uiop:string-prefix-p "▾ This client: client 2" l)) lines))
                (other (position-if (lambda (l) (uiop:string-prefix-p "▾ client 3" l)) lines)))
           (true mine)
           (true other)
           (when (and mine other)
             (is string= "  ▾ one (2)" (string-right-trim " " (find-if (lambda (l) (search "▾ one" l)) lines)))
             (true (find-if (lambda (l) (uiop:string-prefix-p "  ▾ two (1)" l)) lines))
             (true (< mine (position-if (lambda (l) (search "▾ one" l)) lines) other))
             ;; client 3's buffers straight under its heading
             (true (search "d.txt" (concatenate 'string (nth (1+ other) lines) (nth (+ 2 other) lines))))
             (false (find-if (lambda (l) (search "▾ one" l)) lines :start other)))))
       ;; the groups as BUFFER-SECTIONS gives them: client 2's holds a section for each project, keyed by
       ;; the client and the root; client 3's its buffers
       (let ((mine (assoc c2 sections)) (other (assoc c3 sections)))
         (is eq :sections (second mine))
         (true (find (cons c2 one) (cddr mine) :key #'car :test #'equal))
         (is = 2 (length (cddr mine)))
         (is equal '("d.txt" "e.txt")
             (sort (mapcar #'tuatara.buffer:buffer-name (cdr other)) #'string<)))))))

(define-test (buffers project-of-a-client-killed)
  ;; D on a project's heading within a client's group kills that client's buffers of the project alone;
  ;; C-x p k from a file does the same, and C-u C-x p k kills the project's buffers of every client,
  ;; asking with how many each has
  (call-with-two-clients-projects
   (lambda (open-files c2 c3 one)
     (flet ((live (name) (tuatara.buffer:find-buffer name)))
       (fresh-list-session (list (as-daemon-client c2 (list c3)) "C-x C-b"
                                 (lambda ()
                                   (tuatara.defaults::list-goto-entry (tuatara.command:current-buffer)
                                                                      (list :section (cons c2 one) c2)))
                                 "D y e s RET")
                           :width 120 :height 30)
       (false (live "a.txt"))
       (false (live "b.txt"))
       (true (live "c.txt"))
       (true (live "d.txt"))
       (true (live "e.txt"))
       ;; from a file of the project: this client's alone
       (funcall open-files)
       (run-keys (list (as-daemon-client c2 (list c3)) "C-x b a . t x t RET C-x p k y e s RET")
                 :text "" :width 120 :height 24)
       (false (live "a.txt"))
       (false (live "b.txt"))
       (true (live "d.txt"))
       ;; with C-u, every client's, the question saying how many each has
       (funcall open-files)
       (let ((f (run-keys (list (as-daemon-client c2 (list c3)) "C-x b a . t x t RET C-u C-x p k y e s RET")
                          :text "" :width 120 :height 24)))
         (true (tuatara.frontend.fake:fake-frame-showing f "Kill 4 buffers of one?"))
         (true (tuatara.frontend.fake:fake-frame-showing f "2 of client 2"))
         (true (tuatara.frontend.fake:fake-frame-showing f "2 of client 3")))
       (dolist (name '("a.txt" "b.txt" "d.txt" "e.txt")) (false (live name) "~a killed" name))
       (true (live "c.txt"))
       ;; without a daemon C-u is as without it: every buffer of the project
       (funcall open-files)
       (dolist (name '("a.txt" "b.txt" "c.txt" "d.txt" "e.txt"))
         (setf (tuatara.buffer:buffer-local (live name) :clients) nil))
       (run-keys "C-x b a . t x t RET C-u C-x p k y e s RET" :text "" :width 120 :height 24)
       (dolist (name '("a.txt" "b.txt" "d.txt" "e.txt")) (false (live name) "~a killed" name))
       (true (live "c.txt"))))))

(defun buffer-row-text (b &optional mark)
  "The line the buffer list shows for the buffer B marked MARK, as a section
at the top shows it, without its line end."
  (string-right-trim '(#\Newline)
                     (tuatara.defaults::pieces-text
                      (tuatara.defaults::table-row-pieces tuatara.defaults::*buffers-columns*
                                                          (tuatara.defaults::buffer-cells b mark)))))

(define-test (buffers rows-start-under-their-heading)
  ;; a section's rows start under the text of its heading, at any depth: without a daemon two columns in,
  ;; under a project's heading in a daemon's client group four
  (call-with-two-clients-projects
   (lambda (open-files c2 c3 one)
     (declare (ignore open-files one))
     (flet ((lines (editor) (uiop:split-string (session-text editor) :separator '(#\Newline)))
            (a () (tuatara.buffer:find-buffer "a.txt")))
       ;; one level, no daemon: the row two columns in, under the heading's text
       (dolist (name '("a.txt" "b.txt" "c.txt" "d.txt" "e.txt"))
         (setf (tuatara.buffer:buffer-local (tuatara.buffer:find-buffer name) :clients) nil))
       (multiple-value-bind (f editor) (fresh-list-session "C-x C-b" :width 120 :height 30)
         (declare (ignore f))
         (let ((lines (lines editor)))
           (true (find "▾ one (4)" lines :test #'string= :key (lambda (l) (string-right-trim " " l))))
           ;; the titles over the columns set in as the rows are, a row's first cell under its heading's text
           (true (uiop:string-prefix-p "   MR " (first lines)))
           (true (find (concatenate 'string "  " (buffer-row-text (a))) lines :test #'string=))))
       ;; in a daemon: the heading of a project two columns in, its rows under its text
       (setf (tuatara.buffer:buffer-local (a) :clients) (list c2))
       (dolist (name '("b.txt" "c.txt"))
         (setf (tuatara.buffer:buffer-local (tuatara.buffer:find-buffer name) :clients) (list c2)))
       (dolist (name '("d.txt" "e.txt"))
         (setf (tuatara.buffer:buffer-local (tuatara.buffer:find-buffer name) :clients) (list c3)))
       (multiple-value-bind (f editor)
           (fresh-list-session (list (as-daemon-client c2 (list c3)) "C-x C-b") :width 120 :height 30)
         (declare (ignore f))
         (let* ((lines (lines editor))
                (heading (position "  ▾ one (2)" lines :test #'string= :key (lambda (l) (string-right-trim " " l)))))
           (true heading)
           (when heading
             (true (find (concatenate 'string "    " (buffer-row-text (a))) lines :test #'string= :start heading)
                   "~{~a~%~}" lines))))))))

(define-test (buffers indented-row-marked-and-visited)
  ;; a row set in under a project's heading is marked and opened as any row, its mark shown in its own column
  (call-with-two-clients-projects
   (lambda (open-files c2 c3 one)
     (declare (ignore open-files))
     (let ((a (tuatara.buffer:find-buffer "a.txt")) (indent nil) (marked nil) (row nil))
       (multiple-value-bind (f editor)
           (fresh-list-session (list (as-daemon-client c2 (list c3)) "C-x C-b"
                                     (lambda ()
                                       (let ((list (tuatara.command:current-buffer)))
                                         (tuatara.defaults::list-goto-entry list (list :member a (cons c2 one)))
                                         (setf indent (tuatara.defaults::row-indent
                                                       list (tuatara.buffer:buffer-point list)))))
                                     "m"
                                     (lambda ()
                                       (let ((list (tuatara.command:current-buffer)))
                                         (setf marked (tuatara.defaults::entry-mark list a)
                                               row (find-if (lambda (l) (search "a.txt" l))
                                                            (uiop:split-string (tuatara.buffer:buffer-string list)
                                                                               :separator '(#\Newline))))
                                         (tuatara.defaults::list-goto-entry list (list :member a (cons c2 one)))))
                                     "RET")
                               :width 120 :height 30)
         (declare (ignore f))
         (is = 2 indent)
         (is eq :marked marked)
         (is string= (concatenate 'string "    " (buffer-row-text a :marked)) row)
         (is string= "a.txt" (current-name editor)))))))

(define-test (buffers every-clients-group-stays-one)
  ;; the buffers every client is offered stay in one group, whatever projects they are in
  (call-with-two-clients-projects
   (lambda (open-files c2 c3 one)
     (declare (ignore open-files one))
     (dolist (name '("a.txt" "c.txt"))
       (setf (tuatara.buffer:buffer-local (tuatara.buffer:find-buffer name) :clients) nil))
     (let ((sections nil))
       (multiple-value-bind (f editor)
           (fresh-list-session (list (as-daemon-client c2 (list c3)) "C-x C-b"
                                     (lambda ()
                                       (setf sections (tuatara.defaults::buffer-sections
                                                       (tuatara.defaults::buffers-in-order
                                                        (tuatara.command:current-buffer))))))
                               :width 120 :height 30)
         (declare (ignore f))
         (let* ((lines (uiop:split-string (session-text editor) :separator '(#\Newline)))
                (everyone (position-if (lambda (l) (uiop:string-prefix-p "▾ Every client's" l)) lines)))
           (true everyone)
           (when everyone
             (false (find-if (lambda (l) (search "  ▾ " l)) lines :start everyone)))))
       (let ((group (cdr (assoc :everyone sections))))
         (false (eq :sections (first group)))
         (true (member "a.txt" group :key #'tuatara.buffer:buffer-name :test #'string=))
         (true (member "c.txt" group :key #'tuatara.buffer:buffer-name :test #'string=)))))))

(defun rows-showing-p (frontend text)
  "True when a row of FRONTEND's last frame holds TEXT."
  (loop for row below (length (tuatara.frontend.fake::fake-screen frontend))
          thereis (search text (tuatara.frontend.fake:fake-screen-line frontend row))))

(define-modal-test (buffers mode-line-counts-the-marks)
  ;; the mode line says how many entries are marked, and how many for deletion, while any are
  (let ((f (fresh-list-session "C-x C-b m" :width 100)))
    (true (rows-showing-p f " 1 marked ")))
  (let ((f (fresh-list-session "C-x C-b m d" :width 100)))
    (true (rows-showing-p f " 1 marked, 1 for deletion ")))
  (let ((f (fresh-list-session "C-x C-b d" :width 100)))
    (true (rows-showing-p f " 1 for deletion "))
    (false (rows-showing-p f " marked")))
  (let ((f (fresh-list-session "C-x C-b m U" :width 100)))
    (false (rows-showing-p f " 1 marked ")))
  (let ((f (fresh-list-session "C-x C-b" :width 100)))
    (false (rows-showing-p f " marked"))))

(define-modal-test (buffers mode-line-count-costs-nothing-unchanged)
  ;; the count is made when marks change, not at each drawing of the mode line
  (fresh-list-session "C-x C-b m" :width 100)
  (let ((list (tuatara.buffer:find-buffer "*Buffers*")))
    (tuatara.defaults::list-marks-mode-line nil list)
    (let ((consed (loop repeat 5
                        minimize (let ((before (bytes-consed)))
                                   (dotimes (i 1000) (tuatara.defaults::list-marks-mode-line nil list))
                                   (- (bytes-consed) before)))))
      (true (< consed 1024) "~:d octets for a thousand mode lines" consed))))

(define-test (buffers key-made-of-nothing)
  ;; while nothing the buffer list shows changes, working out whether it did makes nothing; a change gives
  ;; another key
  (fresh-list-session "C-x C-b" :width 100 :height 20)
  (let* ((list (tuatara.buffer:find-buffer "*Buffers*"))
         (other (tuatara.buffer:make-buffer "key-made-of-nothing" :text "x")))
    (unwind-protect
         (let ((key (tuatara.defaults::buffers-key list)))
           (is eql key (tuatara.defaults::buffers-key list))
           (is = 0 (loop repeat 5
                         minimize (let ((before (bytes-consed)))
                                    (dotimes (i 100) (tuatara.defaults::buffers-key list))
                                    (- (bytes-consed) before))))
           (tuatara.buffer:buffer-insert other 1 "y")
           (isnt eql key (tuatara.defaults::buffers-key list) "a size changed")
           (let ((key (tuatara.defaults::buffers-key list)))
             (tuatara.buffer:kill-buffer other)
             (isnt eql key (tuatara.defaults::buffers-key list) "a buffer killed")))
      (when (tuatara.buffer:live-buffer-p other) (tuatara.buffer:kill-buffer other))
      (tuatara.buffer:kill-buffer list))))

(define-test (buffers key-holds-the-client-drawn-for)
  ;; in an editor running in the background, the list drawn for another client is drawn again: its own group
  ;; first, under "This client:"
  (let* ((tuatara.command:*editor* (nth-value 1 (fresh-list-session "C-x C-b" :width 100 :height 20)))
         (list (tuatara.buffer:find-buffer "*Buffers*"))
         (other (tuatara.command:make-client :number 3 :remote t))
         (client (tuatara.command:make-client :number 2 :remote t)))
    (unwind-protect
         (with-functions-replaced ((tuatara.defaults::client-groups-p (constantly t))
                                   (tuatara.command:current-client (lambda (&optional editor)
                                                                     (declare (ignore editor))
                                                                     client)))
           (let ((key (tuatara.defaults::buffers-key list)))
             (is eql key (tuatara.defaults::buffers-key list))
             (setf client other)
             (isnt eql key (tuatara.defaults::buffers-key list) "another client")))
      (tuatara.buffer:kill-buffer list))))

(define-test (buffers save-some-asks-in-short)
  ;; M-x save-some-buffers asks how many, short, the files named beside the question; n saves none
  (with-test-directory (dir)
    (let ((a (namestring (merge-pathnames "first.txt" dir)))
          (b (namestring (merge-pathnames "second.txt" dir)))
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "one" a)
      (alexandria:write-string-into-file "two" b)
      (unwind-protect
           (let ((f (run-keys (format nil "x C-x C-f C-a C-k ~a RET x M-x ~a RET n" (rimu-typed b)
                                      (rimu-typed "save-some-buffers"))
                              :file a :width 100 :height 20)))
             (true (tuatara.frontend.fake:fake-frame-showing f "Save the 2 changed files? (y or n)"))
             (true (tuatara.frontend.fake:fake-frame-showing f (tuatara.defaults::abbreviated-path a)))
             (false (tuatara.frontend.fake:fake-frame-showing f "files: first.txt"))
             (is string= "one" (alexandria:read-file-into-string a)))
        (dolist (buffer (copy-list tuatara.buffer:*buffers*))
          (when (tuatara.buffer:buffer-file buffer) (tuatara.buffer:kill-buffer buffer)))))))

(defun call-with-wheel-buffers (function &rest names)
  "Call FUNCTION with buffers made for NAMES and an empty buffer wheel, killing the buffers afterwards."
  (let ((tuatara.defaults::*buffer-wheels* '())
        (buffers (mapcar #'tuatara.buffer:make-buffer names)))
    (unwind-protect (apply function buffers)
      (dolist (b buffers) (when (tuatara.buffer:live-buffer-p b) (tuatara.buffer:kill-buffer b))))))

(define-test (buffers wheel-cycles-in-order-and-wraps)
  (call-with-wheel-buffers
   (lambda (a b c d)
     (declare (ignore a b c d))
     (flet ((after (keys) (current-name (nth-value 1 (run-keys keys :text "" :width 60)))))
       ;; added in the order wa, wc, wb: the wheel goes in that order, and round
       (run-keys "C-x b w a RET C-x C C-x b w c RET C-x C C-x b w b RET C-x C" :text "" :width 60)
       (is equal '("wa" "wc" "wb") (mapcar #'tuatara.buffer:buffer-name (tuatara.defaults::buffer-wheel nil)))
       (is string= "wc" (after "C-x b w a RET C-x B"))
       (is string= "wb" (after "C-x b w a RET C-x B C-x B"))
       (is string= "wa" (after "C-x b w a RET C-x B C-x B C-x B"))
       ;; B alone goes on right after C-x B, until another key
       (is string= "wa" (after "C-x b w a RET C-x B B B"))
       (is string= "wb" (after "C-x b w a RET C-x B B"))
       ;; from a buffer that is not on the wheel, the first
       (is string= "wa" (after "C-x b w d RET C-x B"))))
   "wa" "wb" "wc" "wd"))

(define-test (buffers wheel-empty-says-so)
  (call-with-wheel-buffers
   (lambda (a)
     (declare (ignore a))
     (multiple-value-bind (f editor) (run-keys "C-x b w a RET C-x B" :text "" :width 60)
       (is string= "wa" (current-name editor))
       (true (tuatara.frontend.fake:fake-frame-showing f "The buffer wheel is empty"))))
   "wa"))

(define-test (buffers wheel-add-remove-and-killed)
  (call-with-wheel-buffers
   (lambda (a b)
     ;; C-x C puts the buffer on the wheel, and again takes it off
     (run-keys "C-x b w a RET C-x C C-x b w b RET C-x C" :text "" :width 60)
     (is equal (list a b) (tuatara.defaults::buffer-wheel nil))
     (run-keys "C-x b w a RET C-x C" :text "" :width 60)
     (is equal (list b) (tuatara.defaults::buffer-wheel nil))
     ;; putting on one that is on it, or taking off one that is not, changes nothing
     (run-keys "C-x b w b RET M-x b u f f e r - w h e e l - a d d RET" :text "" :width 60)
     (is equal (list b) (tuatara.defaults::buffer-wheel nil))
     (run-keys "C-x b w a RET M-x b u f f e r - w h e e l - r e m o v e RET" :text "" :width 60)
     (is equal (list b) (tuatara.defaults::buffer-wheel nil))
     ;; C-x C is the one key for both: the commands alone have none
     (let ((global tuatara.defaults:*global-keymap*))
       (is eq 'tuatara.defaults::buffer-wheel-toggle
           (tuatara.command:lookup-key global (tuatara.frontend:parse-key-sequence "C-x C")))
       (false (tuatara.command:where-is 'tuatara.defaults::buffer-wheel-add (list global)))
       (false (tuatara.command:where-is 'tuatara.defaults::buffer-wheel-remove (list global))))
     ;; a killed buffer leaves the wheel
     (setf (tuatara.defaults::buffer-wheel nil) (list a b))
     (tuatara.buffer:kill-buffer a)
     (is equal (list b) (tuatara.defaults::buffer-wheel nil)))
   "wa" "wb"))

(define-test (buffers wheel-in-the-buffer-list)
  (call-with-wheel-buffers
   (lambda (a b)
     (setf (tuatara.defaults::buffer-wheel nil) (list b))
     ;; the line shows the place on the wheel, in its own face, those not on it nothing
     (is equal '("2" . :list-wheel) (second (tuatara.defaults::buffer-cells b nil (list a b))))
     (is string= "" (second (tuatara.defaults::buffer-cells a nil '())))
     (multiple-value-bind (f editor) (fresh-list-session "C-x C-b" :width 100 :height 20)
       (declare (ignore editor))
       (true (tuatara.frontend.fake:fake-frame-showing f "MR   W")))
     ;; w puts the buffer of the line on the wheel, after those on it, and again takes it off
     (fresh-list-session "C-x C-b C-s w a RET w" :width 100 :height 20)
     (is equal (list b a) (tuatara.defaults::buffer-wheel nil))
     (fresh-list-session "C-x C-b C-s w a RET w" :width 100 :height 20)
     (is equal (list b) (tuatara.defaults::buffer-wheel nil)))
   "wa" "wb"))

(define-test (buffers wheel-keys-in-the-buffer-list-act-on-the-line)
  ;; in the buffer list C-x C, M-x buffer-wheel-add and M-x buffer-wheel-remove put on and take off the
  ;; buffer of the line, never the list itself, which it does not show
  (call-with-wheel-buffers
   (lambda (a b)
     (setf (tuatara.defaults::buffer-wheel nil) (list b))
     (fresh-list-session "C-x C-b C-s w a RET C-x C" :width 100 :height 20)
     (is equal (list b a) (tuatara.defaults::buffer-wheel nil))
     (fresh-list-session "C-x C-b C-s w a RET C-x C" :width 100 :height 20)
     (is equal (list b) (tuatara.defaults::buffer-wheel nil))
     (fresh-list-session "C-x C-b C-s w a RET M-x b u f f e r - w h e e l - a d d RET" :width 100 :height 20)
     (is equal (list b a) (tuatara.defaults::buffer-wheel nil))
     ;; a buffer on the wheel already is not put on it again
     (fresh-list-session "C-x C-b C-s w a RET M-x b u f f e r - w h e e l - a d d RET" :width 100 :height 20)
     (is equal (list b a) (tuatara.defaults::buffer-wheel nil))
     (fresh-list-session "C-x C-b C-s w b RET M-x b u f f e r - w h e e l - r e m o v e RET" :width 100 :height 20)
     (is equal (list a) (tuatara.defaults::buffer-wheel nil)))
   "wa" "wb"))

(define-test (buffers wheels-of-two-clients-are-separate)
  ;; each client of an editor running in the background has a wheel of its own, the one of an editor of its
  ;; own another; C-x C, C-x B and a killed buffer act on the client's in the frame they are run in
  (call-with-wheel-buffers
   (lambda (a b c d)
     (let ((c2 (tuatara.command:make-client :number 2 :remote t))
           (c3 (tuatara.command:make-client :number 3 :remote t)))
       (flet ((names (client) (mapcar #'tuatara.buffer:buffer-name (tuatara.defaults::buffer-wheel client)))
              (as (client keys) (current-name (nth-value 1 (run-keys (list (as-daemon-client client '()) keys)
                                                                      :text "" :width 60)))))
         (as c2 "C-x b w a RET C-x C C-x b w b RET C-x C")
         (as c3 "C-x b w c RET C-x C C-x b w d RET C-x C")
         (is equal '("wa" "wb") (names c2))
         (is equal '("wc" "wd") (names c3))
         (is equal '() (names nil))
         ;; each cycles its own
         (is string= "wb" (as c2 "C-x b w a RET C-x B"))
         (is string= "wd" (as c3 "C-x b w c RET C-x B"))
         (is string= "wa" (as c2 "C-x b w b RET C-x B"))
         ;; taking off acts on one
         (as c2 "C-x b w a RET C-x C")
         (is equal '("wb") (names c2))
         (is equal '("wc" "wd") (names c3))
         ;; a killed buffer leaves every wheel
         (setf (tuatara.defaults::buffer-wheel c2) (list a b)
               (tuatara.defaults::buffer-wheel c3) (list b c)
               (tuatara.defaults::buffer-wheel nil) (list b d))
         (tuatara.buffer:kill-buffer b)
         (is equal '("wa") (names c2))
         (is equal '("wc") (names c3))
         (is equal '("wd") (names nil)))))
   "wa" "wb" "wc" "wd"))

(define-test (buffers section-detail-under-its-heading)
  ;; a section's detail is on lines of their own under its heading, the section's entry on them, gone while it is
  ;; folded
  (let ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "section details") :text ""))
        (columns '(("Name"))))
    (labels ((draw (buffer)
               (tuatara.defaults::render-table-list
                buffer columns '((:a "one" "two") (:b "three"))
                (lambda (item mark section) (declare (ignore mark section)) (list item))
                :sections t :section-title #'princ-to-string
                :section-detail (lambda (section) (and (eq section :a) (format nil "kept in /tmp~%2 lines")))
                :redraw #'draw :point :keep)))
      (flet ((sections ()
               (let ((text (tuatara.buffer:buffer-string list)))
                 (subseq text (position-if (lambda (c) (member c '(#\▾ #\▸))) text)))))
        (unwind-protect
             (progn
               (draw list)
               (is string= (format nil "▾ A (2)~%  kept in /tmp~%  2 lines~%  one~%  two~%~%▾ B (1)~%  three~%")
                   (sections))
               ;; under the column titles, the heading's line and then the detail's, a line for each of its lines,
               ;; the section's entry on each
               (is equal '(:section :a) (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 3)))
               (is equal '(:section :a) (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 4)))
               (is equal '(:member "one" :a)
                   (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 5)))
               (tuatara.defaults::list-toggle-section list :a)
               (is string= (format nil "▸ A (2)~%▾ B (1)~%  three~%") (sections)))
          (tuatara.buffer:kill-buffer list))))))

;; a count far past a list's lines marks what is there and ends
(define-test (buffers huge-count-of-marks-ends)
  (let ((calls 0))
    (sb-int:encapsulate 'tuatara.defaults::list-entry-at 'count
                        (lambda (function &rest arguments)
                          (when (> (incf calls) 10000) (error "The marking goes on past the list's end"))
                          (apply function arguments)))
    (unwind-protect
         (run-keys (list "C-x C-b"
                         (lambda ()
                           (let ((list (tuatara.command:current-buffer)))
                             (dolist (count (list most-positive-fixnum (- most-positive-fixnum)))
                               (setf calls 0)
                               (tuatara.defaults::mark-entries (tuatara.defaults::buffer-major-mode list) list
                                                               :marked count)
                               (true (<= calls (* 4 (tuatara.buffer:buffer-line-count list))) "~d looks" calls)))))
                   :width 80 :height 20)
      (sb-int:unencapsulate 'tuatara.defaults::list-entry-at 'count))))

;; while a large table is being made, all its sections are folded at once, not those of its first rows alone;
;; and a first section holding sections shows its first rows
(define-test (buffers large-table-folded-while-made)
  (let ((tuatara.defaults::*table-list-rows-at-once* 20) (tuatara.defaults::*table-list-head* 10) (text ""))
    (flet ((sections (from)
             (loop for s from from repeat 5 collect (cons s (loop for i below 6 collect (format nil "r~d-~d" s i))))))
      (is equal '((a :sections (1 "x" "y") (2 "z")))
          (tuatara.defaults::table-list-head '((a :sections (1 "x" "y") (2 "z") (3 "u" "v"))) t 3))
      (is equal '((a :sections (1 "x" "y")))
          (tuatara.defaults::table-list-head '((a :sections (1 "x" "y" "z"))) t 2))
      (run-keys (list (lambda ()
                        (let ((list (tuatara.buffer:make-buffer "*folded while made*" :text "")))
                          (tuatara.modes:set-major-mode list 'tuatara.defaults::sectioned-list-mode)
                          (tuatara.command:show-buffer list)
                          (labels ((draw (list)
                                     (tuatara.defaults::render-table-list
                                      list '(("Name" :width 8)) (sections 0)
                                      (lambda (item mark section) (declare (ignore mark section)) (list item))
                                      :sections t :section-title #'princ-to-string :refill #'draw)))
                            (draw list)
                            (true (tuatara.defaults::table-filling-p list))
                            (tuatara.command:call-command 'tuatara.defaults::list-toggle-all-folds)
                            (loop repeat 2000 while (tuatara.defaults::table-filling-p list)
                                  do (tuatara.defaults::table-fill-tick tuatara.command:*editor*)
                                     (sleep 0.001) (tuatara.runtime:take-in-jobs))
                            (setf text (tuatara.buffer:buffer-string list)))
                          (tuatara.buffer:kill-buffer list))))
                :width 60 :height 20)
      (true (search "▸ 4" text))
      (false (search "▾" text)))))

;; a list whose key cannot be had, or that cannot be made again, keeps none of those after it from being kept current
(define-test (buffers failing-list-leaves-the-others-current)
  (let ((shown tuatara.defaults::*shown-lists*) (made '()))
    (unwind-protect
         (run-keys (list "C-x 2"
                         (lambda ()
                           (flet ((list-in (window name mode)
                                    (let ((buffer (tuatara.buffer:make-buffer name :text "x")))
                                      (tuatara.modes:set-major-mode buffer mode)
                                      (setf (tuatara.buffer:buffer-local buffer :refill)
                                            (lambda (b) (push (tuatara.buffer:buffer-name b) made)))
                                      (setf (tuatara.display:window-buffer window) buffer))))
                             (let ((editor tuatara.command:*editor*) (windows '()))
                               (tuatara.command:do-frames-windows (window editor) (when window (push window windows)))
                               (list-in (second windows) "*failing*" 'tuatara.defaults::marked-list-mode)
                               (list-in (first windows) "*sound*" 'tuatara.defaults::help-mode)
                               (setf tuatara.defaults::*shown-lists*
                                     (list (list 'tuatara.defaults::marked-list-mode
                                                 (lambda (b) (declare (ignore b)) (error "no key")) nil)
                                           (list 'tuatara.defaults::help-mode (constantly 1) nil)))
                               (with-messages-said (said)
                                 (tuatara.defaults::keep-shown-lists-current editor)
                                 (is equal '("*sound*") made)
                                 (true (search "no key" (said))))))))
                   :width 60 :height 20)
      (setf tuatara.defaults::*shown-lists* shown)
      (dolist (name '("*failing*" "*sound*"))
        (let ((buffer (tuatara.buffer:find-buffer name))) (when buffer (tuatara.buffer:kill-buffer buffer)))))))

(define-test (buffers killed-buffer-gives-way-to-the-one-used-last)
  ;; a window with no history shows the buffer used last in place of one killed, not the one made last, and never
  ;; one whose name begins with a space
  (let* ((tuatara.command:*editor* (nth-value 1 (run-keys "")))
         (window (first (tuatara.command:editor-windows)))
         (made (mapcar #'tuatara.buffer:make-buffer '("used before" "used last" " *kept apart*" "made last"))))
    (destructuring-bind (before last apart newest) made
      (declare (ignore newest))
      (unwind-protect
           (let ((tuatara.command:*buffer-order* (list (tuatara.display:window-buffer window) apart last before)))
             (setf (tuatara.display:window-history window) '())
             (is eq last (tuatara.command::replacement-buffer window))
             ;; past the one being killed, the next
             (is eq before (tuatara.command::replacement-buffer window last)))
        (mapc #'tuatara.buffer:kill-buffer made)))))

(define-test (buffers client-kept-worked-out-without-garbage)
  ;; which client stays when its last buffer is closed, as the setting says and the one chosen; asked of at each
  ;; tick while the list shows, it makes nothing
  (let* ((clients (loop for n from 1 to 3 collect (tuatara.command:make-client :number n :remote t)))
         (editor (tuatara.command:make-editor (tuatara.frontend.fake:make-fake-frontend)))
         (tuatara.defaults::*client-chosen-to-keep* nil))
    (setf (tuatara.command:editor-clients editor) clients)
    (flet ((kept (setting)
             (let ((tuatara-user:*client-kept-without-buffers* setting))
               (loop for client in clients
                     when (tuatara.defaults::client-kept-p editor client)
                       collect (tuatara.command:client-number client)))))
      (is equal '(1) (kept :first))
      (is equal '() (kept :last))
      (is equal '(1 2 3) (kept :all))
      (is equal '() (kept nil))
      (setf tuatara.defaults::*client-chosen-to-keep* (second clients))
      (is equal '(2) (kept :first))
      (is equal '(2) (kept nil))
      (setf (tuatara.command:client-ended (second clients)) 1)
      (is equal '(1) (kept :first))
      (setf (tuatara.command:client-ended (first clients)) 1)
      (is equal '(3) (kept :last))
      (is equal '(3) (kept :all))
      (is = 0 (loop repeat 5
                    minimize (let ((before (bytes-consed)))
                               (dotimes (n 100) (tuatara.defaults::client-kept editor))
                               (- (bytes-consed) before)))))))

(define-test (buffers recorded-keys-stop-where-a-list-does-nothing)
  ;; a command of a list that finds nothing to act on stops the play, however many times it was to be played
  (loop for (keys words) in '(("x" "No buffers marked for deletion")
                              ("M-> M-x l i s t - n e x t - e n t r y RET" "No more below"))
        do (let ((said (session-message
                        (nth-value 1 (run-keys
                                      (list "C-x C-b"
                                            (lambda ()
                                              (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-list keys))
                                            (format nil "C-u 9 M-x ~a RET" (rimu-typed "test-recorded-list")))
                                      :width 120 :height 16)))))
             (true (search "topped" said) "~a: ~a" keys said)
             (true (search words said) "~a: ~a" keys said))))

(define-test (buffers those-of-no-project-refused-with-the-keys)
  ;; the refusal names the keys that mark and kill, as they are typed
  (let ((said (handler-case (progn (tuatara.defaults::kill-project-buffers-asked :none) nil)
                (tuatara.runtime:refusal (refusal) (tuatara.runtime:failure-words refusal :said t)))))
    (is string= "The buffers in no project are not killed together: mark them (m), then D" said)))
