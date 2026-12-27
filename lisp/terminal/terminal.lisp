;;;; lisp/terminal/terminal.lisp --- M-x terminal: a terminal inside a buffer.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A terminal buffer shows the screen of a program run on a pseudo-terminal
;;;; (EMULATOR, emulator.lisp), your shell unless told otherwise: its rows as
;;;; the buffer's text, their colours as faces, point where the program's cursor
;;;; is. While you type there (INSERT state, or always with modal editing off)
;;;; every key goes to the program, Escape and C-c too, but for the keys
;;;; *TERMINAL-EDITOR-KEYS* keep for the editor (C-x and its windows and
;;;; buffers, M-x, C-g and C-\ to stop typing there, C-q to send the next key
;;;; whatever it is); C-V pastes, marked as pasted (TERMINAL-PASTE). In NORMAL
;;;; state the screen stands still as text to move through, select and copy, the
;;;; program going on meanwhile; i or a types into it again.

(in-package #:tuatara.terminal-emulator)

(define-setting tuatara-user:*terminal-send-escape* nil
  "Whether Escape goes to a full-screen program in a terminal (one on the
alternate screen: less, htop, top) even while *ESCAPE-QUITS* is on. C-g
stops typing in both cases.
- t: Escape goes to the program; at a shell's prompt it still stops typing.
- nil: *ESCAPE-QUITS* holds in a full-screen program too, and C-q ESC gives
  it its Escape."
  :values boolean)

(define-setting tuatara-user:*terminal-editor-keys* '("C-x" "M-x" "C-g" "C-\\" "C-q" "C-s")
  "Keys that stay the editor's while you type into a terminal (\\[terminal]).
Every other key goes to the program in it. C-x (and the keys after it, for
windows and buffers) and M-x work as anywhere. C-g and C-\\ stop typing
there: NORMAL state, the screen as text. C-q sends the next key to the
program whatever it is, so C-q C-g gives the program its C-g. C-s searches
the terminal's history (\\[terminal-search]). Escape goes to the program
unless *ESCAPE-QUITS* is on; then it stops typing there as C-g does, and C-q
ESC gives the program its Escape. For a program that needs C-g itself, such
as another editor, put (setf *terminal-editor-keys* (remove \"C-g\"
*terminal-editor-keys* :test #'string=)) in the init file: C-g then goes to
the program, and C-\\ alone stops typing.
- a list of texts: the keys, each written as keys are written for bind-key,
  \"C-x\", \"M-x\", \"C-g\", \"C-\\\", \"C-q\" and \"C-s\" as standard."
  :values (list-of string))

(define-setting tuatara-user:*terminal-paste-keys* '("C-V" "S-<insert>")
  "Keys that paste into a terminal while you type there (\\[terminal-paste]):
the text copied last, in Tuatara or another program, marked as pasted for a
program that asks (a shell then runs none of its lines until you press RET).
- a list of texts: the keys, each written as keys are written for bind-key,
  \"C-V\" and \"S-<insert>\" as standard. C-V is Control, Shift and v together,
  as most terminals paste."
  :values (list-of string))

(define-setting tuatara-user:*terminal-program* nil
  "The program \\[terminal] runs.
- a list of texts: the program and its arguments, (\"bash\" \"-l\").
- nil: your shell ($SHELL, else /bin/sh)."
  :values (or (member nil) (list-of string)))

(define-setting tuatara-user:*terminal-place* :bottom
  "Where a terminal shows (\\[terminal], \\[terminal-toggle]).
- :bottom, :top: a window across that whole side of the screen,
  *TERMINAL-SIZE* high.
- :left, :right: a window down that whole side, *TERMINAL-WIDTH* wide.
- :full: the selected window."
  :values (member :bottom :top :left :right :full))

(define-setting tuatara-user:*terminal-size* 0.3
  "How high a terminal's window is at the bottom or top of the screen
\(*TERMINAL-PLACE*, \\[terminal-bottom], \\[terminal-top]).
- a number below 1: that fraction of the screen's height, 0.3 as standard.
- a whole number: that many rows (15)."
  :values (number 0 *))

(define-setting tuatara-user:*terminal-width* 0.5
  "How wide a terminal's window is at the left or right of the screen
\(*TERMINAL-PLACE*, \\[terminal-left], \\[terminal-right]).
- a number below 1: that fraction of the screen's width, 0.5 (half of it) as
  standard.
- a whole number: that many columns (80)."
  :values (number 0 *))

(defun terminal-place-size (place)
  "How big a terminal's new window at PLACE is: *TERMINAL-WIDTH* at :left and
:right, *TERMINAL-SIZE* at :bottom and :top, none at :full."
  (case place
    ((:left :right) tuatara-user:*terminal-width*)
    ((:bottom :top) tuatara-user:*terminal-size*)))

(define-setting tuatara-user:*terminal-scrollback* 100000
  "How many lines a terminal (\\[terminal]) keeps that have gone up off its
screen.
- a whole number: about that many lines, 100000 as standard. They are let go
  a block at a time, so a small number keeps more; 0 keeps none."
  :values (integer 0 *))

(define-major-mode terminal-mode special-mode
  "A terminal: the screen of a program run on a pseudo-terminal, your shell
unless *TERMINAL-PROGRAM* says otherwise. Typing there goes to the program,
every key but those *TERMINAL-EDITOR-KEYS* keep. C-g or C-\\ stops
typing there for its history view, its whole history as text to move through,
select and copy. \\<terminal-mode>\\[terminal-start-typing], or C-\\ again,
types into it again, and \\[terminal-copy-and-type] copies what is selected
first. \\[terminal-send-key] sends the next key to the program whatever it is.
C-V (*TERMINAL-PASTE-KEYS*) pastes, as \\[terminal-paste] in the history view
does. C-x and its keys work as anywhere."
  :lighter "Terminal" :interactive nil)

(defmethod mode-wraps-p ((mode terminal-mode))
  "The terminal is a screen of fixed rows and columns: its lines never wrap."
  nil)

(defvar *terminal-buffers* '()
  "The terminal buffers there are, newest first.")

(defvar *terminal-look-faces* (cons nil (make-hash-table))
  "The faces of each look shown so far (TERMINAL-FACES), by the look, in its
cdr; its car the face generation (TUATARA.DISPLAY:*FACE-GENERATION*) they
were made for.")

;; a program choosing ever new colours fills no more than this
(defparameter *terminal-looks-kept* 65536
  "How many looks the faces are kept for (TERMINAL-FACES) before they are
begun afresh.")

(defun terminal-faces (look)
  "The faces a cell of LOOK (EMULATOR-FRAME's, a number, see LOOK-LIST) is shown
in: its colours, then bold, italic, underlined, dim and reversed. Made once
for each look while the faces stay as they are, *TERMINAL-LOOKS-KEPT* looks
at most."
  (let ((known *terminal-look-faces*))
    (unless (and (eql (car known) tuatara.display:*face-generation*)
                 (< (hash-table-count (cdr known)) *terminal-looks-kept*))
      ;; a fresh table, never one cleared: another thread may be reading the old one
      (setf known (cons tuatara.display:*face-generation* (make-hash-table :synchronized t))
            *terminal-look-faces* known))
    (multiple-value-bind (faces found) (gethash look (cdr known))
      (if found
          faces
          (setf (gethash look (cdr known)) (look-faces look))))))

(defparameter *terminal-least-contrast* 3
  "The least contrast (TUATARA.DISPLAY:CONTRAST-RATIO) a program's text colour
may have with the ground it chose, as shown; a cell below it is drawn in the
window's text or ground colour, whichever stands out more.")

(defun terminal-readable-face (ground)
  "The face of the window's text or ground colour, whichever reads better on
GROUND (TUATARA.DISPLAY:READABLE-TEXT-COLOUR), made the first time
(COLOUR-FACE); NIL when neither is known. It is named by its colour, so that
it holds in any theme."
  (let* ((colour (tuatara.display:readable-text-colour ground))
         (hex (and colour (tuatara.display:colour-hex colour))))
    (and hex (colour-face :fg hex))))

(defun look-faces (look)
  "The faces a cell of LOOK is shown in, made afresh (TERMINAL-FACES). Text
whose colour and ground (neither the terminal's own, the cell not reversed)
stand less than *TERMINAL-LEAST-CONTRAST* apart is in the window's text or
ground colour instead (TERMINAL-READABLE-FACE)."
  (destructuring-bind (&optional fg bg &rest attributes) (look-list look)
    (let ((fg-face (and fg (terminal-colour-face :fg fg)))
          (bg-face (and bg (terminal-colour-face :bg bg))))
      (when (and fg-face bg-face (not (member :inverse attributes)))
        (let* ((ground (tuatara.display:face-attribute bg-face :bg))
               (ratio (tuatara.display:contrast-ratio (tuatara.display:face-attribute fg-face :fg) ground)))
          (when (and ratio (< ratio *terminal-least-contrast*))
            (setf fg-face (or (terminal-readable-face ground) fg-face)))))
      (remove nil (list* fg-face bg-face
                         (mapcar (lambda (attribute)
                                   (case attribute
                                     (:bold :terminal-bold) (:italic :terminal-italic)
                                     (:underline :terminal-underline) (:faint :terminal-dim)
                                     (:inverse :terminal-reverse) (:link :link)))
                                 attributes))))))

(defun terminal-colour-face (kind colour)
  "A face of KIND, :fg or :bg, in COLOUR as a program in a terminal chose it
\(an index of the 256-colour palette, or #rrggbb, taken to the nearest of
4,096), made the first time (COLOUR-FACE). The sixteen basic colours are the
theme's (THEME-TERMINAL-COLOUR), else the terminal's own."
  (colour-face kind (multiple-value-bind (red green blue) (tuatara.display:parse-hex-colour colour)
                      (if red
                          ;; to the nearest of 4,096 colours, so that a program's thousands of shades
                          ;; make no more faces than that
                          (tuatara.display:colour-hex (mapcar (lambda (c) (* 17 (round c 17))) (list red green blue)))
                          colour))))

;;; A terminal's text with its escape sequences, its colours made faces

(defun ansi-pieces (text)
  "TEXT, a terminal's text with its escape sequences, as pieces (TEXT FACES),
FACES a list, or plain strings: SGR colours, bold, faint, italic, underline
and reverse video as faces, every other sequence (a cursor's move, a shell's
marks), those the C1 controls begin among them, and every other control
character but line feeds and tabs left out. A second value lists the links
programs wrote (OSC 8), each (START END ADDRESS), START and END counted in
characters of the pieces' texts joined, in order."
  (let ((pieces '()) (fg 0) (bg 0) (bold nil) (faint nil) (italic nil) (underline nil) (inverse nil)
        (out (make-string-output-stream)) (i 0) (n (length text))
        (written 0) (links '()) (link-start 0) (link nil))
    (flet ((rgb (value) (rgb-code (ldb (byte 8 16) value) (ldb (byte 8 8) value) (ldb (byte 8 0) value)))
           (flush ()
             (let ((s (get-output-stream-string out)))
               (when (plusp (length s))
                 (let ((faces (terminal-faces (make-look fg bg (logior (if bold (look-bit :bold) 0)
                                                                       (if faint (look-bit :faint) 0)
                                                                       (if italic (look-bit :italic) 0)
                                                                       (if underline (look-bit :underline) 0)
                                                                       (if inverse (look-bit :inverse) 0))))))
                   (push (if faces (list s faces) s) pieces)))))
           (end-link ()
             (when (and link (< link-start written))
               (push (list link-start written link) links))
             (setf link nil)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((or (char= c #\Escape) (tuatara.text:c1-control-p c))
                    (multiple-value-bind (stop final from end) (tuatara.text:escape-sequence-end text i :c1 t)
                      (when (eql final #\m)
                        (flush)
                        (tuatara.text:sgr-changes
                         (lambda (what value)
                           (ecase what
                             (:reset (setf fg 0 bg 0 bold nil faint nil italic nil underline nil inverse nil))
                             (:bold (setf bold value))
                             (:faint (setf faint value))
                             (:inverse (setf inverse value))
                             (:italic (setf italic value))
                             (:underline (setf underline value))
                             (:foreground (setf fg (if value (palette-code value) 0)))
                             (:background (setf bg (if value (palette-code value) 0)))
                             (:foreground-rgb (setf fg (rgb value)))
                             (:background-rgb (setf bg (rgb value)))))
                         text from end))
                      ;; a link: ESC ] 8 ; parameters ; address, ended by the same with no address
                      (let ((after (+ i (if (char= c #\Escape) 2 1))))
                        (when (and (< (1+ after) n)
                                   (if (char= c #\Escape) (char= (char text (1+ i)) #\]) (= (char-code c) #x9D))
                                   (char= (char text after) #\8) (char= (char text (1+ after)) #\;))
                          (let* ((ending (cond ((member (char-code (char text (1- stop))) '(7 #x9C)) (1- stop))
                                               ((and (< (+ after 2) (1- stop)) (char= (char text (1- stop)) #\\)
                                                     (char= (char text (- stop 2)) #\Escape))
                                                (- stop 2))
                                               (t stop)))
                                 (separator (position #\; text :start (+ after 2) :end ending)))
                            (end-link)
                            (when (and separator (< (1+ separator) ending))
                              (setf link (subseq text (1+ separator) ending)
                                    link-start written)))))
                      (setf i stop)))
                   ((char= c #\Return) (incf i))
                   ((or (and (< (char-code c) 32) (not (member c '(#\Newline #\Tab)))) (char= c #\Rubout)) (incf i))
                   (t (write-char c out) (incf written) (incf i)))))
      (flush)
      (end-link))
    (values (nreverse pieces) (nreverse links))))

(defvar *key-specs-kept* '()
  "The lists of keys looked at lately, each (KEYS . SPECS): KEYS as a setting
holds them, SPECS what they parse to (KEY-SPECS).")

(defun key-specs (keys)
  "What KEYS, a list of keys written as for bind-key (\"C-x\", \"S-<insert>\"),
parse to, each as TUATARA.FRONTEND:KEY-SPEC gives it. Kept for as long as the
setting holds that very list, so that a key typed parses nothing."
  (let ((kept (assoc keys *key-specs-kept* :test #'eq)))
    (if kept
        (cdr kept)
        (let ((specs (loop for key in keys
                           collect (first (ignoring-errors-reported ("reading the keys ~s" key)
                                            (tuatara.frontend:parse-key-sequence key))))))
          (setf *key-specs-kept* (cons (cons keys specs) (subseq *key-specs-kept* 0 (min 3 (length *key-specs-kept*)))))
          specs))))

(defun key-among-p (spec keys)
  "True when SPEC, a key as TUATARA.FRONTEND:KEY-SPEC gives it, is one of
KEYS, each written as keys are written for bind-key (\"C-x\", \"S-<insert>\")."
  (and (member spec (key-specs keys) :test #'equal) t))

(defun terminal-editor-key-p (spec emulator)
  "True when SPEC, a key as TUATARA.FRONTEND:KEY-SPEC gives it, stays the
editor's in EMULATOR's terminal: one of *TERMINAL-EDITOR-KEYS*, or Escape
while *ESCAPE-QUITS* is on, unless *TERMINAL-SEND-ESCAPE* gives it to a
program on the alternate screen."
  (or (and tuatara-user:*escape-quits* (equal spec '(:escape))
           (not (and tuatara-user:*terminal-send-escape* (emulator-alternate-screen-p emulator))))
      (key-among-p spec tuatara-user:*terminal-editor-keys*)))

(defun terminal-typing-p (buffer)
  "True while what is typed in BUFFER, a terminal, goes to its program: not in
its history view (TERMINAL-STOP-TYPING)."
  (not (tuatara.buffer:buffer-local buffer 'terminal-history-view)))

(defun set-terminal-history-view (buffer on)
  "Put BUFFER, a terminal, in its history view (ON true) or back to typing,
forgetting a search asked for while its history was being read
\(TERMINAL-SEARCH): the mode line says which; with modal editing on, the
history read in SUPPORT state and typed into in INSERT state, as a modal layer
has them."
  (setf (tuatara.buffer:buffer-local buffer 'terminal-history-view) on
        (tuatara.buffer:buffer-local buffer 'terminal-history-links) #()
        (buffer-mode-name buffer) (if on "Terminal history" "Terminal"))
  ;; typing again: a search asked for before the history was in is asked no more
  (unless on (setf (tuatara.buffer:buffer-local buffer 'terminal-search-wanted) nil))
  (setf (tuatara.buffer:buffer-local buffer :modal-class) (if on :support :editing))
  (if on
      (modal-sync *editor*)
      (set-modal-state :insert buffer)))

(defun terminal-paste-key-p (spec)
  "True when SPEC, a key as TUATARA.FRONTEND:KEY-SPEC gives it, pastes into a
terminal while typing there (*TERMINAL-PASTE-KEYS*)."
  (key-among-p spec tuatara-user:*terminal-paste-keys*))

(defun terminal-stop-key-p (key spec)
  "True when KEY, one the editor keeps in a terminal, its SPEC as
TUATARA.FRONTEND:KEY-SPEC gives it, stops typing there: C-g and C-\\, and
Escape too while *ESCAPE-QUITS* is on."
  (or (quit-key-p key) (equal spec '(:ctrl #\\))))

(defun terminal-cell (buffer key)
  "The cell of BUFFER's terminal screen the mouse KEY happened on, as two
values, its column and row from 0; NIL when it was not on the screen of a
window showing BUFFER."
  (let ((column (tuatara.frontend:key-column key)) (row (tuatara.frontend:key-row key))
        (emulator (tuatara.buffer:buffer-local buffer :emulator)))
    (let ((window (and column row emulator (window-at-cell column row))))
      (when (and window (eq (tuatara.display:window-buffer window) buffer))
        (multiple-value-bind (x y) (window-text-cell window column row)
          (when (and (< -1 x (emulator-columns emulator))
                     (< -1 y (min (emulator-rows emulator) (tuatara.display:window-height window))))
            (values x y)))))))

(defun terminal-mouse (buffer emulator key)
  "Give the mouse KEY over BUFFER's terminal to its program, while typing
there. Clicks, drags and the wheel go to a program that tracks the mouse
\(Shift held keeps them the editor's). The wheel goes to a full-screen program
that does not, as the up and down keys, which scroll a pager such as less.
Else the wheel up shows the history view, to scroll through. The middle button
pastes what is selected anywhere (the primary selection) to a program that
does not track it. The button let go with nothing bound to it, as after a
click on a link, is dropped. True when it took KEY."
  (let ((base (tuatara.frontend:key-base key)))
    (when (member base
                  '(:down-mouse-1 :double-mouse-1
                    :triple-mouse-1 :drag-mouse-1
                    :up-mouse-1 :mouse-2
                    :wheel-up :wheel-down))
      (multiple-value-bind (x y) (terminal-cell buffer key)
        (when x
          (flet ((tell (action button &optional pressed)
                   (and (not (tuatara.frontend:key-shift key))
                        (emulator-mouse emulator action button x y :ctrl (tuatara.frontend:key-ctrl key)
                                        :meta (tuatara.frontend:key-meta key)
                                        :pressed pressed))))
            (case base
              ((:wheel-up :wheel-down)
               (cond ((tell :press base))
                     ((emulator-scrolls-by-keys-p emulator)
                      (loop repeat 3
                            do (emulator-key emulator (tuatara.frontend:make-key (if (eq base :wheel-up) :up :down))))
                      t)
                     ((eq base :wheel-up) (terminal-stop-typing) t)
                     (t t)))
              (:down-mouse-1
               (let ((link (and (tuatara.frontend:key-ctrl key) (terminal-link-at buffer emulator x y))))
                 (if link
                     (progn (open-terminal-link link) t)
                     (tell :press :left t))))
              ((:double-mouse-1 :triple-mouse-1) (tell :press :left t))
              (:drag-mouse-1 (tell :motion :left t))
              ;; let go: the program's, or nobody's when no key is bound to it (a click with Control held)
              (:up-mouse-1 (or (tell :release :left)
                               (null (resolve-keys *editor* (list (tuatara.frontend:key-spec key))))))
              ;; the middle button: the program's, or a paste of what is selected anywhere
              (:mouse-2 (or (and (tell :press :middle t) (tell :release :middle))
                            (let ((selection (tuatara.frontend:frontend-primary-selection (editor-frontend *editor*))))
                              (paste-into-terminal buffer emulator selection)
                              t))))))))))

;;; Links

(defparameter *terminal-url-scanner* (tuatara.syntax:url-scanner :file t)
  "Finds a web or file address in a terminal's text, as far as RFC 3986 lets it go.")

(defun text-urls (text)
  "The web and file addresses written in TEXT, as a list of (START END), by
characters (TUATARA.SYNTAX:URL-SCANNER): an address's last full stop, comma,
colon or quotation mark left out, and a closing bracket it does not open."
  (let ((found '()))
    (when (search "://" text)
      (cl-ppcre:do-matches (start end *terminal-url-scanner* text)
        (push (list start end) found)))
    (nreverse found)))

(defun text-url-at (text column)
  "The web or file address written in TEXT, a line, over its column COLUMN
\(counted from 0), or NIL."
  (let ((at (tuatara.display:chars-in-columns text column)))
    (loop for (start end) in (text-urls text)
          when (and (<= start at) (< at end)) return (subseq text start end))))

(defun terminal-link-at (buffer emulator column row)
  "The address of the link on the cell at COLUMN, ROW of BUFFER's terminal
screen as it shows: a link a program wrote (OSC 8) first, else a web or file
address written there; NIL."
  (or (emulator-link emulator column row)
      (let ((rows (tuatara.buffer:buffer-local buffer 'terminal-rows)))
        (and rows (< row (length rows)) (text-url-at (aref rows row) column)))))

(defun terminal-history-link-at (buffer position)
  "The address of the link at POSITION of BUFFER, a terminal in its history
view: a link a program wrote (OSC 8) there as the history was read, else a
web or file address written there; NIL. O(log n) in the links."
  (let* ((links (tuatara.buffer:buffer-local buffer 'terminal-history-links #()))
         (at (tuatara.runtime:bisect (i 0 (length links)) (<= (second (aref links i)) position))))
    (if (and (< at (length links)) (<= (first (aref links at)) position))
        (third (aref links at))
        (let ((line (tuatara.buffer:buffer-line-start buffer position)))
          (text-url-at (tuatara.buffer:buffer-line-text buffer line)
                       (tuatara.display:buffer-screen-column buffer position))))))

(defun open-terminal-link (address)
  "Open ADDRESS, a link in a terminal: a file of this computer (file://) in
Tuatara, in another window than the terminal's, after asking, the file it
leads to named (what a link shows may differ from where it leads), safely
when it is untrusted (UNTRUSTED-PATH-P); a web or mail address in the
desktop's program after asking (OPEN-ADDRESS). A path naming a file on
another machine (/ssh:HOST:PATH) connects there only as a link in a note
does (REMOTE-LINK-AGREED-P): to a trusted server, one a buffer visits a file
of already, or after a yes to connecting to HOST."
  (let ((scheme (address-scheme address)))
    (cond ((string= scheme "file")
           (let ((path (uri-path address :hosts (list "localhost" (machine-instance)))))
             (cond ((null path)
                    (message "~a is no file of this computer" (escape-controls address)))
                   ((not (y-or-n-p* "Open this file in Tuatara?" :details (escape-controls path)))
                    (message "Not opened"))
                   ((not (remote-link-agreed-p path)))
                   (t (visit-path path :safe (untrusted-path-p path)
                                  :show (lambda (buffer)
                                          (let ((window (display-buffer buffer :other t)))
                                            (when window (select-window window)))))))))
          (t (open-address address)))))

(define-command terminal-open-link (:cursors :once)
  "Open the link under the mouse (C-click) or at point in a terminal: a link a
program wrote (ls --hyperlink, OSC 8) or a web or file address written
there. A file of this computer opens in Tuatara, a web or mail address in
the desktop's program, each after asking, the question naming where the
link leads (OPEN-TERMINAL-LINK). Web and file addresses in a terminal are
underlined."
  (let* ((buffer (current-buffer))
         (emulator (live-emulator buffer))
         (key (editor-this-key *editor*))
         (mouse (and key (tuatara.frontend:key-column key)))
         (typing (terminal-typing-p buffer)))
    (let ((address
           ;; typing, the cell clicked on the screen; else at point, in the history view where it was clicked
           (multiple-value-bind (x y) (and typing mouse (terminal-cell buffer key))
             (if x
                 (terminal-link-at buffer emulator x y)
                 (progn
                   (when (and mouse (not typing)) (mouse-set-point))
                   (let ((point (point)))
                     (if typing
                         (terminal-link-at buffer emulator (tuatara.display:buffer-screen-column buffer point)
                                           (tuatara.buffer:buffer-line-number buffer point))
                         (terminal-history-link-at buffer point))))))))
      (if address
          (open-terminal-link address)
          (message "No link here")))))

(defun terminal-key-handler (editor key)
  "Send KEY to the program of the current buffer's terminal while typing there
\(TERMINAL-TYPING-P), but for the keys that stay the editor's; Escape among
those stops typing there, as C-g does. True when it took KEY."
  (declare (ignore editor))
  (let* ((buffer (current-buffer))
         (emulator (tuatara.buffer:buffer-local buffer :emulator)))
    (when (and emulator (emulator-alive-p emulator) (terminal-typing-p buffer))
      (or (terminal-mouse buffer emulator key)
          (let ((spec (tuatara.frontend:key-spec key)))
            (cond ((terminal-paste-key-p spec) (terminal-paste) t)
                  ((terminal-editor-key-p spec emulator)
                   (cond ((terminal-stop-key-p key spec) (terminal-stop-typing) t)
                         ((equal spec '(:ctrl #\s)) (terminal-search) t)))
                  (t (emulator-key emulator key))))))))

(defun terminal-cell-pixels ()
  "The width and height in whole pixels of a cell where the frontend shows
pictures (PICTURE-CELL-PIXELS), as two values; 0 and 0 elsewhere."
  (multiple-value-bind (width height) (picture-cell-pixels)
    (if (and width height) (values (round width) (round height)) (values 0 0))))

(defun terminal-window-size (window)
  "The columns and rows of WINDOW's text, as two values: the size of the
terminal shown there."
  (values (max 2 (tuatara.display:window-text-width window))
          (max 1 (tuatara.display:window-height window))))

(defun terminal-row-shown (row row-looks keep)
  "What a terminal buffer shows of ROW, a row of its screen whose looks are
ROW-LOOKS (EMULATOR-FRAME's): a list (KEEP OCTETS SPANS), OCTETS the row in
UTF-8, the spaces at its end left out but for its first KEEP characters, SPANS
each (START END FACES) in those octets, its addresses as links and its looks
as faces. Linear in the row's length, however many looks it has."
  (let* ((last (position-if-not (lambda (char) (char= char #\Space)) row :from-end t))
         (end (min (length row) (max keep (if last (1+ last) 0))))
         (spans '()) (at 0) (offset 0))
    (flet ((octets (to)
             ;; counted on from the place asked for last, as places come in order
             (when (< to at) (setf at 0 offset 0))
             (setf offset (+ offset (tuatara.text:string-octet-length row :start at :end to)) at to)
             offset))
      (loop for (start stop) in (text-urls (subseq row 0 end))
            do (push (list (octets start) (octets stop) '(:link)) spans))
      (loop for (from to look) in row-looks
            when (< from end)
            do (let ((start (octets from)) (stop (octets (min to end))))
                 (when (< start stop) (push (list start stop (terminal-faces look)) spans))))
      (list keep (tuatara.text:string-octets row :end end) (nreverse spans)))))

(defun terminal-row-entry (shown rows looks row cursor-row cursor-column)
  "What ROW of the screen, ROWS and LOOKS as TERMINAL-REFRESH keeps them, shows
\(TERMINAL-ROW-SHOWN), its spaces kept up to the cursor at CURSOR-COLUMN when
it is CURSOR-ROW: the one SHOWN, a vector as long as ROWS or NIL, keeps for it
when there is one with those spaces, else made and kept there. Two values:
the entry, and true when it was made."
  (let* ((text (aref rows row))
         (keep (if (eql row cursor-row) (tuatara.display:chars-in-columns text cursor-column) 0))
         (entry (and shown (aref shown row))))
    (if (and entry (= keep (first entry)))
        (values entry nil)
        (let ((entry (terminal-row-shown text (aref looks row) keep)))
          (when shown (setf (aref shown row) entry))
          (values entry t)))))

(defun terminal-screen-entries (rows looks cursor-row cursor-column shown)
  "What each row of the screen, ROWS and LOOKS as TERMINAL-REFRESH keeps them,
shows (TERMINAL-ROW-ENTRY), as a vector."
  (let ((entries (make-array (length rows))))
    (dotimes (r (length rows) entries)
      (setf (aref entries r) (terminal-row-entry shown rows looks r cursor-row cursor-column)))))

(defun terminal-entries-text (entries)
  "The text of ENTRIES, a vector of what each row of a screen shows
\(TERMINAL-ROW-SHOWN), a line a row, as UTF-8 octets, and the octet each row
starts at, as a vector of fixnums."
  (let ((text (make-array (max 0 (+ (1- (length entries)) (loop for entry across entries sum (length (second entry)))))
                          :element-type '(unsigned-byte 8)))
        (starts (make-array (length entries) :element-type 'fixnum))
        (octets 0))
    (loop for entry across entries
          for r from 0
          do (when (plusp r) (setf (aref text octets) 10) (incf octets))
             (setf (aref starts r) octets)
             (replace text (second entry) :start1 octets)
             (incf octets (length (second entry))))
    (values text starts)))

(defun placed-row-spans (entry start)
  "The spans of ENTRY, what a row of a screen shows (TERMINAL-ROW-SHOWN), each
\(START END FACES), placed at START, the octet the row starts at in the text:
new lists in the order of their starts."
  (stable-sort (loop for (from to faces) in (third entry) collect (list (+ start from) (+ start to) faces))
               #'< :key #'first))

(defun terminal-shown-text (rows looks cursor-row cursor-column &optional shown)
  "The text a terminal buffer shows for ROWS, the screen's rows, as UTF-8
octets, and the parts of it in faces, as two values: the rows a line each,
the spaces at their ends left out but those before the cursor (at
CURSOR-COLUMN of CURSOR-ROW), and each (START END FACES) in octets, from
LOOKS. SHOWN, when given, a vector as long as ROWS, keeps what each row shows
\(TERMINAL-ROW-ENTRY)."
  (let ((entries (terminal-screen-entries rows looks cursor-row cursor-column shown)))
    (multiple-value-bind (text starts) (terminal-entries-text entries)
      (values text (loop for entry across entries for start across starts
                         nconc (placed-row-spans entry start))))))

(defun terminal-screen-replaced (buffer rows looks shown cursor-row cursor-column)
  "Make the whole of BUFFER, a terminal, the screen ROWS and LOOKS show, with
its colours and links (TERMINAL-SHOWN-TEXT), for TERMINAL-ROWS-REPLACED to
change a row at a time."
  (multiple-value-bind (text spans) (terminal-shown-text rows looks cursor-row cursor-column shown)
    (set-made-text buffer text :spans spans :key nil))
  (setf (tuatara.buffer:buffer-local buffer 'terminal-cursor-row) cursor-row
        (tuatara.buffer:buffer-local buffer 'terminal-screen-shown) t))

(defun terminal-rows-replaced (buffer rows looks shown changed cursor-row cursor-column)
  "Put in BUFFER, a terminal showing its screen (TERMINAL-SCREEN-REPLACED),
the rows in CHANGED, numbers of rows of ROWS and LOOKS its program changed,
and those whose spaces kept for the cursor changed with CURSOR-ROW: each row
made and put in place of its line alone, its colours in place of the line's
and those after moved where they are (MOVE-MADE-SPANS), nothing else made
again. O(changed rows' length + spans after them), garbage for the changed
rows only."
  (let ((previous (tuatara.buffer:buffer-local buffer 'terminal-cursor-row))
        (edited nil))
    (dolist (r (sort (remove-duplicates (remove nil (list* previous cursor-row changed))) #'<))
      (multiple-value-bind (entry made) (terminal-row-entry shown rows looks r cursor-row cursor-column)
        (when made
          (let* ((start (tuatara.buffer:buffer-goto-line buffer r))
                 (end (tuatara.buffer:buffer-line-end buffer start)))
            (tuatara.buffer:with-read-only-lifted (buffer :after t)
              (tuatara.buffer:buffer-replace buffer start end (second entry)))
            (move-made-spans buffer start end (- (length (second entry)) (- end start))
                             (placed-row-spans entry start))
            (setf edited t)))))
    (setf (tuatara.buffer:buffer-local buffer 'terminal-cursor-row) cursor-row)
    (when edited
      (tuatara.buffer:forget-history buffer)
      (tuatara.buffer:buffer-mark-saved buffer))))

(define-setting tuatara-user:*terminal-title-limit* 40
  "The most columns of a terminal's title (as the shell gives it, user@host:~/dir
in many) the mode line shows.
- a whole number: that many columns, 40 as standard.
- nil: no title is shown."
  :values (or (member nil) (integer 0 *)))

(defparameter *terminal-follow-interval* 1/2
  "The seconds between two looks at the directory and the title of a terminal's
program while it prints.")

(defun follow-terminal-program (buffer emulator)
  "Have BUFFER, a terminal, stand in the directory its program is in now, so
that \\[find-file] and the rest start there and the mode line says it, and keep
the title the program gave its terminal for the mode line. Done when the
program printed since the last look, and not more than once in
*TERMINAL-FOLLOW-INTERVAL* seconds: the seconds to wait for the next look when
it is owed but not due, else NIL."
  (let ((printed (emulator-last-output emulator))
        (now (get-internal-real-time)))
    (unless (eql printed (tuatara.buffer:buffer-local buffer 'terminal-followed-output))
      (let ((due (+ (tuatara.buffer:buffer-local buffer 'terminal-followed-at 0)
                    (* *terminal-follow-interval* internal-time-units-per-second))))
        (if (< now due)
            (/ (- due now) internal-time-units-per-second)
            (let ((directory (emulator-directory emulator))
                  (title (emulator-title emulator)))
              (setf (tuatara.buffer:buffer-local buffer 'terminal-followed-output) printed
                    (tuatara.buffer:buffer-local buffer 'terminal-followed-at) now)
              (when (and directory (not (equal directory (buffer-given-directory buffer))))
                (setf (buffer-given-directory buffer) directory))
              (unless (eq title :busy)
                (setf (tuatara.buffer:buffer-local buffer 'terminal-title) title))
              nil))))))

(defun terminal-mode-line-title (editor buffer)
  "Mode line function: the title the program in BUFFER, a terminal, gave it,
cut to *TERMINAL-TITLE-LIMIT* columns."
  (declare (ignore editor))
  (let ((title (and tuatara-user:*terminal-title-limit* (tuatara.buffer:buffer-local buffer 'terminal-title))))
    (when (and title (plusp (length title)))
      (values (tuatara.display:fit-columns (escape-controls title) '() tuatara-user:*terminal-title-limit*)))))

(defun terminal-refresh (buffer emulator &key all)
  "Show in BUFFER what changed on EMULATOR's screen, or with ALL the whole of
it, point where the program's cursor is, and the pictures its program placed
over it (BUFFER's :pictures). :BUSY when the library could not be had at
once, nothing shown: to be tried again."
  (let ((rows (tuatara.buffer:buffer-local buffer 'terminal-rows))
        (looks (tuatara.buffer:buffer-local buffer 'terminal-looks))
        (shown (tuatara.buffer:buffer-local buffer 'terminal-shown))
        (changed '())
        ;; the whole screen still owed by a refresh that could not be made
        (all (or all (tuatara.buffer:buffer-local buffer 'terminal-owed-all))))
    (unless (and rows (= (length rows) (emulator-rows emulator)))
      (setf rows (make-array (emulator-rows emulator) :initial-element "")
            looks (make-array (emulator-rows emulator) :initial-element '())
            shown (make-array (emulator-rows emulator) :initial-element nil)
            all t
            (tuatara.buffer:buffer-local buffer 'terminal-rows) rows
            (tuatara.buffer:buffer-local buffer 'terminal-looks) looks
            (tuatara.buffer:buffer-local buffer 'terminal-shown) shown))
    (multiple-value-bind (x y visible shape pictures)
        (emulator-frame emulator (lambda (row text row-looks)
                                   (when (< row (length rows))
                                     (setf (aref rows row) text (aref looks row) row-looks (aref shown row) nil)
                                     (push row changed)))
                        :all all :wait nil)
      (declare (ignore visible shape))
      ;; the reader holds the library a while (a picture being drawn): not waited for, tried again soon
      (when (eq x :busy)
        (setf (tuatara.buffer:buffer-local buffer 'terminal-owed-all) all)
        (return-from terminal-refresh :busy))
      (setf (tuatara.buffer:buffer-local buffer 'terminal-owed-all) nil)
      (setf (tuatara.buffer:buffer-local buffer :pictures) pictures)
      ;; more than a quarter of the rows changed (output scrolling): one edit of the whole is cheaper than one for
      ;; each, by both garbage and time from about a sixth of them
      (if (or all (not (tuatara.buffer:buffer-local buffer 'terminal-screen-shown))
              (> (* 4 (length changed)) (length rows)))
          (terminal-screen-replaced buffer rows looks shown y (or x 0))
          (terminal-rows-replaced buffer rows looks shown changed y (or x 0)))
      (when y
        (let ((line (tuatara.buffer:buffer-goto-line buffer (min y (1- (length rows))))))
          (setf (tuatara.buffer:buffer-point buffer)
                (min (tuatara.buffer:buffer-line-end buffer line)
                     (+ line (let ((row (aref rows y)))
                               (tuatara.text:string-octet-length
                                row :end (min (length row) (tuatara.display:chars-in-columns row x))))))))))))

(defun start-terminal-history (buffer emulator)
  "Make the whole of EMULATOR's screen, scrollback and all, with its colours,
the text of BUFFER, in the background: the text is read and its colours made
faces on a thread of its own, and put in BUFFER by INSTALL-TERMINAL-HISTORY
once it is there, the editor answering keys meanwhile."
  (setf (tuatara.buffer:buffer-local buffer 'terminal-history)
        (tuatara.runtime:start-background-result
         (lambda ()
           (multiple-value-bind (text scrollback cursor-row) (emulator-text emulator :styled t)
             (multiple-value-bind (pieces links) (ansi-pieces text)
               (multiple-value-bind (plain spans) (pieces-text pieces)
                 (list :text plain :spans spans :line (+ scrollback (or cursor-row 0))
                       :links (let ((octet-at (tuatara.text:make-octet-counter plain)))
                                (map 'simple-vector (lambda (link)
                                                      (destructuring-bind (start end address) link
                                                        (list (funcall octet-at start) (funcall octet-at end) address)))
                                     links)))))))
         "tuatara terminal history" (editor-job-waker))))

(defun install-terminal-history (buffer)
  "Put in BUFFER, a terminal no longer typed into, its history once
START-TERMINAL-HISTORY has made it: point on the line the program's cursor
is on."
  (let* ((cell (tuatara.buffer:buffer-local buffer 'terminal-history))
         (history (and cell (car cell))))
    (when history
      (setf (tuatara.buffer:buffer-local buffer 'terminal-history) nil)
      (if (getf history :error)
          (message "The terminal's history could not be read: ~a" (getf history :error))
          (progn
            (setf (tuatara.buffer:buffer-local buffer 'terminal-screen-shown) nil)
            (set-made-text buffer (getf history :text) :spans (getf history :spans) :key nil)
            (setf (tuatara.buffer:buffer-local buffer 'terminal-history-links) (getf history :links))
            (let ((lines (tuatara.buffer:buffer-line-count buffer)))
              (setf (tuatara.buffer:buffer-point buffer)
                    (tuatara.buffer:buffer-goto-line buffer (min (getf history :line) (max 0 (1- lines))))))
            (dolist (window (buffer-windows buffer))
              (setf (tuatara.display:window-point window) (tuatara.buffer:buffer-point buffer)))
            (message "~a: its history as text, ~:d line~:p" (tuatara.buffer:buffer-name buffer)
                     (tuatara.buffer:buffer-line-count buffer))
            ;; a search asked for while it was being read: begun now, back from the cursor
            (when (shiftf (tuatara.buffer:buffer-local buffer 'terminal-search-wanted) nil)
              (defer-action (lambda ()
                              (when (eq (current-buffer) buffer)
                                (regex-search-backward))))))))))

(defun terminal-tick (editor)
  "Tick function: fit each terminal shown to its window, and show what its
program changed while it is typed into; a terminal whose program has ended is
killed, saying how it ended. Waits for the next wake, which a program's
output brings, but for a terminal whose library was held (a picture being
drawn), looked at again a moment later. A terminal a waiting question is
about is left as it is until the question is answered, what its program does
meanwhile kept by its emulator (BUFFER-HELD-BY-QUESTION-P)."
  (let ((again nil))
    (flet ((again-in (seconds) (setf again (if again (min again seconds) seconds))))
      (dolist (buffer (copy-list *terminal-buffers*))
        (let ((emulator (tuatara.buffer:buffer-local buffer :emulator))
              (window (buffer-window buffer editor)))
          (cond ((or (null emulator) (not (live-buffer-p buffer)))
                 (setf *terminal-buffers* (remove buffer *terminal-buffers*)))
                ;; its program's changes stay in the emulator while a waiting question is about it
                ((buffer-held-by-question-p buffer))
                (t
                 (let ((all nil))
                   (when window
                     (multiple-value-bind (columns rows) (terminal-window-size window)
                       (multiple-value-bind (cell-width cell-height) (terminal-cell-pixels)
                         (case (emulator-resize emulator columns rows cell-width cell-height)
                           ((nil))
                           (:busy (again-in 1/20))
                           (t (setf all t))))))
                   ;; typing stopped, the history as text, made in the background; typing
                   ;; again, the screen as it is now
                   (let ((typing (terminal-typing-p buffer)))
                     (unless (eq typing (tuatara.buffer:buffer-local buffer 'terminal-was-typing))
                       (setf (tuatara.buffer:buffer-local buffer 'terminal-was-typing) typing
                             all (or all typing))
                       (if typing
                           (setf (tuatara.buffer:buffer-local buffer 'terminal-history) nil)
                           (start-terminal-history buffer emulator)))
                     (unless typing
                       (setf (tuatara.buffer:buffer-local buffer :pictures) nil)
                       (install-terminal-history buffer)))
                   (when (terminal-typing-p buffer)
                     (cond ((null window)
                            ;; hidden: nothing drawn while its program writes, all of it once shown again
                            (when (emulator-changed emulator)
                              (setf (tuatara.buffer:buffer-local buffer 'terminal-owed-all) t)))
                           ((or all (emulator-changed emulator)
                                (tuatara.buffer:buffer-local buffer 'terminal-owed-all))
                            (when (eq (terminal-refresh buffer emulator :all all) :busy)
                              (again-in 1/20)))))
                   (when (terminal-typing-p buffer)
                     (let ((owed (follow-terminal-program buffer emulator)))
                       (when owed (again-in owed)))))
                 (let ((ended (terminal-ended-p buffer emulator)))
                   (case ended
                     ((nil))
                     (:soon (again-in 1/10))
                     (t (let ((name (tuatara.buffer:buffer-name buffer))
                              (process (emulator-process emulator)))
                          (tuatara.buffer:kill-buffer buffer)
                          (message "~a ended~@[ (exit ~d)~]" name
                                   (and process (eq (sb-ext:process-status process) :exited)
                                        (sb-ext:process-exit-code process)))))))))))
      again)))

(defparameter *terminal-reap-wait* 1
  "Seconds a terminal whose pseudo-terminal has closed waits for its program
to be seen ended, so that how it ended can be said, before it is killed
anyway.")

(defun terminal-ended-p (buffer emulator)
  "Whether the terminal BUFFER, EMULATOR's, is to be killed as its program
has ended: true once the program has ended, whatever it left holding the
pseudo-terminal; :SOON while the pseudo-terminal has closed but the program
is not yet seen ended (for at most *TERMINAL-REAP-WAIT* seconds); NIL while
it runs."
  (let ((process (emulator-process emulator)))
    (cond ((null process) (emulator-closed emulator))
          ((not (sb-ext:process-alive-p process)) t)
          ((not (emulator-closed emulator)) nil)
          (t (let ((closed (or (tuatara.buffer:buffer-local buffer 'terminal-closed-at)
                               (setf (tuatara.buffer:buffer-local buffer 'terminal-closed-at)
                                     (get-internal-real-time)))))
               (if (> (- (get-internal-real-time) closed) (* *terminal-reap-wait* internal-time-units-per-second))
                   t
                   :soon))))))

(defun place-terminals ()
  "Have terminals shown where *TERMINAL-PLACE* and *TERMINAL-SIZE* say, their
window selected and kept for them (PLACE-BUFFERS)."
  (let ((place tuatara-user:*terminal-place*))
    (unless (member place '(:bottom :top :left :right :full))
      (refuse "*terminal-place* is ~s: use :bottom, :top, :left, :right or :full" place))
    (place-buffers 'terminal-mode (if (eq place :full) :here place)
                   :size (terminal-place-size place) :keep t :select t)))

(defun show-terminal (buffer &optional place)
  "Show BUFFER, a terminal, where terminals are shown (PLACE-TERMINALS), or
with PLACE (:bottom, :top, :left, :right or :full) in a new window there,
*TERMINAL-SIZE* big, whatever *TERMINAL-PLACE* says; its window selected and
typing there. Returns the window."
  (let ((window (if place
                    (display-buffer-at buffer (if (eq place :full) :here place)
                                       :size (terminal-place-size place))
                    (progn (place-terminals) (display-buffer buffer)))))
    (when window (select-window window))
    (set-terminal-history-view buffer nil)
    window))

(define-command terminal (:cursors :once)
  "Open a terminal in a buffer of its own, where *TERMINAL-PLACE* says, as
OPEN-TERMINAL does."
  (open-terminal))

(define-command terminal-left (:cursors :once)
  "Open a new terminal in a window down the whole left side, whatever
*TERMINAL-PLACE* says, *TERMINAL-WIDTH* wide, as \\[terminal] opens one."
  (open-terminal :left))

(define-command terminal-right (:cursors :once)
  "Open a new terminal in a window down the whole right side, whatever
*TERMINAL-PLACE* says, *TERMINAL-WIDTH* wide, as \\[terminal] opens one."
  (open-terminal :right))

(define-command terminal-top (:cursors :once)
  "Open a new terminal in a window across the whole top, whatever
*TERMINAL-PLACE* says, *TERMINAL-SIZE* high, as \\[terminal] opens one."
  (open-terminal :top))

(define-command terminal-bottom (:cursors :once)
  "Open a new terminal in a window across the whole bottom, whatever
*TERMINAL-PLACE* says, *TERMINAL-SIZE* high, as \\[terminal] opens one."
  (open-terminal :bottom))

(define-command terminal-full (:cursors :once)
  "Open a new terminal in the selected window, whatever *TERMINAL-PLACE*
says, as \\[terminal] opens one; quitting it brings back what the window showed."
  (open-terminal :full))

;; the shell's prompt and its helpers then read nothing a directory of evidence holds (.git, .envrc)
(defun open-terminal (&optional place)
  "Open a terminal in a buffer of its own, where *TERMINAL-PLACE* says or, with
PLACE, in a new window there (SHOW-TERMINAL). It opens in the current buffer's
directory. It opens in your home directory instead when that buffer was opened
safely or its directory is in one of *UNTRUSTED-DIRECTORIES* or
*EVIDENCE-DIRECTORIES*, and when its directory is on another machine; the
echo area says so. It runs your shell (or *TERMINAL-PROGRAM*) on a screen as
large as the window, which follows the window's size. Everything typed there
goes to the program, Escape and C-c too, but for the keys
*TERMINAL-EDITOR-KEYS* keep: C-x and its windows and buffers, M-x, and C-g or
C-\\, which stop typing there, the screen standing still as text to move
through, select and copy (i or a types into it again).
\\[terminal-send-key] sends the next key to the program whatever it is. Each
\\[terminal] opens another; killing the buffer ends its program, and the
program ending (exit) kills the buffer; a terminal that cannot be shown or
started leaves no buffer behind. The sixteen basic colours a program picks
are the theme's (*TERMINAL-PALETTE-ROLES*)."
  (unless (terminal-library-p)
    (refuse "The terminal library is not there (tools/terminal-library.sh builds it)"))
  (let* ((editor *editor*)
         (here (tuatara.io:native (buffer-directory (current-buffer))))
         (careful (cond ((tuatara.io:safe-visit-p (current-buffer))
                         (format nil "~a is opened safely" (tuatara.buffer:buffer-name (current-buffer))))
                        ((remote-name-p here) (format nil "~a is on another machine" here))
                        ((values (evidence-reason here)))
                        ((let ((why (untrusted-reason here)))
                           (and why (format nil "~a is untrusted: ~a" here why))))))
         (directory (if careful (tuatara.io:home-directory) here))
         (program (or tuatara-user:*terminal-program*
                      (list (tuatara.io:user-shell))))
         (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*terminal*"))))
    (set-major-mode buffer 'terminal-mode)
    (setf (tuatara.buffer:buffer-local buffer :modal-class) :editing
          (tuatara.buffer:buffer-local buffer :keys-as-typed) 'terminal-typing-p
          (tuatara.buffer:buffer-local buffer :key-handler) 'terminal-key-handler
          (tuatara.buffer:buffer-local buffer :paste-handler) 'terminal-paste-handler
          (buffer-given-directory buffer) directory)
    (dolist (toggle '(line-numbers current-line current-column soft-wrap spellcheck display-fill-column centred-text
                      text-direction))
      (ignoring-errors-reported ("turning ~(~a~) off" toggle) (choose-display buffer toggle nil)))
    ;; shown where *terminal-place* says, and its program started, or the buffer killed again
    (let ((started nil))
      (unwind-protect
           (progn
             (unless (show-terminal buffer place)
               (refuse "There is no room for a terminal there"))
             (multiple-value-bind (columns rows) (terminal-window-size (editor-window editor))
               (setf (tuatara.buffer:buffer-local buffer :emulator)
                     (multiple-value-bind (cell-width cell-height) (terminal-cell-pixels)
                       (start-emulator (first program) (rest program) :columns columns :rows rows :directory directory
                                       :wake (editor-job-waker)
                                       :scrollback-lines tuatara-user:*terminal-scrollback*
                                       :pictures (plusp cell-width)
                                       :cell-width cell-width :cell-height cell-height))))
             (setf started t))
        (unless started (tuatara.buffer:kill-buffer buffer))))
    (push buffer *terminal-buffers*)
    (set-modal-state :insert buffer)
    (when careful (message "The terminal starts in your home directory: ~a" careful))
    (terminal-refresh buffer (tuatara.buffer:buffer-local buffer :emulator) :all t)))

(define-command terminal-toggle (:cursors :once)
  "Show the terminal and type into it, or hide it again: the terminal opened
last, where *TERMINAL-PLACE* says (a new one when there is none); selected
when it shows already; hidden when you are in it, its window closed (or, at
:full, the buffer before it back). The terminal goes on while hidden, its
program and screen as they were."
  (let* ((editor *editor*)
         (buffer (find-if #'live-buffer-p *terminal-buffers*))
         (window (and buffer (buffer-window buffer editor))))
    (cond ((null buffer) (terminal))
          ((eq window (editor-window editor)) (leave-window window))
          (window (select-window window) (set-terminal-history-view buffer nil))
          (t (show-terminal buffer)))))

(define-command terminal-stop-typing ()
  "Stop typing into the terminal: its history view, its whole history (what
went up off its screen too) standing still as text with its colours, to move
through, search, select and copy while its program goes on; with modal editing
on in SUPPORT state (NORMAL's keys that read and select, and the leader), else
with the keys of any text. \\<terminal-mode>\\[terminal-start-typing] types
into it again, the screen as it is by then; \\[terminal-copy-and-type] copies
what is selected and types into it again."
  (set-terminal-history-view (current-buffer) t)
  (message "Terminal history: ~a types into it again"
           (substitute-command-keys "\\<terminal-mode>\\[terminal-start-typing]")))

(define-command terminal-start-typing ()
  "Type into the terminal again after its history view (\\[terminal-stop-typing]):
everything typed goes to its program, the screen shown as it is now."
  (set-terminal-history-view (current-buffer) nil))

(define-command terminal-copy-and-type ()
  "In a terminal's history view, copy what is selected (as \\[kill-ring-save]) and
type into the terminal again; with nothing selected, type into it again."
  (let ((buffer (current-buffer)))
    (when (and (tuatara.buffer:buffer-mark-active-p buffer)
               (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer) (and start (< start end))))
      (kill-ring-save)
      (setf (tuatara.buffer:buffer-mark-active-p buffer) nil))
    (terminal-start-typing)))

(define-command terminal-paste ()
  "Paste into the terminal's program the text copied last, in Tuatara or
another program (as \\[yank] takes it), and type into the terminal: marked
as pasted for a program that asks, so that a shell runs none of its lines
until you press RET, and its control characters taken out, so that pasted
text cannot work the terminal. While you type there *TERMINAL-PASTE-KEYS*
paste."
  (let* ((buffer (current-buffer))
         (emulator (live-emulator buffer)))
    (take-in-clipboard)
    (let ((kill (first (editor-kill-ring *editor*))))
      (unless kill (refuse "Nothing has been copied"))
      (paste-into-terminal buffer emulator (if (stringp kill) kill (tuatara.text:rope-string kill))))))

(define-command terminal-paste-primary ()
  "Paste into the terminal's program the text selected last in any program
\(the primary selection), as the middle button does, and type into it."
  (let ((buffer (current-buffer)))
    (paste-into-terminal buffer
                         (live-emulator buffer)
                         (tuatara.frontend:frontend-primary-selection (editor-frontend *editor*)))))

(defun terminal-paste-handler (buffer text)
  "Paste TEXT, pasted into the terminal Tuatara runs in while BUFFER, a
terminal, was shown, into BUFFER's program (PASTE-INTO-TERMINAL)."
  (paste-into-terminal buffer (live-emulator buffer) text))

(defun live-emulator (buffer)
  "The emulator of BUFFER, a terminal, while its program runs; else an error
saying no program runs there."
  (let ((emulator (tuatara.buffer:buffer-local buffer :emulator)))
    (unless (and emulator (emulator-alive-p emulator))
      (refuse "No program runs in this buffer"))
    emulator))

(defun paste-into-terminal (buffer emulator text)
  "Paste TEXT into EMULATOR's program, BUFFER's terminal, typing into it again
\(EMULATOR-PASTE); nothing when TEXT is NIL or empty. Text of more than one
line, or ending a line, for a program that does not ask for pastes marked
\(EMULATOR-BRACKETED-PASTE-P), which then runs each line as it comes, is
pasted only after asking."
  (when (and text (plusp (length text)))
    (let* ((text (lf-newlines text))
           (ends (count-if (lambda (c) (member c '(#\Newline #\Return))) text))
           (lines (if (member (char text (1- (length text))) '(#\Newline #\Return)) ends (1+ ends))))
      (if (and (plusp ends) (not (emulator-bracketed-paste-p emulator))
               (not (yes-or-no-p* (format nil "Paste ~:d line~:p?" lines)
                                    :details "The program runs each line as it comes.")))
          (message "Not pasted")
          (progn
            (unless (terminal-typing-p buffer) (set-terminal-history-view buffer nil))
            (emulator-paste emulator text))))))

(define-command terminal-search ()
  "Search the terminal's whole history, from where its program's cursor is
back (C-r as anywhere): typing there, its history view is shown first and
the search starts once it is in; in the history view, search on from point
\(\\[regex-search-forward])."
  (let ((buffer (current-buffer)))
    (if (terminal-typing-p buffer)
        (progn (setf (tuatara.buffer:buffer-local buffer 'terminal-search-wanted) t)
               (set-terminal-history-view buffer t)
               (message "Terminal history: reading it to search"))
        (regex-search-forward))))

(define-command terminal-send-key ()
  "Send the next key typed to the program in this terminal, whatever it is: one
of those that stay the editor's (C-g, C-x, M-x, C-q), say."
  (let ((emulator (live-emulator (current-buffer))))
    (let ((key (let ((*keys-as-typed* t)) (read-key "Key for the program: "))))
      (echo "")
      (unless (emulator-key emulator key)
        (message "~a means nothing to a terminal"
                 (tuatara.frontend:key-description (tuatara.frontend:key-spec key)))))))

(define-command terminal-send-escape ()
  "Send Escape to the program in this terminal, at a shell's prompt too,
whatever *ESCAPE-QUITS* and *TERMINAL-SEND-ESCAPE* say. It has no key of its
own. To give it one that stays the editor's while you type, in your init file:
  (push \"C-;\" *terminal-editor-keys*)
  (bind-key \"C-;\" 'terminal-send-escape :mode 'terminal)"
  (emulator-key (live-emulator (current-buffer)) (tuatara.frontend:make-key :escape)))

(define-command terminal-version (:cursors :once)
  "Say which version of the terminal library (libghostty-vt, from Ghostty)
\\[terminal] runs on. With \\[universal-argument], put that at point instead."
  (let ((version (terminal-library-version)))
    (say-or-insert (if version
                       (format nil "libghostty-vt ~a" version)
                       "The terminal library is not available here"))))

(defun forget-terminal (buffer)
  "End the program of BUFFER, a terminal being killed (*KILL-BUFFER-FUNCTIONS*)."
  (let ((emulator (tuatara.buffer:buffer-local buffer :emulator)))
    (when emulator
      (setf (tuatara.buffer:buffer-local buffer :emulator) nil)
      (stop-emulator emulator :background t))
    (setf *terminal-buffers* (remove buffer *terminal-buffers*))))

(defun install-terminal ()
  "Bind the terminal's keys and have its screens kept up to date."
  ;; in the history view (typing, the key handler takes them first)
  (define-keys (mode-keymap 'terminal-mode)
               '(("C-\\" terminal-start-typing) ("RET" terminal-copy-and-type) ("C-q" terminal-send-key)
                 ("C-y" terminal-paste) ("C-c C-o" terminal-open-link) ("<mouse-2>" terminal-paste-primary)
                 ("C-<down-mouse-1>" terminal-open-link) ("p" terminal-paste) ("i" terminal-start-typing)
                 ("a" terminal-start-typing)))
  (pushnew 'forget-terminal tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'terminal-mode-line-title *mode-line-functions*)
  (pushnew 'terminal-tick *tick-functions*))
