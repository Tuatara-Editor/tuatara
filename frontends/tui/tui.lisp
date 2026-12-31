;;;; frontends/tui/tui.lisp --- The ncurses terminal frontend.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.frontend.tui
  (:use #:cl)
  (:import-from #:tuatara.runtime #:define-record #:define-setting #:define-c-function #:null-pointer #:null-pointer-p)
  (:import-from #:tuatara-user #:*tui-padding* #:*tui-pictures* #:*tui-mouse* #:*tui-colours* #:*kitty-keyboard*
                #:*altgr-as-meta* #:*mouse*)
  (:documentation "The ncurses frontend: paints rows into the terminal and turns key presses into events.")
  (:export #:tui-frontend #:make-tui-frontend #:terminal-unfit-words))

(in-package #:tuatara.frontend.tui)

(define-setting *tui-padding* 0
  "The room, in whole cells, between the edges of the terminal and Tuatara's
text.
A terminal may have padding of its own, in pixels, which is finer. Set it in
the init file, or try values with \\[eval-expression] (setf *tui-padding* 1),
which the terminal follows at once.
- a whole number: that room on all four sides (0 as standard).
- a list of two: the top and bottom, then the right and left ((0 2) is none
  above and below, two columns at the sides).
- a list of three: the top, the right and left, the bottom.
- a list of four: the top, right, bottom and left, clockwise."
  :values (or (integer 0 *) (list-of (integer 0 *))))

(define-setting *tui-pictures* :auto
  "Whether pictures (a preview of an image, a PDF's pages) are shown in the
terminal.
- :auto: where the terminal says, when asked at the start, that it speaks the
  kitty graphics protocol (such as kitty or Ghostty), never inside tmux or
  screen (the standard).
- t: in any terminal, for one that speaks it but does not say.
- nil: never; the file's octets are shown instead."
  :values (member :auto t nil))

(define-setting *tui-mouse* t
  "Whether the mouse works in Tuatara in a terminal as in its window, while
*MOUSE* is t; with *MOUSE* nil it never does.
- t: the first button puts point, drags select (past the text, scrolling),
  twice selects a word and three times a line, the wheel scrolls, and a
  terminal's program in \\[terminal] gets them. Shift held selects as the
  terminal does, in most terminals (kitty, Ghostty, WezTerm, GNOME's); this is
  the standard.
- nil: the mouse is left to the terminal, its own selection and copying."
  :values boolean)

(define-setting *tui-colours* :auto
  "How many colours Tuatara uses in a terminal.
:24-BIT, 256, 16 or 8 say it outright, for a terminal that does not say
\(COLORTERM is not passed on by ssh), so that over ssh the theme's colours
come out exactly rather than approximated; a number the terminal cannot show
gives wrong colours.
- :auto: go by what the terminal says (the standard). It is 24-bit colour, the
  theme's colours exactly, where COLORTERM is truecolor or 24bit (as kitty,
  Ghostty, WezTerm, foot, Konsole and GNOME's terminal set it), outside the
  Linux console; else as many as TERM's description gives; none where
  NO_COLOR is set.
- :24-bit: 24-bit colour.
- 256, 16, 8: that many colours.
- nil: none, the plain theme in their place."
  :values (member :auto :24-bit 256 16 8 nil))

(define-setting *kitty-keyboard* :auto
  "Whether the terminal frontend reads keys by the kitty keyboard protocol.
Then Escape, Alt and Control keys arrive whole, nothing waits 25 ms to tell
Escape then a key from Meta and that key, and Tab is told from C-i, RET from
C-m.
- :auto: ask the terminal (kitty, foot, WezTerm, Ghostty and others speak
  it); the standard.
- t: use it.
- nil: never."
  :values (member :auto t nil))

(defun ncurses-loaded-p ()
  "True when ncurses, the library the terminal is drawn with, is loaded, loading
it the first time."
  (some #'tuatara.runtime:foreign-library-p '("libncursesw.so.6" "libncursesw.so")))

(defun load-ncurses ()
  "Load ncurses, the library the terminal is drawn with, once; signals when it is missing."
  (unless (ncurses-loaded-p)
    (error "The library libncursesw.so.6 is not installed")))

;; setlocale comes from the C library already linked into the SBCL runtime;
;; "libc.so" on Linux is a linker script, not a loadable object.

(define-c-function ("setlocale" %setlocale) :string
  "Set the C library's locale of CATEGORY to LOCALE (\"\" for the environment's); the locale now in force."
  (category :int) (locale :string))

(define-c-function ("newterm" %newterm) :pointer
  "Start ncurses on the terminal of type TYPE, writing to the C file OUT and reading from IN; the screen."
  (type :string) (out :pointer) (in :pointer))

(define-c-function ("set_term" %set-term) :pointer
  "Make SCREEN the one ncurses draws on; the screen before it."
  (screen :pointer))

(define-c-function ("delscreen" %delscreen) :void
  "Let go of SCREEN, once ended (endwin)."
  (screen :pointer))

(define-c-function ("setupterm" %setupterm) :int
  "Load the installed description of terminal type TERM for FD; 0 when done, its reason at ERROR."
  (term :string) (fd :int) (error :pointer))

(define-c-function ("tigetnum" %tigetnum) :int
  "The number capability NAME of the terminal description in force, -1 or -2 when it has none."
  (name :string))

(define-c-function ("del_curterm" %del-curterm) :int
  "Let go of TERMINAL, a terminal description loaded by setupterm."
  (terminal :pointer))

(define-c-function ("tigetstr" %tigetstr) :pointer
  "The string capability NAME of the terminal description in force, or a null or -1 pointer for none."
  (name :string))

(define-c-function ("define_key" %define-key) :int
  "Have ncurses read DEFINITION, a sequence the terminal sends, as the key CODE."
  (definition :string) (code :int))

(define-c-function ("key_defined" %key-defined) :int
  "The key code ncurses reads DEFINITION as, 0 for none."
  (definition :string))

(define-c-function ("endwin" %endwin) :int
  "Give the terminal back as it was before ncurses started.")

(define-c-function ("resizeterm" %resizeterm) :int
  "Tell ncurses the terminal is now ROWS by COLUMNS."
  (rows :int) (columns :int))

(define-c-function ("raw" %raw) :int
  "Read keys at once, with no line editing and no signals from the keyboard.")

(define-c-function ("noecho" %noecho) :int
  "Show nothing of what is typed.")

(define-c-function ("nonl" %nonl) :int
  "Leave the return key as it is, never turned into a newline.")

(define-c-function ("keypad" %keypad) :int
  "With ENABLE, have WINDOW read a special key's sequence as one key code."
  (window :pointer) (enable :bool))

(define-c-function ("nodelay" %nodelay) :int
  "With ENABLE, have reading WINDOW give no key at once rather than wait."
  (window :pointer) (enable :bool))

(define-c-function ("set_escdelay" %set-escdelay) :int
  "Wait MS milliseconds after an escape for the rest of a sequence."
  (ms :int))

(define-c-function ("wget_wch" %wget-wch) :int
  "Read a character or key code from WINDOW into WCH; OK, KEY_CODE_YES or ERR."
  (window :pointer) (wch :pointer))

(define-c-function ("werase" %werase) :int
  "Blank all of WINDOW."
  (window :pointer))

(define-c-function ("wmove" %wmove) :int
  "Move WINDOW's cursor to row Y and column X, from 0."
  (window :pointer) (y :int) (x :int))

(define-c-function ("waddstr" %waddstr) :int
  "Write STRING at WINDOW's cursor."
  (window :pointer) (string :string))

(define-c-function ("waddstr" %waddstr-octets) :int
  "Write OCTETS, UTF-8 ended by a null (NUL), at WINDOW's cursor."
  (window :pointer) (octets :pointer))

(define-c-function ("wclrtoeol" %wclrtoeol) :int
  "Blank WINDOW from its cursor to the end of the row."
  (window :pointer))

(define-c-function ("wrefresh" %wrefresh) :int
  "Show what was written to WINDOW on the terminal."
  (window :pointer))

(define-c-function ("clearok" %clearok) :int
  "With ENABLE, have the next refresh of WINDOW draw the whole screen afresh."
  (window :pointer) (enable :bool))

(define-c-function ("ttyname" %ttyname) :string
  "The path of the terminal open as FD, or NIL when it is none."
  (fd :int))

(define-c-function ("wredrawln" %wredrawln) :int
  "Have the next refresh draw COUNT rows of WINDOW from START afresh."
  (window :pointer) (start :int) (count :int))

(define-c-function ("wattr_set" %wattr-set) :int
  "Write on WINDOW in ATTRS and the colour pair PAIR, or with OPTS pointing at an int, the pair it holds."
  (window :pointer) (attrs :uint32) (pair :short) (opts :pointer))

(define-c-function ("curs_set" %curs-set) :int
  "Show the cursor (VISIBILITY 1 or 2) or hide it (0)."
  (visibility :int))

(define-c-function ("getmaxx" %getmaxx) :int
  "How many columns WINDOW has."
  (window :pointer))

(define-c-function ("getmaxy" %getmaxy) :int
  "How many rows WINDOW has."
  (window :pointer))

(define-c-function ("start_color" %start-color) :int
  "Start ncurses's colours.")

(define-c-function ("use_default_colors" %use-default-colors) :int
  "Let colour -1 stand for the terminal's own text and ground colours.")

(define-c-function ("has_colors" %has-colors) :bool
  "True when the terminal shows colours.")

(define-c-function ("init_pair" %init-pair) :int
  "Make PAIR the colours FG on BG, each a palette number or -1."
  (pair :short) (fg :short) (bg :short))

(define-c-function ("init_extended_pair" %init-extended-pair) :int
  "Make PAIR, of ncurses's extended pairs, the colours FG on BG, 24-bit values with direct colour."
  (pair :int) (fg :int) (bg :int))

(define-c-function ("wbkgd" %wbkgd) :int
  "Give WINDOW the ground CH, a character with attributes and a colour pair."
  (window :pointer) (ch :uint32))

(define-c-function ("getcurx" %getcurx) :int
  "The column of WINDOW's cursor, from 0."
  (window :pointer))

(define-c-function ("keyname" %keyname) :string
  "The name ncurses gives the key CODE, such as kUP5."
  (code :int))

(define-c-function ("typeahead" %typeahead) :int
  "Have ncurses look for typed keys on FD while drawing, or never with -1."
  (fd :int))

(defmacro c-variable (name type &optional (returned type))
  "The value of the C library's variable NAME, of the alien TYPE. ncurses
built as openSUSE builds it gives its variables only through functions, _nc_
and the name: there, what that function gives, of the alien type RETURNED."
  `(if (sb-sys:find-dynamic-foreign-symbol-address ,name)
       (sb-alien:extern-alien ,name ,type)
       (sb-alien:alien-funcall (sb-alien:extern-alien ,(format nil "_nc_~a" name) (function ,returned)))))

(defconstant +a-reverse+ (ash 1 18) "The ncurses A_REVERSE attribute bit.")
(defconstant +a-bold+ (ash 1 21) "The ncurses A_BOLD attribute bit.")
(defconstant +a-underline+ (ash 1 17) "The ncurses A_UNDERLINE attribute bit.")
(defconstant +a-dim+ (ash 1 20) "The ncurses A_DIM attribute bit.")
(defconstant +a-italic+ (ash 1 31) "The ncurses A_ITALIC attribute bit.")

(defvar *colours* nil "True when the terminal supports colours and they are initialised.")
(defvar *terminal-colours* 0 "Number of colours the terminal reports (8, 16, 256, or 16777216 for 24-bit colour).")
(defvar *screen* nil "The ncurses screen Tuatara draws on, NIL before it starts.")
(defvar *colours-wanted* :auto
  "The colours the screen was started for (WANTED-COLOURS), to tell when
*TUI-COLOURS* asks for others.")
(defvar *colours-why* ""
  "What decided the terminal's colours, as M-x self-check says it: from
COLORTERM, from TERM, NO_COLOR or *TUI-COLOURS*.")
(defvar *direct-colour* nil
  "True when the terminal shows 24-bit colour: a theme's #rrggbb colours are sent
exactly, rather than as the nearest of 256.")
(defvar *terminal-pairs* 0 "Number of colour pairs the terminal reports.")
(defvar *pairs* (make-hash-table :test 'equal) "Colour pairs allocated so far: (FG . BG) to pair number.")
(defvar *next-pair* 1 "The next colour pair number to allocate.")
(defvar *spec-cache* (tuatara.display:make-face-cache) "Face spec to attribute bits, kept until a face changes.")
(defvar *background-generation* -1
  "The face generation the window's background was last painted for; -1 for
a window not painted yet.")

(defun colour-pair (n)
  "Colour pair N as attributes take it here: above ncurses's own bits, given
to it apart (ATTRIBUTES-ON), so that pairs past 255 can be used."
  (ash n 32))

(defun attributes-on (window attrs)
  "Write what follows in WINDOW with ATTRS, the bits and the colour pair of
SPEC-ATTRIBUTES, the pair given as ncurses's extended one."
  (sb-alien:with-alien ((pair sb-alien:int (ash attrs -32)))
    (%wattr-set window (ldb (byte 32 0) attrs) 0 (sb-alien:alien-sap (sb-alien:addr pair)))))

(defun attributes-off (window)
  "Write what follows in WINDOW plain again."
  (%wattr-set window 0 0 (load-time-value (null-pointer) t)))

(defun background-character (attrs)
  "ATTRS, as SPEC-ATTRIBUTES gives them, as a blank character carrying them
for the window's background (its pair, one of the first made, in its bits)."
  (logior (ldb (byte 32 0) attrs) (ash (min 255 (ash attrs -32)) 8) 32))

(defun terminal-colour (colour)
  "Two values for COLOUR (a name, an integer, a string \"#rrggbb\" or NIL): the
terminal colour number (-1 for the terminal's default) and extra attribute bits
that stand in for a bright colour the terminal lacks (bright black becomes dim,
other bright colours become bold). A #rrggbb colour is sent exactly where the
terminal shows 24-bit colour, else it becomes the nearest of the terminal's
colours (256, or the basic 16 or 8), as does one of the 256 on a terminal of
16 or 8. With no colours every colour is the terminal's default."
  (flet ((nearest (hex)
           (tuatara.display:nearest-palette-index
            hex (cond ((>= *terminal-colours* 256) 256) ((>= *terminal-colours* 16) 16) (t 8)))))
    (let ((n (cond ((null colour) -1)
                   ((and (integerp colour) (<= 16 colour 255) (< *terminal-colours* 256))
                    (nearest (tuatara.display:colour-hex colour)))
                   ((integerp colour) colour)
                   ((stringp colour)
                    (multiple-value-bind (r g b) (tuatara.display:parse-hex-colour colour)
                      (cond ((null r) -1)
                            (*direct-colour* (direct-colour-number r g b))
                            (t (nearest colour)))))
                   (t (or (tuatara.display:basic-colour-index colour) -1)))))
      (cond ((or (< n 0) (zerop *terminal-colours*)) (values -1 0))
            ((< n *terminal-colours*) (values n 0))
            ((= n 8) (values -1 +a-dim+))
            ((< n 16) (values (- n 8) +a-bold+))
            (t (values -1 0))))))

(defun pair-for (fg bg)
  "The colour pair for terminal colours FG and BG, allocated on first use; 0
when the terminal has no colours or its pairs are used up. With 24-bit colour
FG and BG may be colours of 24 bits, which only ncurses's extended pairs take."
  (cond ((and (= fg -1) (= bg -1)) 0)
        ((not *colours*) 0)
        (t (let ((key (cons fg bg)))
             (or (gethash key *pairs*)
                 (if (< *next-pair* (min 32767 *terminal-pairs*))
                     (let ((pair *next-pair*))
                       (if *direct-colour*
                           (%init-extended-pair pair fg bg)
                           (%init-pair pair fg bg))
                       (incf *next-pair*)
                       (setf (gethash key *pairs*) pair))
                     0))))))

(defun direct-colour-number (r g b)
  "The colour number of R, G and B (0-255) for a terminal started with 24-bit
colour (xterm-direct256): the 24-bit value, except that a value below 256,
which that terminal takes for its own palette, is given the least green
(#0000ff becomes #0001ff, black #000100). The eye tells no difference from the
colour asked for."
  (let ((value (+ (ash r 16) (ash g 8) b)))
    (if (< value 256) (logior value #x100) value)))

(defun call-with-terminal-description (term function)
  "What FUNCTION, called with no arguments, returns while the installed
description of terminal type TERM is the one in force (for %TIGETNUM and
CAPABILITY-STRING), which is let go afterwards; NIL when no description of
TERM is installed."
  (when (plusp (length term))
    (sb-alien:with-alien ((failure sb-alien:int 0))
      (when (zerop (%setupterm term 1 (sb-alien:alien-sap (sb-alien:addr failure))))
        (unwind-protect (funcall function)
          (%del-curterm (c-variable "cur_term" sb-sys:system-area-pointer)))))))

(defun terminfo-colours (term)
  "How many colours the installed description of terminal type TERM gives (0
for none), or NIL when there is none installed."
  (call-with-terminal-description term (lambda () (max 0 (%tigetnum "colors")))))

;; ncurses' own names of the key capabilities, then the modified keys xterm
;; added (kUP5 is C-up), which a description holds as extended names
(defun key-capability-names ()
  "The names of the terminfo capabilities that are keys: those ncurses knows
(khome, kf1 ...) and the modified cursor and editing keys (kHOM3, kUP5 ...)."
  (append (loop with names = (c-variable "strnames" (array sb-alien:c-string 1000) (* sb-alien:c-string))
                for i from 0
                for name = (sb-alien:deref names i)
                while name
                when (and (char= (char name 0) #\k) (string/= name "kmous"))
                  collect name)
          '("kUP" "kDN")
          (loop for key in '("DC" "DN" "END" "HOM" "IC" "LFT" "NXT" "PRV" "RIT" "UP")
                append (loop for modifiers from 3 to 7
                             collect (format nil "k~a~d" key modifiers)))))

(defun capability-string (name)
  "The string capability NAME of the terminal description in force, or NIL
when it has none."
  (let ((address (sb-sys:sap-int (%tigetstr name))))
    ;; 0: none; all bits set ((char *) -1): NAME is no string capability
    (unless (or (zerop address) (= address (ldb (byte 64 0) -1)))
      (tuatara.runtime:sap-string (sb-sys:int-sap address)))))

(defun terminal-unfit-words (&optional (term (tuatara.runtime:own-variable "TERM")))
  "Why Tuatara cannot be shown in a terminal of type TERM (the environment's), as
a sentence without its end: TERM is not set, no description of it is installed,
or by it the terminal cannot move its cursor, as with dumb; NIL when it can, or
when ncurses, which reads the descriptions, is missing."
  (if (zerop (length term))
      "TERM is not set, so what this terminal can do is not known"
      (when (ncurses-loaded-p)
        (ecase (call-with-terminal-description term (lambda () (if (capability-string "cup") :moves :stays)))
          (:moves nil)
          (:stays (format nil "this terminal cannot move its cursor (TERM is ~a)" term))
          ((nil) (format nil "no description of this terminal is installed (TERM is ~a)" term))))))

(defun terminal-key-strings (term)
  "What the terminal TERM sends for each of its keys, by its installed
description: a list of (NAME . STRING), NAME a key capability's name; NIL when
no description of TERM is installed."
  (call-with-terminal-description term (lambda ()
                                         (loop for name in (key-capability-names)
                                               for string = (capability-string name)
                                               when (plusp (length string))
                                                 collect (cons name string)))))

(defun define-terminal-keys (keys)
  "Let the screen in force read each string of KEYS, from
TERMINAL-KEY-STRINGS, as the key of its name, where its own description has
another string for that key. With a screen started for 24-bit colour, the
keys the terminal sends its own way (Home in tmux, ESC [ 1 ~) are read too."
  (loop for (name . string) in keys
        for own = (capability-string name)
        for code = (and own (string/= own string) (%key-defined own))
        when (and code (plusp code) (/= (%key-defined string) code))
          do (%define-key string code)))

(defun wanted-colours (&key (setting *tui-colours*) (no-color (tuatara.runtime:own-variable "NO_COLOR")))
  "The colours asked for: *TUI-COLOURS* when it says (:24-BIT, 256, 16, 8 or
NIL), else NIL where NO_COLOR is set (not empty), else :AUTO."
  (cond ((not (eq setting :auto)) setting)
        ((plusp (length no-color)) nil)
        (t :auto)))

(defun direct-terminal-type (&key (term (tuatara.runtime:own-variable "TERM"))
                                  (colorterm (tuatara.runtime:own-variable "COLORTERM"))
                                  (wanted (wanted-colours)) (term-colours (terminfo-colours term)))
  "The terminal type to start ncurses with for 24-bit colour, or NIL to go on
with TERM. The type is xterm-direct256 (xterm-256color with 24-bit colour,
whose numbers below 256 stay the palette's). It is chosen when WANTED is
:24-BIT, or :AUTO and the terminal says it shows 24-bit colour (COLORTERM
truecolor or 24bit) and is no Linux console, whose colours are its own, and
TERM-COLOURS, the colours of TERM's description, are 8 or more or there is no
description of it installed. Either way only when xterm-direct256's own
description is installed."
  (and (case wanted
         (:24-bit t)
         (:auto (and (member colorterm '("truecolor" "24bit") :test #'string-equal)
                     (not (uiop:string-prefix-p "linux" term))
                     (or (null term-colours) (>= term-colours 8))))
         (t nil))
       (terminfo-colours "xterm-direct256")
       "xterm-direct256"))

(defun colours-used (wanted colours direct)
  "How many colours to use, and what decided it in words, as two values: of the
COLOURS the terminal description gives, as WANTED asks (WANTED-COLOURS), DIRECT
true when ncurses was started for 24-bit colour."
  (cond ((null wanted)
         (values 0 (if (eq *tui-colours* :auto) "NO_COLOR is set" "*tui-colours* is nil")))
        ((integerp wanted) (values (min wanted colours) (format nil "*tui-colours* ~d" wanted)))
        (direct (values colours (if (eq wanted :24-bit) "*tui-colours* :24-bit" "COLORTERM says so")))
        (t (values colours "from TERM"))))

(defun spec-attributes (spec)
  "The ncurses attribute bits (flags and colour pair) for face SPEC, cached until
a face changes. A change of theme starts the colour pairs afresh, so that
switching themes back and forth never uses the pairs up. For a SPEC underlined
:bar in a colour the terminal can show (BAR-ATTRIBUTES), the bits a bar
cursor's cells take are a second value, as a cons: those of a character, in
the underline's colour and underlined, and those of the bar drawn on an empty
cell (*BAR-CELL*); NIL for any other SPEC."
  (multiple-value-bind (table emptied) (tuatara.display:face-cache-table *spec-cache*)
    (when emptied
      (clrhash *pairs*)
      (setf *next-pair* 1))
    (let ((entry (or (gethash spec table)
                     (setf (gethash spec table)
                           (multiple-value-bind (fg bg flags) (tuatara.display:resolve-face-spec spec)
                             (let ((attrs (multiple-value-bind (fg-number fg-extra) (terminal-colour fg)
                                            (logior (colour-pair (pair-for fg-number (terminal-colour bg)))
                                                    fg-extra
                                                    (if (member :bold flags) +a-bold+ 0)
                                                    (if (member :italic flags) +a-italic+ 0)
                                                    (if (member :underline flags) +a-underline+ 0)
                                                    (if (member :reverse flags) +a-reverse+ 0)
                                                    (if (member :dim flags) +a-dim+ 0))))
                                   (bar (and (member :bar flags) (bar-attributes spec fg bg flags))))
                               (if bar (cons attrs bar) attrs)))))))
      (if (consp entry) (values (car entry) (cdr entry)) (values entry nil)))))

(defparameter *bar-cell* (string (code-char #x258f))
  "What an empty cell under a cursor of a bar's shape other than the real one
shows: U+258F, a thin bar at the cell's left edge.")

(defun bar-attributes (spec fg bg flags)
  "For face SPEC, underlined :bar, whose colours and flags are FG, BG and
FLAGS (TUATARA.DISPLAY:RESOLVE-FACE-SPEC), the bits a cursor of a bar's shape
other than the real one takes, as a cons: a character on it in the underline's
colour, underlined, and the bar of an empty cell (*BAR-CELL*) in that colour on
the cell's ground. NIL where the terminal shows eight colours or fewer, or the
underline has no colour of its own: the cell is then only underlined."
  (let ((colour (tuatara.display:resolve-face-underline-colour spec)))
    (when (and colour *colours* (> *terminal-colours* 8))
      (multiple-value-bind (ink ink-extra) (terminal-colour colour)
        (let ((rest (logior (if (member :bold flags) +a-bold+ 0) (if (member :italic flags) +a-italic+ 0))))
          (flet ((on (ground)
                   (logior (colour-pair (pair-for ink (terminal-colour ground))) ink-extra rest)))
            (let ((ground (if (member :reverse flags) fg bg)))
              (cons (logior (on ground) +a-underline+) (on ground)))))))))

(defconstant +key-code-yes+ 256 "wget_wch result meaning the value is a function-key code.")

(defconstant +key-resize+ 410 "ncurses' code for the terminal's size having changed.")

(defconstant +key-back-tab+ 353 "ncurses' code for Shift and Tab (KEY_BTAB).")

(defparameter *key-codes*
  '((258 . :down) (259 . :up) (260 . :left) (261 . :right) (262 . :home) (263 . :backspace)
    (265 . :f1) (266 . :f2) (267 . :f3) (268 . :f4) (269 . :f5) (270 . :f6) (271 . :f7) (272 . :f8)
    (273 . :f9) (274 . :f10) (275 . :f11) (276 . :f12)
    (330 . :delete) (331 . :insert) (338 . :page-down) (339 . :page-up) (343 . :enter) (360 . :end)
    (#.+key-back-tab+ . :tab))             ; shift-tab, reported as tab with shift below
  "ncurses key codes and the special keys they stand for.")

(defparameter *shifted-key-codes*
  '((393 . :left) (402 . :right) (337 . :up) (336 . :down) (391 . :home) (386 . :end)
    (383 . :delete) (392 . :insert) (398 . :page-up) (396 . :page-down))
  "ncurses key codes of special keys with Shift, and the keys they stand for.")

(defparameter *key-name-bases*
  '(("UP" . :up) ("DN" . :down) ("LFT" . :left) ("RIT" . :right) ("HOM" . :home) ("END" . :end)
    ("NXT" . :page-down) ("PRV" . :page-up) ("DC" . :delete) ("IC" . :insert))
  "The special keys by the names terminal descriptions give them with modifiers
(kUP5: Control and up).")

(defun modifier-flags (number)
  "The modifiers a terminal's modifier NUMBER stands for (one more than the sum
of 1 Shift, 2 Alt, 4 Control, as xterm and kitty send it), as three values:
shift, meta and control."
  (let ((bits (max 0 (1- number))))
    (values (logtest bits 1) (logtest bits 2) (logtest bits 4))))

(defun modifier-bits (field)
  "The modifiers a terminal's modifier FIELD, text, stands for (MODIFIER-FLAGS;
NIL for none), as three values: shift, meta and control."
  (modifier-flags (or (and field (tuatara.text:whole-number (first (uiop:split-string field :separator ":")))) 1)))

(defun key-name-key (name)
  "The KEY a terminal description's NAME for a special key with modifiers
stands for (kUP5, kLFT3, kDC2), or NIL."
  (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "^k([A-Z]+)([2-8])$" (or name ""))
    (let ((base (and match (cdr (assoc (aref groups 0) *key-name-bases* :test #'string=)))))
      (when base
        (multiple-value-bind (shift meta ctrl) (modifier-bits (aref groups 1))
          (tuatara.frontend:make-key base :ctrl ctrl :meta meta :shift shift))))))

(defvar *named-keys* (make-hash-table)
  "The KEY (or NIL) each ncurses key code its terminal description names
stands for (KEY-NAME-KEY), looked up once for the screen in force.")

(defun ncurses-key (code)
  "The KEY an ncurses key CODE stands for, or NIL for one of no use here: the
special keys, with Shift, F13 to F60 as F1 to F12 with Shift, Control, both or
Alt (as xterm numbers them), and those with modifiers the terminal's
description names (KEY-NAME-KEY), kept in *NAMED-KEYS*."
  (let ((base (cdr (assoc code *key-codes*))) (shifted (cdr (assoc code *shifted-key-codes*))))
    (cond (base (tuatara.frontend:make-key base))
          (shifted (tuatara.frontend:make-key shifted :shift t))
          ((<= 277 code 324)
           (multiple-value-bind (group n) (floor (- code 265) 12)
             (tuatara.frontend:make-key (intern (format nil "F~d" (1+ n)) :keyword)
                                        :shift (and (member group '(1 3)) t)
                                        :ctrl (and (member group '(2 3)) t)
                                        :meta (= group 4))))
          (t (multiple-value-bind (key known) (gethash code *named-keys*)
               (if known
                   key
                   (setf (gethash code *named-keys*)
                         (key-name-key (tuatara.runtime:ignoring-errors-reported ("naming the key ~d" code)
                                         (%keyname code))))))))))

(defvar *keys-given-back* '()
  "The character codes typed while the terminal's answer was read
\(GIVE-BACK-KEYS), read before anything the terminal sends after them: keys
waiting that the terminal no longer has to send.")

(defvar *kitty-keyboard-decided* nil
  "True once the terminal frontend has decided on the kitty keyboard protocol,
at the first key read (after the init file has had its say).")

(defvar *kitty-keyboard-on* nil
  "True while the terminal sends keys by the kitty keyboard protocol, switched on
by FRONTEND-START (KITTY-KEYBOARD-SUPPORTED-P): Escape, Alt and Control keys
then come as CSI ... u sequences, read without a timer.")

(defvar *altgr-held* nil
  "True while the terminal has reported AltGr pressed and not let go since.")

(defvar *kitty-flags* nil
  "The flags of the kitty keyboard protocol asked of the terminal, or NIL when it is off.")

(defvar *terminal-answers* :unasked
  "What the terminal said when asked at the start (ASK-TERMINAL), a list of
:KEYBOARD, :PICTURES and :SHARED with whether it does each; :UNASKED before.")

(defvar *shown-cursor-shape* nil
  "The cursor shape last sent to the terminal, so that it is sent only when it changes.")

(defvar *shown-cursor-colour* nil
  "The cursor colour last sent to the terminal (#rrggbb, or :DEFAULT for the
terminal's own), so that it is sent only when it changes.")

(defvar *frame-hash* 0
  "A hash of the rows of the frame being painted, as FRONTEND-PUT-ROW was
given them (FRAME-ROW-HASH), and of the pictures drawn in place of text
\(FRONTEND-PUT-IMAGE), worked out without making garbage.")

(defvar *shown-frame* nil
  "What the frame last sent to the terminal showed (FRAME-SEEN): a frame the
same is not sent again. NIL when the next must be sent whatever it shows.")

(defclass tui-frontend ()
  ((painted-rows :initform (vector) :accessor tui-painted-rows
                 :documentation "The rows of the frame being painted as FRONTEND-PUT-ROW was given them: the
string, face and spans of each in turn, NIL for a row not painted.")
   (shown-rows :initform (vector) :accessor tui-shown-rows
               :documentation "The rows of the frame last sent to the terminal, as TUI-PAINTED-ROWS has them.")
   (window :initform nil :accessor tui-window
           :documentation "The ncurses stdscr pointer while started.")
   (wake :initform nil :accessor tui-wake
         :documentation "The wake pipe (TUATARA.IO:MAKE-WAKE-PIPE) reading keys waits on besides the
terminal, while started.")
   (frame :initform nil :accessor tui-frame
          :documentation "The editor's frame the terminal shows, of those that take turns on it.")
   (mouse :initform nil :accessor tui-mouse :documentation "True while the terminal reports the mouse.")
   (clicks :initform nil :accessor tui-clicks
           :documentation "The first button's last press: (COLUMN ROW TIME COUNT), to tell a second
and third press there.")
   (padding :initform '(0 0 0 0) :accessor tui-padding
            :documentation "The room in cells round the text, as last taken from *TUI-PADDING*: top,
right, bottom and left.")
   (pending :initform '() :accessor tui-pending
            :documentation "Events to hand the editor before reading the terminal, oldest first: a
resize the padding made.")
   (images :initform (make-hash-table) :accessor tui-images
           :documentation "The pictures the terminal has been sent, by their number there: each a
list of the IMAGE, the columns and rows it was last placed in, and whether the
frame being painted has it.")
   (placing :initform '() :accessor tui-placing
            :documentation "The pictures the frame being painted places at their cells, where the
terminal draws no picture in place of text (PICTURES-IN-TEXT-P): each a list of
the picture's number, its placement's number, the row and column, and the
control keys of its size.")
   (placed :initform '() :accessor tui-placed
           :documentation "The pictures the frame painted last placed at their cells, as TUI-PLACING has them.")
   (next-image :initform 0 :accessor tui-next-image
               :documentation "How many pictures have been sent to the terminal: the next one's
number there is made from it (KITTY-IMAGE-ID), the same again every 4,096
pictures."))
  (:documentation "The ncurses terminal frontend."))

(defun make-tui-frontend ()
  "Return a terminal frontend."
  (make-instance 'tui-frontend))

(defun stdscr ()
  "The ncurses standard screen."
  (c-variable "stdscr" sb-sys:system-area-pointer))

(defvar *saved-stderr* nil
  "The terminal's standard error, a descriptor, while DIVERT-STDERR has it sent to a log; else NIL.")

(defun divert-stderr ()
  "Send standard error to stderr.log in the cache directory while the screen
is the editor's: what SBCL's runtime, a library or a program the editor runs
writes there would land in the middle of the screen. The log holds the
current session's (and that of another session still writing it); the
sessions before are kept beside it (TUATARA.IO:SESSION-LOG)."
  (unless *saved-stderr*
    (let ((saved (tuatara.runtime:duplicate-fd 2 :lowest 10)))
      (if (tuatara.io:stderr-to-session-log "the terminal")
          (setf *saved-stderr* saved)
          (tuatara.runtime:close-fd-quietly saved "the terminal's standard error")))))

(defun restore-stderr ()
  "Give standard error back to the terminal (DIVERT-STDERR), and write there what
the log holds when that is in memory alone (TUATARA.IO:HELD-SESSION-LOG-TEXT)."
  (when *saved-stderr*
    (tuatara.runtime:ignoring-errors-reported ("giving standard error back to the terminal")
      (sb-posix:dup2 *saved-stderr* 2)
      (dolist (line (tuatara.text:text-lines (tuatara.io:held-session-log-text)))
        (write-line (tuatara.display:escape-controls line) *error-output*))
      (finish-output *error-output*))
    (tuatara.runtime:close-fd-quietly *saved-stderr* "the saved standard error")
    (setf *saved-stderr* nil)))

(defun set-terminal-modes (modes on)
  "Switch the terminal's MODES, a list of their numbers (CSI ? number h), on
when ON is true, else off."
  (dolist (mode modes)
    (terminal-control "[?~d~a" mode (if on "h" "l"))))

(defun tell-terminal-mouse (on)
  "Ask the terminal to report the mouse to Tuatara (ON true: its buttons, its
moves while a button is held, the wheel, in SGR's form), or to stop."
  (set-terminal-modes '(1002 1006) on))

(defun mouse-wanted-p ()
  "True when the terminal is to report the mouse: *MOUSE* and *TUI-MOUSE* both
true."
  (and *mouse* *tui-mouse* t))

(defun tell-terminal-pastes (on)
  "Ask the terminal to mark text pasted into it (ON true), so that Tuatara
takes it in as text and never as keys (READ-PASTE), or to stop."
  (set-terminal-modes '(2004) on))

(defun tell-terminal-order (on)
  "Ask the terminal to show the characters of each row in the order they are
sent (ON true: explicit mode, CSI 8 l). Tuatara sends right-to-left text
already in the order it is read, so a terminal that turns such text round
itself would turn it back. With ON false, go back to the terminal's own way
\(implicit mode, CSI 8 h). The terminals that do it (those made with GNOME's
VTE) take this request; the others turn nothing round, and leave it."
  (terminal-control (if on "[8l" "[8h")))

(defparameter *reordering-terminals* '("KONSOLE_VERSION" "MLTERM")
  "The environment variables that name a terminal turning right-to-left text
round itself, unasked and whatever it is asked (Konsole, mlterm): Tuatara
sends such a terminal its text in the order it is stored.")

(defmethod tuatara.frontend:frontend-reorders-text-p ((f tui-frontend))
  "True when the terminal is one of *REORDERING-TERMINALS*."
  (and (find-if (lambda (name) (let ((value (tuatara.runtime:own-variable name))) (and value (plusp (length value)))))
                *reordering-terminals*)
       t))

(defmethod tuatara.frontend:frontend-frame ((f tui-frontend))
  (tui-frame f))

(defmethod (setf tuatara.frontend:frontend-frame) (frame (f tui-frontend))
  (setf (tui-frame f) frame))

(defmethod tuatara.frontend:frontend-start ((f tui-frontend))
  (load-ncurses)
  (%setlocale 6 "")                     ; LC_ALL: let ncurses handle UTF-8
  (setf *screen* nil)
  (start-screen f)
  (divert-stderr)
  (setf *kitty-keyboard-decided* nil
        *terminal-answers* :unasked)
  (setf (tui-mouse f) (mouse-wanted-p))
  (when (tui-mouse f) (tell-terminal-mouse t))
  (tell-terminal-pastes t)
  (tell-terminal-order t)
  (setf (tui-wake f) (tuatara.io:make-wake-pipe))
  (watch-terminal-size f))

(defun give-up-lending (&optional signal info context)
  "Note that the terminal lent to a program is given up; elsewhere, nothing. It
takes what a handler of a signal is given."
  (declare (ignore signal info context))
  (let ((given-up tuatara.frontend:*terminal-lent*))
    (when given-up (setf (car given-up) t))))

(defun ask-to-end-again ()
  "Send this process the SIGTERM it was sent while the terminal was lent, now that it is not."
  (sb-posix:kill (sb-posix:getpid) sb-unix:sigterm))

(defun holding-terminal-signals (function)
  "Call FUNCTION, the terminal lent to a program in it, with a cons whose car
turns true once C-c or C-\\ is typed there, the terminal hangs up or the
editor is asked to end (SIGTERM, as at logout), which then happens as at any
other time once FUNCTION has returned (FRONTEND-LEND-TERMINAL). The keys of a
terminal that is not the editor's own make signals, sent to the editor and not
to the program, which gpg-agent runs apart from the terminal: by their
standard they would end the editor (SIGINT, SIGQUIT) or halt it (SIGTSTP,
C-z)."
  (let ((given-up (list nil)) (ending nil)
        ;; the editor's own, which gives the terminal up and ends it; a client has none
        (handler tuatara.frontend:*ending-handler*))
    (unwind-protect
         (progn
           (setf tuatara.frontend:*terminal-lent* given-up)
           (unless handler
             (sb-sys:enable-interrupt sb-unix:sigterm (lambda (signal info context)
                                                        (declare (ignore signal info context))
                                                        (setf ending t)
                                                        (give-up-lending)))
             (sb-sys:enable-interrupt sb-unix:sigint #'give-up-lending))
           (sb-sys:enable-interrupt sb-unix:sigquit #'give-up-lending)
           ;; a function that does nothing: a signal ignored would be ignored in the programs started too
           (sb-sys:enable-interrupt sb-unix:sigtstp (lambda (signal info context)
                                                      (declare (ignore signal info context))))
           (when tuatara.frontend:*ending-asked* (give-up-lending))
           (funcall function given-up))
      (unless handler
        (sb-sys:enable-interrupt sb-unix:sigint #'sb-unix::sigint-handler)
        (sb-sys:enable-interrupt sb-unix:sigterm #'sb-unix::sigterm-handler))
      (sb-sys:enable-interrupt sb-unix:sigquit :default)
      (sb-sys:enable-interrupt sb-unix:sigtstp :default)
      (setf tuatara.frontend:*terminal-lent* nil)
      (when ending (ask-to-end-again)))))

(sb-ext:defglobal **terminal-resized** (list nil)
  "A cell holding true from when the terminal's size changed (SIGWINCH) until
FOLLOW-TERMINAL-SIZE has looked at it.")

(sb-ext:defglobal **frontend-woken** (list nil)
  "A cell holding true from FRONTEND-WAKE until the wait for events has returned
the tick it asks for: the wake pipe is written by a resize as well.")

(defun wake-gives-tick-p ()
  "True when the wake pipe, just drained, was written for a tick: by
FRONTEND-WAKE, or by nothing but a resize that was not one (the size is the
same); a resize alone gives none, ncurses being told of it instead."
  (or (shiftf (car **frontend-woken**) nil) (not (car **terminal-resized**))))

(defun follow-terminal-size (f)
  "When the terminal's size changed since this was last called, tell ncurses
the size it has now, which has it give the next read KEY_RESIZE."
  (when (shiftf (car **terminal-resized**) nil)
    (multiple-value-bind (rows columns) (tuatara.io:terminal-window-size 1)
      (unless rows
        (setf (values rows columns) (tuatara.io:terminal-window-size 0)))
      (when (and rows (plusp rows) (plusp columns)
                 (or (/= rows (%getmaxy (tui-window f))) (/= columns (%getmaxx (tui-window f)))))
        (%resizeterm rows columns)))))

(defun watch-terminal-size (f)
  "Have the terminal's size changing (SIGWINCH) wake the wait for events of F,
in place of ncurses' own handler, so that the wait needs no timeout."
  (sb-sys:enable-interrupt sb-unix:sigwinch
                           (lambda (signal info context)
                             (declare (ignore signal info context))
                             (setf (car **terminal-resized**) t)
                             (let ((wake (tui-wake f)))
                               (when wake (tuatara.io:wake wake))))))

(defun newterm-without-hard-tabs (type)
  "A new ncurses screen on standard output and input for the terminal TYPE
\(NEWTERM), told never to move the cursor with a tab character: a terminal
keeps such a tab in the cells it passes over, where a copy of the screen
takes it for text. ncurses reads that from NCURSES_NO_HARD_TABS as it starts,
which is set only meanwhile, so that programs started later do not inherit it."
  (let ((before (tuatara.runtime:own-variable "NCURSES_NO_HARD_TABS")))
    (sb-posix:setenv "NCURSES_NO_HARD_TABS" "1" 1)
    (unwind-protect (%newterm type (c-variable "stdout" sb-sys:system-area-pointer)
                              (c-variable "stdin" sb-sys:system-area-pointer))
      (if before
          (sb-posix:setenv "NCURSES_NO_HARD_TABS" before 1)
          (sb-posix:unsetenv "NCURSES_NO_HARD_TABS")))))

(defun start-screen (f)
  "Start ncurses on the terminal for the colours asked for (WANTED-COLOURS):
the first time, or again in place of the screen before, which has ended."
  ;; for 24-bit colour ncurses needs a terminal description that has it, named
  ;; to it alone: the environment, which programs started meanwhile read, keeps
  ;; TERM as it is
  (let* ((wanted (wanted-colours))
         (direct (direct-terminal-type :wanted wanted))
         (term (tuatara.runtime:own-variable "TERM"))
         (keys (and direct (terminal-key-strings term)))
         (before *screen*)
         (screen (newterm-without-hard-tabs (or direct term))))
    (when (null-pointer-p screen)
      (error "The terminal ~a is not known (TERM)" (or term "not set")))
    (%set-term screen)
    ;; ncurses reads the keys of its description once keypad mode is on
    (%keypad (stdscr) t)
    (define-terminal-keys keys)
    (clrhash *named-keys*)
    (when before (%delscreen before))
    (setf *screen* screen *colours-wanted* wanted)
    (setf *colours* (and wanted (%has-colors) (zerop (%start-color))))
    (multiple-value-bind (count why)
        (colours-used wanted (if *colours* (c-variable "COLORS" sb-alien:int) 0) direct)
      (setf *terminal-colours* count *colours-why* why)))
  (setf (tui-window f) (stdscr))
  ;; nonl: the return key arrives as itself (13), not made a newline, so that
  ;; C-j (10) is a key of its own
  (%raw) (%noecho) (%nonl)
  (when *colours*
    (%use-default-colors)
    (setf *terminal-pairs* (c-variable "COLOR_PAIRS" sb-alien:int)
          *direct-colour* (>= *terminal-colours* #x1000000)
          *next-pair* 1)
    (clrhash *pairs*)
    (clrhash (tuatara.display:face-cache-table *spec-cache*)))
  ;; frames painted whole, keys waiting or not: the editor decides when to skip one
  (%typeahead -1)
  (%set-escdelay 25)
  (%curs-set 1)
  ;; a new screen's window has no background yet
  (setf *background-generation* -1))

(defun kitty-keyboard (on)
  "Switch the kitty keyboard protocol on (ON true) or back off: on, keys are
told apart (1) and a key with Shift is reported with what it types (4).
Under *ALTGR-AS-META* every key comes as a sequence (8), with what it types
(16), and as pressed and let go (2), so that AltGr held is known; and the
terminal says when it loses the focus, as AltGr let go then is not reported.
Either way AltGr is taken as not held."
  (setf *altgr-held* nil)
  (cond ((not on)
         (terminal-control "[<u")
         (when (eql *kitty-flags* 31) (terminal-control "[?1004l"))
         (setf *kitty-flags* nil))
        (t
         (setf *kitty-flags* (if *altgr-as-meta* 31 5))
         (terminal-control "[>~du" *kitty-flags*)
         (when (eql *kitty-flags* 31) (terminal-control "[?1004h")))))

(defun give-terminal-back (f)
  "Leave F's terminal as it was before the editor: its pictures gone, and its
cursor, keys, mouse, pastes and order of characters its own again; ncurses
ended."
  (forget-images f t)
  (terminal-control "[0 q")
  (terminal-control "]112~c" (code-char 7))
  (when *kitty-keyboard-on* (kitty-keyboard nil))
  (when (tui-mouse f) (tell-terminal-mouse nil))
  (tell-terminal-pastes nil)
  (tell-terminal-order nil)
  (setf *shown-cursor-shape* nil *shown-cursor-colour* nil)
  (%endwin))

(defun take-terminal-again (f kitty mouse)
  "Take F's terminal back after GIVE-TERMINAL-BACK: the screen painted whole,
as what was drawn on it meanwhile is gone, and then, on that screen, the kitty
keyboard protocol on again when KITTY, the mouse reported when MOUSE, pastes
marked and characters shown in the order sent. The terminal keeps the kitty
keyboard's modes for its main and alternate screens apart, so they are asked
for once the editor's screen is back."
  (%clearok (tui-window f) t)
  (setf *shown-frame* nil)
  (%wrefresh (tui-window f))
  (when kitty (kitty-keyboard t))
  (when mouse (tell-terminal-mouse t))
  (tell-terminal-pastes t)
  (tell-terminal-order t))

(defmethod tuatara.frontend:frontend-stop ((f tui-frontend))
  (finish-clipboard-writing 1)
  (stop-clipboard-watch)
  (forget-shared-pictures)
  (sb-sys:enable-interrupt sb-unix:sigwinch :default)
  (let ((wake (tui-wake f)))
    (when wake
      (setf (tui-wake f) nil)
      (tuatara.io:close-wake-pipe wake)))
  (when (tui-window f)
    (give-terminal-back f)
    (setf *kitty-keyboard-on* nil (tui-mouse f) nil (tui-window f) nil))
  (restore-stderr))

(defmethod tuatara.frontend:frontend-terminal-device ((f tui-frontend))
  (and (tui-window f) (tuatara.runtime:ignoring-errors-reported ("naming the terminal") (%ttyname 0))))

(defmethod tuatara.frontend:frontend-lend-terminal ((f tui-frontend) function &key words)
  (if (null (tui-window f))
      (funcall function (list nil))
      (holding-terminal-signals
       (lambda (given-up)
         (let ((kitty *kitty-keyboard-on*) (mouse (tui-mouse f)))
           (give-terminal-back f)
           (when words
             (format t "~%~a~%" (tuatara.display:escape-controls words))
             (finish-output))
           (unwind-protect (funcall function given-up)
             (take-terminal-again f kitty mouse)))))))

(defmethod tuatara.frontend:frontend-colour-count ((f tui-frontend))
  (if *colours* *terminal-colours* 0))

(defun terminal-name ()
  "The terminal Tuatara runs in, as far as its environment says: kitty, the
TERM_PROGRAM a terminal sets, else TERM."
  (cond ((tuatara.runtime:own-variable "KITTY_WINDOW_ID") "kitty")
        ((let ((program (tuatara.runtime:own-variable "TERM_PROGRAM"))) (and program (plusp (length program)) program)))
        (t (or (tuatara.runtime:own-variable "TERM") "a terminal"))))

(defmethod tuatara.frontend:frontend-description ((f tui-frontend))
  (format nil "in the terminal (~a)" (terminal-name)))

(defmethod tuatara.frontend:frontend-desktop-style ((f tui-frontend))
  (values nil "the desktop's light or dark style is not known: a terminal does not tell it"))

(defmethod tuatara.frontend:frontend-self-check ((f tui-frontend))
  (let ((colours (tuatara.frontend:frontend-colour-count f))
        (programs (clipboard-programs)))
    (list (cons "Display" (format nil "this terminal (TERM ~a), ~a (~a), ~a"
                                  (or (tuatara.runtime:own-variable "TERM") "not set")
                                  (cond ((>= colours 16777216) "24-bit colour")
                                        ((plusp colours) (format nil "~d colours" colours))
                                        (t "no colours"))
                                  *colours-why*
                                  (cond ((tuatara.frontend:frontend-images-p f) "pictures (kitty graphics)")
                                        ((null *tui-pictures*) "no pictures (*tui-pictures* is nil)")
                                        ((multiplexer-p)
                                         "no pictures (inside tmux or screen; *tui-pictures* t sends them)")
                                        (t "no pictures (the terminal does not say it draws kitty's)"))))
          (cons "Clipboard" (if programs
                                (format nil
                                        "~a and ~a"
                                        (file-namestring (first (first programs)))
                                        (file-namestring (first (second programs))))
                                "no program for it found (wl-copy, xclip or xsel): kills stay in the editor")))))

(defun inner-size (f)
  "Two values: the columns and rows of F's terminal inside the room round the
text (TUI-PADDING), which is what the editor has to lay out."
  (destructuring-bind (top right bottom left) (tui-padding f)
    (values (max 1 (- (%getmaxx (tui-window f)) left right))
            (max 1 (- (%getmaxy (tui-window f)) top bottom)))))

(defmethod tuatara.frontend:frontend-size ((f tui-frontend))
  (inner-size f))

(defun resize-event (f)
  "An event saying F's terminal is now the size it is (INNER-SIZE)."
  (multiple-value-bind (width height) (inner-size f)
    (tuatara.frontend:make-event :resize :width width :height height)))

(defun queue-resize (f)
  "Have F give the editor a RESIZE-EVENT after the events already waiting."
  (setf (tui-pending f) (append (tui-pending f) (list (resize-event f)))))

(defun kitty-flags-follow-setting ()
  "Ask the terminal again for the kitty keyboard protocol's flags when
*ALTGR-AS-META* was changed since they were asked for, and the protocol is on."
  (when (and *kitty-keyboard-on* *kitty-flags* (not (eql *kitty-flags* (if *altgr-as-meta* 31 5))))
    (kitty-keyboard nil)
    (kitty-keyboard t)))

(defmethod tuatara.frontend:frontend-settings-changed ((f tui-frontend))
  (when (tui-window f)
    (kitty-flags-follow-setting)
    ;; other colours asked for: the screen started again for them, and drawn whole
    (unless (eql (wanted-colours) *colours-wanted*)
      (%endwin)
      (start-screen f)
      (setf *shown-cursor-shape* nil *shown-cursor-colour* nil *shown-frame* nil)
      (%clearok (tui-window f) t)
      (queue-resize f))
    (unless (eq (mouse-wanted-p) (tui-mouse f))
      (setf (tui-mouse f) (mouse-wanted-p))
      (tell-terminal-mouse (tui-mouse f)))
    (let ((sides (multiple-value-list (tuatara.frontend:padding-sides *tui-padding*))))
      (unless (equal sides (tui-padding f))
        (setf (tui-padding f) sides)
        (queue-resize f)))))

(defun read-wide-char (window)
  "Two values from wget_wch: the status (0 for a character, 256 for a key code, -1 for none) and the value. The keys
handed back (GIVE-BACK-KEYS) come first."
  (when *keys-given-back*
    (return-from read-wide-char (values 0 (pop *keys-given-back*))))
  (sb-alien:with-alien ((wch (sb-alien:unsigned 32) 0))
    (let ((status (%wget-wch window (sb-alien:alien-sap (sb-alien:addr wch)))))
      (values status wch))))

(defun char-key (code &key meta)
  "The KEY for a character CODE from the terminal, decoding control characters:
13 is the return key, 10 C-j, 28 to 31 C-\\, C-], C-^ and C-_ (what C-/ sends).
NIL for any other character typing does not put in text
\(TUATARA.FRONTEND:TYPABLE-CODE-P), such as an 8-bit control (C1) character."
  (cond ((= code 27) (tuatara.frontend:make-key :escape :meta meta))
        ((= code 13) (tuatara.frontend:make-key :enter :meta meta))
        ((= code 9) (tuatara.frontend:make-key :tab :meta meta))
        ((= code 127) (tuatara.frontend:make-key :backspace :meta meta))
        ((= code 0) (tuatara.frontend:make-key #\Space :ctrl t :meta meta))
        ((< code 27) (tuatara.frontend:make-key (code-char (+ code 96)) :ctrl t :meta meta))
        ((< code 32) (tuatara.frontend:make-key (code-char (+ code 64)) :ctrl t :meta meta))
        ((not (tuatara.frontend:typable-code-p code)) nil)
        (meta (tuatara.frontend:make-key (code-char code) :meta t))
        (t (plain-key (code-char code)))))

(defun decide-kitty-keyboard ()
  "Switch the kitty keyboard protocol on where *KITTY-KEYBOARD* and the terminal
say so (KITTY-KEYBOARD-SUPPORTED-P), once."
  (unless *kitty-keyboard-decided*
    (setf *kitty-keyboard-decided* t
          *kitty-keyboard-on* (case *kitty-keyboard*
                                ((nil) nil)
                                ((t) t)
                                (t (terminal-answer :keyboard))))
    (when *kitty-keyboard-on*
      (kitty-keyboard t))))

(defun read-terminal-reply (seconds done)
  "The octets the terminal sends on standard input within SECONDS, read
straight from it (before ncurses reads any), until DONE, a function of the
octets so far, is true."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buffer (make-array 256 :element-type '(unsigned-byte 8)))
        (deadline (tuatara.runtime:deadline-in seconds)))
    (loop
      (let ((left (tuatara.runtime:seconds-left deadline)))
        (when (or (<= left 0) (funcall done octets)) (return octets))
        (let ((ready (tuatara.io:wait-for-fds '(0) left)))
          (when (and (consp ready) (member 0 ready))
            (multiple-value-bind (n errno)
                (tuatara.io:with-octets-sap (sap buffer) (sb-unix:unix-read 0 sap (length buffer)))
              (cond ((and n (plusp n))
                     (loop for i below n do (vector-push-extend (aref buffer i) octets)))
                    ;; a signal ended the read before any octets came: wait again
                    ((eql errno sb-posix:eintr))
                    (t (return octets))))))))))

(defvar *terminal-answer-late* nil
  "True once the terminal was asked what it does (ASK-TERMINAL) and had not
answered it all in the time given, until the last of the answers comes: only
then may an answer come among the keys.")

(defun terminal-answer (key)
  "Whether the terminal does KEY, as it said when asked (ASK-TERMINAL, the
first time anything wants to know): :KEYBOARD, the kitty keyboard protocol;
:PICTURES, kitty's pictures; :SHARED, pictures read from shared memory."
  (when (eq *terminal-answers* :unasked)
    (setf *terminal-answers* (or (tuatara.runtime:ignoring-errors-reported ("asking the terminal what it does")
                                   (ask-terminal))
                                 '())))
  (getf *terminal-answers* key))

(defun ask-terminal ()
  "Ask the terminal, in one go, whether it speaks the kitty keyboard protocol
\(CSI ? u). Ask also whether it draws kitty's pictures (a picture of one pixel
offered to it, not kept) and, on this machine, whether it reads them from
shared memory (one more such picture, put there). Pictures are not asked
about inside tmux or screen (MULTIPLEXER-P). Then ask for its primary device
attributes (CSI c), which every terminal answers after the rest, so that one
that knows none of these answers only that, and nothing waits longer than a
quarter of a second. Keys typed meanwhile are handed back. Returns the
answers as TERMINAL-ANSWERS-IN reads them."
  (let* ((pictures (not (multiplexer-p)))
         (shared (and pictures (local-terminal-p) (shared-probe))))
    (unwind-protect
         (progn
           (when pictures
             (kitty-command "a=q,i=31,s=1,v=1,t=d,f=24" "AAAA"))
           (when shared
             (kitty-command "a=q,i=32,s=1,v=1,t=s,f=24,S=3" (shared-name-payload shared)))
           (terminal-control "[?u")
           (terminal-control "[c")
           (let* ((attributes (format nil "~c\\[\\?[0-9;]*c" #\Escape))
                  (reply (read-terminal-reply
                          1/4 (lambda (octets)
                                (cl-ppcre:scan attributes
                                               (sb-ext:octets-to-string octets :external-format :latin-1)))))
                  (text (sb-ext:octets-to-string reply :external-format :latin-1)))
             (setf *terminal-answer-late* (not (cl-ppcre:scan attributes text)))
             (give-back-keys (cl-ppcre:regex-replace-all
                              (format nil "~c\\[\\?[0-9;]*[uc]|~c_G[^~c]*~c\\\\" #\Escape #\Escape #\Escape #\Escape)
                              text ""))
             (terminal-answers-in text)))
      (when shared
        (handler-case (sb-posix:unlink (shared-picture-path shared)) (sb-posix:syscall-error () nil))))))

(defun multiplexer-p ()
  "True when Tuatara runs inside tmux or screen, which take a picture's
commands for something else (the window's title), so that pictures are asked
about and shown there only when *TUI-PICTURES* is T."
  (let ((term (or (tuatara.runtime:own-variable "TERM") "")))
    (or (tuatara.runtime:own-variable "TMUX") (tuatara.runtime:own-variable "STY")
        (uiop:string-prefix-p "screen" term) (uiop:string-prefix-p "tmux" term))))

(defun shared-probe ()
  "The name of a new shared memory object holding one black pixel, for
ASK-TERMINAL to offer the terminal; NIL when none could be made."
  (make-shared-picture (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0)))

(defun shared-picture-path (name)
  "Where the shared memory object NAME is in the file system."
  (concatenate 'string "/dev/shm/" name))

(defun shared-name-payload (name)
  "The shared memory object NAME as a graphics command names it: in base 64."
  (let ((octets (sb-ext:string-to-octets (concatenate 'string "/" name) :external-format :latin-1)))
    (tuatara.text:base64-string octets)))

(defun shared-picture-name ()
  "A new name for a shared memory object holding a picture: tuatara-, this
process's number, and a random part no one can guess, new at every start."
  (format nil "tuatara-~d-~a" (sb-posix:getpid) (tuatara.io:random-name)))

(defun make-shared-picture (octets)
  "The name of a new shared memory object holding OCTETS, readable by this
user alone; NIL when none could be made."
  (let* ((name (shared-picture-name))
         (path (shared-picture-path name))
         (fd (handler-case (sb-posix:open path (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-rdwr
                                                     tuatara.runtime:+o-cloexec+)
                                        #o600)
               (sb-posix:syscall-error () nil))))
    (when fd
      (unwind-protect
           (or (tuatara.runtime:ignoring-errors-reported ("writing a picture to ~a" path)
                 (tuatara.io:write-octets fd octets :path name)
                 name)
               (progn (tuatara.runtime:ignoring-errors-reported ("deleting ~a" path) (sb-posix:unlink path))
                      nil))
        (tuatara.runtime:close-fd-quietly fd "the picture ~a" path)))))

(defun terminal-answers-in (text)
  "What TEXT, the terminal's answer to ASK-TERMINAL, says it does, as
TERMINAL-ANSWER has it: :KEYBOARD, :PICTURES and :SHARED, each true or NIL."
  (flet ((ok-p (id) (and (cl-ppcre:scan (format nil "~c_Gi=~d;OK~c\\\\" #\Escape id #\Escape) text) t)))
    (list :keyboard (kitty-keyboard-reply-p text) :pictures (ok-p 31) :shared (ok-p 32))))

(defun give-back-keys (text)
  "Have TEXT, octets as characters, typed while the terminal's answer was read,
read as keys in their order before anything the terminal sends after them,
however many there are (a paste among them). They are read as UTF-8; the
cursor keys a terminal sends in application mode (ESC O A), which ncurses
would read as keys, are read as their CSI form (ESC [ A)."
  (let* ((octets (sb-ext:string-to-octets text :external-format :latin-1))
         (typed (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\Replacement_Character)))
         (typed (cl-ppcre:regex-replace-all (format nil "~cO([ABCDHFPQS])" #\Escape) typed
                                            (format nil "~c[\\1" #\Escape))))
    (setf *keys-given-back* (append *keys-given-back* (map 'list #'char-code typed)))))

(defun kitty-keyboard-reply-p (text)
  "True when TEXT, what the terminal answered, holds a reply to CSI ? u (CSI ?
flags u): it speaks the kitty keyboard protocol."
  (and (cl-ppcre:scan (format nil "~c\\[\\?[0-9]*u" #\Escape) text) t))

(defparameter *kitty-key-codes*
  '((27 . :escape) (13 . :enter) (9 . :tab) (127 . :backspace)
    (57414 . :enter) (57417 . :left) (57418 . :right) (57419 . :up) (57420 . :down)
    (57421 . :page-up) (57422 . :page-down) (57423 . :home) (57424 . :end)
    (57425 . :insert) (57426 . :delete)
    (57399 . #\0) (57400 . #\1) (57401 . #\2) (57402 . #\3) (57403 . #\4) (57404 . #\5)
    (57405 . #\6) (57406 . #\7) (57407 . #\8) (57408 . #\9) (57409 . #\.) (57410 . #\/)
    (57411 . #\*) (57412 . #\-) (57413 . #\+) (57415 . #\=) (57416 . #\,))
  "Key codes of the kitty keyboard protocol that stand for another key: Escape,
return, Tab, backspace, and the keypad's keys.")

(defparameter *us-shifted-characters*
  (let ((table (make-hash-table)))
    (loop for plain across "`1234567890-=[]\\;',./" for shifted across "~!@#$%^&*()_+{}|:\"<>?"
          do (setf (gethash plain table) shifted))
    table)
  "What each key of a US keyboard types with Shift, by what it types without:
the guess for a key kitty's protocol reports with Shift but without what it
types then.")

(defparameter *altgr-key-codes* '(57453 57449)
  "Key codes of the kitty keyboard protocol for AltGr: the third level's
shift key, and the right Alt key, which some terminals report for it.")

(defvar *csi-numbers* (make-array 64 :element-type 'fixnum :initial-element -1)
  "The numbers of the CSI sequence read last by CSI-NUMBERS, each field's
subfields one after another; -1 for one left empty.")

(defvar *csi-field-starts* (make-array 5 :element-type 'fixnum :initial-element 0)
  "Where each of the first four fields of the CSI sequence read last by
CSI-NUMBERS starts in *CSI-NUMBERS*, and, last, where its numbers end.")

(defun csi-numbers (parameters &optional (start 0))
  "Read PARAMETERS from START, the text between CSI and its final character,
into *CSI-NUMBERS* and *CSI-FIELD-STARTS*: fields parted by ; and their
subfields by :, as the kitty keyboard protocol and xterm send them. False,
with nothing read, for parameters with anything but digits in them (a
terminal's answer, CSI ? ...). Nothing is made: the two vectors are filled
again each time."
  (let ((numbers *csi-numbers*) (starts *csi-field-starts*) (n 0) (field 0) (value -1))
    (declare (type (simple-array fixnum (*)) numbers starts) (fixnum n field value start))
    (setf (aref starts 0) 0)
    (flet ((end-number ()
             (when (< n (length numbers))
               (setf (aref numbers n) value)
               (incf n))
             (setf value -1)))
      (loop for i from start below (length parameters)
            for c = (char parameters i)
            for digit = (digit-char-p c)
            do (cond (digit (setf value (min 99999999 (+ (* (max value 0) 10) digit))))
                     ((char= c #\:) (end-number))
                     ((char= c #\;)
                      (end-number)
                      (incf field)
                      (when (< field 4) (setf (aref starts field) n)))
                     (t (return-from csi-numbers nil))))
      (end-number)
      (loop for k from (1+ (min field 3)) to 4 do (setf (aref starts k) n))
      t)))

(defun csi-number (field subfield &optional (default -1))
  "The number at SUBFIELD of FIELD, from 0, of the CSI sequence CSI-NUMBERS
read last; DEFAULT when it is missing or left empty."
  (let ((at (+ (aref *csi-field-starts* field) subfield)))
    (if (and (< field 4) (< at (aref *csi-field-starts* (1+ field))))
        (let ((value (aref *csi-numbers* at))) (if (minusp value) default value))
        default)))

(defun csi-subfields (field)
  "How many subfields FIELD of the CSI sequence CSI-NUMBERS read last has."
  (if (< field 4) (- (aref *csi-field-starts* (1+ field)) (aref *csi-field-starts* field)) 0))

(defvar *plain-keys* (make-array 256 :initial-element nil)
  "The keys of the first 256 characters with no modifier, each made once, as
keys are never changed.")

(defun plain-key (char)
  "The KEY of CHAR with no modifier, the same one each time for the first 256 characters."
  (let ((code (char-code char)))
    (if (< code 256)
        (or (svref *plain-keys* code) (setf (svref *plain-keys* code) (tuatara.frontend:make-key char)))
        (tuatara.frontend:make-key char))))

(defun other-script-letter-p (code)
  "True when CODE is that of a letter of a script other than the Latin one
\(Cyrillic, Greek, Arabic and the rest)."
  (and (>= code #x370) (not (<= #x1e00 code #x1eff)) (alpha-char-p (code-char code))))

(defun altgr-letter (code base text meta)
  "The letter, a to z, of a key pressed with AltGr, when AltGr is held
\(*ALTGR-HELD*), *ALTGR-AS-META* is on, META is not held and TEXT, the code
of the first character it types, is another sign than its letter or -1 for
none (with Control); else NIL. The letter is the key's CODE in the kitty
keyboard protocol, or else its BASE, its place on a US keyboard, as kitty and
foot give the sign AltGr makes as the code; but never for a key whose code is
a letter of another script, as on a Russian layout, which keeps its own
letter. CODE and BASE are -1 when not given."
  (let ((letter (cond ((<= 97 code 122) code)
                      ((and (<= 97 base 122) (not (other-script-letter-p code))) base))))
    (when (and letter *altgr-held* *altgr-as-meta* (not meta)
               (or (minusp text) (char-not-equal (code-char text) (code-char letter))))
      (code-char letter))))

(defun kitty-key (parameters)
  "The KEY a CSI u sequence of the kitty keyboard protocol stands for, its
PARAMETERS the text between CSI and u
\(code[:shifted[:base]];modifiers[:event][;text]); NIL for a key of no use here
\(a lock key alone, a key let go, AltGr, a code past the last character). A key
with Shift is what it types with Shift (M-> rather than M-S-.), as the window
frontend has it (by a US keyboard when the terminal does not say); Shift stays
only on keys that type nothing. A key that types text with neither Control nor
Meta is the character it types, or a string when it types more than one. Under
*ALTGR-AS-META*, a letter key pressed with AltGr is Meta with the letter
\(ALTGR-LETTER). An ordinary key makes nothing but a key of its own with a
modifier."
  (unless (csi-numbers parameters)
    (return-from kitty-key nil))
  (let ((code (csi-number 0 0)))
    (when (= (csi-number 1 1 1) 3)
      (when (member code *altgr-key-codes*) (setf *altgr-held* nil))
      (return-from kitty-key nil))
    (when (or (minusp code)
              (loop for field in '(0 2)
                    thereis (loop for i below (csi-subfields field) thereis (>= (csi-number field i) char-code-limit))))
      (return-from kitty-key nil))
    (multiple-value-bind (shift meta ctrl) (modifier-flags (csi-number 1 0 1))
      (let* ((shifted-code (csi-number 0 1))
             (text (csi-number 2 0))
             (special (cdr (assoc code *kitty-key-codes*)))
             (altgr (altgr-letter code (csi-number 0 2) text meta)))
        (cond ((member code *altgr-key-codes*) (setf *altgr-held* t) nil)
              (altgr (tuatara.frontend:make-key (if shift (char-upcase altgr) altgr) :ctrl ctrl :meta t))
              ((keywordp special) (tuatara.frontend:make-key special :ctrl ctrl :meta meta :shift shift))
              ((or (< code 32) (and (null special) (<= 57344 code 63743))) nil)
              ((and (>= text 32) (not ctrl) (not meta))
               ;; what typing puts in text alone, a control character in the text field nothing
               (let ((codes (loop for i below (csi-subfields 2)
                                  for c = (csi-number 2 i)
                                  when (tuatara.frontend:typable-code-p c) collect c)))
                 (cond ((null codes) nil)
                       ((rest codes) (map 'string #'code-char codes))
                       (t (plain-key (code-char (first codes)))))))
              (t (let ((char (or special (code-char code))))
                   (cond ((and shift (>= shifted-code 32))
                          (tuatara.frontend:make-key (code-char shifted-code) :ctrl ctrl :meta meta))
                         ((and shift (minusp shifted-code) (gethash char *us-shifted-characters*))
                          (tuatara.frontend:make-key (gethash char *us-shifted-characters*) :ctrl ctrl :meta meta))
                         ((and shift (alpha-char-p char))
                          (tuatara.frontend:make-key (char-upcase char) :ctrl ctrl :meta meta))
                         ((not (or ctrl meta shift)) (plain-key char))
                         (t (tuatara.frontend:make-key char :ctrl ctrl :meta meta
                                                            :shift (and shift (not (graphic-char-p char)))))))))))))

(defparameter *csi-tilde-keys*
  '((2 . :insert) (3 . :delete) (5 . :page-up) (6 . :page-down) (7 . :home) (8 . :end)
    (11 . :f1) (12 . :f2) (13 . :f3) (14 . :f4) (15 . :f5) (17 . :f6) (18 . :f7) (19 . :f8)
    (20 . :f9) (21 . :f10) (23 . :f11) (24 . :f12))
  "The keys of CSI number ~ sequences, by their number.")

(defun csi-key (parameters final)
  "The KEY a CSI sequence stands for, its PARAMETERS the text between CSI and
its FINAL character: kitty's CSI u, and the special keys with modifiers as
xterm sends them (CSI 1;5A, CSI 3;3~); NIL for any other, a terminal's
answer, the focus gained or lost and a key let go among them. A string for
text of more than one character (KITTY-KEY)."
  (cond ((char= final #\u) (kitty-key parameters))
        ((not (csi-numbers parameters)) nil)
        ;; the terminal lost the focus (CSI O): AltGr let go meanwhile goes unreported
        ((and (char= final #\O) (zerop (length parameters)))
         (setf *altgr-held* nil)
         nil)
        ((= (csi-number 1 1 1) 3) nil)
        (t (multiple-value-bind (shift meta ctrl) (modifier-flags (csi-number 1 0 1))
             (let ((base (case final
                           (#\Z (return-from csi-key (tuatara.frontend:make-key :tab :shift t)))
                           (#\A :up) (#\B :down) (#\C :right) (#\D :left) (#\H :home) (#\F :end)
                           (#\P :f1) (#\Q :f2) (#\S :f4)
                           (#\~ (cdr (assoc (csi-number 0 0) *csi-tilde-keys*))))))
               (and base (tuatara.frontend:make-key base :ctrl ctrl :meta meta :shift shift)))))))

(defconstant +key-mouse+ 409 "ncurses' code for the start of a report of the mouse.")

(defparameter *click-seconds* 1/2
  "The most time between presses of the first button on one cell for them to
count as a double or triple click.")

(defun mouse-key (f parameters final)
  "The mouse key of F's terminal's report. PARAMETERS is the text between CSI
and FINAL in SGR's form (<BUTTON;COLUMN;ROW, M pressed or moved, m let go),
its < there or already read.
The keys are the first button's press (a second or third on the cell soon
after, a double or triple), its moves while held, its letting go, the middle
button's press, and the wheel. They are at the cell of the editor's screen
\(the padding taken off), with Control, Meta and Shift as held. NIL for the
other buttons, among them a mouse's back and forward buttons."
  (when (csi-numbers parameters (if (and (plusp (length parameters)) (char= (char parameters 0) #\<)) 1 0))
    (let ((button (csi-number 0 0)) (x (csi-number 1 0)) (y (csi-number 2 0)))
      (when (and (>= button 0) (>= x 0) (>= y 0) (not (logtest button 128)))
        (let* ((column (- x 1 (fourth (tui-padding f)))) (row (- y 1 (first (tui-padding f))))
               (shift (logtest button 4)) (meta (logtest button 8)) (ctrl (logtest button 16))
               (moved (logtest button 32)) (wheel (logtest button 64)) (which (logand button 3))
               (base (cond (wheel (and (char= final #\M) (case which (0 :wheel-up) (1 :wheel-down))))
                           ((= which 1) (and (char= final #\M) (not moved) :mouse-2))
                           ((/= which 0) nil)
                           ((char= final #\m) :up-mouse-1)
                           (moved :drag-mouse-1)
                           (t (let* ((now (get-internal-real-time)) (last (tui-clicks f))
                                     (count (if (and last (= column (first last)) (= row (second last))
                                                     (< (- now (third last))
                                                        (* *click-seconds* internal-time-units-per-second)))
                                                (min 3 (1+ (fourth last)))
                                                1)))
                                (setf (tui-clicks f) (list column row now count))
                                (case count (1 :down-mouse-1) (2 :double-mouse-1) (t :triple-mouse-1)))))))
          (and base (tuatara.frontend:make-key base :ctrl ctrl :meta meta :shift shift :column column :row row)))))))

(defvar *csi-parameters* (make-array 32 :element-type 'character :fill-pointer 0 :adjustable t)
  "The parameters of the CSI sequence READ-CSI read last, filled again by the next.")

(defparameter *csi-most-parameters* 256
  "The most characters of parameters a CSI sequence is read with: one that
goes on past them is broken off. A key or a report of the mouse has a few
dozen at most.")

(defun read-csi (window &optional first)
  "The parameters and the final character of a CSI sequence whose ESC [ has
been read from WINDOW, FIRST its next character's code when read already;
the rest waited for at most 1/10 s, as from a busy terminal or over a slow
connection it may come in parts. NIL when it breaks off, also past
*CSI-MOST-PARAMETERS*. The parameters are *CSI-PARAMETERS*, filled again by
the next read: nothing is made for them."
  (let ((parameters *csi-parameters*)
        (deadline (tuatara.runtime:deadline-in 1/10)))
    (%nodelay window t)
    (unwind-protect
         (flet ((next ()
                  (loop
                    (multiple-value-bind (status value) (read-wide-char window)
                      (cond ((= status 0) (return value))
                            ((= status +key-code-yes+) (return nil))
                            (t (let ((left (tuatara.runtime:seconds-left deadline)))
                                 (unless (and (plusp left) (consp (tuatara.io:wait-for-fds '(0) left)))
                                   (return nil)))))))))
           (setf (fill-pointer parameters) 0)
           (loop for value = (or (shiftf first nil) (next))
                 do (cond ((null value) (return nil))
                          ((<= #x40 value #x7e) (return (values parameters (code-char value))))
                          ((and (<= #x20 value #x3f) (< (fill-pointer parameters) *csi-most-parameters*))
                           (vector-push-extend (code-char value) parameters))
                          (t (return nil)))))
      (%nodelay window nil))))

(defparameter *paste-end* (coerce (list #\Escape #\[ #\2 #\0 #\1 #\~) 'string)
  "What the terminal sends after text pasted into it.")

(defparameter *paste-limit* (* 8 1024 1024)
  "The most characters of one paste taken in: the rest is read and left out.")

(defparameter *paste-pause-seconds* 1
  "How long the rest of a paste may keep the terminal waiting before what has
come is taken as all of it, for a paste whose end never comes.")

(defparameter *paste-most-seconds* 60
  "The longest one paste is read for, however steadily it comes.")

(define-record (paste (:constructor make-paste (&optional (limit *paste-limit*))) (:copier nil))
  "A paste being read from the terminal (PASTE-TAKE). It holds its TEXT so far,
at most LIMIT characters, carriage returns made newlines. MATCHED is how many
characters of the paste's end (*PASTE-END*) have just come, held back until it
is known whether they are its end. AFTER-RETURN is true after a carriage
return, whose newline is then left out. CUT is true once characters were left
out past LIMIT."
  (text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)
        :documentation "The characters of PASTE read so far, carriage returns made newlines.")
  (limit *paste-limit* :documentation "The most characters of PASTE kept.")
  (matched 0
           :documentation "How many characters of the end of PASTE (*PASTE-END*) have just come, held back
until it is known whether they are its end.")
  (after-return nil
                :documentation "True when the last character of PASTE read was a carriage return, whose
newline is then left out.")
  (cut nil :documentation "True once characters of PASTE were left out past its limit."))

(defun paste-add (paste char)
  "Add CHAR to PASTE's text: a carriage return as a newline, a newline right
after one left out, nothing once the text has its limit."
  (let ((after-return (paste-after-return paste)))
    (setf (paste-after-return paste) (char= char #\Return))
    (unless (and after-return (char= char #\Newline))
      (if (< (fill-pointer (paste-text paste)) (paste-limit paste))
          (vector-push-extend (if (char= char #\Return) #\Newline char) (paste-text paste))
          (setf (paste-cut paste) t)))))

(defun paste-take (paste code)
  "Take the character of CODE, read from the terminal, into PASTE; true once
it ended the paste (*PASTE-END*). The characters of the end are not part of
the text; any that only began like it are."
  (let ((char (or (code-char code) (code-char #xFFFD))) (end *paste-end*))
    (loop
      (let ((matched (paste-matched paste)))
        (cond ((char= char (char end matched))
               (setf (paste-matched paste) (1+ matched))
               (return (= (1+ matched) (length end))))
              ((zerop matched)
               (paste-add paste char)
               (return nil))
              (t
               ;; what looked like the end was text after all: it goes in, and CHAR is looked at afresh
               (loop for i below matched do (paste-add paste (char end i)))
               (setf (paste-matched paste) 0)))))))

(defun paste-string (paste)
  "PASTE's text as a simple string."
  (coerce (paste-text paste) 'simple-string))

(defun read-paste (f window)
  "Read the text pasted into F's terminal, whose start has been read from
WINDOW, up to its end (*PASTE-END*): every character as itself, never as a key,
at most *PASTE-LIMIT* of them kept (saying so when more came). It ends early
when nothing more comes for *PASTE-PAUSE-SECONDS* or after
*PASTE-MOST-SECONDS*, so that a paste that never ends cannot hold the editor. A
resize meanwhile waits in F's pending events. Returns the :PASTE event."
  (let ((paste (make-paste))
        (most (tuatara.runtime:deadline-in *paste-most-seconds*))
        (pause (tuatara.runtime:deadline-in *paste-pause-seconds*)))
    ;; without the keypad ncurses takes no characters together as a key
    (%keypad window nil)
    (%nodelay window t)
    (unwind-protect
         (loop
           (multiple-value-bind (status value) (read-wide-char window)
             (cond ((= status 0)
                    (when (or (paste-take paste value) (tuatara.runtime:deadline-passed-p most)) (return))
                    (setf pause (tuatara.runtime:deadline-in *paste-pause-seconds*)))
                   ((= status +key-code-yes+)
                    (when (= value +key-resize+)
                      (queue-resize f)))
                   (t (let ((left (min (tuatara.runtime:seconds-left pause) (tuatara.runtime:seconds-left most))))
                        (unless (and (plusp left) (consp (tuatara.io:wait-for-fds '(0) left)))
                          (return)))))))
      (%nodelay window nil)
      (%keypad window t))
    (when (paste-cut paste)
      (tuatara-user:message "Only the first ~:d characters of the paste were taken in" (paste-limit paste)))
    (tuatara.frontend:make-event :paste :text (paste-string paste))))

(defun paste-start-p (parameters final)
  "True when the CSI sequence of PARAMETERS and FINAL is the start of text
pasted into the terminal (CSI 200 ~)."
  (and (char= final #\~) (string= parameters "200")))

(defun read-wide-char-soon (window seconds)
  "As READ-WIDE-CHAR, from WINDOW in no-delay mode, but waiting up to SECONDS
for a character not there yet: the rest of a key's sequence that comes in a
second part."
  (multiple-value-bind (status value) (read-wide-char window)
    (if (and (/= status 0) (/= status +key-code-yes+)
             (consp (tuatara.io:wait-for-fds '(0) seconds)))
        (read-wide-char window)
        (values status value))))

(defun key-event (f key)
  "The event of KEY, a key of F's terminal; NIL when KEY is NIL, a key or
sequence of no use here (a key let go), which counts as nothing read. KEY may
be a string, the text one key typed: each of its characters is then a key,
the first given now and the rest after F's pending events."
  (cond ((stringp key)
         (setf (tui-pending f)
               (append (tui-pending f)
                       (map 'list (lambda (c) (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key c)))
                            (subseq key 1))))
         (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key (char key 0))))
        (key (tuatara.frontend:make-event :key :key key))))

(defun read-escape-sequence (f window)
  "The event for an ESC read from F's WINDOW: a key in a CSI sequence (kitty's
protocol, or one ncurses does not know), a terminal's late answer, Meta's
prefix when another key follows at once, or a lone escape. By kitty's protocol
Escape is CSI 27 u, so the rest of a sequence is waited for 1/10 s; when
nothing follows, the ESC is Escape. After ESC [ the rest is waited for in
every mode, as a sequence may come in two parts (over a network), and a paste
is never read as keys; a key read then that cannot go on a sequence (another
ESC, a key code) makes the two M-[ and that key. A late answer to a picture's
command (ESC _ G ... ESC \\) is read to its end and is no key, while one may
come (*TERMINAL-ANSWER-LATE*). NIL for a sequence of no use here (KEY-EVENT)."
  (%nodelay window t)
  (multiple-value-bind (status value status-after value-after)
      (multiple-value-bind (status value) (if *kitty-keyboard-on*
                                              (read-wide-char-soon window 1/10)
                                              (read-wide-char window))
        (if (and (= status 0) (or (= value (char-code #\[)) (= value (char-code #\_))))
            (multiple-value-bind (status-after value-after) (read-wide-char-soon window 1/10)
              (values status value status-after value-after))
            (values status value -1 0)))
    (%nodelay window nil)
    (cond ((and (= status 0) (= value (char-code #\[))
                (if (= status-after 0)
                    (<= #x20 value-after #x7e)
                    (and *kitty-keyboard-on* (/= status-after +key-code-yes+))))
           (multiple-value-bind (parameters final) (read-csi window (and (= status-after 0) value-after))
             ;; the device attributes, the last of the answers
             (when (eql final #\c) (setf *terminal-answer-late* nil))
             (cond ((null final) (tuatara.frontend:make-event :tick))
                   ;; text pasted: read whole, to go in as text and never as keys
                   ((paste-start-p parameters final) (read-paste f window))
                   (t (key-event f (if (and (plusp (length parameters)) (char= (char parameters 0) #\<))
                                       (mouse-key f parameters final)
                                       (csi-key parameters final)))))))
          ((and *terminal-answer-late*
                (= status 0) (= value (char-code #\_)) (= status-after 0) (= value-after (char-code #\G)))
           (skip-terminal-string window)
           nil)
          ((= status 0)
           ;; M-_ or M-[ typed, and the key after it read already: given after it
           (when (and (or (= value (char-code #\_)) (= value (char-code #\[)))
                      (or (= status-after 0) (= status-after +key-code-yes+)))
             (let ((after (wide-char-event f window status-after value-after)))
               (when after (setf (tui-pending f) (append (tui-pending f) (list after))))))
           (key-event f (char-key value :meta t)))
          (t (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key :escape))))))

(defun skip-terminal-string (window)
  "Read from WINDOW the rest of a string a terminal sends (an answer to a
picture's command, after its ESC _), to its end (ESC \\), and let it go:
each character waited for at most 1/10 s, 64 KB at most."
  (%nodelay window t)
  (unwind-protect
       (loop repeat 65536
             do (multiple-value-bind (status value) (read-wide-char-soon window 1/10)
                  (cond ((/= status 0) (return))
                        ((= value 27)
                         (multiple-value-bind (status value) (read-wide-char-soon window 1/10)
                           (when (or (/= status 0) (= value (char-code #\\))) (return)))))))
    (%nodelay window nil)))

(defun wide-char-event (f window status value)
  "The event for what wget_wch read from F's WINDOW: STATUS 0 and a character
VALUE, or a key code, or nothing at all (the end of input); NIL for a key or
sequence of no use here, such as a key let go."
  (cond ((= status +key-code-yes+)
         (cond ((= value +key-resize+)
                (resize-event f))
               ((= value +key-back-tab+)
                (tuatara.frontend:make-event :key :key (tuatara.frontend:make-key :tab :shift t)))
               ;; the mouse's report, its start (ESC [ <) taken by ncurses as the terminal's
               ;; description says: the rest read here
               ((= value +key-mouse+)
                (multiple-value-bind (parameters final) (read-csi window)
                  (key-event f (and final (mouse-key f parameters final)))))
               (t (key-event f (ncurses-key value)))))
        ((/= status 0) (tuatara.frontend:make-event :quit))
        ((= value 27) (read-escape-sequence f window))
        (t (key-event f (char-key value)))))

(defun next-event (f seconds)
  "The next event from the terminal of F, waiting SECONDS at most (NIL: as long
as it takes): a key, a resize, or a :TICK when the time ran out or another
thread called FRONTEND-WAKE; :QUIT once the terminal is gone. What ncurses has
read ahead, and a resize it was told of, come first; then the terminal and the
wake pipe are waited on together, for as long as it takes: the signal of a
resize wakes the pipe (WATCH-TERMINAL-SIZE), so the wait costs nothing at rest.
A key of no use (a key let go) is no event: the wait goes on, once the keys
handed back (GIVE-BACK-KEYS) are read."
  (let ((pending (pop (tui-pending f))))
    (when pending (return-from next-event pending)))
  (decide-kitty-keyboard)
  (let* ((window (tui-window f))
         (wake (tui-wake f))
         ;; the terminal and the wake pipe, waited on together; on the stack, as nothing keeps it
         (fds (list 0 (car wake)))
         (deadline (and seconds (tuatara.runtime:deadline-in seconds)))
         (empty 0))                    ; times in a row the terminal said it had input, and nothing was read
    (declare (dynamic-extent fds))
    (loop
      (follow-terminal-size f)
      (multiple-value-bind (status value)
          (progn (%nodelay window t)
                 (unwind-protect (read-wide-char window) (%nodelay window nil)))
        (when (or (= status 0) (= status +key-code-yes+))
          ;; something was read, of use or not: the terminal is there
          (setf empty 0)
          (let ((event (wide-char-event f window status value)))
            (when event (return event)))))
      ;; keys handed back and still waiting are read before the terminal is waited on, which knows none of them
      (let* ((left (and deadline (tuatara.runtime:seconds-left deadline)))
             (ready (cond (*keys-given-back* :given-back)
                          ((and left (<= left 0)) '())
                          (t (tuatara.io:wait-for-fds fds left)))))
        (cond ((and (consp ready) (member (car wake) ready))
               (tuatara.io:drain-wake-pipe wake)
               ;; a resize alone is no event: ncurses is told of it at the top of the loop
               (when (wake-gives-tick-p)
                 (return (tuatara.frontend:make-event :tick))))
              ((and (consp ready) (member 0 ready))
               ;; readable again and again with nothing to read: the terminal hung up
               (when (> (incf empty) 50) (return (tuatara.frontend:make-event :quit))))
              ((and left (<= left 0))
               (return (tuatara.frontend:make-event :tick))))))))

(defmethod tuatara.frontend:frontend-read-event ((f tui-frontend))
  (next-event f nil))

(defmethod tuatara.frontend:frontend-read-event-timeout ((f tui-frontend) seconds)
  (next-event f seconds))

(defmethod tuatara.frontend:frontend-wake ((f tui-frontend))
  (let ((wake (tui-wake f)))
    (when wake
      (setf (car **frontend-woken**) t)
      (tuatara.io:wake wake))))

(defmethod tuatara.frontend:frontend-input-pending-p ((f tui-frontend))
  ;; ncurses reads the terminal a byte at a time as keys are asked for, so
  ;; typed-ahead keys wait in the terminal's queue on standard input; besides
  ;; those, the events kept to hand over first and the keys handed back
  (and (or (tui-pending f) *keys-given-back* (sb-sys:wait-until-fd-usable 0 :input 0)) t))

(defmethod tuatara.frontend:frontend-begin-frame ((f tui-frontend))
  (let ((window (tui-window f)))
    ;; the :default face (a theme's text colour and background) becomes the
    ;; window's background, so erased cells and unfaced text show it
    (unless (= *background-generation* tuatara.display:*face-generation*)
      (%wbkgd window (background-character (spec-attributes :default)))
      (setf *background-generation* tuatara.display:*face-generation*))
    (setf *frame-hash* 0)
    (clear-painted-rows f (%getmaxy window))
    (%werase window)))

(defun clear-painted-rows (f height)
  "Begin to note the rows of a frame of F, HEIGHT rows high
\(TUI-PAINTED-ROWS), in the vector there already while it has the room."
  (if (= (length (tui-painted-rows f)) (* 3 height))
      (fill (tui-painted-rows f) nil)
      (setf (tui-painted-rows f) (make-array (* 3 height) :initial-element nil))))

(defun note-painted-row (f row string face spans)
  "Note among the rows of the frame being painted on F (TUI-PAINTED-ROWS) that
row ROW has STRING, FACE and SPANS."
  (let ((rows (tui-painted-rows f)) (at (* 3 row)))
    (when (< (+ at 2) (length rows))
      (setf (svref rows at) string (svref rows (+ at 1)) face (svref rows (+ at 2)) spans))))

(defun rows-as-shown-p (f)
  "True when the rows of the frame F has just painted are those of the frame
last sent to the terminal, compared one by one: what a hash alone could take
for the same when it is not."
  (let ((painted (tui-painted-rows f)) (shown (tui-shown-rows f)))
    (and (= (length painted) (length shown))
         (loop for i from 0 below (length painted) by 3
               always (and (equal (svref painted i) (svref shown i))
                           (equal (svref painted (+ i 1)) (svref shown (+ i 1)))
                           (equal (svref painted (+ i 2)) (svref shown (+ i 2))))))))

(defparameter *spaces* (tuatara.text:spaces 256)
  "Spaces, for a row's face to be painted past its text.")

(defmethod tuatara.frontend:frontend-put-row ((f tui-frontend) row string &key face spans scales over parts)
  (declare (ignore scales over parts))     ; a terminal's rows are all one size, painted as ncurses keeps them
  (setf *frame-hash* (frame-row-hash *frame-hash* row string face spans))
  (note-painted-row f row string face spans)
  ;; nothing the terminal cannot be sent or that would move its cursor; Arabic letters joined, as no terminal does
  (setf string (tuatara.display:joined-arabic (tuatara.display:displayable string) spans))
  ;; a mark beginning the row would be drawn on the cell before it: on a dotted circle
  (when (and (plusp (length string)) (tuatara.display:mark-code-p (char-code (char string 0))))
    (setf string (concatenate 'string (string tuatara.display:*mark-base*) string)
          spans (loop for (start end span-face) in spans
                      collect (list (if (zerop start) 0 (1+ start)) (1+ end) span-face))))
  (let* ((window (tui-window f))
         (row-attrs (if face (spec-attributes face) 0)))
    (destructuring-bind (top right bottom left) (tui-padding f)
      ;; a row past the window's last is not drawn: it would be written over the end of the last
      (when (< (+ row top) (- (%getmaxy window) bottom))
        (let* ((edge (- (%getmaxx window) right))
               (string (clip-to-columns string (- edge left))))
          (flet ((put (text start end attrs)
                   (when (< start end)
                     (when (plusp attrs) (attributes-on window attrs))
                     (tuatara.runtime:with-c-string (octets text :start start :end end)
                       (%waddstr-octets window octets))
                     (when (plusp attrs) (attributes-off window)))))
            (%wmove window (+ row top) left)
            (let ((pos 0) (length (length string)))
              (loop for (span-start end span-face) in spans
                    ;; spans overlapping one before: only what is past it, so that no column is written twice
                    for start = (max span-start pos)
                    while (< start length)
                    when (< start end)
                      do (put string pos start row-attrs)
                         (multiple-value-bind (attrs bar)
                             (spec-attributes (tuatara.display:combine-faces span-face face))
                           (if bar
                               ;; a bar cursor: a character in its colour, underlined; on a space, the bar
                               (loop for i from start below (min end length)
                                     do (if (char= (char string i) #\Space)
                                            (put *bar-cell* 0 1 (cdr bar))
                                            (put string i (1+ i) (car bar))))
                               (put string start (min end length) attrs)))
                         (setf pos (min end length)))
              (put string pos length row-attrs))
            (if face
                ;; a row face covers the whole row: pad from where the text ended to the edge
                (let ((x (%getcurx window)))
                  ;; x is 0 after exactly the width's characters (the cursor wrapped): nothing to pad
                  (when (and (or (zerop (length string)) (> x 0)) (< x edge))
                    (loop for at from x below edge by (length *spaces*)
                          do (put *spaces* 0 (min (length *spaces*) (- edge at)) row-attrs))))
                (%wclrtoeol window))))))))

(defun clip-to-columns (string columns)
  "STRING cut so as to take up no more than COLUMNS columns of the terminal."
  (let ((kept (tuatara.display:chars-in-columns string columns)))
    (if (= kept (length string)) string (subseq string 0 kept))))

;;; The system clipboard, through the programs that serve it

(defvar *clipboard-programs* :unknown
  "The programs that write and read the system clipboard here, as (WRITE READ),
each a program's full name and its arguments, found once: wl-copy and
wl-paste under Wayland, else xclip or xsel under X; NIL when there are none.")

(defun clipboard-programs ()
  "The programs of *CLIPBOARD-PROGRAMS*, found the first time asked."
  (when (eq *clipboard-programs* :unknown)
    (setf *clipboard-programs*
          (flet ((found (write read)
                   (let ((w (tuatara.io:find-program (first write))) (r (tuatara.io:find-program (first read))))
                     (and w r (list (cons w (rest write)) (cons r (rest read)))))))
            (or (and (tuatara.runtime:own-variable "WAYLAND_DISPLAY")
                     (found '("wl-copy" "--type" "text/plain;charset=utf-8")
                            '("wl-paste" "--no-newline" "--type" "text")))
                (and (tuatara.runtime:own-variable "DISPLAY")
                     (or (found '("xclip" "-selection" "clipboard" "-in")
                                '("xclip" "-selection" "clipboard" "-out" "-target" "UTF8_STRING"))
                         (found '("xsel" "--clipboard" "--input") '("xsel" "--clipboard" "--output"))))))))
  *clipboard-programs*)

(define-record (clipboard-watch (:copier nil))
  "The clipboard kept up to date in the background: PROCESS, wl-paste --watch,
writes a line each time the clipboard changes, which THREAD reads and then
reads the clipboard's text into KEPT."
  (process nil
           :documentation "The wl-paste process CLIPBOARD-WATCH runs, which writes a line each time the clipboard
changes.")
  (thread nil :documentation "The thread reading CLIPBOARD-WATCH's process and the clipboard's text.")
  (kept (tuatara.frontend:make-clipboard-kept)
        :documentation "The clipboard's text as CLIPBOARD-WATCH keeps it (TUATARA.FRONTEND:CLIPBOARD-KEPT)."))

(defvar *clipboard-watch* nil
  "The clipboard watched in the background (CLIPBOARD-WATCH), once the first
paste has asked for it, under Wayland; NIL when it is not.")

(defun wl-paste-p (program)
  "True when PROGRAM, a path, is wl-paste, the clipboard's program under Wayland."
  (string= (file-namestring program) "wl-paste"))

(defun start-clipboard-watch ()
  "Watch the clipboard in the background, under Wayland with wl-paste: a
CLIPBOARD-WATCH, or NIL when it cannot be watched here (xclip and xsel
cannot say when it changes)."
  (let* ((programs (clipboard-programs))
         (read (second programs))
         (echo (tuatara.io:find-program "echo")))
    (when (and read echo (wl-paste-p (first read)))
      (let ((process (tuatara.runtime:ignoring-errors-reported ("starting ~a to watch the clipboard" (first read))
                       (tuatara.io:start-program (list (first read) "--watch" echo "changed")
                                                 :output :stream :external-format :utf-8))))
        (when process
          (let* ((watch (make-clipboard-watch :process process))
                 (kept (clipboard-watch-kept watch)))
            ;; wl-paste says the clipboard changed once as it starts: a paste waits for that read too
            (tuatara.frontend:clipboard-read-begun kept)
            (setf (clipboard-watch-thread watch)
                  (tuatara.runtime:make-guarded-thread
                   (lambda ()
                     (unwind-protect
                          (loop for first = t then nil
                                for line = (tuatara.runtime:ignoring-errors-reported ("reading the clipboard watch")
                                             (read-line (sb-ext:process-output process) nil))
                                while line
                                do (unless first (tuatara.frontend:clipboard-read-begun kept))
                                   ;; a change noted meanwhile is read again, by its own line
                                   (multiple-value-bind (text ok) (tuatara.io:program-output read)
                                     (tuatara.frontend:clipboard-read-done kept (and ok text))))
                       (tuatara.frontend:clipboard-kept-end kept)
                       (tuatara.runtime:ignoring-errors-reported ("closing the clipboard watch")
                         (sb-ext:process-close process))))
                   :name "clipboard watch" :kept t))
            watch))))))

(defun stop-clipboard-watch ()
  "Stop watching the clipboard."
  (let ((watch (shiftf *clipboard-watch* nil)))
    (when (and watch (not (eq watch :none)))
      (tuatara.runtime:ignoring-errors-reported ("stopping the clipboard watch")
        (sb-ext:process-kill (clipboard-watch-process watch) 15)))))

(defun watched-clipboard ()
  "The clipboard's text as the watch keeps it (TUATARA.COMMAND:WAIT-FOR-CLIPBOARD-TEXT),
the watch started the first time; two values, the text and true, NIL and
true when \\`C-g' gave up waiting, or NIL and NIL when the watch has nothing
to give (the clipboard is then read at once)."
  (when (null *clipboard-watch*)
    (setf *clipboard-watch* (or (start-clipboard-watch) :none)))
  (let ((watch *clipboard-watch*))
    (when (clipboard-watch-p watch)
      (tuatara.command:wait-for-clipboard-text (clipboard-watch-kept watch)))))

(defun clipboard-program-output (command)
  "The text COMMAND, a clipboard program and its arguments, writes, and true when
it ended well: waited for as long as a second while keys are still read, so that
\\`C-g' gives up on a clipboard owner that does not answer."
  (tuatara.io:program-output
   command :wait (lambda (thread seconds)
                    (tuatara.command:wait-interruptibly thread :message "Waiting for the clipboard..."
                                                              :seconds seconds))))

(define-record (clipboard-writer (:constructor make-clipboard-writer ()) (:copier nil))
  "What gives the system clipboard its text in the background, one program at
a time: WANTED, the newest text to give it with the program to write it,
waiting while THREAD runs the program for the one before; PENDING, the newest
text given that is not yet written. LOCK guards them, told through READY when
there is text to give and through WRITTEN when the clipboard has it."
  (wanted nil :documentation "The newest text to give the clipboard, the program writing it and whether the text is
a secret (TUATARA.RUNTIME:*SECRET-AT-HAND* where it was given), and what the clipboard's watch keeps or NIL, as
\(COMMAND TEXT SECRET KEPT), or NIL when it has been given.")
  (pending nil :documentation "The newest text given to the clipboard and the program writing it, as (COMMAND
. TEXT), while it is still to be written or being written, or NIL once the clipboard has it.")
  (thread nil :documentation "The thread running the clipboard's program for each text in turn.")
  (lock (sb-thread:make-mutex :name "clipboard writer") :documentation "The mutex guarding what is wanted.")
  (ready (sb-thread:make-waitqueue) :documentation "The wait queue told when there is text to give.")
  (written (sb-thread:make-waitqueue) :documentation "The wait queue told when the clipboard has every text given."))

(defvar *clipboard-writer* nil
  "The clipboard's writer (CLIPBOARD-WRITER), made the first time text is copied.")

(defun write-clipboard-texts (writer)
  "Give the clipboard each text WRITER is given, in turn, for as long as the
program runs: the newest text wanted, written by its program with
*SECRET-AT-HAND* as it stood where the text was given. A round that goes
wrong is reported and the next text waited for; either way PENDING is
cleared once nothing newer waits. Where the clipboard is watched, what its
watch keeps is told of the text first (TUATARA.FRONTEND:CLIPBOARD-WRITE-DONE),
as the watch may not have read it yet. Waits at no cost between copies."
  (loop
    (destructuring-bind (command text secret kept)
        (sb-thread:with-mutex ((clipboard-writer-lock writer))
          (loop until (clipboard-writer-wanted writer)
                do (sb-thread:condition-wait (clipboard-writer-ready writer) (clipboard-writer-lock writer)))
          (shiftf (clipboard-writer-wanted writer) nil))
      (let ((tuatara.runtime:*secret-at-hand* secret) (written nil))
        (when kept (tuatara.frontend:clipboard-write-begun kept text))
        (unwind-protect
             (tuatara.runtime:ignoring-errors-reported ("writing the clipboard with ~a" (first command))
               (setf written (nth-value 1 (tuatara.io:program-output command :input text :capture nil :seconds 5))))
          (when kept (tuatara.frontend:clipboard-write-done kept written))
          (sb-thread:with-mutex ((clipboard-writer-lock writer))
            (unless (clipboard-writer-wanted writer)
              (setf (clipboard-writer-pending writer) nil)
              (sb-thread:condition-broadcast (clipboard-writer-written writer)))))))))

(defun give-clipboard-text (command text)
  "Have COMMAND, the clipboard's program and its arguments, write TEXT to the
clipboard in the background, on a thread of its own made the first time
\(WRITE-CLIPBOARD-TEXTS). A text given while the one before is still being
written takes the place of any waiting: the newest wins. TEXT is kept out of
the debug log when a secret is at hand here (*SECRET-AT-HAND*). Returns at
once; PENDING-CLIPBOARD-TEXT has TEXT until it is written."
  (let ((writer (or *clipboard-writer* (setf *clipboard-writer* (make-clipboard-writer)))))
    (sb-thread:with-mutex ((clipboard-writer-lock writer))
      (setf (clipboard-writer-wanted writer) (list command text (and tuatara.runtime:*secret-at-hand* t)
                                                   (and (clipboard-watch-p *clipboard-watch*)
                                                        (clipboard-watch-kept *clipboard-watch*)))
            (clipboard-writer-pending writer) (cons command text))
      (unless (clipboard-writer-thread writer)
        (setf (clipboard-writer-thread writer)
              (tuatara.runtime:make-guarded-thread (lambda () (write-clipboard-texts writer))
                                                   :name "clipboard writer" :kept t)))
      (sb-thread:condition-notify (clipboard-writer-ready writer)))))

(defun finish-clipboard-writing (seconds)
  "Wait at most SECONDS for the clipboard to have every text given to it
\(GIVE-CLIPBOARD-TEXT), as the program stops: true when it has."
  (let ((writer *clipboard-writer*))
    (or (null writer)
        (sb-thread:with-mutex ((clipboard-writer-lock writer))
          (tuatara.runtime:wait-on-until (clipboard-writer-written writer) (clipboard-writer-lock writer)
                                         (lambda () (null (clipboard-writer-pending writer)))
                                         seconds)))))

(defun pending-clipboard-text (command)
  "The newest text given to COMMAND, the clipboard's program and its arguments,
that it has not yet written (GIVE-CLIPBOARD-TEXT), which a read answers with;
NIL when the clipboard has every text given."
  (let ((writer *clipboard-writer*))
    (when writer
      (sb-thread:with-mutex ((clipboard-writer-lock writer))
        (let ((pending (clipboard-writer-pending writer)))
          (and pending (equal (car pending) command) (cdr pending)))))))

(defmethod tuatara.frontend:frontend-set-clipboard ((f tui-frontend) text)
  (let ((programs (clipboard-programs)))
    (when programs
      (give-clipboard-text (first programs) text)
      t)))

(defmethod tuatara.frontend:frontend-clipboard ((f tui-frontend))
  (or (pending-clipboard-text (first (clipboard-programs)))
      (multiple-value-bind (text watched) (watched-clipboard)
        (if watched
            text
            (let ((programs (clipboard-programs)))
              (when programs
                (multiple-value-bind (text ok) (clipboard-program-output (second programs))
                  (and ok text))))))))

(defmethod tuatara.frontend:frontend-primary-selection ((f tui-frontend))
  (let ((read (second (clipboard-programs))))
    (when read
      (multiple-value-bind (text ok)
          (clipboard-program-output
           ;; the clipboard's program, asked for the primary selection
           (if (wl-paste-p (first read))
               (list* (first read) "--primary" (rest read))
               (substitute "--primary" "--clipboard" (substitute "primary" "clipboard" read :test #'equal)
                           :test #'equal)))
        (and ok text)))))

(defvar *cursor* '(0 . 0) "Cursor position to apply at the end of the frame.")
(defvar *frame-cursor-shape* :block "Cursor shape to apply at the end of the frame.")
(defvar *frame-cursor-colour* nil
  "Cursor colour to apply at the end of the frame, as faces take colours; NIL for the text's.")

(defmethod tuatara.frontend:frontend-set-cursor ((f tui-frontend) row column shape &optional colour)
  (setf *cursor* (cons row column) *frame-cursor-shape* shape *frame-cursor-colour* colour))

(defun cursor-shape-code (shape)
  "The DECSCUSR number of SHAPE, steady: 2 a block, 4 an underline, 6 a bar."
  (case shape (:bar 6) (:underline 4) (t 2)))

(defun cursor-colour-code (colour)
  "The colour the terminal's cursor is given for COLOUR, as faces take colours:
its #rrggbb, for NIL the :cursor face's (TUATARA.DISPLAY:CURSOR-COLOUR), and
:DEFAULT when that is the terminal's own."
  (or (tuatara.display:colour-hex (tuatara.display:cursor-colour colour)) :default))

(defmethod tuatara.frontend:frontend-bell ((f tui-frontend))
  (write-char (code-char 7) *standard-output*)
  (finish-output))

(defun write-control (control &rest arguments)
  "Write an escape sequence for the terminal, sent with what is sent next: ESC,
then CONTROL, a format string given ARGUMENTS (written as it is when there are
none)."
  (write-char #\Escape *standard-output*)
  (if arguments
      (apply #'format *standard-output* control arguments)
      (write-string control *standard-output*)))

(defun terminal-control (control &rest arguments)
  "Send the terminal an escape sequence now, CONTROL and ARGUMENTS as
WRITE-CONTROL takes them."
  (apply #'write-control control arguments)
  (finish-output))

(defun face-hash (face)
  "A hash of FACE, a face or a list of faces, all of it in it however long or
deep the list, where SXHASH stops at the first few of a list."
  (if (consp face)
      (let ((hash 0))
        (dolist (one face hash)
          (setf hash (sb-int:mix hash (face-hash one)))))
      (sxhash face)))

(defun frame-row-hash (hash row string face spans)
  "HASH, of the rows of a frame so far, with the row ROW added: its STRING,
FACE and SPANS, each (START END FACE)."
  (let ((hash (sb-int:mix (sb-int:mix hash row) (sb-int:mix (sxhash string) (face-hash face)))))
    (loop for (start end span-face) in spans
          do (setf hash (sb-int:mix hash (sb-int:mix (sb-int:mix start end) (face-hash span-face)))))
    hash))

(defun frame-seen (f)
  "What the frame F has just painted shows, as one number to tell it from the
frame before: its rows (*FRAME-HASH*), the cursor's place, shape and colour,
the padding, the window's size and the faces' generation mixed, nothing made;
NIL, never the same, while a picture is placed or was in the frame before."
  (and (null (tui-placing f)) (null (tui-placed f))
       (flet ((mix (hash n) (sb-int:mix hash (ldb (byte 61 0) n))))
         (let ((hash (mix (mix *frame-hash* (car *cursor*)) (cdr *cursor*))))
           (setf hash (mix (mix hash (sxhash *frame-cursor-shape*)) (sxhash *frame-cursor-colour*)))
           (dolist (side (tui-padding f))
             (setf hash (mix hash side)))
           (mix (mix (mix hash (%getmaxy (tui-window f))) (%getmaxx (tui-window f)))
                tuatara.display:*face-generation*)))))

(defmethod tuatara.frontend:frontend-end-frame ((f tui-frontend))
  (let ((seen (frame-seen f)))
    ;; a frame the same as the one on the screen is not sent: a timer that woke
    ;; the editor with nothing to change leaves the terminal alone
    (if (and seen (eql seen *shown-frame*) (rows-as-shown-p f))
        ;; the cursor back where it stands on the screen: ncurses refreshes the
        ;; window as it reads the next key, and sends nothing for it then
        (let ((window (tui-window f)))
          (%wmove window (+ (first (tui-padding f)) (car *cursor*)) (+ (fourth (tui-padding f)) (cdr *cursor*)))
          (forget-images f nil))
        (progn (setf *shown-frame* seen)
               (rotatef (tui-painted-rows f) (tui-shown-rows f))
               (send-frame f)))))

(defun send-frame (f)
  "Send the terminal the frame F has painted, shown at once when it is all
there, with the cursor's shape and colour when they changed."
  (let ((window (tui-window f)))
    (%wmove window (+ (first (tui-padding f)) (car *cursor*)) (+ (fourth (tui-padding f)) (cdr *cursor*)))
    ;; synchronized output (DEC mode 2026): the terminal shows the frame only
    ;; once it is all there, so that the cursor's trips to the cells being
    ;; changed and back never flicker; terminals without it ignore the mode
    (terminal-control "[?2026h")
    ;; no cursor over a picture (ncurses sends the change only when there is one);
    ;; shown again, the terminal's own cursor may come back blinking: its shape is sent again
    (when (eq *frame-cursor-shape* :hidden) (setf *shown-cursor-shape* nil))
    (%curs-set (if (eq *frame-cursor-shape* :hidden) 0 1))
    (redraw-unplaced f)
    (%wrefresh window)
    (place-pictures f)
    (put-clear-picture f)
    (write-control "[?2026l")
    ;; DECSCUSR: 2 = steady block, 4 = underline, 6 = bar; sent again only when
    ;; it changes, since some terminals redraw the cursor on every one, a flicker
    (unless (or (eq *frame-cursor-shape* :hidden) (eq *frame-cursor-shape* *shown-cursor-shape*))
      (write-control "[~a q" (cursor-shape-code *frame-cursor-shape*))
      (setf *shown-cursor-shape* *frame-cursor-shape*))
    (forget-images f nil)
    ;; the cursor's colour, OSC 12 (OSC 112 gives the terminal its own back)
    (let ((colour (cursor-colour-code *frame-cursor-colour*)))
      (unless (equal colour *shown-cursor-colour*)
        (if (eq colour :default)
            (write-control "]112~c" (code-char 7))
            (write-control "]12;~a~c" colour (code-char 7)))
        (setf *shown-cursor-colour* colour)))
    ;; what follows the frame goes in one write
    (finish-output)))

;;; Pictures, as kitty draws them: sent once, then shown in cells written as
;;; text. Each cell of a picture is U+10EEEE, the picture's number the cell's
;;; colour, the first of each row marked with its row; the terminal draws that
;;; part of the picture there. So ncurses paints and clears pictures as it does
;;; text, and nothing else of the screen changes.

(defun terminal-pictures-p ()
  "True when the terminal said it draws kitty's pictures when asked (TERMINAL-ANSWER)."
  (terminal-answer :pictures))

(defun pictures-in-text-p ()
  "True when the terminal draws a picture in place of the characters standing
for it (U+10EEEE): kitty and Ghostty. Not WezTerm or Konsole, as their
environment says, which draw a picture only where it is put (PLACE-PICTURES)."
  (not (or (equal (tuatara.runtime:own-variable "TERM_PROGRAM") "WezTerm")
           (tuatara.runtime:own-variable "KONSOLE_VERSION"))))

(defun picture-cells-colourable-p ()
  "True when the cells standing for a picture can say which picture they are:
where the terminal draws a picture in place of its characters
\(PICTURES-IN-TEXT-P), the picture's number is their colour, which takes a
screen of 256 colours or more."
  (or (not (pictures-in-text-p)) (and *colours* (>= *terminal-colours* 256))))

(defmethod tuatara.frontend:frontend-images-p ((f tui-frontend))
  (and (tui-window f)
       (case *tui-pictures* ((nil) nil) ((t) t) (t (terminal-pictures-p)))
       (picture-cells-colourable-p)
       (tuatara.frontend:frontend-cell-pixels f)
       t))

(defmethod tuatara.frontend:frontend-cell-pixels ((f tui-frontend))
  ;; the width and height in pixels, which kitty fills in
  (multiple-value-bind (rows columns width height) (tuatara.io:terminal-window-size 1)
    (when (and rows (plusp rows) (plusp columns) (plusp width) (plusp height))
      (values (max 1 (floor width columns)) (max 1 (floor height rows))))))

(defmethod tuatara.frontend:frontend-picture-cells ((f tui-frontend))
  (length tuatara.frontend:*kitty-marks*))

(defmethod tuatara.frontend:frontend-picture-scale ((f tui-frontend) image columns rows)
  (multiple-value-bind (width height) (tuatara.frontend:frontend-cell-pixels f)
    (when width
      (let ((scale (nth-value 2 (tuatara.frontend:image-cells image columns rows width height))))
        ;; put where it is, not in text, it is made no larger than it is (PLACEMENT-SIZE)
        (if (pictures-in-text-p) scale (min 1 scale))))))

(defmethod tuatara.frontend:frontend-pictures-written-p ((f tui-frontend))
  (not (terminal-answer :shared)))

(defun kitty-command (control &optional (payload ""))
  "Send the terminal a graphics command: CONTROL, its keys and values, and PAYLOAD."
  (format *standard-output* "~c_G~a;~a~c\\" #\Escape control payload #\Escape))

(defvar *shared-pictures* '()
  "The names of the shared memory objects sent to the terminal that it may not
have read (and so not removed) yet, removed when the terminal is let go of.")

(defun local-terminal-p ()
  "True when the terminal may run on this machine, not at the other end of SSH,
so that it is worth asking whether it reads what is put in shared memory here."
  (not (or (tuatara.runtime:own-variable "SSH_CONNECTION") (tuatara.runtime:own-variable "SSH_TTY")
           (tuatara.runtime:own-variable "SSH_CLIENT"))))

(defun send-image-shared (image number)
  "Send the terminal IMAGE's pixels, as its picture NUMBER, through shared
memory: written in an object of /dev/shm, whose name alone goes through the
terminal, which reads it and removes it. NIL when no object could be made."
  (let ((name (make-shared-picture (tuatara.frontend:image-pixels image))))
    (when name
      ;; those the terminal read and removed are let go of here too
      (when (> (length *shared-pictures*) 64)
        (setf *shared-pictures*
              (remove-if-not (lambda (old) (probe-file (shared-picture-path old))) *shared-pictures*)))
      (push name *shared-pictures*)
      (kitty-command (format nil "a=t,t=s,f=~d,s=~d,v=~d,i=~d,S=~d,q=2"
                             (if (= 4 (tuatara.frontend:image-channels image)) 32 24)
                             (tuatara.frontend:image-width image) (tuatara.frontend:image-height image)
                             number (length (tuatara.frontend:image-pixels image)))
                     (shared-name-payload name))
      (finish-output *standard-output*)
      t)))

(defun forget-shared-pictures ()
  "Remove the shared memory objects of pictures the terminal has not read."
  (dolist (name *shared-pictures*)
    (handler-case (sb-posix:unlink (shared-picture-path name)) (sb-posix:syscall-error () nil)))
  (setf *shared-pictures* '()))

(defun send-image (image number)
  "Send the terminal IMAGE's pixels, as its picture NUMBER: through shared
memory when the terminal said it reads them from there (TERMINAL-ANSWER), at
once however large; else written to it in pieces of 4096 digits. It answers
nothing."
  (unless (and (terminal-answer :shared) (send-image-shared image number))
    (send-image-written image number)))

(defun send-image-written (image number)
  "Send the terminal IMAGE's pixels, as its picture NUMBER, written to it in
pieces of 4096 digits of base 64."
  (let* ((pixels (tuatara.frontend:image-pixels image))
         (piece 3072)
         (total (length pixels)))
    (loop for start from 0 below (max 1 total) by piece
          for end = (min total (+ start piece))
          for more = (< end total)
          do (kitty-command (if (zerop start)
                                (format nil "a=t,f=~d,s=~d,v=~d,i=~d,q=2,m=~d"
                                        (if (= 4 (tuatara.frontend:image-channels image)) 32 24)
                                        (tuatara.frontend:image-width image) (tuatara.frontend:image-height image)
                                        number (if more 1 0))
                                (format nil "m=~d" (if more 1 0)))
                            (tuatara.text:base64-string pixels :start start :end end)))
    (finish-output *standard-output*)))

(defparameter *kitty-image-colours* 16
  "How many colours the cells of pictures are written in, each taking one of
the terminal's colour pairs, of which the faces need the most.")

(defun kitty-image-id (count)
  "The number the terminal knows the picture sent COUNT-th (from 0) by. Its
lowest octet, 1 to *KITTY-IMAGE-COLOURS*, is the colour its cells are written
in, so that pictures never use up the colour pairs. Its highest octet is the
mark each row's first cell has as well. There are 4,096 numbers before one
comes again, so that the terminal never shows a picture of long ago in place
of a new one of the same number."
  (let ((count (mod count (* *kitty-image-colours* 256))))
    (logior (ash (floor count *kitty-image-colours*) 24) (1+ (mod count *kitty-image-colours*)))))

(defun image-row-text (row columns &optional (from 0) (id 1))
  "The text of ROW of the cells of the picture numbered ID, COLUMNS of them
from its column FROM: the first marked with its row, its column and, when not
0, the highest octet of ID; the rest following on from it."
  (let ((cell (code-char tuatara.frontend:+kitty-placeholder+))
        (high (ldb (byte 8 24) id)))
    (concatenate 'string
                 (list* cell
                        (code-char (aref tuatara.frontend:*kitty-marks* row))
                        (code-char (aref tuatara.frontend:*kitty-marks* from))
                        (and (plusp high) (list (code-char (aref tuatara.frontend:*kitty-marks* high)))))
                 (make-string (1- columns) :initial-element cell))))

(defmethod tuatara.frontend:frontend-put-image ((f tui-frontend) image row column columns rows &optional offset)
  (multiple-value-bind (width height) (tuatara.frontend:frontend-cell-pixels f)
    (when width
      (multiple-value-bind (across down)
          (if offset
              ;; at its own size: all its cells placed, the part from the offset on shown
              (tuatara.frontend:image-cells image most-positive-fixnum most-positive-fixnum width height)
              (tuatara.frontend:image-cells image columns rows width height))
        (let* ((images (tui-images f))
               ;; a picture has a number for each size it is shown at: two windows of
               ;; different sizes showing one picture each place their own
               (number (loop for n being the hash-keys of images using (hash-value entry)
                             when (and (eq (first entry) image) (eql (second entry) across) (eql (third entry) down))
                               return n)))
          (unless number
            (setf number (kitty-image-id (tui-next-image f)))
            (incf (tui-next-image f))
            (tuatara.runtime:debug-report :redisplay "kitty: picture ~d sent, ~dx~d pixels (image ~d), placed ~dx~d ~
                                                      cells~:[ through the terminal~; through shared memory~]"
                                          number
                                          (tuatara.frontend:image-width image)
                                          (tuatara.frontend:image-height image)
                                          (tuatara.frontend:image-id image) across down (terminal-answer :shared))
            ;; a picture of long ago had this number: the terminal forgets it
            (when (gethash number images)
              (kitty-command (format nil "a=d,d=I,i=~d,q=2" number)))
            (send-image image number)
            (when (pictures-in-text-p)
              (kitty-command (format nil "a=p,U=1,i=~d,p=1,c=~d,r=~d,q=2" number across down)))
            (finish-output *standard-output*)
            (setf (gethash number images) (list image across down nil)))
          (let ((entry (gethash number images)))
            (setf (fourth entry) t)
            (let* ((window (tui-window f))
                   (pair (pair-for (ldb (byte 8 0) number)
                                   (terminal-colour (nth-value 1 (tuatara.display:resolve-face-spec :default)))))
                   (attrs (colour-pair pair)))
              (destructuring-bind (top right bottom left) (tui-padding f)
                (declare (ignore right bottom))
                (let* ((from-row (min (1- down) (if offset (first offset) 0)))
                       (from-column (min (1- across) (if offset (second offset) 0)))
                       (shown-rows (min rows (- down from-row)))
                       (shown-columns (min columns (- across from-column))))
                  (if (pictures-in-text-p)
                      ;; with the pairs used up the cells could not name the picture: none are put
                      (progn
                        ;; the cells, written to the window and not given as a row, are seen in the frame's hash
                        (flet ((mix (n) (setf *frame-hash* (sb-int:mix *frame-hash* (ldb (byte 61 0) n)))))
                          (mix number) (mix row) (mix column) (mix shown-rows) (mix shown-columns)
                          (mix from-row) (mix from-column) (mix pair))
                        (dotimes (r (if (zerop pair) 0 shown-rows))
                          (%wmove window (+ top row r) (+ left column))
                          (attributes-on window attrs)
                          (%waddstr window (image-row-text (+ from-row r) shown-columns from-column number))
                          (attributes-off window)))
                      ;; blank cells, the picture put over them once they are on the screen
                      (let ((blank (tuatara.text:spaces shown-columns)))
                        (dotimes (r shown-rows)
                          (%wmove window (+ top row r) (+ left column))
                          (%waddstr window blank))
                        (push (list number
                                    (1+ (count number (tui-placing f) :key #'first))
                                    (+ top row) (+ left column)
                                    (placement-size image across down offset from-row from-column
                                                    shown-rows shown-columns width height)
                                    shown-rows)
                              (tui-placing f)))))))))))))

(defun clear-picture-id ()
  "The number the terminal knows the clear picture by (PUT-CLEAR-PICTURE):
its lowest octet is one KITTY-IMAGE-ID gives no picture."
  (1+ *kitty-image-colours*))

(defun put-clear-picture (f)
  "Put a clear picture of one pixel at the cursor when the frame F has just
painted shows no picture, in a terminal that draws pictures in place of text
\(PICTURES-IN-TEXT-P)."
  ;; kitty (0.48.2, not its later source) decides whether a frame has pictures from the frame it drew before, so that
  ;; the first picture after a frame with none stays undrawn until something else wakes it, a key or the mouse. With
  ;; this one it never draws a frame with none. Sent whole with each such frame, as clearing the screen, which
  ;; ncurses does of itself, takes it away
  (when (and (tuatara.frontend:frontend-images-p f) (pictures-in-text-p)
             (loop for entry being the hash-values of (tui-images f) never (fourth entry)))
    ;; made once: most frames send it
    (kitty-command (load-time-value (format nil "a=T,f=32,s=1,v=1,i=~d,p=1,C=1,q=2" (clear-picture-id)) t)
                   "AAAAAA==")))

(defun placement-size (image across down offset from-row from-column rows columns width height)
  "The keys of the kitty graphics protocol that size a picture put at its cells
\(PLACE-PICTURES), IMAGE shown ACROSS by DOWN cells of WIDTH by HEIGHT pixels.
With OFFSET, the picture is at its own size, the part from FROM-ROW and
FROM-COLUMN on, ROWS by COLUMNS cells of it. Otherwise it is the whole of it,
as large as fits, its proportions kept. The columns are given where its width
decides, the rows where its height does, neither where it is shown at its own
size."
  (let ((w (tuatara.frontend:image-width image))
        (h (tuatara.frontend:image-height image)))
    (if offset
        (let ((x (* from-column width)) (y (* from-row height)))
          (format nil "x=~d,y=~d,w=~d,h=~d" x y
                  (max 1 (min (* columns width) (- w x))) (max 1 (min (* rows height) (- h y)))))
        (let ((by-width (/ (* across width) (max 1 w)))
              (by-height (/ (* down height) (max 1 h))))
          (cond ((and (>= by-width 1) (>= by-height 1)) "")
                ((<= by-width by-height) (format nil "c=~d" across))
                (t (format nil "r=~d" down)))))))

(defun place-pictures (f)
  "Put the pictures of the frame F has just painted at their cells, in a
terminal that draws no picture in place of text (PICTURES-IN-TEXT-P): each
from its top left cell, the cursor kept where it is; and take away those the
frame before placed that this one does not."
  (let ((placing (tui-placing f)))
    (dolist (old (tui-placed f))
      (unless (find-if (lambda (new) (and (eql (first new) (first old)) (eql (second new) (second old)))) placing)
        (kitty-command (format nil "a=d,d=i,i=~d,p=~d,q=2" (first old) (second old)))))
    (when placing
      (terminal-control "7")
      (dolist (place placing)
        (destructuring-bind (number id row column size rows) place
          (declare (ignore rows))
          (terminal-control "[~d;~dH" (1+ row) (1+ column))
          (kitty-command (format nil "a=p,i=~d,p=~d,C=1,q=2~:[~;,~a~]" number id (plusp (length size)) size))))
      (terminal-control "8"))
    (setf (tui-placed f) placing
          (tui-placing f) '())))

(defun redraw-unplaced (f)
  "Have ncurses write again, in the frame about to be shown, the rows where
the frame before put a picture at its cells that this one does not put the
same: the terminal may keep a picture's part in a cell until it is written."
  (let ((window (tui-window f)) (placing (tui-placing f)))
    (dolist (old (tui-placed f))
      (unless (find-if (lambda (new) (equal (subseq new 0 5) (subseq old 0 5))) placing)
        (%wredrawln window (third old) (sixth old))))))

(defun forget-images (f all)
  "Have the terminal let go of the pictures F sent that the frame just
painted did not show (with ALL, of every one), and start the next frame."
  (let ((images (tui-images f)) (forgot nil))
    (when (and all (tuatara.frontend:frontend-images-p f))
      (kitty-command (format nil "a=d,d=I,i=~d,q=2" (clear-picture-id)))
      (setf forgot t))
    (loop for number being the hash-keys of images using (hash-value entry)
          do (if (and (fourth entry) (not all))
                 (setf (fourth entry) nil)
                 (progn (kitty-command (format nil "a=d,d=I,i=~d,q=2" number))
                        (tuatara.runtime:debug-report :redisplay "kitty: picture ~d let go of" number)
                        (remhash number images)
                        (setf forgot t))))
    (when forgot (finish-output *standard-output*))))
