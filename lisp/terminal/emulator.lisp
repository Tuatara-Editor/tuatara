;;;; lisp/terminal/emulator.lisp --- A program on a pseudo-terminal, its screen kept by the terminal library.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A program (your shell) runs on a pseudo-terminal; what it prints is read
;;;; by a thread of its own and given to the terminal library (libghostty-vt,
;;;; from Ghostty), which keeps the screen, the scrollback and the program's
;;;; modes. The editor's thread asks for what changed when it draws a frame
;;;; (EMULATOR-FRAME): the reader steps aside while it does, so that however
;;;; much the program prints, the editor never waits more than a few
;;;; milliseconds. What is typed goes to the program through a writer thread
;;;; of its own, so a program that reads nothing never holds the editor up.
;;;; The library is loaded when a terminal is first started, from terminal/
;;;; beside the program or the source tree's build/terminal/
;;;; (tools/terminal-library.sh builds it); layout.sexp beside it says what its
;;;; C headers say of the values and structures read here.

(in-package #:tuatara.terminal-emulator)

;;; The library

(defvar *terminal-library-directories* '()
  "Directories searched in order for the terminal library (libghostty-vt.so and
its layout.sexp); when empty, terminal/ beside the program, then the source
tree's build/terminal/.")

(defvar *terminal-layout* nil
  "What the terminal library's headers say (layout.sexp), a property list of
values and offsets, once the library is loaded; NIL before. Set it with
SET-TERMINAL-LAYOUT, which keeps VT's cells in step.")

(defvar *layout-cells* (make-hash-table :test 'eq :synchronized t)
  "A cell (KEY . VALUE) for each key of the layout VT has been asked for, its
value as *TERMINAL-LAYOUT* gives it, so that a key named in the code is read
without looking through the layout.")

(defun layout-cell (key)
  "The cell of *LAYOUT-CELLS* for KEY, made the first time."
  (or (gethash key *layout-cells*)
      (setf (gethash key *layout-cells*) (cons key (getf *terminal-layout* key)))))

(defvar *physical-keys* (make-hash-table :test 'eql)
  "The terminal library's physical key of each key base Tuatara has (a
character, its small letter for a letter, or a key's keyword), from the
layout's :KEYS, made with the layout (SET-TERMINAL-LAYOUT).")

(defun physical-keys-table (keys)
  "KEYS, the layout's (NAME . NUMBER) of physical keys, NAME a character or a
key's keyword written down, as a table by the key's base for *PHYSICAL-KEYS*."
  (let ((table (make-hash-table :test 'eql)))
    (loop for (name . number) in keys
          do (setf (gethash (if (= (length name) 1)
                                (char name 0)
                                (intern (string-upcase (string-left-trim ":" name)) :keyword))
                            table)
                   number))
    table))

(defun set-terminal-layout (layout)
  "Make LAYOUT, a property list read from layout.sexp, the terminal library's
layout, and every cell of *LAYOUT-CELLS* hold its value there."
  (setf *terminal-layout* layout
        *physical-keys* (physical-keys-table (getf layout :keys)))
  (maphash (lambda (key cell) (setf (cdr cell) (getf layout key))) *layout-cells*)
  layout)

(defun terminal-library-directories ()
  "The directories searched for the terminal library."
  (or *terminal-library-directories* (tuatara.runtime:resource-directories "terminal/" "build/terminal/")))

(defun terminal-library-p ()
  "True when the terminal library is loaded, loading it and reading its
layout the first time it is needed."
  (or (and *terminal-layout* t)
      (let ((directory (find-if (lambda (d) (and (probe-file (merge-pathnames "libghostty-vt.so" d))
                                                 (probe-file (merge-pathnames "layout.sexp" d))))
                                (terminal-library-directories))))
        (when (and directory (foreign-library-p (namestring (merge-pathnames "libghostty-vt.so" directory)))
                   (foreign-library-p (namestring (merge-pathnames "libtuatara-terminal.so" directory))))
          (set-terminal-layout
           (with-open-file (in (merge-pathnames "layout.sexp" directory))
             (let ((*read-eval* nil) (*package* (find-package :keyword))) (read in))))
          t))))

(declaim (inline layout-cell-value))
(defun layout-cell-value (cell)
  "The value CELL, one of *LAYOUT-CELLS*, holds; an error when the layout has none."
  (or (cdr cell) (refuse "The terminal library's layout says nothing of ~s" (car cell))))

(defun vt (key)
  "The value KEY has in the terminal library's layout (*TERMINAL-LAYOUT*)."
  (layout-cell-value (layout-cell key)))

(define-compiler-macro vt (&whole form key)
  "A key written as a keyword read from its cell, found once when the code is loaded."
  (if (keywordp key)
      `(layout-cell-value (load-time-value (layout-cell ,key)))
      form))

;;; The library's C functions

(declaim (inline %ghostty-terminal-new %ghostty-terminal-free %ghostty-terminal-set %ghostty-terminal-get
                 %ghostty-terminal-resize %ghostty-terminal-vt-write %ghostty-terminal-compress %ghostty-build-info
                 %ghostty-alloc %ghostty-sys-set %ghostty-render-state-new %ghostty-render-state-free
                 %ghostty-render-state-update %ghostty-render-state-get %ghostty-render-state-clean
                 %ghostty-render-state-row-iterator-new %ghostty-render-state-row-iterator-free
                 %ghostty-render-state-row-iterator-next %ghostty-render-state-row-iterator-next-dirty
                 %ghostty-render-state-row-get %ghostty-render-state-row-cells-new
                 %ghostty-render-state-row-cells-free %ghostty-render-state-row-cells-next
                 %ghostty-render-state-row-cells-get %ghostty-row-get %ghostty-cell-get %ghostty-key-encoder-new
                 %ghostty-key-encoder-free %ghostty-key-encoder-set-from-terminal %ghostty-key-encoder-encode
                 %ghostty-key-event-new %ghostty-key-event-free %ghostty-key-event-set-action
                 %ghostty-key-event-set-key %ghostty-key-event-set-mods %ghostty-key-event-set-unshifted-codepoint
                 %ghostty-mouse-encoder-new %ghostty-mouse-encoder-free %ghostty-mouse-encoder-set-from-terminal
                 %ghostty-mouse-event-new %ghostty-mouse-event-free %ghostty-paste-encode %ghostty-kitty-graphics-get
                 %ghostty-kitty-graphics-image %ghostty-kitty-graphics-image-get
                 %ghostty-kitty-graphics-placement-iterator-new %ghostty-kitty-graphics-placement-iterator-free
                 %ghostty-kitty-graphics-placement-next %ghostty-kitty-graphics-placement-get
                 %ghostty-kitty-graphics-placement-render-info %tuatara-terminal-key-text %tuatara-terminal-mouse
                 %tuatara-terminal-link %tuatara-terminal-text %tuatara-terminal-text-free %memmem))

(define-c-function ("ghostty_terminal_new" %ghostty-terminal-new) :int
  (allocator :pointer) (place :pointer) (columns :uint16) (rows :uint16))
(define-c-function ("ghostty_terminal_free" %ghostty-terminal-free) :void (terminal :pointer))
(define-c-function ("ghostty_terminal_set" %ghostty-terminal-set) :int
  (terminal :pointer) (option :int) (value :pointer))
(define-c-function ("ghostty_terminal_get" %ghostty-terminal-get) :int (terminal :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_terminal_resize" %ghostty-terminal-resize) :int
  (terminal :pointer) (columns :uint16) (rows :uint16) (cell-width :uint32) (cell-height :uint32))
(define-c-function ("ghostty_terminal_vt_write" %ghostty-terminal-vt-write) :void
  (terminal :pointer) (data :pointer) (size :size))
(define-c-function ("ghostty_terminal_compress" %ghostty-terminal-compress) :int
  (terminal :pointer) (how :int) (result :pointer))
(define-c-function ("ghostty_build_info" %ghostty-build-info) :int (what :int) (place :pointer))
(define-c-function ("ghostty_alloc" %ghostty-alloc) :pointer (allocator :pointer) (size :size))
(define-c-function ("ghostty_sys_set" %ghostty-sys-set) :int (what :int) (value :pointer))
(define-c-function ("ghostty_render_state_new" %ghostty-render-state-new) :int (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_render_state_free" %ghostty-render-state-free) :void (state :pointer))
(define-c-function ("ghostty_render_state_update" %ghostty-render-state-update) :int
  (state :pointer) (terminal :pointer))
(define-c-function ("ghostty_render_state_get" %ghostty-render-state-get) :int
  (state :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_render_state_clean" %ghostty-render-state-clean) :int (state :pointer))
(define-c-function ("ghostty_render_state_row_iterator_new" %ghostty-render-state-row-iterator-new) :int
  (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_render_state_row_iterator_free" %ghostty-render-state-row-iterator-free) :void
  (iterator :pointer))
(define-c-function ("ghostty_render_state_row_iterator_next" %ghostty-render-state-row-iterator-next) :bool
  (iterator :pointer))
(define-c-function ("ghostty_render_state_row_iterator_next_dirty" %ghostty-render-state-row-iterator-next-dirty) :bool
  (iterator :pointer) (row :pointer))
(define-c-function ("ghostty_render_state_row_get" %ghostty-render-state-row-get) :int
  (iterator :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_render_state_row_cells_new" %ghostty-render-state-row-cells-new) :int
  (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_render_state_row_cells_free" %ghostty-render-state-row-cells-free) :void (cells :pointer))
(define-c-function ("ghostty_render_state_row_cells_next" %ghostty-render-state-row-cells-next) :bool (cells :pointer))
(define-c-function ("ghostty_render_state_row_cells_get" %ghostty-render-state-row-cells-get) :int
  (cells :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_row_get" %ghostty-row-get) :int (row :uint64) (what :int) (place :pointer))
(define-c-function ("ghostty_cell_get" %ghostty-cell-get) :int (cell :uint64) (what :int) (place :pointer))
(define-c-function ("ghostty_key_encoder_new" %ghostty-key-encoder-new) :int (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_key_encoder_free" %ghostty-key-encoder-free) :void (encoder :pointer))
(define-c-function ("ghostty_key_encoder_set_from_terminal" %ghostty-key-encoder-set-from-terminal) :void
  (encoder :pointer) (terminal :pointer))
(define-c-function ("ghostty_key_encoder_encode" %ghostty-key-encoder-encode) :int
  (encoder :pointer) (event :pointer) (out :pointer) (size :size) (length :pointer))
(define-c-function ("ghostty_key_event_new" %ghostty-key-event-new) :int (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_key_event_free" %ghostty-key-event-free) :void (event :pointer))
(define-c-function ("ghostty_key_event_set_action" %ghostty-key-event-set-action) :void (event :pointer) (action :int))
(define-c-function ("ghostty_key_event_set_key" %ghostty-key-event-set-key) :void (event :pointer) (key :int))
(define-c-function ("ghostty_key_event_set_mods" %ghostty-key-event-set-mods) :void (event :pointer) (mods :uint16))
(define-c-function ("ghostty_key_event_set_unshifted_codepoint" %ghostty-key-event-set-unshifted-codepoint) :void
  (event :pointer) (code :uint32))
(define-c-function ("ghostty_mouse_encoder_new" %ghostty-mouse-encoder-new) :int (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_mouse_encoder_free" %ghostty-mouse-encoder-free) :void (encoder :pointer))
(define-c-function ("ghostty_mouse_encoder_set_from_terminal" %ghostty-mouse-encoder-set-from-terminal) :void
  (encoder :pointer) (terminal :pointer))
(define-c-function ("ghostty_mouse_event_new" %ghostty-mouse-event-new) :int (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_mouse_event_free" %ghostty-mouse-event-free) :void (event :pointer))
(define-c-function ("ghostty_paste_encode" %ghostty-paste-encode) :int
  (data :pointer) (size :size) (bracketed :bool) (out :pointer) (room :size) (written :pointer))
(define-c-function ("ghostty_kitty_graphics_get" %ghostty-kitty-graphics-get) :int
  (graphics :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_kitty_graphics_image" %ghostty-kitty-graphics-image) :pointer
  (graphics :pointer) (id :uint32))
(define-c-function ("ghostty_kitty_graphics_image_get" %ghostty-kitty-graphics-image-get) :int
  (image :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_kitty_graphics_placement_iterator_new" %ghostty-kitty-graphics-placement-iterator-new) :int
  (allocator :pointer) (place :pointer))
(define-c-function ("ghostty_kitty_graphics_placement_iterator_free"
                    %ghostty-kitty-graphics-placement-iterator-free) :void
  (iterator :pointer))
(define-c-function ("ghostty_kitty_graphics_placement_next" %ghostty-kitty-graphics-placement-next) :bool
  (iterator :pointer))
(define-c-function ("ghostty_kitty_graphics_placement_get" %ghostty-kitty-graphics-placement-get) :int
  (iterator :pointer) (what :int) (place :pointer))
(define-c-function ("ghostty_kitty_graphics_placement_render_info" %ghostty-kitty-graphics-placement-render-info) :int
  (iterator :pointer) (image :pointer) (terminal :pointer) (info :pointer))
(define-c-function ("tuatara_terminal_key_text" %tuatara-terminal-key-text) :void
  (event :pointer) (text :pointer) (size :size))
(define-c-function ("tuatara_terminal_mouse" %tuatara-terminal-mouse) :int
  (encoder :pointer) (event :pointer) (action :int) (button :int) (mods :int) (column :int) (row :int)
  (columns :int) (rows :int) (pressed :int) (out :pointer) (size :size) (length :pointer))
(define-c-function ("tuatara_terminal_link" %tuatara-terminal-link) :int
  (terminal :pointer) (history :int) (column :int) (row :int) (out :pointer) (size :size) (length :pointer))
(define-c-function ("tuatara_terminal_text" %tuatara-terminal-text) :int
  (terminal :pointer) (styled :int) (out :pointer) (length :pointer))
(define-c-function ("tuatara_terminal_text_free" %tuatara-terminal-text-free) :void (text :pointer) (length :size))
(define-c-function ("memmem" %memmem) :pointer (haystack :pointer) (size :size) (needle :pointer) (needle-size :size))

;;; An emulator

(define-record (emulator (:constructor %make-emulator) (:copier nil))
  "A program running on a pseudo-terminal, its screen kept by the terminal
library. TERMINAL, RENDER-STATE, ITERATOR and CELLS are the library's handles.
ENCODER and EVENT turn keys into what the program reads, MOUSE-ENCODER and
MOUSE-EVENT what the mouse does. PROCESS is the program, and file descriptor
\(FD) the pseudo-terminal's side the editor holds. LOCK guards the library's
state. WANTED is set while the editor's thread wants a frame, the reader waiting
on TURN meanwhile. CHANGED is set when the program printed since the last frame.
CLOSED is set once the program's side is gone. WAKE, when given, is called when
a frame is wanted after quiet. LAST-OUTPUT is when the program last printed
\(internal real time). TO-COMPRESS is set while its scrollback has not been
compressed since. CELL-WIDTH and CELL-HEIGHT are a cell's pixels where known (0
else). PLACEMENTS is the library's iterator over the pictures shown, when
pictures are on. PICTURE-MEMORY is the most octets of pictures it keeps.
GRAPHICS-GENERATION is what the library said of its pictures when they were last
counted (KEEP-PLACEMENTS-WITHIN-BOUNDS). PICTURES-DROPPED is true once they were
dropped. PICTURES are the pictures made of them for the editor, by what they
were made from, and PICTURES-SHOWN those of them a frame shows. PLACEHOLDERS is,
for each row of the screen, the cells standing for a part of a picture
\(ROW-PLACEHOLDERS). PLACEHOLDER-ENDS is the table a frame joins their runs with
\(PLACEHOLDER-AREAS). INPUT-LOCK guards the encoders and their events, which hold
what the program last asked of keys and the mouse (SYNC-INPUT-STATE), so that
typing never waits for the library. BRACKETED-PASTE-P and SCROLLS-BY-KEYS-P say,
as of the program's last output, two things. One is whether it asks for pastes
marked as pasted, so that a shell runs none of a paste's lines until RET. The
other is whether the wheel is to send it the up and down keys, as a full-screen
program on the alternate screen that leaves alternate scrolling on (mode 1007)
wants, such as less. REPLIES counts the octets of the library's answers to the
program waiting in OUTBOX (*TERMINAL-REPLY-LIMIT*). GROUP is the process group
of its program, kept once it is known (EMULATOR-PROGRAM-GROUP)."
  (id 0 :type fixnum :documentation "The number EMULATOR is known by among the running emulators.")
  (terminal nil :documentation "The terminal library's handle for the screen of EMULATOR.")
  (render-state nil :documentation "The library's render state handle of EMULATOR.")
  (iterator nil :documentation "The library's row iterator handle of EMULATOR.")
  (cells nil :documentation "The library's row cells handle of EMULATOR.")
  (encoder nil :documentation "The encoder that turns keys into what the program of EMULATOR reads.")
  (event nil :documentation "The key event the encoder of EMULATOR works on.")
  (mouse-encoder nil
                 :documentation "The encoder that turns what the mouse does into what the program of EMULATOR reads.")
  (mouse-event nil :documentation "The mouse event the mouse encoder of EMULATOR works on.")
  (process nil :documentation "The program EMULATOR runs.")
  (fd -1 :type fixnum :documentation "The file descriptor (FD) of the pseudo-terminal side EMULATOR holds.")
  (last-output 0 :type integer :documentation "When the program of EMULATOR last printed, in internal real time.")
  (last-read 0 :type integer
             :documentation "When the whole text of EMULATOR was last read, which unpacks its scrollback, in internal
real time.")
  (to-compress nil
               :documentation "True while the scrollback of EMULATOR has not been compressed since the program
printed or its whole text was read.")
  (group nil :documentation "The process group of the program of EMULATOR, kept once it is known.")
  (cell-width 0 :type fixnum :documentation "The width of a cell of EMULATOR in pixels, or 0 when not known.")
  (cell-height 0 :type fixnum :documentation "The height of a cell of EMULATOR in pixels, or 0 when not known.")
  (placements nil :documentation "The library's iterator over the pictures EMULATOR shows, when pictures are on.")
  (placeholders nil
                :documentation "For each row of the screen of EMULATOR, the cells standing for a part of a picture.")
  (picture-memory 0 :type (unsigned-byte 64) :documentation "The most octets of pictures EMULATOR keeps.")
  (graphics-generation 0 :type (unsigned-byte 64)
                       :documentation "What the library said of the pictures of EMULATOR when they were last counted.")
  (pictures-dropped nil :documentation "True once the pictures of EMULATOR were dropped.")
  (cut-octets 0 :type unsigned-byte :documentation "The octets of the parts of pictures a frame of EMULATOR shows.")
  (cuts-left-out nil :documentation "True once a frame of EMULATOR left out parts of pictures, for want of room.")
  (pictures (make-hash-table :test 'equal)
            :documentation "The pictures made for the editor from those of EMULATOR, by what they were made from.")
  (pictures-shown (make-hash-table :test 'equal)
                  :documentation "The pictures of EMULATOR that a frame shows, by what they were made from.")
  (placeholder-ends (make-hash-table)
                    :documentation "The table a frame joins the runs of placeholders of EMULATOR with.")
  (lock (sb-thread:make-mutex :name "terminal") :documentation "The lock that guards the library's state of EMULATOR.")
  (input-lock (sb-thread:make-mutex :name "terminal input")
              :documentation "The lock that guards the encoders of EMULATOR and their events.")
  (turn (sb-thread:make-waitqueue :name "terminal turn")
        :documentation "The wait queue the reader of EMULATOR waits on while the editor's thread wants a frame.")
  (wanted nil :documentation "True while the editor's thread wants a frame of EMULATOR.")
  (changed nil :documentation "True when the program of EMULATOR printed since the last frame.")
  (closed nil :documentation "True once the program's side of EMULATOR is gone.")
  (reader nil :documentation "The thread that reads the output of the program of EMULATOR.")
  (writer nil :documentation "The thread that writes input to the program of EMULATOR.")
  (bracketed-paste-p nil
                     :documentation "True when the program of EMULATOR asks for pastes marked as pasted, as of its
last output.")
  (scrolls-by-keys-p nil
                     :documentation "True when the wheel sends the program of EMULATOR the up and down keys, as of its
last output.")
  (alternate-screen-p nil
                      :documentation "True when the program of EMULATOR is on the alternate screen, as of its last
output.")
  (outbox (sb-concurrency:make-mailbox :name "terminal input")
          :documentation "The mailbox of input waiting to be written to the program of EMULATOR.")
  (replies 0 :type sb-ext:word
           :documentation "How many octets of the library's answers to the program of EMULATOR wait in its outbox.")
  (wake nil :documentation "The function called when a frame of EMULATOR is wanted after quiet, or NIL.")
  (columns 80 :type fixnum :documentation "The columns of the screen of EMULATOR.")
  (rows 24 :type fixnum :documentation "The rows of the screen of EMULATOR."))

(defvar *emulators* (make-hash-table :synchronized t)
  "The emulators running, by their number, for the library's callbacks.")

(defvar *emulator-count* (list 0)
  "How many emulators have been started, in its car: the next one's number.")

(defparameter *terminal-environment* '("TERM=xterm-256color" "COLORTERM=truecolor")
  "Variables a terminal's program gets in place of the editor's own of the same names.")

(defparameter *terminal-read-size* 65536
  "The most octets of a program's output read, and given to the library, at a time:
the longest the editor's thread can wait for a frame.")

;; text asking over and over while the program reads nothing (a file shown with cat) cannot fill the memory
(defparameter *terminal-reply-limit* (* 1024 1024)
  "The most octets of the terminal's answers to its program (to its question
what the terminal is, or where the cursor is) waiting for the program to read
them. Answers past it are dropped; what you type is never dropped.")

(defmacro alien-address (alien)
  "The address of ALIEN, a variable of WITH-ALIEN, for the library to put an
answer in: given to the library's functions as a pointer."
  `(sb-alien:alien-sap (sb-alien:addr ,alien)))

(defun out-pointer (function &rest arguments)
  "Call FUNCTION with ARGUMENTS and a place for a pointer, which it fills;
return the pointer, or signal an error when it returns other than success."
  (sb-alien:with-alien ((place sb-sys:system-area-pointer (tuatara.runtime:null-pointer)))
    (let ((result (apply function (append arguments (list (alien-address place))))))
      (unless (eql result (vt :success)) (refuse "The terminal library refused (~d)" result)))
    place))

(defun vt-new (constructor &rest arguments)
  "Make one of the terminal library's objects with CONSTRUCTOR, its function
taking the library's own allocator, a place for the object, then ARGUMENTS;
return the object, or signal an error when the library refuses."
  (out-pointer (lambda (place) (apply constructor (tuatara.runtime:null-pointer) place arguments))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *library-objects*
    '((emulator-terminal nil %ghostty-terminal-free)
      (emulator-placements nil %ghostty-kitty-graphics-placement-iterator-free)
      (emulator-render-state %ghostty-render-state-new %ghostty-render-state-free)
      (emulator-iterator %ghostty-render-state-row-iterator-new %ghostty-render-state-row-iterator-free)
      (emulator-cells %ghostty-render-state-row-cells-new %ghostty-render-state-row-cells-free)
      (emulator-encoder %ghostty-key-encoder-new %ghostty-key-encoder-free)
      (emulator-event %ghostty-key-event-new %ghostty-key-event-free)
      (emulator-mouse-encoder %ghostty-mouse-encoder-new %ghostty-mouse-encoder-free)
      (emulator-mouse-event %ghostty-mouse-event-new %ghostty-mouse-event-free))
    "The terminal library's objects an emulator holds: each its slot's reader,
the library's function that makes it from no more than a place for it (NIL for one
made otherwise, the terminal, which takes its size, and the pictures'
iterator, made only when pictures are on), and the one that frees it."))

(defmacro make-library-objects (emulator)
  "Make EMULATOR's objects of *LIBRARY-OBJECTS* that need no more than a place."
  `(setf ,@(loop for (slot constructor) in *library-objects*
                 when constructor append `((,slot ,emulator) (vt-new #',constructor)))))

(defmacro free-library-objects (emulator)
  "Free each of EMULATOR's objects of *LIBRARY-OBJECTS* it has, the terminal
last, and forget them."
  `(progn ,@(loop for (slot nil free) in (reverse *library-objects*)
                  collect `(let ((object (,slot ,emulator)))
                             (when object
                               (,free object)
                               (setf (,slot ,emulator) nil))))))

(defun set-size-option (terminal option value)
  "Set the terminal library's OPTION of TERMINAL to VALUE, a size."
  (sb-alien:with-alien ((place (sb-alien:unsigned 64) value))
    (%ghostty-terminal-set terminal option (alien-address place))))

(defun library-size (terminal what)
  "The size the terminal library keeps of TERMINAL as WHAT (a :data- value of
its layout), or NIL when it gives none."
  (sb-alien:with-alien ((place (sb-alien:unsigned 64) 0))
    (and (eql (vt :success) (%ghostty-terminal-get terminal what (alien-address place)))
         place)))

(defun terminal-library-version ()
  "The version of the terminal library (libghostty-vt), as the library loaded
says it, such as \"1.0.0\"; NIL when there is no such library here."
  (when (terminal-library-p)
    (sb-alien:with-alien ((place (array (sb-alien:unsigned 64) 2)))
      (when (eql (vt :success)
                 (%ghostty-build-info (vt :build-info-version) (sb-alien:alien-sap place)))
        (let ((start (sb-sys:int-sap (sb-alien:deref place 0))))
          (coerce (loop for at below (min 64 (sb-alien:deref place 1))
                        collect (code-char (sb-sys:sap-ref-8 start at)))
                  'string))))))

(sb-alien:define-alien-callable tuatara-terminal-write-pty sb-alien:void
  ((terminal sb-sys:system-area-pointer) (userdata sb-sys:system-area-pointer)
   (data sb-sys:system-area-pointer) (size (sb-alien:unsigned 64)))
  terminal                              ; not used: a callable's body takes no declarations
  (let ((emulator (gethash (sb-sys:sap-int userdata) *emulators*)))
    ;; an answer past the limit dropped: the program reads none of them meanwhile
    (when (and emulator (<= (+ (emulator-replies emulator) size) *terminal-reply-limit*))
      (sb-ext:atomic-incf (emulator-replies emulator) size)
      (sb-concurrency:send-message (emulator-outbox emulator) (cons :reply (tuatara.io:sap-octets data size))))))

(defun set-window-size (fd columns rows &optional (cell-width 0) (cell-height 0))
  "Tell the pseudo-terminal open as file descriptor (FD) its size, COLUMNS by
ROWS of cells CELL-WIDTH by CELL-HEIGHT pixels (0 when not known), which
the program reads (TIOCSWINSZ): a program sending pictures sizes them by
it."
  (tuatara.io:set-terminal-window-size fd rows columns (* columns cell-width) (* rows cell-height)))

(defun resize-library (emulator columns rows cell-width cell-height)
  "Make the screen the library keeps for EMULATOR COLUMNS by ROWS, of cells
CELL-WIDTH by CELL-HEIGHT pixels (0 when not known), by which it sizes
pictures given no size in cells. To be called holding the library, or
before its reader starts."
  (%ghostty-terminal-resize (emulator-terminal emulator) columns rows cell-width cell-height))

(defun terminal-environment (environment)
  "The variables a terminal's program gets: ENVIRONMENT (NAME=VALUE strings),
or the editor's own, with *TERMINAL-ENVIRONMENT* in place of those it names."
  (let ((names (mapcar (lambda (v) (subseq v 0 (1+ (position #\= v)))) *terminal-environment*)))
    (append *terminal-environment*
            (remove-if (lambda (v) (some (lambda (name) (uiop:string-prefix-p name v)) names))
                       (or environment (tuatara.io:program-environment))))))

(defun start-emulator (program arguments &key (columns 80) (rows 24) directory environment wake
                                           (scrollback-lines 100000) (scrollback-bytes (* 256 1024 1024))
                                           pictures (cell-width 0) (cell-height 0))
  "Run PROGRAM with ARGUMENTS on a pseudo-terminal of COLUMNS by ROWS, in a
session of its own whose controlling terminal it is (setsid). The terminal is
set as terminals are (echo on, UTF-8: stty sane iutf8). The program runs in
DIRECTORY, with ENVIRONMENT its variables (TERMINAL-ENVIRONMENT). Its screen is
kept by the terminal library with SCROLLBACK-LINES lines of scrollback
\(SCROLLBACK-BYTES at most), cells of CELL-WIDTH by CELL-HEIGHT pixels where
known. With PICTURES, the pictures the program sends (the kitty graphics
protocol) are kept, *TERMINAL-PICTURE-MEMORY* octets at most, for EMULATOR-FRAME
to give; without, none is kept. WAKE, a function of no arguments, is called on
the reader's thread when the program printed after quiet, so that a frame is
drawn. Returns the EMULATOR; an error when the library cannot be loaded."
  (unless (terminal-library-p)
    (refuse "The terminal library is not there (tools/terminal-library.sh builds it)"))
  (let* ((id (1+ (sb-ext:atomic-incf (car *emulator-count*))))
         (terminal (vt-new #'%ghostty-terminal-new columns rows))
         (emulator (%make-emulator :id id :terminal terminal :columns columns :rows rows :wake wake
                                   :cell-width cell-width :cell-height cell-height))
         (started nil))
    ;; a start that fails leaves nothing behind: the library's objects freed, the program ended
    (unwind-protect
         (progn
           (set-size-option terminal (vt :opt-scrollback-max-lines) scrollback-lines)
           (if pictures
               (allow-pictures emulator)
               (set-size-option terminal (vt :opt-kitty-storage-limit) 0))
           ;; a cell's pixels, by which the library sizes pictures not given a size in cells
           (when (and (plusp cell-width) (plusp cell-height))
             (resize-library emulator columns rows cell-width cell-height))
           ;; the line limit is kept a page of lines at a time: none at all only by a limit of no octets
           (set-size-option terminal (vt :opt-scrollback-max-bytes) (if (zerop scrollback-lines) 0 scrollback-bytes))
           (%ghostty-terminal-set terminal (vt :opt-userdata) (sb-sys:int-sap id))
           (%ghostty-terminal-set terminal (vt :opt-write-pty)
                                  (sb-alien:alien-sap (sb-alien:alien-callable-function 'tuatara-terminal-write-pty)))
           (make-library-objects emulator)
           (sync-input-state emulator)
           (setf (gethash id *emulators*) emulator)
           ;; a session of its own, the pseudo-terminal its controlling terminal, for job control (C-z, fg);
           ;; the terminal's usual settings before the program starts (echo on, UTF-8), which a
           ;; program's line editor reads as it starts
           (let ((process (tuatara.io:start-program
                           (list* "/bin/sh" "-c" "stty sane iutf8 2>/dev/null; exec \"$0\" \"$@\"" program arguments)
                           :session :terminal :pty t :directory directory :external-format :default
                           :environment (terminal-environment environment))))
             (setf (emulator-process emulator) process
                   (emulator-fd emulator) (sb-sys:fd-stream-fd (sb-ext:process-pty process)))
             (set-window-size (emulator-fd emulator) columns rows cell-width cell-height))
           (setf (emulator-reader emulator) (start-emulator-thread emulator "tuatara terminal reader"
                                                                   #'read-program-output)
                 (emulator-writer emulator) (start-emulator-thread emulator "tuatara terminal writer"
                                                                   #'write-program-input))
           (setf started t)
           emulator)
      (unless started
        (if (emulator-process emulator)
            (stop-emulator emulator)
            (progn (free-library-objects emulator)
                   (remhash id *emulators*)))))))

(defparameter *leaving-the-other-screen*
  (coerce (list 27 91 63 49 48 52 57 108) '(vector (unsigned-byte 8)))
  "The octets of the sequence that leaves the alternate screen and puts the cursor back (ESC [ ? 1 0 4 9 l).")

;; else the cursor would go back where it was saved long ago, inside the text
(defun write-to-library (emulator buffer count leaving)
  "Give the terminal library of EMULATOR the COUNT octets at BUFFER, a pointer,
but for a sequence LEAVING, a pointer to *LEAVING-THE-OTHER-SCREEN*, that comes
while the alternate screen is not shown, as a login's logout sends: the
cursor stays where it is. The start of such a sequence at the very end is
kept: moved to the start of BUFFER, its length returned, for the next read to
go on after it."
  (let ((terminal (emulator-terminal emulator)) (start 0) (size (length *leaving-the-other-screen*)))
    (flet ((pass (from to)
             (when (< from to)
               (%ghostty-terminal-vt-write terminal (sb-sys:sap+ buffer from) (- to from)))))
      (loop
        (let ((found (%memmem (sb-sys:sap+ buffer start) (- count start) leaving size)))
          (when (zerop (sb-sys:sap-int found)) (return))
          (let ((at (sb-sys:sap- found buffer)))
            (pass start at)
            (when (eql (library-size terminal (vt :data-active-screen)) (vt :screen-alternate))
              (pass at (+ at size)))
            (setf start (+ at size)))))
      (let ((kept (loop for length from (min (1- size) (- count start)) downto 1
                        when (loop for i below length
                                   always (= (sb-sys:sap-ref-8 buffer (+ (- count length) i))
                                             (sb-sys:sap-ref-8 leaving i)))
                        return length
                        finally (return 0))))
        (pass start (- count kept))
        (dotimes (i kept)
          (setf (sb-sys:sap-ref-8 buffer i) (sb-sys:sap-ref-8 buffer (+ (- count kept) i))))
        kept))))

(defun start-emulator-thread (emulator name work)
  "Start a thread called NAME doing WORK, a function of EMULATOR and a file
descriptor (FD) of its pseudo-terminal that is the thread's own, closed by
the thread as it ends: the pseudo-terminal closed as the emulator stops
\(STOP-EMULATOR) never leaves a thread still at work with a number another
file may have taken."
  (let ((fd (tuatara.runtime:duplicate-fd (emulator-fd emulator))) (started nil))
    (unwind-protect
         (prog1 (tuatara.runtime:make-guarded-thread
                 (lambda () (unwind-protect (funcall work emulator fd) (tuatara.runtime:close-fd-quietly fd)))
                 :name name :niceness 0)
           (setf started t))
      (unless started (tuatara.runtime:close-fd-quietly fd)))))

(defun read-program-output (emulator fd)
  "What EMULATOR's reader thread does, through FD, its pseudo-terminal: read
the program's output a block at a time and give it to the library, stepping
aside while the editor wants a frame, and keep what the program asks of keys,
the mouse and pastes (SYNC-INPUT-STATE); wake the editor when something
changed after quiet. Ends when the program's side of the pseudo-terminal is
gone, when the program has ended and nothing is left to read, though a
program it started still holds the terminal (one left in the background, or
run in a session of its own), or once the emulator is stopped (STOP-EMULATOR)
and the read under way returns."
  (let ((held 0)
        (looked nil)
        ;; a descriptor of the program that turns readable as it ends, waited on beside the terminal
        (ending (let ((process (emulator-process emulator)))
                  (and process (tuatara.io:open-pidfd (sb-ext:process-pid process))))))
    (unwind-protect
         (tuatara.io:with-foreign-memory (buffer (+ *terminal-read-size* (length *leaving-the-other-screen*)))
           (loop for octet across *leaving-the-other-screen* for at from *terminal-read-size*
                 do (setf (sb-sys:sap-ref-8 buffer at) octet))
           (loop
             (when (emulator-closed emulator) (return))
             (when ending
               (let ((ready (loop for ready = (tuatara.io:wait-for-fds (list fd ending) nil)
                                  when (consp ready) return ready)))
                 (when (and (member ending ready) (not (member fd ready)))
                   (return))))
             (let ((got (loop (multiple-value-bind (got errno) (sb-unix:unix-read fd (sb-sys:sap+ buffer held)
                                                                                  (- *terminal-read-size* held))
                                ;; a signal (a program the sandbox ran ending) is no end
                                (unless (and (null got) (eql errno sb-unix:eintr)) (return got))))))
               (when (or (null got) (<= got 0)) (return))
               (sb-thread:with-mutex ((emulator-lock emulator))
                 (loop while (emulator-wanted emulator)
                       do (sb-thread:condition-wait (emulator-turn emulator) (emulator-lock emulator)))
                 (when (emulator-closed emulator) (return))
                 (setf held (write-to-library emulator buffer (+ held got) (sb-sys:sap+ buffer *terminal-read-size*)))
                 (when (emulator-placements emulator) (keep-placements-within-bounds emulator))
                 (sync-input-state emulator))
               ;; the program's session and group, known once it has written, for ending what it leaves
               (unless (shiftf looked t)
                 (emulator-program-group emulator))
               (setf (emulator-last-output emulator) (get-internal-real-time))
               (owe-compression emulator)
               (unless (emulator-changed emulator)
                 (setf (emulator-changed emulator) t)
                 (when (emulator-wake emulator)
                   (ignoring-errors-reported ("waking the editor") (funcall (emulator-wake emulator))))))))
      (when ending (tuatara.runtime:close-fd-quietly ending))
      (setf (emulator-closed emulator) t)
      (when (emulator-wake emulator)
        (ignoring-errors-reported ("waking the editor") (funcall (emulator-wake emulator)))))))

(defun write-program-input (emulator fd)
  "What EMULATOR's writer thread does: write what is sent to its outbox to the
program through FD, its pseudo-terminal, all of it, until :STOP comes or the
program's side is gone; the library's answers, sent as (:REPLY . OCTETS),
counted off its REPLIES as they are written."
  (loop
    (let* ((message (sb-concurrency:receive-message (emulator-outbox emulator)))
           (octets (if (consp message) (cdr message) message)))
      (when (eq message :stop) (return))
      (handler-case (tuatara.io:write-octets fd octets :path "a terminal")
        (tuatara.io:file-system-error () (return)))
      (when (consp message)
        (sb-ext:atomic-decf (emulator-replies emulator) (length octets))))))

(defun emulator-input (emulator octets)
  "Send OCTETS (or a string, as UTF-8) to EMULATOR's program, as typed; the
editor never waits for the program to read them."
  (unless (emulator-closed emulator)
    (sb-concurrency:send-message (emulator-outbox emulator)
                                 (if (stringp octets) (tuatara.text:string-octets octets) (copy-seq octets)))))

(defmacro with-emulator-turn ((emulator &key (wait t)) &body body)
  "Run BODY holding EMULATOR's library state, the reader stepping aside. With
WAIT false, only when the library is free at once (the reader may hold it a
while, a picture being drawn): else BODY is not run and the value is :BUSY."
  (let ((e (gensym "EMULATOR")) (run (gensym "BODY")))
    `(let ((,e ,emulator))
       (flet ((,run () ,@body))
         (if (not ,wait)
             ;; WANTED left alone: set and cleared without the lock, the reader could miss its wake
             (if (sb-thread:grab-mutex (emulator-lock ,e) :waitp nil)
                 (unwind-protect (,run) (sb-thread:release-mutex (emulator-lock ,e)))
                 :busy)
             (progn
               (setf (emulator-wanted ,e) t)
               (unwind-protect
                    (sb-thread:with-mutex ((emulator-lock ,e))
                      (unwind-protect (,run)
                        (setf (emulator-wanted ,e) nil)
                        (sb-thread:condition-broadcast (emulator-turn ,e))))
                 (setf (emulator-wanted ,e) nil))))))))

(defmacro with-emulator-input ((emulator) &body body)
  "Run BODY holding EMULATOR's encoders and their events (its INPUT-LOCK),
while it has them; NIL when it has ended. Never waits for the library, which
the reader may hold a while (a picture being drawn): the encoders hold what
the program last asked (SYNC-INPUT-STATE)."
  (let ((e (gensym "EMULATOR")))
    `(let ((,e ,emulator))
       (sb-thread:with-mutex ((emulator-input-lock ,e))
         (when (emulator-terminal ,e) ,@body)))))

(defun emulator-mode-p (emulator mode)
  "True when EMULATOR's program has MODE on, a mode as the terminal library
numbers it (:mode-bracketed-paste of its layout, say). To be called holding
the library (WITH-EMULATOR-TURN)."
  (tuatara.io:with-foreign-memory (sap (vt :mode-config-size) :zero t)
    (setf (sb-sys:sap-ref-16 sap (vt :mode-config-mode)) mode)
    (and (eql (vt :success)
              (%ghostty-terminal-get (emulator-terminal emulator) (vt :data-mode) sap))
         (/= 0 (sb-sys:sap-ref-8 sap (vt :mode-config-value))))))

(defun sync-input-state (emulator)
  "Have EMULATOR's encoders follow what its program asks of keys and the mouse
now (its cursor keys' mode, the kitty keyboard protocol, its mouse tracking and
the rest). Keep in its BRACKETED-PASTE-P whether it asks for pastes marked,
in its ALTERNATE-SCREEN-P whether the alternate screen is shown, and in its
SCROLLS-BY-KEYS-P whether the wheel is to send it the up and down keys. The
latter is so for a full-screen program (on the alternate screen) that does not
track the mouse, while it leaves alternate scrolling on (mode 1007), such as
the pager less. To be called holding the library, once its output has been
given to it, so that typing never waits for the library."
  (let ((terminal (emulator-terminal emulator)))
    (sb-thread:with-mutex ((emulator-input-lock emulator))
      (%ghostty-key-encoder-set-from-terminal (emulator-encoder emulator) terminal)
      (%ghostty-mouse-encoder-set-from-terminal (emulator-mouse-encoder emulator) terminal))
    (setf (emulator-bracketed-paste-p emulator) (emulator-mode-p emulator (vt :mode-bracketed-paste))
          (emulator-alternate-screen-p emulator) (eql (library-size terminal (vt :data-active-screen))
                                                      (vt :screen-alternate))
          (emulator-scrolls-by-keys-p emulator) (and (emulator-alternate-screen-p emulator)
                                                     (emulator-mode-p emulator (vt :mode-alternate-scroll))))))

(defun library-mods (ctrl meta shift)
  "The terminal library's bits for the keys held with a key or the mouse:
CTRL, META (Alt) and SHIFT, each true when held."
  (logior (if ctrl (vt :mods-ctrl) 0) (if meta (vt :mods-alt) 0) (if shift (vt :mods-shift) 0)))

(defun send-encoded (emulator size encode)
  "Send EMULATOR's program what ENCODE makes: ENCODE, a function of a place
for SIZE octets and a place for how many of them it wrote, returns the
library's result. True when it made any octets."
  (let ((octets (tuatara.io:with-foreign-memory (out size)
                  (sb-alien:with-alien ((length (sb-alien:unsigned 64) 0))
                    (and (eql (vt :success) (funcall encode out (alien-address length)))
                         (plusp length)
                         (tuatara.io:sap-octets out (min length size)))))))
    (when octets
      (emulator-input emulator octets)
      t)))

(defun physical-key (key)
  "The terminal library's physical key for KEY (a Tuatara key), by its base: a
letter, digit or punctuation of a US keyboard, or a named key; 0 (none) for
another character, which then goes by its text alone."
  (let ((base (tuatara.frontend:key-base key)))
    (gethash (if (characterp base) (char-downcase base) base) *physical-keys* 0)))

(defun emulator-key (emulator key)
  "Send EMULATOR's program KEY, a Tuatara key, as the program asks keys to come
now (its cursor keys' mode, the kitty keyboard protocol and the rest, as of
its last output), never waiting for the library. Returns true when the key
means something to a terminal."
  (let* ((base (tuatara.frontend:key-base key))
         (text (cond ((and (characterp base) (not (tuatara.frontend:key-ctrl key))) (string base))
                     ((eq base :enter) (string #\Return))
                     ((eq base :tab) (string #\Tab))))
         (physical (physical-key key)))
    (when (or text (plusp physical))
      (with-emulator-input (emulator)
        (let ((event (emulator-event emulator))
              (utf8 (and text (sb-ext:string-to-octets text :external-format :utf-8 :null-terminate t))))
          (%ghostty-key-event-set-action event (vt :key-press))
          (%ghostty-key-event-set-key event physical)
          (%ghostty-key-event-set-mods event (library-mods (tuatara.frontend:key-ctrl key)
                                                           (tuatara.frontend:key-meta key)
                                                           (or (tuatara.frontend:key-shift key)
                                                               (and (characterp base) (upper-case-p base)))))
          (%ghostty-key-event-set-unshifted-codepoint event (if (characterp base) (char-code (char-downcase base)) 0))
          (sb-sys:with-pinned-objects (utf8)
            (%tuatara-terminal-key-text event (if utf8 (sb-sys:vector-sap utf8) (tuatara.runtime:null-pointer))
                                        (if utf8 (1- (length utf8)) 0))
            (send-encoded emulator 128
                          (lambda (out length)
                            (%ghostty-key-encoder-encode (emulator-encoder emulator) event out 128 length)))))))))

(defun paste-safe-text (text)
  "TEXT with its control characters taken out but for tabs and line ends: the
C0 controls (Escape among them), DEL and the C1 controls, so that pasted text
cannot work the terminal nor end a marked paste early."
  (remove-if (lambda (c)
               (let ((code (char-code c)))
                 (and (or (< code 32) (<= 127 code 159))
                      (not (member c '(#\Tab #\Newline #\Return))))))
             text))

(defun emulator-paste (emulator text)
  "Paste TEXT into EMULATOR's program as terminals paste: marked as pasted when
the program asks for that (EMULATOR-BRACKETED-PASTE-P, so that a shell runs
none of its lines until you press RET), its control characters taken out
\(PASTE-SAFE-TEXT), its line ends carriage returns when not marked. The
editor never waits for the program to read it, nor for the library. Returns
true when it was marked."
  (let* ((data (tuatara.text:string-octets (paste-safe-text text)))
         (room (+ (length data) 64))
         (out (make-array room :element-type '(unsigned-byte 8)))
         (bracketed (emulator-bracketed-paste-p emulator)))
    (sb-alien:with-alien ((written (sb-alien:unsigned 64) 0))
      (sb-sys:with-pinned-objects (data out)
        (unless (eql (vt :success)
                     (%ghostty-paste-encode (sb-sys:vector-sap data) (length data) bracketed (sb-sys:vector-sap out)
                                            room (alien-address written)))
          (refuse "The terminal library could not make the paste")))
      (emulator-input emulator (subseq out 0 written)))
    bracketed))

(defun emulator-mouse (emulator action button column row &key ctrl meta shift pressed)
  "Tell EMULATOR's program what the mouse did at cell COLUMN, ROW of its screen
\(from 0), when it has asked to hear of the mouse, never waiting for the
library. ACTION is :press, :release or :motion; BUTTON :left,
:middle, :wheel-up, :wheel-down or NIL; CTRL, META and SHIFT the keys held; PRESSED
true while a button is held. True when the program was told; NIL when it
does not track the mouse."
  (with-emulator-input (emulator)
    (send-encoded emulator 64
                  (lambda (out length)
                    ;; the library's arithmetic on positions, done as C does it
                    (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
                      (%tuatara-terminal-mouse (emulator-mouse-encoder emulator) (emulator-mouse-event emulator)
                                               (vt (ecase action
                                                     (:press :mouse-press)
                                                     (:release :mouse-release)
                                                     (:motion :mouse-motion)))
                                               (if button
                                                   (vt (ecase button
                                                         (:left :mouse-left)
                                                         (:middle :mouse-middle)
                                                         (:wheel-up :mouse-wheel-up)
                                                         (:wheel-down :mouse-wheel-down)))
                                                   0)
                                               (library-mods ctrl meta shift)
                                               column row (emulator-columns emulator) (emulator-rows emulator)
                                               (if pressed 1 0)
                                               out 64 length))))))

(defun emulator-link (emulator column row)
  "The address of the link (OSC 8, as ls --hyperlink and many programs write
them) on the cell at COLUMN, ROW of EMULATOR's screen as it shows; NIL when it
has none, and when the library could not be had at once (a picture being
drawn), the editor never waiting for it."
  (let ((link (with-emulator-turn (emulator :wait nil)
                (when (emulator-terminal emulator)
                  (sb-alien:with-alien ((length (sb-alien:unsigned 64) 0))
                    (flet ((link (out size)
                             (%tuatara-terminal-link (emulator-terminal emulator) 0 column row out size
                                                     (alien-address length))))
                      (let ((result (link (tuatara.runtime:null-pointer) 0)))
                        (when (and (member result (list (vt :success) (vt :out-of-space))) (plusp length))
                          (let ((octets (make-array length :element-type '(unsigned-byte 8))))
                            (when (eql (vt :success) (tuatara.io:with-octets-sap (sap octets)
                                                       (link sap (length octets))))
                              (tuatara.text:octets-string (subseq octets 0 (min length (length octets))))))))))))))
    (and (stringp link) link)))

(defun emulator-resize (emulator columns rows &optional (cell-width 0) (cell-height 0))
  "Make EMULATOR's screen COLUMNS by ROWS (cells of CELL-WIDTH by CELL-HEIGHT
pixels, when known), and tell its program. True when that changed it;
NIL, nothing done, when it is that size already; :BUSY, nothing done, when
the reader holds the library (a picture being drawn): never waited for, to be
tried again."
  (unless (and (= columns (emulator-columns emulator)) (= rows (emulator-rows emulator))
               (= cell-width (emulator-cell-width emulator)) (= cell-height (emulator-cell-height emulator)))
    (when (eq :busy (with-emulator-turn (emulator :wait nil)
                      (resize-library emulator columns rows cell-width cell-height)
                      t))
      (return-from emulator-resize :busy))
    (setf (emulator-columns emulator) columns (emulator-rows emulator) rows
          (emulator-cell-width emulator) cell-width (emulator-cell-height emulator) cell-height)
    (unless (emulator-closed emulator) (set-window-size (emulator-fd emulator) columns rows cell-width cell-height))
    t))

;;; A cell's look, as a number

(defconstant +colour-given+ #x2000000
  "The bit of a colour code set when it gives a colour at all: 0 is the
terminal's own colour.")

(defconstant +colour-palette+ #x1000000
  "The bit of a colour code set when its low octet is an index of the
256-colour palette; clear when its low three octets are red, green and blue.")

(defconstant +look-bg-shift+ 26
  "Where a look's ground colour starts among its bits, its text's colour the bits below.")

(defconstant +look-attributes-shift+ 52
  "Where a look's attributes start among its bits, each its bit by its place
in *LOOK-ATTRIBUTES*.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *look-attributes* '(:bold :italic :faint :inverse :invisible :strike :underline :link)
    "The attributes a cell's look may have, in the order of their bits."))

(defmacro look-bit (attribute)
  "The bit of a look standing for ATTRIBUTE, one of *LOOK-ATTRIBUTES*."
  (ash 1 (+ +look-attributes-shift+ (or (position attribute *look-attributes*)
                                        (refuse "~s is not an attribute of a look" attribute)))))

(declaim (inline rgb-code palette-code sap-rgb-code style-colour))
(defun rgb-code (red green blue)
  "The colour code of RED, GREEN and BLUE, each 0 to 255."
  (logior +colour-given+ (ash red 16) (ash green 8) blue))

(defun palette-code (index)
  "The colour code of INDEX of the 256-colour palette."
  (logior +colour-given+ +colour-palette+ (logand index #xff)))

(defun code-colour (code)
  "The colour CODE stands for: an index of the 256-colour palette, #rrggbb, or
NIL for the terminal's own."
  (cond ((zerop code) nil)
        ((logtest code +colour-palette+) (logand code #xff))
        (t (tuatara.display:colour-hex (list (ldb (byte 8 16) code) (ldb (byte 8 8) code) (ldb (byte 8 0) code))))))

(declaim (inline make-look))
(defun make-look (fg bg &optional (attributes 0))
  "A cell's look as a number: FG and BG colour codes, the text's and the
ground's (RGB-CODE, PALETTE-CODE, 0 for none), ATTRIBUTES their bits
\(LOOK-BIT); 0 is no look."
  (logior fg (ash bg +look-bg-shift+) attributes))

(defun look-list (look)
  "LOOK, a number (MAKE-LOOK), as a list (FG BG . ATTRIBUTES): FG and BG an
index of the palette, #rrggbb, or NIL for the terminal's own, ATTRIBUTES among
*LOOK-ATTRIBUTES*; NIL for no look."
  (unless (zerop look)
    (list* (code-colour (ldb (byte +look-bg-shift+ 0) look))
           (code-colour (ldb (byte +look-bg-shift+ +look-bg-shift+) look))
           (loop for attribute in *look-attributes*
                 for bit from +look-attributes-shift+
                 when (logbitp bit look) collect attribute))))

(defun sap-rgb-code (sap)
  "The colour code of three octets at SAP, red, green and blue."
  (rgb-code (sb-sys:sap-ref-8 sap 0) (sb-sys:sap-ref-8 sap 1) (sb-sys:sap-ref-8 sap 2)))

(defun style-colour (style offset)
  "The colour code of the style at STYLE whose colour starts at OFFSET: of an
index of the 256-colour palette (the terminal's own, as the frontend shows it),
of red, green and blue, or 0 for none."
  (let ((tag (sb-sys:sap-ref-8 style (+ offset (vt :color-tag))))
        (value (sb-sys:sap+ style (+ offset (vt :color-value)))))
    (cond ((= tag (vt :color-palette)) (palette-code (sb-sys:sap-ref-8 value 0)))
          ((= tag (vt :color-rgb)) (sap-rgb-code value))
          (t 0))))

(declaim (inline cells-get cell-look))
(defun cells-get (cells what place)
  "Have the terminal library put in PLACE what WHAT (a :cell- value of its
layout) is of the cell CELLS, its iterator over a row's cells, stands at;
true when it did."
  (eql (vt :success) (%ghostty-render-state-row-cells-get cells what place)))

(defun cell-look (cells style colour)
  "The look of the cell CELLS stands at, as a number (MAKE-LOOK, LOOK-LIST):
its colours and its attributes among :bold :italic :faint :inverse :invisible
:strike and :underline (EMULATOR-FRAME adds :link for a cell with a link); 0
for a cell of no look. STYLE and COLOUR are places for the library to fill."
  (let ((fg 0) (bg 0) (attributes 0))
    (setf (sb-sys:sap-ref-8 colour 0) 0)
    (when (and (cells-get cells (vt :cell-has-styling) colour) (/= 0 (sb-sys:sap-ref-8 colour 0)))
      (when (cells-get cells (vt :cell-style) style)
        (setf fg (style-colour style (vt :style-fg))
              bg (style-colour style (vt :style-bg)))
        (let ((flags (sb-sys:sap-ref-16 style (vt :style-flags))))
          (macrolet ((on (flag attribute)
                       `(when (logtest flags (vt ,flag)) (setf attributes (logior attributes (look-bit ,attribute))))))
            (on :style-flag-bold :bold)
            (on :style-flag-italic :italic)
            (on :style-flag-faint :faint)
            (on :style-flag-inverse :inverse)
            (on :style-flag-invisible :invisible)
            (on :style-flag-strikethrough :strike))
          (when (logtest flags (vt :style-underline-mask))
            (setf attributes (logior attributes (look-bit :underline)))))))
    ;; a ground given to the cell itself, as erasing with a colour leaves it
    (when (and (zerop bg) (cells-get cells (vt :cell-bg-color) colour))
      (setf bg (sap-rgb-code colour)))
    (make-look fg bg attributes)))

(defconstant +cell-codes-room+ 128
  "The most code points of one cell the frame reads: a character and the marks
on it. The library keeps fewer than this for a cell.")

(defconstant +cell-codes-shown+ 32
  "The most code points of one cell shown: a character and its first marks.")

(defun row-has-links-p (iterator scratch)
  "True when the row ITERATOR stands at has links (OSC 8), so that its cells
are asked of theirs; SCRATCH is room for the library's answers."
  (setf (sb-sys:sap-ref-64 scratch 0) 0 (sb-sys:sap-ref-8 scratch 8) 0)
  (and (eql (vt :success)
            (%ghostty-render-state-row-get iterator (vt :row-raw) scratch))
       (eql (vt :success)
            (%ghostty-row-get (sb-sys:sap-ref-64 scratch 0) (vt :raw-row-link) (sb-sys:sap+ scratch 8)))
       (/= 0 (sb-sys:sap-ref-8 scratch 8))))

(defun raw-cell-get (cells scratch what)
  "What WHAT (a :raw- value of the layout) is of the cell CELLS stands at, read
from the library's raw cell, a number; SCRATCH is room for the answers."
  (setf (sb-sys:sap-ref-64 scratch 0) 0 (sb-sys:sap-ref-32 scratch 8) 0)
  (cells-get cells (vt :cell-raw) scratch)
  (%ghostty-cell-get (sb-sys:sap-ref-64 scratch 0) what (sb-sys:sap+ scratch 8))
  (sb-sys:sap-ref-32 scratch 8))

(defun cell-spacer-p (cells scratch)
  "True when the cell CELLS stands at is the second of a wide character (or
the room left for one at a line's end), drawn by the first."
  (let ((wide (raw-cell-get cells scratch (vt :raw-wide))))
    (or (= wide (vt :wide-spacer-tail)) (= wide (vt :wide-spacer-head)))))

(defun cell-has-link-p (cells scratch)
  "True when the cell CELLS stands at is part of a link (OSC 8)."
  (/= 0 (logand #xff (raw-cell-get cells scratch (vt :raw-has-link)))))

(defun write-cell-text (cells codes count text)
  "Write to TEXT, a string output stream, the character the cell CELLS stands
at shows, COUNT its code points, CODES room for +CELL-CODES-ROOM+ of them and
the library's description of that room. Three values: how many characters
were written, whether the cell is one of a picture in text (a placeholder),
and then the code points after its first."
  (cond ((zerop count) (write-char #\Space text) 1)
        ;; more marks on one character than room for them (text made to garble screens): one
        ;; stand-in, never more than the room written
        ((> count +cell-codes-room+) (write-char (code-char #xfffd) text) 1)
        (t
         (let ((buffer (sb-sys:sap+ codes (* 4 +cell-codes-room+))))
           (setf (sb-sys:sap-ref-sap buffer 0) codes
                 (sb-sys:sap-ref-64 buffer 8) +cell-codes-room+
                 (sb-sys:sap-ref-64 buffer 16) 0)
           (cells-get cells (vt :cell-graphemes-buf) buffer))
         (if (= (sb-sys:sap-ref-32 codes 0) tuatara.frontend:+kitty-placeholder+)
             ;; a cell of a picture in text: a space, the picture drawn over it
             (progn (write-char #\Space text)
                    (values 1 t (loop for i from 1 below (min count 4) collect (sb-sys:sap-ref-32 codes (* 4 i)))))
             (let ((shown (min count +cell-codes-shown+)))
               (dotimes (i shown)
                 (let ((code (sb-sys:sap-ref-32 codes (* 4 i))))
                   (write-char (if (< code char-code-limit) (code-char code) (code-char #xfffd)) text)))
               shown)))))

(defun read-frame-row (emulator row scratch codes text)
  "Read the row of EMULATOR's screen its iterator stands at, ROW its number
from 0: its text, a wide character once, and its looks, as EMULATOR-FRAME
gives them, as two values, its pictures in text kept in EMULATOR's
PLACEHOLDERS. SCRATCH, CODES and TEXT are room for the reading."
  (let* ((iterator (emulator-iterator emulator))
         (cells (emulator-cells emulator))
         (style (sb-sys:sap+ scratch 16))
         (colour (sb-sys:sap+ scratch (+ 16 (vt :style-size))))
         (links (row-has-links-p iterator scratch))
         (looks '()) (column 0) (look 0) (from 0) (placeholders '()) (cell -1))
    (setf (sb-sys:sap-ref-sap scratch 0) cells)
    (%ghostty-render-state-row-get iterator (vt :row-cells) scratch)
    (loop while (%ghostty-render-state-row-cells-next cells)
          do (incf cell)
          (setf (sb-sys:sap-ref-32 scratch 0) 0)
          (cells-get cells (vt :cell-graphemes-len) scratch)
          (let ((count (sb-sys:sap-ref-32 scratch 0)))
            (unless (and (zerop count) (cell-spacer-p cells scratch))
              (multiple-value-bind (shown placeholder marks) (write-cell-text cells codes count text)
                (let ((now (cell-look cells style colour)))
                  (when (and links (cell-has-link-p cells scratch))
                    (setf now (logior now (look-bit :link))))
                  (when placeholder
                    (push (list cell (ldb (byte +look-bg-shift+ 0) now) marks) placeholders))
                  (unless (= now look)
                    (when (/= look 0) (push (list from column look) looks))
                    (setf look now from column))
                  (incf column shown))))))
    (when (/= look 0) (push (list from column look) looks))
    (let ((kept (emulator-placeholders emulator)))
      (when (and kept (< -1 row (length kept)))
        (setf (aref kept row) (row-placeholders (nreverse placeholders)))))
    (values (get-output-stream-string text) (nreverse looks))))

(defun emulator-frame (emulator function &key all (wait t))
  "Take what changed on EMULATOR's screen since the last frame, or with ALL the
whole screen (when it is first shown, say). Call FUNCTION with each changed
row's number from 0, its text (a wide character once, as the editor shows it,
two columns wide) and its looks. The looks are a list of (START END LOOK) by
characters, LOOK as CELL-LOOK gives it, cells of no look left out. Returns the
cursor as four values: its column and row (NIL for both when it is off the
screen), whether it is shown, and its shape (:bar :block :underline or :hollow).
A fifth value is the pictures on the screen (FRAME-PICTURES) when they are kept.
Holds the library a moment, the reader stepping aside meanwhile. With WAIT
false, it does so only when the library is free at once, else nothing is taken
and the value is :BUSY."
  (with-emulator-turn (emulator :wait wait)
    (setf (emulator-changed emulator) nil)
    (unless (and (emulator-placeholders emulator)
                 (= (length (emulator-placeholders emulator)) (emulator-rows emulator)))
      (setf (emulator-placeholders emulator) (make-array (emulator-rows emulator) :initial-element '())
            all t))
    (let ((rs (emulator-render-state emulator))
          (iterator (emulator-iterator emulator)))
      ;; room for the library's answers: a pointer and a flag, a cell's style, then its colour
      (tuatara.io:with-foreign-memory (scratch (+ 64 (vt :style-size) 64))
        (tuatara.io:with-foreign-memory (codes (+ (* 4 +cell-codes-room+) 24))
          (%ghostty-render-state-update rs (emulator-terminal emulator))
          (setf (sb-sys:sap-ref-sap scratch 0) iterator)
          (%ghostty-render-state-get rs (vt :rs-row-iterator) scratch)
          (sb-alien:with-alien ((y (sb-alien:unsigned 16) 0))
            (loop with text = (make-string-output-stream)
                  for row from 0
                  while (if all
                            (%ghostty-render-state-row-iterator-next iterator)
                            (%ghostty-render-state-row-iterator-next-dirty iterator (alien-address y)))
                  do (let ((at (if all row y)))
                       (multiple-value-bind (string looks) (read-frame-row emulator at scratch codes text)
                         (funcall function at string looks)))))
          (%ghostty-render-state-clean rs)
          (multiple-value-bind (x y visible shape) (render-cursor emulator)
            (values x y visible shape (and (emulator-placements emulator) (frame-pictures emulator)))))))))

(defun render-cursor (emulator)
  "Where the cursor of EMULATOR's screen is, as its render state was last
updated: its column and row (NIL for both when it is off the screen),
whether it is shown, and its shape (:bar :block :underline or :hollow), as
four values. To be called holding the library."
  (tuatara.io:with-foreign-memory (cursor (vt :cursor-size) :zero t)
    (setf (sb-sys:sap-ref-64 cursor 0) (vt :cursor-size))
    (%ghostty-render-state-get (emulator-render-state emulator) (vt :rs-cursor) cursor)
    (let ((on (/= 0 (sb-sys:sap-ref-8 cursor (vt :cursor-has-value)))))
      (values (and on (sb-sys:sap-ref-16 cursor (vt :cursor-x)))
              (and on (sb-sys:sap-ref-16 cursor (vt :cursor-y)))
              (/= 0 (sb-sys:sap-ref-8 cursor (vt :cursor-visible)))
              (let ((shape (sb-sys:signed-sap-ref-32 cursor (vt :cursor-style))))
                (cond ((= shape (vt :cursor-bar)) :bar) ((= shape (vt :cursor-underline)) :underline)
                      ((= shape (vt :cursor-hollow)) :hollow) (t :block)))))))

(defun emulator-text (emulator &key styled)
  "The whole of EMULATOR's screen as text, its scrollback first, a line a row,
the spaces at their ends left out; with STYLED its colours and looks as the
escape sequences that make them (ANSI-PIECES reads them). Three values: the
text, how many rows of it are scrollback, and the row of the screen the
cursor is on. Holds the library while it is made, the reader stepping aside,
so to be called away from the editor's thread for a long scrollback."
  (with-emulator-turn (emulator)
    (let ((terminal (emulator-terminal emulator)))
      (sb-alien:with-alien ((out sb-sys:system-area-pointer (tuatara.runtime:null-pointer))
                            (length (sb-alien:unsigned 64) 0))
        (unless (eql (vt :success)
                     (%tuatara-terminal-text terminal (if styled 1 0) (alien-address out) (alien-address length)))
          (refuse "The terminal's text could not be made"))
        (let ((octets (if (zerop length)
                          (make-array 0 :element-type '(unsigned-byte 8))
                          (prog1 (tuatara.io:sap-octets out length)
                            (%tuatara-terminal-text-free out length)))))
          (%ghostty-render-state-update (emulator-render-state emulator) terminal)
          (setf (emulator-last-read emulator) (get-internal-real-time))
          (owe-compression emulator)
          (values (tuatara.text:octets-string octets)
                  (or (library-size terminal (vt :data-scrollback-rows)) 0)
                  (nth-value 1 (render-cursor emulator))))))))

(defun emulator-title (emulator)
  "The title EMULATOR's program gave its terminal (as a shell names its
window, with OSC 0 or 2), or NIL when it gave none; :BUSY when the library
could not be had at once."
  (with-emulator-turn (emulator :wait nil)
    (when (emulator-terminal emulator)
      (tuatara.io:with-foreign-memory (sap (vt :string-size) :zero t)
        (when (eql (vt :success)
                   (%ghostty-terminal-get (emulator-terminal emulator) (vt :data-title) sap))
          (let ((n (sb-sys:sap-ref-64 sap (vt :string-length))))
            (when (plusp n)
              (tuatara.text:octets-string
               (tuatara.io:sap-octets (sb-sys:sap-ref-sap sap (vt :string-pointer)) n)))))))))

(defun emulator-directory (emulator)
  "The directory EMULATOR's program (your shell) is in now, ending in /, or NIL
when it cannot be told or is there no more: what the system says of the
program's own process, so that it follows cd whatever the shell is and
however it is set up, its name taken as it is, whatever its encoding."
  (let ((process (emulator-process emulator)))
    (when (and process (not (emulator-closed emulator)))
      (let ((directory (ignoring-errors-reported ("finding the directory of the terminal's program")
                         (tuatara.io:proc-link-path (format nil "/proc/~d/cwd" (emulator-program-group emulator))))))
        ;; the directory itself is never looked at: it may be on a mount that does not answer
        (and directory (tuatara.io:slash-ended directory))))))

;;; Pictures programs send (kitty's graphics protocol)

(define-setting tuatara-user:*terminal-picture-memory* (* 64 1024 1024)
  "The most octets of pictures a terminal keeps for the programs in it that
draw them.
- a size: a whole number of octets, or words such as \"128M\"; 64 MB as standard.
- 0: none; programs then draw with text."
  :values (octets 0 *))

(defparameter *terminal-picture-largest* 4096
  "The most pixels across or down a PNG picture a terminal's program sends is
drawn with, in the sandbox.")

(defvar *png-decoder-set* nil
  "True once the terminal library draws PNG pictures with DECODE-TERMINAL-PNG.")

(sb-alien:define-alien-callable tuatara-terminal-decode-png (sb-alien:unsigned 8)
  ((userdata sb-sys:system-area-pointer) (allocator sb-sys:system-area-pointer)
   (data sb-sys:system-area-pointer) (size (sb-alien:unsigned 64)) (out sb-sys:system-area-pointer))
  userdata                              ; not used: a callable's body takes no declarations
  (if (decode-terminal-png allocator data size out) 1 0))

(defparameter *terminal-png-decodes-per-second* 4
  "How many PNG pictures a second the terminals' programs may have drawn, more
at once up to as many as this in a second's worth. The rest are dropped.")

(defvar *png-allowance* (list *terminal-png-decodes-per-second* nil nil)
  "What the PNG pictures a program sends may still cost, as a list: the
decodes left, when that was counted (NIL before the first picture), and
whether the dropping was logged.")

(defvar *png-allowance-lock* (sb-thread:make-mutex :name "png allowance")
  "Guards *PNG-ALLOWANCE*, which the readers of every terminal draw on.")

;; a program sending thousands cannot keep the reader waiting on the sandbox for minutes
(defun png-decode-allowed-p ()
  "True when one more PNG picture may be drawn now: the programs of terminals
share *TERMINAL-PNG-DECODES-PER-SECOND*. The first picture dropped in a run is
logged."
  (sb-thread:with-mutex (*png-allowance-lock*)
    (destructuring-bind (left counted logged) *png-allowance*
      (let* ((now (get-internal-real-time))
             (earned (* *terminal-png-decodes-per-second*
                        (/ (max 0 (- now (or counted now))) internal-time-units-per-second)))
             (left (min *terminal-png-decodes-per-second* (+ left earned))))
        (cond ((>= left 1)
               (setf *png-allowance* (list (1- left) now nil))
               t)
              (t (setf *png-allowance* (list left now t))
                 (unless logged
                   (log-message "A terminal's program sends pictures faster than they are drawn: some are dropped"))
                 nil))))))

(defun decode-terminal-png (allocator data size out)
  "Turn the PNG picture of SIZE octets at DATA, which a terminal's program sent,
into the pixels the library keeps (red, green, blue and alpha), in memory
from ALLOCATOR, described at OUT (a GhosttySysImage): drawn by the program
the sandbox shuts in (DECODE-PICTURE), as every picture from outside is, and
only while the programs send no more than *TERMINAL-PNG-DECODES-PER-SECOND*
a second. True when it was drawn."
  (ignoring-errors-reported ("drawing a picture the terminal's program sent")
    (let ((image (and (png-decode-allowed-p)
                      (decode-picture (tuatara.io:sap-octets data size)
                                      :png *terminal-picture-largest* *terminal-picture-largest*))))
      (when image
        (let* ((width (tuatara.frontend:image-width image)) (height (tuatara.frontend:image-height image))
               (channels (tuatara.frontend:image-channels image))
               (pixels (coerce (tuatara.frontend:image-pixels image) 'tuatara.text:octets))
               (length (* width height 4))
               (buffer (%ghostty-alloc allocator length)))
          (declare (type fixnum width height channels) (type tuatara.text:octets pixels))
          (unless (tuatara.runtime:null-pointer-p buffer)
            (dotimes (i (* width height))
              (declare (type fixnum i))
              (dotimes (c 3) (setf (sb-sys:sap-ref-8 buffer (+ (* 4 i) c)) (aref pixels (+ (* channels i) c))))
              (setf (sb-sys:sap-ref-8 buffer (+ (* 4 i) 3)) (if (= channels 4) (aref pixels (+ (* channels i) 3)) 255)))
            (setf (sb-sys:sap-ref-32 out (vt :sys-image-width)) width
                  (sb-sys:sap-ref-32 out (vt :sys-image-height)) height
                  (sb-sys:sap-ref-sap out (vt :sys-image-data)) buffer
                  (sb-sys:sap-ref-64 out (vt :sys-image-length)) length)
            t))))))

;; text shown (a file read with cat) cannot make the terminal read other files
(defun allow-pictures (emulator)
  "Have EMULATOR keep the pictures its program sends, *TERMINAL-PICTURE-MEMORY*
octets at most, sent in the escape sequences alone: never read from a file or
shared memory the program names."
  (let ((terminal (emulator-terminal emulator)))
    (unless *png-decoder-set*
      (%ghostty-sys-set (vt :sys-decode-png)
                        (sb-alien:alien-sap (sb-alien:alien-callable-function 'tuatara-terminal-decode-png)))
      (setf *png-decoder-set* t))
    (setf (emulator-picture-memory emulator) tuatara-user:*terminal-picture-memory*)
    (set-size-option terminal (vt :opt-kitty-storage-limit) (emulator-picture-memory emulator))
    (sb-alien:with-alien ((off (sb-alien:unsigned 8) 0))
      (dolist (option (list (vt :opt-kitty-medium-file) (vt :opt-kitty-medium-shared-mem)))
        (%ghostty-terminal-set terminal option (alien-address off))))
    (%ghostty-terminal-set terminal (vt :opt-kitty-medium-temp-file) (tuatara.runtime:null-pointer))
    (when (plusp (emulator-picture-memory emulator))
      (setf (emulator-placements emulator) (vt-new #'%ghostty-kitty-graphics-placement-iterator-new)))))

(defparameter *terminal-placement-limit* 1024
  "The most places a terminal's program may show its pictures at; past it
the terminal drops every picture the program sent
\(KEEP-PLACEMENTS-WITHIN-BOUNDS), and the program may send more.")

(defun keep-placements-within-bounds (emulator)
  "Drop every picture EMULATOR's program sent when it has placed them more
than *TERMINAL-PLACEMENT-LIMIT* times, counted only when its pictures
changed since they were last counted: the library's room for pictures is
made none, which deletes them and their places, then what it was, and the
debug log says so the first time. To be called holding the library,
pictures on."
  (sb-alien:with-alien ((graphics sb-sys:system-area-pointer (tuatara.runtime:null-pointer))
                        (generation (sb-alien:unsigned 64) 0)
                        (iterator sb-sys:system-area-pointer (emulator-placements emulator)))
    (let ((terminal (emulator-terminal emulator)))
      (flet ((graphics-get (what place)
               (eql (vt :success)
                    (%ghostty-kitty-graphics-get graphics what place))))
        (when (and (eql (vt :success)
                        (%ghostty-terminal-get terminal (vt :data-kitty-graphics) (alien-address graphics)))
                   (not (tuatara.runtime:null-pointer-p graphics))
                   (graphics-get (vt :graphics-generation) (alien-address generation))
                   (/= generation (emulator-graphics-generation emulator)))
          (setf (emulator-graphics-generation emulator) generation)
          (when (and (graphics-get (vt :graphics-placement-iterator) (alien-address iterator))
                     (loop for placements from 0
                           while (%ghostty-kitty-graphics-placement-next iterator)
                           thereis (>= placements *terminal-placement-limit*)))
            (set-size-option terminal (vt :opt-kitty-storage-limit) 0)
            (set-size-option terminal (vt :opt-kitty-storage-limit) (emulator-picture-memory emulator))
            (unless (shiftf (emulator-pictures-dropped emulator) t)
              (tuatara.runtime:queue-debug-report
               :terminal (format nil "terminal ~d: pictures dropped, placed more than ~:d times"
                                 (emulator-id emulator) *terminal-placement-limit*)))))))))

(defun image-value (image-handle what &optional (bits 32))
  "What WHAT (an :image- value of the library's layout) is of the picture the
library keeps as IMAGE-HANDLE, a number of BITS bits (32 or 64), or the address
of its pixels (the first 64 bits of a string the library gives); NIL when it
gives none. To be called holding the library."
  (sb-alien:with-alien ((place (array (sb-alien:unsigned 64) 2)))
    (setf (sb-alien:deref place 0) 0 (sb-alien:deref place 1) 0)
    (and (eql (vt :success)
              (%ghostty-kitty-graphics-image-get image-handle what (sb-alien:alien-sap place)))
         (let ((value (sb-alien:deref place 0)))
           (if (= bits 32) (ldb (byte 32 0) value) value)))))

(defun terminal-picture-most-pixels ()
  "The most pixels a picture a terminal's program sends may have to be shown:
as many as a PNG picture it sends is drawn with at most
\(*TERMINAL-PICTURE-LARGEST* across and down). A larger one shows nothing."
  (* *terminal-picture-largest* *terminal-picture-largest*))

(defun library-picture (image-handle)
  "The picture the library keeps as IMAGE-HANDLE, a TUATARA.FRONTEND:IMAGE
copied from its pixels, or NIL while they are on their way or when it has
more pixels than are shown (TERMINAL-PICTURE-MOST-PIXELS); and its
generation, which changes when the picture does. To be called holding the
library."
  (let ((width (image-value image-handle (vt :image-width))) (height (image-value image-handle (vt :image-height)))
        (format (image-value image-handle (vt :image-format)))
        (generation (image-value image-handle (vt :image-generation) 64))
        (pointer (let ((address (image-value image-handle (vt :image-data-pointer) 64)))
                   (and address (sb-sys:int-sap address)))))
    (values (when (and pointer width height (plusp width) (plusp height)
                       (not (tuatara.runtime:null-pointer-p pointer))
                       (<= (* width height) (terminal-picture-most-pixels)))
              (let* ((in (cond ((= format (vt :image-format-rgb)) 3) ((= format (vt :image-format-rgba)) 4)
                               ((= format (vt :image-format-gray-alpha)) 2) (t 1)))
                     (out (if (evenp in) 4 3)))
                (tuatara.frontend:make-image
                 width height out
                 (if (= in out)
                     (tuatara.io:sap-octets pointer (* width height out))
                     ;; grey made red, green and blue alike
                     (let ((pixels (make-array (* width height out) :element-type '(unsigned-byte 8))))
                       (dotimes (i (* width height) pixels)
                         (let ((grey (sb-sys:sap-ref-8 pointer (* in i))))
                           (setf (aref pixels (* out i)) grey
                                 (aref pixels (+ (* out i) 1)) grey
                                 (aref pixels (+ (* out i) 2)) grey)
                           (when (= in 2)
                             (setf (aref pixels (+ (* out i) 3)) (sb-sys:sap-ref-8 pointer (1+ (* in i))))))))))))
            generation)))

(defun whole-picture (kept picture-id image-handle)
  "The picture PICTURE-ID, kept by the library as IMAGE-HANDLE, as a
TUATARA.FRONTEND:IMAGE, and its generation, as two values: from KEPT (an
emulator's PICTURES) while its generation is the same, so that each
generation is copied once; else copied anew (LIBRARY-PICTURE) and kept.
NIL when there is none to show. To be called holding the library."
  (let ((entry (gethash (list :whole picture-id) kept))
        (generation (image-value image-handle (vt :image-generation) 64)))
    (if (and entry (eql generation (cdr entry)))
        (values (car entry) generation)
        (multiple-value-bind (image generation) (library-picture image-handle)
          (if image
              (setf (gethash (list :whole picture-id) kept) (cons image generation))
              (remhash (list :whole picture-id) kept))
          (values image generation)))))

(defun picture-part (image x y width height)
  "The part of IMAGE WIDTH by HEIGHT pixels from X, Y, as a picture of its own;
IMAGE itself when that is all of it."
  (if (and (zerop x)
           (zerop y)
           (= width (tuatara.frontend:image-width image))
           (= height (tuatara.frontend:image-height image)))
      image
      (let* ((channels (tuatara.frontend:image-channels image))
             (from (coerce (tuatara.frontend:image-pixels image) 'tuatara.text:octets))
             (stride (* channels (tuatara.frontend:image-width image)))
             (pixels (make-array (* width height channels) :element-type '(unsigned-byte 8))))
        (declare (type tuatara.text:octets from pixels) (type fixnum channels stride))
        (dotimes (row height)
          (replace pixels from :start1 (* row width channels)
                   :start2 (+ (* (+ y row) stride) (* x channels))
                   :end2 (+ (* (+ y row) stride) (* (+ x width) channels))))
        (tuatara.frontend:make-image width height channels pixels))))

(defun placement-value (iterator place what)
  "What WHAT (a :placement- value of the layout) is of the picture's placement
ITERATOR stands at, a number, PLACE room for the library's answer."
  (setf (sb-sys:sap-ref-64 place 0) 0)
  (%ghostty-kitty-graphics-placement-get iterator what place)
  (sb-sys:sap-ref-32 place 0))

(defun placement-render-info (emulator iterator handle info)
  "Where the placement ITERATOR stands at, of the picture HANDLE, shows on
EMULATOR's screen, read into INFO, room for the library's render info: a
list (ROWS COLUMNS ROW COLUMN SX SY SW SH), its size in cells, its first cell
\(either may be off the screen), and the part of the picture it shows, in
pixels; NIL when it is not shown."
  (dotimes (i (vt :render-info-size)) (setf (sb-sys:sap-ref-8 info i) 0))
  (setf (sb-sys:sap-ref-64 info 0) (vt :render-info-size))
  (when (and (eql (vt :success)
                  (%ghostty-kitty-graphics-placement-render-info iterator handle (emulator-terminal emulator) info))
             (/= 0 (sb-sys:sap-ref-8 info (vt :render-info-visible))))
    (list (sb-sys:sap-ref-32 info (vt :render-info-rows)) (sb-sys:sap-ref-32 info (vt :render-info-columns))
          (sb-sys:signed-sap-ref-32 info (vt :render-info-row)) (sb-sys:signed-sap-ref-32 info (vt :render-info-column))
          (sb-sys:sap-ref-32 info (vt :render-info-source-x)) (sb-sys:sap-ref-32 info (vt :render-info-source-y))
          (sb-sys:sap-ref-32 info (vt :render-info-source-width))
          (sb-sys:sap-ref-32 info (vt :render-info-source-height)))))

(defun room-for-cut-p (emulator octets)
  "True when EMULATOR may show a cut of a picture of OCTETS more in this frame,
which it then counts: past the first, the cuts of a frame together take no
more than the pictures may (EMULATOR's PICTURE-MEMORY), however often one is
placed. The debug log says so the first time one is left out."
  (let ((taken (emulator-cut-octets emulator)))
    (if (or (zerop taken) (<= (+ taken octets) (emulator-picture-memory emulator)))
        (setf (emulator-cut-octets emulator) (+ taken octets))
        (unless (shiftf (emulator-cuts-left-out emulator) t)
          (tuatara.runtime:queue-debug-report
           :terminal (format nil "terminal ~d: parts of pictures not shown, past ~:d octets together"
                             (emulator-id emulator) (emulator-picture-memory emulator)))
          nil))))

(defun placed-picture (emulator kept used id handle render-info)
  "The picture ID (its HANDLE) placed as RENDER-INFO (PLACEMENT-RENDER-INFO)
says, cut to EMULATOR's screen: (IMAGE ROW COLUMN COLUMNS ROWS) as
FRAME-PICTURES gives it, the cut made once and kept in KEPT, noted in USED;
NIL when none of it shows, or when the cuts of this frame take all they may
\(ROOM-FOR-CUT-P)."
  (destructuring-bind (rows columns row column sx sy sw sh) render-info
    ;; rows and columns off the screen, cut off
    (let* ((above (max 0 (- row))) (left (max 0 (- column)))
           (below (max 0 (- (+ row rows) (emulator-rows emulator))))
           (right (max 0 (- (+ column columns) (emulator-columns emulator))))
           (shown-rows (- rows above below)) (shown-columns (- columns left right)))
      (when (and (plusp shown-rows) (plusp shown-columns) (plusp sw) (plusp sh))
        (multiple-value-bind (whole generation) (whole-picture kept id handle)
          (when whole
            (let* ((width (tuatara.frontend:image-width whole))
                   (height (tuatara.frontend:image-height whole))
                   (y (min (+ sy (floor (* above sh) rows)) (1- height)))
                   (x (min (+ sx (floor (* left sw) columns)) (1- width)))
                   (h (min (- height y) (max 1 (- (+ sy (floor (* (- rows below) sh) rows)) y))))
                   (w (min (- width x) (max 1 (- (+ sx (floor (* (- columns right) sw) columns)) x))))
                   ;; places showing the same pixels share one cut
                   (key (list :part id generation x y w h)))
              (setf (gethash (list :whole id) used) t)
              (when (or (gethash key used)
                        ;; all of it is the picture itself, no cut
                        (and (= w width) (= h height))
                        (room-for-cut-p emulator (* w h (tuatara.frontend:image-channels whole))))
                (let ((part (or (car (gethash key kept)) (picture-part whole x y w h))))
                  (setf (gethash key kept) (list part)
                        (gethash key used) t)
                  (list part (+ row above) (+ column left) shown-columns shown-rows))))))))))

(defun placeholder-pictures (emulator kept used virtual)
  "The pictures in text on EMULATOR's screen: each area of cells standing for
one (kitty's Unicode placeholders), drawn at its cells' size, as
FRAME-PICTURES gives them. VIRTUAL is the placements for them, by the
picture's number, each (HANDLE COLUMNS ROWS); the pictures made are kept in
KEPT, noted in USED."
  (let ((shown '())
        (cw (emulator-cell-width emulator))
        (ch (emulator-cell-height emulator)))
    (dolist (area (placeholder-areas (emulator-placeholders emulator)
                                     (setf (emulator-placeholder-ends emulator)
                                           (emptied-table (emulator-placeholder-ends emulator)))))
      (destructuring-bind (id row column area-columns area-rows &rest more) area
        (declare (ignore more))
        (let ((placement (gethash id virtual)))
          (when placement
            (destructuring-bind (handle columns rows) placement
              (multiple-value-bind (whole generation) (whole-picture kept id handle)
                (when whole
                  (let* ((columns (if (plusp columns) columns (ceiling (tuatara.frontend:image-width whole) cw)))
                         (rows (if (plusp rows) rows (ceiling (tuatara.frontend:image-height whole) ch)))
                         ;; the area's own place first: keys alike in their first few parts hash alike
                         (key (list* row column id :text generation columns rows cw ch area))
                         (part (or (car (gethash key kept))
                                   (placeholder-picture whole area columns rows cw ch))))
                    (setf (gethash key kept) (list part)
                          (gethash key used) t
                          (gethash (list :whole id) used) t)
                    (push (list part row column area-columns area-rows) shown)))))))))
    (nreverse shown)))

(defun frame-pictures (emulator)
  "The pictures EMULATOR's program has placed on its screen, as the editor
shows them over its cells: each (IMAGE ROW COLUMN COLUMNS ROWS), ROW and
COLUMN of the screen from 0, the part of a picture partly off the screen
alone. Pictures are made once for each picture the program sends and kept
\(EMULATOR's PICTURES) while it shows them; the parts shown take no more
memory together than the pictures may (ROOM-FOR-CUT-P). To be called holding
the library."
  (let ((kept (emulator-pictures emulator))
        (used (setf (emulator-pictures-shown emulator) (emptied-table (emulator-pictures-shown emulator))))
        (shown '()) (virtual nil)
        (iterator (emulator-placements emulator)))
    (setf (emulator-cut-octets emulator) 0)
    (sb-alien:with-alien ((graphics sb-sys:system-area-pointer (tuatara.runtime:null-pointer))
                          (id (sb-alien:unsigned 32) 0))
      (tuatara.io:with-foreign-memory (info (vt :render-info-size))
        (when (and (eql (vt :success)
                        (%ghostty-terminal-get (emulator-terminal emulator) (vt :data-kitty-graphics)
                                               (alien-address graphics)))
                   (not (tuatara.runtime:null-pointer-p graphics))
                   (progn (setf (sb-sys:sap-ref-sap info 0) iterator)
                          (eql (vt :success)
                               (%ghostty-kitty-graphics-get graphics (vt :graphics-placement-iterator) info))))
          (loop while (%ghostty-kitty-graphics-placement-next iterator)
                do (setf id 0)
                (%ghostty-kitty-graphics-placement-get iterator (vt :placement-image-id) (alien-address id))
                (let ((handle (%ghostty-kitty-graphics-image graphics id)))
                  (unless (tuatara.runtime:null-pointer-p handle)
                    ;; a placement for pictures in text (kitty's Unicode placeholders): its cells, for them
                    (when (/= 0 (logand #xff (placement-value iterator info (vt :placement-virtual))))
                      (setf (gethash id (or virtual (setf virtual (make-hash-table))))
                            (list handle
                                  (placement-value iterator info (vt :placement-columns))
                                  (placement-value iterator info (vt :placement-rows)))))
                    (let* ((render-info (placement-render-info emulator iterator handle info))
                           (picture (and render-info (placed-picture emulator kept used id handle render-info))))
                      (when picture (push picture shown)))))))
        (when (and virtual (emulator-placeholders emulator)
                   (plusp (emulator-cell-width emulator)) (plusp (emulator-cell-height emulator)))
          (setf shown (append (reverse (placeholder-pictures emulator kept used virtual)) shown)))
        ;; let go of what no longer shows
        (loop for key being the hash-keys of kept
              unless (gethash key used) do (remhash key kept))
        (nreverse shown)))))

(defvar *kitty-mark-numbers*
  (let ((table (make-hash-table)))
    (loop for code across tuatara.frontend:*kitty-marks* for n from 0 do (setf (gethash code table) n))
    table)
  "The number each of kitty's marks (TUATARA.FRONTEND:*KITTY-MARKS*) stands for.")

(defun row-placeholders (cells)
  "The cells of a row standing for parts of pictures, as the frame found them,
each (COLUMN COLOUR MARKS): COLOUR the code of the cell's colour (STYLE-COLOUR),
MARKS the code points after U+10EEEE. As a list of (COLUMN PICTURE ROW
PART-COLUMN): PICTURE the picture's number (its colour, the third mark its
highest octet), ROW and PART-COLUMN the cell's of the picture, from its marks,
or, those left out, from the cell before it (its row, and the column after its
column)."
  (let ((out '()) (before nil))
    (dolist (cell cells (nreverse out))
      (destructuring-bind (column colour marks) cell
        (let* ((numbers (mapcar (lambda (code) (gethash code *kitty-mark-numbers*)) marks))
               (low (logand colour #xffffff))
               (id (logior low (ash (or (third numbers) 0) 24)))
               ;; the cell before, of the same picture, just left of it
               (follows (and before (= (first before) (1- column)) (= (second before) id)))
               (row (or (first numbers) (if follows (third before) 0)))
               (part-column (or (second numbers) (if (and follows (= row (third before))) (1+ (fourth before)) 0)))
               (this (list column id row part-column)))
          (push this out)
          (setf before this))))))

(defun emptied-table (table)
  "TABLE emptied for the next frame; when the last frame filled a quarter of
it at most, a new, smaller table of its kind instead."
  (let ((size (hash-table-size table)) (count (hash-table-count table)))
    (if (and (> size 256) (< (* 4 count) size))
        (make-hash-table :test (hash-table-test table) :size (max 64 (* 2 count)))
        (clrhash table))))

(defun placeholder-areas (rows &optional (ends (make-hash-table)))
  "Return the parts of pictures ROWS (EMULATOR's PLACEHOLDERS, a vector of
ROW-PLACEHOLDERS lists) stand for, each (PICTURE ROW COLUMN COLUMNS ROWS
PART-ROW PART-COLUMN). Each is the screen's cells from ROW and COLUMN, COLUMNS
by ROWS, showing that much of the picture from its cell PART-ROW, PART-COLUMN.
The cells of a row in a run, and the runs of the rows below that carry on from
it, make one area. ENDS, an empty EQL table, is used to join them. Takes time in
step with the cells."
  (let ((runs '()))
    ;; the runs of each row: cells one after another, of one picture and row, its columns in turn
    (loop for cells across rows
          for screen-row from 0
          do (let ((run nil))
               (dolist (cell cells)
                 (destructuring-bind (column id row part-column) cell
                   (if (and run (= column (+ (third run) (fourth run))) (= id (first run))
                            (= row (sixth run)) (= part-column (+ (seventh run) (fourth run))))
                       (incf (fourth run))
                       (progn (when run (push run runs))
                              (setf run (list id screen-row column 1 1 row part-column))))))
               (when run (push run runs))))
    ;; a run joined to the area above it when it carries on from it; each area kept in
    ;; ENDS by the row below its last and its column, the only place a run carrying it on
    ;; can be, as areas of one row never share a cell
    (let ((areas '()))
      (dolist (run (nreverse runs) (nreverse areas))
        (destructuring-bind (id screen-row column columns rows row part-column) run
          (declare (ignore rows))
          (let* ((place (+ (* screen-row 65536) column))
                 (above (gethash place ends))
                 (area (if (and above (= (first above) id) (= (fourth above) columns)
                                (= (+ (sixth above) (fifth above)) row) (= (seventh above) part-column))
                           (progn (incf (fifth above)) above)
                           (car (push run areas)))))
            (setf (gethash (+ place 65536) ends) area)))))))

(defun placeholder-picture (whole area columns rows cell-width cell-height)
  "The part of the picture WHOLE that AREA (PLACEHOLDER-AREAS') shows, drawn
at the size of its cells (CELL-WIDTH by CELL-HEIGHT pixels each): WHOLE fit
into COLUMNS by ROWS cells, its proportions kept and centred, what of its
cells it leaves empty clear."
  (destructuring-bind (id row column area-columns area-rows part-row part-column) area
    (declare (ignore id row column))
    (let* ((iw (tuatara.frontend:image-width whole)) (ih (tuatara.frontend:image-height whole))
           (channels (tuatara.frontend:image-channels whole))
           (from (coerce (tuatara.frontend:image-pixels whole) 'tuatara.text:octets))
           (box-width (* columns cell-width)) (box-height (* rows cell-height))
           (scale (float (min (/ box-width iw) (/ box-height ih)) 1d0))
           (left (/ (- box-width (* iw scale)) 2)) (top (/ (- box-height (* ih scale)) 2))
           (width (* area-columns cell-width)) (height (* area-rows cell-height))
           (x0 (* part-column cell-width)) (y0 (* part-row cell-height))
           ;; the picture's column for each column of the part, and its row for each row
           (xs (let ((v (make-array width)))
                 (dotimes (x width v) (setf (aref v x) (floor (- (+ x0 x 0.5d0) left) scale)))))
           (ys (let ((v (make-array height)))
                 (dotimes (y height v) (setf (aref v y) (floor (- (+ y0 y 0.5d0) top) scale)))))
           (pixels (make-array (* width height 4) :element-type '(unsigned-byte 8) :initial-element 0)))
      (declare (type tuatara.text:octets from pixels) (type fixnum iw ih channels width height))
      (dotimes (y height)
        (let ((iy (aref ys y)))
          (declare (type fixnum iy))
          (when (< -1 iy ih)
            (dotimes (x width)
              (let ((ix (aref xs x)))
                (declare (type fixnum ix))
                (when (< -1 ix iw)
                  (let ((at (* channels (+ ix (* iy iw)))) (to (* 4 (+ x (* y width)))))
                    (declare (type fixnum at to))
                    (setf (aref pixels to) (aref from at) (aref pixels (+ to 1)) (aref from (+ at 1))
                          (aref pixels (+ to 2)) (aref from (+ at 2))
                          (aref pixels (+ to 3)) (if (= channels 4) (aref from (+ at 3)) 255)))))))))
      (tuatara.frontend:make-image width height 4 pixels))))

;;; Compressing a quiet terminal's scrollback

(define-setting tuatara-user:*terminal-compress-after* 10
  "How long a terminal's program has printed nothing before its scrollback is
compressed, in the background, a little at a time, so that a terminal with a
long history holds a fraction of the memory. Reading the history (its
history view) undoes it as it goes, unseen.
- a time: seconds, or words such as \"90s\" or \"2m\"; 10 as standard.
- nil: it is never compressed."
  :values (or (member nil) (seconds 0 *)))

(defvar *compressor* nil
  "The thread that compresses quiet terminals' scrollback (COMPRESS-QUIET-TERMINALS),
started with the first terminal.")

(defvar *compressor-lock* (sb-thread:make-mutex :name "terminal compressor")
  "Guards waking the compressor.")

(defvar *compressor-wake* (sb-thread:make-waitqueue :name "terminal compressor")
  "Where the compressor waits for a terminal to have printed.")

(defvar *compressor-woken* nil
  "Set when a terminal printed since the compressor last looked.")

(defun emulator-last-use (emulator)
  "When the program of EMULATOR last printed or its whole text was last read,
whichever is later, in internal real time: its scrollback is compressed
*TERMINAL-COMPRESS-AFTER* seconds after that."
  (max (emulator-last-output emulator) (emulator-last-read emulator)))

(defun owe-compression (emulator)
  "Note that EMULATOR's scrollback is to be compressed once it is quiet, its
program having printed or its whole text read, and tell the compressor."
  (unless (emulator-to-compress emulator)
    (setf (emulator-to-compress emulator) t)
    (wake-compressor)))

(defun wake-compressor ()
  "Tell the compressor a terminal printed or was read whole after its
scrollback was compressed (or for the first time), starting the compressor
the first time."
  (sb-thread:with-mutex (*compressor-lock*)
    (unless (and *compressor* (sb-thread:thread-alive-p *compressor*))
      (setf *compressor*
            (tuatara.runtime:make-guarded-thread #'compress-quiet-terminals :kept t
                                                                            :name "tuatara terminal compressor")))
    (setf *compressor-woken* t)
    (sb-thread:condition-broadcast *compressor-wake*)))

(defun compress-emulator (emulator)
  "Compress EMULATOR's scrollback a step at a time, holding the library for a
step only, so that neither the reader nor the editor waits more than a
moment. True when it is done (or nothing can be compressed); NIL when the
program printed or the whole text was read meanwhile, or the terminal ended, to
be tried again later."
  (let ((used (emulator-last-use emulator)))
    (sb-alien:with-alien ((result sb-alien:int 0))
      (loop
        (when (or (emulator-closed emulator) (/= used (emulator-last-use emulator)))
          (return nil))
        (let ((step (with-emulator-turn (emulator)
                      (when (emulator-terminal emulator)
                        (setf result 0)
                        (and (eql (vt :success)
                                  (%ghostty-terminal-compress (emulator-terminal emulator) (vt :compress-incremental)
                                                              (alien-address result)))
                             result)))))
          (unless (eql step (vt :compress-pending))
            (return (and step t)))
          (sb-thread:thread-yield))))))

(defun compress-quiet-terminals ()
  "What the compressor thread does: compress the scrollback of each terminal
that has printed nothing and was not read whole for *TERMINAL-COMPRESS-AFTER*
seconds, and has done either since it was last compressed, and sleep until the next is due, or
until one prints, never waking for nothing."
  (loop
    (let ((after tuatara-user:*terminal-compress-after*)
          (soonest nil)
          (now (get-internal-real-time)))
      (when after
        (loop for (nil . emulator) in (tuatara.runtime:locked-table-entries *emulators*)
              when (and (emulator-to-compress emulator) (not (emulator-closed emulator)))
                do (let ((left (- (* after internal-time-units-per-second) (- now (emulator-last-use emulator)))))
                     (if (plusp left)
                         (setf soonest (min left (or soonest left)))
                         (progn
                           ;; set before, so that output meanwhile sets it again
                           (setf (emulator-to-compress emulator) nil)
                           (unless (compress-emulator emulator)
                             (setf (emulator-to-compress emulator) t
                                   soonest (min (* after internal-time-units-per-second)
                                                (or soonest (* after internal-time-units-per-second))))))))))
      ;; a wake meanwhile is not lost: it set *COMPRESSOR-WOKEN*
      (sb-thread:with-mutex (*compressor-lock*)
        (unless *compressor-woken*
          (if soonest
              (tuatara.runtime:wait-on *compressor-wake* *compressor-lock*
                                       (max 0.05 (/ soonest internal-time-units-per-second)))
              (sb-thread:condition-wait *compressor-wake* *compressor-lock*)))
        (setf *compressor-woken* nil)))))

(defun emulator-alive-p (emulator)
  "True while EMULATOR's program has not ended."
  (not (emulator-closed emulator)))

(defun program-group (process)
  "The process group of the program PROCESS runs on its terminal: the child
setsid started, which leads a session and a group of its own; PROCESS's own
when it has none."
  (or (tuatara.io:session-leader process) (sb-ext:process-pid process)))

(defun emulator-program-group (emulator)
  "The process group of EMULATOR's program (PROGRAM-GROUP), looked for until
found: the program's group does not change while it runs."
  (or (emulator-group emulator)
      (let* ((process (emulator-process emulator))
             (group (program-group process)))
        (when (/= group (sb-ext:process-pid process))
          (setf (emulator-group emulator) group))
        group)))

(defun stop-emulator (emulator &key background)
  "End EMULATOR: its program and every program of its session told the
terminal is gone (SIGHUP), killed when they have not ended in time, as a
program no longer wanted is ended (TUATARA.IO:END-UNWANTED-PROGRAM), its
threads ended, and the library's state let go of. The programs of its
session are told so though the program itself has ended. With BACKGROUND,
only the telling is done at once, the waiting and the rest on a thread of its
own."
  (let* ((process (emulator-process emulator))
         ;; the program leads its session (setsid), which outlives it while a program it left is in it; its
         ;; number is kept once known (the reader looks for it as the program first writes)
         (session (and process (or (emulator-group emulator) (sb-ext:process-pid process)))))
    (flet ((finish ()
             ;; the reader and the writer end before the pseudo-terminal is closed under them
             (sb-thread:with-mutex ((emulator-lock emulator))
               (setf (emulator-closed emulator) t))
             (sb-concurrency:send-message (emulator-outbox emulator) :stop)
             (dolist (thread (list (emulator-reader emulator) (emulator-writer emulator)))
               (when thread
                 (ignoring-errors-reported ("waiting for ~a to end" (sb-thread:thread-name thread))
                   (sb-thread:join-thread thread :timeout 2 :default nil))))
             (when process (ignoring-errors-reported ("closing the terminal") (close (sb-ext:process-pty process))))
             (when process (ignoring-errors-reported ("closing the terminal's program") (sb-ext:process-close process)))
             ;; the encoders too, which typing uses holding only their own lock
             (sb-thread:with-mutex ((emulator-lock emulator))
               (sb-thread:with-mutex ((emulator-input-lock emulator))
                 (free-library-objects emulator)))
             (remhash (emulator-id emulator) *emulators*)))
      (cond ((and (null process) background)
             (tuatara.runtime:make-guarded-thread #'finish :name "tuatara terminal ending"))
            ((null process) (finish))
            (background (tuatara.io:end-unwanted-program process :close nil :signal sb-posix:sighup :session session
                                                                 :then #'finish))
            (t (tuatara.io:end-unwanted-program process :close nil :signal sb-posix:sighup :session session :wait t)
               (finish)))
      nil)))
