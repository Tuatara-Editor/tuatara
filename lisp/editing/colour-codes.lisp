;;;; lisp/editing/colour-codes.lisp --- Colours written as #RRGGBB shown on their colour: colour-codes-mode.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; colour-codes-mode and global-colour-codes-mode: each colour written in the
;;;; text as #RRGGBB or #RGB, standing alone, drawn on that colour, its text in
;;;; the window's text or ground colour, whichever reads better on it. Only the
;;;; text the window shows is looked at, when it changes. On in CSS buffers unless
;;;; the init file says otherwise; a buffer, or the list for its major mode
;;;; (*COLOUR-CODES-MODES*), may choose for itself.

(in-package #:tuatara.defaults)

(define-display-toggle colour-codes "Colour codes"
  "Show each colour written as #RRGGBB or #RGB in the current buffer on that
colour, or stop: its text in the window's text or ground colour, whichever
reads better on it. A code within a word, or of other lengths, is left as it
is."
  :command colour-codes-mode :lookup colour-codes-p
  :global *global-colour-codes-mode*
  :what "show colours written as #RRGGBB on their colour"
  :example "'((lisp-mode . t) (org-mode . t))"
  :default-modes '((css-mode . t) (scss-mode . t) (less-css-mode . t)))

(defparameter *colour-codes-most* 4096
  "The most colours a session draws colour codes in: a code of a colour past
them is left as it is, so that text full of codes from outside makes no end
of faces.")

(defvar *colour-code-faces* (make-hash-table)
  "The faces each colour code is drawn in, by its colour as a number,
#RRGGBB read as hexadecimal: (GROUND . TEXT), made the first time it is shown
and kept for the session, the TEXT chosen again as each theme is put in force,
whose colours choose it. Its count is what *COLOUR-CODES-MOST* bounds.")

(defvar *colour-codes-shown* (make-hash-table :test 'eq :weakness :key)
  "For each window, the colour codes it was last found to show and what they
were found from: a vector of its buffer, the buffer's version, the octets its
rows showed (TUATARA.DISPLAY:NOTE-SHOWN-SPANS) and the ranges to paint.")

(defun colour-code-text-face (code)
  "The face of a colour code's text drawn on the colour CODE (\"#rrggbb\"): the
window's text or ground colour, whichever stands further from it
\(CONTRAST-RATIO), as the theme in force gives them; NIL when it gives
neither."
  (let* ((text (tuatara.display:face-attribute :default :fg))
         (paper (tuatara.display:face-attribute :default :bg))
         (on-text (or (and text (tuatara.display:contrast-ratio text code)) 0))
         (on-paper (or (and paper (tuatara.display:contrast-ratio paper code)) 0))
         (readable (if (>= on-text on-paper) text paper)))
    (and readable (colour-face :fg readable))))

(defun colour-code-string (colour)
  "COLOUR, a number #RRGGBB reads as, written so: \"#ff8800\"."
  (format nil "#~(~6,'0x~)" colour))

(defun rechoose-colour-code-text ()
  "Choose again the text of each colour code shown (*COLOUR-CODE-FACES*) from
the theme now in force, and forget the codes each window was found to show
\(*COLOUR-CODES-SHOWN*), so that they are painted with it. The colours kept
stay counted against *COLOUR-CODES-MOST*. Complexity: O(colours kept)."
  (maphash (lambda (colour faces)
             (setf (cdr faces) (colour-code-text-face (colour-code-string colour))))
           *colour-code-faces*)
  (clrhash *colour-codes-shown*))

(defun colour-code-faces (colour)
  "The faces a colour code of COLOUR, a number #RRGGBB reads as, is drawn in:
its ground in that colour and its text in the window's text or ground colour,
whichever stands further from it (COLOUR-CODE-TEXT-FACE), as two values; NIL
when COLOUR is new and *COLOUR-CODES-MOST* colours have faces already.
Complexity: O(1), and no garbage once made for COLOUR."
  (let ((faces (gethash colour *colour-code-faces*)))
    (when (and (null faces) (>= (hash-table-count *colour-code-faces*) *colour-codes-most*))
      (return-from colour-code-faces nil))
    (unless faces
      (let ((code (colour-code-string colour)))
        (setf faces (cons (colour-face :bg code) (colour-code-text-face code))
              (gethash colour *colour-code-faces*) faces)))
    (values (car faces) (cdr faces))))

(defun word-octet-p (octet)
  "True when OCTET is an ASCII letter, a digit or _, as a word is made of."
  (or (<= 48 octet 57) (<= 65 octet 90) (<= 97 octet 122) (= octet 95)))

(defun colour-codes-ranges (buffer from to)
  "The ranges of BUFFER's text from FROM below TO to paint for the colours
written there: for each # followed by six or three hexadecimal digits, with
no letter, digit or _ just before it or just after them, one (START END FACE)
for its ground and one for its text (COLOUR-CODE-FACES); #RGB counts as
#RRGGBB. The octets from FROM to TO are looked through once: O(TO - FROM)."
  (let ((rope (tuatara.buffer:buffer-text buffer)) (size (tuatara.buffer:buffer-size buffer))
        (ranges '()) (at from))
    (loop for hash = (tuatara.text:rope-find-octet rope 35 :start at :end to)
          while hash
          do (let ((digits 0) (value 0))
               (unless (and (plusp hash) (word-octet-p (rope-octet rope (1- hash))))
                 (loop for i from (1+ hash) below (min size (+ hash 8))
                       for digit = (digit-char-p (code-char (rope-octet rope i)) 16)
                       while digit
                       do (incf digits) (setf value (+ (* value 16) digit)))
                 (let ((after (+ hash 1 digits)))
                   (when (and (member digits '(3 6))
                              (not (and (< after size) (word-octet-p (rope-octet rope after)))))
                     (let ((colour (if (= digits 6)
                                       value
                                       ;; #RGB: each digit twice
                                       (loop for shift in '(8 4 0)
                                             for digit = (ldb (byte 4 shift) value)
                                             sum (ash (* digit 17) (* 2 shift))))))
                       (multiple-value-bind (ground text) (colour-code-faces colour)
                         (when ground (push (list hash after ground) ranges))
                         (when text (push (list hash after text) ranges)))))))
               (setf at (1+ hash))))
    ranges))

(defun colour-codes-highlights (editor window rows)
  "The colour codes in the text WINDOW shows in ROWS, as ranges to paint
\(COLOUR-CODES-RANGES), when its buffer shows them (COLOUR-CODES-P): a
function of *HIGHLIGHT-FUNCTIONS*. Only the text the rows show is looked at,
and only when it, or what of it the rows show, has changed since the window
was last drawn: O(octets shown) then, O(rows) and no garbage otherwise. A part
of a file still being read paints nothing."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (when (colour-codes-p buffer)
      (let* ((version (tuatara.buffer:buffer-version buffer))
             (kept (or (gethash window *colour-codes-shown*)
                       (setf (gethash window *colour-codes-shown*) (vector nil nil nil nil)))))
        (multiple-value-bind (spans moved) (tuatara.display:note-shown-spans rows (svref kept 2))
          (setf (svref kept 2) spans)
          (if (and (not moved) (eq (svref kept 0) buffer) (eq (svref kept 1) version))
              (svref kept 3)
              (let ((size (tuatara.buffer:buffer-size buffer)))
                (setf (svref kept 0) nil)
                (handler-case
                    (let ((ranges (loop for (from . to) in (tuatara.display:shown-ranges rows :buffer buffer)
                                        nconc (colour-codes-ranges buffer from (min to size)))))
                      (setf (svref kept 3) ranges (svref kept 1) version (svref kept 0) buffer)
                      ranges)
                  (tuatara.runtime:refusal () nil)))))))))

(defun install-colour-codes ()
  "Paint the colour codes of the buffers that show them, over the syntax
colours and under the selection, and choose their text again as each theme is
put in force."
  (add-highlight-function 'colour-codes-highlights :lasting)
  (pushnew 'rechoose-colour-code-text tuatara.display:*theme-applied-functions*))
