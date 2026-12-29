;;;; lisp/help/buttons.lisp --- Buttons: text that does something when pressed or clicked.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A button is text that does something when RET is pressed on it or it is
;;;; clicked; TAB and S-TAB go from one to the next. Help, the lists and
;;;; *About Tuatara* have them.

(in-package #:tuatara.defaults)

(define-face :button "A button, text that does something when \\`RET' is pressed on it or it is
clicked, as the source file a command's help names. In the colour of links."
  :inherit :link)

(defun button-at (buffer position)
  "The button of BUFFER holding octet POSITION, as (START END ACTION), or NIL.
O(log n) in its buttons."
  (let* ((buttons (tuatara.buffer:buffer-local buffer :buttons))
         (i (and buttons (tuatara.runtime:bisect (k 0 (length buttons))
                           (<= (first (svref buttons k)) position)))))
    (when (and i (plusp i))
      (let ((button (svref buttons (1- i))))
        (and (< position (second button)) button)))))

(define-command push-button ()
  "Do what the button at point does: open what it names."
  (let ((button (button-at (current-buffer) (point))))
    (if button
        (funcall (third button))
        (message "No button at point"))))

(define-command forward-button ()
  "Move point to the next button, from the last round to the first."
  (let ((buttons (tuatara.buffer:buffer-local (current-buffer) :buttons)) (point (point)))
    (if buttons
        (let ((i (tuatara.runtime:bisect (k 0 (length buttons)) (<= (first (svref buttons k)) point))))
          (goto (first (svref buttons (if (< i (length buttons)) i 0)))))
        (message "No buttons here"))))

(define-command backward-button ()
  "Move point to the button before, from the first round to the last."
  (let ((buttons (tuatara.buffer:buffer-local (current-buffer) :buttons)) (point (point)))
    (if buttons
        (let ((i (tuatara.runtime:bisect (k 0 (length buttons)) (< (second (svref buttons k)) point))))
          (goto (first (svref buttons (if (plusp i) (1- i) (1- (length buttons)))))))
        (message "No buttons here"))))

(defun buttons-in-mode (mode where)
  "Give the buffers of major MODE, WHERE in words for those elsewhere, the keys
of buffers with buttons: \\`RET' and a click do what the button does, \\`TAB'
and \\`S-TAB' go to the next and the one before; the commands run there, and
in the other modes given them so (COMMANDS-FOR-MODE)."
  (declare-list-kind mode :text)
  (define-keys (mode-keymap mode) '(("RET" push-button) ("TAB" forward-button) ("S-TAB" backward-button)
                                    ("<down-mouse-1>" push-button-at-click)))
  (commands-for-mode mode where 'push-button 'forward-button 'backward-button 'push-button-at-click))

(define-command push-button-at-click ()
  "Put point where the first mouse button went down, as \\[mouse-set-point] does,
and do what a button there does."
  (mouse-set-point)
  (let ((button (button-at (current-buffer) (point))))
    (when button (funcall (third button)))))
