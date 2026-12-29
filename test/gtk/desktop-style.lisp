;;;; test/gtk/desktop-style.lisp --- The desktop's style followed, for the test gtk desktop-style-followed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run by that test with sbcl --script on a display of its own (broadway),
;;;; where no desktop portal tells GTK the style, the desktop's settings in
;;;; memory: FILE OUT. Starts Tuatara from these sources with --gui on FILE,
;;;; changes the desktop's color-scheme to and fro, then gives GTK an answer of
;;;; its own, and writes to OUT the style and the theme after each, as a
;;;; property list.

(load (merge-pathnames "steps.lisp" *load-truename*))

(tuatara.runtime:define-c-function ("g_settings_set_string" g-settings-set-string) :boolean
  (settings :pointer) (key :string) (value :string))
(tuatara.runtime:define-c-function ("g_object_set" g-object-set-int) :void
  (object :pointer) (name :string) (value :int) (end :pointer))

(defvar *scheme* nil "The value the desktop's color-scheme is given next.")

(tuatara.frontend.gtk::define-callback on-change-scheme :boolean ((data :pointer))
  (declare (ignore data))
  (let ((settings (tuatara.gtk:g-settings-of "org.gnome.desktop.interface" "color-scheme")))
    (when settings
      (g-settings-set-string settings "color-scheme" *scheme*)
      (tuatara.gtk:g-object-unref settings)))
  nil)

(tuatara.frontend.gtk::define-callback on-gtk-answers :boolean ((data :pointer))
  (declare (ignore data))
  ;; as GTK does when the portal starts: its own setting, 2 for dark
  (g-object-set-int (tuatara.gtk:gtk-settings-get-default) "gtk-interface-color-scheme" 2
                    (tuatara.runtime:null-pointer))
  nil)

(defun style-and-theme (f)
  "The desktop's style as F's window has it, and the theme in force, a list."
  (list (values (tuatara.frontend:frontend-desktop-style f))
        (prin1-to-string tuatara.display:*current-theme*)))

(defun change (f key callback style theme)
  "Have GTK's thread call CALLBACK, wait for F's window to have STYLE and THEME,
and note under KEY what it has."
  (tuatara.gtk:g-idle-add callback (tuatara.runtime:null-pointer))
  (wait-until (lambda () (equal (list style theme) (style-and-theme f))) 10)
  (see key (style-and-theme f)))

(defun steps ()
  "Go through the steps, noting what is seen."
  (let ((first (first-window-shown 30)))
    (see :window (and first t))
    (when first
      (see :desktop-has-it (let ((settings (tuatara.gtk:g-settings-of "org.gnome.desktop.interface" "color-scheme")))
                             (when settings (tuatara.gtk:g-object-unref settings) t)))
      (flet ((scheme (key value style theme)
               (setf *scheme* value)
               (change first key (tuatara.gtk:callback on-change-scheme) style theme)))
        (scheme :light "prefer-light" :light "TUATARA.DEFAULTS::AO-LIGHT")
        (scheme :dark "prefer-dark" :dark "TUATARA.DEFAULTS::AO-DARK")
        (scheme :light-again "prefer-light" :light "TUATARA.DEFAULTS::AO-LIGHT")
        (scheme :no-preference "default" nil "TUATARA.DEFAULTS::AO-LIGHT")
        (change first :gtk-answers (tuatara.gtk:callback on-gtk-answers) :dark "TUATARA.DEFAULTS::AO-DARK")
        (scheme :gtk-goes-first "prefer-light" :dark "TUATARA.DEFAULTS::AO-DARK")))))

(run-steps #'steps (second (uiop:command-line-arguments)))

(tuatara.program:main (list "--gui" (first (uiop:command-line-arguments))))
