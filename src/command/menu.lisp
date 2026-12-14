;;;; src/command/menu.lisp --- Menus of keys: actions and the switches they take, shown in the panel.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A menu is opened by a key and shown in the panel under the prompt, as the
;;;; keys under a prefix are: its actions, each a key and a command, and its
;;;; switches and options, each a key and an argument that the actions read
;;;; (MENU-ARGUMENTS). A switch or an option typed keeps the menu open, flipping
;;;; or setting it; an action runs and closes it, as does any other key, C-g
;;;; among them, unless the menu holds: then a key not in it is said so and the
;;;; menu stays, and C-g asks before what was set is lost. C-h lists all of the
;;;; menu in *Help*. The actions are commands of their own, run as well from
;;;; M-x without the menu.

(in-package #:tuatara.command)

(define-record (menu-entry (:constructor make-menu-entry (key label &key command switch option reader replace))
                          (:copier nil))
  "One line of a menu: KEY, as keys are written (- f), and LABEL, what it
says; then either COMMAND, the action the key runs, or SWITCH, an argument
the key turns on and off (--force), or OPTION, an argument given a value
\(--depth=), which READER, a function of a prompt, reads. An option with
REPLACE true is asked again when it has a value, READER then given that
value as well, and what it reads takes its place; an empty answer takes it
away."
  (key "" :type string :read-only t :documentation "The keys of the entry, as keys are written.")
  (label "" :type string :read-only t :documentation "What the entry says in the menu.")
  (command nil :read-only t :documentation "The command the entry runs, or NIL for a switch or an option.")
  (switch nil :read-only t :documentation "The argument the entry turns on and off, or NIL.")
  (option nil :read-only t :documentation "The argument the entry gives a value, ending in =, or NIL.")
  (reader nil :read-only t :documentation "The function of a prompt reading an option's value.")
  (replace nil :read-only t :documentation "True when the option is asked again, its value
given, rather than taken away."))

(setf (documentation 'make-menu-entry 'function) "A MENU-ENTRY of KEY and LABEL, with a COMMAND, a
SWITCH or an OPTION, its READER and whether it is REPLACEd.")

(define-record (menu (:constructor make-menu (name title groups &key show note summary hold)) (:copier nil))
  "A menu called NAME, the command opening it, shown under TITLE. GROUPS are
each (TITLE . ENTRIES), ENTRIES MENU-ENTRYs. SHOW, when given, is a function
of an entry, and says whether the menu has it now (the key of one it leaves
out says so). NOTE, when given, is a function of the menu, and gives a line
\\`C-h' says first (which entries are left out and how to see them). SUMMARY,
when given, is a function of the arguments on, and gives lines shown under the
entries, what they come to. With HOLD true, a key not in the menu leaves it
open, saying so, and \\`C-g' asks first when an argument was changed."
  (name nil :read-only t :documentation "The name of the menu, the command opening it.")
  (title "" :read-only t :documentation "What the menu is called at its top.")
  (groups '() :read-only t :documentation "The groups of the menu, each (TITLE . ENTRIES).")
  (show nil :read-only t :documentation "The function saying whether the menu has an entry now, or NIL for all.")
  (note nil :read-only t :documentation "The function giving the line C-h says first, or NIL.")
  (summary nil :read-only t :documentation "The function giving the lines under the entries, or NIL.")
  (hold nil :read-only t :documentation "True when a key not in the menu leaves it open and
\\`C-g' asks before leaving."))

(setf (documentation 'make-menu 'function) "A MENU called NAME under TITLE with GROUPS, SHOW, NOTE, SUMMARY and HOLD.")

(defvar *menus* (make-hash-table :test 'eq)
  "Every menu by its name, as DEFINE-MENU makes them.")

(defun menu-named (name)
  "The menu DEFINE-MENU made under NAME, the command opening it, or NIL."
  (values (gethash name *menus*)))

(defgeneric host-show-help (host text)
  (:documentation "Show TEXT in *Help*: what \\`C-h' in a menu lists. The core's own host shows
nothing.")
  (:method ((host tuatara.runtime:host) text)
    (declare (ignore text))
    nil))

(defun menu-shows-p (menu entry)
  "True when MENU has ENTRY now (its SHOW function, when it has one)."
  (or (null (menu-show menu)) (funcall (menu-show menu) entry)))

(defun menu-entries (menu &key all)
  "The entries of MENU it has now, or with ALL every one, in order."
  (loop for (nil . entries) in (menu-groups menu)
        append (if all entries (remove-if-not (lambda (e) (menu-shows-p menu e)) entries))))

(defun parse-menu-entry (spec)
  "The form making a MENU-ENTRY from SPEC, as DEFINE-MENU takes one:
\(KEY LABEL COMMAND), (KEY LABEL :SWITCH ARGUMENT) or (KEY LABEL :OPTION
ARGUMENT :READ READER), :REPLACE T after it for one asked again."
  (destructuring-bind (key label &rest more) spec
    (if (keywordp (first more))
        (destructuring-bind (&key switch option (read 'read-string) replace) more
          `(make-menu-entry ,key ,label :switch ,switch :option ,option :reader ',(and option read) :replace ,replace))
        `(make-menu-entry ,key ,label :command ',(first more)))))

(defmacro define-menu (name (&key title show note summary hold (interactive t)) doc &body groups)
  "Define the command NAME, documented by DOC, that opens a menu under TITLE
of GROUPS. Each group is (GROUP-TITLE ENTRY...). An entry is (KEY LABEL
COMMAND) for an action, (KEY LABEL :SWITCH \"--argument\") for a switch, or
\(KEY LABEL :OPTION \"--argument=\" :READ READER) for an option. READER is a
function of a prompt and the key :INITIAL, the value the option has now (\"\"
when it has none), as READ-STRING is (READ-STRING when not given); :REPLACE T
after it asks it again with its value. SHOW, NOTE and SUMMARY are names of
functions, as MAKE-MENU takes them; HOLD, true or false, is as MAKE-MENU takes
it. INTERACTIVE is as DEFINE-COMMAND takes it: NIL for a menu opened only by a
key or by code."
  (check-type doc string "a docstring; every command documents itself")
  `(progn
     (setf (gethash ',name *menus*)
           (make-menu ',name ,title
                      (list ,@(loop for (group-title . specs) in groups
                                    collect `(cons ,group-title (list ,@(mapcar #'parse-menu-entry specs)))))
                      :show ,(and show `',show) :note ,(and note `',note) :summary ,(and summary `',summary)
                      :hold ,hold))
     (define-command ,name (:interactive ,interactive :cursors :once) ,doc (open-menu (gethash ',name *menus*)))))

(defparameter *menu-keeping-commands*
  '(menu-toggle-switch menu-set-option menu-entry-left-out menu-entry-refused menu-key-not-here menu-leave)
  "The commands that keep a menu open: those of its switches and options, the
ones saying an entry is left out or cannot run here, and in a menu that
holds, the one saying a key is not in it and the one asking whether to
leave (which closes it itself).")

(define-record (menu-state (:constructor make-menu-state (menu arguments refused &aux (opened arguments)))
                          (:copier nil))
  "A menu open in a frame (OPEN-MENU): MENU itself; ARGUMENTS, those it has
on, the newest first; OPENED, those it was opened with; REFUSED, its actions
that cannot run here, each (ENTRY . WHY); PLAN, the panel's plan counted for
its height, kept for the rows drawn next (MENU-PANEL-PLAN)."
  (menu nil :read-only t :documentation "The menu a MENU-STATE is of.")
  (arguments '() :documentation "The arguments a MENU-STATE's menu has on, the newest first.")
  (opened '() :read-only t :documentation "The arguments a MENU-STATE's menu was opened with.")
  (refused '() :read-only t
           :documentation "The actions of a MENU-STATE's menu that cannot run here, each (ENTRY . WHY).")
  (plan nil :documentation "The panel's plan of a MENU-STATE's menu kept from counting its height: the
arguments, width and room it was made for, then its values."))

(setf (documentation 'make-menu-state 'function)
      "Return the state of MENU opened with ARGUMENTS on (the newest first) and REFUSED actions.")

(defvar *menu-stays* nil
  "True when the action running now asked the menu open to stay open after it
\(KEEP-MENU-OPEN).")

(defun keep-menu-open ()
  "Have the menu open stay open after the action running now, which would
close it: for an action that cannot do what it was asked and says why, so
that what was set in the menu is not lost."
  (when (and *editor* (editor-menu *editor*))
    (setf *menu-stays* t)))

(defun open-menu (menu &key arguments closed)
  "Open MENU: its keys before every other while its switches and options are
typed, its entries in the panel, its arguments ARGUMENTS to begin with (none
unless given, in the order given). The key of an entry it leaves out says so
and keeps it open, never reaching the buffer behind it: an action's as the
menu opens, a switch's or an option's as its key is typed. An action that
cannot run here as the menu opens (MENU-REFUSALS) is shown dimmed, and its
key says why and keeps the menu open. A menu that holds
\(MENU-HOLD) takes every other key too, and \\`C-g' (MENU-LEAVE). An action
that cannot do what it was asked may keep the menu open (KEEP-MENU-OPEN).
CLOSED, a function, is called when the menu is closed, by whatever means."
  (let ((keymap (make-keymap :name (string-downcase (symbol-name (menu-name menu)))))
        (editor *editor*)
        (refused (menu-refusals menu)))
    (dolist (entry (menu-entries menu :all t))
      (define-key keymap (menu-entry-key entry)
        ;; a switch or an option looks whether the menu has it as its key is typed,
        ;; for one may come and go with the others' values
        (cond ((menu-entry-switch entry) 'menu-toggle-switch)
              ((menu-entry-option entry) 'menu-set-option)
              ((not (menu-shows-p menu entry)) 'menu-entry-left-out)
              ((assoc entry refused) 'menu-entry-refused)
              (t (menu-entry-command entry)))))
    (define-key keymap *prefix-help-key* 'menu-describe)
    (when (menu-hold menu)
      (setf (keymap-default keymap) 'menu-key-not-here)
      (define-key keymap "C-g" 'menu-leave))
    (let ((state (make-menu-state menu (reverse arguments) refused)))
      (setf (editor-menu editor) state
            *menu-stays* nil)
      (set-transient-map editor keymap
                         (lambda (command) (or (member command *menu-keeping-commands*) (shiftf *menu-stays* nil)))
                         (lambda ()
                           (setf (editor-menu editor) nil)
                           (when closed (funcall closed)))))))

(defun menu-refusals (menu)
  "The actions of MENU that cannot run here now, each (ENTRY . WHY), WHY what
HOST-COMMAND-REFUSAL says instead of running its command."
  (loop for entry in (menu-entries menu :all t)
        for command = (menu-entry-command entry)
        for why = (and command (host-command-refusal tuatara.runtime:*host* command))
        when why collect (cons entry why)))

(define-command menu-entry-refused (:interactive nil)
  "Say why the action of the open menu whose key was typed cannot run here;
the menu stays open."
  (let* ((open (editor-menu *editor*))
         (entry (menu-entry-typed :all t)))
    (when entry
      (message "~a" (cdr (assoc entry (menu-state-refused open)))))))

(defun menu-arguments ()
  "The arguments the menu open now has on, its switches' and its options'
with their values (--force, --depth=3), in the order they were given; NIL
with no menu open, as when its action is run by M-x."
  (let ((open (and *editor* (editor-menu *editor*))))
    (and open (reverse (menu-state-arguments open)))))

(defun menu-given (entry arguments)
  "The one of ARGUMENTS that ENTRY gives: its switch as it is (--force, and
never --force-with-lease), or its option with a value (--depth=3); NIL when
none does."
  (let ((switch (menu-entry-switch entry)) (option (menu-entry-option entry)))
    (cond (switch (find switch arguments :test #'string=))
          (option (find-if (lambda (a) (uiop:string-prefix-p option a)) arguments)))))

(defun menu-entry-argument (entry)
  "The switch or the option ENTRY gives, or NIL for an action."
  (or (menu-entry-switch entry) (menu-entry-option entry)))

(defun menu-entry-typed (&key all)
  "The entry of the open menu whose keys were just typed, among those it has
now, or with ALL among every one; NIL when there is none."
  (let ((open (editor-menu *editor*))
        (typed (tuatara.frontend:key-sequence-description *this-command-keys*)))
    (and open (find typed (menu-entries (menu-state-menu open) :all all) :key #'menu-entry-key :test #'string=))))

(defun menu-open-p (buffer)
  "True while a menu is open, whatever BUFFER is."
  (declare (ignore buffer))
  (and *editor* (editor-menu *editor*) t))

(defun menu-entry-typed-shown ()
  "The entry of the open menu whose keys were just typed, when the menu shows
it now; else NIL, having said that it is left out (MENU-ENTRY-LEFT-OUT)."
  (or (menu-entry-typed) (progn (menu-entry-left-out) nil)))

(define-command menu-toggle-switch ()
  "Turn the switch of the open menu whose key was typed on, or off, or say it
is left out of the menu now; the menu stays open."
  (let ((entry (menu-entry-typed-shown)) (open (editor-menu *editor*)))
    (when entry
      (let ((argument (menu-entry-switch entry)))
        (setf (menu-state-arguments open) (if (member argument (menu-state-arguments open) :test #'string=)
                                              (remove argument (menu-state-arguments open) :test #'string=)
                                              (cons argument (menu-state-arguments open))))))))

(define-command menu-set-option ()
  "Give the option of the open menu whose key was typed a value, asked for,
or take its value away when it has one, or ask it again with that value when
the option says so (MENU-ENTRY-REPLACE), or say it is left out of the menu
now; the menu stays open."
  (let ((entry (menu-entry-typed-shown)) (open (editor-menu *editor*)))
    (when entry
      (let* ((argument (menu-entry-option entry))
             (given (menu-given entry (menu-state-arguments open))))
        (if (and given (not (menu-entry-replace entry)))
            (setf (menu-state-arguments open) (remove given (menu-state-arguments open) :test #'string=))
            (let ((value (funcall (menu-entry-reader entry) (format nil "~a " (menu-entry-label entry))
                                  :initial (if given (subseq given (length argument)) ""))))
              (setf (menu-state-arguments open) (remove given (menu-state-arguments open) :test #'string=))
              (when (plusp (length value))
                (push (concatenate 'string argument value) (menu-state-arguments open)))))))))

(defun menu-changed-p (open)
  "True when the menu OPEN, a MENU-STATE as EDITOR-MENU has it, has arguments
on other than those it was opened with."
  (let ((now (menu-state-arguments open)) (opened (menu-state-opened open)))
    (not (and (subsetp now opened :test #'string=) (subsetp opened now :test #'string=)))))

(define-command menu-key-not-here (:interactive nil)
  "Say that the key just typed is not in the open menu, which stays open, and
that \\`C-g' leaves it."
  (message "~a is not in this menu: ~a leaves it" (tuatara.frontend:key-sequence-description *this-command-keys*)
           (substitute-command-keys "\\`C-g'")))

(define-command menu-leave ()
  "Leave the open menu, asked first when anything in it was changed; it stays
open unless the answer is yes."
  (let ((open (editor-menu *editor*)))
    (when open
      (if (or (not (menu-changed-p open))
              (handler-case (y-or-n-p* (format nil "Leave ~a, losing what you set?"
                                               (menu-title (menu-state-menu open))))
                (quit () nil)))
          (progn (clear-transient-map *editor*) (message "Quit"))
          (message "Still in ~a" (menu-title (menu-state-menu open)))))))

(define-command menu-entry-left-out (:interactive nil)
  "Say that the entry of the open menu whose key was typed is left out of it
now, and how to see it; the menu stays open."
  (let ((open (editor-menu *editor*))
        (entry (menu-entry-typed :all t)))
    (when entry
      (message "~a (~a) is left out of this menu now~@[; ~a~]" (menu-entry-label entry) (menu-entry-key entry)
               (let ((menu (menu-state-menu open)))
                 (and (menu-note menu) (funcall (menu-note menu) menu)))))))

(defun menu-text (menu)
  "What \\`C-h' in MENU lists: its note, then each group's entries, every
one, those it leaves out now marked so, with the command or argument of each."
  (with-output-to-string (out)
    (format out "~a~%" (menu-title menu))
    (let ((note (and (menu-note menu) (funcall (menu-note menu) menu))))
      (when note (format out "~a~%" note)))
    (loop for (title . entries) in (menu-groups menu)
          do (format out "~%~a~%" title)
             (dolist (e entries)
               (format out "  ~8a ~32a ~(~a~)~:[  (not shown now)~;~]~%" (menu-entry-key e) (menu-entry-label e)
                       (or (menu-entry-command e) (menu-entry-argument e))
                       (menu-shows-p menu e))))))

(define-command menu-describe ()
  "List in *Help* every entry of the open menu: its keys, what it says and
the command or argument behind it, those not shown now too."
  (let ((open (editor-menu *editor*)))
    (when open
      (host-show-help tuatara.runtime:*host* (menu-text (menu-state-menu open))))))

(defun menu-entry-text (entry arguments)
  "ENTRY as the panel shows it, given the ARGUMENTS on: its label, and for a
switch or an option its argument in brackets, an option's with its value."
  (let ((argument (menu-entry-argument entry)))
    (if argument
        (format nil "~a (~a)" (menu-entry-label entry) (or (menu-given entry arguments) argument))
        (menu-entry-label entry))))

(defun menu-shown-groups (menu arguments)
  "The groups of MENU with entries shown now (MENU-SHOWS-P), given the
ARGUMENTS on, each (TITLE ENTRIES CELLS): CELLS are the entries as the panel
shows them, each (KEY . TEXT) (MENU-ENTRY-TEXT)."
  (loop for (title . all) in (menu-groups menu)
        for entries = (remove-if-not (lambda (e) (menu-shows-p menu e)) all)
        when entries
          collect (list title entries
                        (mapcar (lambda (e) (cons (menu-entry-key e) (menu-entry-text e arguments))) entries))))

(defun menu-summary-rows (menu arguments width)
  "The panel rows of MENU's summary, given the ARGUMENTS on, each cut to
WIDTH columns; NIL for a menu with no summary."
  (and (menu-summary menu)
       (mapcar (lambda (line) (list (fit-panel-columns line nil width) nil '()))
               (funcall (menu-summary menu) (reverse arguments)))))

(defun menu-panel-plan (editor width room &key keep take)
  "How the panel lays out EDITOR's open menu WIDTH wide in at most ROOM rows,
as four values. The first is the rows of its summary (MENU-SUMMARY-ROWS),
which come last. The second is the groups with entries shown that fit under
its title, each (TITLE ENTRIES CELLS COUNT) as MENU-SHOWN-GROUPS gives them,
COUNT the rows their entries take (KEY-HINT-ROW-COUNT). The third is true when
groups were left out for want of room, and the fourth is the width of a column,
the same for every group, so that they line up. With KEEP the plan is kept in
the menu's state, and with TAKE the one kept is given, once, when made for the
same arguments, WIDTH and ROOM: the height counted and the rows drawn after it
are of one plan, made once."
  (let* ((state (editor-menu editor))
         (kept (shiftf (menu-state-plan state) nil)))
    (if (and take kept (eq (first kept) (menu-state-arguments state)) (eql (second kept) width) (eql (third kept) room))
        (values-list (cdddr kept))
        (let ((plan (multiple-value-list (make-menu-panel-plan state width room))))
          (when keep (setf (menu-state-plan state) (list* (menu-state-arguments state) width room plan)))
          (values-list plan)))))

(defun make-menu-panel-plan (state width room)
  "MENU-PANEL-PLAN made anew for STATE, the menu open."
  (let* ((menu (menu-state-menu state))
         (arguments (menu-state-arguments state))
         (summary (menu-summary-rows menu arguments width))
         (room (max 1 (- room (length summary))))
         (groups (menu-shown-groups menu arguments))
         (column (apply #'key-hint-column-width (mapcar #'third groups)))
         (used 1)
         (planned '())
         (left-out nil))
    (loop for (title entries cells) in groups
          do (when (< (- room used) 2)
               (setf left-out t)
               (return))
             (let ((count (key-hint-row-count cells width (max 1 (- room used 1)) :column-width column)))
               (push (list title entries cells count) planned)
               (incf used (1+ count))))
    (values summary (nreverse planned) left-out column)))

(defun menu-panel-rows (editor width room)
  "The panel rows of EDITOR's open menu, at most ROOM, as MENU-PANEL-PLAN lays
them out. They are its title, then each group with entries shown, its title
and its entries in columns, an argument on in :menu-argument-on and one off in
:menu-argument-off, an action that cannot run here in :key-hint-unavailable.
Then come the lines of its summary. Where they do not all fit, the last row
says that \\`C-h' lists them all."
  (let* ((state (editor-menu editor))
         (menu (menu-state-menu state))
         (arguments (menu-state-arguments state))
         (refused (menu-state-refused state)))
    (multiple-value-bind (summary planned left-out column) (menu-panel-plan editor width room :take t)
      (let ((room (max 1 (- room (length summary))))
            (unavailable (loop for (entry) in refused collect (menu-entry-key entry)))
            (rows (list (group-title-row (menu-title menu) width))))
        (loop for (title entries cells count) in planned
              do (setf rows (append rows (list (list title nil (list (list 0 (length title) :completion-group-title))))
                                    (multiple-value-bind (hint-rows starts)
                                        (key-hint-rows cells width count :column-width column :unavailable unavailable)
                                      (menu-rows-marked hint-rows entries starts arguments)))))
        ;; groups left out: the last row kept says where all of them are
        (when left-out
          (setf rows (append (subseq rows 0 (min (length rows) (1- room)))
                             (list (list (format nil "... ~a lists all" *prefix-help-key*) nil nil)))))
        (append (subseq rows 0 (min (length rows) room)) summary)))))

(defun menu-panel-height (editor width room)
  "How many rows MENU-PANEL-ROWS gives for the same WIDTH and ROOM, counted
without laying the entries out; the plan is kept for them (MENU-PANEL-PLAN)."
  (multiple-value-bind (summary planned left-out) (menu-panel-plan editor width room :keep t)
    (let ((room (max 1 (- room (length summary)))))
      (+ (if left-out room (min room (1+ (loop for (nil nil nil count) in planned sum (1+ count)))))
         (length summary)))))

(defun menu-keys-pending-p (editor)
  "True when the keys EDITOR has pending, if any, begin keys of its open menu's
entries (- before - f), so that the panel goes on showing the menu."
  (let ((pending (editor-pending editor)))
    (or (null pending)
        (let ((typed (format nil "~a " (tuatara.frontend:key-sequence-description pending))))
          (some (lambda (entry) (uiop:string-prefix-p typed (menu-entry-key entry)))
                (menu-entries (menu-state-menu (editor-menu editor)) :all t))))))

(defun menu-rows-marked (rows entries starts arguments)
  "ROWS, the panel rows KEY-HINT-ROWS laid ENTRIES out in, STARTS where it put
each entry's cell, with the argument of each switch and option shown marked
on or off as ARGUMENTS has them."
  (let ((more (make-array (length rows) :initial-element '())))
    (loop for e in entries
          for at across starts
          for argument = (menu-entry-argument e)
          when (and at argument)
            do (let* ((given (menu-given e arguments))
                      ;; the cell is KEY LABEL (ARGUMENT)
                      (start (+ (cdr at) (length (menu-entry-key e)) 1 (length (menu-entry-label e)) 1)))
                 (push (list start (+ start 2 (length (or given argument)))
                             (if given :menu-argument-on :menu-argument-off))
                       (svref more (car at)))))
    (loop for (string face spans) in rows
          for extra across more
          collect (if extra
                      (list string face (flatten-spans (append spans extra) (length string)))
                      (list string face spans)))))
