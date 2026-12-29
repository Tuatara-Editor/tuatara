;;;; lisp/config.lisp --- Your init file and the configuration API it uses.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; ~/.config/tuatara/init.lisp is read after the defaults are installed, in the
;;;; TUATARA-USER package, so that BIND-KEY and friends are available unqualified.
;;;; An error in it becomes a message; the editor still starts. The first time
;;;; the editor runs without one, it writes a starter there, every setting in it
;;;; commented out (but the tabs some languages' tools require): the settings
;;;; there are to be found, with how to use them.

(in-package #:tuatara.defaults)

(defvar *config-file* nil
  "The init file to load, a native name or a pathname, or NIL for the default
~/.config/tuatara/init.lisp (XDG_CONFIG_HOME respected).")

(defun config-path (name)
  "The path of NAME, a file or a directory ending in /, in Tuatara's
configuration directory, ~/.config/tuatara/ (tuatara/ in XDG_CONFIG_HOME when it
is set), as text: (config-path \"snippets/\"). Worked out when asked, so
that it follows the environment the editor runs in."
  (tuatara.io:path-join (tuatara.io:config-home) (concatenate 'string "tuatara/" name)))

(defun config-file ()
  "The init file path: *CONFIG-FILE* or init.lisp in the configuration
directory (CONFIG-PATH), as a pathname in which [, *, ? and \\ are only
characters."
  (uiop:parse-native-namestring (tuatara.io:native (or *config-file* (config-path "init.lisp")))))

(defun keymap-registry ()
  "The keymaps an init file can name, as an alist of (KEYWORD . KEYMAP)."
  `((:global . ,*global-keymap*)
    (:normal . ,*tuatara-normal-keymap*)
    (:insert . ,*tuatara-insert-keymap*)
    (:support . ,*tuatara-support-keymap*)
    (:leader . ,*tuatara-leader-keymap*)
    (:buffers . ,*buffers-keymap*)
    (:help . ,*help-keymap*)
    (:search . ,*search-keymap*)
    (:pattern . ,*pattern-keymap*)
    (:pattern-answer . ,*pattern-answer-keymap*)
    (:search-files . ,*search-files-keymap*)
    (:path-question . ,*path-question-keymap*)
    (:popup . ,*popup-keymap*)
    ,@(when *editor* `((:minibuffer . ,(editor-minibuffer-keymap *editor*))))))

(defun keymap-named (map)
  "The keymap MAP designates: a keymap object, or a keyword from
KEYMAP-REGISTRY."
  (cond ((keymap-p map) map)
        ((cdr (assoc map (keymap-registry))))
        (t (refuse "Unknown keymap ~s; use a major mode's name or one of ~{~s~^ ~}"
                   map (mapcar #'car (keymap-registry))))))

(defun mode-keymaps (map mode)
  "The keymaps bind-key's MAP and MODE stand for: MAP's (KEYMAP-NAMED) without
MODE; with MODE, a major mode's name or a list of them (MODE-NAMED, as org for
org-mode), the keys bound for each of those modes (and the modes made from
them) in MAP, which is then :global (the mode's own keys), :normal, :insert,
:support or :leader (MODE-LAYER). MAP a major mode's name stands for that
mode's own keys, as with MAP :global and MODE that mode."
  (cond ((and (null mode) map (symbolp map) (not (keywordp map)))
         (mode-keymaps :global map))
        ((null mode) (list (keymap-named map)))
        (t (loop for given in (if (listp mode) mode (list mode))
                 for name = (if (and given (symbolp given))
                                (mode-named given)
                                (refuse "No major mode called ~s" given))
                 collect (case map
                           (:global (mode-keymap name))
                           ((:normal :insert :support :leader) (mode-layer name map))
                           (t (refuse "With :mode, :map is :global, :normal, :insert, :support or :leader, not ~s"
                                      map)))))))

(defun tuatara-user:bind-key (keys command &key (map :global) mode label)
  "Bind KEYS (keys apart by spaces, C- for Control, M- for Meta and S- for
Shift, as help writes them: \"C-c t\", \"SPC ,\") to COMMAND (a command name
from any package, matched by name) in MAP. MAP is :global (both states),
:normal, :insert, :support or :leader (keys under the leader key, \\`SPC' or
*LEADER-KEY*, and under \\`C-x SPC' everywhere). It can be a special buffer's
map such as :buffers, :help, :search, :pattern (every question that takes a
pattern, a search of files as you type among them) or :minibuffer. It can be
:popup (the list of completions beside the cursor). It can also be a major
mode's name ('csv-mode) for keys only in that mode and the modes derived from
it. The main configuration call of an init file.

MODE, a major mode's name or a list of them, binds KEYS only in those modes and
the modes made from them. MAP is then :global, :normal, :insert, :support or
:leader. For example, (bind-key \"o l\" 'org-store-link :map :leader :mode
'(org-mode markdown-mode)) makes \\`SPC o l' that in Org and Markdown. The same
key bound without MODE stays as it is everywhere else.

LABEL, a string, is what the key hints show for the key instead of the
command's name: (bind-key \"t h\" 'current-line-mode :map :leader :label
\"toggle current line\"). COMMAND may also be the label and the command
together: '(\"toggle current line\" . current-line-mode). A prefix key is
labelled with COMMAND NIL, its binding left as it is: (bind-key \"t\" nil :map
:leader :label \"toggle\") shows +toggle beside \\`t' after \\`SPC'."
  (let* ((label (or label (and (consp command) (car command))))
         (command (if (consp command) (cdr command) command))
         (symbol (and (or command (null label))
                      (or (command-symbol command) (refuse "No command named ~(~a~)" command)))))
    (dolist (keymap (mode-keymaps map mode))
      (cond ((and (null command) label) (set-key-label keymap keys label))
            (t (define-key keymap keys symbol)
               (when label (set-key-label keymap keys label)))))
    symbol))

(defun tuatara-user:unbind-key (keys &key (map :global) mode)
  "Remove the binding of KEYS in MAP, or in MAP for MODE (see BIND-KEY)."
  (dolist (keymap (mode-keymaps map mode))
    (define-key keymap keys nil)))

(defun tuatara-user:set-face (name &rest attributes)
  "Change face NAME (a keyword such as :comment, :keyword or :csv-column-1) with
ATTRIBUTES. :fg and :bg take a colour (:red, :bright-blue ..., a number 0-255,
or \"#rrggbb\"). :bold :italic :reverse :dim take T or NIL. :underline takes T
\(a straight line), :wave, :dotted, :box (a box round each character), :bar (a
bar before each character, as the cursor's bar) or NIL; a terminal draws a line
for :box and :bar. :underline-colour takes a colour (NIL for the text's).
:inherit names a face. In a window of its own (tuatara --gui), :font names a
font and its weight (\"Adwaita Mono Bold\"), drawn at the window's size. In that
window :height 1.25, 1.5, 2 (up to 3) draws a line beginning in the face that
many rows tall and its letters as wide (an Org headline level's face,
:org-level-1). Attributes not given keep their value. Your settings stay on top
of any theme. Examples: (set-face :comment :fg :cyan), (set-face :spellcheck
:underline :dotted)."
  (apply #'tuatara.display:set-user-face name attributes))

(defun tuatara-user:load-theme (name)
  "Make theme NAME the one in force, for example (load-theme 'ao-light); the
themes are listed by \\[load-theme]. Your own set-face settings stay on top.
The desktop's light or dark style is not followed after it."
  (choose-theme name))

(defmacro tuatara-user:define-theme (name doc &body settings)
  "Define a theme called NAME, said by DOC, that \\[load-theme] lists and
\(load-theme 'NAME) puts in force. The simplest starts from a theme and gives
some of its roles colours of their own: (define-theme my-ao \"Ao on black.\"
:faces-from ao-dark :palette ((ground \"#000000\"))). :palette gives roles
their colours (a role may name another role); :faces-from takes another
theme's faces, coloured by this palette, the roles it does not give from that
theme's; then face settings such as (:comment :fg comment :italic t), :fg and
:bg taking a role or a colour. The roles of ao-dark and ao-light are listed in
lisp/theme.lisp."
  `(tuatara.display:define-theme ,name ,doc ,@settings))

(defparameter *starter-config* (data-file-text "init.lisp")
  "The init file written the first time the editor runs without one: every
setting commented out, each with what it does, but for the tabs some languages'
own tools require (Make, gofmt), set there so that taking them away is taking
a line away.")

(defun write-starter-config (path)
  "Write *STARTER-CONFIG* to PATH as a new file, making its directory where
writing is not refused (TUATARA.IO:ENSURE-DIRECTORIES); a file there already,
or a link, is never touched. True when written; NIL when not, and why as a
second value when it could not be."
  (handling-errors-reported ("writing the starter init file ~a" path)
      (unless (tuatara.io:path-kind path :follow nil)
        (tuatara.io:ensure-directories path)
        ;; made new or not at all: a link there, even one leading nowhere, is never written through
        (tuatara.io:write-new-file path *starter-config* :mode #o600)
        t)
    (error (e) (values nil (princ-to-string e)))))

(defvar *init-file-stop* nil
  "Where the init file went wrong when it was last read, (LINE . WHY): where its
reading stopped, else the first line that failed, or was not UTF-8; NIL when all
of it was read and nothing failed. *INIT-FILE-OUTCOME* says which it was.")

(defun start-bare ()
  "Have the editor start without the init file, so without packages, and with a
state directory of its own, new and empty, in bare-state/ in the cache
directory. This session holds the directory (MAKE-OWNED-DIRECTORY), and it is
deleted when the editor ends, once the last of what is kept has been written
\(FINISH-STATE-WRITES). What the editor keeps between sessions (the files
visited lately, the session, auto-saved text, bookmarks) is neither read nor
written, so that nothing of the real state is changed or lost. The directories
of earlier bare starts, left behind by sessions that ended, are deleted
\(FORGET-ABANDONED-DIRECTORIES). Where the cache directory cannot be written, the
directory is one in memory, and where none can be made there either, that is
refused in words (TUATARA.RUNTIME:REFUSE), naming the places tried. The
configuration directory (snippets, templates) is read as always. Call it before
the editor starts."
  (multiple-value-bind (directory lock)
      (handler-case
          ;; there is no init file to wait for, which could say that the cache directory is evidence
          (let ((tuatara.io:*own-directories-held-back* nil))
            (forget-abandoned-directories "bare-state/")
            (make-owned-directory "bare-state/"))
        (tuatara.io:file-system-error ()
          (handler-case (make-owned-directory "bare-state/" :in-memory t)
            (tuatara.io:file-system-error (condition)
              (refuse "-Q needs a directory for this session, and none can be made in ~a, ~{~a~^ or ~}: ~a"
                      (abbreviated-path (tuatara.io:native (tuatara.io:cache-directory :name-only t)))
                      (memory-bases) (tuatara.io:file-system-error-reason condition))))))
    (setf *config-file* (tuatara.io:path-join directory "no-init-file.lisp")
          tuatara-user:*state-directory* directory
          *bare-state-directory* (cons directory lock))))

(defun say-started-bare ()
  "Say that the editor started without its init file and packages, with state of its
own, or, where the cache directory cannot be written, that nothing is kept."
  ;; its name alone: asked for, the directory would be made
  (let ((cache (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory :name-only t)))))
    (message "Started with -Q: no init file, no packages, and ~:[nothing kept, as ~a cannot be written~;~
              what is kept between sessions kept apart~]"
             (uiop:string-prefix-p cache (car *bare-state-directory*)) (abbreviated-path cache))))

(defparameter *renamed-settings*
  '(("*EXPORT-TRUSTED-FOLDERS*" . "*untrusted-directories* decides where a note's export takes files from")
    ("*EXPORT-TRUSTED-DIRECTORIES*" . "*untrusted-directories* decides where a note's export takes files from")
    ("*SAFE-DIRECTORIES*" :into tuatara-user:*untrusted-directories*)
    ("*EVIDENCE-FOLDERS*" . tuatara-user:*evidence-directories*)
    ("*CODE-FILES-MAKE-FOLDERS*" . tuatara-user:*code-files-make-directories*)
    ("*FOLDER-TREE-DEPTH-LIMIT*" . tuatara-user:*directory-tree-depth-limit*)
    ("*TRUSTED-PROJECTS*" . "*untrusted-directories* decides which projects are trusted")
    ("*LSP-TRUSTED-PROJECTS*" . "*untrusted-directories* decides which projects are trusted")
    ("*SAVE-PLACE-MODE*" . tuatara-user:*remember-places*)
    ("*SAVE-PLACE-LIMIT*" . tuatara-user:*remembered-places-limit*)
    ("*DEBUG-ON-ERROR*" . tuatara-user:*backtrace-on-error*)
    ("*MESSAGE-LOG-MAX*" . tuatara-user:*messages-kept*)
    ("*KILL-RING-MAX*" . tuatara-user:*kill-ring-length*)
    ("*KILL-RING-MAX-SIZE*" . tuatara-user:*kill-ring-octets*)
    ("*MARK-RING-MAX*" . tuatara-user:*mark-ring-length*)
    ("*SHOW-PAREN-MODE*" . tuatara-user:*show-matching-bracket*)
    ("*BLINK-MATCHING-PAREN*" . tuatara-user:*say-matching-bracket*)
    ("*ELECTRIC-PAIR-MODE*" . tuatara-user:*auto-close-mode*)
    ("*ELECTRIC-PAIR-TYPING*" . tuatara-user:*auto-close-delimiters*)
    ("*ELECTRIC-PAIR-SAFE-EXCLUSIONS*" . tuatara-user:*auto-close-safe-exclusions*)
    ("*INDENT-TABS-MODE*" . tuatara-user:*indent-with-tabs*)
    ("*TAB-ALWAYS-INDENT*" . tuatara-user:*tab-key-action*)
    ("*GLOBAL-HL-LINE-MODE*" . tuatara-user:*global-current-line-mode*)
    ("*HL-LINE-MODES*" . tuatara-user:*current-line-modes*)
    ("*GLOBAL-CURSOR-COLUMN-MODE*" . tuatara-user:*global-current-column-mode*)
    ("*CURSOR-COLUMN-MODES*" . tuatara-user:*current-column-modes*)
    ("*SORT-FOLD-CASE*" . tuatara-user:*sort-ignores-case*)
    ("*DEFAULT-DIRECTORY*" . tuatara-user:*no-file-directory*))
  "Settings renamed or taken away before Tuatara 1.0, each (OLD-NAME . SETTING)
for one renamed, (OLD-NAME :INTO SETTING) for one taken away whose list is
added to SETTING, or (OLD-NAME . WORDS) for one taken away, WORDS saying what
decides instead: an init file that still sets or changes one by its old name
has its value given to the setting, added to it, or is told the setting is
gone, and is read on (LEND-RENAMED-SETTINGS, CARRY-RENAMED-SETTINGS). Only a
setting whose values made Tuatara more careful is added to its successor;
those that trusted more are let go.")

;; an init file setting an old name is compiled without a warning of an undefined variable
(dolist (renamed *renamed-settings*)
  (proclaim `(special ,(intern (car renamed) :tuatara-user))))

(defun lend-renamed-settings ()
  "Give each old name of *RENAMED-SETTINGS* its setting's value, so that an
init file may read it or add to it by that name, as by (push ... OLD-NAME); a
setting taken away, NIL. Each old name, what it became (its entry's rest)
and the value lent, for CARRY-RENAMED-SETTINGS."
  (loop for (old . new) in *renamed-settings*
        for symbol = (intern old :tuatara-user)
        collect (list symbol new (setf (symbol-value symbol) (and (symbolp new) (symbol-value new))))))

(defun added-entries (list given)
  "LIST with the entries of GIVEN (a list, or one entry) it lacks added at its
end, compared by EQUAL."
  (append list (remove-if (lambda (entry) (member entry list :test #'equal)) (if (listp given) given (list given)))))

(defun carry-renamed-settings (lent)
  "Give each setting the init file changed by its old name that value, and say
which name to write there instead; when the file set the setting by its new
name too, add the entries the old name has that the new lacks where either
holds entries, else keep the new name's value, and say so (a new name given the
value it already had cannot be told from one left alone, and counts as not
set); add what it gave a setting taken away into its successor, and say so; or
say that a setting it changed is gone and what decides instead. LENT is what
LEND-RENAMED-SETTINGS lent before the file was read; the old names are then let
go. A value the setting does not take is put back, and said
\(PUT-BACK-MISFIT-SETTINGS)."
  (let ((settings (settings-snapshot)))
    (loop for (symbol new value) in lent
          for name = (string-downcase (symbol-name symbol))
          when (and (boundp symbol) (not (eq (symbol-value symbol) value)))
            do (cond ((and (symbolp new) (eq (symbol-value new) value))
                      (setf (symbol-value new) (symbol-value symbol))
                      (message "Your init file sets ~a, now called ~(~a~): its value is used; rename it there"
                               name (symbol-name new)))
                     ((and (symbolp new) (listp (symbol-value new)) (listp (symbol-value symbol))
                           (or (consp (symbol-value new)) (consp (symbol-value symbol))))
                      ;; set by both names: what the old name has that the new one lacks is added
                      (setf (symbol-value new) (added-entries (symbol-value new) (symbol-value symbol)))
                      (message "Your init file sets both ~a and ~(~a~): the entries of the first are added to ~
                                the second; move them there"
                               name (symbol-name new)))
                     ((symbolp new)
                      (message "Your init file sets both ~a and ~(~a~): the value of the second is used; take ~
                                the first out there"
                               name (symbol-name new)))
                     ((stringp new)
                      (message "Your init file sets ~a, which is gone: ~a; take it out there" name new))
                     (t
                      (let ((into (second new)) (given (symbol-value symbol)))
                        (setf (symbol-value into) (added-entries (symbol-value into) given))
                        (message "Your init file sets ~a, which is gone: its entries are added to ~(~a~); ~
                                  move them there"
                                 name (symbol-name into)))))
             (makunbound symbol))
    (dolist (words (put-back-misfit-settings settings))
      (message "Your init file: ~a" words)
      (note-init-file-failure 1 words :kind :value))))

(defvar *init-file-outcome* nil
  "How reading the init file went as the editor started: :READ; :NONE when there
is none; (:ERROR . WHY) when it was read but something in it failed, WHY the
first; (:STOPPED . WHY) when it could not be read to its end; (:UNREAD . WHY)
when there is one that could not be read at all; NIL before the editor has
looked for it.")

(defun init-file-line ()
  "The line the init file went wrong on (*INIT-FILE-STOP*), as lines are
numbered for you."
  (line-said (car *init-file-stop*)))

(defun init-file-trouble ()
  "What went wrong with the init file as the editor started, in words that go on
from \"The init file \": that it was not read, or not to its end, or which line
failed, and why; NIL when nothing did."
  (when *init-file-stop*
    (let ((why (cdr *init-file-stop*)))
      (case (and (consp *init-file-outcome*) (car *init-file-outcome*))
        (:unread (format nil "was not read: ~a" why))
        (:error (format nil "went wrong on line ~d: ~a" (init-file-line) why))
        (t (format nil "was not read to its end (line ~d: ~a)" (init-file-line) why))))))

(defvar *init-form-line* nil
  "The line, from 1, the form of the init file being evaluated begins on; NIL
while none is.")

(defparameter *directories-settings*
  '((tuatara-user:*evidence-directories* tuatara-user::*evidence-folders*)
    (tuatara-user:*untrusted-directories* tuatara-user::*safe-directories*))
  "The settings that say which directories hold evidence or are not trusted, each
with the name it had before.")

(defvar *unsettled-directories* '()
  "What of the init file could have set one of *DIRECTORIES-SETTINGS* and did not
run to its end (DIRECTORIES-KNOWN-P), each (SETTING . FORMS): FORMS those of a
load-package's :init or :config not run yet, the INIT-FILE-FAILURE of a package
that did not load and may yet, NIL for what failed or was given up.")

(define-record (init-file-failure (:constructor make-init-file-failure (line why how kind form detail package))
                              (:copier nil))
  "One thing that went wrong with the init file, for the buffer that tells of it
\(INIT-FILE-REPORT)."
  (line 1 :documentation "The line it is on, from 1.")
  (why "" :documentation "Why, in words.")
  (how :error :documentation "How the reading went on, as *INIT-FILE-OUTCOME* has it: :ERROR, :STOPPED or :UNREAD.")
  (kind nil :documentation "What there is to do about it (INIT-FILE-ADVICE), or NIL.")
  (form nil :documentation "What failed: a text, the file's own lines, or a form; NIL when not known.")
  (detail nil :documentation "What KIND's advice needs besides, or NIL.")
  (package nil :documentation "The name of the package that did not load, when that is what went wrong, or NIL."))

(defvar *init-file-failures* '()
  "Each thing that went wrong with the init file, an INIT-FILE-FAILURE, the latest
first, *INIT-FILE-FAILURES-MOST* of them at most, and the one that stopped the
reading besides.")

(defvar *init-file-failures-not-kept* 0
  "How many things that went wrong with the init file came after
*INIT-FILE-FAILURES-MOST* were kept, and are counted only.")

(defparameter *init-file-failures-most* 50
  "The most failures of the init file kept to be shown; *Messages* has every one.")

(defun form-part-p (form test &key outside)
  "True when TEST, a function of a part of FORM and whether it stands first in a
list, as what is called does, is true of a part that is no list. The parts of a
list that begins with the symbol OUTSIDE, when given, are not looked at."
  (let ((left (list (cons form nil))))
    ;; a form may be a list that leads back into itself
    (loop repeat 100000
          while left
          do (destructuring-bind (part . place) (pop left)
               (cond ((and outside (consp part) (eq (car part) outside) (not (eq place :rest))))
                     ((consp part)
                      (push (cons (cdr part) :rest) left)
                      (push (cons (car part) (if (eq place :rest) nil :first)) left))
                     ((and part (funcall test part (eq place :first))) (return t)))))))

(defun protecting-form-p (form &key (names (reduce #'append *directories-settings*)) outside)
  "True when FORM, of the init file, names one of NAMES, those of the settings that
say which directories hold evidence or are not trusted unless given, or loads
another file, which may; OUTSIDE as FORM-PART-P takes it."
  (form-part-p form (lambda (part first)
                      (declare (ignore first))
                      (or (eq part 'load) (member part names)))
               :outside outside))

(defun directories-setting-form-p (form setting &key outside)
  "True when evaluating FORM, of the init file, could set SETTING, one of
*DIRECTORIES-SETTINGS*: it names it (PROTECTING-FORM-P), evaluates what it works
out, or calls what the init file defines itself. With OUTSIDE, as FORM-PART-P takes
it, FORM was evaluated: a name that stands for no function by now, as one LET
binds, was no call."
  (or (protecting-form-p form :names (assoc setting *directories-settings*) :outside outside)
      (form-part-p form (lambda (part first)
                          (and first (symbolp part)
                               (or (member part '(eval require funcall apply set))
                                   (and (or (null outside) (fboundp part))
                                        (eq (symbol-package part) (find-package :tuatara-user))
                                        (eq :internal
                                            (nth-value 1 (find-symbol (symbol-name part) :tuatara-user)))))))
                   :outside outside)))

(defun note-unsettled-directories (form &key waiting (why "") failure)
  "Keep that FORM, of the init file, failed, for WHY, words, or with WAITING, that
it is forms still to run (SETTLE-DIRECTORIES), for each setting it could have
set of those that name directories (DIRECTORIES-KNOWN-P). FORM :UNKNOWN is one
not known, which could have set any. FAILURE, an INIT-FILE-FAILURE, is one that
may be mended, and is settled then."
  (loop for (setting) in *directories-settings*
        when (or (eq form :unknown)
                 (directories-setting-form-p form setting)
                 (search (string-downcase (symbol-name setting)) why))
          do (push (cons setting (if waiting form failure)) *unsettled-directories*)))

(defvar *load-package-gave-nil* nil
  "True once a load-package evaluated in the form of the init file being evaluated
gave NIL (EVALUATE-FORM-OF-INIT-FILE), as what loads later or not at all does.")

(defun evaluate-form-of-init-file (form line)
  "Evaluate FORM, which stands on LINE of the init file or in a load-package there.
When a load-package in it gives NIL, what else FORM holds may hang on that and not
have run, so a setting saying which directories hold evidence or are not trusted
that it could have set outside that load-package is not known (DIRECTORIES-KNOWN-P),
which is said. The forms of a progn count each by itself. With LINE NIL, for one
evaluated elsewhere, nothing is kept."
  (if (and (consp form) (eq (car form) 'progn))
      (let ((value nil))
        (dolist (part (cdr form) value) (setf value (evaluate-form-of-init-file part line))))
      (let ((*load-package-gave-nil* nil))
        (prog1 (eval form)
          (when (and *load-package-gave-nil* line)
            (let ((hanging (loop with own = (form-part-p form (lambda (part first)
                                                                (declare (ignore first))
                                                                (eq part 'tuatara-user:load-package)))
                                 for names in *directories-settings*
                                 ;; a load-package run by a file or function the form calls: only what FORM names
                                 when (if own
                                          (directories-setting-form-p form (first names)
                                                                      :outside 'tuatara-user:load-package)
                                          (form-part-p form (lambda (part first)
                                                              (declare (ignore first))
                                                              (member part names))))
                                   collect (first names))))
              (dolist (setting hanging) (push (cons setting nil) *unsettled-directories*))
              (when hanging
                (message "The evidence directories and untrusted directories line ~d of your init file sets may not ~
                          be known: a package named there is not loaded yet; set them in its :config, or in a form ~
                          of their own"
                         (line-said line)))))))))

(defun settle-directories (forms)
  "Keep that FORMS, noted as still to run (NOTE-UNSETTLED-DIRECTORIES), ran, or
that they, an INIT-FILE-FAILURE noted so, are mended."
  (when forms
    (setf *unsettled-directories* (remove forms *unsettled-directories* :key #'cdr :test #'eq))))

(defun note-init-file-failure (line why &key (how :error) form text kind detail package)
  "Keep that the init file went wrong at LINE, from 1, for WHY, words, whoever dealt
with the error: the first failure (*INIT-FILE-OUTCOME*, *INIT-FILE-STOP*), or,
with HOW :STOPPED or :UNREAD, where its reading stopped; and all of them
\(*INIT-FILE-FAILURES*), KIND and DETAIL being what its advice goes by. FORM is
what failed, shown as TEXT, the file's own lines, when given; when it may say
which directories hold evidence or are not trusted (PROTECTING-FORM-P), that is
said too. PACKAGE names the package that did not load, when that is what went
wrong: the failure is forgotten once it loads (FORGET-PACKAGE-INIT-FAILURES)."
  (when (or (atom *init-file-outcome*) (not (eq how :error)))
    (setf *init-file-outcome* (cons how why)
          *init-file-stop* (cons line why)))
  (let ((failure (make-init-file-failure line why how kind (or text form) detail package)))
    (if (or (< (length *init-file-failures*) *init-file-failures-most*) (not (eq how :error)))
        (push failure *init-file-failures*)
        (incf *init-file-failures-not-kept*))
    (note-unsettled-directories form :why why :failure (and package failure)))
  (when (protecting-form-p form)
    (message "The evidence directories and untrusted directories line ~d of your init file sets may not be known"
             (line-said line))))

(defun forget-package-init-failures (name)
  "Forget that the package NAME did not load, as it has now: of the failures of
the init file those that say so, and with the last of them what the mode line
says (*INIT-FILE-OUTCOME*); the first one left is told in their place. What
failed in its :init or :config, and what ended the reading, stays. Nothing is
forgotten when none kept would be left and more came that were not
\(*INIT-FILE-FAILURES-NOT-KEPT*)."
  (flet ((mended-p (failure) (equal name (init-file-failure-package failure))))
    (let* ((left (remove-if #'mended-p *init-file-failures*))
           (first (first (last left))))
      (when (and (some #'mended-p *init-file-failures*) (or left (zerop *init-file-failures-not-kept*)))
        (dolist (failure *init-file-failures*)
          (when (mended-p failure) (settle-directories failure)))
        (setf *init-file-failures* left)
        (when (eq :error (car (alexandria:ensure-list *init-file-outcome*)))
          (setf *init-file-outcome* (if first (cons :error (init-file-failure-why first)) :read)
                *init-file-stop* (and first (cons (init-file-failure-line first) (init-file-failure-why first)))))
        (renew-init-file-report)
        ;; the mode line of every buffer
        (incf *display-generation*)))))

(defun directories-known-p (&optional (setting 'tuatara-user:*evidence-directories*))
  "True when SETTING, one of *DIRECTORIES-SETTINGS*, *EVIDENCE-DIRECTORIES* unless
given, is known to be as the init file has it: the file was read to its end, or
there is none, and nothing in it that could have set it
\(DIRECTORIES-SETTING-FORM-P) failed, was given up or has still to run, a
load-package's :init and :config included. One that never names it is known too."
  (and (or (member *init-file-outcome* '(:read :none))
           (and (consp *init-file-outcome*) (eq :error (car *init-file-outcome*))))
       (not (assoc setting *unsettled-directories*))))

(defun init-file-mode-line (editor buffer)
  "Mode line function, just before the buffer's name, in every buffer: Init file
not read, Init file not read to its end, or Init file: a line failed, in
:mode-line-state-failed. It stays until the editor is started again with the
file mended, since the settings that were not read do not hold until then; but
where all that failed was packages that did not load, until they have
\(FORGET-PACKAGE-INIT-FAILURES)."
  (declare (ignore editor buffer))
  (when (consp *init-file-outcome*)
    (list (ecase (car *init-file-outcome*)
            (:unread " Init file not read ")
            (:stopped " Init file not read to its end ")
            (:error " Init file: a line failed "))
          :mode-line-state-failed)))

(defun init-file-trouble-echoed ()
  "What the echo area says of what went wrong with the init file: the key showing
the whole of it, in *Messages*, then the reason, then what does not hold, so that
a narrow window cuts off what matters least; NIL when nothing went wrong."
  (when (consp *init-file-outcome*)
    ;; some reasons end in a full stop of their own
    (let ((why (string-right-trim "." (cdr *init-file-stop*)))
          (key (substitute-command-keys "\\[view-echo-area-messages]")))
      (ecase (car *init-file-outcome*)
        (:unread (format nil "Init file not read (~a): ~a; evidence directories not known" key why))
        (:stopped (format nil "Init file read to line ~d only (~a): ~a; what follows is not known"
                          (init-file-line) key why))
        (:error (format nil "Init file, line ~d (~a): ~a; what it sets may not hold" (init-file-line) key why))))))

(defun echo-init-file-trouble ()
  "Show in the echo area what went wrong with the init file, once the rest of the
start has said what it has to."
  (let ((words (init-file-trouble-echoed)))
    (when words (echo "~a" words))))

(defun say-init-file-unread (file why &key kind detail)
  "Say that the init file FILE is there but was not read, and WHY, so that none
of its settings hold, KIND and DETAIL being what its advice goes by; kept for \\[self-check] and the mode line
\(*INIT-FILE-OUTCOME*), and so that no package counts as unused
\(*INIT-FILE-STOP*)."
  (note-init-file-failure 1 why :how :unread :kind kind :detail detail)
  (message "Your init file was not read: ~a. None of the settings in ~a hold: evidence directories are not known, ~
            nor untrusted directories it adds, and files there are opened as any others"
           why (abbreviated-path file)))

(defun init-form-failure-words (failure)
  "FAILURE, an error met reading or evaluating a form of the init file, or words,
in words on one line, without the text stream Lisp's reader names or a text a
variable marked secret holds (TUATARA.RUNTIME:SECRETS-HIDDEN)."
  (let ((words (tuatara.runtime:secrets-hidden (if (stringp failure) failure (princ-to-string failure)))))
    (tuatara.text:one-line
     (string-trim " " (cl-ppcre:regex-replace-all "\\s+" (cl-ppcre:regex-replace "(?s)\\s*Stream: #<.*\\z" words "")
                                                  " ")))))

(defun init-file-refusal (path condition)
  "Why the init file at PATH, a native name, could not be read, CONDITION being
the error met, in words; where a link there leads when it is one."
  (let ((link (tuatara.runtime:ignoring-errors-reported ("reading the link ~a" path)
                (and (eq :symlink (tuatara.io:path-kind path :follow nil)) (sb-posix:readlink path))))
        (why (if (typep condition 'tuatara.io:file-system-error)
                 (tuatara.io:file-system-error-reason condition)
                 (tuatara.runtime:failure-words condition :said t))))
    (tuatara.text:one-line (format nil "~@[it is a link to ~a: ~]~a" link why))))

(defun init-file-text (path)
  "The text of the init file at PATH, read as UTF-8, a byte-order mark at its
start read as a space; as a second value the line, from 1, of the first octet
that is not UTF-8, each such read as ?, or NIL when there is none, and as a
third its place among the octets, from 1. A FILE-SYSTEM-ERROR when it cannot be
read."
  (let* ((text (tuatara.text:octets-string (tuatara.io:file-octets path)))
         (raw (position-if (lambda (c) (tuatara.text:raw-byte-code-p (char-code c))) text))
         (octet (and raw (1+ (tuatara.text:string-octet-length (subseq text 0 raw))))))
    (when (and (plusp (length text)) (char= (char text 0) (code-char #xFEFF)))
      (setf text (concatenate 'string " " (subseq text 1))))
    (if raw
        (values (substitute-if #\? (lambda (c) (tuatara.text:raw-byte-code-p (char-code c))) text)
                (1+ (count #\Newline text :end raw))
                octet)
        (values text nil))))

(defun init-file-there-p (path)
  "True when something stands at PATH, a native name, for the init file: a link
wherever it leads, and what cannot be looked at, which reading it then says."
  (handler-case (and (tuatara.io:path-stamp path :follow nil) t)
    (tuatara.io:file-system-error () t)))

(defun start-config-said (file)
  "Write the starter init file to FILE (WRITE-STARTER-CONFIG) and say so, or why
not. True when it was written."
  (multiple-value-bind (written why) (write-starter-config file)
    (cond (written (message "Wrote a starter init file: ~a" (abbreviated-path file)))
          (why (message "No starter init file written at ~a: ~a" (abbreviated-path file) why)))
    written))

(defun load-user-config ()
  "Load the init file if it exists, in the TUATARA-USER package, form by form
\(READ-INIT-FILE), how long that took said in *Messages*
\(READ-INIT-FILE-TIMED), then the packages it loads with their times
\(CALL-WITH-START-PACKAGES); an error in it is said and the rest is read, a
setting given a value it does not take among them (READ-INIT-FILE); a
setting set by its old name is carried over (LEND-RENAMED-SETTINGS). The
first time the editor runs without an init file of its own (*CONFIG-FILE*
NIL: not a test's), a starter is written there first (START-CONFIG-SAID). One
that is there but cannot be read, for whatever reason, a drive that does not
answer (DRIVE-ANSWERS-P) among them, is said (SAY-INIT-FILE-UNREAD), and the
editor starts without it. True when all of it was read and nothing in it
failed."
  (let* ((file (config-file)) (path (tuatara.io:native file)))
    (setf *init-file-outcome* :none
          *init-file-failures* '()
          *init-file-failures-not-kept* 0
          *unsettled-directories* '())
    (cond ((not (drive-answers-p path))
           (say-init-file-unread file (format nil "its drive did not answer in ~d seconds; start Tuatara again once ~
                                                   it does"
                                              *drive-answer-seconds*)
                                 :kind :drive))
          ((or (init-file-there-p path) (and (null *config-file*) (start-config-said file)))
           (let ((*package* (find-package :tuatara-user))
                 (lent (lend-renamed-settings)))
             (setf *init-file-outcome* :read
                   *init-file-stop* nil)
             (tuatara.packages:call-with-start-packages (lambda () (read-init-file-timed file)))
             (carry-renamed-settings lent))))
    (eq *init-file-outcome* :read)))

(defun read-init-file-timed (file)
  "Read the init file FILE (READ-INIT-FILE), then say in *Messages* alone how
long it took, the packages loaded meanwhile included, so that an error in it
stays on the echo row; nothing more is said of one that could not be read."
  (let ((start (get-internal-real-time)))
    (when (read-init-file file)
      (log-message (format nil "Read ~a in ~,1f ms" (abbreviated-path file)
                           (tuatara.runtime:milliseconds-since start))))))

;;; A form that takes long

(defparameter *init-form-patience* 2
  "The seconds a form of the init file may take before that is said, and \\`C-g'
gives the form up.")

(defvar *init-form-watched* nil
  "While the init file is read (CALL-WATCHING-INIT-FORMS), a list whose first is
the form being read or evaluated (an INIT-FORM), NIL between forms; NIL
otherwise.")

(define-condition init-form-given-up (error) ()
  (:report "it was given up with C-g")
  (:documentation "Signalled for a form of the init file you gave up with \\`C-g'."))

(defun init-form-failure-kind (failure)
  "What there is to do about FAILURE, an error met in a form of the init file
\(INIT-FILE-ADVICE): :GIVEN-UP, :UNCLOSED, :NAME for a package, a function or a
variable that is not there, or NIL."
  (typecase failure
    (init-form-given-up :given-up)
    (end-of-file :unclosed)
    ((or package-error sb-int:simple-reader-package-error undefined-function unbound-variable) :name)))

(defun take-waiting-quits ()
  "Read every \\`C-g' waiting to be read, the other keys kept
\(PENDING-QUIT-P); true when there was one."
  (plusp (loop repeat 64 while (pending-quit-p *editor*) count t)))

(defparameter *init-form-stuck-seconds* 5
  "The seconds a form of the init file that was named may stay where \\`C-g'
cannot give it up, in a C function, before that is said.")

(define-record (init-form (:constructor make-init-form (line)) (:copier nil))
  "A form of the init file being read or evaluated, as it is watched
\(CALL-WATCHING-INIT-FORMS)."
  (line 1 :documentation "The line it begins on, from 1.")
  (since (get-internal-real-time) :documentation "When it was begun, an internal real time.")
  (named nil :documentation "When it was named on the screen, or NIL.")
  (reached nil :documentation "When Lisp code of it was last interrupted, or NIL.")
  (stuck nil :documentation "True once it was said that it cannot be given up."))

(defun paint-over-empty-screen (editor lock form watched words)
  "Paint WORDS on the first row while EDITOR starts, no window there yet to show
the echo row under, and keep them in *Messages*. Called on the watching thread:
LOCK is held meanwhile, and nothing is done once FORM is no longer the one first
in WATCHED. True when they were painted."
  (sb-thread:with-mutex (lock)
    (when (eq form (first watched))
      (let ((frontend (editor-frontend editor)))
        (tuatara.frontend:frontend-begin-frame frontend)
        (tuatara.frontend:frontend-put-row frontend 0 (escape-controls words))
        (tuatara.frontend:frontend-end-frame frontend))
      (log-message words)
      t)))

(defun look-at-init-form (watched form)
  "On the editor's thread, called in the middle of FORM, first in WATCHED and named
on the screen, where it may be left (INTERRUPTED-IN-LISP-P): give it up when
\\`C-g' was typed since; the other keys are kept. A \\`C-g' typed before the form
was named, or typed twice, gives up no other form. Nothing is done while the
form itself waits for a key (EDITOR-BUSY-SECONDS)."
  (let ((quit nil))
    ;; not looked at again while it is
    (setf (first watched) nil)
    (ignoring-errors-reported ("looking at the init file's line ~d" (line-said (init-form-line form)))
      (when (tuatara.runtime:editor-busy-seconds)
        (let ((typed (take-waiting-quits)))
          ;; reached at once after it was named: what waited was typed before
          (setf quit (and typed (or (init-form-reached form)
                                    (> (tuatara.runtime:seconds-since (init-form-named form)) 1/4)))
                (init-form-reached form) (get-internal-real-time)))))
    (when quit (throw form nil))
    (setf (first watched) form)))

(defun interrupt-init-form (editor lock form watched tick)
  "Have the thread EDITOR look at FORM, first in WATCHED (LOOK-AT-INIT-FORM), in the
middle of it, where that runs Lisp code (INTERRUPTED-IN-LISP-P). A form that
waits, for a program it runs or for another thread, is nearly always in the
system's call, back in Lisp for a moment each time it is interrupted: so it is
tried up to 400 times, each a little longer after the last. A thread that does
not answer is asked nothing more; TICK, a function of no arguments, is called
now and then meanwhile. While LOCK is held it is not looked at. NIL once EDITOR
is gone."
  (let ((answer :c))
    (flet ((look-if-safe ()
             (setf answer (if (ignoring-errors-reported ("looking where the init file's form is")
                                (tuatara.runtime:interrupted-in-lisp-p 'call-as-init-form))
                              :lisp
                              :c))
             ;; come late, once another form is read, it looks at none
             (when (and (eq answer :lisp) (eq form (first watched)) (not (sb-thread:mutex-owner lock)))
               (look-at-init-form watched form))))
      (loop for try below 400
            while (and (eq answer :c) (eq form (first watched)))
            do (loop repeat (mod try 200) do (sb-ext:spin-loop-hint))
               (setf answer nil)
               (handler-case (sb-thread:interrupt-thread editor #'look-if-safe)
                 (sb-thread:interrupt-thread-error () (return-from interrupt-init-form nil)))
               (loop repeat 10000 until answer do (sb-ext:spin-loop-hint))
               ;; held where no interrupt comes through: waited for, not asked again
               (loop until (or answer (not (eq form (first watched)))) do (sleep 1/100) (funcall tick))))
    t))

(defun watch-init-forms (editor thread watched words lock ending)
  "On a thread of its own, until the semaphore ENDING is signalled: name the form
first in WATCHED on EDITOR's screen, WORDS, a control string taking its line,
once it takes longer than *INIT-FORM-PATIENCE*, then have \\`C-g' give it up on THREAD, the
editor's (INTERRUPT-INIT-FORM). It is named before THREAD is first interrupted,
so that one that stays in a C function is named too; one that stays there
*INIT-FORM-STUCK-SECONDS* is said to, with how to start without the file."
  (loop until (sb-thread:wait-on-semaphore ending :timeout 1/4)
        do (let ((form (first watched)))
             (when (and form
                        (> (tuatara.runtime:seconds-since (init-form-since form)) *init-form-patience*)
                        ;; not while the form waits for a key
                        (> (or (tuatara.runtime:editor-busy-seconds) 0) *init-form-patience*))
               (flet ((say (control &rest arguments)
                        (paint-over-empty-screen editor lock form watched (apply #'format nil control arguments))))
                 (unless (init-form-named form)
                   (when (say words (line-said (init-form-line form)))
                     (setf (init-form-named form) (get-internal-real-time))))
                 (flet ((say-when-stuck ()
                          (when (and (not (init-form-stuck form))
                                     (tuatara.runtime:editor-busy-seconds)
                                     (> (tuatara.runtime:seconds-since
                                         (or (init-form-reached form) (init-form-named form)))
                                        *init-form-stuck-seconds*))
                            (setf (init-form-stuck form) t)
                            (say "Line ~d cannot be given up yet: wait, or end Tuatara and start tuatara -Q"
                                 (line-said (init-form-line form))))))
                   (when (init-form-named form)
                     (unless (interrupt-init-form thread lock form watched #'say-when-stuck) (return))
                     (say-when-stuck))))))))

(defun call-watching-init-forms (file function)
  "Call FUNCTION, which reads the init file FILE on this thread, the editor's,
and return what it returns; a thread watches meanwhile that no form of it
\(CALL-AS-INIT-FORM) holds the start up without a word (WATCH-INIT-FORMS)."
  (let ((watched (list nil))
        (words (format nil "~a, line ~~d, is taking long: ~a gives that line up, tuatara -Q starts without the file"
                       (cl-ppcre:regex-replace-all "~" (abbreviated-path file) "~~")
                       (substitute-command-keys "\\`C-g'")))
        (editor *editor*)
        (thread sb-thread:*current-thread*)
        (lock (sb-thread:make-mutex :name "tuatara init file words"))
        (ending (sb-thread:make-semaphore :name "tuatara init file read")))
    (tuatara.runtime:note-editor-busy t)
    (when editor
      (tuatara.runtime:make-guarded-thread
       (lambda () (watch-init-forms editor thread watched words lock ending))
       :name "tuatara init file watch"))
    (unwind-protect (let ((*init-form-watched* watched)) (funcall function))
      (setf (first watched) nil)
      (sb-thread:signal-semaphore ending)
      ;; words being painted are painted before the editor paints
      (sb-thread:with-mutex (lock)))))

(defun call-as-init-form (line function)
  "Call FUNCTION, which reads or evaluates the form on LINE, from 1, and return
what it returns; while the init file is read (CALL-WATCHING-INIT-FORMS), an
INIT-FORM-GIVEN-UP when it was given up with \\`C-g'. Forms read inside a form of
the init file are part of that one, which is the one given up."
  (if (or (null *init-form-watched*) (first *init-form-watched*))
      (funcall function)
      (let ((form (make-init-form line)) (values nil) (done nil))
        ;; watched only inside the CATCH, however FUNCTION ends: nothing is thrown to a tag that is gone
        (catch form
          (unwind-protect (progn (setf (first *init-form-watched*) form)
                                 (setf values (multiple-value-list (funcall function))
                                       done t))
            (setf (first *init-form-watched*) nil)))
        (if done
            (values-list values)
            (error 'init-form-given-up)))))

;;; Reading it

(defun next-form-start (text at)
  "Where the next form of TEXT, Lisp, begins at or after AT: past spaces,
line ends, ; comments and #| |# comments."
  (loop with i = at
        while (< i (length text))
        do (let ((c (char text i)))
             (cond ((blank-char-p c) (incf i))
                   ((char= c #\;) (setf i (or (position #\Newline text :start i) (length text))))
                   ((and (char= c #\#) (< (1+ i) (length text)) (char= (char text (1+ i)) #\|))
                    (setf i (nested-comment-end (lambda (j) (if (< j (length text)) (char-code (char text j)) 0))
                                                i (length text))))
                   (t (return i))))
        finally (return i)))

(defun line-said (line)
  "LINE of a text read, counted from 1, as lines are numbered for you
\(*LINE-NUMBER-START*)."
  (user-count-number (1- line) :line))

(defun map-text-forms (text function &key given-up)
  "Read the forms of TEXT, Lisp, one after another, in the package and with
the reader as they are, calling FUNCTION with each and the line it begins on,
from 1. NIL when the whole of TEXT was read; else where reading stopped, as
\(LINE . CONDITION). With GIVEN-UP, a function, a form whose reading you gave up
\(INIT-FORM-GIVEN-UP) is passed over without running what it runs as it is read,
GIVEN-UP called with its line and the condition, and the forms after it are read."
  (let ((at 0) (counted 0) (line 1) (passed-over (list nil)))
    (loop
      ;; the lines counted on from the form before, not from the start each time
      (let ((start (next-form-start text at)))
        (incf line (count #\Newline text :start counted :end start))
        (setf counted start))
      (multiple-value-bind (form next)
          (handling-errors-reported ("reading the form on line ~d" (line-said line))
              (flet ((read-it () (call-as-init-form line (lambda () (read-from-string text nil text :start at)))))
                (handler-case (read-it)
                  (init-form-given-up (e)
                    (unless given-up (error e))
                    (let ((next (let ((*read-suppress* t)) (nth-value 1 (read-it)))))
                      (funcall given-up line e)
                      (values passed-over next)))))
            (serious-condition (e) (return (cons line e))))
        (cond ((eq form text) (return nil))
              ((not (eq form passed-over)) (funcall function form line)))
        (setf at next)))))

(defparameter *init-file-own-variables*
  '(*read-base* *read-default-float-format* *read-eval* *read-suppress*
    *print-array* *print-base* *print-case* *print-circle* *print-escape* *print-gensym* *print-length* *print-level*
    *print-lines* *print-miser-width* *print-pprint-dispatch* *print-pretty* *print-radix* *print-readably*
    *print-right-margin*)
  "The variables of Lisp's reader and printer whose values the init file has to
itself (CALL-AS-INIT-FILE): what it sets them to ends with it.")

(defun call-as-init-file (file function)
  "Call FUNCTION, which reads the init file FILE, in the TUATARA-USER package,
with a readtable of its own and the reader's and the printer's variables
\(*INIT-FILE-OWN-VARIABLES*) its own too, so that what the file changes of
them holds to its end, for the packages it loads as well, and no longer; its
forms are watched for one that takes long (CALL-WATCHING-INIT-FORMS)."
  (let ((*package* (find-package :tuatara-user))
        (*readtable* (copy-readtable))
        (*load-truename* (truename file))
        (*load-pathname* (pathname file))
        ;; a hook's function that fails, a setting a package defines that does not take the value given
        (*problem-noted* (lambda (text)
                           (note-init-file-failure (or *init-form-line* 1) (init-form-failure-words text)))))
    (progv *init-file-own-variables* (mapcar #'symbol-value *init-file-own-variables*)
      (call-watching-init-forms file function))))

(defun evaluate-init-form (form line path fail)
  "Evaluate FORM, on LINE of the init file, whose real native name is PATH, and
note what it defines (NOTE-INIT-FILE-DEFINITION). FAIL, a function of the
line, an error or words, FORM as :FORM, and :KIND :VALUE for a setting's value, is called when it fails, and for
each setting it gave a value it does not take, put back
\(PUT-BACK-MISFIT-SETTINGS)."
  (let ((settings (settings-snapshot)))
    (handling-errors-reported ("the init file's line ~d" (line-said line))
        (progn (let ((*init-form-line* line))
                 (call-as-init-form line (lambda () (evaluate-form-of-init-file form line))))
               (note-init-file-definition form path line))
      ;; running out of stack or heap included
      (serious-condition (e) (funcall fail line e :form form)))
    (dolist (words (put-back-misfit-settings settings))
      (funcall fail line words :kind :value))))

(defun names-given-values (form)
  "The symbols FORM, of the init file, gives values with setf or setq, wherever in
it, in no order and each once."
  (let ((left (list form)) (names '()))
    ;; a form may be a list that leads back into itself
    (loop repeat 100000
          while left
          do (let ((part (pop left)))
               (when (consp part)
                 (when (member (car part) '(setf setq))
                   (loop for rest = (cdr part) then (cddr rest)
                         repeat 1000
                         while (and (consp rest) (consp (cdr rest)))
                         do (when (symbolp (car rest)) (pushnew (car rest) names))))
                 (push (cdr part) left)
                 (push (car part) left))))
    names))

(defun misspelt-settings (form)
  "The names FORM, of the init file, gave a value as if they were settings, each
\(NAME . NEAR), NEAR the settings it is a letter or two from: a name between
asterisks, or near a setting's, that no setting has, no package named begins its
settings with, and no defvar or the like made a variable of your own."
  (loop with settings = (let ((names '()))
                          (do-external-symbols (setting :tuatara-user names)
                            (when (boundp setting) (push (symbol-name setting) names))))
        for symbol in (names-given-values form)
        for name = (symbol-name symbol)
        when (and (eq (symbol-package symbol) (find-package :tuatara-user))
                  (boundp symbol)
                  (eq :unknown (sb-int:info :variable :kind symbol))
                  (not (tuatara.packages:package-setting-name-p name)))
          nconc (let ((near (names-near name settings :also (lambda (setting) (string-trim "*" setting)))))
                  (and (or near (cl-ppcre:scan "\\A\\*.+\\*\\z" name))
                       (list (cons (string-downcase name) (mapcar #'string-downcase near)))))))

(defun init-file-lines (text line)
  "The lines of TEXT from LINE, from 1, on, a few at most, to show where the init
file went wrong: up to the first blank one, or the next that begins a form."
  (with-input-from-string (in text)
    (loop repeat (1- line) do (read-line in nil))
    (format nil "~{~a~^~%~}"
            (loop for i below 6
                  for words = (read-line in nil)
                  while (and words
                             (string/= "" (string-trim '(#\Space #\Tab #\Return) words))
                             (or (zerop i) (char/= #\( (char words 0))))
                  collect words))))

(defun read-init-file (file)
  "Read and evaluate the forms of the init file FILE one by one, with the
reader and printer its own (CALL-AS-INIT-FILE, MAP-TEXT-FORMS): one that fails
is said, with its line and why, the first such kept in *INIT-FILE-OUTCOME*,
and the forms after it are read all the same; text that cannot be read at all
ends the reading, said so, with what is not known then. A setting a form gives
a value it does not take is put back and said the same way, on the form's line,
the other settings it gives kept (EVALUATE-INIT-FORM). A name given a value that
no setting has by the end of the file (MISSPELT-SETTINGS) is said so too. The
first line that is not UTF-8 is said, and what is not is read as ?.
The functions, commands and recorded keys its forms define are noted as
defined in FILE, where help shows them. True once it was read; NIL, and that
said (SAY-INIT-FILE-UNREAD), when it could not be opened or read."
  (multiple-value-bind (text bad-line path octet)
      (handling-errors-reported ("reading the init file ~a" (tuatara.io:native file))
          (multiple-value-bind (text bad-line octet) (init-file-text (tuatara.io:native file))
            (values text bad-line (tuatara.io:native (truename file)) octet))
        (serious-condition (e)
          (say-init-file-unread file (init-file-refusal (tuatara.io:native file) e)
                                :kind (and (typep e 'tuatara.io:file-system-error)
                                           (eql sb-posix:eacces (tuatara.io:file-system-error-errno e))
                                           :permission))
          (return-from read-init-file nil)))
    (flet ((fail (line e &key (how :error) form (kind (init-form-failure-kind e)) detail)
             (let ((why (init-form-failure-words e)))
               (message "Error in line ~d: ~a (~a)" (line-said line) why
                        (abbreviated-path (tuatara.io:native file)))
               (note-init-file-failure line why :how how :form form :text (init-file-lines text line)
                                                :kind kind :detail detail))))
      (when bad-line
        (fail bad-line "it is not UTF-8 text there; what is not is read as ?" :kind :encoding :detail octet))
      (call-as-init-file file
                         (lambda ()
                           (let* ((read '())
                                  (stopped (map-text-forms text (lambda (form line)
                                                                 (push (cons line form) read)
                                                                 ;; a name in it may have been read with a ? in it
                                                                 (when (and bad-line (protecting-form-p form))
                                                                   (note-unsettled-directories form))
                                                                 (evaluate-init-form form line path #'fail))
                                                          :given-up (lambda (line e)
                                                                      ;; what the form was is not known
                                                                      (note-unsettled-directories :unknown)
                                                                      (fail line e)))))
                             (when stopped
                               (fail (car stopped)
                                     (if (typep (cdr stopped) 'end-of-file)
                                         "a bracket or a quote is not closed"
                                         (cdr stopped))
                                     :how :stopped :kind (init-form-failure-kind (cdr stopped))))
                             ;; a package loaded further down may have defined it
                             (loop for (line . form) in (reverse read)
                                   do (loop for (name . near) in (misspelt-settings form)
                                            do (fail line
                                                     (format nil "~a is no setting~@[: did you mean ~{~a~^ or ~}?~]"
                                                             name near)
                                                     :form form :kind :setting)))
                             (when stopped
                               (message "Your init file was not read past line ~d: evidence directories and untrusted ~
                                         directories set from there on are not known"
                                        (line-said (car stopped)))))))
      t)))
