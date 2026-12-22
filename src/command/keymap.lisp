;;;; src/command/keymap.lisp --- Keymaps with parents and prefix keys.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.command)

(define-record (keymap (:constructor %make-keymap (name %parent)) (:copier nil))
  "A keymap: bindings from key specs to commands (symbols) or nested keymaps
for prefix keys, with an optional parent consulted for keys not bound here
\(KEYMAP-PARENT), and an optional DEFAULT, the command typing runs for any
key bound neither here nor in its parents, the keymaps after it never looked
at (KEYMAPS-LOOKUP)."
  (name nil :read-only t :documentation "The name of KEYMAP, for help.")
  (%parent nil :type (or null keymap) :documentation "KEYMAP's parent, set through (SETF KEYMAP-PARENT) alone.")
  (table (make-hash-table :test 'equal) :type hash-table :read-only t
         :documentation "The hash table of KEYMAP's own bindings.")
  (default nil :type symbol :documentation "The command KEYMAP runs for a key it and its
parents do not bind, or NIL."))

(defconstant +key-open+ (code-char #xFDD0)
  "The mark before a key written into a text (a Unicode noncharacter, found in
no real text).")

(defconstant +key-close+ (code-char #xFDD1)
  "The mark after a key written into a text.")

(defun key-mark-p (char)
  "True for the marks round a key written into a text (+KEY-OPEN+, +KEY-CLOSE+)."
  (or (char= char +key-open+) (char= char +key-close+)))

(defvar *keymaps-generation* 0
  "A count that goes up each time a key is bound or a parent given, so that
what is worked out from the keymaps (WHERE-IS, SUBSTITUTE-COMMAND-KEYS) is
kept until they change.")

(defvar *keymaps-lock* (sb-thread:make-mutex :name "keymaps")
  "Held while a keymap's bindings change or are walked (MAP-KEYMAP-BINDINGS),
so that work on another thread reads them whole.")

(defmacro with-keymaps-held (&body body)
  "Run BODY holding *KEYMAPS-LOCK*: no binding changes meanwhile."
  `(sb-thread:with-recursive-lock (*keymaps-lock*) ,@body))

(declaim (inline keymap-parent))
(defun keymap-parent (keymap)
  "The keymap consulted when a key is not bound in KEYMAP."
  (keymap-%parent keymap))

(defun (setf keymap-parent) (parent keymap)
  "Make PARENT the keymap consulted when a key is not bound in KEYMAP. Setting
the parent it has already changes nothing. Refused when KEYMAP is PARENT or
one of its parents, which no lookup would come out of."
  (with-keymaps-held
    (loop for above = parent then (keymap-%parent above)
          while above
          when (eq above keymap)
            do (refuse "~a would be its own parent" (or (keymap-name keymap) "The keymap")))
    (unless (eq parent (keymap-%parent keymap))
      (incf *keymaps-generation*)
      (setf (keymap-%parent keymap) parent))
    parent))

(defun make-keymap (&key name parent)
  "Return an empty keymap called NAME whose unbound keys fall through to PARENT."
  (%make-keymap name parent))

(defvar *key-labels* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The labels keys are given (SET-KEY-LABEL), by keymap: for each, a table of
key spec to the label the key hints show for that key.")

(defun prefix-keymap (keymap spec &key replace)
  "The keymap the prefix key SPEC of KEYMAP leads to, made and bound to SPEC
when SPEC is unbound. A key bound to something else is bound to a new keymap
instead with REPLACE, else that is an error. Called with the keymaps held
\(WITH-KEYMAPS-HELD)."
  (let ((next (gethash spec (keymap-table keymap))))
    (cond ((keymap-p next) next)
          ((and next (not replace))
           (refuse "~a is bound to ~(~a~), not a prefix key" (tuatara.frontend:key-description spec) next))
          (t (bind-spec keymap spec (make-keymap :name (tuatara.frontend:key-description spec)))))))

(defun bind-spec (keymap spec binding)
  "Bind the key SPEC of KEYMAP to BINDING, a command, a keymap or :UNDEFINED,
or unbind it with NIL; returns BINDING. The key's label (SET-KEY-LABEL) goes
with what the key did before: one unbound, or given something else to do,
loses it. Called with the keymaps held (WITH-KEYMAPS-HELD)."
  (let ((before (gethash spec (keymap-table keymap)))
        (labels (gethash keymap *key-labels*)))
    (incf *keymaps-generation*)
    (when (and labels (not (eq before binding)) (or before (null binding)))
      (remhash spec labels))
    (if binding
        (setf (gethash spec (keymap-table keymap)) binding)
        (remhash spec (keymap-table keymap)))
    binding))

(defun set-key-label (keymap keys label)
  "Give KEYS, a key sequence in KEYMAP, the LABEL (a string) the key hints
show for it instead of the name of the command it runs, or, for a prefix key,
of its keymap. NIL takes the label away. A prefix before the last key is made
when KEYS has none yet; a key bound to a command is no prefix, which is an
error."
  (let ((specs (if (stringp keys) (tuatara.frontend:parse-key-sequence keys) keys)))
    (when (null specs) (refuse "Empty key sequence"))
    (with-keymaps-held
      (loop for (spec . rest) on specs
            do (if rest
                   (setf keymap (prefix-keymap keymap spec))
                   (let ((table (or (gethash keymap *key-labels*)
                                    (setf (gethash keymap *key-labels*) (make-hash-table :test 'equal)))))
                     (if label (setf (gethash spec table) label) (remhash spec table))))))
    label))

(defun key-label (keymap spec)
  "The label of the key SPEC in KEYMAP (SET-KEY-LABEL). It is the one given
where SPEC is bound, KEYMAP or the first of its parents that binds it, a
binding shadowing its parents' labels. A prefix key with none of its own takes
the label of the same prefix in the parents. Else it is KEYMAP's own. The
result is NIL when there is none."
  (flet ((label-in (map) (let ((table (gethash map *key-labels*))) (and table (values (gethash spec table))))))
    (loop for map = keymap then (keymap-parent map)
          while map
          do (multiple-value-bind (binding found) (gethash spec (keymap-table map))
               (when found
                 (let ((label (label-in map)))
                   (when (or label (not (keymap-p binding)))
                     (return label)))))
          finally (return (label-in keymap)))))

(defun define-key (keymap keys command)
  "Bind KEYS, a key sequence as a string (\"C-x C-f\") or a list of key specs,
to COMMAND (a command symbol, a keymap, NIL to unbind, or :UNDEFINED to take
the key away from the keymaps consulted after KEYMAP too, as a major mode takes
the modal keys away in its buffers) in KEYMAP. Prefix keymaps are created as
needed to bind; unbinding makes none, and changes nothing where KEYMAP has no
prefix keymap of its own on the way to the last key. A key given something else
to do than it did loses the label it had (SET-KEY-LABEL)."
  (let ((specs (if (stringp keys) (tuatara.frontend:parse-key-sequence keys) keys)))
    (when (null specs) (refuse "Empty key sequence"))
    (with-keymaps-held
      (incf *keymaps-generation*)
      (loop for (spec . rest) on specs
            do (cond ((null rest) (bind-spec keymap spec command))
                     (command (setf keymap (prefix-keymap keymap spec :replace t)))
                     (t (let ((prefix (gethash spec (keymap-table keymap))))
                          (if (keymap-p prefix) (setf keymap prefix) (return)))))))
    command))

(defun define-keys (keymap bindings)
  "Bind in KEYMAP each of BINDINGS, a list of (KEYS COMMAND), as DEFINE-KEY
does. Returns KEYMAP."
  (loop for (keys command) in bindings do (define-key keymap keys command))
  keymap)

(defun unbind-commands-if (test keymap)
  "Take out of KEYMAP, and of the keymaps of its prefix keys, each binding to
a command (a symbol) for which TEST is true, with its label, and each prefix
key left with nothing bound under it so."
  (with-keymaps-held
    (incf *keymaps-generation*)
    (labels ((walk (map)
               (let ((labels (gethash map *key-labels*))
                     (taken nil))
                 (loop for spec being the hash-keys of (keymap-table map) using (hash-value binding)
                       when (if (keymap-p binding)
                                (and (walk binding) (zerop (hash-table-count (keymap-table binding))))
                                (and binding (symbolp binding) (not (keywordp binding)) (funcall test binding)))
                         do (remhash spec (keymap-table map))
                            (when labels (remhash spec labels))
                            (setf taken t))
                 taken)))
      (walk keymap))))

(defun label-keys (keymap labels)
  "Give in KEYMAP each of LABELS, a list of (KEYS LABEL), its label, as
SET-KEY-LABEL does. Returns KEYMAP."
  (loop for (keys label) in labels do (set-key-label keymap keys label))
  keymap)

(defun lookup-key (keymap specs &key (parents t))
  "Look up the key specs SPECS in KEYMAP and its parents. Returns a command
symbol, a keymap when SPECS is a prefix, :UNDEFINED where the key was taken
away (DEFINE-KEY), or NIL when unbound. A binding in KEYMAP shadows the same
key in its parents, including prefix keymaps. With PARENTS NIL, only KEYMAP's
own bindings count. A second value, true with NIL, says SPECS cannot be typed
here at all: a key before its last runs a command or was taken away."
  (labels ((look (map specs)
             (if (null map)
                 (values nil nil)
                 (let ((binding (gethash (first specs) (keymap-table map))))
                   (cond ((null binding) (if parents (look (keymap-parent map) specs) (values nil nil)))
                         ((null (rest specs)) (values binding nil))
                         ((keymap-p binding)
                          (multiple-value-bind (found blocked) (look binding (rest specs))
                            (cond ((or found blocked) (values found blocked))
                                  ;; a prefix here but the full sequence unbound: try the parent chain
                                  (parents (look (keymap-parent map) specs))
                                  (t (values nil nil)))))
                         (t (values nil t)))))))
    (look keymap specs)))

(defun keymaps-lookup (keymaps specs)
  "The binding of the key specs SPECS in KEYMAPS, a list consulted in order as
typed keys are: a command, a keymap (SPECS is a prefix), or NIL when unbound,
a key taken away (:UNDEFINED) in one keymap being unbound there and in the
keymaps after it. A keymap with a default (KEYMAP-DEFAULT) takes every key
it does not bind itself: the keymaps after it are not looked at. Where an
earlier keymap runs a command, or takes the key away, on a key before the
last of SPECS, SPECS cannot be typed and is unbound."
  (dolist (map keymaps nil)
    (multiple-value-bind (binding blocked) (lookup-key map specs)
      (cond ((or blocked (eq binding :undefined)) (return nil))
            (binding (return binding))
            ((keymap-default map) (return (keymap-default map)))))))

(defun map-keymap-bindings (function keymaps)
  "Call FUNCTION with each key sequence bound to a command in KEYMAPS, a list
consulted in order, and the command it runs: the sequence as a list of key
specs, keys reached through prefix keymaps and parents included. A sequence
is given once, with the command typing it runs (KEYMAPS-LOOKUP): a binding
shadowed by an earlier keymap, or by the keymap's own over its parent's, is
left out, and so is a key taken away. The bindings do not change meanwhile.
Complexity: O(bindings × depth of the keymaps)."
  (let ((seen (make-hash-table :test 'equal)))
    (labels ((walk (map path)
               (loop for map* = map then (keymap-parent map*)
                     while map*
                     do (loop for spec being the hash-keys of (keymap-table map*) using (hash-value binding)
                              do (let ((keys (append path (list spec))))
                                   (if (keymap-p binding)
                                       (walk binding keys)
                                       (unless (gethash keys seen)
                                         (setf (gethash keys seen) t)
                                         (let ((runs (keymaps-lookup keymaps keys)))
                                           (when (and runs (not (keymap-p runs)))
                                             (funcall function keys runs))))))))))
      (with-keymaps-held
        (dolist (map keymaps) (walk map '()))))))

(defun keymap-entries (keymap &key own)
  "The bindings of KEYMAP and its parents as (KEY-SPEC . BINDING), a child's
binding shadowing its parents'; with OWN, KEYMAP's own bindings alone."
  (let ((seen (make-hash-table :test 'equal)) (entries '()))
    (loop for map = keymap then (and (not own) (keymap-parent map))
          while map
          do (loop for spec being the hash-keys of (keymap-table map) using (hash-value binding)
                   unless (gethash spec seen)
                     do (setf (gethash spec seen) t)
                        (push (cons spec binding) entries)))
    entries))

