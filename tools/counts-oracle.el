;;; tools/counts-oracle.el --- What Org makes of boxes and counts, written for Tuatara's tests.
;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;
;;; Usage: emacs -Q --batch -l tools/counts-oracle.el DIRECTORY
;;; For each FILE.org of DIRECTORY (test/org/counts/), writes FILE.expected:
;;; what Org leaves of the file after each of many changes, each made to the
;;; file as it stands, as a list of (CHANGE LINE CHANGED...), one to a line.
;;; CHANGE is TICK, a box ticked or cleared as C-c C-c does it, HALF, the box
;;; made [-], both for each item with a box and none right under it, or DONE and
;;; TODO, a headline with the other of the two keywords given this one. LINE is
;;; the line changed, from 1; each CHANGED is a line that is another afterwards,
;;; (LINE TEXT). Tuatara's test (test/org-counts.lisp) makes the same changes and
;;; compares. The counts in the file are to be right before a change: Org counts
;;; a whole section again, and Tuatara what stands above the change.

(require 'org)
(setq org-log-done nil org-auto-align-tags nil)

(defun counts-oracle-lines ()
  "The lines of the buffer."
  (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n"))

(defun counts-oracle-change (text line change function)
  "What calling FUNCTION on LINE of TEXT leaves, as (CHANGE LINE CHANGED...)."
  (with-temp-buffer
    (insert text)
    (org-mode)
    (let ((before (counts-oracle-lines)) (n 0) (changed nil))
      (goto-char (point-min))
      (forward-line (1- line))
      (let ((inhibit-message t)) (funcall function))
      (dolist (now (counts-oracle-lines))
        (setq n (1+ n))
        (unless (equal now (pop before)) (push (list n now) changed)))
      (append (list change line) (nreverse changed)))))

(defun counts-oracle-leaf-box-p ()
  "Whether point's line begins an item with a box and no box right under it."
  (and (org-at-item-checkbox-p)
       (let* ((struct (org-list-struct)) (parents (org-list-parents-alist struct)))
         (not (delq nil (mapcar (lambda (child) (org-list-get-checkbox child struct))
                                (org-list-get-children (line-beginning-position) struct parents)))))))

(dolist (in (directory-files (car command-line-args-left) t "\\.org\\'"))
  (let ((text (with-temp-buffer (insert-file-contents in) (buffer-string))) (out nil))
    (with-temp-buffer
      (insert text)
      (org-mode)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (line-number-at-pos)))
          (cond ((counts-oracle-leaf-box-p)
                 (push (counts-oracle-change text line 'tick #'org-toggle-checkbox) out)
                 (push (counts-oracle-change text line 'half (lambda () (org-toggle-checkbox '(16)))) out))
                ((and (org-at-heading-p) (org-get-todo-state))
                 (let ((new (if (org-entry-is-done-p) "TODO" "DONE")))
                   (push (counts-oracle-change text line (intern (downcase new)) (lambda () (org-todo new))) out)))))
        (forward-line)))
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file (concat (file-name-sans-extension in) ".expected")
        (insert "(")
        (dolist (change (nreverse out)) (insert (format "%S\n" change)))
        (insert ")\n")))))

(setq command-line-args-left nil)
