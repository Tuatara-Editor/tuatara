;;;; lisp/org/refile.lisp --- An entry moved under another heading: org-refile, and entries filed under a heading.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As Emacs's org-refile: the heading point is under, with all under it, moved
;;;; to the end of what is under another heading, chosen by its path
;;;; (agenda.org/Commitments and Jobs/...) among the headings of the agenda
;;;; files and this file, its levels put one below. Capture files its entries
;;;; the same way (capture.lisp).

(in-package #:tuatara.defaults)

(defun org-refile-target-entry-p (entry)
  "True when ENTRY can be an entry of *ORG-REFILE-TARGETS*, (WHERE . LEVELS)."
  (and (consp entry) (typep (car entry) '(or (member :agenda-files :this-file) string pathname))
       (realp (cdr entry))))

(define-setting *org-refile-targets* '((:agenda-files . 3) (:this-file . 3))
  "Where \\[org-refile] offers to move an entry, a list of (WHERE . LEVELS).
WHERE is one of these:
- :agenda-files: the files of *ORG-AGENDA-FILES*.
- :this-file: the file of the entry.
- a file's name: that file.

LEVELS is the deepest headings offered (3: down to ***)."
  :values (list-of (such "(WHERE . LEVELS)" org-refile-target-entry-p)))

;;; Entries put under a heading

(defun org-shift-levels (text by)
  "TEXT with each of its headings BY levels deeper (shallower when negative,
never above the first)."
  (if (zerop by)
      text
      (cl-ppcre:regex-replace-all "(?m)^(\\*+) " text
                                  (lambda (match stars)
                                    (declare (ignore match))
                                    (format nil "~a " (make-string (max 1 (+ (length stars) by)) :initial-element #\*)))
                                  :simple-calls t)))

(defun org-tags-aligned (text)
  "TEXT with the tags of its first line, when it is a heading, put at
*ORG-TAGS-COLUMN*."
  (let* ((end (or (position #\Newline text) (length text)))
         (line (subseq text 0 end)))
    (multiple-value-bind (start tags-start tags-end) (org-tags-at-end line 0 end)
      (if (not (and start (let ((stars-end (nth-value 1 (cl-ppcre:scan *org-headline-line-scanner* line))))
                            (and stars-end (>= start stars-end)))))
          text
          (concatenate 'string
                       (org-headline-with-tags (subseq line 0 start)
                                               (org-tags-from-text (subseq line tags-start tags-end)))
                       (subseq text end))))))

(defun org-top-level (text)
  "The level of the shallowest heading of TEXT, or NIL when it has none."
  (let ((top nil))
    (cl-ppcre:do-register-groups (stars) ("(?m)^(\\*+) " text)
      (setf top (if top (min top (length stars)) (length stars))))
    top))

(defun org-insert-entry (parse entry &key headline title)
  "Put ENTRY, Org text, into the buffer of PARSE (its ORG-PARSE as it is now)
at the end of what is under HEADLINE (a headline of PARSE), its headings put
so that the shallowest is a level below it; with no HEADLINE, at the end,
under a heading TITLE made there when given, else as they are. One change to
undo. Returns where the entry begins and where it ends (octets), two values."
  (let* ((chars (org-parse-text parse))
         (level (cond (headline (org-property headline :level)) (title 1) (t nil)))
         (top (org-top-level entry))
         (entry (org-tags-aligned (org-shift-levels (ensure-final-newline entry)
                                                    (if (and level top) (- (1+ level) top) 0))))
         (size (length chars))
         (newline (org-text-lead-newline chars size)))
    ;; BEFORE goes in first at AT, then the entry
    (flet ((put (at before entry)
             (org-replace-chars parse at at (concatenate 'string before entry))
             (values (org-parse-octet parse (+ at (length before)))
                     (org-parse-octet parse (+ at (length before) (length entry))))))
      (cond
        (headline
         (put (or (cdr (org-fold-range headline chars)) (string-line-end chars (org-node-begin headline)))
              (string #\Newline) (string-right-trim '(#\Newline) entry)))
        (title (put size (format nil "~a* ~a~%" newline title) entry))
        (t (put size newline entry))))))

;;; Headings by their paths

(defun org-headline-path (headline)
  "The titles from the top heading down to HEADLINE, a list."
  (loop for node = headline then (org-node-parent node)
        while (and node (eq (org-node-type node) 'headline))
        collect (org-property node :raw-value) into titles
        finally (return (nreverse titles))))

(defun org-headline-at-path (tree path &optional at)
  "The headline of TREE whose titles from the top are PATH, or NIL; of
several with those titles, the one beginning at the character AT when given,
else the first."
  (let ((nodes (list tree)))
    (dolist (title path)
      (setf nodes (loop for node in nodes
                        append (remove-if-not (lambda (child) (string= (org-property child :raw-value) title))
                                              (org-child-headlines node))))
      (unless nodes (return-from org-headline-at-path nil)))
    (or (and at (find at nodes :key #'org-node-begin)) (first nodes))))

(defun org-refile-files (buffer)
  "The files *ORG-REFILE-TARGETS* offers headings of, from BUFFER, each (PATH . LEVELS), each once."
  (let ((files '()))
    (flet ((add (path levels)
             (when path
               (let ((old (assoc path files :test #'string=)))
                 (if old (setf (cdr old) (max (cdr old) levels)) (push (cons path levels) files))))))
      (loop for (where . levels) in *org-refile-targets*
            do (case where
                 (:agenda-files (dolist (p (ignoring-errors-reported ("listing the agenda files")
                                             (org-agenda-file-paths)))
                                  (add p levels)))
                 (:this-file (add (and (tuatara.buffer:buffer-file buffer)
                                       (tuatara.io:native (tuatara.buffer:buffer-file buffer))) levels))
                 (t (add (tuatara.io:native (tuatara.io:expand-path where)) levels)))))
    (nreverse files)))

(defun org-files-headings (paths &optional buffer)
  "The headings of each of the Org files at PATHS, a list for each in their
order, each heading (LEVEL TITLES POSITION): its level, its titles from the
top heading down (its path), the character it begins at. Those of BUFFER's
own file come from its parse; every other file's are those the agenda keeps
of it, all of them (ORG-AGENDA-FILES-KEPT), read again only when it changed,
in the background when that takes long, and never opened for it."
  (let* ((own (and buffer (tuatara.buffer:buffer-file buffer) (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
         (kept (org-agenda-files-kept (remove own paths :test #'equal))))
    (loop for path in paths
          collect (if (equal path own)
                      (let ((parse (org-parse-now buffer)))
                        (loop for headline in (org-headlines (org-parse-tree parse))
                              collect (list (org-property headline :level) (org-headline-path headline)
                                            (org-node-begin headline))))
                      (fourth (pop kept))))))

(defun org-refile-candidates (buffer &key exclude)
  "Completion candidates for the headings *ORG-REFILE-TARGETS* offers from
BUFFER (ORG-FILES-HEADINGS), each shown as its file's name and path
(agenda.org/Commitments and Jobs), its value ((:olp FILE TITLE ...) POSITION);
those of EXCLUDE (PARSE START END, PARSE the ORG-PARSE of the buffer refiled from, START and
END octets of it) left out."
  (let ((files (org-refile-files buffer)))
    (loop for (path . levels) in files
          for headings in (org-files-headings (mapcar #'car files) buffer)
          for excluded = (and exclude (let ((file (tuatara.buffer:buffer-file (org-parse-buffer (first exclude)))))
                                        (and file (string= path (tuatara.io:native file)))))
          append (loop for (level olp position) in headings
                       when (and (<= level levels)
                                 (not (and excluded
                                           (<= (second exclude) (org-parse-octet (first exclude) position))
                                           (< (org-parse-octet (first exclude) position) (third exclude)))))
                         collect (let ((target (list* :olp path olp)))
                                   (make-candidate (org-olp-text target) :value (list target position)))))))

(defun org-read-refile-target (prompt buffer &key exclude details)
  "Ask with PROMPT, DETAILS (a string) shown beside it, for a heading
*ORG-REFILE-TARGETS* offers from BUFFER; its target (:olp FILE TITLE ...), and
as a second value the character it begins at, which tells it from another of
the same titles."
  (let* ((candidates (org-refile-candidates buffer :exclude exclude))
         (chosen (completing-read prompt candidates :require-match t :details details)))
    (if (and (consp chosen) (consp (first chosen)) (eq (first (first chosen)) :olp))
        (values (first chosen) (second chosen))
        (refuse "No heading chosen"))))

(defun org-olp-text (target)
  "TARGET (:olp FILE TITLE ...) in words: agenda.org/Commitments and Jobs."
  (format nil "~a/~{~a~^/~}" (tuatara.io:native-file-name (second target)) (cddr target)))

;;; Refiling

(defun org-refile-target-headline (parse target at)
  "The headline of PARSE that TARGET (:olp FILE TITLE ...) names, the one
beginning at the character AT of several with those titles; refuses when it is
not there."
  (or (org-headline-at-path (org-parse-tree parse) (cddr target) at)
      (refuse "~a is no longer there" (if *secret-at-hand* "The heading" (org-olp-text target)))))

(defun org-refile-subtree (buffer headline target &optional target-at)
  "Move HEADLINE of BUFFER (a headline of its parse now), with all under it,
to the end of what is under TARGET (:olp FILE TITLE ...; of several with
those titles, the one beginning at the character TARGET-AT), its levels put
one below; a running clock in it goes with it. The target is found before
anything is taken away, and what was taken away is put back when it cannot
be filed. Both files saved as filing saves them, BUFFER only once the other,
looked at as it is on disk, holds the entry (ORG-NOTE-REFILING), so that it is
always in one of them. Returns what is left for you to save, in words, or NIL. Text
decrypted in BUFFER goes into a file not encrypted only when you say so (CHECK-DECRYPTED-TEXT)."
  (check-writable buffer)
  (let* ((parse (org-parse-now buffer))
         (chars (org-parse-text parse))
         (begin (org-node-begin headline))
         (last (or (cdr (org-fold-range headline chars)) (string-line-end chars begin)))
         (end (min (length chars) (1+ last)))
         (text (subseq chars begin last))
         (clock-line (org-clock-line-within buffer (org-parse-octet parse begin) (org-parse-octet parse end)))
         (into (tuatara.io:visit-file (second target)))
         (was-modified (tuatara.io:changes-unsaved-p buffer))
         (before (tuatara.buffer:buffer-version buffer))
         (into-before (tuatara.buffer:buffer-version into))
         (into-rope (tuatara.buffer:buffer-text into))
         (entry nil)
         (into-was-modified (tuatara.io:changes-unsaved-p into)))
    (check-writable into)
    (check-decrypted-text (decrypted-source-name buffer) into)
    (let* ((into-parse (org-parse-now into))
           (under (org-refile-target-headline into-parse target target-at))
           ;; where the target is, held while the entry is taken out above it
           (anchor (tuatara.text:make-anchor (tuatara.buffer:buffer-version into)
                                             (org-parse-octet into-parse (org-node-begin under)) :bias :after))
           (filed nil))
      (org-replace-chars parse begin end "")
      (unwind-protect
           (let* ((into-parse (org-parse-now into))
                  (under-at (org-parse-char into-parse
                                            (tuatara.text:anchor-position anchor (tuatara.buffer:buffer-version into))))
                  (under (org-refile-target-headline into-parse target under-at)))
             (multiple-value-bind (at to) (org-insert-entry into-parse text :headline under)
               (setf filed t
                     entry (tuatara.text:rope-string (tuatara.buffer:buffer-text into) :start at :end to))
               (when clock-line (org-clock-follow into at clock-line))))
        (unless filed
          (org-replace-chars parse begin begin (subseq chars begin end)))))
    (unless (eq into buffer)
      (org-refilings-changed into into-before)
      (org-note-refiling buffer into entry
                         :was-modified was-modified :version before :rope into-rope))
    (org-save-changed into into-was-modified)
    ;; the target had changes of its own, or its save failed: it waits for you
    (and (not (eq into buffer))
         (tuatara.buffer:buffer-modified-p into)
         (null (tuatara.io:save-of into))
         (format nil "~a is not saved, so ~a is not either" (tuatara.buffer:buffer-name into)
                 (tuatara.buffer:buffer-name buffer)))))

(define-command org-refile ()
  "Move the heading point is under, with all under it, to another heading:
chosen by its path (agenda.org/Commitments and Jobs) among the headings
*ORG-REFILE-TARGETS* offers, put at the end of what is under it, a level
below; a clock running in it goes on there. Both files are saved as the
agenda saves its files. With \\[universal-argument], go to the heading chosen instead."
  (let ((buffer (current-buffer)))
    (if (prefix-argument)
        (multiple-value-bind (target at) (org-read-refile-target "Go to heading: " buffer)
          (let ((into (visit-path (second target))))
            (let ((into-parse (org-parse-now into)))
              (org-goto-char into-parse (org-node-begin (org-refile-target-headline into-parse target at))))))
        (let* ((parse (org-parse-now buffer))
               (headline (org-current-headline (org-parse-tree parse) (org-parse-point parse))))
          (unless headline (refuse "Not under a headline: nothing to refile"))
          (multiple-value-bind (answer parse headline)
              (org-ask-about-headline
               parse headline
               (lambda ()
                 (multiple-value-list
                  (org-read-refile-target
                   "Refile to: " buffer :details (list (format nil "Refiling “~a”." (org-property headline :raw-value)))
                   :exclude (list parse (org-parse-octet parse (org-node-begin headline))
                                  (org-parse-octet parse (org-node-end headline))))))
               "The headline is no longer there: nothing refiled")
            (declare (ignore parse))
            (destructuring-bind (target at) answer
              (let ((left (org-refile-subtree buffer headline target at)))
                (message "Refiled to ~a~@[: ~a~]" (org-olp-text target) left))))))))

(define-command org-agenda-refile (:cursors :once)
  "Move the entry on the agenda's line under another heading, as
\\<org-mode>\\[org-refile] moves one. In an Org file, the heading point is under."
  (org-agenda-act 'org-refile :elsewhere t))
