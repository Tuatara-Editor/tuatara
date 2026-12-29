;;;; lisp/files/bookmarks.lisp --- Places in files kept by name, between sessions.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x bookmark-set keeps where point is in the current file (or the directory a
;;;; directory list shows) under a name; M-x bookmark-jump goes back there, in a
;;;; later session too; M-x bookmark-manager manages them in a list as the buffer
;;;; list does buffers: marks, deleting, renaming. A bookmark keeps the
;;;; text after its place too, so that it is found again after the file was
;;;; changed above it. They live in one file of the state directory
;;;; (bookmarks), shared by sessions side by side, as the recent files are.
;;;; M-x bookmark-export copies them out to a file of the same format, and
;;;; M-x bookmark-import reads one in, as data alone.

(in-package #:tuatara.defaults)

(define-setting *bookmarks-kept* 1000
  "How many bookmarks you may have before setting another says you have more.
Every bookmark is kept whatever their number: none is ever dropped for it.
- a whole number: the count past which the message comes, 1000 as standard."
  :values (integer 0 *))

(defun parse-bookmark-line (line)
  "The bookmark LINE writes, (NAME PATH OFFSET CONTEXT CATEGORIES SAFE), or NIL
for a line that makes no sense. A tab ends each field, and each is escaped
\(ESCAPE-PATH). In order: the octet, the name, the path and the text after
the place, of which the first *FILE-PLACE-CONTEXT-LENGTH* characters are kept
\(PLACE-CONTEXT); then, when there are any, the categories with a comma
between them, and the word safe for a file opened safely. Fields after those
are passed over (STATE-LINE-FIELDS)."
  (let ((fields (state-line-fields line)))
    (when (and (<= 4 (length fields)) (digits-word-p (first fields)))
      (destructuring-bind (offset name path context &optional (categories "") (safe "") &rest later) fields
        (declare (ignore later))
        (let ((name (unescape-path name)) (path (unescape-path path)))
          (and (plusp (length name)) (plusp (length path))
               (bookmark-record name path (parse-integer offset) (place-context (unescape-path context))
                                (category-list (unescape-path categories)) (string= safe "safe"))))))))

(defun category-list (text)
  "The categories TEXT names apart by commas, each once, blanks around them
taken away."
  (remove-duplicates (split-choices text) :test #'string= :from-end t))

(defun bookmark-clean-name (text)
  "TEXT, a bookmark's name as typed, as the name kept: each tab a space, the
spaces around it taken off."
  (string-trim " " (substitute #\Space #\Tab text)))

(define-record (bookmark (:type list) (:constructor bookmark-record (name path offset context categories safe))
                         (:copier nil))
  "A bookmark as the bookmarks file holds it (PARSE-BOOKMARK-LINE): (NAME PATH
OFFSET CONTEXT CATEGORIES SAFE)."
  (name nil :documentation "The name BOOKMARK is known by.")
  (path nil :documentation "The path of the file or directory BOOKMARK keeps a place in.")
  (offset 0 :documentation "The octet of the place BOOKMARK keeps.")
  (context "" :documentation "The text after the place BOOKMARK keeps, by which it is found again.")
  (categories '() :documentation "The categories BOOKMARK is in, a list of names; none for one in no category.")
  (safe nil :documentation "True when BOOKMARK's file or directory was opened safely."))

(defun make-bookmark (name place categories)
  "A bookmark called NAME keeping PLACE, a FILE-PLACE, in CATEGORIES, a list
of names (BOOKMARK-RECORD)."
  (bookmark-record name (file-place-path place) (file-place-offset place) (file-place-context place) categories
                   (file-place-safe place)))

(defun copy-bookmark (bookmark &key (name (bookmark-name bookmark)) (path (bookmark-path bookmark))
                                    (categories (bookmark-categories bookmark)))
  "BOOKMARK under NAME, of the file at PATH and in CATEGORIES, a list of names,
each as BOOKMARK has it when not given, all else kept."
  (bookmark-record name path (bookmark-offset bookmark) (bookmark-context bookmark) categories
                   (bookmark-safe bookmark)))

(defun bookmark-place (bookmark)
  "The place BOOKMARK keeps, a FILE-PLACE."
  (make-file-place (bookmark-path bookmark) (bookmark-offset bookmark) (bookmark-context bookmark)
                   (bookmark-safe bookmark)))

(defun bookmark-line (bookmark)
  "The line of the bookmarks file for BOOKMARK (MAKE-BOOKMARK): the categories
and safe last, when it has them."
  (destructuring-bind (name path offset context &optional categories safe) bookmark
    (state-fields-line (list* (princ-to-string offset) (escape-path name) (escape-path path) (escape-path context)
                              (and (or categories safe)
                                   (cons (escape-path (format nil "~{~a~^,~}" categories)) (and safe '("safe"))))))))

(define-state-list *bookmarks* "bookmarks" 'parse-bookmark-line 'bookmark-line '*bookmarks-kept*
  :header (format nil "# Bookmarks, the latest set or gone to first, one a line. A tab ends each~%~
                       # field: the octet, the name, the file's path, the text after the place, the~%~
                       # categories with a comma between them, and safe for a file opened safely~%~
                       # (\\\\, \\n and \\r stand for \\, a newline and a return).~%")
  ;; a bookmark is known by its name
  :path-of #'bookmark-name :class :kept :fields 6
  :line-key (field-line-key 4 1 #'digits-word-p))

(defun bookmark-names ()
  "The names of the bookmarks, the latest first."
  (mapcar #'bookmark-name (state-list-entries *bookmarks*)))

(defun find-bookmark (name)
  "The bookmark called NAME, or NIL."
  (state-list-find *bookmarks* name))

(define-setting *bookmark-set-asks-categories* t
  "Whether \\[bookmark-set] asks, after the name, which categories the bookmark
is in.
The categories used already are offered, new ones typed. The bookmark manager
(\\[bookmark-manager]) sets them too.
- t: it asks.
- nil: it never asks."
  :values boolean)

(defun bookmark-category-names ()
  "Every category a bookmark is in, each once, in the order of their names."
  (sort (remove-duplicates (loop for b in (state-list-entries *bookmarks*) append (bookmark-categories b))
                           :test #'string=)
        #'string-lessp))

(defun read-bookmark-categories (prompt &optional current)
  "Ask with PROMPT for categories, several apart by commas, those used already
offered and new ones typed (READ-SEVERAL), CURRENT, a list, written in first."
  (category-list (format nil "~{~a~^,~}" (read-several prompt #'bookmark-category-names
                                                       :initial (format nil "~{~a, ~}" current)
                                                       :none "no category" :more "no more categories"))))

(define-command bookmark-set (:cursors :once)
  "Keep where point is in the current file (or the directory a directory list shows
and the entry the cursor is on) under a name you give, the file's name offered,
then in the categories you choose, those used already offered, new ones typed
\(*BOOKMARK-SET-ASKS-CATEGORIES*). After that, \\[bookmark-jump] goes back
there, in later sessions too, and \\[bookmark-manager] lists it under each of
its categories. A name already given is moved here, its categories kept when
none are chosen."
  (let* ((buffer (current-buffer))
         (place (file-place-here buffer)))
    (if (null place)
        (message "~a has no file to keep a place in" (tuatara.buffer:buffer-name buffer))
        (let ((name (bookmark-clean-name (completing-read "Set bookmark: " (bookmark-names)
                                                          :default (tuatara.buffer:buffer-name buffer)))))
          (if (zerop (length name))
              (message "No name: no bookmark set")
              (let* ((old (find-bookmark name))
                     (had (and old (bookmark-categories old)))
                     (categories (or (and *bookmark-set-asks-categories*
                                          (read-bookmark-categories (format nil "Categories of ~a: " name)))
                                     had))
                     (count (state-list-past-limit *bookmarks* (if old 0 1))))
                (state-list-put *bookmarks* (list (make-bookmark name place categories)))
                (message "Bookmark ~a set~@[ in ~{~a~^, ~}~]~@[; ~d bookmarks, more than *bookmarks-kept* (~d)~]"
                         name categories count *bookmarks-kept*)))))))

(defun go-to-bookmark (bookmark &key other)
  "Go to BOOKMARK's place (GO-TO-FILE-PLACE), in another window with OTHER.
It becomes the latest."
  (when (go-to-file-place (bookmark-name bookmark) (bookmark-place bookmark) :other other)
    (state-list-put *bookmarks* (list bookmark))))

(defun read-bookmark (prompt)
  "A bookmark chosen with PROMPT, each listed with its file; NIL with none kept."
  (let ((all (state-list-entries *bookmarks*)))
    (if (null all)
        (progn (message "No bookmarks (\\[bookmark-set] sets one)") nil)
        (let ((chosen (completing-read prompt
                                       (mapcar (lambda (b)
                                                 (make-candidate (bookmark-name b)
                                                                 :value b
                                                                 :annotation (abbreviated-path (bookmark-path b))))
                                               all)
                                       :require-match t)))
          (if (stringp chosen) (find-bookmark chosen) chosen)))))

(define-command bookmark-jump (:cursors :once)
  "Go to a bookmark, chosen by its name (each listed with its file): its file
visited, point where it was set, found again when the text above it changed."
  (let ((bookmark (read-bookmark "Jump to bookmark: ")))
    (when bookmark (go-to-bookmark bookmark))))

(define-command bookmark-delete (:cursors :once)
  "Forget a bookmark, chosen by its name."
  (let ((bookmark (read-bookmark "Delete bookmark: ")))
    (when bookmark
      (state-list-drop *bookmarks* (list (bookmark-name bookmark)))
      (message "Bookmark ~a deleted" (bookmark-name bookmark)))))

;;; The bookmark manager

(define-major-mode bookmarks-mode sectioned-list-mode
  "The bookmark manager (\\[bookmark-manager]): a section for each category,
then one for the bookmarks in none, a line each bookmark in it, the latest set
or gone to first, as the buffer list (\\[buffer-manager]) has its buffers.
\\<support>\\[next-line] and \\[previous-line] move,
\\<bookmarks-mode>\\[list-visit] or \\`RET' goes to the bookmark on the line (on
a heading, folds or unfolds its section), \\[list-visit-other] in another
window, \\[list-next-entry] and \\[list-previous-entry] go to the next bookmark and
the one before, \\[quit-window] returns. \\[list-toggle-fold] folds or unfolds
the section, \\[list-toggle-all-folds] all of them. \\[list-mark-entry] marks a
bookmark (>), \\[list-mark-for-deletion] marks it for deletion (D),
\\[list-unmark-entry] unmarks it, \\[list-unmark-all] unmarks them all,
\\[list-toggle-marks] swaps marked and unmarked. \\[list-delete-marked] deletes
the marked bookmarks (the one on the line when none is) from their sections
after asking, \\[list-execute] those marked for deletion, the sections holding
them unfolded first; a bookmark in another category stays there.
\\[bookmark-set-categories] says which categories the marked bookmarks or the
one on the line are in, \\[bookmark-rename] renames one. \\[bookmark-export]
copies the marked bookmarks (all of them when none is) out to a file,
\\[bookmark-import] adds those of a file to yours; \\[revert-buffer] lists
them again, marks kept, as the list does by itself while it is shown."
  :lighter "Bookmarks" :interactive nil)

(defvar *bookmarks-keymap* (mode-keymap 'bookmarks-mode)
  "Keys of the bookmark manager (bookmarks-mode's keymap).")

(defparameter *bookmarks-columns* '((" M" :width 2) ("Name" :width 24) ("Kind" :width 9) ("File or directory"))
  "The columns of the bookmark manager, as TABLE-HEADING-PIECES takes them: the
mark (> or D), the name, whether it keeps a place in a file, a directory or
one on another machine, and the file or directory.")

(defun bookmark-name-face (mark kind)
  "The face of a bookmark's name in the bookmark manager: that of its MARK
\(LIST-MARK-FACE) when it has one; else :list-directory for a directory's,
:list-dim for one whose file or directory is gone (its KIND), none for a file's."
  (or (list-mark-face mark)
      (cond ((string= kind "gone") :list-dim)
            ((string= kind "directory") :list-directory))))

(defparameter *no-category* "No category"
  "The title of the bookmark manager's section for the bookmarks in no category.")

(defun bookmark-section-title (section)
  "What the bookmark manager calls SECTION: a category's name as it is, and
*NO-CATEGORY* for :NONE, the section of the bookmarks in none."
  (if (eq section :none) *no-category* section))

(defun bookmark-sections ()
  "The bookmark manager's sections, each (SECTION . BOOKMARKS): one for each
category, SECTION its name, in the order of their names, then one for the
bookmarks in none, SECTION :NONE; in each, the latest set or gone to first.
A bookmark in several categories is in the section of each."
  (let ((all (state-list-entries *bookmarks*)))
    (remove nil
            (append (loop for category in (bookmark-category-names)
                          collect (cons category (remove-if-not (lambda (b)
                                                                  (member category (bookmark-categories b)
                                                                          :test #'string=))
                                                                all)))
                    (let ((none (remove-if #'bookmark-categories all)))
                      (and none (list (cons :none none))))))))

(defun bookmark-cells (bookmark mark kind)
  "The cells of the line of BOOKMARK, marked MARK, in the bookmark manager:
its mark, name, kind (KIND, a function of a bookmark) and file."
  (list (list-mark-sign mark)
        (cons (bookmark-name bookmark) (bookmark-name-face mark (funcall kind bookmark)))
        (funcall kind bookmark)
        (abbreviated-path (bookmark-path bookmark))))

(defun bookmarks-summary (all categories kind)
  "The pieces of the bookmark manager's last line: how many bookmarks ALL
holds, how many of them are gone (KIND, a function of a bookmark, blank for
one not yet looked at), or that they are being looked for, and how many
CATEGORIES there are; with none, how to set one."
  (if all
      (table-row-pieces *bookmarks-columns*
                        (list "" (format nil "~[No bookmarks~;1 bookmark~:;~:*~d bookmarks~]" (length all))
                              ""
                              (format nil "~:[~:d gone~;~*looking for those gone~], ~
                                           ~[no categories~;1 category~:;~:*~d categories~]"
                                      (find "" all :key kind :test #'string=)
                                      (count "gone" all :key kind :test #'string=)
                                      categories)))
      (list (format nil "   No bookmarks: ~a sets one~%" (substitute-command-keys "\\[bookmark-set]")))))

(defvar *bookmark-kinds* (make-hash-table :test 'equal :synchronized t)
  "What each bookmark's file or directory is (FILE-PLACE-KIND), by its path,
as looked at in the background since the bookmark manager was last opened.")

(defvar *bookmark-kinds-looked* (list 0)
  "A cons whose car counts the looks at bookmarks' files that ended
\(LOOK-AT-BOOKMARK-KINDS), so that the manager is shown again after each.")

(defvar *bookmark-kinds-looking* nil
  "True while a thread looks at bookmarks' files (LOOK-AT-BOOKMARK-KINDS).")

(defun look-at-bookmark-kinds (paths)
  "Look at what each of PATHS is (FILE-PLACE-KIND) on a thread of its own,
for the bookmark manager: a file on a drive that does not answer never holds
the editor up. Nothing is started while a look is under way."
  (unless *bookmark-kinds-looking*
    (setf *bookmark-kinds-looking* t)
    (tuatara.runtime:make-guarded-thread
     (lambda ()
       (unwind-protect
            (dolist (path paths)
              (setf (gethash path *bookmark-kinds*) (file-place-kind path)))
         (setf *bookmark-kinds-looking* nil)
         (sb-ext:atomic-incf (car *bookmark-kinds-looked*))))
     :name "tuatara bookmark kinds")))

(defun bookmarks-render (list &optional (point :line))
  "Fill LIST, the bookmark manager, with its sections (BOOKMARK-SECTIONS,
SECTIONED-PIECES) and a summing-up line (BOOKMARKS-SUMMARY); marks kept on
those still there, a mark kept by the bookmark's name and its section. What
each file or directory is comes from a look in the background
\(LOOK-AT-BOOKMARK-KINDS): blank until it ends; one on another machine is
said to be at once, from its name."
  (let ((unknown (make-hash-table :test 'equal)) (sections (bookmark-sections)))
    (flet ((kind (bookmark)
             (let ((path (bookmark-path bookmark)))
               (or (gethash path *bookmark-kinds*)
                   (and (remote-name-p path) (file-place-kind path))
                   (progn (setf (gethash path unknown) t) "")))))
      (render-table-list
       list *bookmarks-columns* sections
       (lambda (bookmark mark section) (declare (ignore section)) (bookmark-cells bookmark mark #'kind))
       :sections t :section-title #'bookmark-section-title
       :marked-by (lambda (bookmark section) (cons (bookmark-name bookmark) section))
       :after (cons (string #\Newline) (bookmarks-summary (state-list-entries *bookmarks*)
                                                           (count-if #'stringp sections :key #'car) #'kind))
       :point point
       :refill (lambda (list) (bookmarks-render list :keep)))
      (when (plusp (hash-table-count unknown))
        (look-at-bookmark-kinds (loop for path being the hash-keys of unknown collect path))))))

(defun bookmarks-key (list)
  "What the bookmark manager LIST shows, cheaply: how many looks at the
bookmarks' files ended, and the generation of the bookmarks
\(STATE-LIST-GENERATION), whose file is looked at once a second at most;
another key means the list is out of date (KEEP-SHOWN-CURRENT)."
  (declare (ignore list))
  (cons (car *bookmark-kinds-looked*) (state-list-generation *bookmarks*)))

(keep-shown-current 'bookmarks-mode 'bookmarks-key)

(define-command bookmark-manager (:cursors :once)
  "Manage the bookmarks in a list, as the buffer list (\\[buffer-manager]) manages
buffers, in sections: one for each category (\\[bookmark-set] asks for them),
its heading saying how many it holds, then one for the bookmarks in none; a
bookmark in two categories is in both. Each line: its mark (> marked, D marked
for deletion), name, whether it keeps a place in a file or a directory (a rimu
list's, the entry the cursor was on), and the file or directory. The names of
directories, of bookmarks whose file or directory is gone and of those marked
each set apart in a face of their own. Deleted from category a, a bookmark
stays in category b, and goes only when it is in no other.
\\<bookmarks-mode>\\[describe-bindings] there lists its keys."
  (let ((list (buffer-in-mode "*Bookmarks*" 'bookmarks-mode)))
    (clrhash *bookmark-kinds*)
    (show-buffer list)
    (bookmarks-render list :first-entry)))

(defmethod list-entry-noun ((mode bookmarks-mode))
  "A bookmark."
  "bookmark")

(defmethod visit-entry ((mode bookmarks-mode) list bookmark other)
  "Go to BOOKMARK, in another window with OTHER."
  (declare (ignore list))
  (go-to-bookmark bookmark :other other))

(defun bookmarks-delete (list places)
  "Delete the bookmarks PLACES name, each (NAME . SECTION), after asking, the
sections holding them unfolded first, and make LIST again: from that category
only, the bookmark staying in its others; the bookmark itself when it is in
no other, or in the section of those in none."
  (unfold-list-sections list (mapcar #'cdr places))
  (when (ask-list-question (yes-or-no-p*)
          (list-question "Delete" "bookmark" places
                         :name-of (lambda (place)
                                    (format nil "~a~:[ from ~a~;~*~]"
                                            (car place) (eq (cdr place) :none) (cdr place)))))
    (let ((gone 0))
      (loop for (name . section) in places
            for bookmark = (find-bookmark name)
            when bookmark
              do (let ((left (remove section (bookmark-categories bookmark) :test #'equal)))
                   (if (or (eq section :none) (null left))
                       (progn (state-list-drop *bookmarks* (list name)) (incf gone))
                       (set-bookmark-categories bookmark left))))
      (bookmarks-render list)
      (message "~d deleted~[~:;, ~:*~d of them from a category only~]" (length places) (- (length places) gone)))))

(defun set-bookmark-categories (bookmark categories)
  "Keep BOOKMARK in CATEGORIES, where it stands among the bookmarks."
  (state-list-replace *bookmarks* (list (copy-bookmark bookmark :categories categories))))

(defmethod delete-entries ((mode bookmarks-mode) list places mark)
  "Delete the bookmarks from their sections, after asking, the sections holding
them unfolded first: a bookmark in several categories stays in the others;
one in no other is deleted (BOOKMARKS-DELETE)."
  (declare (ignore mark))
  (bookmarks-delete list places))

(define-command bookmark-set-categories (:cursors :once)
  "Say which categories the bookmark on the current line is in, or the marked
ones (>) are, the sections holding them unfolded first: those used already
offered, new ones typed, several apart by commas; the bookmark's own written
in first, to change. Each is then listed under each of its categories."
  (let* ((list (current-buffer))
         (places (list-acted-on list))
         (bookmarks (remove nil (mapcar #'find-bookmark (remove-duplicates (mapcar #'car places) :test #'string=)))))
    (if (null bookmarks)
        (message "No bookmark on this line")
        (let ((categories (progn (unfold-list-sections list (mapcar #'cdr places))
                                 (read-bookmark-categories (if (rest bookmarks)
                                                               (format nil
                                                                       "Categories of ~d bookmarks: "
                                                                       (length bookmarks))
                                                               (format nil
                                                                       "Categories of ~a: "
                                                                       (bookmark-name (first bookmarks))))
                                                           (and (null (rest bookmarks))
                                                                (bookmark-categories (first bookmarks)))))))
          (dolist (bookmark bookmarks)
            (set-bookmark-categories bookmark categories))
          (unmark-list list)
          (message "~:[In no category~;~:*In ~{~a~^, ~}~]" categories)))))

(define-command bookmark-rename (:cursors :once)
  "Give the bookmark on the current line another name, in every section it is
in; a name another bookmark has already is taken from it after asking."
  (let ((bookmark (list-member-at (current-buffer))))
    (if (null bookmark)
        (message "No bookmark on this line")
        (let ((name (bookmark-clean-name (read-string (format nil "Rename ~a to: " (bookmark-name bookmark))
                                                      :initial (bookmark-name bookmark) :select-initial t))))
          (when (and (plusp (length name)) (string/= name (bookmark-name bookmark))
                     (or (null (find-bookmark name))
                         (yes-or-no-p* (format nil "Replace bookmark ~a?" name)
                                       :details "Another bookmark has that name; it goes.")))
            (state-list-drop *bookmarks* (list (bookmark-name bookmark)))
            (state-list-put *bookmarks* (list (copy-bookmark bookmark :name name)))
            (bookmarks-render (current-buffer))
            (message "Bookmark ~a is now ~a" (bookmark-name bookmark) name))))))

;;; Bookmarks copied out to a file, and read in from one

(defun bookmarks-file-text (bookmarks)
  "The text of a file of BOOKMARKS, in their order, written as the bookmarks
file of the state directory is (STATE-LIST-TEXT), so that a file of bookmarks
copied out is a bookmarks file too. Complexity: O(BOOKMARKS)."
  (state-list-text *bookmarks* bookmarks))

(defun read-bookmarks-file (path)
  "The bookmarks the file at PATH holds, a bookmarks file of any version
\(BOOKMARKS-FILE-TEXT), read as data and nothing else (READ-COPIED-OUT-FILE),
as two values: the bookmarks, in the file's order, the first of those of one
name, and how many lines made none. A line makes one when PARSE-BOOKMARK-LINE
reads it, its name, cleaned (BOOKMARK-CLEAN-NAME), not empty and its path
beginning with /; comment lines (#) and lines of a kind a later release adds
\(@) are passed over. NIL, with the words saying why, when the file is not
read. Reads the file, so it is called in the background. Complexity: O(the
file's size)."
  (multiple-value-bind (fields lines) (read-copied-out-file path (state-version-line *bookmarks* 1))
    (declare (ignore fields))
    (if (stringp lines)
        (values nil lines)
        (let ((seen (make-hash-table :test 'equal)) (bookmarks '()) (bad 0))
          (dolist (line lines)
            (unless (member (char line 0) '(#\# #\@))
              (let* ((read (ignore-errors (parse-bookmark-line line)))
                     (name (and read (bookmark-clean-name (bookmark-name read)))))
                (cond ((or (null read) (zerop (length name)) (char/= #\/ (char (bookmark-path read) 0))) (incf bad))
                      ((gethash name seen))
                      (t (setf (gethash name seen) t)
                         (push (copy-bookmark read :name name) bookmarks))))))
          (values (nreverse bookmarks) bad)))))

(defun import-bookmarks (theirs bad ask &key (agree-hosts 'ask-bookmark-hosts))
  "Add THEIRS, bookmarks read from a file (READ-BOOKMARKS-FILE), to yours, and
return the words saying how many were added, skipped, replaced and renamed, how
many on other machines were left out, and BAD, how many lines of the file made
none. Those on machines Tuatara would ask about before connecting
\(REMOTE-HOST-KNOWN-P) are kept only when AGREE-HOSTS, called with those
machines' names and how many bookmarks are on them, says true; else they are
left out. One of a name none of yours has is added. One of the name and place
\(file and octet) of one of yours is skipped. For one of the name of one of yours
keeping another place, ASK is called with yours, theirs and the free name theirs
would take beside yours (NAME<2> and so on: FREE-NUMBERED-NAME), and says :OURS
to keep yours (skipped), :THEIRS to have theirs take its place (replaced), or
:BOTH to add theirs under that name (renamed). Everything is asked before
anything changes, so that when ASK signals QUIT nothing has. Those added are put
first, in their order; one replacing yours stands where yours stood. Called on
the editor's thread. Complexity: O(THEIRS), the buffers looked through for each
on another machine, and a question for each of the names both have that keep two
places."
  (let* ((far (remove-if-not (lambda (bookmark)
                               (let ((path (bookmark-path bookmark)))
                                 (and (remote-name-p path) (not (remote-host-known-p (remote-name-host path))))))
                             theirs))
         (left-out (if (and far (not (funcall agree-hosts
                                              (remove-duplicates (mapcar (lambda (bookmark)
                                                                           (remote-name-host (bookmark-path bookmark)))
                                                                         far)
                                                                 :test #'string= :from-end t)
                                              (length far))))
                       (length far)
                       0))
         (theirs (if (plusp left-out) (set-difference theirs far :test #'eq) theirs))
         (taken (make-hash-table :test 'equal)) (added '()) (replaced '()) (renamed 0) (skipped 0))
    (dolist (bookmark (append (state-list-entries *bookmarks*) theirs))
      (setf (gethash (bookmark-name bookmark) taken) t))
    (dolist (their theirs)
      (let ((ours (find-bookmark (bookmark-name their))))
        (cond ((null ours) (push their added))
              ((and (equal (bookmark-path ours) (bookmark-path their))
                    (eql (bookmark-offset ours) (bookmark-offset their)))
               (incf skipped))
              (t (let ((free (tuatara.text:free-numbered-name (bookmark-name their)
                                                              (lambda (name) (gethash name taken)))))
                   (ecase (funcall ask ours their free)
                     (:ours (incf skipped))
                     (:theirs (push their replaced))
                     (:both (setf (gethash free taken) t)
                      (incf renamed)
                      (push (copy-bookmark their :name free) added))))))))
    (state-list-replace *bookmarks* (reverse replaced))
    (state-list-put *bookmarks* (reverse added))
    (format nil "Bookmarks imported: ~d added, ~d skipped, ~d replaced, ~d renamed~[~:;, ~:*~d on other machines ~
                 left out~]; ~d bad line~:p"
            (- (length added) renamed) skipped (length replaced) renamed left-out bad)))

(defun ask-bookmark-hosts (hosts count)
  "Ask, answered by y or n, whether COUNT bookmarks read from a file, on the
machines HOSTS names, are added; true for y. Going to one of them connects
to its machine over ssh."
  (y-or-n-p* (format nil "Add ~[~;1 bookmark~:;~:*~d bookmarks~] on other machines?" count)
             :details (format nil "~{~a~^, ~}~%~%Going to one of them connects to its machine over ssh, which ~
                                   tells the machine your address and offers it your account name and keys."
                              (mapcar #'escape-controls hosts))))

(defun bookmark-place-words (bookmark)
  "Where BOOKMARK keeps its place, in words on one line: its file and the
octet, each control character in the file's name written as it is shown in
text (ESCAPE-CONTROLS)."
  (format nil "~a, octet ~:d" (escape-controls (abbreviated-path (bookmark-path bookmark))) (bookmark-offset bookmark)))

(defun ask-bookmark-conflict (ours theirs free)
  "Ask, answered by one key, what becomes of THEIRS, a bookmark read from a
file whose name OURS, one of yours keeping another place, has: \\`k' keeps
yours, :OURS; \\`t' takes theirs in its place, :THEIRS; \\`b' keeps both,
theirs under FREE, :BOTH. Where each keeps its place is shown beside the
question. \\`C-g' signals QUIT."
  (let ((key (read-key-choice (format nil "Bookmark ~a differs:" (escape-controls (bookmark-name ours)))
                              (list (cons "k" "keep yours")
                                    (cons "t" "take theirs in its place")
                                    (cons "b" (format nil "keep both, theirs as ~a" (escape-controls free))))
                              :details (format nil "Yours: ~a~%Theirs: ~a"
                                               (bookmark-place-words ours) (bookmark-place-words theirs)))))
    (cond ((string= key "k") :ours)
          ((string= key "t") :theirs)
          (t :both))))

(defun bookmarks-to-export (buffer)
  "The bookmarks \\[bookmark-export] copies out from BUFFER, the latest first:
in the bookmark manager, those marked (>); with none marked, and elsewhere,
all of them."
  (let ((all (state-list-entries *bookmarks*))
        (marked (and (typep (buffer-major-mode buffer) 'bookmarks-mode)
                     (mapcar #'car (list-marked buffer :marked)))))
    (if marked
        (remove-if-not (lambda (bookmark) (member (bookmark-name bookmark) marked :test #'string=)) all)
        all)))

(define-command bookmark-export (:cursors :once)
  "Copy bookmarks out to a new file you name, written as the bookmarks file
of the state directory is, so that \\[bookmark-import] reads it back, here or
on another machine: in the bookmark manager (\\[bookmark-manager]) those
marked (>), with none marked and elsewhere all of them. It is never written
over a file there: (2) and so on is put in its name instead. Nothing is
written in an evidence directory (*EVIDENCE-DIRECTORIES*). It is written in
the background."
  (let ((bookmarks (bookmarks-to-export (current-buffer))))
    (if (null bookmarks)
        (message "No bookmarks to export (\\[bookmark-set] sets one)")
        (let ((path (read-native-path (format nil "Export ~[~;1 bookmark~:;~:*~d bookmarks~] to: " (length bookmarks))
                                      :kind :any :writing t)))
          (if (null path)
              (message "No file named: nothing written")
              (copy-out-later nil path (lambda () (bookmarks-file-text bookmarks))))))))

(define-command bookmark-import (:cursors :once)
  "Add the bookmarks of a file you name, one \\[bookmark-export] wrote here
or on another machine, to yours. The file is read as data and nothing else,
in the background: a symbolic link, a directory or any other file that is not
a regular one is refused, as is one too large, and a line that makes no
bookmark is skipped and counted. A bookmark the same as one of yours, of its
name and place, is skipped; one of a new name is added, its file kept even
when it is not on this machine (the bookmark manager says it is gone).
Bookmarks on other machines (/ssh:HOST:PATH) that are not trusted servers
\(\\[server-manager]), and of which no file is open here, are added only when
you say y, asked once for all of them; with n they are left out. For one of
the name of one of yours keeping another place you are asked: keep yours,
take theirs in its place, or keep both, theirs called NAME<2> (the next
number free). \\`C-g' at a question stops the import, nothing changed. The
echo area then says how many were added, skipped, replaced, renamed and left
out, and how many lines were bad."
  (let ((path (read-native-path "Import bookmarks from: " :kind :file)))
    (when path
      (work-later nil "reading bookmarks"
                  (lambda () (multiple-value-list (read-bookmarks-file path)))
                  (lambda (read)
                    (destructuring-bind (theirs bad) read
                      (if (stringp bad)
                          (message "~a" bad)
                          (defer-action
                           (lambda ()
                             (handler-case (message "~a" (import-bookmarks theirs bad #'ask-bookmark-conflict))
                               (quit () (message "Import stopped: no bookmark changed"))))))))))))

(defun bookmarks-renamed (pairs)
  "Have the bookmarks in the files renamed by PAIRS, each (FROM . TO), or in a
directory renamed, lead to where those are now."
  (state-list-follow *bookmarks* (moved-path-function pairs)
                     :path #'bookmark-path
                     :renamed (lambda (bookmark path) (copy-bookmark bookmark :path path))))

(defun install-bookmarks ()
  "Bind the bookmarks' keys under \\`C-x m': \\`C-x m m' sets one, \\`C-x m b'
goes to one, \\`C-x m l' manages them (\\[bookmark-manager]), \\`C-x m d'
deletes one; and the manager's own. Have them follow files renamed."
  (pushnew 'bookmarks-renamed *files-renamed-functions*)
  (define-keys *global-keymap* '(("C-x m m" bookmark-set) ("C-x m b" bookmark-jump) ("C-x m l" bookmark-manager)
                                 ("C-x m d" bookmark-delete)))
  (entry-list-keys 'bookmarks-mode "the bookmark manager (\\[bookmark-manager])")
  (define-keys *bookmarks-keymap* '(("r" bookmark-rename) ("c" bookmark-set-categories) ("e" bookmark-export)
                                    ("i" bookmark-import))))

(commands-for-mode 'bookmarks-mode "the bookmark manager (\\[bookmark-manager])"
                   'bookmark-rename 'bookmark-set-categories)
