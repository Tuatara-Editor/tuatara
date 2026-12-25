;;;; lisp/files/paths-in-text.lisp --- Paths in the text: completed as typed, opened from the cursor.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Typing a slash in a path in a buffer (/etc/, ~/notes/, ./src/) lists the
;;;; entries of its directory beside the cursor. The directory is read on a
;;;; thread of its own, so a slow drive never holds typing up, and the list
;;;; opens when it is read, if the path is still being typed. The list is the
;;;; one completion at point shows (COMPLETE-IN-TEXT), its candidates those of
;;;; the questions for a file (DIRECTORY-CANDIDATES). C-x C-p opens the path at
;;;; the cursor as C-x C-f would: a directory in a list of it, a file in its
;;;; buffer.

(in-package #:tuatara.defaults)

(define-setting *complete-paths* t
  "Whether the entries of a directory are listed beside the cursor when a slash is
typed in a buffer after its name.
A path is a word with a slash in it (/etc/, ~/notes/, ./src/, or a file: link's),
one not starting with / or ~ taken from the directory the buffer stands in. The
list opens with nothing chosen; typing narrows it,
\\<popup>\\[popup-next] and \\[popup-previous] choose, \\[popup-insert] puts
the chosen one in (the first when none is chosen), and so does \\`RET' once one
is chosen; a directory put in lists its own entries in turn.
*COMPLETE-PATHS-MODES* says otherwise for the major modes it names.
- t: the entries are listed.
- nil: nothing is listed as paths are typed."
  :values boolean)

(define-setting *complete-paths-modes* '()
  "Major modes whose buffers list a path's directory as it is typed, or not,
whatever *COMPLETE-PATHS* says.
A mode counts for the modes made from it, the nearest one listed deciding.
- nil: no mode is named.
- a list of (MODE . ON): ON true or nil, MODE a major mode's name, with or
  without -mode, for example ((org-mode . nil) (prog-mode . t))."
  :values (list-of (cons symbol boolean)))

(defun complete-paths-p (buffer)
  "True when typing a path in BUFFER lists its directory: as
*COMPLETE-PATHS-MODES* says of its major mode or the nearest mode that mode
is made from, else as *COMPLETE-PATHS* says."
  (buffer-setting buffer :complete-paths (setting-in-force '*complete-paths-modes*)
                  *complete-paths*))

(defparameter *path-delimiters* "\"'`()[]{}<>,;|&="
  "The characters that end a path being typed, besides blanks: those that
stand around a path in a program or in prose.")

(defun path-part-p (char)
  "True when CHAR can be part of a path being typed: not a blank, nor one of
*PATH-DELIMITERS*."
  (not (or (blank-char-p char)
           (find char *path-delimiters*))))

(defun path-name-part-p (char)
  "True when CHAR can be part of the name a path's list completes: a part of
a path (PATH-PART-P) other than a slash."
  (and (char/= char #\/) (path-part-p char)))

(defun without-file-scheme (word)
  "WORD, a path as written in text, without the file: of a file: link."
  (if (and (> (length word) 5) (string= "file:" word :end2 5)) (subseq word 5) word))

(defun path-at-point (buffer position)
  "The path being typed at POSITION of BUFFER, as four values: where it
starts, where the name after its last slash starts and ends (octets), and its
directory part, up to that slash, as typed; NIL when the word there has no
slash before POSITION. A file: link's path is the part after file:."
  (let ((start (word-bounds-at buffer position #'path-part-p *popup-reach*)))
    (when (< start position)
      (let* ((typed (tuatara.buffer:buffer-string buffer :start start :end position))
             (skip (- (length typed) (length (without-file-scheme typed))))
             (slash (position #\/ typed :from-end t :start skip)))
        (when slash
          (let ((name-start (+ start (tuatara.text:string-octet-length typed :end (1+ slash)))))
            (values (+ start (tuatara.text:string-octet-length typed :end skip))
                    name-start
                    (nth-value 1 (word-bounds-at buffer name-start #'path-name-part-p *popup-reach*))
                    (subseq typed skip (1+ slash)))))))))

(defun path-directory (directory buffer)
  "The directory DIRECTORY, the directory part of a path typed in BUFFER,
names: a leading ~ is the home directory, and one not starting with / or ~ is
taken from the directory BUFFER stands in (BUFFER-DIRECTORY)."
  (tuatara.io:expand-path directory :directory (buffer-directory buffer)))

(defvar *path-listing* nil
  "The directory being read for the path typed, while it is: (BUFFER START
DIRECTORY GATHERING), the buffer and where in it the path starts, its
directory part as typed, and what reads it (START-GATHERING).")

(defun start-path-listing (editor)
  "After a command that typed a slash, or put in a directory from a list
beside the cursor, in a path being typed (PATH-AT-POINT): read the path's
directory on a thread of its own, for PATH-COMPLETION-TICK to list it once
read. Nothing is done where COMPLETE-PATHS-P says not, the buffer is
read-only or shown as a hex dump, or a list is shown already, nor for a
directory on another machine: only a question for a file reads one there."
  (let ((buffer (current-buffer)))
    (when (and (member (editor-last-command editor) '(self-insert-command popup-insert))
               (null (editor-popup editor))
               (not (editor-minibuffer-active editor))
               (eql (buffer-char-before buffer (tuatara.buffer:buffer-point buffer)) #\/)
               (not (buffer-read-only-p buffer))
               (not (tuatara.display:hex-view-p buffer))
               (complete-paths-p buffer))
      (multiple-value-bind (start name-start name-end directory)
          (path-at-point buffer (tuatara.buffer:buffer-point buffer))
        (declare (ignore name-start name-end))
        (let ((expanded (and start (not (remote-name-p directory))
                             ;; a path not from the root or ~ is in the buffer's directory, maybe there
                             (or (and (plusp (length directory)) (find (char directory 0) "/~"))
                                 (not (remote-name-p (buffer-directory buffer))))
                             (ignoring-errors-reported ("expanding ~a" directory)
                               (path-directory directory buffer))))
              (chosen (and *last-used-first* (chosen-paths))))
          (when expanded
            (when *path-listing* (stop-gathering (fourth *path-listing*)))
            ;; the entries read afresh for each path typed: their sizes and ages as they are now
            (setf *file-candidates-kept* nil)
            (setf *path-listing*
                  (list buffer start directory
                        (start-gathering "tuatara path completion"
                                         (lambda (give cancel)
                                           (declare (ignore cancel))
                                           (funcall give (path-listing-order
                                                          (ignoring-errors-reported ("listing ~a" expanded)
                                                            (directory-candidates expanded chosen))))))))))))))

(defun path-listing-order (candidates)
  "CANDIDATES, the entries of a directory as DIRECTORY-CANDIDATES gives them,
ranked for the list beside the cursor: among those that match as closely,
the directories first (those chosen lately first), then the files chosen
lately, then the others."
  (mapcar (lambda (c)
            (let ((directory (uiop:string-suffix-p (candidate-string c) "/"))
                  (rank (candidate-rank c)))
              (candidate-ranked c (cond (directory (or rank 500000))
                                        (rank (+ 1000000 rank))))))
          candidates))

(defun path-completion-tick (editor)
  "Tick function: once the directory of the path typed is read, list its
entries beside the cursor, if that path is still being typed there and no
other list is shown; :WAITING while it is being read, the reading waking the
editor (*TICK-FUNCTIONS*)."
  (let ((listing *path-listing*))
    (when listing
      (destructuring-bind (buffer start directory gathering) listing
        (multiple-value-bind (found done) (take-gathered gathering)
          (if (not done)
              :waiting
              (let ((window (editor-window editor)))
                (setf *path-listing* nil)
                (when (and (first found) window
                           (eq (tuatara.display:window-buffer window) buffer)
                           (null (editor-popup editor))
                           (not (editor-minibuffer-active editor)))
                  (multiple-value-bind (now name-start name-end now-directory)
                      (path-at-point buffer (tuatara.buffer:buffer-point buffer))
                    (when (and (eql now start) (equal now-directory directory))
                      (complete-in-text buffer name-start name-end (first found)
                                        :constituent #'path-name-part-p :auto t))))
                nil)))))))

;;; Opening the path at the cursor

(defun path-around (buffer position)
  "The path in the text around POSITION of BUFFER, as typed, the word there
made of what a path is made of (PATH-PART-P), a file: link's without its
file:. A file:// address is read as one (URI-PATH): its %XX escapes decoded,
and none of a computer other than this one taken. NIL when there is none."
  (multiple-value-bind (start end) (word-bounds-at buffer position #'path-part-p *popup-reach*)
    (when (< start end)
      (let ((word (tuatara.buffer:buffer-string buffer :start start :end end)))
        (if (and (> (length word) 7) (string-equal "file://" word :end2 7))
            (uri-path word)
            (without-file-scheme word))))))

(defun existing-path (typed buffer)
  "The native name of what TYPED, a path in the text of BUFFER, names, with
no . or .. in it (TUATARA.IO:CLEAN-PATH): taken from the directory BUFFER
stands in when it does not start with / or ~ (PATH-DIRECTORY), or without the
full stop, comma, colon or the like that ends a sentence after it; NIL when
nothing is there."
  (flet ((there (path)
           (let ((native (ignoring-errors-reported ("expanding ~a" path)
                           (tuatara.io:clean-path (tuatara.io:native (path-directory path buffer))))))
             (and native (tuatara.io:path-kind native) native))))
    (or (there typed)
        (let ((trimmed (string-right-trim ".,:;!?" typed)))
          (and (plusp (length trimmed)) (string/= trimmed typed) (there trimmed))))))

(define-command open-path-at-point ()
  "Open the file or directory whose path is at the cursor in the text, as
\\[find-file] opens it: a directory (/etc/, ~/notes/) in a list of it, a file
\(~/notes/todo.org, ./README.org, or a file: link's) in its buffer. A path not
starting with / or ~ is taken from the directory the buffer stands in. With a
prefix argument (\\[universal-argument] \\[open-path-at-point]), open it safely,
as \\[find-file-safely] does; a path written in a buffer opened safely is always
opened safely. A path that names nothing is said, not made. The path is
remembered as chosen lately (NOTE-VISITED-PATH) unless it opened safely."
  (let* ((b (current-buffer))
         (typed (path-around b (tuatara.buffer:buffer-point b)))
         (native (and typed (existing-path typed b))))
    (cond ((null typed) (message "No path at point"))
          ((null native) (message "No file or directory: ~a" typed))
          (t (let ((buffer (visit-path native :safe (or (and (prefix-argument) t) (tuatara.io:safe-visit-p b)))))
               ;; a path written in a file opened safely is evidence too: not remembered
               (unless (tuatara.io:safe-visit-p b)
                 (note-visited-path native buffer
                                    :directory (eq :directory (tuatara.io:path-kind native)))))))))

(defun install-paths-in-text (editor)
  "List the entries of a path's directory beside the cursor as the path is
typed in a buffer (*COMPLETE-PATHS*, *COMPLETE-PATHS-MODES*), and bind
\\`C-x C-p' to \\[open-path-at-point]."
  (pushnew 'start-path-listing (editor-post-command-functions editor))
  (pushnew 'path-completion-tick *tick-functions*)
  (define-key *global-keymap* "C-x C-p" 'open-path-at-point))

(defun path-uri (path)
  "The file: address of the native PATH, its characters other than letters,
digits and -._~/ encoded (URL-PATH)."
  (concatenate 'string "file://" (tuatara.io:url-path (tuatara.io:native path))))

(defun uri-path (uri &key (hosts '("localhost")))
  "The native path of URI, a file: address (a uniform resource identifier, URI),
its . and .. taken as they lead; NIL for another kind of address, one holding a
null (NUL), and one not from the root or of a computer other than those
HOSTS name (in any case); only file:///PATH and file://HOST/PATH are taken."
  (when (and (stringp uri) (> (length uri) 7) (string-equal "file://" uri :end2 7))
    (let* ((rest (subseq uri 7))
           (slash (position #\/ rest)))
      (when (and slash (or (zerop slash) (member (subseq rest 0 slash) hosts :test #'string-equal)))
        (let ((path (tuatara.io:percent-decoded (subseq rest slash))))
          (and (not (find (code-char 0) path)) (tuatara.io:clean-path path)))))))
