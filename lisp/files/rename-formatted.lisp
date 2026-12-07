;;;; lisp/files/rename-formatted.lisp --- Files given formatted names, their headers written and saved.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file already there is given a formatted name (formatted.lisp): its
;;;; identifier kept, or made from when it was last changed, a title and
;;;; keywords asked for, its signature and extension kept. A file of a kind with
;;;; a header (*FORMATTED-FILE-TYPES*) gets the header, or has the title and
;;;; keywords in its header written anew, and is saved at once, so that many
;;;; files renamed one after another need nothing more. A file open with
;;;; changes not saved keeps them: its header is not written, and that is said.
;;;; The buffers visiting a file renamed follow it. One command renames with
;;;; a title and keywords asked for, the other changes only the keywords of
;;;; many files at once.

(in-package #:tuatara.defaults)

(defun file-identifier-time (path)
  "The universal time the file at PATH was last changed."
  (let ((stamp (tuatara.io:path-stamp path)))
    (if stamp
        (mtime-universal-time (tuatara.io:stamp-mtime stamp))
        (get-universal-time))))

(defun formatted-rename-target (path title keywords &optional taken)
  "The formatted name the file at PATH gets with TITLE and KEYWORDS, as two
values: the new name, and its identifier. Its identifier and signature are
kept; a file with none gets the identifier of when it was last changed, the
next second's when another file in its directory has that one. TAKEN, a
table of directories, holds for each the identifiers taken there
\(IDENTIFIERS-TAKEN), its directory read only when it has none yet."
  (let ((name (tuatara.io:native-file-name path)))
    (multiple-value-bind (identifier signature) (name-parts name)
      (let* ((directory (tuatara.io:parent-path path))
             (identifier (or identifier
                             (unique-identifier directory (file-identifier-time path)
                                                (if taken
                                                    (or (gethash directory taken)
                                                        (setf (gethash directory taken) (identifiers-taken directory)))
                                                    (identifiers-taken directory)))))
             (plain (formatted-file-name identifier title keywords (name-extension name))))
        (values (if (and signature (plusp (length signature)))
                    (concatenate 'string identifier "==" signature (subseq plain (length identifier)))
                    plain)
                identifier)))))

(defun header-line-prefixes (style)
  "What begins the lines of a header of STYLE that hold the title and the
keywords, as two values."
  (ecase style
    (:org (values "#+title:" "#+filetags:"))
    ((:text :markdown) (values "title:" "tags:"))))

(defun header-prefix-p (prefix line)
  "True when LINE begins with PREFIX, case ignored (#+TITLE: as #+title:)."
  (and (>= (length line) (length prefix)) (string-equal prefix line :end2 (length prefix))))

(defun text-header-line-p (line)
  "True when LINE can be one of a text file's header, either a field (a name and a
colon, as title: and tags:) or a line of dashes under them."
  (let ((colon (position #\: line)))
    (or (and colon
             (plusp colon)
             (every (lambda (c) (or (alphanumericp c) (char= c #\_) (char= c #\-))) (subseq line 0 colon)))
        (and (plusp (length line)) (every (lambda (c) (char= c #\-)) (string-trim " " line))))))

(defun header-lines-end (lines style)
  "How many of LINES, a file's first, are its header of STYLE; 0 when it has none."
  (ecase style
    (:org (or (position-if-not (lambda (line) (uiop:string-prefix-p "#+" line)) lines) (length lines)))
    (:text (if (and lines (header-prefix-p "title:" (first lines)))
               (or (position-if-not #'text-header-line-p lines) (length lines))
               0))
    (:markdown (if (and lines (string= "---" (string-trim " " (first lines))))
                   (let ((end (position "---" lines :start 1 :test (lambda (a b) (string= a (string-trim " " b))))))
                     (if end (1+ end) 0))
                   0))))

(defparameter *crlf* (coerce '(#\Return #\Newline) 'string)
  "A carriage return and a line feed (CR LF), the end of a line as some systems write it.")

(defun text-with-header (text type title keywords identifier time)
  "TEXT, a file of TYPE (an entry of *FORMATTED-FILE-TYPES*), with its header
saying TITLE and KEYWORDS: the lines holding them written anew when it has a
header, else the header a new file of TYPE has put before it. Lines ending in
carriage return and line feed (CR LF) keep those ends; NIL for TEXT with lines
of both ends, left as it is."
  (cond ((null (search *crlf* text)) (%text-with-header text type title keywords identifier time))
        ;; every line ending in CR LF, or none: else which a new line takes is not known
        ((/= (count #\Newline text) (search-count *crlf* text)) nil)
        (t (crlf-newlines (%text-with-header (lf-newlines text) type title keywords identifier time)))))

(defun markdown-keyword-item-p (line style)
  "True when LINE, of a header of STYLE, is an item of a list of keywords a
line each under tags: (Markdown's), which the keywords written replace."
  (and (eq style :markdown)
       (uiop:string-prefix-p "-" (string-left-trim '(#\Space #\Tab) line))
       (not (string= "---" (string-trim " " line)))))

(defun header-field (prefix line value)
  "LINE, a header line beginning with PREFIX, saying VALUE instead: the prefix
as the line has it (#+TITLE: kept in capitals) and the spaces after it kept,
one space when there were none."
  (let* ((after (subseq line (length prefix)))
         (gap (subseq after 0 (or (position-if-not (lambda (c) (char= c #\Space)) after) (length after)))))
    (concatenate 'string (subseq line 0 (length prefix)) (if (string= gap "") " " gap) value)))

(defun rewritten-header (lines style title keywords)
  "LINES, the lines of a header of STYLE, with the title's line saying TITLE
and the keywords' line KEYWORDS, a Markdown list of keywords under it left
out. A header with no keywords' line has one put after its title's line, and
one with no title's line has both put at its top (after the --- that opens
Markdown's)."
  (multiple-value-bind (title-prefix keywords-prefix) (header-line-prefixes style)
    (let* ((title (if (eq style :markdown) (format nil "~s" title) title))
           (in-keywords nil) (titled nil) (written nil)
           (header (loop for line in lines
                         for kept = (cond ((and in-keywords (markdown-keyword-item-p line style)) nil)
                                          ((header-prefix-p title-prefix line)
                                           (setf in-keywords nil titled t)
                                           (header-field title-prefix line title))
                                          ((header-prefix-p keywords-prefix line)
                                           (setf written t in-keywords t)
                                           (header-field keywords-prefix line keywords))
                                          (t (setf in-keywords nil) line))
                         when kept collect kept))
           (missing (append (unless titled (list (concatenate 'string title-prefix " " title)))
                            (unless written (list (concatenate 'string keywords-prefix " " keywords)))))
           (at (if titled
                   (1+ (position-if (lambda (line) (header-prefix-p title-prefix line)) header))
                   (if (eq style :markdown) 1 0))))
      (append (subseq header 0 at) missing (subseq header at)))))

(defun %text-with-header (text type title keywords identifier time)
  "TEXT-WITH-HEADER for TEXT whose lines end in line feeds alone."
  (destructuring-bind (name extension style header) type
    (declare (ignore name extension header))
    (let* ((lines (uiop:split-string text :separator '(#\Newline)))
           (end (header-lines-end lines style)))
      (if (zerop end)
          (concatenate 'string (formatted-file-header-text type title keywords identifier time) text)
          (format nil "~{~a~^~%~}"
                  (append (rewritten-header (subseq lines 0 end) style title
                                            (header-keywords style (name-keywords keywords)))
                          (subseq lines end)))))))

(defparameter *formatted-header-limit* (* 8 1024 1024)
  "The most octets of a file, or of the buffer visiting it, whose header
renaming it writes: it is read and written whole as the command waits, so a
larger one is renamed with its header as it is, and that is said.")

(defun write-formatted-header (path title keywords identifier)
  "Write the header of the file at PATH, when its kind has one, saying TITLE
and KEYWORDS, and save it at once: in the buffer visiting it and saved from
there, or on the disk, of at most *FORMATTED-HEADER-LIMIT* octets either way.
Returns a sentence when it was not written, else NIL."
  (let* ((name (tuatara.io:native-file-name path))
         (type (and (not (encrypted-name-p name)) (formatted-file-type-for (name-extension name))))
         (time (or (identifier-time identifier) (get-universal-time)))
         (buffer (buffer-visiting path)))
    (cond ((null type) nil)
          ((and buffer (tuatara.buffer:buffer-modified-p buffer))
           (format nil "~a has changes not saved: its header was not written" name))
          ((and buffer (buffer-read-only-p buffer))
           (format nil "~a is read-only in its buffer: its header was not written" name))
          ((> (if buffer (tuatara.buffer:buffer-size buffer) (tuatara.io:path-size path)) *formatted-header-limit*)
           (format nil "~a is larger than ~a (*formatted-header-limit*): its header was not written"
                   name (octets-words *formatted-header-limit*)))
          (buffer
           (let* ((old (tuatara.buffer:buffer-string buffer))
                  (new (and (text-octets-p old (tuatara.text:rope-octets (tuatara.buffer:buffer-text buffer)))
                            (text-with-header old type title keywords identifier time))))
             (cond ((null new) (not-text-words name))
                   ((string= old new) nil)
                   (t (tuatara.buffer:widen-buffer buffer)
                      (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) new)
                      (unless (save-buffer-with-care buffer :quiet t)
                        (format nil "~a has its header written but not saved" name))))))
          (t
           (let* ((octets (tuatara.io:file-octets path :limit *formatted-header-limit*))
                  (old (ignoring-errors-reported ("reading ~a as text" path)
                         (sb-ext:octets-to-string octets :external-format :utf-8)))
                  (new (and old (text-octets-p old octets) (text-with-header old type title keywords identifier time))))
             (cond ((null new) (not-text-words name))
                   (t (unless (string= old new)
                        (tuatara.io:write-text-file (tuatara.text:string->rope new) path))
                      nil)))))))

(defun not-text-words (name)
  "Why the header of the file NAME was not written: it is not all text, or
its lines end two ways."
  (format nil "~a is not all text, or its lines end two ways: its header was not written" name))

(defun text-octets-p (text octets)
  "True when TEXT is all of OCTETS, as UTF-8, octet for octet: nothing in them
that is not text, so that writing TEXT back changes nothing else."
  (equalp (tuatara.text:string-octets text) octets))

(defun rename-file-formatted (path title keywords &optional taken)
  "Give the file at PATH the formatted name TITLE and KEYWORDS make, its header
written and saved when its kind has one; the buffers visiting it follow.
Returns the new path, and as a second value a sentence of what was not done.
TAKEN is as FORMATTED-RENAME-TARGET takes it. A file a buffer visits safely
is refused, left as it is."
  (let ((safe (buffer-visiting path)))
    (when (and safe (tuatara.io:safe-visit-p safe))
      (refuse "~a is visited safely in ~a: not renamed"
              (tuatara.io:native-file-name path) (tuatara.buffer:buffer-name safe))))
  (multiple-value-bind (name identifier) (formatted-rename-target path title keywords taken)
    ;; renamed first: a header that cannot be written then leaves the name given and says so
    (let ((to (tuatara.io:path-join (tuatara.io:parent-path path) name)))
      (unless (string= (tuatara.io:native path) to)
        (rename-path-following (tuatara.io:native path) to :tell nil))
      (values to (handling-errors-reported ("writing the header of ~a" to)
                     (write-formatted-header to title keywords identifier)
                   (error (e) (format nil "its header was not written: ~a" e)))))))

(defun rename-formatted-targets ()
  "The files a rename to formatted names works on: the marked ones in a list
of a directory (those of the directory it shows), or the one on its line,
else the current buffer's file. Refused in a buffer opened safely, whose
files stay as they are."
  (let ((buffer (current-buffer)))
    (when (tuatara.io:safe-visit-p buffer)
      (refuse "~a is opened safely: its files are not renamed" (tuatara.buffer:buffer-name buffer)))
    (or (rimu-chosen-paths buffer :files-only t :here-only t)
        (let ((file (tuatara.buffer:buffer-file buffer)))
          (and file (list (tuatara.io:native file)))))))

(defun title-for-renaming (path)
  "The title of the file at PATH when it is renamed: offered by
\\[rename-formatted], kept by \\[rename-formatted-keywords]. For a kind of
file with a header, the title its header says, as it is written there; else
the title its formatted name has, in words; else its name without its
extension."
  (let ((name (tuatara.io:native-file-name path)))
    (or (and (not (encrypted-name-p name)) (formatted-file-type-for (name-extension name))
             (note-front-matter path))
        (multiple-value-bind (identifier signature title) (name-parts name)
          (declare (ignore identifier signature))
          (if title
              (substitute #\Space #\- title)
              (file-name-base-of name))))))

(defun rename-paths-formatted (paths title-and-keywords)
  "Give each of PATHS a formatted name (RENAME-FILE-FORMATTED), its title and
keywords the two values TITLE-AND-KEYWORDS, a function of the path, gives;
say how many were renamed and what was not done, and have the lists showing
them read again, those renamed before it was given up too (\\[keyboard-quit]
at a question). Each directory is read once for the identifiers taken there."
  (let ((done 0) (notes '()) (last nil) (taken (make-hash-table :test 'equal)))
    (unwind-protect
         (dolist (path paths)
           (multiple-value-bind (title keywords) (funcall title-and-keywords path)
             (handling-errors-reported ("renaming ~a" path)
                 (multiple-value-bind (to note) (rename-file-formatted path title keywords taken)
                   (incf done) (setf last (tuatara.io:native-file-name to)) (push note notes))
               (error (e) (push (format nil "~a: ~a" (tuatara.io:native-file-name path) e) notes)))))
      (message "~:[~d file~:p renamed~*~;Renamed to ~*~a~]~@[; ~{~a~^; ~}~]"
               (= done 1) done last (reverse (remove nil notes)))
      (paths-changed (mapcar #'tuatara.io:native paths)))))

(define-command rename-formatted (:cursors :once)
  "Give a file a formatted name: its identifier kept, or made from when it was
last changed; a title and keywords asked for, the file's own offered; its
extension kept. An Org, text or Markdown file gets the header of its kind, or
the title and keywords in its header written anew, and is saved at once. The
current buffer's file, or in a list of a directory the marked files, one after
another, or the one on the line. No keywords typed keeps those it has. The
buffers visiting a file follow it."
  (let ((paths (rename-formatted-targets)))
    (if (null paths)
        (message "No file to rename here")
        ;; the names' keywords are looked for once, for all the questions
        (let ((listing (multiple-value-list (list-formatted-keywords))))
          (unwind-protect
               (rename-paths-formatted
                paths
                (lambda (path)
                  (let* ((name (tuatara.io:native-file-name path))
                         (title (read-string (format nil "Title of ~a: " name) :initial (title-for-renaming path)))
                         (kept (name-keyword-list name))
                         (keywords (read-keywords (format nil "Keywords of ~a: " name) listing
                                                  (and kept (format nil "Nothing typed keeps ~{~a~^, ~}." kept)))))
                    (values title (or keywords kept)))))
            (when (second listing) (stop-gathering (second listing))))))))

(define-command rename-formatted-keywords (:cursors :once)
  "Give files formatted names with other keywords, their titles kept, asked
for once for them all: the current buffer's file, or in a list of a
directory the marked files or the one on the line. Headers are written and
saved as \\[rename-formatted] writes them. No keywords given takes them off
every file, asked first."
  (let ((paths (rename-formatted-targets)))
    (if (null paths)
        (message "No file to rename here")
        (let* ((what (format nil "~:[~d files~;~*~a~]" (= 1 (length paths))
                             (length paths) (tuatara.io:native-file-name (first paths))))
               (keywords (read-keywords (format nil "Keywords of ~a: " what))))
          (if (and (null keywords)
                   (not (y-or-n-p* (format nil "Take the keywords off ~a?" what)
                                   :details "No keywords were given; the files are renamed with none.")))
              (message "Nothing renamed")
              (rename-paths-formatted paths (lambda (path) (values (title-for-renaming path) keywords))))))))
