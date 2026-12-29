;;;; lisp/files/rename-formatted.lisp --- Files given formatted names, their headers written and saved.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file already there is given a formatted name (formatted.lisp): its
;;;; identifier kept, or taken from its header, or made from when it was last
;;;; changed, a title and keywords asked for, its signature and extension kept.
;;;; A file of a kind with a header (*FORMATTED-FILE-TYPES*) gets the header, or
;;;; has the title and keywords in its header written anew, and is saved at
;;;; once, so that many files renamed one after another need nothing more. A
;;;; file open with changes not saved keeps them: its header is not written, and
;;;; that is said. The buffers visiting a file renamed follow it. One command
;;;; renames with a title and keywords asked for, the other changes only the
;;;; keywords of many files at once.

(in-package #:tuatara.defaults)

(defun file-identifier-time (path)
  "The universal time the file at PATH was last changed."
  (let ((stamp (tuatara.io:path-stamp path)))
    (if stamp
        (stamp-modified-time stamp)
        (get-universal-time))))

(defun formatted-rename-target (path title keywords &optional taken)
  "The formatted name the file at PATH gets with TITLE and KEYWORDS, as three
values: the new name, its identifier, and the identifier its header gives
when another file has it, or NIL. Its identifier and signature are kept. A
file whose name has no identifier takes the one its header gives
\(NOTE-FRONT-MATTER), unless another file in its directory has it; else that
of when it was last changed, the next second's when another file there has
that one. TAKEN, a table of directories, holds for each the identifiers taken
there (IDENTIFIERS-TAKEN), its directory read only when it has none yet."
  (let ((name (tuatara.io:native-file-name path)) (given-up nil))
    (multiple-value-bind (identifier signature) (name-parts name)
      (let* ((directory (tuatara.io:parent-path path))
             (identifier
               (or identifier
                   (let ((taken (if taken
                                    (or (gethash directory taken)
                                        (setf (gethash directory taken) (identifiers-taken directory)))
                                    (identifiers-taken directory)))
                         (header (and (not (encrypted-name-p name)) (nth-value 2 (note-front-matter path)))))
                     (if (and header (not (gethash header taken)))
                         (setf (gethash header taken) header)
                         (progn (setf given-up header)
                                (unique-identifier directory (file-identifier-time path) taken))))))
             (signature (if (and signature (plusp (length signature))) (concatenate 'string "==" signature) ""))
             (plain (formatted-file-name identifier title keywords (name-extension name)
                                         :most (- 255 (tuatara.text:string-octet-length signature)))))
        (values (concatenate 'string identifier signature (subseq plain (length identifier)))
                identifier
                given-up)))))

(defun text-with-header (text type title keywords identifier time &optional with-identifier)
  "TEXT, a file of TYPE (an entry of *FORMATTED-FILE-TYPES*), with its header
saying TITLE and KEYWORDS, and IDENTIFIER too WITH-IDENTIFIER: the lines holding
them written anew when it has a header (NOTE-HEADER), else the header a new file
of TYPE has put before it, in Org after a drawer of properties and comments at
the top. A byte order mark stays first. Lines ending in carriage return and line
feed (CR LF) keep those ends; NIL for TEXT with lines of both ends, left as it
is."
  (multiple-value-bind (text mark) (without-order-mark text)
    (flet ((anew (text) (%text-with-header text type title keywords identifier time with-identifier)))
      (let ((new (cond ((null (search tuatara.buffer:+crlf+ text)) (anew text))
                       ;; every line ending in CR LF, or none: else which a new line takes is not known
                       ((/= (count #\Newline text) (count-substring tuatara.buffer:+crlf+ text)) nil)
                       (t (crlf-newlines (anew (lf-newlines text)))))))
        (and new (concatenate 'string mark new))))))

(defun header-field (line from value)
  "LINE, a line of a header, saying VALUE from its character FROM on
\(HEADER-FIELD-PARTS): its name and the spaces after it as the line has them
\(#+TITLE: kept in capitals), one space when there were none."
  (let ((before (subseq line 0 from)))
    (concatenate 'string before (if (find (char before (1- from)) '(#\Space #\Tab)) "" " ") value)))

(defun field-left-open-p (value)
  "True when VALUE, what a field's line says, begins a list in [] that it does
not end."
  (and (uiop:string-prefix-p "[" value) (not (find #\] value))))

(defun rewritten-header (lines syntax title keywords &optional identifier)
  "LINES, the lines of a header whose fields are written as SYNTAX
\(NOTE-HEADER), with the title's line saying TITLE and the keywords' line
KEYWORDS, the rest of a list of keywords on the lines under it left out, and
with IDENTIFIER its identifier's line, when it has one, saying IDENTIFIER. A
header with no keywords' line has one put after its title's line, and one with
no title's line has both put at its top (after the line that opens Markdown's)."
  (multiple-value-bind (title-name keywords-name) (header-field-names syntax)
    (let ((markdown (member syntax '(:yaml :toml)))
          (titled nil) (written nil)
          (rest :none) ; the keywords' list going on: :ITEMS a line each, :OPEN to its ]
          (in-table nil)
          (header '()))
      (dolist (line lines)
        (multiple-value-bind (name from) (and (not in-table) (header-field-parts line syntax))
          (cond ((eq rest :open) (when (find #\] line) (setf rest :none)))
                ((and (eq rest :items) (null name) (not (string= "---" (string-right-trim " " line)))
                      (uiop:string-prefix-p "-" (string-left-trim '(#\Space #\Tab) line))))
                ((and name (not titled) (string-equal name title-name))
                 (setf rest :none)
                 (push (header-field line from title) header)
                 (setf titled (length header)))
                ((and name (not written) (string-equal name keywords-name))
                 (setf written t
                       rest (cond ((and markdown (field-left-open-p (subseq line from))) :open)
                                  ((eq syntax :yaml) :items)
                                  (t :none)))
                 (push (header-field line from keywords) header))
                ((and name identifier (string-equal name "identifier"))
                 (setf rest :none)
                 (push (header-field line from identifier) header))
                (t (setf rest :none)
                   (when (and (eq syntax :toml) (uiop:string-prefix-p "[" line)) (setf in-table t))
                   (push line header)))))
      (flet ((field (name value)
               (format nil (ecase syntax (:org "#+~a: ~a") ((:text :yaml) "~a: ~a") (:toml "~a = ~a")) name value)))
        (let ((header (nreverse header))
              (missing (append (unless titled (list (field title-name title)))
                               (unless written (list (field keywords-name keywords)))))
              (at (or titled (if markdown 1 0))))
          (append (subseq header 0 at) missing (subseq header at)))))))

(defun %text-with-header (text type title keywords identifier time with-identifier)
  "TEXT-WITH-HEADER for TEXT whose lines end in line feeds alone."
  (let ((style (third type))
        (lines (uiop:split-string text :separator '(#\Newline))))
    (multiple-value-bind (start end syntax) (note-header lines style)
      (if (= start end)
          (format nil "~{~a~%~}~a~{~a~^~%~}" (subseq lines 0 start)
                  (formatted-file-header-text type title keywords identifier time)
                  (subseq lines start))
          (format nil "~{~a~^~%~}"
                  (append (subseq lines 0 start)
                          (rewritten-header (subseq lines start end) syntax
                                            (if (eq style :markdown) (format nil "~s" title) title)
                                            (header-keywords style (name-keywords keywords))
                                            (and with-identifier
                                                 (if (eq style :markdown) (format nil "~s" identifier) identifier)))
                          (subseq lines end)))))))

(defparameter *formatted-header-limit* (* 8 1024 1024)
  "The most octets of a file, or of the buffer visiting it, whose header
renaming it writes: it is read and written whole as the command waits, so a
larger one is renamed with its header as it is, and that is said.")

(defun write-formatted-header (path title keywords identifier &optional with-identifier)
  "Write the header of the file at PATH, when its kind has one, saying TITLE
and KEYWORDS, and IDENTIFIER in its identifier's line WITH-IDENTIFIER, and
save it at once: in the buffer visiting it and saved from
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
                            (text-with-header old type title keywords identifier time with-identifier))))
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
                  (new (and old (text-octets-p old octets)
                            (text-with-header old type title keywords identifier time with-identifier))))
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

(defun rename-file-formatted (path title keywords &optional (target (multiple-value-list
                                                                     (formatted-rename-target path title keywords))))
  "Give the file at PATH the formatted name TITLE and KEYWORDS make, its header
written and saved when its kind has one; the buffers visiting it follow.
Returns the new path, as a second value a sentence of what was not done, and
as a third, when the identifier its header gave is another file's in its
directory, words saying so: its name and header then get a new one.
TARGET is what FORMATTED-RENAME-TARGET gives, in a list. A file a buffer visits safely
is refused, left as it is."
  (let ((safe (buffer-visiting path)))
    (when (and safe (tuatara.io:safe-visit-p safe))
      (refuse "~a is visited safely in ~a: not renamed"
              (tuatara.io:native-file-name path) (tuatara.buffer:buffer-name safe))))
  (destructuring-bind (name identifier given-up) target
    ;; renamed first: a header that cannot be written then leaves the name given and says so
    (let ((to (tuatara.io:path-join (tuatara.io:parent-path path) name)))
      (unless (string= (tuatara.io:native path) to)
        (rename-path-following (tuatara.io:native path) to :tell nil))
      (let ((note (handling-errors-reported ("writing the header of ~a" to)
                      (write-formatted-header to title keywords identifier given-up)
                    (error (e) (format nil "its header was not written: ~a"
                                       (tuatara.runtime:failure-words e :said t))))))
        (values to note
                (and given-up
                     (format nil "its header's identifier ~a is another file's there, so it is ~a"
                             given-up identifier)))))))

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
them read again. They are renamed once all the questions are answered, or those
answered before it was given up (\\[keyboard-quit] at one). Each directory is
read once for the identifiers taken there."
  (let ((done 0) (notes '()) (last nil) (taken (make-hash-table :test 'equal)) (answered '()))
    (unwind-protect
         (dolist (path paths)
           (push (cons path (multiple-value-list (funcall title-and-keywords path))) answered))
      (flet ((attempt (path function)
               (handling-errors-reported ("renaming ~a" path)
                   (funcall function)
                 (error (e)
                   (push (format nil "~a: ~a" (tuatara.io:native-file-name path)
                                 (tuatara.runtime:failure-words e :said t))
                         notes)
                   nil))))
        (let ((targets (loop for (path title keywords) in (reverse answered)
                             for target = (attempt path (lambda ()
                                                          (multiple-value-list
                                                           (formatted-rename-target path title keywords taken))))
                             when target collect (list path title keywords target))))
          (call-with-outside-names
           (loop for (path nil nil (name)) in targets
                 collect (cons (tuatara.io:native path) (tuatara.io:path-join (tuatara.io:parent-path path) name)))
           (lambda ()
             (loop for (path title keywords target) in targets
                   do (attempt path
                               (lambda ()
                                 (multiple-value-bind (to note identifier)
                                     (rename-file-formatted path title keywords target)
                                   (incf done)
                                   (setf last (tuatara.io:native-file-name to))
                                   (push note notes)
                                   ;; the file is named before it when the message does not name it already
                                   (when identifier
                                     (push (format nil "~@[~a: ~]~a" (and (rest paths) last) identifier)
                                           notes))))))))))
      (message "~:[~d file~:p renamed~*~;Renamed to ~*~a~]~@[; ~{~a~^; ~}~]"
               (= done 1) done last (reverse (remove nil notes)))
      (paths-changed (mapcar #'tuatara.io:native paths)))))

(define-command rename-formatted (:cursors :once)
  "Give a file a formatted name: the identifier its name has kept, else the one
its header has, else one made from when it was last changed; when another
file there has its header's, a new one is made and written in its header too,
said so. A title and keywords are asked for, the file's own offered; its
extension kept. An Org, text or Markdown file gets the header of its kind, or
the title and keywords in its header written anew, and is saved at once. The
current buffer's file, or in a list of a directory the marked files, one after
another, or the one on the line. No keywords typed keeps those it has. The
buffers visiting a file follow it."
  (let ((paths (rename-formatted-targets)))
    (if (null paths)
        (message "No file to rename here")
        ;; the names' keywords are looked for once, for all the questions
        (let ((listing (list-formatted-keywords)))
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
            (stop-gathering (second listing)))))))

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
