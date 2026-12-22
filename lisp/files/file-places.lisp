;;;; lisp/files/file-places.lisp --- A place in a file or directory, found again after the text has changed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What bookmarks and registers keep of a place: the file or directory, the octet
;;;; in it, the text that followed, and whether the file was opened safely. Made
;;;; from a buffer, found again in a buffer, gone to by visiting the file. Where
;;;; point was in each file is places.lisp.

(in-package #:tuatara.defaults)

(defparameter *file-place-context-length* 32
  "How many characters after a place it keeps, to find the place again once the
text before it has changed.")

(defun place-context (text)
  "TEXT as a place keeps it to be found again by: its first
*FILE-PLACE-CONTEXT-LENGTH* characters at most."
  (subseq text 0 (min (length text) *file-place-context-length*)))

(define-record (file-place (:constructor make-file-place (path offset context safe)) (:copier nil))
  "A place in the file or directory at PATH: the octet OFFSET in it, the text that
followed it (CONTEXT), and SAFE when the file was opened safely."
  (path nil :documentation "The path of the file or directory FILE-PLACE is in.")
  (offset nil :documentation "The octet offset of FILE-PLACE in its file.")
  (context nil :documentation "The text that followed FILE-PLACE when it was taken.")
  (safe nil :documentation "True when the file of FILE-PLACE was opened safely."))

(defun file-place-target (buffer)
  "What a place of BUFFER is in: its file, /ssh:HOST:/path for one on another
machine, or the directory a directory list shows; NIL for a buffer of neither."
  (or (buffer-visited-name buffer)
      (and (buffer-mode-named-p buffer 'rimu-mode) (buffer-directory buffer))))

(defun character-start (buffer octet)
  "OCTET of BUFFER, or the start of the character it falls inside, as far as
the text goes."
  (tuatara.text:rope-char-start (tuatara.buffer:buffer-text buffer) (min octet (tuatara.buffer:buffer-size buffer))))

(defun text-after-place (buffer position)
  "The text after POSITION of BUFFER a place keeps: *FILE-PLACE-CONTEXT-LENGTH*
characters at most, up to a tab. None of an encrypted file's text
\(BUFFER-PLAINTEXT-P), which is kept nowhere: such a place is found again by
its offset alone."
  (if (tuatara.io:buffer-plaintext-p buffer)
      ""
      (let* ((start (character-start buffer position))
             (limit (* 4 *file-place-context-length*))
             (text (tuatara.buffer:buffer-string buffer :start start :end (character-start buffer (+ start limit))))
             (text (place-context text)))
        (subseq text 0 (or (position #\Tab text) (length text))))))

(defun file-place-here (buffer &optional (position (tuatara.buffer:buffer-point buffer)))
  "The FILE-PLACE of POSITION (point by default) in BUFFER, safe when the buffer
was opened so; NIL for a buffer with no file or directory."
  (let ((target (file-place-target buffer)))
    (and target
         (make-file-place target position (text-after-place buffer position) (tuatara.io:safe-visit-p buffer)))))

(defun file-place-found (buffer place)
  "Where in BUFFER PLACE is now: its offset (or the start of the character it
falls inside) when the text there still begins with its context, else the
nearest place within a megabyte that does, else its offset (within the text).
Only the first *FILE-PLACE-CONTEXT-LENGTH* characters of the context are looked
for, however long a bookmarks file from elsewhere made it. Complexity:
O(*FILE-PLACE-CONTEXT-LENGTH* x a megabyte) at most."
  (let* ((context (place-context (file-place-context place)))
         (size (tuatara.buffer:buffer-size buffer))
         (offset (character-start buffer (file-place-offset place)))
         (limit (* 4 (length context)))
         (here (tuatara.buffer:buffer-string buffer :start offset :end (character-start buffer (+ offset limit)))))
    (if (or (zerop (length context)) (uiop:string-prefix-p context here))
        offset
        (let* ((from (character-start buffer (max 0 (- offset (* 1024 1024)))))
               (to (character-start buffer (min size (+ offset (* 1024 1024)))))
               (text (tuatara.buffer:buffer-string buffer :start from :end to))
               (best nil))
          (loop with octet-at = (tuatara.text:make-octet-counter text from)
                for at = (search context text) then (search context text :start2 (1+ at))
                while at
                do (let ((byte (funcall octet-at at)))
                   (when (or (null best) (< (abs (- byte offset)) (abs (- best offset))))
                     (setf best byte))))
          (or best offset)))))

(defun file-place-kind (path)
  "What the place at PATH is in, as the bookmark manager says it: \"file\",
\"directory\", \"gone\" when it is no longer there, or \"remote\" for one on
another machine (/ssh:HOST:PATH), which is not connected to for this."
  (if (remote-name-p path)
      "remote"
      (case (tuatara.io:path-kind path)
        ((nil) "gone")
        (:directory "directory")
        (t "file"))))

(defun place-buffer (path)
  "The live buffer visiting the file at PATH, here (BUFFER-VISITING) or on
another machine (/ssh:HOST:PATH, REMOTE-BUFFER), or NIL."
  (if (remote-name-p path)
      (multiple-value-bind (host remote-path) (remote-name-parts path)
        (remote-buffer host remote-path))
      (buffer-visiting path)))

(defun go-to-file-place (name place &key other)
  "Visit the file or directory PLACE is in (in another window with OTHER), safely
when it was opened so, and go to the place, found again where the text has
moved it (FILE-PLACE-FOUND); a directory's in a rimu list of its project there
is, moved there (*RIMU-REUSE-LISTS*), else in one of its own. A place on
another machine is visited as any file there is (VISIT-PATH), its connection
made again when it was closed, and point goes to the place once the file has
been read (REMOTE-WHEN-READ). Returns the buffer. A file or directory no longer
there is said so with NAME, nothing made in its place, and NIL is returned."
  (let* ((path (file-place-path place))
         (kind (file-place-kind path))
         (buffer (or (place-buffer path)
                     (and (string= kind "directory")
                          (rimu-show-in-project path :show #'identity :safe (file-place-safe place)))
                     (let ((visited (and (string/= kind "gone")
                                         (visit-path path :safe (file-place-safe place) :show #'identity))))
                       ;; a file on another machine read at once has already taken its placeholder's place
                       (if (and visited (not (tuatara.buffer:live-buffer-p visited)))
                           (place-buffer path)
                           visited)))))
    (cond ((not (typep buffer 'tuatara.buffer:buffer))
           (message "~a: ~a is no longer there" name (abbreviated-path path))
           nil)
          (t (if other (pop-to-buffer buffer :other t) (show-buffer buffer))
             (flet ((go-to-place (buffer) (goto-shown buffer (file-place-found buffer place))))
               (unless (remote-when-read buffer #'go-to-place)
                 (go-to-place buffer)))
             buffer))))
