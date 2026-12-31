;;;; lisp/files/put-off-saves.lisp --- Saves that wait for something first: the text laid out, a key chosen.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(define-record (waiting-save (:constructor make-waiting-save (path file plain thens encryption)) (:copier nil))
  "A save of a buffer put off (PUT-OFF-SAVE)."
  (path nil :read-only t
            :documentation "The native name of the other file WAITING-SAVE is to write, NIL for the buffer's own.")
  (file nil :documentation "The native name of the file WAITING-SAVE writes; for the buffer's own, renamed as it is.")
  (plain nil :read-only t
             :documentation "True when WAITING-SAVE was asked for as plain text: of a buffer not encrypted, to a file
whose name does not have it encrypted.")
  (thens '() :documentation "The functions of the buffer that follow WAITING-SAVE.")
  (encryption nil
              :documentation "What was chosen to encrypt WAITING-SAVE to, a plist of :KEYS and :SYMMETRIC, or NIL."))

(define-record (saves-made (:constructor begin-saves-made (left)) (:copier nil))
  "The saves of a buffer that were put off, being made one after another (MAKE-WAITING-SAVES)."
  (left '() :documentation "The saves of SAVES-MADE not begun yet, as PUT-OFF-SAVE keeps them.")
  (begun nil :documentation "True once the first of SAVES-MADE was tried: a save done from then on has all their text.")
  (written '() :documentation "The native names of the files written since SAVES-MADE were begun."))

(defun put-off-save (buffer)
  "Have the save of BUFFER being made wait until what a function of
*BEFORE-SAVE-FUNCTIONS* does first is over, which then calls MAKE-WAITING-SAVES or
GIVE-UP-WAITING-SAVES. It comes after those that wait already: the file it writes
and what is to follow it are kept. One to the same file as the last that waits is
that one, followed by what was to follow each. Killing BUFFER gives it up, which is
said."
  (let* ((last (first (last (tuatara.buffer:buffer-local buffer 'waiting-saves))))
         (target (save-target buffer *save-path*))
         (file (and target (tuatara.io:native target)))
         (path (and (not (equal file (visited-name buffer))) file))
         (thens (and *save-then* (list *save-then*))))
    (if (and last (equal path (waiting-save-path last)) (equal file (waiting-save-file last)))
        (setf (waiting-save-thens last) (append (waiting-save-thens last) thens))
        (setf (tuatara.buffer:buffer-local buffer 'waiting-saves)
              (append (tuatara.buffer:buffer-local buffer 'waiting-saves)
                      (list (make-waiting-save path file
                                               (not (or (encrypted-buffer-p buffer) (and file (gpg-name-p file))))
                                               thens (chosen-encryption buffer file))))))))

(defun visited-name (buffer)
  "The native name of the file BUFFER visits, NIL for none."
  (let ((file (tuatara.buffer:buffer-file buffer))) (and file (tuatara.io:native file))))

(defun make-waiting-saves (buffer)
  "Make the saves of BUFFER put off (PUT-OFF-SAVE), one after another in the order
they were asked for, each once the one before has ended, however it did. One that
cannot be made says why, and the others are made still. One to the buffer's own
file, once a save has given the buffer another, counts as made when one of those
before it wrote that file; else it is not made, which is said. Nor is one asked for
as plain text once the buffer is encrypted: it is neither written in clear nor
encrypted into a file that was to be plain.
What was to follow a save done follows once all are made, as it may kill the
buffer, and in the order of the saves."
  (let ((saves (begin-saves-made (shiftf (tuatara.buffer:buffer-local buffer 'waiting-saves) nil)))
        (made nil) (followed '()))
    (labels ((follow ()
               ;; each as a command of its own, as after any save in the background
               (dolist (then (reverse (shiftf followed '())))
                 (let ((then then)) (defer-action (lambda () (funcall then buffer))))))
             (after (thens)
               ;; the last save's comes as MADE is set: behind those that wait already, not before them
               (dolist (then thens) (push then followed))
               (when made (follow)))
             (not-made (save control &rest arguments)
               (save-given-up buffer)
               (message "~a is not saved: ~?" (abbreviated-path (waiting-save-file save)) control arguments))
             (make (save)
               (let ((path (waiting-save-path save)) (file (waiting-save-file save)) (thens (waiting-save-thens save)))
                 (cond ((and (null path) (not (equal file (visited-name buffer))))
                        (if (member file (saves-made-written saves) :test #'equal)
                            ;; behind what follows the save that wrote it
                            (defer-action (lambda () (after thens)))
                            (not-made save "its buffer was saved as ~a before it" (tuatara.buffer:buffer-name buffer))))
                       ((and (waiting-save-plain save) (encrypted-buffer-p buffer))
                        (not-made save "its buffer was encrypted after that was asked for; save it again to write it ~
                                        encrypted"))
                       (t (setf (saves-made-begun saves) t)
                          (let* ((now t) (chosen (waiting-save-encryption save))
                                 (then (and (or thens (null path))
                                            (lambda (b)
                                              ;; a file that needed no saving is written too
                                              (when now (note-file-written b))
                                              (after thens)))))
                            (unwind-protect
                                 (let ((*save-encryption* (if chosen
                                                              (cons (list buffer file chosen) *save-encryption*)
                                                              *save-encryption*)))
                                   (save-buffer-with-care buffer :path path :then then))
                              ;; nothing needed saving, or it failed at once
                              (end-encryption-to-come buffer))
                            (setf now nil))))))
             (next ()
               (let ((running (save-not-taken-in buffer)))
                 (cond (running (tuatara.runtime:when-job-taken-in running #'next))
                       ((and (saves-made-left saves) (live-buffer-p buffer))
                        (handling-errors-reported ("saving ~a, put off" (tuatara.buffer:buffer-name buffer))
                            (make (pop (saves-made-left saves)))
                          ;; its words say already what is not saved
                          (tuatara.runtime:quit (e) (message "~a" (or (tuatara.runtime:quit-words e) "Quit")))
                          (error (e) (message "~a is not saved: ~a" (tuatara.buffer:buffer-name buffer)
                                              (tuatara.runtime:failure-words e :said t))))
                        (next))
                       ;; WAITING-SAVES-KILLED is not called when C-g ends an earlier kill-buffer function
                       (t (unless (live-buffer-p buffer) (waiting-saves-killed buffer))
                          (setf made t
                                (tuatara.buffer:buffer-local buffer 'saves-made)
                                (remove saves (tuatara.buffer:buffer-local buffer 'saves-made)))
                          (follow))))))
      (when (saves-made-left saves)
        (push saves (tuatara.buffer:buffer-local buffer 'saves-made))
        (next)))))

(defun note-file-written (buffer)
  "Note, as a save of BUFFER is taken in, that its file is written, for the saves of it being
made (MAKE-WAITING-SAVES): what was to follow a save comes too late for the next of them."
  (dolist (saves (tuatara.buffer:buffer-local buffer 'saves-made))
    (when (saves-made-begun saves)
      (pushnew (visited-name buffer) (saves-made-written saves) :test #'equal))))

(defun give-up-waiting-saves (buffer &key (which (constantly t)) reason)
  "Give up the saves of BUFFER put off (PUT-OFF-SAVE), as what they waited for did not come
\(SAVE-GIVEN-UP): those WHICH, a function of a WAITING-SAVE, is true of. With
REASON, a function given whether they are several, say that they are not saved and the
words it returns, why. Returns their files, as SAVE-CALLED names them, NIL when there
were none."
  (let* ((waiting (tuatara.buffer:buffer-local buffer 'waiting-saves))
         (given-up (remove-if-not which waiting)))
    (when given-up
      (setf (tuatara.buffer:buffer-local buffer 'waiting-saves) (remove-if which waiting))
      (save-given-up buffer)
      (let ((files (loop for file in (mapcar #'waiting-save-file given-up)
                         collect (if (equal file (visited-name buffer))
                                     (tuatara.buffer:buffer-name buffer)
                                     (abbreviated-path file)))))
        (when reason
          (message "~{~a~^ and ~} ~:[is~;are~] not saved: ~a" files (rest files)
                   (funcall reason (and (rest files) t))))
        files))))

(defun saves-put-off (buffer)
  "The saves of BUFFER not begun yet, each a WAITING-SAVE, in the order asked for: those being
made (MAKE-WAITING-SAVES), then those that wait still."
  (append (loop for made in (reverse (tuatara.buffer:buffer-local buffer 'saves-made))
                append (saves-made-left made))
          (tuatara.buffer:buffer-local buffer 'waiting-saves)))

(defun waiting-saves-killed (buffer)
  "Kill-buffer function: give up the saves of BUFFER put off, and those being made that are
not begun yet, and say so."
  (setf (tuatara.buffer:buffer-local buffer 'waiting-saves) (saves-put-off buffer))
  (dolist (made (tuatara.buffer:buffer-local buffer 'saves-made))
    (setf (saves-made-left made) '()))
  (give-up-waiting-saves buffer :reason (lambda (several)
                                          (format nil "~:[its~;their~] buffer was killed first" several))))

(defun waiting-saves-renamed (pairs)
  "Files-renamed function: the saves put off of a buffer's own file, renamed by PAIRS, each
\(FROM . TO), are of the file it is now, and what those being made wrote is known by its new
name."
  (let ((moved (moved-path-function pairs)))
    (dolist (buffer tuatara.buffer:*buffers*)
      (flet ((now (file) (or (and file (funcall moved file)) file)))
        (dolist (made (tuatara.buffer:buffer-local buffer 'saves-made))
          (setf (saves-made-written made) (mapcar #'now (saves-made-written made))))
        (dolist (save (saves-put-off buffer))
          (unless (waiting-save-path save)
            (setf (waiting-save-file save) (now (waiting-save-file save)))))))))

(defun own-save-p (save)
  "True when SAVE, a WAITING-SAVE, is of the buffer's own file."
  (null (waiting-save-path save)))

(defun own-save-put-off-p (buffer)
  "True when a save of BUFFER to its own file waits (PUT-OFF-SAVE)."
  (some #'own-save-p (saves-put-off buffer)))

(defun save-put-off-p (buffer)
  "True when a save of BUFFER asked for still waits for something: put off (PUT-OFF-SAVE), for
one before it to be made (MAKE-WAITING-SAVES), or to be made together with others
\(SAVE-BUFFERS-TOGETHER)."
  (or (saves-put-off buffer)
      (some (lambda (joint) (member buffer (joint-save-buffers joint))) *joint-saves*)))

(pushnew 'make-waiting-saves *waiting-save-functions*)
(pushnew 'waiting-saves-killed tuatara.buffer:*kill-buffer-functions*)
(pushnew 'waiting-saves-renamed *files-renamed-functions*)
