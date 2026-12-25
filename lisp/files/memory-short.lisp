;;;; lisp/files/memory-short.lisp --- Changes not saved copied, and a warning, when memory runs short.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; When the heap runs out during a collection of garbage, Steel Bank Common
;;;; Lisp (SBCL) ends the program with nothing signalled: nothing can be saved
;;;; then. So it is seen to before. A collection after which the heap may be more
;;;; than half in use (TUATARA.RUNTIME:HEAP-SHORT-P) four collections on has the
;;;; changes not saved written to their auto-saved copies at once, on the
;;;; thread that watches the files, as the editor's own may be the one taking the
;;;; memory. Once half is in use they are written again and you are told, between
;;;; two commands. Each is done once, until a good part is free again. Files are
;;;; mapped, not held in the heap: opening a large one does not lead here.

(in-package #:tuatara.defaults)

(define-record (memory-alarm (:constructor make-memory-alarm (used short)) (:copier nil))
  "One time memory ran short: USED octets of the heap were in use after the last
collection, and what was done about it."
  (used 0 :type unsigned-byte :documentation "The octets in use after the last collection since
MEMORY-ALARM was raised.")
  (short nil :documentation "True once the heap was short (HEAP-SHORT-P), not only soon to be, and the changes
not saved were copied then.")
  (told nil :documentation "True once you were told of MEMORY-ALARM.")
  (copied nil :documentation "True once the changes not saved have been written for MEMORY-ALARM.")
  (copies '() :documentation "The auto-saved copies written for MEMORY-ALARM and not yet noted in their
buffers, each (BUFFER CONTENT FILE COPY MARK), CONTENT the number of a text no
newer than the one written, MARK what COPY-CHANGES-APART gave."))

(sb-ext:defglobal **memory-alarm** nil
  "The MEMORY-ALARM raised since memory last ran short, or NIL.")

(defun heap-short-soon-p (used)
  "True when the heap, USED octets of it in use after a collection of garbage,
may be short (HEAP-SHORT-P) four collections on, all that is made until then
kept: the changes not saved are then written while the next collections still find
room, however fast the memory is taken."
  (tuatara.runtime:heap-short-p (+ used (* 4 (sb-ext:bytes-consed-between-gcs)))))

(defun watch-memory (&optional (used (sb-kernel:dynamic-usage)))
  "After each collection of garbage, USED octets in use: when the heap may soon be
short (HEAP-SHORT-SOON-P), raise a MEMORY-ALARM and have the changes not saved
copied (COPY-CHANGES-AT-ONCE), and again when it is short (HEAP-SHORT-P), each once,
until a tenth of the heap less than the first line is in use. It only compares
numbers and hands the work on."
  (let ((alarm **memory-alarm**))
    (flet ((copy (alarm)
             ;; NIL with no file visited: there is no change to copy then
             (tuatara.io:call-on-watcher (lambda () (copy-changes-at-once alarm)))))
      (when alarm (setf (memory-alarm-used alarm) used))
      (cond ((null alarm)
             (when (heap-short-soon-p used)
               (let ((alarm (make-memory-alarm used (tuatara.runtime:heap-short-p used))))
                 (setf **memory-alarm** alarm)
                 ;; asked again after the next collection
                 (unless (copy alarm) (setf **memory-alarm** nil)))))
            ((not (memory-alarm-copied alarm)))
            ((and (tuatara.runtime:heap-short-p used) (not (memory-alarm-short alarm)))
             (setf (memory-alarm-short alarm) t
                   (memory-alarm-copied alarm) nil)
             (unless (copy alarm) (setf (memory-alarm-copied alarm) t)))
            ((and (null (memory-alarm-copies alarm))
                  (not (heap-short-soon-p (+ used (floor (sb-ext:dynamic-space-size) 10)))))
             (setf **memory-alarm** nil))))))

(defun copy-changes-at-once (alarm)
  "Write the changes not saved of each buffer that may be auto-saved
\(AUTO-SAVE-WANTED-P) to its auto-saved copy (COPY-CHANGES-APART), those whose copy
holds them already left as they are, and wake the editor. Away from the editor's
thread: the buffers are only read, and what was written is kept in ALARM for
MEMORY-SHORT-TICK to note."
  (unwind-protect
       (dolist (buffer tuatara.buffer:*buffers*)
         (tuatara.runtime:ignoring-errors-reported ("auto-saving ~a" (tuatara.buffer:buffer-name buffer))
           ;; the number before the text, so that a text changed between counts as not copied
           (let ((content (tuatara.buffer:buffer-content-number buffer)))
             (when (and (tuatara.buffer:buffer-modified-p buffer) (auto-save-wanted-p buffer)
                        (not (eql content (tuatara.buffer:buffer-local buffer 'auto-save-written))))
               (let* ((file (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
                      (copy (auto-save-path file (auto-save-directory)))
                      (mark (copy-changes-apart buffer)))
                 (when mark
                   (push (list buffer content file copy mark) (memory-alarm-copies alarm))))))))
    (setf (memory-alarm-copied alarm) t)
    (tuatara.runtime:host-wake tuatara.runtime:*host*)))

(defun note-copied-at-once (buffer content file copy mark)
  "Note that BUFFER's text of the number CONTENT was written to COPY, the
auto-saved copy of FILE, unless another was asked for since, MARK being no longer
the newest there (COPY-CHANGES-AT-ONCE). When BUFFER has nothing to save by now, or
visits another file, that copy is deleted, as it would be had it been written
in time."
  (let ((now (tuatara.buffer:buffer-file buffer)))
    (cond ((not (tuatara.buffer:buffer-modified-p buffer))
           (note-auto-save-file buffer file)
           (delete-auto-save buffer))
          ((and now (string= file (tuatara.io:native now)))
           (note-auto-save-file buffer file)
           (when (eq mark (kept-copy-newest (kept-copy copy)))
             (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) content)))
          ;; AUTO-SAVE-FOLLOW-FILE deletes the copy under the former name
          (t (setf (tuatara.buffer:buffer-local buffer 'auto-save-file) file
                   (tuatara.buffer:buffer-local buffer 'auto-save-for) nil)))))

(defun memory-short-tick (editor)
  "Between commands, once memory may soon be short (WATCH-MEMORY): say so when it
is, once, with how much is in use and what to do; and note the copies written of
the changes not saved."
  (declare (ignore editor))
  (let ((alarm **memory-alarm**))
    (when alarm
      (when (and (not (memory-alarm-told alarm)) (tuatara.runtime:heap-short-p (memory-alarm-used alarm)))
        (setf (memory-alarm-told alarm) t)
        (when (tuatara.runtime:heap-short-p)
          (message "Memory is running short (~a of ~a in use): ~a, then kill buffers (\\[kill-buffer]) ~
                    or stop jobs (\\[jobs-manager]) you can do without"
                   (octets-words (memory-alarm-used alarm)) (octets-words (sb-ext:dynamic-space-size))
                   (tuatara.command:save-now-words))))
      (when (and (memory-alarm-copied alarm) (memory-alarm-copies alarm))
        (loop for copy in (shiftf (memory-alarm-copies alarm) '())
              do (apply #'note-copied-at-once copy))
        (refill-open-list "*Auto-saves*" 'auto-saves-mode))))
  nil)

(defun install-memory-short ()
  "Have the changes not saved copied, and you told, when memory runs short
\(WATCH-MEMORY, MEMORY-SHORT-TICK)."
  (pushnew 'watch-memory sb-ext:*after-gc-hooks*)
  (pushnew 'memory-short-tick *tick-functions*))
