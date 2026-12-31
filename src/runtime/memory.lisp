;;;; src/runtime/memory.lisp --- The memory there is, and what is done once it ran out.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

;;; Memory run out

(defun heap-exhausted-p (condition)
  "True when CONDITION is Steel Bank Common Lisp (SBCL)'s of its heap having no
room for what was asked: an error, and a STORAGE-CONDITION, as running out of
stack is one, which leaves nothing behind."
  (typep condition 'sb-kernel::heap-exhausted-error))

(defun heap-short-p (&optional (used (sb-kernel:dynamic-usage)))
  "True when USED octets, by default those in use now, are more than half of the
heap: a collection of garbage copies what is in use, and from there on may find
no room to copy it to, which ends the program with nothing signalled."
  (> used (floor (sb-ext:dynamic-space-size) 2)))

(defvar *room-still-short* nil
  "True when the collection made as memory ran out left the heap short
\(MAKE-ROOM-AFTER), until MAKE-ROOM-AGAIN has made another.")

(defun make-room-after (condition)
  "When CONDITION says the heap ran out (HEAP-EXHAUSTED-P), collect all garbage
at once if the heap is still short (HEAP-SHORT-P); true when CONDITION says so.
Called where CONDITION is handled, once the calls that took the memory are left:
what they held is garbage then, but SBCL would collect it only after as much
again was made, and until then the next small piece of memory another thread
asks for ends the whole program. One thing larger than the heap, refused,
leaves nothing behind to collect. What a word left on the stack still points to
is kept, now and then all that was taken: MAKE-ROOM-AGAIN collects that later."
  (when (heap-exhausted-p condition)
    (when (heap-short-p)
      (sb-ext:gc :full t)
      (setf *room-still-short* (heap-short-p)))
    t))

(defun make-room-again ()
  "Collect all garbage once more when the collection made as memory ran out left
the heap short (MAKE-ROOM-AFTER) and it still is. Called from the command loop,
where the calls that ran out of memory, and what they left on the stack, are
gone."
  (when *room-still-short*
    (setf *room-still-short* nil)
    (when (heap-short-p) (sb-ext:gc :full t))))

;;; The machine's memory

(sb-ext:defglobal **physical-memory** nil
  "The octets of memory the machine has, once asked (PHYSICAL-MEMORY).")

(defun physical-memory ()
  "The octets of memory the machine has, as the system says (its pages times
a page's size), or 0 when it does not say; asked of it once."
  (or **physical-memory**
      (setf **physical-memory**
            (let ((pages (%sysconf 85)) (size (%sysconf 30)))      ; _SC_PHYS_PAGES, _SC_PAGESIZE
              (if (and (plusp pages) (plusp size)) (* pages size) 0)))))

(defun forget-physical-memory ()
  "Have the machine's memory asked again when next wanted, as for a program
saved to run on another machine."
  (setf **physical-memory** nil))

(pushnew 'forget-physical-memory sb-ext:*save-hooks*)
