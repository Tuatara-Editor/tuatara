;;;; lisp/garbage.lisp --- Collecting garbage: when, what room the heap has, and how long it stood still.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; SBCL collects garbage by stopping every thread while it copies what is
;;;; still in use out of the space being collected: typing, drawing and work
;;;; in the background all wait for it. What Tuatara decides of that is here:
;;;; how much new data makes a collection, collecting while nothing is typed
;;;; rather than between keys, the room left in the heap for work that plans
;;;; its memory, and how long each collection took, for debug mode.

(in-package #:tuatara.defaults)

;;; The heap

(defun heap-free ()
  "Octets of heap free now, garbage not yet collected counted as taken."
  (max 0 (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage))))

(defun heap-budget (&optional setting)
  "The octets a piece of work may plan to use now: SETTING, a number of
octets, when it is given and not NIL; else a quarter of the heap free at this
moment, garbage not yet collected counted as taken. Work that holds memory in
proportion to its input (a table of lines, a buffer of results) asks this
before it starts and keeps within it, or does the work in smaller parts, so
that it never runs the editor out of memory. The answer changes as other
work runs: ask again for each piece of work rather than keeping it."
  (or setting (floor (heap-free) 4)))

(defvar *room-collection-failed-at* nil
  "When a collection made for HEAP-ROOM-P last left less room than asked for,
in internal time units; NIL before.")

(defparameter *room-collection-pause* 10
  "Seconds after a collection that did not make the room asked for (HEAP-ROOM-P)
before another is made for the same purpose.")

(defun heap-room-p (octets)
  "True when the heap has OCTETS free, its garbage collected first when it has not.
A collection that left less than that is not made again until
*ROOM-COLLECTION-PAUSE* seconds have passed."
  (or (> (heap-free) octets)
      (and (or (null *room-collection-failed-at*)
               (>= (- (get-internal-real-time) *room-collection-failed-at*)
                   (* *room-collection-pause* internal-time-units-per-second)))
           (progn (sb-ext:gc :full t)
                  (or (> (heap-free) octets)
                      (progn (setf *room-collection-failed-at* (get-internal-real-time)) nil))))))

;;; How often

(defparameter *nursery-octets* (* 256 1024 1024)
  "How many octets of new data are made between two collections of garbage:
more than Steel Bank Common Lisp (SBCL)'s standard, so that collections come
seldom; each takes as long as what is still in use takes to copy, not as long
as this.")

(defparameter *client-nursery-octets* (* 32 1024 1024)
  "How many octets of new data a client showing a daemon (tuatara --client)
makes between two collections of garbage. The number is small, as the client
keeps little but makes new data for each frame it paints. The memory it uses so
stays small and in use, rather than spreading over a large part of the heap,
idle between collections, for the system to move out to swap.")

(defun nursery-fitting (nursery heap)
  "NURSERY, octets of new data between two collections of garbage, or a sixteenth
of HEAP, the octets of the whole heap, when that is less: in a small heap one
collection could else find it past the half that the next has room to copy."
  (min nursery (floor heap 16)))

(defun set-collection-policy (&optional (nursery *nursery-octets*))
  "Have garbage collected as Tuatara wants it, after NURSERY octets of new
data each time (NURSERY-FITTING): *NURSERY-OCTETS* as the editor starts,
*CLIENT-NURSERY-OCTETS* as a client of a daemon does."
  (setf (sb-ext:bytes-consed-between-gcs) (nursery-fitting nursery (sb-ext:dynamic-space-size))))

;;; Collected while nothing is typed

(defvar *start-up-garbage-collected* nil
  "True once the garbage of starting the editor has been collected (START-UP-GARBAGE-TICK).")

(defvar *start-up-tick-time* nil
  "When START-UP-GARBAGE-TICK was last called, in internal time units; NIL before.")

(defun start-up-garbage-tick (editor)
  "Between commands, once a session: in the first second nothing is typed
after the editor starts, collect at once the garbage starting it made (the
init file read, packages compiled), so that this longer pause comes while
nothing is typed rather than later, between keys; never while a key waits
to be answered."
  (declare (ignore editor))
  (unless *start-up-garbage-collected*
    (let ((now (get-internal-real-time)))
      (cond ((and *start-up-tick-time*
                  (>= (- now *start-up-tick-time*) (* 9/10 internal-time-units-per-second))
                  (not (key-waiting-p)))
             (setf *start-up-garbage-collected* t)
             (sb-ext:gc :full t)
             nil)
            (t (setf *start-up-tick-time* now)
               1)))))

(define-setting *idle-collection-seconds* 0.3
  "How long you leave the editor alone before the garbage made since the last
collection is collected, so the pause comes while you think, not between two
keys. It collects only when that garbage is at least half of what makes one
\(*NURSERY-OCTETS*). A collection stands still for about 0.1 s with a few
hundred megabytes in use and 1.6 s with 1.1 GB.
- a time: seconds, or words such as \"500ms\" or \"2s\"; the time without a key
  typed after which it collects, 0.3 as standard. A shorter time collects
  sooner, in shorter pauses of thought; a longer time leaves more collections
  to fall between keys.
- nil: every collection is left to come when it comes."
  :values (or (member nil) (seconds 0 *)))

(defvar *consed-at-gc* 0
  "The octets of data made in all (SB-EXT:GET-BYTES-CONSED) when garbage was
last collected.")

(defun consed-since-gc ()
  "Octets of data made since garbage was last collected."
  (- (sb-ext:get-bytes-consed) *consed-at-gc*))

(defun idle-garbage-tick (editor)
  "Between commands: when you have left the editor alone for
*IDLE-COLLECTION-SECONDS* and half a nursery of new data (*NURSERY-OCTETS*)
waits to be collected, collect it now; while it waits and you are still
about, or a key waits to be answered, look again when that time is up."
  (declare (ignore editor))
  (when (and *idle-collection-seconds*
             (>= (consed-since-gc) (floor (nursery-fitting *nursery-octets* (sb-ext:dynamic-space-size)) 2)))
    (let ((idle (/ (- (get-internal-real-time) tuatara.command:*last-input-time*) internal-time-units-per-second)))
      (cond ((key-waiting-p) *idle-collection-seconds*)
            ((>= idle *idle-collection-seconds*) (sb-ext:gc) nil)
            (t (- *idle-collection-seconds* idle))))))

;;; How long each collection stood still

(defvar *gc-time-seen* 0
  "Steel Bank Common Lisp (SBCL)'s time stood still for collections
\(SB-EXT:*GC-REAL-TIME*) as it was after the last collection, in internal
time units: what the last one took is the difference.")

(defun report-gc ()
  "After each collection of garbage: note what it took and the data made so
far (*CONSED-AT-GC*), and while debug mode is on, report how long the editor
stood still for it and how much of the heap is in use."
  (let ((spent (- sb-ext:*gc-real-time* *gc-time-seen*)))
    (setf *gc-time-seen* sb-ext:*gc-real-time*
          *consed-at-gc* (sb-ext:get-bytes-consed))
    (when tuatara.runtime:*debug-on*
      (tuatara.runtime:queue-debug-report
       :gc (format nil "garbage collected in ~,1f ms; ~,1f MB of the heap in use; generations 0-5 hold ~{~,1f~^ ~} MB"
                   (/ (* 1000 spent) internal-time-units-per-second)
                   (/ (sb-kernel:dynamic-usage) 1048576.0)
                   (generation-megabytes))))))

(defun generation-megabytes ()
  "How many megabytes each of Steel Bank Common Lisp (SBCL)'s generations 0 to
5 holds now, the youngest first: data that lives on is moved from one to
the next, and a collection of one copies what lives in it and every younger
one, so that a long pause shows as an older generation that has shrunk."
  (loop for generation from 0 to 5
        collect (/ (sb-ext:generation-bytes-allocated generation) 1048576.0)))

(pushnew 'report-gc sb-ext:*after-gc-hooks*)

(defun room-again-tick (editor)
  "Between commands: once memory has run out and the collection made at once
freed little, make another (TUATARA.RUNTIME:MAKE-ROOM-AGAIN), a key waiting or
not, as the next small piece of memory asked for could end the program."
  (declare (ignore editor))
  (tuatara.runtime:make-room-again)
  nil)

(defun install-garbage ()
  "Have the editor collect its garbage while it starts, while it waits for keys
and once memory has run out (START-UP-GARBAGE-TICK, IDLE-GARBAGE-TICK,
ROOM-AGAIN-TICK)."
  (pushnew 'room-again-tick *tick-functions*)
  (pushnew 'start-up-garbage-tick *tick-functions*)
  (pushnew 'idle-garbage-tick *tick-functions*))
