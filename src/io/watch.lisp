;;;; src/io/watch.lisp --- Watching files and directories for changes on disk.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; One thread (the watcher) follows the files of buffers and the
;;;; directories asked for with inotify where it can and by looking again
;;;; every *POLL-INTERVAL* seconds where it cannot. What it sees is settled
;;;; for a moment, so that a burst of changes is told once, and handed to
;;;; the editor (TAKE-FILE-LOOKS, TAKE-DIRECTORY-NEWS).

(in-package #:tuatara.io)

(defvar *poll-interval* 2
  "Seconds between looks at a visited file the kernel cannot tell of: one on a
network file system, where another machine's writes raise no inotify event
here, or in a directory no inotify watch could be had for.")

(defvar *inotify-asked-again* 60
  "Seconds before the watcher, given no inotify instance as the account has as many as
the system allows, asks for one again, while something is polled for want of it.")

(defvar *inotify-missing-said* nil
  "True once it was said that no inotify instance could be had (SAY-INOTIFY-MISSING).")

(defun say-inotify-missing ()
  "Say once, in *Messages* (TUATARA.RUNTIME:HOST-KEEP-NOTE), that files are looked at
every few seconds as no inotify instance could be had. Returns NIL."
  (unless (shiftf *inotify-missing-said* t)
    (tuatara.runtime:host-keep-note
     tuatara.runtime:*host*
     (format nil "No inotify instance could be had (your programs may hold as many as ~
                  fs.inotify.max_user_instances allows): files changed on disk are noticed by a look every ~
                  ~d second~:p" *poll-interval*)))
  nil)

(defvar *settle-time* 1/5
  "Seconds a file being written must be left alone before it is looked at, so
that a burst of writes makes one look.")

(defvar *burst-time* 1/20
  "Seconds the watcher waits after a file is closed after writing, renamed,
made or deleted before looking at it, and within which it looks at other files
together, so that many changed at once (a git checkout) come as one piece of
news and one message.")

(defvar *settle-limit* 1
  "Seconds at most between looks at a file written without a pause, a log, so
that its growth is seen.")

(defvar *watcher* nil
  "The thread that watches the visited files on disk: told by inotify of what
happens in their directories, it looks at the files concerned (and every
*POLL-INTERVAL* seconds at those it cannot be told of), so that no file server
that stops answering holds the editor up. NIL until needed.")

(defvar *watcher-wake* nil
  "The wake pipe the watcher waits on besides inotify, written after each request.")

(defvar *watcher-requests* (sb-concurrency:make-mailbox :name "tuatara watcher requests")
  "Requests for the watcher: (:WATCH ITEMS) to watch the files of ITEMS, lists
of (BUFFER PATH STAMP CLASS), from now on instead of those before;
\(:DIRECTORIES DIRECTORIES READ) to watch DIRECTORIES whole
\(REWATCH-DIRECTORIES); (:CALL FUNCTION) to call FUNCTION, of no arguments, once
\(CALL-ON-WATCHER).")

(defvar *look-results* (sb-concurrency:make-mailbox :name "tuatara file looks done")
  "What the watcher found: (:NEWS . RESULTS), RESULTS being lists of (BUFFER
PATH STAMP NOW), NOW the file's stamp, NIL or :UNKNOWN.")

(defvar *directory-news* (sb-concurrency:make-mailbox :name "tuatara directories changed")
  "Directories the watcher found changed, each a message of their native names,
for TAKE-DIRECTORY-NEWS.")

(defvar *watched-directories* '()
  "The directories WATCH-DIRECTORIES last sent to the watcher.")

(defvar *watched* '()
  "The items WATCH-FILES last sent to the watcher, so that only a change is sent.")

(define-record (watch-item (:constructor make-watch-item (buffer path stamp keys)) (:copier nil))
  "A file the watcher watches for BUFFER: PATH as the buffer names it, STAMP
what the buffer read or saved, REPORTED the stamp last reported (a file is
reported when that changes). KEYS are the (DIRECTORY . NAME) its events come
under, NAME in octets: its own, and the file its symbolic links lead to. DUE
is when to look at it (an internal real time) or NIL; FIRST when a burst of
writes not yet looked at began; POLLED true when it is looked at every
*POLL-INTERVAL* seconds instead: always for a file on a network file system
\(REMOTE), else while no watch can be had for its directories."
  (buffer nil :documentation "The buffer WATCH-ITEM watches its file for.")
  (path nil :documentation "The file's path as the buffer names it.")
  (stamp nil :documentation "The stamp of the file as the buffer read or saved it.")
  (reported nil
            :documentation "The stamp last reported for WATCH-ITEM's file; it is reported again only when this
changes.")
  (keys nil
        :documentation "The (DIRECTORY . NAME) pairs under which WATCH-ITEM's events come, NAME in octets: those of its
own name and of the files its symbolic links lead to.")
  (due nil :documentation "When to look at WATCH-ITEM's file, in internal real time, or NIL.")
  (first nil
         :documentation "When a burst of writes to WATCH-ITEM's file that has not been looked at yet began, or NIL.")
  (polled nil :documentation "True when WATCH-ITEM's file is looked at every *POLL-INTERVAL* seconds instead.")
  (remote nil :documentation "True when WATCH-ITEM's file is on a network file system, looked at every
*POLL-INTERVAL* seconds for good."))

(setf (documentation 'make-watch-item 'function) "Return a WATCH-ITEM for BUFFER's PATH, read or
saved at STAMP, watched under KEYS.")

(define-record (directory-watch (:constructor make-directory-watch (directory stamp)) (:copier nil))
  "A directory the watcher watches whole, for its list: DIRECTORY, its native
name ending in /; STAMP, as last seen (for a directory looked at every
*POLL-INTERVAL* seconds, POLLED); DUE and FIRST as a WATCH-ITEM has them."
  (directory nil :documentation "The native name of the directory DIRECTORY-WATCH watches, ending in /.")
  (stamp nil :documentation "The stamp of DIRECTORY-WATCH's directory as last seen.")
  (due nil :documentation "When to look at DIRECTORY-WATCH's directory, in internal real time, or NIL.")
  (first nil
         :documentation "When a burst of changes to DIRECTORY-WATCH's directory that has not been looked at yet began,
or NIL.")
  (polled nil
          :documentation "True when DIRECTORY-WATCH's directory is looked at every *POLL-INTERVAL* seconds instead."))

(defun watch-key (path)
  "The (DIRECTORY . NAME) inotify reports events on PATH's file under: the
native name of its directory and its own name in octets."
  (cons (parent-path path)
        (tuatara.text:string-octets (native-file-name path))))

(defun watch-keys (path)
  "The keys (WATCH-KEY) of PATH and, when symbolic links lead elsewhere, of the file they lead to."
  (let ((own (watch-key path))
        (real (tuatara.runtime:ignoring-errors-reported ("following the links of ~a" path)
                (watch-key (resolve-links path)))))
    (if (and real (not (and (string= (car real) (car own)) (equalp (cdr real) (cdr own)))))
        (list own real)
        (list own))))

(defun look-at (buffer path stamp)
  "What the watcher reports of the file at PATH for BUFFER, which read or saved it at STAMP."
  (list buffer path stamp (tuatara.runtime:handling-errors-reported ("examining ~a" path)
                              (path-stamp path)
                            (error () :unknown))))

(defun seconds-units (seconds)
  "SECONDS in internal time units."
  (round (* seconds internal-time-units-per-second)))

(defun unique-strings (strings)
  "STRINGS, each once, in their order, the first of those alike kept: in time
growing with their number alone, for lists of tens of thousands. A list of
none or one is given back as it is, at no cost."
  (if (null (cdr strings))
      strings
      (let ((seen (make-hash-table :test 'equal :size (max 16 (length strings)))))
        (loop for string in strings
              unless (gethash string seen)
                collect (setf (gethash string seen) string)))))

(defun sync-inotify-watches (inotify directories wds wanted)
  "Make and end the inotify watches of INOTIFY (DIRECTORIES from their native
names to watch descriptors, WDS from each descriptor to the names it stands
for, more than one when they are one directory, through a symbolic link) so
that just WANTED, native names of directories, are watched, as far as
watches can be had. A watch ends when no name wants it any more."
  (when inotify
    (let ((gone '())
          (wanted-set (let ((set (make-hash-table :test 'equal :size (max 16 (length wanted)))))
                        (dolist (directory wanted set) (setf (gethash directory set) t)))))
      (maphash (lambda (directory wd) (unless (gethash directory wanted-set) (push (cons directory wd) gone)))
               directories)
      (loop for (directory . wd) in gone
            do (remhash directory directories)
               (let ((left (remove directory (gethash wd wds) :test #'string=)))
                 (if left
                     (setf (gethash wd wds) left)
                     (progn (inotify-unwatch inotify wd) (remhash wd wds))))))
    (dolist (directory wanted)
      (unless (gethash directory directories)
        (let ((wd (inotify-watch inotify directory)))
          (when wd
            (setf (gethash directory directories) wd)
            (pushnew directory (gethash wd wds) :test #'string=)))))))

(defun watched-directory-names (items also)
  "The native names of the directories inotify watches: those of ALSO, watched
whole, and those the files of ITEMS are in, but for files on a network file
system, which are polled; each once."
  (unique-strings (append also (loop for item in items
                                     unless (watch-item-remote item)
                                       append (mapcar #'car (watch-item-keys item))))))

(defun directory-as-read-p (stamp read)
  "True when a directory with STAMP now is as it was each time it was read:
READ is the STAMPs it had then, a list, a NIL among them for a reading whose
stamp is not known. NIL when READ is empty."
  (and read (every (lambda (then) (and stamp then (same-state-p stamp then))) read)))

(defun rewatch-directories (watches wanted inotify directories wds items &optional read)
  "The directory watches for WANTED, native names of directories, keeping what
WATCHES knew of each, with the inotify watches of INOTIFY made and ended to
match those of ITEMS, the files watched, too. A directory no watch can be had
for is looked at every *POLL-INTERVAL* seconds. One new here is told of
straight away unless it is as it was when it was read (DIRECTORY-AS-READ-P),
READ being a table of the STAMPs it was read at by its name: a change made
after its list was read and before its watch began is not missed, however
long that took."
  (let* ((now (get-internal-real-time))
         (known (watches-by-directory watches))
         (new (mapcar (lambda (directory)
                        (or (gethash directory known) (make-directory-watch directory nil)))
                      wanted)))
    (sync-inotify-watches inotify directories wds (watched-directory-names items wanted))
    (dolist (watch new)
      (unless (gethash (directory-watch-directory watch) known)
        ;; examined once it is watched: what changes after is an event, or shows against this stamp
        (let* ((directory (directory-watch-directory watch))
               (stamp (path-stamp directory :failure nil)))
          (setf (directory-watch-stamp watch) stamp)
          (unless (directory-as-read-p stamp (and read (gethash directory read)))
            (setf (directory-watch-first watch) now
                  (directory-watch-due watch) now))))
      ;; polled while no watch can be had, and no longer once one can
      (setf (directory-watch-polled watch) (not (gethash (directory-watch-directory watch) directories)))
      (when (and (directory-watch-polled watch) (null (directory-watch-due watch)))
        (setf (directory-watch-due watch) (+ now (seconds-units *poll-interval*)))))
    new))

(defun rewatch (items requests inotify directories wds &optional also)
  "The watch items for REQUESTS, (BUFFER PATH STAMP CLASS) lists, keeping what
ITEMS knew of each file, with the inotify watches of INOTIFY (DIRECTORIES from
their native names to watch descriptors, WDS the other way) made and ended to
match, and the watches of ALSO, directories watched whole, kept. A file on a
network file system is polled; any other while its directories cannot all be
watched, and no longer once they can. A file new here, read or saved again,
or watched again after it was polled, is looked at once straight away: a
change made before its watch began, or reported against the stamp before, is
not missed."
  (let* ((now (get-internal-real-time))
         (known (let ((table (make-hash-table :test 'equal :size (max 16 (length items)))))
                  (dolist (item items table)
                    (setf (gethash (cons (watch-item-buffer item) (watch-item-path item)) table) item))))
         (new (mapcar (lambda (request)
                        (destructuring-bind (buffer path stamp class) request
                          (let ((old (gethash (cons buffer path) known)))
                            (if old
                                (progn (unless (eq stamp (watch-item-stamp old))
                                         (setf (watch-item-stamp old) stamp (watch-item-reported old) stamp
                                               ;; a link may lead to another file than when it was last read
                                               (watch-item-keys old) (watch-keys path)
                                               (watch-item-due old) now))
                                       old)
                                (let ((item (make-watch-item buffer path stamp (watch-keys path))))
                                  (setf (watch-item-reported item) stamp
                                        (watch-item-remote item) (eq class :remote)
                                        (watch-item-due item) now)
                                  item)))))
                      requests))
         (wanted (watched-directory-names new also)))
    (sync-inotify-watches inotify directories wds wanted)
    (dolist (item new)
      (let ((polled (or (watch-item-remote item)
                        (notevery (lambda (key) (gethash (car key) directories)) (watch-item-keys item)))))
        (when (and (watch-item-polled item) (not polled))
          (setf (watch-item-due item) now))
        (setf (watch-item-polled item) polled))
      (when (and (watch-item-polled item) (null (watch-item-due item)))
        (setf (watch-item-due item) (+ now (seconds-units *poll-interval*)))))
    new))

(defun watch-wanted-p (items)
  "True when one of ITEMS is polled for want of a watch, not for being on a
network file system: the watch is asked for again (REWATCH)."
  (some (lambda (item) (and (watch-item-polled item) (not (watch-item-remote item)))) items))

(defun items-by-place (items)
  "ITEMS, the files watched, found by where their keys (WATCH-KEY) say they
are: a table from a directory's native name to a table from a name in it, as
a string (TUATARA.TEXT:OCTETS-STRING of its octets), to the items of that
name. An event is then a look in two tables, however many files are watched."
  (let ((places (make-hash-table :test 'equal)))
    (dolist (item items places)
      (dolist (key (watch-item-keys item))
        (let ((names (or (gethash (car key) places)
                         (setf (gethash (car key) places) (make-hash-table :test 'equal)))))
          (pushnew item (gethash (tuatara.text:octets-string (cdr key)) names)))))))

(defun watches-by-directory (watches)
  "WATCHES, the directories watched whole, by their native names."
  (let ((table (make-hash-table :test 'equal :size (max 16 (length watches)))))
    (dolist (watch watches table)
      (setf (gethash (directory-watch-directory watch) table) watch))))

(defun burst-due (first now quiet)
  "When to look at what changed at NOW, the first time in this burst of changes
at FIRST, in internal real time: once nothing more changes for QUIET seconds,
at most *SETTLE-LIMIT* after the first."
  (min (+ now (seconds-units quiet)) (+ first (seconds-units *settle-limit*))))

(defun note-directory-gone (names places directories now)
  "Have the files of the directories NAMES, gone away, looked at at once, found
in PLACES (ITEMS-BY-PLACE), and polled from then on, the directories no longer
among DIRECTORIES, those watched."
  (dolist (directory names)
    (remhash directory directories)
    (let ((in (gethash directory places)))
      (when in
        (maphash (lambda (file items)
                   (declare (ignore file))
                   (dolist (item items)
                     (setf (watch-item-polled item) t
                           (watch-item-due item) now)))
                 in)))))

(defun note-watch-event (items places event wds directories now &optional inotify)
  "Set when to look at the ITEMS inotify's EVENT (WD MASK NAME) concerns,
found in PLACES (ITEMS-BY-PLACE). A file written to is looked at once its
writes settle (*SETTLE-TIME*). After any other change it is looked at once the
burst it is part of is over (*BURST-TIME*). Either way it is at most
*SETTLE-LIMIT* after the first event. Everything is looked at once after
events were lost. A directory's files are looked at when it went away, polled
from then on (its watch ended in INOTIFY, which goes on watching a directory
moved)."
  (destructuring-bind (wd mask name) event
    (let ((names (gethash wd wds)))
      (cond ((= wd -1)
             (when (logtest mask +in-queue-overflow+)
               (dolist (item items) (setf (watch-item-due item) now))))
            ((null names))
            ((logtest mask +in-directory-gone+)
             (remhash wd wds)
             (when inotify (inotify-unwatch inotify wd))
             (note-directory-gone names places directories now))
            (name
             (loop with file = (tuatara.text:octets-string name)
                   with quiet = (if (= mask +in-modify+) *settle-time* *burst-time*)
                   for directory in names
                   for in = (gethash directory places)
                   do (dolist (item (and in (gethash file in)))
                        (let ((first (or (watch-item-first item) now)))
                          (setf (watch-item-first item) first
                                (watch-item-due item) (burst-due first now quiet))))))))))

(defun note-directory-event (watches by-name event wds now)
  "Set when to look at the directories of WATCHES inotify's EVENT (WD MASK
NAME) concerns, found in BY-NAME (WATCHES-BY-DIRECTORY). It is once the burst
of changes it is part of is over, at most *SETTLE-LIMIT* after the first. A
file still being written (IN_MODIFY alone) is no change to the list.
Everything is looked at after events were lost. A directory gone is looked at
every *POLL-INTERVAL* seconds until it can be watched again."
  (destructuring-bind (wd mask name) event
    (declare (ignore name))
    (flet ((due (watch)
             (let ((first (or (directory-watch-first watch) now)))
               (setf (directory-watch-first watch) first
                     (directory-watch-due watch) (burst-due first now *burst-time*)))))
      (cond ((= wd -1) (when (logtest mask +in-queue-overflow+) (mapc #'due watches)))
            ((= mask +in-modify+))
            (t (dolist (directory (gethash wd wds))
                 (let ((watch (gethash directory by-name)))
                   (when watch
                     (when (logtest mask +in-directory-gone+) (setf (directory-watch-polled watch) t))
                     (due watch)))))))))

(defun look-at-due-directories (watches now)
  "The directories of WATCHES whose time has come that changed: every one
told of by inotify, and a polled one when its stamp is not as last seen."
  (loop for watch in watches
        for due = (directory-watch-due watch)
        when (and due (>= now due))
          nconc (let ((stamp (path-stamp (directory-watch-directory watch) :failure nil))
                      (told (directory-watch-first watch)))
                  (setf (directory-watch-first watch) nil
                        (directory-watch-due watch) (and (directory-watch-polled watch)
                                                         (+ now (seconds-units *poll-interval*))))
                  (when (or told
                            (let ((old (directory-watch-stamp watch)))
                              ;; not there, or not readable, as before: no news
                              (and (or stamp old)
                                   (not (and (same-stamped-file-p stamp old)
                                             (= (stamp-mtime stamp) (stamp-mtime old)))))))
                    (setf (directory-watch-stamp watch) stamp)
                    (list (directory-watch-directory watch))))))

(defun look-at-due (items now)
  "Look at the ITEMS whose time has come, and with them those due within
*BURST-TIME*, so that files changed together are reported together; the
results of those whose file is not as last reported, remembering it as
reported. A look that fails costs that file alone: it stays due, and true is
returned as a second value."
  (let ((soon (and (some (lambda (item) (let ((due (watch-item-due item))) (and due (>= now due)))) items)
                   (+ now (seconds-units *burst-time*))))
        (failed nil))
    (values
     (loop for item in items
           for due = (watch-item-due item)
           when (and soon due (<= due soon))
             nconc (multiple-value-bind (result condition)
                       (tuatara.runtime:ignoring-errors-reported ("watching ~a" (watch-item-path item))
                         (look-at (watch-item-buffer item) (watch-item-path item) (watch-item-stamp item)))
                     (if condition
                         (progn (setf failed t) '())
                         (progn
                           (setf (watch-item-first item) nil
                                 (watch-item-due item) (and (watch-item-polled item)
                                                            (+ now (seconds-units *poll-interval*))))
                           (let ((found (fourth result)) (reported (watch-item-reported item)))
                             (unless (or (eq found :unknown)
                                         (and (null found) (null reported))
                                         (and found reported (same-state-p found reported)))
                               (setf (watch-item-reported item) found)
                               (list result)))))))
     failed)))

(defun tell-editor (buffers)
  "Wake the editor (HOST-WAKE), on the watcher's thread, to take in what the
watcher found (TAKE-FILE-LOOKS, TAKE-DIRECTORY-NEWS), of the files of
BUFFERS."
  (tuatara.runtime:ignoring-errors-reported ("taking in what the file watcher found")
    (tuatara.runtime:host-wake tuatara.runtime:*host* buffers)))

(defun soonest-due (items)
  "The soonest time any of ITEMS is due to be looked at, or NIL when none is."
  (let ((soonest nil))
    (dolist (item items soonest)
      (let ((due (watch-item-due item)))
        (when (and due (or (null soonest) (< due soonest)))
          (setf soonest due))))))

(defun inotify-asker ()
  "A function of the time now that returns an inotify instance (INOTIFY-OPEN), asked for
when *INOTIFY-ASKED-AGAIN* seconds are over since this was called or it last asked.
NIL when they are not, or none could be had, which it says once (SAY-INOTIFY-MISSING)."
  (let ((due (+ (get-internal-real-time) (seconds-units *inotify-asked-again*))))
    (lambda (now)
      (or (when (>= now due)
            (setf due (+ now (seconds-units *inotify-asked-again*)))
            (inotify-open))
          (say-inotify-missing)))))

(defun watcher-loop ()
  "What the watcher thread does: take requests, read inotify's events, look at
the files whose time has come, report what changed, and wait for the next of
these, which may be a long time; no looking without cause but for polled files.
A file or a listed directory polled for want of a watch has its watch asked
for again as often as it is looked at. Without an inotify instance one is asked for
now and then, while something waits for it (INOTIFY-ASKER). What goes wrong in one turn costs that
turn, not the watcher (a failed look at a file costs that file alone): for
*POLL-INTERVAL* after it no file or directory is looked at and the watcher is
woken only by requests, so that a fault that comes back every turn is not met
again at once; inotify's events wait until then, or the next request. The
inotify descriptor is closed when the thread ends."
  (let ((inotify (inotify-open))
        (buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (directories (make-hash-table :test 'equal))
        (wds (make-hash-table))
        (requests '())
        (items '())
        (places (make-hash-table :test 'equal))
        (watches '())
        (by-name (make-hash-table :test 'equal))
        (again 0)
        (ask (inotify-asker))
        (quiet 0))
    (labels ((watch (wanted)
               (setf requests wanted
                     items (rewatch items wanted inotify directories wds (mapcar #'directory-watch-directory watches))
                     places (items-by-place items)))
             (turn ()
               (dolist (request (sb-concurrency:receive-pending-messages *watcher-requests*))
                 (ecase (first request)
                   (:watch (watch (second request)))
                   (:call (tuatara.runtime:ignoring-errors-reported ("work handed to the file watcher")
                            (funcall (second request))))
                   (:directories (setf watches (rewatch-directories watches (second request) inotify directories wds
                                                                    items (third request))
                                       by-name (watches-by-directory watches)))))
               (let ((now (get-internal-real-time)))
                 (when inotify
                   (dolist (event (inotify-events inotify buffer))
                     ;; the lists' first: the files' forgets a directory gone
                     (note-directory-event watches by-name event wds now)
                     (note-watch-event items places event wds directories now inotify)))
                 ;; the interval may have been shortened since
                 (setf again (min again (+ now (seconds-units *poll-interval*))))
                 (when (and (>= now again) (or (watch-wanted-p items) (some #'directory-watch-polled watches)))
                   (setf again (+ now (seconds-units *poll-interval*)))
                   (unless inotify (setf inotify (funcall ask now)))
                   (watch requests)
                   (when (some #'directory-watch-polled watches)
                     (setf watches (rewatch-directories watches (mapcar #'directory-watch-directory watches)
                                                        inotify directories wds items)
                           by-name (watches-by-directory watches))))
                 (when (>= now quiet)
                   (multiple-value-bind (found failed) (look-at-due items now)
                     (when failed
                       (setf quiet (+ now (seconds-units *poll-interval*))))
                     (when found
                       (sb-concurrency:send-message *look-results* (cons :news found))
                       (tell-editor (mapcar #'first found))))
                   (let ((changed (look-at-due-directories watches now)))
                     (when changed
                       (sb-concurrency:send-message *directory-news* changed)
                       ;; a list of a directory changed is read again, its text then another
                       (tell-editor '())))))
               nil))
      (unwind-protect
           (loop
             (drain-wake-pipe *watcher-wake*)
             (when (nth-value 1 (tuatara.runtime:ignoring-errors-reported ("watching files on disk") (turn)))
               (setf quiet (+ (get-internal-real-time) (seconds-units *poll-interval*))))
             (let* ((now (get-internal-real-time))
                    (quieted (< now quiet))
                    (due (let ((times (remove nil (cons (soonest-due items) (mapcar #'directory-watch-due watches)))))
                           (and times (reduce #'min times))))
                    (until (watcher-wakes-at now quiet due))
                    (wake (car *watcher-wake*)))
               (wait-for-fds (if (and inotify (not quieted)) (list inotify wake) (list wake))
                             (and until (/ (max (- until now) 0) internal-time-units-per-second)))))
        (tuatara.runtime:close-fd-quietly inotify "inotify")))))

(defun watcher-wakes-at (now quiet due)
  "When the watcher, at NOW, next wakes of itself, in internal real time: at
the end of QUIET while it lasts, to read inotify's events whether anything is
due or not; else at DUE, the soonest look due, or never (NIL)."
  (if (< now quiet) quiet due))

(defun send-watcher (request)
  "Send REQUEST to the watcher, starting it first when needed, and wake it. A
watcher started again, the one before having ended, is told first of all the
files and directories watched so far (*WATCHED*, *WATCHED-DIRECTORIES*), all
of those directories then told of, as any may have changed meanwhile."
  (unless *watcher-wake* (setf *watcher-wake* (make-wake-pipe)))
  (unless (and *watcher* (sb-thread:thread-alive-p *watcher*))
    (when (and *watcher* *watched-directories*)
      (sb-concurrency:send-message *watcher-requests* (list :directories *watched-directories*)))
    (setf *watcher* (tuatara.runtime:make-guarded-thread #'watcher-loop :name "tuatara file watcher" :kept t))
    (when *watched* (sb-concurrency:send-message *watcher-requests* (list :watch *watched*))))
  (sb-concurrency:send-message *watcher-requests* request)
  (wake *watcher-wake*))

(defun call-on-watcher (function)
  "Have the watcher call FUNCTION, of no arguments, as soon as it can, and return
true; NIL when no watcher runs, as while no file has been visited. For work that
must not wait for the editor's thread, nor for a thread to be made. Any thread
may ask. The files are not looked at while FUNCTION runs."
  (when (and *watcher* (sb-thread:thread-alive-p *watcher*))
    (sb-concurrency:send-message *watcher-requests* (list :call function))
    (wake *watcher-wake*)
    t))

(defun watch-files (buffers)
  "Have the watcher watch the files of BUFFERS on disk from now on, and no
others, telling it only when something changed since the last call: a file
visited, killed, saved or read again. Files of pseudo file systems (/proc) are
not watched: they change as they are read."
  (flet ((watched-p (buffer)
           (and (tuatara.buffer:buffer-file buffer) (not (eq (tuatara.buffer:buffer-local buffer :file-class) :pseudo))
                (not (buffer-arriving-p buffer))))
         (item (buffer)
           (list buffer (tuatara.buffer:buffer-file buffer) (buffer-file-stamp buffer)
                 (tuatara.buffer:buffer-local buffer :file-class))))
    (unless (let ((watched *watched*))
              (and (loop for buffer in buffers
                         always (or (not (watched-p buffer))
                                    (and watched
                                         (destructuring-bind (was-buffer path stamp class) (pop watched)
                                           (and (eq was-buffer buffer) (equal path (tuatara.buffer:buffer-file buffer))
                                                (eq stamp (buffer-file-stamp buffer))
                                                (eq class (tuatara.buffer:buffer-local buffer :file-class)))))))
                   (null watched)))
      (setf *watched* (loop for buffer in buffers when (watched-p buffer) collect (item buffer)))
      (send-watcher (list :watch *watched*)))))

(defun watch-directories (lists)
  "Have the watcher watch the directories of LISTS whole from now on, and no
others, telling it only when that changed: what changes in them comes back
through TAKE-DIRECTORY-NEWS. Each of LISTS is (DIRECTORIES . READ):
DIRECTORIES native names ending in /, READ NIL or a function giving, for one
of them, the STAMP it had when what the caller knows of it was read
\(DIRECTORY-ENTRIES's third value), or NIL. A directory not watched until now
is told of straight away unless each READ of the lists it is in gives the
stamp it still has. Tens of thousands of directories are compared in time
growing with their number alone. Returns the directories watched, each once."
  (let ((wanted (unique-strings (loop for (directories) in lists append directories)))
        (watched (make-hash-table :test 'equal :size (max 16 (length *watched-directories*)))))
    (dolist (d *watched-directories*) (setf (gethash d watched) t))
    (unless (and (= (length wanted) (length *watched-directories*))
                 (every (lambda (d) (gethash d watched)) wanted))
      (let ((stamps (make-hash-table :test 'equal)))
        (loop for (directories . read) in lists
              do (dolist (d directories)
                   (unless (gethash d watched)
                     (push (and read (funcall read d)) (gethash d stamps)))))
        (setf *watched-directories* wanted)
        (send-watcher (list :directories wanted stamps))))
    wanted))

(defun take-directory-news ()
  "The directories (WATCH-DIRECTORIES) the watcher found changed since this
was last asked, native names ending in /."
  (unique-strings (loop for message in (sb-concurrency:receive-pending-messages *directory-news*) append message)))

(defun take-file-looks ()
  "Note what the watcher found in each buffer's FILE-DISK-STATE, as CHECK-FILE
does, skipping buffers saved, reverted or killed since, and those being saved
\(the change is the save). Returns the buffers whose state changed, and as a
second value those whose file changed again without the state changing (a
file that goes on growing)."
  (let ((changed '()) (again '()))
    (dolist (message (sb-concurrency:receive-pending-messages *look-results*))
      (dolist (result (cdr message))
        (destructuring-bind (buffer path stamp now) result
          (when (and (tuatara.buffer:live-buffer-p buffer)
                     (equal path (tuatara.buffer:buffer-file buffer))
                     (eq stamp (buffer-file-stamp buffer))
                     (not (eq now :unknown))
                     (not (saving-p buffer)))
            (multiple-value-bind (state new) (note-disk-status buffer (disk-status buffer stamp now))
              (cond (new (pushnew buffer changed))
                    (state (pushnew buffer again))))))))
    (let ((grown (nreverse (set-difference again changed))))
      (values (nreverse changed) grown))))
