;;;; lisp/files/copy-out.lisp --- Where a file made from one you have open is offered.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(define-setting *copy-out-directory* "~/"
  "Where a file made from one you have open is offered when it cannot go
beside that file: the file is evidence (*EVIDENCE-DIRECTORIES*), or nothing
may be written beside it. A file embedded in a PDF saved, the colours of its
lines written out, and the like. You may name another place when asked.
- a directory, ~ standing for your home directory: \"~/\", as standard, or
  \"~/Exports/\". For a file opened over ssh it is on that file's machine:
  its copies stay on the server and nothing is brought here.
- :downloads: your download directory on this machine (the one
  XDG_DOWNLOAD_DIR names in user-dirs.dirs, else ~/Downloads/). For a file
  opened over ssh, its copies are brought here.
Where nothing may be written there, copied-out/ in the state directory, kept
for you alone, is offered, on this machine for a file opened over ssh too."
  :values (or (member :downloads) directory))

(define-setting *copy-out-evidence-directory* :downloads
  "No longer used: *COPY-OUT-DIRECTORY* now says where a file made from one
that is evidence (*EVIDENCE-DIRECTORIES*) is offered. Kept until 1.0 so that
an init file setting it still loads."
  :values (or (member :downloads) directory)
  :obsolete "1.0")

(defun kept-copies-directory ()
  "Where a file made from one you have open goes when nowhere else may be
written: copied-out/ in the state directory, kept for you alone, never swept
as the cache is; made when it is not there."
  (private-state-directory "copied-out/"))

(defun copy-out-source-name (path)
  "The name of the file PATH stands for as you would give it: /ssh:HOST:/path
when PATH is such a name, or the copy here of a file on another machine
\(REMOTE-COPY-NAME); else PATH. Complexity: O(the entries of the cache)."
  (or (and (remote-name-p path) path) (remote-copy-name path) path))

(defun copy-out-directory (path)
  "The directory offered for a file made from the file at PATH, ending in /:
the directory PATH is in, else as *COPY-OUT-DIRECTORY* says when PATH is
evidence (*EVIDENCE-DIRECTORIES*), nothing may be written beside it or PATH is
NIL, else KEPT-COPIES-DIRECTORY. For a file on another machine, named
/ssh:HOST:/path or the copy here of one (COPY-OUT-SOURCE-NAME), both are
places on that machine, /ssh:HOST:/dir/ and /ssh:HOST:~/ (:DOWNLOADS alone
being here). A directory offered is there and may be written in by you
\(TUATARA.IO:WRITABLE-P, REMOTE-DIRECTORY-WRITABLE-P). Asks the disk, or the
server, about each name of PATH, which may take long: on the editor's thread,
ask with COPY-OUT-DIRECTORY-LATER instead. Complexity: O(the names in PATH)."
  (let ((name (and path (copy-out-source-name path))))
    (or (if (and name (remote-name-p name))
            (remote-copy-out-directory name)
            (let ((own (and name (tuatara.io:parent-path name))))
              (flet ((usable (directory) (and directory (tuatara.io:writable-p directory) directory)))
                (or (and own (not (evidence-path-p own)) (usable own))
                    (usable (if (eq *copy-out-directory* :downloads)
                                (tuatara.io:download-directory)
                                (tuatara.io:slash-ended
                                 (tuatara.io:native (tuatara.io:expand-path *copy-out-directory*)))))))))
        (kept-copies-directory))))

(defvar *copy-out-wait* 1/20
  "Seconds copy-out-directory-later waits for the directory before letting the
work go on in the background.")

(defun copy-out-directory-later (path then &key buffer)
  "Work out in the background the directory offered for a file made from the
file at PATH (COPY-OUT-DIRECTORY), then call THEN with it, a native name
ending in /, as the editor's next command, where it may ask where to write.
The work is a job of BUFFER (NIL for none), and THEN is not called once BUFFER
has been killed; when it fails, the echo area says why. Called on the
editor's thread, which never waits on the disk: what is found at once is
asked for before the next key, else when it is found. Returns the job.
Complexity: O(1) on the calling thread."
  (let ((job (work-later buffer "finding where to write"
                         (lambda () (copy-out-directory path))
                         (lambda (directory) (defer-action (lambda () (funcall then directory)))))))
    (take-in-soon job *copy-out-wait* "Finding where to write")
    job))
