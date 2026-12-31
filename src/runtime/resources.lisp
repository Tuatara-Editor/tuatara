;;;; src/runtime/resources.lisp --- Where Tuatara's own files are, and the variables it reads.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

(defparameter *source-tree*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-parent-directory-pathname
    (uiop:pathname-directory-pathname #.(or *compile-file-truename* *load-truename*))))
  "The source tree Tuatara runs from: where what it reads is found when it
does not stand beside the program. Running from its sources, the tree they
are in; the saved program, the tree whose build/ it stands in, else its own
directory (PROGRAM-SOURCE-TREE): a saved program never looks where it was
built, nor keeps that place.")

(defun program-source-tree (program)
  "The source tree the program at PROGRAM (a pathname) stands in: the
directory above PROGRAM's when that holds tuatara.asd, as build/tuatara in a
source tree does; else PROGRAM's own directory, as in a release."
  (let* ((own (uiop:pathname-directory-pathname program))
         (above (uiop:pathname-parent-directory-pathname own)))
    (if (probe-file (merge-pathnames "tuatara.asd" above)) above own)))

(defun forget-source-tree ()
  "Forget the source tree, so that a saved program does not keep the place it
was built in; it finds its own as it starts (FIND-SOURCE-TREE)."
  (setf *source-tree* nil))

(defun find-source-tree ()
  "Set *SOURCE-TREE* for the saved program as it starts, from where it stands
\(PROGRAM-SOURCE-TREE)."
  (setf *source-tree* (and sb-ext:*runtime-pathname*
                           (program-source-tree (sb-ext:parse-native-namestring sb-ext:*runtime-pathname*)))))

(pushnew 'forget-source-tree sb-ext:*save-hooks*)
(pushnew 'find-source-tree sb-ext:*init-hooks*)

(defun resource-directories (beside source &key existing)
  "The directories Tuatara looks in, in order, for what it reads besides its
program: BESIDE (a directory name ending in /) beside the program, as a
release lays it out, then SOURCE in the source tree (*SOURCE-TREE*); with
EXISTING, only those that exist."
  (let ((all (remove nil (list (and sb-ext:*runtime-pathname*
                                    (merge-pathnames beside
                                                     (uiop:pathname-directory-pathname
                                                      (sb-ext:parse-native-namestring sb-ext:*runtime-pathname*))))
                               (and *source-tree* (merge-pathnames source *source-tree*))))))
    (if existing (remove-if-not #'uiop:directory-exists-p all) all)))

(defun own-variable (name)
  "The value of the environment variable NAME as the editor itself has it,
or NIL when it has none: what the editor's own directories, time zone, terminal
and switches are read from. A program started for someone else is given their
variables where they came with a request (PROGRAM-VARIABLE); this one never
follows them."
  (sb-posix:getenv name))
