;;;; lisp/org/named-files.lisp --- Which of the files a note names the editor reads for it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A note may name other files: the ones a clock table counts, the archive its
;;;; entries go to. As a note may come from anybody, only files beside it or among
;;;; the agenda's are read.

(in-package #:tuatara.defaults)

(defun org-path-beside-p (path directory &optional agenda)
  "True when the file at PATH (native) stands in DIRECTORY or under it, every
link and .. in either followed (TUATARA.IO:REALLY-WITHIN-P), or is one of AGENDA, the
agenda's files: what a file may have the editor read when it names a file."
  (or (member path agenda :test #'equal)
      (and directory (tuatara.io:really-within-p path directory))))

(defparameter *org-default-archive* "%s_archive::"
  "Where the archived entries of a note with no #+ARCHIVE: are looked for: %s
stands for the file's name.")

(defun org-archive-files-of (path text &optional (agenda (org-agenda-file-paths)))
  "The archive files of the Org file at PATH (native; TEXT its text): the file
its #+ARCHIVE: setting names before the ::, %s standing for the file's name,
NAME_archive beside it without one, and the files its :ARCHIVE: properties name.
Of those, the regular files that exist, standing in the file's directory or under
it or among AGENDA's files, since a file must not have the editor read
elsewhere."
  (let* ((directory (tuatara.io:parent-path path))
         (name (tuatara.io:native-file-name path))
         (locations (cons (or (org-file-keyword text "ARCHIVE") *org-default-archive*)
                          (let ((found '()))
                            (cl-ppcre:do-register-groups (value)
                                ("(?im)^[ \\t]*:ARCHIVE:[ \\t]+(\\S(?:.*\\S)?)[ \\t]*$" text)
                              (push value found))
                            (nreverse found))))
         (files '()))
    (dolist (location locations (nreverse files))
      (let ((separator (search "::" location)))
        (when separator
          (let ((pattern (string-trim '(#\Space #\Tab) (subseq location 0 separator))))
            (when (plusp (length pattern))
              (let ((file (ignoring-errors-reported ("finding the file ~a" pattern)
                            (tuatara.io:native
                             (tuatara.io:expand-path (cl-ppcre:regex-replace-all "%s" pattern
                                                                                 (lambda (&rest r)
                                                                                   (declare (ignore r))
                                                                                   name)
                                                                                 :simple-calls t)
                                                     :directory (or directory (tuatara.io:default-directory)))))))
                (when (and file
                           (not (member file files :test #'equal))
                           (eq :regular (tuatara.io:path-kind file))
                           (org-path-beside-p file directory agenda))
                  (push file files))))))))))
