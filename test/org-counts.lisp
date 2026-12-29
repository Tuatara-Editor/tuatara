;;;; test/org-counts.lisp --- What Org's boxes and statistics cookies become, held against Org's own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun org-counts-after (text change line)
  "The lines of TEXT, an Org file, that are another once CHANGE is made on LINE, from 1, each (LINE
TEXT): TICK, its box ticked or cleared; HALF, made [-]; DONE or TODO, its headline given that keyword."
  (let ((buffer (tuatara.buffer:make-buffer "counts" :text text))
        (tuatara-user:*org-log-checkboxes* nil) (tuatara-user:*org-log-done* nil)
        (tuatara-user:*org-todo-follows-checkboxes* nil))
    (unwind-protect
         (let ((tuatara.command:*current-buffer* buffer))
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::org-mode)
           (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-goto-line buffer (1- line)))
           (if (member change '(done todo))
               (progn (tuatara.defaults::org-set-todo-to (symbol-name change))
                      (tuatara.defaults::org-todo-changed buffer))
               (let* ((parse (tuatara.defaults::org-parse-now buffer))
                      (at (tuatara.defaults::org-parse-point parse))
                      (item (tuatara.defaults::org-checkbox-item-at (tuatara.defaults::org-parse-tree parse) text at)))
                 (if (eq change 'tick)
                     (tuatara.defaults::org-toggle-checkbox parse at item)
                     (tuatara.defaults::org-set-checkbox parse at item 'tuatara.defaults::trans))))
           (loop for before in (uiop:split-string text :separator '(#\Newline))
                 for after in (uiop:split-string (tuatara.buffer:buffer-string buffer) :separator '(#\Newline))
                 for n from 1
                 unless (string= before after) collect (list n after)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org boxes-and-counts-as-org-makes-them)
  ;; boxes [ ], [-] and [X] under each other, items without one between, counts on items and headlines, COOKIE_DATA:
  ;; every box and every task of the files changed in turn, as Org left them (tools/counts-oracle.el)
  (let ((files (directory (merge-pathnames "test/org/counts/*.org" (asdf:system-source-directory :tuatara)))))
    (is = 2 (length files))
    (dolist (path files)
      (let ((text (alexandria:read-file-into-string path))
            (changes (with-open-file (in (make-pathname :type "expected" :defaults path))
                       (let ((*package* (find-package '#:tuatara.tests)) (*read-eval* nil)) (read in)))))
        (true (< 10 (length changes)))
        (loop for (change line . lines) in changes
              do (is equal lines (org-counts-after text change line)
                      "~a: ~a on line ~d" (pathname-name path) change line))))))

(define-test (org a-count-of-tasks-alone-is-left-as-it-is)
  ;; C-c C-c on a cookie that counts TODO headlines, and there are none: said, nothing changed
  (let ((text (format nil "* Head [3/4]~%:PROPERTIES:~%:COOKIE_DATA: todo~%:END:~%- [X] kea~%")))
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 7 l C-c C-c" :text text :width 100)
      (is string= text (session-text editor))
      (true (message-says f "COOKIE_DATA" "there are none")))))

(defun org-text-and-parses (text line function)
  "What a buffer of TEXT, an Org file, holds once FUNCTION is called with it and its parse, point on
LINE, from 1, and how many times it was parsed meanwhile."
  (let ((buffer (tuatara.buffer:make-buffer "counts" :text text)))
    (unwind-protect
         (let ((tuatara.command:*current-buffer* buffer))
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::org-mode)
           (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-goto-line buffer (1- line)))
           (let* ((parse (tuatara.defaults::org-parse-now buffer))
                  (parses (nth-value 1 (counting-calls (tuatara.defaults::org-parse) (funcall function buffer parse)))))
             (values (tuatara.buffer:buffer-string buffer) parses)))
      (tuatara.buffer:kill-buffer buffer))))

(defun org-nested-tasks (depth &key (data "todo recursive") (keyword ""))
  "The Org text of DEPTH headlines, each under the one before it and with [0/1], KEYWORD first in its
title, the topmost with DATA as its COOKIE_DATA, and a task under the last."
  (format nil "* ~aLevel [0/1]~%:PROPERTIES:~%:COOKIE_DATA: ~a~%:END:~%~{~a ~aLevel [0/1]~%~}~a TODO task~%~
               SCHEDULED: <2026-10-27 Tue>~%"
          keyword data
          (loop for level from 2 to depth collect (make-string level :initial-element #\*) collect keyword)
          (make-string (1+ depth) :initial-element #\*)))

(define-test (org recursive-counts-from-one-parse)
  ;; a task changed under headlines that all count it: every count of them told from one parse, however many there are
  (let ((tuatara-user:*org-log-done* nil) (tuatara-user:*org-todo-follows-checkboxes* nil))
    (dolist (depth '(1 8))
      (let* ((parses 0)
             (text (org-text-and-parses
                    (org-nested-tasks depth) (+ depth 4)
                    (lambda (buffer parse)
                      (declare (ignore parse))
                      (tuatara.defaults::org-set-todo-to "DONE")
                      (setf parses (nth-value 1 (counting-calls (tuatara.defaults::org-parse-now)
                                                  (tuatara.defaults::org-todo-changed buffer))))))))
        (is = depth (cl-ppcre:count-matches "\\[1/1\\]" text) "~a" text)
        (is = 1 parses "~d headlines" depth))))
  ;; those that are tasks follow, each closed once all it counts are done
  (let ((tuatara-user:*org-todo-follows-checkboxes* t))
    (is = 6 (cl-ppcre:count-matches
             "(?m)^\\*+ DONE"
             (org-text-and-parses (org-nested-tasks 5 :keyword "TODO ") 9
                                  (lambda (buffer parse)
                                    (declare (ignore parse))
                                    (tuatara.defaults::org-set-todo-to "DONE")
                                    (tuatara.defaults::org-todo-changed buffer)))))))

(define-test (org box-ticked-from-the-parse-at-hand)
  ;; a box ticked, with the counts and boxes above it: told from the parse there is, the note not parsed again
  (flet ((tick (line text)
           (multiple-value-list
            (org-text-and-parses text line
                                 (lambda (buffer parse)
                                   (declare (ignore buffer))
                                   (let ((at (tuatara.defaults::org-parse-point parse)))
                                     (tuatara.defaults::org-toggle-checkbox
                                      parse at (tuatara.defaults::org-checkbox-item-at
                                                (tuatara.defaults::org-parse-tree parse)
                                                (tuatara.defaults::org-parse-text parse) at))))))))
    (let ((tuatara-user:*org-log-checkboxes* nil) (tuatara-user:*org-log-done* nil)
          (tuatara.defaults::*org-now* (encode-universal-time 0 17 14 2 10 2026)))
      (is equal (list (format nil "* Head [1/2]~%- [-] kea [1/2]~%  - [X] one~%  - [ ] two~%- [X] moa~%") 0)
          (tick 3 (format nil "* Head [1/2]~%- [ ] kea [0/2]~%  - [ ] one~%  - [ ] two~%- [X] moa~%")))
      (is equal (list (format nil "* TODO Head [1/2]~%- [X] kea~%- [ ] moa~%") 0)
          (tick 2 (format nil "* TODO Head [0/2]~%- [ ] kea~%- [ ] moa~%")))
      ;; the last box: the task is done, and what counts it is told of it
      (is string= (format nil "* Top [1/1]~%** DONE Head [2/2]~%CLOSED: [2026-10-02 Fri 14:17]~%- [X] kea~%- [X] moa~%")
          (first (tick 4 (format nil "* Top [0/1]~%** TODO Head [1/2]~%- [X] kea~%- [ ] moa~%"))))
      ;; boxes under a headline that counts the tasks under it instead
      (flet ((note (box)
               (format nil "* TODO Head [1/2]~%:PROPERTIES:~%:COOKIE_DATA: todo~%:END:~%~
                            - [~a] kea~%** DONE a~%** TODO b~%"
                       box)))
        (is string= (note "X") (first (tick 5 (note " "))))))))

(define-modal-test (org agenda-undo-tells-of-a-clock-ended-elsewhere)
  ;; clocking in on a task of one file ended the clock of another: undo takes the new clock away and says that the other
  ;; stays ended
  (with-test-directory (dir)
    (let* ((paths (loop for name in '("aye.org" "bee.org") collect (namestring (merge-pathnames name dir))))
           (tuatara-user:*org-agenda-files* paths)
           (tuatara.defaults::*org-clock* nil)
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026))
           (said '()))
      (dolist (path paths)
        (put-file path (format nil "* TODO ~a~%SCHEDULED: <2026-10-27 Tue>~%" (pathname-name path))))
      (let ((buffers (mapcar #'tuatara.io:visit-file paths)))
        (flet ((clocks () (loop for buffer in buffers
                                collect (cl-ppcre:count-matches "CLOCK:" (tuatara.buffer:buffer-string buffer)))))
          (unwind-protect
               (run-keys (append (list "M-x o r g - a g e n d a - l i s t RET" #'wait-for-jobs-ended :tick "j")
                                 (loop for keys in '("M-x o r g - a g e n d a - c l o c k - i n RET" "j"
                                                     "M-x o r g - a g e n d a - c l o c k - i n RET"
                                                     "M-x o r g - a g e n d a - u n d o RET")
                                       append (list keys #'wait-for-jobs-ended :tick))
                                 (list (lambda () (push (last-message) said) (is equal '(1 0) (clocks)))
                                       "M-x o r g - a g e n d a - u n d o RET"
                                       (lambda () (push (last-message) said) (is equal '(1 0) (clocks)))))
                         :width 120 :height 30)
            (forget-file-buffers)
            (let ((agenda (tuatara.buffer:find-buffer "*Org Agenda*")))
              (when agenda (tuatara.buffer:kill-buffer agenda))))))
      (is equal '("Undone in bee.org; the clock ended in aye.org stays ended"
                  "aye.org was changed since, by you or as a clock ended: undo there first")
          (reverse said)))))

(define-modal-test (org agenda-undo-takes-back-all-a-change-did)
  ;; a task changed twice from the agenda, the headlines above it counted and closed with it: each undo there takes
  ;; back one change with all that followed from it
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "deep.org" dir)))
           (tuatara-user:*org-agenda-files* (list path))
           (tuatara-user:*org-log-done* nil)
           (tuatara.defaults::*org-clock* nil)
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026)))
      (flet ((texts (text &rest keys)
               ;; the file's text at first and after each of KEYS, on the agenda's line of the task
               (put-file path text)
               (let* ((buffer (tuatara.io:visit-file path)) (texts (list (tuatara.buffer:buffer-string buffer))))
                 (unwind-protect
                      (progn
                        (run-keys (append (list "M-x o r g - a g e n d a - l i s t RET" #'wait-for-jobs-ended :tick "j")
                                          (loop for key in keys
                                                append (list key #'wait-for-jobs-ended :tick
                                                             (lambda ()
                                                               (push (tuatara.buffer:buffer-string buffer) texts)))))
                                  :width 100 :height 30)
                        (reverse texts))
                   (forget-file-buffers)
                   (let ((agenda (tuatara.buffer:find-buffer "*Org Agenda*")))
                     (when agenda (tuatara.buffer:kill-buffer agenda))))))
             (command (name) (format nil "M-x ~a RET" (typed-keys name))))
        (dolist (follows '(nil t))
          (let ((tuatara-user:*org-todo-follows-checkboxes* follows))
            (loop for text in (list (org-nested-tasks 4) (org-nested-tasks 4 :keyword "TODO ")
                                    (org-nested-tasks 3 :data "todo" :keyword "TODO ")
                                    ;; a task that repeats goes on to its next day
                                    (cl-ppcre:regex-replace "Tue>" (org-nested-tasks 3 :keyword "TODO ") "Tue +1d>"))
                  do (destructuring-bind (first done reopened back before)
                         (texts text (command "org-agenda-todo") (command "org-agenda-todo")
                                (command "org-agenda-undo") (command "org-agenda-undo"))
                       (is string/= first done)
                       (is string/= done reopened)
                       (is string= done back "~a" text)
                       (is string= first before "~a" text)))))
        ;; clocking in ends the clock running on another task of the file: one change
        (let ((text (format nil "* TODO kea~%SCHEDULED: <2026-10-27 Tue>~%* TODO moa~%SCHEDULED: <2026-10-27 Tue>~%")))
          (destructuring-bind (first in moved other back before)
              (texts text (command "org-agenda-clock-in") "j" (command "org-agenda-clock-in")
                     (command "org-agenda-undo") (command "org-agenda-undo"))
            (is string= in moved)
            (is = 2 (cl-ppcre:count-matches "CLOCK:" other) "~a" other)
            (is string= in back)
            (is string= first before)))))))
