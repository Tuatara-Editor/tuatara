;;;; src/program/package.lisp --- Package definition for tuatara.program.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.program
  (:use #:cl)
  (:import-from #:tuatara.runtime #:define-record)
  (:import-from #:tuatara.defaults #:forwardable-path-p)
  (:import-from #:tuatara.io #:terminal-p)
  (:documentation "The program's start: the command line, the terminal, the window, the daemon and its clients, and the
manual pages, shared by tools/tui.lisp and the saved executable.")
  (:export #:main #:image-toplevel #:*built-heap* #:*options* #:*option-help* #:*environment-help* #:*usage-forms*
           #:write-man-pages #:write-bash-completion))
