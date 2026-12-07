;;;; tools/quicklisp.lisp --- Load Quicklisp, wherever it is installed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded by the scripts that load Tuatara and by the test runners: Quicklisp's
;;;; setup.lisp from $QUICKLISP_SETUP, else ~/quicklisp/ (Quicklisp's own
;;;; default), else ~/.local/share/quicklisp/; not again when it is loaded
;;;; already, as from ~/.sbclrc. Then tools/lisp-archives.sh check says whether
;;;; the libraries it loads are the ones tools/lisp-archives.sha256 lists, and
;;;; Lisp ends with exit 1 when they are not.

(unless (find-package :ql)
  (let ((setup (find-if #'probe-file
                        (remove nil (list (let ((given (sb-ext:posix-getenv "QUICKLISP_SETUP")))
                                            (and given (plusp (length given)) (sb-ext:parse-native-namestring given)))
                                          (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))
                                          (merge-pathnames ".local/share/quicklisp/setup.lisp"
                                                           (user-homedir-pathname)))))))
    (if setup
        (load setup)
        (error "Quicklisp is not installed: see HACKING.org, or set QUICKLISP_SETUP to its setup.lisp"))))

(let ((script (merge-pathnames "lisp-archives.sh" *load-truename*))
      (home (symbol-value (find-symbol "*QUICKLISP-HOME*" "QL-SETUP")))
      (messages (make-string-output-stream)))
  (unless (zerop (sb-ext:process-exit-code
                  (sb-ext:run-program "/usr/bin/env"
                                      (list "bash" (sb-ext:native-namestring script) "check"
                                            (string-right-trim "/" (sb-ext:native-namestring home)))
                                      :output nil :error messages)))
    (format *error-output* "~&~a~%The libraries are not the ones tools/lisp-archives.sha256 lists: nothing loaded.~%"
            (get-output-stream-string messages))
    (finish-output *error-output*)
    (sb-ext:exit :code 1 :abort t)))
