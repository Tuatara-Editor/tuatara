;;;; tools/quicklisp.lisp --- Load Quicklisp, wherever it is installed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded by the scripts that load Tuatara and by the test runners: Quicklisp's
;;;; setup.lisp from $QUICKLISP_SETUP, which must be there when that is set, else
;;;; ~/quicklisp/ (Quicklisp's own default), else ~/.local/share/quicklisp/; not
;;;; again when it is loaded already, as from ~/.sbclrc. Then
;;;; tools/lisp-archives.sh check says whether the libraries it loads are the ones
;;;; tools/lisp-archives.sha256 lists, and Lisp ends with exit 1 when they are not.

(unless (find-package :ql)
  (let* ((given (sb-ext:posix-getenv "QUICKLISP_SETUP"))
         (places (if (and given (plusp (length given)))
                     (list (sb-ext:parse-native-namestring given))
                     (list (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))
                           (merge-pathnames ".local/share/quicklisp/setup.lisp" (user-homedir-pathname)))))
         (setup (find-if #'probe-file places)))
    (cond (setup (load setup))
          ((and given (plusp (length given)))
           (error "QUICKLISP_SETUP names ~a, which is not there" given))
          (t (error "Quicklisp is not installed: see HACKING.org, or set QUICKLISP_SETUP to its setup.lisp")))))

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
