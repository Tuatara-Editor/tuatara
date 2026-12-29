;;;; test/scratch-lists.lisp --- Lists kept in scratch files: what goes in comes out, and nothing is left behind.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test scratch-lists
  :description "Lists of records that take little memory however long: each field comes back as it was, in order, and
the scratch files are gone however the work on them ends.")

(defun records-of (lists name)
  "The records of the list called NAME of LISTS, each a list of its fields."
  (let ((records '()))
    (tuatara:map-scratch-list (lambda (&rest fields) (push fields records)) lists name)
    (nreverse records)))

(defun scratch-files-of (function)
  "How many descriptors are open after FUNCTION beyond those before it, and how many scratch files it made. What it is
called with is a function giving how many it has made so far. An error of FUNCTION's is not passed on."
  (let ((made 0) (before (open-descriptors)))
    (sb-int:encapsulate 'tuatara.io:open-scratch-file 'counted
                        (lambda (open &rest arguments) (multiple-value-prog1 (apply open arguments) (incf made))))
    (unwind-protect (ignore-errors (funcall function (lambda () made)))
      (sb-int:unencapsulate 'tuatara.io:open-scratch-file 'counted))
    (values (- (open-descriptors) before) made)))

(define-test (scratch-lists fields-as-they-were)
  ;; names that hold anything, and every other kind of field, from memory and from the disk
  (let* ((odd (coerce (loop for code from 0 below 256 collect (code-char code)) 'string))
         (raw (tuatara.text:octets-string (coerce #(47 255 10 0 195 40 226 128 174) '(vector (unsigned-byte 8)))))
         (stamp (tuatara.io:make-stamp 1 2 3 -4000000000 5 #o100644 7 8 (expt 10 18)))
         (records (list (list "" nil "nil") (list odd raw (format nil "~c7:x~%" (code-char #x1F600)))
                        (list 0 -1 (expt 2 80)) (list :file :|odd Name| nil) (list) (list "one")
                        (list (make-string 200000 :initial-element #\é) 1))))
    (dolist (held '(10 1000000))
      (let ((tuatara.defaults::*spool-held-octets* held))
        (tuatara:with-scratch-lists (lists)
          (dolist (record records) (apply #'tuatara:scratch-list-add lists "a" record))
          (tuatara:scratch-list-add lists "a" stamp "after")
          (tuatara:scratch-list-add lists :other "elsewhere")
          (dotimes (time 2)
            (let ((given (records-of lists "a")))
              (is equal records (butlast given) "~d octets held, time ~d" held time)
              (is equalp (list stamp "after") (first (last given)))))
          (is equal '(("elsewhere")) (records-of lists :other))
          (is equal '() (records-of lists "none")))))))

(define-test (scratch-lists gone-however-it-ends)
  ;; two lists on the disk; left with a value, by an error while adding or while going through, and by a throw
  (let ((tuatara.defaults::*spool-held-octets* 100))
    (flet ((fill-both (lists)
             (dotimes (i 50) (dolist (name '(:one :two)) (tuatara:scratch-list-add lists name i "name")))))
      (loop for (words . end) in (list (cons "a value" (lambda (lists) (records-of lists :one)))
                                       (cons "an error" (lambda (lists) (error "with ~a" lists)))
                                       (cons "an error at a record"
                                             (lambda (lists)
                                               (tuatara:map-scratch-list (lambda (i name)
                                                                           (declare (ignore name))
                                                                           (when (= i 20) (error "in the middle")))
                                                                         lists :one)))
                                       (cons "a throw" (lambda (lists) (declare (ignore lists)) (throw 'out nil))))
            do (multiple-value-bind (left made)
                   (scratch-files-of (lambda (so-far)
                                       (declare (ignore so-far))
                                       (catch 'out (tuatara:with-scratch-lists (lists)
                                                     (fill-both lists)
                                                     (funcall end lists)))))
                 (is = 2 made "~a" words)
                 (is = 0 left "~a" words)))))
  (is equal '(1 2) (multiple-value-list (tuatara:with-scratch-lists (lists)
                                          (tuatara:scratch-list-add lists 1 1)
                                          (values 1 2)))))

(define-test (scratch-lists full-disk)
  ;; the disk takes no more once a part is written: an error that says so, what was added is still there, and the
  ;; scratch file is let go of
  (let ((tuatara.defaults::*spool-held-octets* 100) (added 0) (why nil) (listed nil))
    (multiple-value-bind (left made)
        (scratch-files-of
         (lambda (so-far)
           (tuatara:with-scratch-lists (lists)
             (sb-int:encapsulate 'tuatara.io:write-octets 'full
                                 (lambda (write &rest arguments)
                                   (if (and (plusp (funcall so-far)) (> added 30))
                                       (error 'tuatara.io:file-system-error :operation "write" :path "x"
                                                                            :reason "the drive is full")
                                       (apply write arguments))))
             (unwind-protect
                  (handler-case (dotimes (i 1000) (tuatara:scratch-list-add lists :met i) (incf added))
                    (tuatara.io:file-system-error (condition) (setf why (princ-to-string condition))))
               (sb-int:unencapsulate 'tuatara.io:write-octets 'full))
             (setf listed (records-of lists :met)))))
      (true (search "the drive is full" why))
      (true (< 30 added 100))
      (is equal (loop for i to added collect (list i)) listed)
      (is = 1 made)
      (is = 0 left))))

(define-test (scratch-lists stopped)
  ;; a job asked to stop while it goes through a list ends before the next record, its scratch file gone
  (let ((tuatara.defaults::*spool-held-octets* 100) (seen 0) (cancel (list nil)) (stopped nil))
    (multiple-value-bind (left made)
        (scratch-files-of
         (lambda (so-far)
           (declare (ignore so-far))
           (let ((tuatara.runtime::*work-cancel* cancel))
             (handler-case
                 (tuatara:with-scratch-lists (lists)
                   (dotimes (i 100) (tuatara:scratch-list-add lists :met i))
                   (tuatara:map-scratch-list (lambda (i) (incf seen) (when (= i 9) (setf (car cancel) t))) lists :met))
               (tuatara.runtime:job-stopped () (setf stopped t))))))
      (true stopped)
      (is = 10 seen)
      (is = 1 made)
      (is = 0 left))))

(define-test (scratch-lists little-memory)
  ;; a list of 100,000 records keeps no more in memory than a short one
  (let ((tuatara.defaults::*spool-held-octets* 10000) (sum 0))
    (tuatara:with-scratch-lists (lists)
      (dotimes (i 100000) (tuatara:scratch-list-add lists :met "a/name" i))
      (true (<= (tuatara.defaults::spool-held-octets (gethash :met lists)) 10000))
      (tuatara:map-scratch-list (lambda (name i) (declare (ignore name)) (incf sum i)) lists :met)
      (is = (/ (* 100000 99999) 2) sum))))

(define-test (scratch-lists still-the-same-one)
  ;; a directory written in is the one it was; another in its place, a link to it, or nothing there is not
  (with-test-directory (dir)
    (flet ((path (name) (tuatara.io:native (merge-pathnames name dir))))
      (sb-posix:mkdir (path "kept") #o700)
      (let ((stamp (tuatara:path-stamp (path "kept"))))
        (put-file (merge-pathnames "kept/new" dir) "x")
        (true (tuatara:stamp-stands-p (path "kept") stamp))
        (false (tuatara:stamp-stands-p (path "kept") stamp :change t))
        (sb-posix:rename (path "kept") (path "away"))
        (false (tuatara:stamp-stands-p (path "kept") stamp) "gone")
        (sb-posix:symlink (path "away") (path "kept"))
        (false (tuatara:stamp-stands-p (path "kept") stamp) "a link")
        (sb-posix:unlink (path "kept"))
        (sb-posix:mkdir (path "kept") #o700)
        (false (tuatara:stamp-stands-p (path "kept") stamp) "another")
        (true (tuatara:stamp-stands-p (path "away") stamp))))))

(define-test (scratch-lists time-of-a-stamp)
  (is = (encode-universal-time 59 59 23 31 12 1969 0)
      (tuatara:stamp-modified-time (tuatara.io:make-stamp 1 1 1 -1 1 #o100600 0 0)))
  (is = (encode-universal-time 1 0 0 1 1 1970 0)
      (tuatara:stamp-modified-time (tuatara.io:make-stamp 1 1 1 1999999999 1 #o100600 0 0))))
