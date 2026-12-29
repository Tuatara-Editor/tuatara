;;;; lisp/files/file-sums.lisp --- The SHA-256 sums of files chosen in a list, and of all below a directory.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x sha256-sum in a list of files comes here with the files chosen. One job
;;;; sums them all, and of a directory every file below it, and tells of each in
;;;; a report (lisp/files/sums-report.lisp). The directories are gone through
;;;; once, which tells how much there is; what was met is listed in a scratch
;;;; file, and each thing listed is then summed, or named with why not: one that
;;;; went away meanwhile, a link, which is not followed, and what is no file.

(in-package #:tuatara.defaults)

(defparameter *file-sum-outcomes*
  '((:failed "~:d NOT SUMMED" "NOT SUMMED, so nothing is known of these" "NOT SUMMED")
    (:unread "~:d director~:@p NOT READ" "NOT READ, so nothing is known of what is in these" "NOT READ" nil
     "~:d director~:@p not read")
    (:link "~:d link~:p not followed" "Links, not followed and not summed" "a link, not followed" nil "~:d link~:p")
    (:other "~:d not a file" "Named pipes, sockets and devices, not read" "not a file, not read" nil
     "~:d other~:p")
    (:summed "~:d summed" "Summed" "summed"))
  "What may become of a file \\[sha256-sum] sums in a list of files, as
MAKE-SUMS-REPORT takes it.")

(define-record (file-sums-job (:include tuatara.runtime:job)
                              (:constructor make-file-sums-job (buffer chosen paths top report))
                              (:copier nil))
  "The files CHOSEN, and those below the ones that are directories, being summed for
BUFFER, a list of files, a job (TUATARA.RUNTIME:JOB); PATHS are those of them in no
other, TOP a directory they are all in, REPORT what tells of them."
  (chosen '() :documentation "The files and directories FILE-SUMS-JOB was asked for.")
  (paths '() :documentation "Those of them that are in no other.")
  (listed nil :documentation "How many things FILE-SUMS-JOB met, once it has listed them all, or NIL.")
  (top "" :documentation "The directory the names in the report of FILE-SUMS-JOB go from.")
  (report nil :documentation "The SUMS-REPORT of FILE-SUMS-JOB.")
  (total 0 :documentation "How much FILE-SUMS-JOB has to do, as FILE-SUM-WEIGHT counts it.")
  (done (list 0) :documentation "A list whose car counts how much of that FILE-SUMS-JOB has done.")
  (single nil :documentation "The sum of the one file FILE-SUMS-JOB was asked for, or NIL."))

(defun summing-words (paths)
  "What summing the files and directories PATHS is called while it goes on."
  (if (rest paths)
      (format nil "Summing ~:d files or directories" (length paths))
      (format nil "Summing ~a" (abbreviated-path (first paths)))))

(tuatara.runtime:define-job-words file-sums-job
  :doing "Summing"
  :description (summing-words (file-sums-job-paths job))
  :verb "sum the files"
  :left-words "the rest was not summed")

(defmethod tuatara.runtime:job-percent ((job file-sums-job))
  "How much of the files of JOB is summed, from 0 to 99 while it runs."
  (tuatara.runtime:running-percent (car (file-sums-job-done job)) (file-sums-job-total job)))

(defmethod tuatara.runtime:job-reads-text-p ((job file-sums-job))
  "False: JOB reads files, never its buffer's text."
  nil)

;;; The files

(defun map-files-met (function path cancel)
  "Call FUNCTION with the path and the stamp of what is at PATH, and, when that is a
directory, of each thing below it, by name. What cannot be examined, and a
directory that is not read, is told with NIL for its stamp and why, in words; the
path of one not read ends in /. No link is followed, a directory put in the place of
the one met before is not read, and neither is one whose files the system makes up
\(as /proc). No access time changes where the system allows. CANCEL's car turning
true ends it. Complexity: O(n log n) in what the directories hold, in memory of the
entries of those on the way."
  (let ((expected nil))
    (labels ((made-up-p (directory)
               (eq :pseudo (tuatara.io:file-system-class (tuatara.io:path-file-system directory :follow nil))))
             (enter-p (directory stamp device)
               ;; asked only where another file system may begin
               (cond ((and (not (eql device (tuatara.io:stamp-dev stamp))) (made-up-p directory))
                      (funcall function (tuatara.io:slash-ended directory) nil
                               "the system makes up what is in it (as in /proc)")
                      nil)
                     (t (funcall function directory stamp)
                        (setf expected stamp))))
             (entries (directory)
               (multiple-value-bind (entries why)
                   (tuatara.io:directory-entries directory :stamps t :links nil :same-as expected)
                 (when why (funcall function directory nil why))
                 entries)))
      (multiple-value-bind (stamp why)
          (handler-case (tuatara.io:path-stamp path :follow nil)
            (tuatara.io:file-system-error (condition) (values nil (tuatara.runtime:failure-words condition :said t))))
        (cond ((null stamp) (funcall function path nil (or why "it is not there now")))
              ((not (eq :directory (tuatara.io:stamp-kind stamp))) (funcall function path stamp))
              ((enter-p path stamp nil)
               (tuatara.io:walk-directory
                (tuatara.io:slash-ended path)
                (lambda (directory below entry)
                  (declare (ignore below))
                  (when entry
                    (destructuring-bind (name kind size own found) entry
                      (declare (ignore size own))
                      (let ((path (concatenate 'string directory name)))
                        (cond ((null found) (funcall function path nil "it could not be examined") nil)
                              ((eq :directory kind) (enter-p path found (tuatara.io:stamp-dev stamp)))
                              (t (funcall function path found) nil))))))
                :list #'entries :cancel cancel)))))))

(defun file-sum-weight (size)
  "What a file of SIZE octets counts for in a job's progress: a small one takes the
time of some octets to open."
  (+ size 16384))

(defun regular-size (stamp)
  "The size in STAMP when it is a regular file's, or NIL."
  (and stamp (eq :regular (tuatara.io:stamp-kind stamp)) (tuatara.io:stamp-size stamp)))

(defun list-files-met (job lists)
  "List in LISTS (WITH-SCRATCH-LISTS), as :MET, all there is to tell of in the files
JOB was asked for, on its thread, each with its path, its stamp and why there is
none: each one chosen, or what is below it. One in a directory also chosen that was
not met there, gone or its directory unread, is looked at by itself."
  (let ((inside (make-hash-table :test 'equal)) (listed 0) (paths (file-sums-job-paths job)))
    (labels ((bare (path) (string-right-trim "/" path))
             (each-met (path)
               (map-files-met (lambda (path stamp &optional why)
                                (tuatara.runtime:job-check-stop)
                                (when (plusp (hash-table-count inside))
                                  (remhash (bare path) inside))
                                (unless (and stamp (eq :directory (tuatara.io:stamp-kind stamp)))
                                  (scratch-list-add lists :met path stamp why)
                                  (incf listed)
                                  (when (regular-size stamp)
                                    (incf (file-sums-job-total job) (file-sum-weight (regular-size stamp))))))
                              path (file-sums-job-cancel job))
               (tuatara.runtime:job-check-stop)))
      (dolist (path (file-sums-job-chosen job)) (setf (gethash (bare path) inside) path))
      (mapc #'each-met paths)
      (dolist (path (file-sums-job-chosen job))
        (when (gethash (bare path) inside) (each-met path)))
      (setf (file-sums-job-listed job) listed))))

(defun sum-listed-files (job lists)
  "Sum the files listed in LISTS (LIST-FILES-MET) on the thread of JOB, and tell its
report of each thing there."
  (let ((buffer (file-piece *hash-piece*)) (done (file-sums-job-done job)) (paths (file-sums-job-paths job))
        (report (file-sums-job-report job)))
    (flet ((sum (path stamp name)
             (let ((after (+ (car done) (file-sum-weight (regular-size stamp)))))
               (handler-case (file-sum path :sha256 :cancel (file-sums-job-cancel job) :done done :buffer buffer
                                                    :same-as stamp)
                 ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
                   (tell-sums-report report :failed name
                                     :before "none kept" :after "none made"
                                     :notes (list (tuatara.runtime:failure-words condition :said t))))
                 (:no-error (sum octets made)
                   (declare (ignore octets))
                   (tell-sums-report report :summed name :before "none kept" :after made)
                   ;; a file below a directory is not the one asked for
                   (when (and (null (rest paths)) (string= path (first paths)))
                     (setf (file-sums-job-single job) sum))))
               (setf (car done) after))))
      (map-scratch-list
       (lambda (path stamp why)
         (let ((name (subseq path (length (file-sums-job-top job)))))
           (cond (why (tell-sums-report report (if (uiop:string-suffix-p path "/") :unread :failed) name
                                        :notes (list why)))
                 ((regular-size stamp) (sum path stamp name))
                 ((eq :symlink (tuatara.io:stamp-kind stamp)) (tell-sums-report report :link name))
                 (t (tell-sums-report report :other name
                                      :notes (list (tuatara.io:kind-words (tuatara.io:stamp-kind stamp))))))))
       lists :met))))

(defun sum-each-file (job)
  "List what JOB was asked for and sum it, on its thread, telling its report of each
thing met."
  (with-scratch-lists (lists)
    (list-files-met job lists)
    (sum-listed-files job lists)))

(defun work-out-file-sums (job)
  "Sum the files of JOB on its thread and finish its report there, however the
summing ended."
  (flet ((finish (ending)
           (finish-sums-report (file-sums-job-report job)
                               :ending ending :expected (file-sums-job-listed job)
                               :facts (list (format nil "Directory: ~a" (file-sums-job-top job))))))
    (handler-bind ((serious-condition
                     (lambda (condition)
                       ;; no memory left: none for a report either
                       (unless (typep condition 'storage-condition)
                         (finish (if (car (file-sums-job-cancel job))
                                     "Stopped: the rest was not summed"
                                     (tuatara.runtime:failure-words condition :said t)))))))
      (sum-each-file job))
    (finish nil)))

(defmethod tuatara.runtime:job-take-in ((job file-sums-job))
  "Show the report of JOB and say it in one line, for a single file its sum, put on
the kill ring; only say why when there is no report."
  (let ((report (file-sums-job-report job)) (single (file-sums-job-single job)))
    (cond ((sums-report-text report)
           (when (and single (not (asked-for-elsewhere-p))) (kill-text single :append nil))
           (show-sums-report report (and single (format nil "SHA-256 ~a (copied)" single))))
          (t (message "~a" (tuatara.runtime:job-ending-words job))))))

(defun file-sums-job-for (buffer paths)
  "The job, not started, that sums PATHS, the files and directories chosen in BUFFER,
a list of files or NIL, with its report begun. A path given twice, or in a
directory also given, is summed once."
  (let* ((chosen (sort (copy-list paths) #'string<)) (paths (paths-outermost chosen))
         (top (paths-common-directory paths))
         (title (if (rest paths)
                    (format nil "Files summed: ~:d in ~a" (length paths) (abbreviated-path top))
                    (format nil "Files summed: ~a"
                            (tuatara.io:native-file-name (string-right-trim "/" (first paths)))))))
    (make-file-sums-job buffer chosen paths top (make-sums-report title *file-sum-outcomes*))))

(defun sum-files (buffer paths)
  "Start the sums \\[sha256-sum] makes of PATHS, the files and directories chosen in
BUFFER, a list of files."
  (let ((job (file-sums-job-for buffer paths)))
    (tuatara.runtime:start-job-thread job (tuatara.runtime:carry-settings *hash-carried-settings* #'work-out-file-sums)
                                      :name "tuatara file sums")
    (take-in-soon job *hash-wait* (summing-words paths))))
