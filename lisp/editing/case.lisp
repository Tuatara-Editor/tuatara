;;;; lisp/editing/case.lisp --- Changing case: M-u M-l M-c for words, C-x C-u C-x C-l for the region.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defun capitalised (text)
  "TEXT with each word's first letter in upper case and the rest in lower: an
apostrophe between two letters is part of the word (don't, it’s, o'clock)."
  (let ((result (copy-seq text)) (in-word nil))
    (dotimes (i (length result) result)
      (let ((c (char result i)))
        (cond ((word-goes-on-p c in-word)
               (setf (char result i) (if in-word (char-downcase c) (char-upcase c))
                     in-word t))
              ((and in-word (apostrophe-p c) (< (1+ i) (length result)) (word-char-p (char result (1+ i)))))
              (t (setf in-word nil)))))))

(defun case-changed (text how)
  "TEXT in HOW's case: :UP, :DOWN, or :CAPITAL."
  (ecase how (:up (string-upcase text)) (:down (string-downcase text)) (:capital (capitalised text))))

(defun change-case (buffer start end how)
  "Put BUFFER's text from START below END in HOW's case (see CASE-CHANGED), one
change; point and the mark stay by the characters they were at. Returns where
the text changed ends now: a letter's other case may take more or fewer
octets."
  (let* ((text (tuatara.buffer:buffer-string buffer :start start :end end))
         (new (case-changed text how)))
    (if (string= text new)
        end
        (flet ((offset (position)
                 (and position
                      (<= start position end)
                      (length (tuatara.buffer:buffer-string buffer :start start :end position))))
               (at (offset)
                 (+ start (tuatara.text:string-octet-length new :end (min offset (length new))))))
          (let ((point (offset (tuatara.buffer:buffer-point buffer)))
                (mark (offset (tuatara.buffer:buffer-mark buffer))))
            (tuatara.buffer:buffer-replace buffer start end new)
            (when point (setf (tuatara.buffer:buffer-point buffer) (at point)))
            (when mark (setf (tuatara.buffer:buffer-mark buffer) (at mark)))
            (+ start (tuatara.text:string-octet-length new)))))))

(defun word-case (how)
  "Change the case of the count's words after point and move over them; with
a negative count, of the words before point, point staying."
  (let* ((b (current-buffer)) (n (prefix)) (p (point)))
    (if (minusp n)
        (change-case b (words-backward b p (- n)) p how)
        (goto (change-case b p (words-forward b p n) how)))))

(defun case-report (how)
  "A job's REPORT for changing the case of a region to HOW's."
  (let ((done (ecase how (:up "in upper case") (:down "in lower case") (:capital "capitalised"))))
    (lambda (job status changes seconds kept)
      (declare (ignore job))
      (case status
        (:done (format nil "Put the region ~a ~a" done
                       (job-done-words seconds kept (format nil "~:d line~:p changed" changes))))
        (:none "Nothing in the region to change the case of")))))

(defun ascii-case (octets start end how)
  "The ASCII text of OCTETS from START below END in HOW's case, as CASE-CHANGED
puts it, as new octets; NIL when that changes nothing."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum start end) (optimize speed))
  (let ((new (make-array (- end start) :element-type '(unsigned-byte 8)))
        (changed nil))
    (macrolet ((each ((b) form)
                 `(loop for p of-type fixnum from start below end
                        for i of-type fixnum from 0
                        do (let* ((,b (aref octets p)) (c ,form))
                             (declare (type (unsigned-byte 8) ,b c))
                             (setf (aref new i) c)
                             (unless (= ,b c) (setf changed t))))))
      (ecase how
        (:up (each (b) (if (<= 97 b 122) (- b 32) b)))
        (:down (each (b) (if (<= 65 b 90) (+ b 32) b)))
        (:capital
         (let ((in-word nil))
           (each (b) (let ((word (or (word-char-p (code-char b))
                                     ;; an apostrophe between letters goes on with the word
                                     (and in-word (= b 39) (< (1+ p) end)
                                          (word-char-p (code-char (aref octets (1+ p))))))))
                       (prog1 (cond ((not word) b)
                                    (in-word (if (<= 65 b 90) (+ b 32) b))
                                    (t (if (<= 97 b 122) (- b 32) b)))
                         (setf in-word word))))))))
    (and changed new)))

(defun case-line (how from to)
  "A function changing each line for START-LINE-JOB: the text of the line from
FROM below TO put in HOW's case, as CASE-CHANGED puts it; a line of ASCII
changed octet by octet, another read as text."
  (lambda (function line)
    (let ((a (max (line-slice-start line) from)) (z (min (line-slice-end line) to)))
      (declare (type fixnum a z))
      (when (< a z)
        (multiple-value-bind (octets start end) (slice-octets line a z)
          (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum start end))
          (let ((new (if (loop for p of-type fixnum from start below end always (< (aref octets p) 128))
                         (ascii-case octets start end how)
                         (let* ((text (tuatara.text:octets-string octets :start start :end end))
                                (changed (case-changed text how)))
                           (and (string/= text changed) (tuatara.text:string-octets changed))))))
            (when new (funcall function a z new))))))))

(defun region-case (how command)
  "Change the case of the selected text, or say that COMMAND, the command's
name, was not run, nothing being selected (SELECTED-REGION-OR-SAY), point
staying by its character. A selection of more than *REWRITE-THRESHOLD*
octets is changed a line at a time where that fits (CHANGE-LINES-FITTING)."
  (let ((b (current-buffer)))
    (multiple-value-bind (start end) (selected-region-or-say b command :change t)
      (cond ((null start) nil)
            ((large-for-here-p start end)
             (setf (tuatara.buffer:buffer-mark-active-p b) nil)
             (change-lines-fitting b start end
                                   (lambda (rope from to) (declare (ignore rope)) (case-line how from to))
                                   :doing "Changing case" :what "Changing the case of the region"
                                   :verb "change the case" :leaves "the case is as it was"
                                   :report (case-report how)
                                   :announce "Changing the case of the region"))
            (t (change-case b start end how))))))

(define-command upcase-word ()
  "Put the next word, or the count's, in upper case and move over it; with a
negative count, the words before point, point staying."
  (word-case :up))

(define-command downcase-word ()
  "Put the next word, or the count's, in lower case and move over it; with a
negative count, the words before point, point staying."
  (word-case :down))

(define-command capitalize-word ()
  "Capitalise the next word, or the count's: its first letter in upper case
and the rest in lower. Moves over it; with a negative count, the words before
point, point staying."
  (word-case :capital))

(define-command upcase-region ()
  "Put the region in upper case."
  (region-case :up 'upcase-region))

(define-command downcase-region ()
  "Put the region in lower case."
  (region-case :down 'downcase-region))

(define-command capitalize-region ()
  "Capitalise each word of the region."
  (region-case :capital 'capitalize-region))

(define-command upcase-dwim ()
  "Put the region in upper case, or with none the next word, as upcase-word
does."
  (if (tuatara.buffer:buffer-mark-active-p (current-buffer)) (region-case :up 'upcase-dwim) (word-case :up)))

(define-command downcase-dwim ()
  "Put the region in lower case, or with none the next word, as downcase-word
does."
  (if (tuatara.buffer:buffer-mark-active-p (current-buffer)) (region-case :down 'downcase-dwim) (word-case :down)))

(define-command capitalize-dwim ()
  "Capitalise the region, or with none the next word, as capitalize-word does."
  (if (tuatara.buffer:buffer-mark-active-p (current-buffer))
      (region-case :capital 'capitalize-dwim)
      (word-case :capital)))
