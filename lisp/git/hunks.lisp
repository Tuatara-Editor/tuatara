;;;; lisp/git/hunks.lisp --- The arithmetic of hunks: where they lie, and patches of some of their lines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A hunk is as GIT-PARSE-DIFF gives it: its @@ line, then its lines. The
;;;; functions here read where a hunk lies in the text before and after it,
;;;; which of its lines change a given line, and make a patch of the changes
;;;; of some of its lines alone, to apply, stage, unstage or reverse. They take
;;;; text and give text, and know nothing of the editor.

(in-package #:tuatara.git)

(defun git-hunk-p (hunk)
  "True when HUNK, one of the lists of lines GIT-PARSE-DIFF gives, is a hunk,
not the header between the two parts of a file that changed its type."
  (uiop:string-prefix-p "@@" (first hunk)))

(defun git-hunk-range (hunk)
  "Where HUNK starts in the text before it and how many lines it has there,
then the same in the text after it, as four values, read from its @@ line."
  (multiple-value-bind (whole parts)
      (cl-ppcre:scan-to-strings "^@@ -(\\d+)(?:,(\\d+))? \\+(\\d+)(?:,(\\d+))? @@" (first hunk))
    (if whole
        (flet ((number (i) (if (aref parts i) (parse-integer (aref parts i)) 1)))
          (values (number 0) (number 1) (number 2) (number 3)))
        (values 0 0 0 0))))

(defun git-hunk-line (hunk index)
  "The line (1 the first) of the text after HUNK that its line INDEX (0 its
@@ line) is at, or comes before for a line taken away."
  (let ((line (max 1 (nth-value 2 (git-hunk-range hunk)))))
    (loop for l in (rest hunk)
          for i from 1 below index
          unless (uiop:string-prefix-p "-" l) do (unless (uiop:string-prefix-p "\\" l) (incf line)))
    line))

(defun git-hunk-covers-p (hunk line)
  "True when HUNK changes LINE (1 the first) of the text after it: puts it
there, or only takes lines away, just before it or just after it; the lines
round its changes, which it shows as they are, it does not cover."
  (let ((at (max 1 (nth-value 2 (git-hunk-range hunk))))
        (taken nil))
    (dolist (l (rest hunk) (and taken (<= (1- at) line at)))
      (cond ((uiop:string-prefix-p "+" l) (when (= at line) (return t)) (setf taken nil) (incf at))
            ((uiop:string-prefix-p "-" l) (setf taken t))
            ((uiop:string-prefix-p "\\" l))
            (t (when (and taken (<= (1- at) line at)) (return t))
               (setf taken nil)
               (incf at))))))

(defun git-line-before-hunks (hunks line)
  "LINE (1 the first) of the text after HUNKS, the hunks of one file's diff
in order, as the line of the text before them it stands for: moved by the
lines each hunk wholly before it adds or takes away; a line a hunk shows as
it was, that line; a line it adds, the line before which it is added."
  (let ((moved 0))
    (dolist (hunk hunks (- line moved))
      (multiple-value-bind (old-start old-count new-start new-count) (git-hunk-range hunk)
        ;; a side of no lines is numbered by the line before it
        (let ((old (if (zerop old-count) (1+ old-start) old-start))
              (new (if (zerop new-count) (1+ new-start) new-start)))
          (cond ((< line new) (return (- line moved)))
                ((< line (+ new new-count))
                 (dolist (l (rest hunk) (return-from git-line-before-hunks old))
                   (cond ((uiop:string-prefix-p "\\" l))
                         ((uiop:string-prefix-p "-" l) (incf old))
                         ((= new line) (return-from git-line-before-hunks old))
                         ((uiop:string-prefix-p "+" l) (incf new))
                         (t (incf old) (incf new)))))
                (t (incf moved (- new-count old-count)))))))))

(defun git-hunk-patch (hunk &key lines reverse)
  "HUNK, as GIT-PARSE-DIFF gives one, as a hunk of a patch making the changes
of LINES alone, the numbers of its lines to make (1 the first after its @@
line); all of them when LINES is NIL. A change not made stays as it is: a
line taken away is kept, as a line both texts have, and a line added left
out; with REVERSE, for a patch applied backwards, the other way round. A
\\ line (no newline at the end) goes with the line before it; a line kept so
with no newline at the end, a change chosen after it, is given its newline as
a change of its own, and a line put back by REVERSE before one left in place
has its newline too. NIL when none of LINES is a change."
  (if (null lines)
      hunk
      (let* ((body '()) (kept nil) (old 0) (new 0) (changes 0)
             (wanted (sort (copy-list lines) #'<))
             (last-chosen (reduce #'max lines))
             ;; the last line added that REVERSE leaves in place
             (last-left (and reverse
                             (loop with chosen = wanted
                                   for l in (rest hunk)
                                   for i from 1
                                   do (loop while (and chosen (< (first chosen) i)) do (pop chosen))
                                   when (and (uiop:string-prefix-p "+" l) (not (eql (first chosen) i))) maximize i))))
        (loop for (l next) on (rest hunk)
              for i from 1
              for kind = (if (plusp (length l)) (char l 0) #\Space)
              do (loop while (and wanted (< (first wanted) i)) do (pop wanted))
                 (cond ((char= kind #\\) (when kept (push l body)))
                       ((char= kind #\Space) (push l body) (incf old) (incf new) (setf kept t))
                       ((eql (first wanted) i) (push l body)
                        (incf changes)
                        (if (char= kind #\+) (incf new) (incf old))
                        (setf kept (not (and last-left (char= kind #\-) (< i last-left)))))
                       ((char= kind (if reverse #\+ #\-))
                        (if (and (uiop:string-prefix-p "\\" next) (< i last-chosen))
                            ;; the line, last of its text, and the same line ended by a newline
                            (progn
                              (if reverse
                                  (progn (push (concatenate 'string "-" (subseq l 1)) body) (push l body) (setf kept t))
                                  (progn (push l body)
                                         (push next body)
                                         (push (concatenate 'string "+" (subseq l 1)) body)
                                         (setf kept nil)))
                              (incf old) (incf new) (incf changes))
                            (progn (push (concatenate 'string " " (subseq l 1)) body)
                                   (incf old)
                                   (incf new)
                                   (setf kept t))))
                       (t (setf kept nil))))
        (when (plusp changes)
          (multiple-value-bind (old-start old-count new-start) (git-hunk-range hunk)
            (declare (ignore old-count))
            ;; a side that had no lines began at 0: one with lines begins at 1
            (flet ((start (start count) (if (plusp count) (max 1 start) start)))
              (cons (format nil "@@ -~d,~d +~d,~d @@" (start old-start old) old (start new-start new) new)
                    (nreverse body))))))))

(defun git-hunk-placed (hunk moved reverse)
  "HUNK with its @@ line saying where it lies when the hunks applied before
it add MOVED lines (fewer than 0 when they take lines away): where it starts
in the text it is applied to stays, and where it starts in the text that
makes is reckoned from that. With REVERSE it is applied to the text after it."
  (multiple-value-bind (old-start old-count new-start new-count) (git-hunk-range hunk)
    ;; a side of no lines is numbered by the line before it
    (flet ((first-line (start count) (if (zerop count) (1+ start) start))
           (start (line count) (if (zerop count) (1- line) line)))
      (let ((old (if reverse (- (first-line new-start new-count) moved) (first-line old-start old-count)))
            (new (if reverse (first-line new-start new-count) (+ (first-line old-start old-count) moved))))
        (cons (format nil "@@ -~d,~d +~d,~d @@" (start old old-count) old-count (start new new-count) new-count)
              (rest hunk))))))

(defun git-hunks-placed (hunks reverse)
  "HUNKS, some of one file's in order, each as it lies when these alone are
applied, backwards with REVERSE. Git looks for a hunk's place first where its
@@ line says, so one that counted the lines of hunks left out would go into
another part of the file that reads the same."
  (let ((moved 0))
    (loop for hunk in hunks
          collect (git-hunk-placed hunk moved reverse)
          do (multiple-value-bind (old-start old-count new-start new-count) (git-hunk-range hunk)
               (declare (ignore old-start new-start))
               (incf moved (- new-count old-count))))))

(defun git-patch-header (header hunks reverse)
  "HEADER of a file's patch as it is for HUNKS alone, applied backwards when
REVERSE. That of a new file or a deleted one is kept when HUNKS leave no lines
on the side the file is not there. Any other is the header of a change of the
text alone: a new name or mode the file was given too is no part of a hunk,
and the file is called what it is called where the patch is applied."
  (flet ((lines-left-p (count)
           (some (lambda (hunk) (plusp (nth-value count (git-hunk-range hunk)))) hunks)))
    (let* ((lines (uiop:split-string header :separator '(#\Newline)))
           (from (find-if (lambda (line) (uiop:string-prefix-p "--- " line)) lines))
           (to (find-if (lambda (line) (uiop:string-prefix-p "+++ " line)) lines))
           (new (equal from "--- /dev/null"))
           (deleted (equal to "+++ /dev/null")))
      (if (or (null from) (null to)
              (and new (not (lines-left-p 1)))
              (and deleted (not (lines-left-p 3))))
          header
          (let* ((name (subseq (if (or new (and reverse (not deleted))) to from) 4))
                 (old (git-side-name name #\a))
                 (new (git-side-name name #\b)))
            ;; the tab git ends a name holding a space with belongs to the --- and +++ lines alone
            (flet ((bare (name) (string-right-trim '(#\Tab) name)))
              (format nil "diff --git ~a ~a~%--- ~a~%+++ ~a~%" (bare old) (bare new) old new)))))))

(defun git-side-name (name side)
  "NAME, a file's in a patch (a/x.txt, or quoted \"a/x.txt\"), as it is on SIDE, #\\a or #\\b."
  (let ((name (copy-seq name)))
    (setf (char name (if (char= (char name 0) #\") 1 0)) side)
    name))

(defun git-patch (header hunks &key reverse)
  "A patch of one file: HEADER, as GIT-PARSE-DIFF gives it, and HUNKS, some of
its hunks or of their lines, in order; to be applied backwards when REVERSE.
The hunks are numbered (GIT-HUNKS-PLACED) and the header made
\(GIT-PATCH-HEADER) for these hunks alone."
  (format nil "~a~{~{~a~%~}~}" (git-patch-header header hunks reverse) (git-hunks-placed hunks reverse)))

(defun git-apply-arguments (how)
  "The arguments of git apply applying a patch on its standard input HOW: to
:STAGE it, :UNSTAGE it, reverse it in the files (:REVERSE), or in what is
staged and the files both (:REVERSE-STAGED)."
  (append (list "apply" "--whitespace=nowarn")
          (ecase how
            (:stage (list "--cached"))
            (:unstage (list "--cached" "--reverse"))
            (:reverse (list "--reverse"))
            (:reverse-staged (list "--reverse" "--index")))))
