;;;; lisp/files/sums-report.lisp --- The report of files summed or verified, made to be filed and read by itself.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Work that sums many files tells what became of each (TELL-SUMS-REPORT) and
;;;; ends the report (FINISH-SUMS-REPORT): who summed what, when and with what,
;;;; the result in a line, then every file with its size, its times and its sums
;;;; before and after, under a heading for each outcome, the gravest first. As
;;;; the gravest is known only at the end, the files of each outcome are written
;;;; meanwhile to a scratch file with no name (a SPOOL), a piece at a time, so
;;;; that a million of them take no more memory than ten. The report is then put
;;;; together, in a new read-only file or for its buffer alone, which
;;;; SHOW-SUMS-REPORT shows where it covers no list and no preview.

(in-package #:tuatara.defaults)

(define-record (report-group (:constructor make-report-group (outcome)) (:copier nil))
  "The files of one outcome of a SUMS-REPORT."
  (outcome '() :documentation "The outcome of REPORT-GROUP, as MAKE-SUMS-REPORT takes it.")
  (count 0 :documentation "How many files had the outcome of REPORT-GROUP.")
  (told (make-spool) :documentation "The SPOOL of what is told of those.")
  (untold 0 :documentation "How many files REPORT-GROUP only counts, for want of room on the disk."))

(define-record (sums-report (:constructor %make-sums-report (title groups)) (:copier nil))
  "A report of files summed or verified (MAKE-SUMS-REPORT)."
  (title "" :documentation "What SUMS-REPORT is headed.")
  (groups '() :documentation "The REPORT-GROUP of each outcome of SUMS-REPORT, the gravest first.")
  (began (get-universal-time) :documentation "When SUMS-REPORT was begun, a universal time.")
  (clock (get-internal-real-time)
         :documentation "The same by the clock that is never set.")
  (set-back nil :documentation "True when the clock was set back between the beginning and the end of SUMS-REPORT.")
  (ended nil :documentation "When SUMS-REPORT was finished, a universal time, or NIL.")
  (ending nil :documentation "Why the work SUMS-REPORT tells of did not end done, in words, or NIL.")
  (facts '() :documentation "The lines at the head of SUMS-REPORT that say what was worked on.")
  (makers '() :documentation "What made the sums SUMS-REPORT was told of, in words, the first first.")
  (exact nil :documentation "True when SUMS-REPORT gives a name exactly too (EXACT-WORDS).")
  (path nil :documentation "The file SUMS-REPORT was filed as, once it is, or NIL.")
  (sha256 nil :documentation "The SHA-256 of that file, in hex, made as it was written, or NIL.")
  (trouble nil :documentation "Why SUMS-REPORT could not be filed, in words, or NIL.")
  (text nil :documentation "The whole of SUMS-REPORT, a rope, once it is finished.")
  (mapping nil :documentation "The mapping of the file that rope reads, or NIL."))

(defparameter *report-in-memory* (* 4 1024 1024)
  "The octets up to which a report that is not filed is put together in memory, not
in a scratch file.")

(defun make-sums-report (title outcomes)
  "A report, begun now, of files summed or verified, headed TITLE. OUTCOMES are what
may become of a file, the gravest first, each (KEY COUNTED HEADING FOUND HINT
COUNTED-APART): its keyword; the words counting such files, for FORMAT (\"~:d
CHANGED\"); the heading over them; what is said at each of them (\"CHANGED\"), or
NIL; a line under the heading that says what to do, or NIL; and for what is no
file (a link, a directory) the words the last line of the report counts it by,
apart from the files (\"~:d link~:p\"), or NIL.

Tell the report of each file with TELL-SUMS-REPORT, end it with
FINISH-SUMS-REPORT, both on the thread of the work, and show it on the editor's
thread with SHOW-SUMS-REPORT."
  (%make-sums-report title (mapcar #'make-report-group outcomes)))

(defun report-line-words (text)
  "TEXT, words that may hold a file's name, as a report has them: on one line, no
character hidden (ESCAPE-CONTROLS), and in UTF-8."
  (escape-controls (escape-controls text nil :raw-bytes)))

(defun odd-blank-p (char)
  "True when CHAR is a blank that looks like a space and is none."
  (and (char/= char #\Space) (sb-unicode:whitespace-p char)))

(defparameter *scripts-mixed-in-a-word* '(:common :inherited :unknown :han :hiragana :katakana :hangul :bopomofo)
  "The scripts whose characters stand in one word with those of another as a matter of
course: signs and accents, and the scripts of Chinese, Japanese and Korean.")

(defun mixed-script-places (text)
  "Where TEXT has a letter that may pass for a Latin one: the places, in order, of the
letters that are not Latin in each word with letters of more than one script (a
Cyrillic а in kеа). Words are parted by whatever is no letter. A word wholly in
another script has none, even one that looks Latin.
Complexity: O(n log s), s being the ranges of Unicode's table of scripts."
  (let ((places '()) (word '()) (first nil) (mixed nil))
    (flet ((end-word ()
             (when mixed (setf places (append word places)))
             (setf word '() first nil mixed nil)))
      (loop for char across text
            for i from 0
            do (cond ((alpha-char-p char)
                      (let ((script (sb-unicode:script char)))
                        (unless (member script *scripts-mixed-in-a-word*)
                          (unless first (setf first script))
                          (unless (eq script first) (setf mixed t))
                          (unless (eq script :latin) (push i word)))))
                     ((not (tuatara.runtime:mark-code-p (char-code char))) (end-word))))
      (end-word))
    (nreverse places)))

(defun exact-words (text)
  "TEXT in double quotes with every octet told, or NIL when REPORT-LINE-WORDS gives
it as it is. That needs telling when a character is written as another would be (^J), and
when what is there does not show: blanks at either end, a blank that is no space,
an accent apart from its letter, letters of different scripts in one word
(MIXED-SCRIPT-PLACES). A backslash is \\\\, a line end \\n and a carriage
return \\r, as the program sha256sum writes them in a name; the octets of any other
such character are \\xNN. So two texts that differ are never given by the same
characters; two that differ only in letters drawn alike, a word being all Latin in one
and all Cyrillic in the other, still look the same."
  (let* ((ascii (every (lambda (char) (< (char-code char) 128)) text))
         (apart (not (or ascii (string= text (sb-unicode:normalize-string text :nfc)))))
         (mixed (if ascii '() (mixed-script-places text)))
         (end (length text)))
    (when (or apart mixed
              (string/= text (report-line-words text))
              (and (plusp end) (or (char= #\Space (char text 0)) (char= #\Space (char text (1- end)))))
              (find-if #'odd-blank-p text))
      (with-output-to-string (out)
        (write-char #\" out)
        (loop for char across text
              for i from 0
              do (cond ((char= char #\\) (write-string "\\\\" out))
                       ((char= char #\Newline) (write-string "\\n" out))
                       ((char= char #\Return) (write-string "\\r" out))
                       ((or (and (eql i (first mixed)) (pop mixed))
                            (tuatara.text:control-code-p (char-code char)) (<= #xDC80 (char-code char) #xDCFF)
                            (tuatara.display:hiding-at-p text i) (odd-blank-p char)
                            (and apart (tuatara.runtime:mark-code-p (char-code char))))
                        (format out "~(~{\\x~2,'0x~}~)" (coerce (tuatara.text:string-octets (string char)) 'list)))
                       (t (write-char char out))))
        (write-char #\" out)))))

(defun named-line (report label text)
  "The line of REPORT begun by LABEL that has TEXT, which may name a file, and after
it, where that does not tell TEXT exactly, a line that does (EXACT-WORDS)."
  (let ((exact (exact-words text)))
    (when exact (setf (sums-report-exact report) t))
    (format nil "~a~a~%~@[  Exactly:      ~a~%~]" label (report-line-words text) exact)))

(defun time-and-zone (time)
  "TIME, a universal time, as a report has it."
  (format-time "%F %T %z" time))

(defun sum-line (label digest sum time)
  "The line of a report, begun by LABEL, that tells of SUM by DIGEST, made at TIME."
  (format nil "  ~14a~a  (~a~@[, ~a~])~%" label sum (digest-facts digest) (and time (time-and-zone time))))

(defun file-state-lines (sums)
  "The lines of a report that tell the size and the time of change of the file that
SUMS, each a MADE-SUM, are of; when it changed between them, those of each."
  (flet ((changed (sum)
           (time-and-zone (stamp-modified-time (made-sum-stamp sum)))))
    (let ((first (first sums)))
      (format nil "~@[  Size:         ~:d octet~:p~%~]~@[  Last changed: ~a~%~]~
                   ~:{  Note:         changed before its ~a was made: ~:d octet~:p, last changed ~a~%~}"
              (and first (made-sum-octets first)) (and first (changed first))
              (loop for sum in (rest sums)
                    unless (tuatara.io:same-content-p (made-sum-stamp first) (made-sum-stamp sum))
                      collect (list (digest-facts (made-sum-digest sum)) (made-sum-octets sum) (changed sum)))))))

(defun outcome-group (report outcome)
  "The REPORT-GROUP of REPORT for OUTCOME, the key of one of its outcomes. Refused,
naming those there are, when it is none of them."
  (let ((groups (sums-report-groups report)))
    (flet ((key (group) (first (report-group-outcome group))))
      (or (find outcome groups :key #'key)
          (refuse "the report ~a has no outcome ~s: it takes ~{~s~^, ~}"
                  (report-line-words (sums-report-title report)) outcome (mapcar #'key groups))))))

(defun tell-sums-report (report outcome name &key before after notes)
  "Tell REPORT of one file, or of another thing met, called NAME: what became of it,
OUTCOME, the key of one of the report's outcomes; the sums kept of it BEFORE, a list
of (DIGEST SUM TIME), DIGEST as FILE-SUM takes it and TIME a universal time or NIL;
those made of it now, AFTER, what FILE-SUM gave as its third value, or a list of
several; either may be words instead, saying why there is none (\"none kept\"), or
NIL to say nothing; and NOTES, lines about it. The size of the file and when it
was last changed are told as they were when it was summed: they come with AFTER,
and nothing else gives them.

OUTCOME that is none of the report's is refused. Whatever a name or a note holds, it
stays on its own line, and two names that differ are never written by the same
characters (they may look the same: a word all in Cyrillic letters and one in Latin
letters drawn like them). Memory does not grow with the files told of: they
are written to a scratch file as they come, and when the disk has no room for them
they are counted, which the report says."
  (let* ((group (outcome-group report outcome))
         (told (report-group-told group))
         (made (if (stringp after) '() (alexandria:ensure-list after)))
         (text (format nil "~%~a~a~{~a~}~{~a~}~@[  Result:       ~a~%~]~{~a~}"
                       (named-line report "Name: " (if (string= name "") "." name))
                       (file-state-lines made)
                       (if (stringp before)
                           (list (format nil "  Before:       ~a~%" (report-line-words before)))
                           (loop for (digest sum time) in before collect (sum-line "Before:" digest sum time)))
                       (if (stringp after)
                           (list (format nil "  After:        ~a~%" (report-line-words after)))
                           (loop for sum in made
                                 collect (sum-line "After:" (made-sum-digest sum) (made-sum-sum sum)
                                                   (made-sum-made sum))))
                       (fourth (report-group-outcome group))
                       (mapcar (lambda (note) (named-line report "  Note:         " note)) notes))))
    (dolist (sum made)
      (unless (member (made-sum-maker sum) (sums-report-makers report) :test #'string=)
        (setf (sums-report-makers report) (append (sums-report-makers report) (list (made-sum-maker sum))))))
    (incf (report-group-count group))
    (if (plusp (report-group-untold group))
        (incf (report-group-untold group))
        (handler-case (spool-add told (tuatara.text:string-octets text))
          ((or tuatara.io:file-system-error tuatara.runtime:refusal) ()
            (setf (report-group-untold group) (length (spool-held told)))
            (spool-let-go told))))))

(defun sums-report-count (report outcome)
  "How many files REPORT was told of with OUTCOME, the key of one of its outcomes; any
other is refused."
  (report-group-count (outcome-group report outcome)))

(defun sums-report-words (report)
  "What REPORT found, in one line: how many files had each outcome, the gravest
first. When it was told of none, that there was no file, or, when REPORT is not
finished or the work did not end done, that none was looked at."
  (format nil "~:[~:[no file found~;no file was looked at~]~;~:*~{~a~^, ~}~]"
          (loop for group in (sums-report-groups report)
                when (plusp (report-group-count group))
                  collect (format nil (second (report-group-outcome group)) (report-group-count group)))
          (or (null (sums-report-ended report)) (sums-report-ending report))))

(defun report-head (report)
  "The head of REPORT, as text: what was done, by whom, when and with what, what was
found, and what the times and sums in it are."
  (let ((title (named-line report "" (sums-report-title report)))
        (facts (mapcar (lambda (fact) (named-line report "" fact)) (sums-report-facts report)))
        (ending (sums-report-ending report)) (trouble (sums-report-trouble report)))
    (format nil "~a~%~
                 Result:    ~:[~;NOT FINISHED, ~]~a~%~
                 Begun:     ~a~%Ended:     ~a~%~
                 By:        ~a, on the machine ~a~%~
                 Made with: ~a~@[, the sums by ~{~a~^ and ~}~]~%~
                 ~{~a~}~@[~%NOT FINISHED. ~a~%~]~@[~%NOT FILED: ~a~%~]~
                 ~:[~;~%THE CLOCK WAS SET BACK while the work went on: the times here do not follow one another.~%~]~%~
                 Each sum under After was made from the file on the disk, at the time beside it.~%~
                 The size and the time of change of a file summed are its own as it was summed,~%~
                 looked at before and after it was read: one that changed meanwhile is told as~%~
                 not summed. The time a file was last changed, and the time beside a sum under~%~
                 Before, are what the file system or the list says, and nothing here shows that~%~
                 they are right. The program sha256sum makes the same SHA-256 sums.~%~
                 Directories were listed, and files looked for by name, one after another: a~%~
                 file that came after that is not in this report, or is told as not found.~%~
                 ~:[~;~%A line that begins with Exactly gives in quotes a name that does not show as it~%~
                 is, or that has letters of different scripts in one word: \\\\ is a backslash,~%~
                 \\n a line end, \\r a carriage return, and \\x and two digits the octet of that~%~
                 number in hexadecimal.~%~]"
            title ending (sums-report-words report)
            (time-and-zone (sums-report-began report)) (time-and-zone (sums-report-ended report))
            (report-line-words (or (tuatara.io::system-owner-name :user (sb-posix:geteuid))
                              (format nil "the user numbered ~d" (sb-posix:geteuid))))
            (report-line-words (machine-instance)) (tuatara:version-line) (sums-report-makers report) facts
            (and ending (report-line-words ending)) (and trouble (report-line-words trouble))
            (sums-report-set-back report) (sums-report-exact report))))

(defun sums-report-told (report)
  "How many files and other things REPORT was told of."
  (reduce #'+ (sums-report-groups report) :key #'report-group-count))

(defun report-foot (report)
  "The last line of REPORT, as text, by which one cut short is told: how many files,
and what is no file apart, are told of in it."
  (let* ((groups (sums-report-groups report))
         (apart (remove-if-not (lambda (group)
                                 (and (plusp (report-group-count group)) (sixth (report-group-outcome group))))
                               groups))
         (untold (reduce #'+ groups :key #'report-group-untold)))
    (format nil "~%End of the report: ~:d file~:p~{, ~a~}~@[, ~:d of them not named~].~%"
            (- (sums-report-told report) (reduce #'+ apart :key #'report-group-count))
            (mapcar (lambda (group) (format nil (sixth (report-group-outcome group)) (report-group-count group)))
                    apart)
            (and (plusp untold) untold))))

(defun report-source (report)
  "A source for SUM-SOURCE of the octets of the whole of REPORT."
  (flet ((text (control &rest arguments) (tuatara.text:string-octets (apply #'format nil control arguments))))
    (pieces-source
     (append (list (text "~a" (report-head report)))
             (loop for group in (sums-report-groups report)
                   for (nil nil heading nil hint) = (report-group-outcome group)
                   when (plusp (report-group-count group))
                     append (cons (text "~%~%~a (~:d)~%~@[~a~%~]" heading (report-group-count group) hint)
                                  (spool-pieces (report-group-told group)))
                   when (plusp (report-group-untold group))
                     collect (text "~%  and ~:d more, not named: there was no room for them on the disk~%"
                                   (report-group-untold group)))
             (list (text "~a" (report-foot report)))))))

(defvar *reports-not-shown* '()
  "The reports finished that were to be filed and are not yet shown, the latest first:
each is said when the editor ends before it is shown (SAY-REPORTS-NOT-SHOWN).")

(defun finish-sums-report (report &key ending expected facts directory name)
  "End REPORT, on the thread of the work, however that ended, and return it. ENDING is
why the work did not end done, in words, or NIL. EXPECTED is how many files and
other things there were to tell of, when that is known: a report told of more or
fewer says so, and is NOT FINISHED. FACTS are lines for its head that say what was
worked on (\"Directory: /srv/\"), and what more is to be known.

With DIRECTORY, one that is there, by its real path (a link on the way is refused),
the report is filed: written in it as a new file called NAME, or NAME with (2) and
so on before its ending, readable by you alone and written by nothing again, whole
or not at all (CALL-WITH-FREE-FILE). SUMS-REPORT-PATH is then its path, and
SUMS-REPORT-SHA256 its SHA-256 as it was written, by which SIGN-FILE-DETACHED knows
it again. When it cannot be filed there is a report all the same,
SUMS-REPORT-TROUBLE says why, and so does its head: NOT FILED. Work that files a
report has :FINISH for its JOB-AT-EXIT, so that leaving the editor waits for it.
Complexity: O(what it tells), in memory of a few pieces."
  (let ((told (sums-report-told report)) (now (get-universal-time)))
    (setf (sums-report-ended report) now
          ;; less time went by on it than on the clock that is never set
          (sums-report-set-back report) (< (+ 2 (- now (sums-report-began report)))
                                           (tuatara.runtime:seconds-since (sums-report-clock report)))
          (sums-report-ending report) (if (member expected (list nil told))
                                          ending
                                          (format nil "~@[~a. ~]There were ~:d to tell of, and ~:d ~
                                                       ~:*~[are~;is~:;are~] told of here"
                                                  ending expected told))
          (sums-report-facts report) facts))
  (unwind-protect
       (progn
         (when directory
           (handler-case (file-report report directory name)
             ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
               (setf (sums-report-trouble report) (tuatara.runtime:failure-words condition :said t)))))
         (unless (sums-report-path report) (keep-report-text report)))
    (dolist (group (sums-report-groups report)) (spool-close (report-group-told group))))
  (when directory (sb-ext:atomic-push report *reports-not-shown*))
  report)

(defun write-source (source fd path)
  "A source for SUM-SOURCE that gives what SOURCE gives and writes it to the file open
as FD, called PATH in messages; and a function of no arguments that gives how many
octets it wrote."
  (let ((size 0))
    (values (lambda (buffer)
              (let ((n (funcall source buffer)))
                (when (plusp n)
                  (tuatara.io:write-octets fd buffer :end n :path path)
                  (incf size n))
                n))
            (lambda () size))))

(defun file-report (report directory name)
  "Write REPORT in DIRECTORY as a new file called NAME, as FINISH-SUMS-REPORT files
it, and have its text read from there."
  (let* ((size 0) (sum nil)
         (path (nth-value 1 (tuatara.io:call-with-free-file
                             directory name
                             (lambda (fd path)
                               (unless (equal (tuatara.io:parent-path (or (tuatara.io:fd-real-path fd) "/"))
                                              (tuatara.io:slash-ended (tuatara.io:native directory)))
                                 (refuse "~a is reached by a link: nothing is filed there"
                                         (abbreviated-path directory)))
                               ;; the sum is of the octets as they are written, not of the file read again
                               (multiple-value-bind (source written) (write-source (report-source report) fd path)
                                 (setf sum (sum-source source (file-piece *spool-held-octets*))
                                       size (funcall written))))
                             :mode #o400 :whole t))))
    ;; filed from here on, even if it could not be read again
    (setf (sums-report-path report) path (sums-report-sha256 report) sum)
    (setf (values (sums-report-text report) (sums-report-mapping report))
          (handler-case (filed-report-text path size sum)
            ((or tuatara.io:file-system-error tuatara.runtime:refusal) (condition)
              (values (tuatara.text:make-rope
                       (format nil "~a was filed, and cannot be read: ~a~%" (report-line-words path)
                               (report-line-words (tuatara.runtime:failure-words condition :said t))))
                      nil))))))

(defun filed-report-text (path size sum)
  "The text of the report filed at PATH, of SIZE octets whose SHA-256 is SUM, as
SCRATCH-FILE-TEXT gives it. Refused when the file there is another."
  (let ((fd (tuatara.io:open-for-reading path t)) (same nil))
    (unwind-protect (setf same (equal sum (fd-sum fd path :sha256)))
      (unless same (tuatara.runtime:close-fd-quietly fd "~a" path)))
    (unless same (refuse "it does not hold what was written"))
    (tuatara.io:scratch-file-text fd size path)))

(defun keep-report-text (report)
  "Put the text of REPORT together for its buffer alone, a large one in a scratch file
with no name; when the disk has no room for that, its head and its end."
  (labels ((each (source function)
             (loop with buffer = (file-piece *spool-held-octets*)
                   for n = (funcall source buffer)
                   while (plusp n)
                   do (funcall function buffer n)))
           (in-memory (source)
             (let ((pieces '()))
               (each source (lambda (buffer n) (push (subseq buffer 0 n) pieces)))
               (setf (sums-report-text report)
                     (tuatara.text:make-rope (tuatara.text:join-octets (nreverse pieces)))))))
    (if (<= (loop for group in (sums-report-groups report) sum (spool-size (report-group-told group)))
            *report-in-memory*)
        (in-memory (report-source report))
        (handler-case
            (let ((fd (tuatara.io:open-scratch-file (tuatara.io:cache-directory))) (size 0) (written nil))
              (unwind-protect
                   (multiple-value-bind (source count) (write-source (report-source report) fd "a report")
                     (each source #'list)
                     (setf size (funcall count) written t))
                (unless written (tuatara.runtime:close-fd-quietly fd "a report")))
              (setf (values (sums-report-text report) (sums-report-mapping report))
                    (tuatara.io:scratch-file-text fd size "a report")))
          (tuatara.io:file-system-error (condition)
            (in-memory (pieces-source
                        (mapcar #'tuatara.text:string-octets
                                (list (report-head report)
                                      (format nil "~%The files are NOT TOLD HERE: ~a~%"
                                              (report-line-words (tuatara.runtime:failure-words condition :said t)))
                                      (report-foot report))))))))))

;;; Its buffer

(define-major-mode sums-report-mode special-mode
  "The report of files summed or verified: what was done, by whom and when, then every
file with its sums before and after, the gravest first. It stays until you kill
it (\\[kill-buffer]); \\`q' only puts it away. \\<sums-report-mode>\\[sums-report-save] writes it to a new file."
  :lighter "Sums" :interactive nil)

(defvar *sums-report-keymap* (mode-keymap 'sums-report-mode)
  "Keys of the report of files summed (sums-report-mode's keymap).")

(define-keys *sums-report-keymap* '(("C-x C-s" sums-report-save) ("C-x C-w" sums-report-save)))

(defun place-report-buffer (buffer)
  "Show BUFFER, a report, and return the window: where a rule of PLACE-BUFFERS says,
else in the window of an earlier report, the selected one left alone, else in a
new window across the bottom, never in one that shows something else, as the
preview of a list; NIL when there is no room."
  (if (buffer-place-for buffer)
      (display-buffer buffer)
      (let ((before (find-if (lambda (window)
                               (and (not (eq window (current-window)))
                                    (tuatara.buffer:buffer-local (tuatara.display:window-buffer window)
                                                                 'sums-report)))
                             (editor-windows))))
        (cond (before (tuatara.display:set-window-buffer before buffer) before)
              (t (display-buffer-at buffer :bottom :size :fit))))))

(defun asked-for-elsewhere-p ()
  "True when the job being taken in was begun in a frame that is closed now, by another
client than the one worked in: what it found is not for this screen."
  (let ((frame (and tuatara.runtime:*job-taken-in* (tuatara.runtime:job-frame tuatara.runtime:*job-taken-in*))))
    (and frame
         (not (member frame (editor-frames *editor*)))
         (not (eq (frame-client frame) (current-client))))))

(defun report-said (report words)
  "What REPORT, finished, found in one line: its title, WORDS or else SUMS-REPORT-WORDS,
and where it is filed, or that it is NOT FILED."
  (let ((path (sums-report-path report)))
    (format nil "~@[~a. ~]~a: ~a~@[; filed as ~a~]~@[; NOT FILED: ~a~]"
            (sums-report-ending report) (sums-report-title report) (or words (sums-report-words report))
            (and path (abbreviated-path path)) (sums-report-trouble report))))

(defun say-reports-not-shown ()
  "Say, where it is found once the editor has ended (SAY-ENDING), what each report found
that was to be filed and that nobody saw, as its work ended with the editor: where it
is filed, or why it is not."
  (dolist (report (reverse (shiftf *reports-not-shown* '())))
    (say-ending "~a ended before a report was shown, or signed. ~a" (ending-words-name) (report-said report nil))))

(defun show-sums-report (report &optional words)
  "Show REPORT, finished, in a new buffer, and say what it found in one line, kept in
*Messages*: its title, WORDS or else SUMS-REPORT-WORDS, and where it is filed, or
that it is NOT FILED. The buffer stays until it is killed. It is shown across the
bottom of the frame, or where an earlier report is, or as PLACE-BUFFERS says, so
that it covers no list and no preview, the window selected staying so. For work
begun by a client that has gone, the buffer is made and *Messages* told, and
nothing is shown to another client. Returns the buffer. Called on the editor's
thread, as a rule while the job of the work is taken in (JOB-TAKE-IN), by which
the frame it was begun in is known."
  (let ((buffer (buffer-in-mode (tuatara.buffer:unique-buffer-name
                                 (format nil "*~a*" (escape-controls (sums-report-title report))))
                                'sums-report-mode))
        (path (sums-report-path report)))
    (sb-ext:atomic-update *reports-not-shown* (lambda (reports) (remove report reports)))
    (set-made-text buffer (sums-report-text report))
    (setf (tuatara.buffer:buffer-mapping buffer) (sums-report-mapping report)
          (tuatara.buffer:buffer-local buffer 'sums-report) report
          (tuatara.buffer:buffer-local buffer :text-of-file) path
          (tuatara.buffer:buffer-point buffer) 0)
    (let* ((elsewhere (asked-for-elsewhere-p))
           (window (and (not elsewhere) (place-report-buffer buffer)))
           (said (format nil "~a~@[; no room to show it: it is in ~a~]" (report-said report words)
                         (and (null window) (tuatara.buffer:buffer-name buffer)))))
      (if elsewhere (log-message said) (message "~a" said)))
    buffer))

(define-command sums-report-save (:cursors :once)
  "Write the report shown to a new file, asked for, a name with the date and time of
the report offered in the directory *COPY-OUT-DIRECTORY* names; then say the
SHA-256 sum of the file written, to note beside it. No file is written over: where
the name is taken the new one has (2) and so on. Nothing is written in an evidence
directory (*EVIDENCE-DIRECTORIES*). The buffer stays as it is."
  (let* ((buffer (current-buffer)) (report (tuatara.buffer:buffer-local buffer 'sums-report)))
    (unless report (refuse "There is no report of sums in this buffer"))
    (copy-out-directory-later
     nil
     (lambda (directory)
       (let ((path (read-native-path "Write the report to: " :kind :any :writing t
                                     :initial (format nil "~asha256-report-~a.txt" (abbreviated-path directory)
                                                      (format-time "%Y%m%d-%H%M%S" (sums-report-began report))))))
         (when path (write-report-copy buffer (sums-report-text report) path))))
     :buffer buffer)))

(defun write-report-copy (buffer rope path)
  "Write ROPE, the text of the report in BUFFER, to a new file at PATH (COPY-OUT) in
the background, then say so with its SHA-256 sum."
  (work-later buffer "writing the report"
              (lambda ()
                (multiple-value-bind (words name)
                    (copy-out path (lambda (put)
                                     (loop with size = (tuatara.text:rope-octet-length rope)
                                           for at from 0 below size by *spool-held-octets*
                                           do (funcall put (tuatara.text:rope-octets
                                                            rope :start at
                                                                 :end (min size (+ at *spool-held-octets*))))))
                              :pieces t)
                  (format nil "~a~@[, its SHA-256 ~a~]" words
                          (and name (not (remote-name-p name)) (file-sha256 name)))))
              (lambda (words) (message "~a" words))))
