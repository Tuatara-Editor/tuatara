;;;; lisp/export/pdf-sync.lisp --- A line of a LaTeX or Org file shown in its PDF, and a place of the PDF in the file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A PDF made by latex-export-pdf comes with a SyncTeX file among the
;;;; working files (LATEX-SYNCTEX-FILE). In a LaTeX buffer C-c C-v
;;;; (show-line-in-pdf) shows the line at point in the PDF's view, beside;
;;;; in the view, C-c C-v (pdf-view-show-source) shows the line of the file
;;;; that made the part of the page shown, and a double click on the page the
;;;; line of that point. The SyncTeX file is read once in the background, with
;;;; the PDF's page boxes, and kept until either changes. A PDF exported from an
;;;; Org file in this session goes through the Org export's map of its lines
;;;; too (ORG-SOURCE-LINE), so that both commands work from the Org file.

(in-package #:tuatara.export)

(defparameter *pdf-sync-kept* 4
  "How many PDFs' SyncTeX files are kept read, the last used first, within
*PDF-SYNC-KEPT-OCTETS*.")

(defparameter *pdf-sync-kept-octets* (* 256 1024 1024)
  "The most memory the SyncTeX files kept read may take together: past it
those used longest ago are let go of, the last one read always kept.")

(defparameter *pdf-sync-pdf-largest* (* 256 1024 1024)
  "The most octets of a PDF read for the boxes of its pages beside its SyncTeX
file: past them its first page's size, as its program reports it, is taken
for every page, from the page's top left, since that report does not say
where a crop box begins.")

(defvar *pdf-sync-read* '()
  "The SyncTeX files read, the last used first, each (PATH STAMP PDF-STAMP
SYNCTEX PDF): its path and stamp, the stamp of the PDF beside the LaTeX file,
what was read (READ-SYNCTEX), or why it could not be, in words, and the PDF's
path. Kept until either file changes, or the PDF is viewed no more
\(FORGET-PDF-SYNC).")

(defvar *pdf-sync-reading* '()
  "The SyncTeX files being read in the background, each (PATH JOB . THEN): the
job reading it, and THEN, the function last asked for what it says
\(PDF-SYNC-DATA). An entry whose job ended other than done (stopped, failed, its
view killed) no longer counts.")

(define-record (pdf-source (:constructor make-pdf-source (kind source tex pdf &optional text map origins enhanced
                                                         rope lines))
                           (:copier nil))
  "What leads from an Org or LaTeX file to the PDF an export made of it in
this session, and back (NOTE-PDF-EXPORT)."
  (kind nil :documentation "What a PDF-SOURCE's PDF was made of: :ORG, an Org file, or :LATEX, a LaTeX file.")
  (source nil
          :documentation "The file a PDF-SOURCE's PDF was exported from, as its buffer visits it: for a file on
another machine, the copy here.")
  (tex nil
       :documentation "The LaTeX file the PDF of a PDF-SOURCE was made from: the one an Org file's export wrote,
or for a LaTeX file, the one the program read (a copy, for a file on another machine).")
  (pdf nil :documentation "The PDF made of a PDF-SOURCE.")
  (text nil :documentation "The Org text the export of a PDF-SOURCE wrote as LaTeX; NIL for a LaTeX file.")
  (map nil :documentation "Where the LaTeX of each element of a PDF-SOURCE's text begins (ORG-LATEX-PARTS).")
  (origins nil
           :documentation "For a part exported alone, the line of the Org file each line of a PDF-SOURCE's
text comes from, a vector; NIL for the whole file.")
  (enhanced nil :documentation "True when the PDF of a PDF-SOURCE was made by the enhanced export.")
  (rope nil
        :documentation "The text of the Org file's buffer a PDF-SOURCE's export was asked for, a rope, or
NIL.")
  (lines nil
         :documentation "For a part exported alone, the lines of the Org file when a PDF-SOURCE's export was
asked for, a vector; NIL for the whole file.")
  (pdf-stamp nil
             :documentation "The stamp of the PDF of a PDF-SOURCE when it was made (TUATARA.IO:PATH-STAMP), or NIL
when not known.")
  (line-starts nil
               :documentation "Where each line of a PDF-SOURCE's text begins (TEXT-LINE-STARTS), once
asked."))

(defvar *pdf-exports* '()
  "The last exports of PDFs made from Org and LaTeX files in this session, the
latest first, one for each PDF and at most *PDF-SYNC-KEPT*, each a
PDF-SOURCE. Dropped when the file's buffer is killed.")

(defun pdf-source-current-p (kept)
  "True when the PDF of KEPT, a PDF-SOURCE, is still the one its export made:
there, and unchanged since (its PDF-STAMP), or of a stamp not known. A PDF
made again or changed by another program, or removed, is not."
  (let ((stamp (pdf-source-pdf-stamp kept)))
    (or (null stamp)
        (let ((now (tuatara.io:path-stamp (pdf-source-pdf kept) :failure nil)))
          (and now (tuatara.io:same-content-p stamp now))))))

(defun kept-pdf-export (pdf)
  "The PDF-SOURCE kept for the PDF at PDF (*PDF-EXPORTS*), or NIL, as for one
no longer current (PDF-SOURCE-CURRENT-P)."
  (let ((kept (find pdf *pdf-exports* :key #'pdf-source-pdf :test #'equal)))
    (and kept (pdf-source-current-p kept) kept)))

(defun pdf-source-starts (kept)
  "Where each line of the Org text KEPT, a PDF-SOURCE, wrote as LaTeX
begins (TEXT-LINE-STARTS), found the first time and kept."
  (or (pdf-source-line-starts kept)
      (setf (pdf-source-line-starts kept) (text-line-starts (pdf-source-text kept)))))

(defun pdf-source-line (kept line)
  "The line of the file of KEPT, a PDF-SOURCE, that LINE of its LaTeX came
from: of an Org file, by its export's map (ORG-SOURCE-LINE); of a LaTeX file,
LINE itself."
  (if (eq (pdf-source-kind kept) :latex)
      line
      (org-source-line (pdf-source-map kept) (pdf-source-origins kept) (pdf-source-starts kept) line)))

(defun pdf-source-of (job)
  "What leads from the file JOB, an export that made a PDF of it, to the LaTeX
and the PDF, and back, as a PDF-SOURCE. For a file on another machine, its
SOURCE is the copy here its buffer visits, not the place the export was made
\(EXPORT-PLACE)."
  (let* ((source (or (pdf-export-copy job) (pdf-export-source job)))
         (kept (if (eq (pdf-export-kind job) :org)
                   (make-pdf-source :org source (pdf-export-tex job) (pdf-export-pdf job)
                                    (pdf-export-text job) (pdf-export-map job) (pdf-export-origins job)
                                    (pdf-export-enhanced job)
                                    (let ((rope (pdf-export-rope job))) (and (tuatara.text:rope-p rope) rope))
                                    (and (pdf-export-origins job) (pdf-export-lines job)))
                   (make-pdf-source :latex source (pdf-export-source job) (pdf-export-pdf job)))))
    (setf (pdf-source-pdf-stamp kept) (tuatara.io:path-stamp (pdf-export-pdf job) :failure nil))
    kept))

(defun note-pdf-export (job)
  "Keep what an export JOB that made a PDF needs for the lines of its file to
be shown in the PDF and back, as a PDF-SOURCE, in place of what was kept for
that PDF."
  (let ((pdf (pdf-export-pdf job)))
    (when (and (eq (pdf-export-status job) :done) pdf)
      (let ((others (remove pdf *pdf-exports* :key #'pdf-source-pdf :test #'equal)))
        (setf *pdf-exports* (cons (pdf-source-of job)
                                  (subseq others 0 (min (length others) (1- *pdf-sync-kept*)))))))))

(defun kept-export-of (file kind)
  "The PDF-SOURCE kept for the last export of FILE, as its buffer visits it, of
KIND, :ORG or :LATEX (*PDF-EXPORTS*), or NIL, as for one whose PDF is no
longer the one made (PDF-SOURCE-CURRENT-P)."
  (let ((kept (find-if (lambda (kept) (and (eq (pdf-source-kind kept) kind) (equal (pdf-source-source kept) file)))
                       *pdf-exports*)))
    (and kept (pdf-source-current-p kept) kept)))

(defmethod tuatara.runtime:job-take-in :after ((job pdf-export))
  "Keep an export that made a PDF, for its file's lines to be shown in the PDF and back (NOTE-PDF-EXPORT)."
  (note-pdf-export job))

(defun forget-pdf-exports (buffer)
  "Forget the exports of the file BUFFER visits, when it is killed."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (when file
      (let ((path (tuatara.io:native (tuatara.io:expand-path file))))
        (setf *pdf-exports* (remove path *pdf-exports* :key #'pdf-source-source :test #'equal))))))

(defun forget-pdf-sync (buffer)
  "Let go of the SyncTeX files read for PDFs that no buffer but BUFFER, being
killed, still views."
  (when *pdf-sync-read*
    (let ((viewed (loop for other in *pdf-views*
                        for view = (and (not (eq other buffer)) (pdf-view-of other))
                        when view collect (pdf-view-path view))))
      (setf *pdf-sync-read*
            (remove-if-not (lambda (entry) (member (fifth entry) viewed :test #'equal)) *pdf-sync-read*)))))

(defun ropes-same-p (a b)
  "True when the ropes A and B hold the same octets, read a window of each at a
time. Complexity: O(their length)."
  (let ((n (tuatara.text:rope-octet-length a)))
    (and (= n (tuatara.text:rope-octet-length b))
         (with-scratch-vectors ((one 4096) (two 4096))
           (loop for from from 0 below n by 4096
                 for to = (min n (+ from 4096))
                 always (progn (tuatara.text:rope-copy-into a from to one)
                               (tuatara.text:rope-copy-into b from to two)
                               (not (mismatch one two :end1 (- to from) :end2 (- to from)))))))))

(defparameter *export-compared-most* (* 4 1024 1024)
  "The most octets of a note compared with what its export was made of, on
the editor's thread, to tell whether the PDF is still current: a note
changed since and larger is taken as changed, and made again in the
background.")

(defun org-export-current-p (kept buffer)
  "True when BUFFER's text is still what KEPT, an Org file's export, was
made of: the whole text, or for a part exported alone each line of the file
its lines came from (its title among them, made from the headline). The text
as it was when the export was asked for is compared as it is kept, nothing
copied, and at once while it is unchanged; a note, or a part, changed since of
more than *EXPORT-COMPARED-MOST* octets is taken as changed, not read through."
  (let ((text (pdf-source-text kept))
        (origins (pdf-source-origins kept))
        (asked (pdf-source-rope kept))
        (now (tuatara.buffer:buffer-text buffer)))
    (or (eq asked now)
        (if (null origins)
            (and (<= (tuatara.text:rope-octet-length now) *export-compared-most*)
                 (if asked
                     (ropes-same-p asked now)
                     (string= text (tuatara.text:rope-string now))))
            (let ((lines (pdf-source-lines kept))
                  (count (1+ (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-size buffer)))))
              (and lines
                   (loop with previous = nil
                         with left = *export-compared-most*
                         for origin across origins
                         always (or (eql origin (shiftf previous origin))
                                    (and (<= 1 origin (min count (length lines)))
                                         (let* ((start (tuatara.buffer:buffer-goto-line buffer (1- origin)))
                                                (end (tuatara.buffer:buffer-line-end buffer start)))
                                           (and (<= 0 (decf left (1+ (- end start))))
                                                (string= (aref lines (1- origin))
                                                         (tuatara.buffer:buffer-string buffer :start start
                                                                                              :end end)))))))))))))

(defun pdf-sync-take-in (synctex stamp pdf pdf-stamp result then)
  "Take in RESULT, what reading the SyncTeX file SYNCTEX beside PDF gave (a
SYNCTEX or why not, in words), read when they had STAMP and PDF-STAMP: kept
and handed to THEN as PDF-SYNC-DATA says; dropped, and that said, when
either file changed meanwhile (the PDF made again)."
  (setf *pdf-sync-reading* (remove synctex *pdf-sync-reading* :key #'car :test #'equal))
  (let ((now (tuatara.io:path-stamp synctex)) (pdf-now (tuatara.io:path-stamp pdf)))
    (if (not (and stamp pdf-stamp now pdf-now
                  (tuatara.io:same-content-p stamp now) (tuatara.io:same-content-p pdf-stamp pdf-now)))
        (message "~a changed while where its lines are was read: ask again" (tuatara.io:native-file-name pdf))
        (let ((kept (cons (list synctex stamp pdf-stamp result pdf)
                          (remove synctex *pdf-sync-read* :key #'first :test #'equal))))
          (setf *pdf-sync-read*
                (loop for entry in kept
                      for count from 0
                      sum (if (stringp (fourth entry)) 0 (synctex-octets (fourth entry))) into octets
                      while (or (zerop count) (and (< count *pdf-sync-kept*) (<= octets *pdf-sync-kept-octets*)))
                      collect entry))
          (if (stringp result) (funcall then nil result) (funcall then result nil))))))

(defun pdf-sync-data (buffer synctex then)
  "Call THEN with what the SyncTeX file SYNCTEX says, read with the page boxes
of the PDF BUFFER views, and NIL; or with NIL and why it could not be read,
in words. At once when it was read, or failed to be, since it and the PDF
last changed; else once it is read, in the background (a job of BUFFER, said
in the echo area meanwhile), one read of a file at a time, THEN the last
asked. THEN runs on the editor's thread."
  (let* ((view (pdf-view-of buffer))
         (pdf (pdf-view-path view))
         (stamp (tuatara.io:path-stamp synctex))
         (pdf-stamp (tuatara.io:path-stamp pdf))
         (kept (find synctex *pdf-sync-read* :key #'first :test #'equal))
         (reading (let ((entry (assoc synctex *pdf-sync-reading* :test #'equal)))
                    ;; a read that ended without its answer (stopped, failed) is forgotten
                    (if (and entry (member (tuatara.runtime:job-status (second entry)) '(:running :done)))
                        entry
                        (progn (setf *pdf-sync-reading* (remove entry *pdf-sync-reading*)) nil))))
         (name (tuatara.io:native-file-name pdf)))
    (cond ((and kept stamp pdf-stamp
                (tuatara.io:same-content-p stamp (second kept)) (tuatara.io:same-content-p pdf-stamp (third kept)))
           (setf *pdf-sync-read* (cons kept (remove kept *pdf-sync-read*)))
           (if (stringp (fourth kept)) (funcall then nil (fourth kept)) (funcall then (fourth kept) nil)))
          (reading
           (setf (cddr reading) then)
           (message "Still reading where the lines are in ~a..." name))
          (t
           (let* ((size (page-size (pdf-view-info view)))
                  ;; a PDF too large to read for its pages' boxes: its first page's size for every page
                  (first-page (and size (let ((box (list 0 0 (first size) (second size)))) (vector (list box box 0))))))
             (push (list* synctex
                          (pdf-view-task
                           view buffer (format nil "Reading where the lines are in ~a" name)
                           (lambda (fd)
                             (handler-case
                                 (let ((octets (tuatara.io:fd-octets fd pdf (tuatara.io:stamp-size
                                                                             (tuatara.io:fd-stamp fd pdf))
                                                                     *pdf-sync-pdf-largest* (constantly nil))))
                                   (or (read-synctex (tuatara.io:file-octets synctex :limit *synctex-largest*
                                                                             :follow nil)
                                                     :boxes (or (and octets (pdf-page-boxes octets)) first-page))
                                       "it is no SyncTeX file"))
                               (tuatara.io:file-system-error (e) (tuatara.io:file-system-error-reason e))))
                           (lambda (result)
                             (let ((then (cddr (assoc synctex *pdf-sync-reading* :test #'equal))))
                               (pdf-sync-take-in synctex stamp pdf pdf-stamp result (or then (constantly nil)))))
                           :quiet t)
                          then)
                   *pdf-sync-reading*))
           (message "Reading where the lines are in ~a..." name)))))

(defun source-to-show (file synctex tex source)
  "Where FILE, an input SYNCTEX names, is, when it may be opened: its name
taken from the directory of SYNCTEX when it is not a full one, a regular file
within the directory of TEX, or SOURCE, the Org file it was exported from,
by where it really is, every link followed, as it was checked.
NIL for anything else, which a document may name as it reads any file the
sandbox shows it."
  (let* ((path (synctex-path (if (uiop:string-prefix-p "/" file)
                                 file
                                 (tuatara.io:path-join (tuatara.io:parent-path synctex) file))))
         (real (tuatara.io:real-path-or-parent path)))
    (and (eq (tuatara.io:path-kind real) :regular)
         (or (tuatara.io:path-within-p real (tuatara.io:real-path-or-parent (tuatara.io:parent-path tex)))
             (and source (equal real (tuatara.io:real-path-or-parent source))))
         real)))

(defun exported-source-line (kept shown line)
  "The file and line to show for LINE of SHOWN, a file SOURCE-TO-SHOW gave
(its real path), as two values: when SHOWN is the LaTeX file of KEPT, an
export (or NIL), the file exported and the line there that made it (of an
Org file, the line of the note; of a LaTeX file on another machine, the copy
its buffer visits); else SHOWN and LINE."
  (if (and kept shown (equal (tuatara.io:real-path-or-parent (synctex-path (pdf-source-tex kept))) shown))
      (values (pdf-source-source kept) (pdf-source-line kept line))
      (values shown line)))

(defun org-latex-line (kept line)
  "The line of the LaTeX an Org file's export, KEPT (PDF-SOURCE), wrote
for LINE (from 1) of the Org file: by its map of where each element's LaTeX
begins, counted on within the element (the way back from ORG-SOURCE-LINE)."
  (let* ((text (pdf-source-text kept))
         (origins (pdf-source-origins kept))
         (at (if origins
                 (let ((index (or (position line origins) (position-if (lambda (l) (> l line)) origins))))
                   (if index (1+ index) (length origins)))
                 line))
         (position (let ((starts (pdf-source-starts kept)))
                     (if (<= 1 at (length starts)) (aref starts (1- at)) (length text))))
         (map (pdf-source-map kept))
         (entry (or (let ((inner nil))
                      (loop for e across map
                            when (and (<= (second e) position) (< position (third e))
                                      (or (null inner) (< (- (third e) (second e)) (- (third inner) (second inner)))))
                            do (setf inner e))
                      inner)
                    (find-if (lambda (e) (<= (second e) position)) map :from-end t))))
    (if (null entry)
        1
        (destructuring-bind (marked begin end) entry
          (declare (ignore end))
          (let ((next (find-if (lambda (e) (> (first e) marked)) map)))
            (min (+ marked (count #\Newline text :start (min begin position) :end position))
                 (if next (max marked (1- (first next))) most-positive-fixnum)))))))

(defun show-line-in-pdf-at (asked tex line pdf remake)
  "Show LINE of TEX in the PDF beside it, PDF, for ASKED, the words naming the
line asked for (notes.org line 6): the PDF's view shown beside when it is not,
turned to the line's page and the line marked (PDF-VIEW-SHOW-PLACE). REMAKE is
the command that makes the PDF again, named when there is no PDF or no SyncTeX
file."
  (let ((synctex (and (tuatara.io:path-stamp pdf) (latex-synctex-file tex)))
        (pdf-name (tuatara.io:native-file-name pdf)))
    (cond ((not (tuatara.io:path-stamp pdf))
           (message "There is no ~a yet: ~a makes it" pdf-name (command-key-words remake)))
          ((null synctex)
           (message "~a has no SyncTeX file to say where its lines are: ~a makes it with one" pdf-name
                    (command-key-words remake)))
          (t
           (let ((view (show-exported-pdf pdf)))
             (cond ((null view) (message "~a could not be shown" pdf-name))
                   (t (pdf-sync-data
                       view synctex
                       (lambda (read why)
                         (multiple-value-bind (page left top right bottom)
                             (and read (live-buffer-p view) (synctex-place read tex line))
                           (cond ((null read) (message "The SyncTeX file of ~a could not be read: ~a" pdf-name why))
                                 ((not (live-buffer-p view)))
                                 ((null page)
                                  (message "~a does not say where line ~d of ~a is" pdf-name
                                           (user-count-number (1- line) :line)
                                           (tuatara.io:native-file-name tex)))
                                 (t (let ((marked (pdf-view-show-place view page left top right bottom)))
                                      (message "~a: page ~d~:[ (the page alone: pictures are not shown here)~;~]"
                                               asked page marked))))))))))))))

(define-command show-line-in-pdf (:cursors :once)
  "Show the line point is on in the PDF made of this LaTeX file: the PDF's view
shown beside when it is not, turned to the page the line is on, the place
scrolled into sight and marked for a moment. The PDF is made by
\\[latex-export-pdf-buffer] (or \\[latex-export-pdf]), which leaves where each
line went beside its working files; when there is no such PDF, or the file has
changed since, the file is saved and the PDF made again first, in the
background, the line shown once it is. In an Org file,
\\[execute-extended-command] show-line-in-pdf does the same for the PDF
\\[org-export-latex-pdf-buffer] made of it in this session, exported again
alike when the note has changed; a part exported alone (a subtree, the lines
selected) that has changed is left for you to export again. In the PDF,
\\<pdf-view-mode>\\[pdf-view-show-source] goes the other way. Where pictures
are not shown, the PDF's text is turned to the page."
  (let* ((buffer (current-buffer))
         (file (let ((file (tuatara.buffer:buffer-file buffer)))
                 (and file (tuatara.io:native (tuatara.io:expand-path file)))))
         (line (1+ (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer)))))
    (case (and file (export-kind buffer))
      (:latex
       ;; a file on another machine is exported in a directory of its own: the last export kept is used
       (let* ((kept (and (buffer-remote-name buffer) (kept-export-of file :latex)))
              (tex (if kept (pdf-source-tex kept) file))
              (pdf (if kept (pdf-source-pdf kept) (replaced-type file "pdf")))
              (pdf-stamp (and (or kept (null (buffer-remote-name buffer))) (tuatara.io:path-stamp pdf)))
              (stamp (tuatara.io:path-stamp file))
              (asked (format nil "~a line ~d" (tuatara.io:native-file-name file)
                             (user-count-number (1- line) :line))))
         (flet ((show (&optional job)
                  ;; the export just made, in its own place
                  (if job
                      (show-line-in-pdf-at asked (pdf-export-source job) line (pdf-export-pdf job)
                                           'latex-export-pdf-buffer)
                      (show-line-in-pdf-at asked tex line pdf 'latex-export-pdf-buffer))))
           (if (or (null pdf-stamp) (tuatara.buffer:buffer-modified-p buffer)
                   (and stamp (> (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-mtime pdf-stamp))))
               (start-latex-export :view :after #'show)
               (show)))))
      (:org
       (let ((kept (kept-export-of file :org)))
         (cond ((null kept)
                (message "~a was not made into a PDF in this session: ~a makes it"
                         (tuatara.io:native-file-name file) (command-key-words 'org-export-latex-pdf-buffer)))
               (t (flet ((show (&optional job)
                           ;; the export just made, when it was made again
                           (let ((kept (if job (pdf-source-of job) kept)))
                             (show-line-in-pdf-at (format nil "~a line ~d" (tuatara.io:native-file-name file)
                                                          (user-count-number (1- line) :line))
                                                  (pdf-source-tex kept) (org-latex-line kept line)
                                                  (pdf-source-pdf kept) 'org-export-latex-pdf-buffer))))
                    (cond ((org-export-current-p kept buffer) (show))
                          ;; a part exported alone cannot be told again from what is selected now
                          ((pdf-source-origins kept)
                           (message "The part of ~a made into ~a has changed: export it again"
                                    (tuatara.io:native-file-name file)
                                    (tuatara.io:native-file-name (pdf-source-pdf kept))))
                          (t (start-latex-export :view :enhanced (pdf-source-enhanced kept)
                                                 :after #'show))))))))
      (t (message "Not a LaTeX or Org file")))))

(defun show-source-of (buffer page fx fy)
  "Show the line of the file that made the point FX, FY (fractions of PAGE
from its top left) of the PDF BUFFER views, in the other window: the LaTeX
file beside the PDF, or the Org file it was exported from in this session."
  (let* ((pdf (pdf-view-path (pdf-view-of buffer)))
         (tex (replaced-type pdf "tex"))
         (synctex (latex-synctex-file tex))
         (pdf-name (tuatara.io:native-file-name pdf)))
    (if (null synctex)
        (message "~a has no SyncTeX file to say where its lines come from: ~a in its LaTeX file makes it with one"
                 pdf-name (command-key-words 'latex-export-pdf-buffer))
        (pdf-sync-data
         buffer synctex
         (lambda (read why)
           (multiple-value-bind (file line) (and read (synctex-line read page fx fy))
             (cond ((null read) (message "The SyncTeX file of ~a could not be read: ~a" pdf-name why))
                   ((null file) (message "~a does not say what made page ~d" pdf-name page))
                   (t (let* ((kept (kept-pdf-export pdf))
                             (shown (source-to-show file synctex tex (and kept (pdf-source-source kept)))))
                        (multiple-value-bind (source at) (exported-source-line kept shown line)
                          (if source
                              (progn (show-file-line source at :other t)
                                     (message "Page ~d: ~a line ~d" page (tuatara.io:native-file-name source)
                                              (user-count-number (1- at) :line)))
                              (message "Page ~d comes from ~a line ~d, not opened: ~
only files in the directory of ~a are"
                                       page file (user-count-number (1- line) :line)
                                       (tuatara.io:native-file-name tex)))))))))))))

(define-command pdf-view-show-source ()
  "Show the line of the LaTeX file that made the part of the page shown, in
the other window: the spot \\[show-line-in-pdf] marked or a double click
chose when it is on the page in sight, else the middle of the window; in the
PDF's text, the place of point. The PDF must have been made by
\\[latex-export-pdf-buffer], which leaves where each line went beside
its working files; for a PDF exported from an Org file in this session, the
line of the Org file."
  (let ((buffer (current-buffer)))
    (when (pdf-view-of buffer)
      (multiple-value-bind (page fx fy) (pdf-view-place-shown buffer)
        (show-source-of buffer page fx fy)))))

(define-command pdf-view-show-source-at-click ()
  "Show the line of the LaTeX file that made the point of the page double
clicked, in the other window, as \\[pdf-view-show-source] does for the part
shown. In the PDF's text, select the word clicked, as a double click does in
any text."
  (multiple-value-bind (column row) (mouse-key-cell)
    (let* ((window (and row (window-at-cell column row)))
           (buffer (and window (tuatara.display:window-buffer window))))
      (cond ((not (and buffer (pdf-view-of buffer))))
            ((pdf-view-text-p buffer) (mouse-select-word))
            (t (multiple-value-bind (page fx fy) (pdf-view-place-at buffer column row)
                 (if page
                     (show-source-of buffer page fx fy)
                     (message "Not on the page"))))))))

(defun install-pdf-sync ()
  "Bind \\`C-c C-v' in LaTeX buffers to show-line-in-pdf, and in a PDF's view to
pdf-view-show-source, a double click on its page to
pdf-view-show-source-at-click; offer show-line-in-pdf in Org buffers too;
forget an Org file's exports when its buffer is killed, and where the lines
are in a PDF when its view is."
  (define-key (mode-keymap 'latex-mode) "C-c C-v" 'show-line-in-pdf)
  (define-key *pdf-view-keymap* "C-c C-v" 'pdf-view-show-source)
  (define-key *pdf-view-keymap* "<double-mouse-1>" 'pdf-view-show-source-at-click)
  (commands-for-mode 'latex-mode "LaTeX and Org files" 'show-line-in-pdf)
  (commands-for-mode 'org-mode "LaTeX and Org files" 'show-line-in-pdf)
  (commands-for-mode 'pdf-view-mode "a PDF's view" 'pdf-view-show-source 'pdf-view-show-source-at-click)
  (pushnew 'forget-pdf-exports tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'forget-pdf-sync tuatara.buffer:*kill-buffer-functions*))
