;;;; lisp/viewers/decode.lisp --- Files decoded by programs of the system, shut in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What a file holds that is not text, the text of a PDF or the pixels of an
;;;; image, is taken out by a program of the system run in the sandbox
;;;; (TUATARA.IO:SANDBOX-RUN): the editor only ever gets text or plain pixels
;;;; back, which it checks before use. For each kind of file a short list of
;;;; the programs known to do it, each with the arguments it needs; the first
;;;; found where the sandbox sees programs is used, and M-x self-check says
;;;; which. What cannot be decoded, and why, is said in a few words.
;;;; ImageMagick runs under a policy of its own besides: it reads only the
;;;; image formats it is told, writes only the pixels, starts no other program
;;;; and refuses images larger than any screen could want. GraphicsMagick has
;;;; no such policy: it is held to the same largest width and height, and to
;;;; the pixels *picture-memory* allows, on its command line.

(in-package #:tuatara.defaults)

(defparameter *decoding-carried-settings*
  (append tuatara.io:*sandbox-carried-settings*
          '(*pdf-decoders* *pdf-text-pages* *image-decoders* *magick-largest-side* *picture-memory*
            *image-view-largest*))
  "The settings that decoding reads, carried to the thread that draws a PDF's
page, takes out its text, draws an image or makes a preview, as they are on
the editor's when that starts (TUATARA.RUNTIME:CARRY-SETTINGS): the
sandbox's, and those of decoding.")

(define-record (decoding-job (:include tuatara.runtime:job) (:constructor nil) (:copier nil))
  "A job whose work is a file decoded in the sandbox for the view of its
buffer, such as a picture drawn or a PDF's text taken out: \\[keyboard-quit]
in that buffer stops it (STOP-DECODING), its programs ended with all they
started, as killing the buffer or leaving does.")

;; decoding only shows something: stopped without asking
(tuatara.runtime:define-job-words decoding-job
  :at-exit :quiet)

(define-record (drawing-job (:include decoding-job) (:constructor nil) (:copier nil))
  "A decoding job drawing the picture of the file at PATH (START-DRAWING-JOB):
RESULT, once done, what its work gave; FAILURE, why there is nothing, in
words, when the file could not be read or memory ran short."
  (path nil :documentation "The path of the file whose picture DRAWING-JOB draws.")
  (result nil :documentation "What the work of DRAWING-JOB gave, once it is done.")
  (failure nil
           :documentation "Why DRAWING-JOB gave nothing, in words, when the file could not be read or memory ran short,
or NIL."))

(tuatara.runtime:define-job-words drawing-job
  :doing "Drawing"
  :description (format nil "Drawing ~a" (tuatara.io:native-file-name (drawing-job-path job)))
  :verb "draw it"
  :left-words "nothing drawn")

(defun start-drawing-job (job function &key (name "tuatara drawing"))
  "Start JOB, a DRAWING-JOB, on a thread called NAME, the settings decoding
reads carried to it (*DECODING-CARRIED-SETTINGS*): FUNCTION is called with
the descriptor of JOB's file, opened there, and the cell that stops it
\(the job's cancel), and what it returns is JOB's RESULT. When the file
cannot be read, is another than the one JOB's buffer was made for
\(:VIEWED-STAMP), or memory runs short, the RESULT is NIL and FAILURE says why."
  (let ((same-as (let ((buffer (tuatara.runtime:job-buffer job)))
                   (and buffer (tuatara.buffer:buffer-local buffer :viewed-stamp)))))
    (tuatara.runtime:start-job-thread
     job
     (tuatara.runtime:carry-settings
      *decoding-carried-settings*
      (lambda (job)
        (setf (drawing-job-result job)
              (handler-case
                  (tuatara.io:call-with-file (drawing-job-path job)
                                             (lambda (fd path size)
                                               (declare (ignore path size))
                                               (funcall function fd (tuatara.runtime:job-cancel job)))
                                             :same-as same-as)
                (tuatara.io:file-system-error (e)
                  (setf (drawing-job-failure job) (tuatara.io:file-system-error-reason e))
                  nil)
                (storage-condition ()
                  (setf (drawing-job-failure job) "there was not memory enough to draw it")
                  nil)))))
     :name name)))

(define-record (viewer-search-job (:include decoding-job)
                                 (:constructor make-viewer-search-job (buffer words search found))
                                 (:copier nil))
  "A search through what a view of BUFFER shows (its octets, a PDF's text), a
job: WORDS, what is looked for, in words; SEARCH, a function of a function
telling it to stop, giving what it found as values; FOUND, called on the
editor's thread with those values, BUFFER current; RESULT, those values as a
list. \\[keyboard-quit] in BUFFER stops it, as it stops decoding."
  (words nil :documentation "What VIEWER-SEARCH-JOB looks for, in words.")
  (search nil :documentation "A function of a function telling it to stop, giving what it found as values.")
  (found nil :documentation "A function called on the editor's thread with the values found, the buffer current.")
  (result nil :documentation "The values VIEWER-SEARCH-JOB found, as a list."))

(tuatara.runtime:define-job-words viewer-search-job
  :doing "Searching"
  :description (format nil "Searching for ~a" (viewer-search-job-words job))
  :verb "search"
  :left-words "nothing found")

(defmethod tuatara.runtime:job-take-in ((job viewer-search-job))
  "Hand what the search found to its FOUND, its buffer current; say how it
ended when it did not end done."
  (let ((buffer (tuatara.runtime:job-buffer job)))
    (cond ((not (eq (tuatara.runtime:job-status job) :done))
           (message "Search for ~a: ~a" (viewer-search-job-words job) (tuatara.runtime:job-ending-words job)))
          ((live-buffer-p buffer)
           (let ((*current-buffer* buffer))
             (apply (viewer-search-job-found job) (viewer-search-job-result job)))))))

(defun start-viewer-search (buffer words search found)
  "Search what a view of BUFFER shows in the background, for WORDS (words for
what is looked for): SEARCH, a function of a function telling it to stop,
runs on a job of BUFFER's, and FOUND is called with what it gives, on the
editor's thread, BUFFER current (VIEWER-SEARCH-JOB)."
  (tuatara.runtime:start-job-thread
   (make-viewer-search-job buffer words search found)
   (lambda (job)
     (setf (viewer-search-job-result job)
           (multiple-value-list (funcall (viewer-search-job-search job)
                                         (lambda () (car (tuatara.runtime:job-cancel job)))))))
   :name "tuatara view search"))

(defun stop-decoding ()
  "Keyboard-quit function: stop the decoding jobs (DECODING-JOB) running for
the current buffer, their programs ended with all they started."
  (dolist (job (tuatara.runtime:jobs-of (current-buffer) :running t))
    (when (and (decoding-job-p job) (not (car (tuatara.runtime:job-cancel job))))
      (tuatara.runtime:job-stop job))))

(defparameter *pdf-decoders*
  '((:name "poppler"
     :info ("pdfinfo" "fd://0")
     :text ("pdftotext" "-layout" "-enc" "UTF-8" "-l" :pages "fd://0" "-")
     :page ("pdftoppm" "-cropbox" "-f" :page "-l" :page "-scale-to-x" :width "-scale-to-y" :height "fd://0")
     :detach "pdfdetach"))
  "The programs known to take the text out of a PDF, the first found used. Each
is a list of :NAME, the package they come in, and four more entries. :TEXT is
the program printing the text and its arguments (:PAGES standing for how many
pages, the file read on standard input). :INFO is the one printing the number
of pages, their size and the like, as lines of Name: value. :PAGE is the one
drawing page :PAGE as a PPM or PAM image :WIDTH by :HEIGHT pixels (-1 for a
height that keeps the page's proportions), the part of it a PDF program
shows (its crop box), as :INFO gives its size. :DETACH is the program listing
the files embedded in a PDF read on standard input (-list) and taking one out
\(-save N -o FILE).")

(defparameter *pdf-text-pages* 50
  "The pages of a PDF whose text is taken out for a preview, from the first.")

(defun find-pdf-decoder ()
  "The first of *PDF-DECODERS* whose program for the text the sandbox finds,
or NIL."
  (find-if (lambda (decoder) (tuatara.io:sandbox-find-program (first (getf decoder :text)))) *pdf-decoders*))

(defun decoding-unavailable-words (decoder what decoders)
  "Why WHAT (words such as pictures, its text) cannot be decoded at all, in
words: the sandbox not ready (NO-SANDBOX-WORDS), or DECODER, the first of
DECODERS found, NIL (NO-DECODER-WORDS); NIL when it can be."
  (let ((status (tuatara.io:sandbox-status)))
    (cond ((not (eq status :ready)) (no-sandbox-words status))
          ((null decoder) (no-decoder-words what decoders)))))

(defun no-decoder-words (what decoders)
  "Why WHAT (words: pictures, its text, PDFs) cannot be decoded when no program
of DECODERS (*PDF-DECODERS*, *IMAGE-DECODERS*) is found, in words naming the
package and program of the first, as each view says it."
  (let ((decoder (first decoders)))
    (format nil "no program for ~a (install ~a: ~a)" what (getf decoder :name)
            (first (or (getf decoder :text) (getf decoder :program))))))

(defun decoder-words (decoder)
  "DECODER's programs as a sentence names them: pdftotext and pdfinfo (poppler)."
  (let ((text (first (getf decoder :text)))
        (info (and (getf decoder :info) (tuatara.io:sandbox-find-program (first (getf decoder :info)))
                   (first (getf decoder :info)))))
    (format nil "~a~@[ and ~a~] (~a)" text info (getf decoder :name))))

(defun pdf-decoder-words ()
  "What decodes PDFs here, as M-x self-check says it: the programs, or what
to install."
  (let ((decoder (find-pdf-decoder)))
    (if decoder
        (format nil "PDF text by ~a" (decoder-words decoder))
        (format nil "PDF text by none of ~{~a~^, ~}: ~a"
                (mapcar (lambda (d) (first (getf d :text))) *pdf-decoders*)
                (outside-program-install-words :pdf)))))

(set-self-check-words :pdf 'pdf-decoder-words)

(defun sandbox-font-directories ()
  "Your own font directories, each (SOURCE . TARGET), TARGET where a program
in the sandbox, its home /tmp, finds them: $XDG_DATA_HOME/fonts (or
~/.local/share/fonts) and ~/.fonts, so that a document in a font you
installed shows in it."
  (mapcar #'cons (tuatara.io:user-font-directories) '("/tmp/.local/share/fonts" "/tmp/.fonts")))

(defparameter *page-drawing-seconds* 120
  "The most processor seconds a program drawing a document's pages as a PDF
\(SANDBOX-PDF), LibreOffice or WeasyPrint, may take.")

(defparameter *page-drawing-memory* (* 2 1024 1024 1024)
  "The most memory a program drawing a document's pages as a PDF (SANDBOX-PDF)
may take.")

(defun sandbox-pdf (program arguments fd &key (label program) files directories cancel)
  "The PDF PROGRAM, run shut in with ARGUMENTS (TUATARA.IO:SANDBOX-RUN),
prints of the document open at file descriptor (FD), given on its standard
input, as a sealed file in memory: it is shown your fonts
(SANDBOX-FONT-DIRECTORIES), and FILES and DIRECTORIES as SANDBOX-RUN takes
them, and held to *PAGE-DRAWING-SECONDS* and *PAGE-DRAWING-MEMORY*. An error
saying why, LABEL naming the program, when it prints no PDF. CANCEL, a cons,
stops it when its car turns true. Waits for it: call it from a thread working
in the background."
  (multiple-value-bind (octets outcome said)
      (tuatara.io:sandbox-run program arguments :input fd :seconds *page-drawing-seconds* :memory *page-drawing-memory*
                                                :cancel cancel :files files
                                                :directories (append directories (sandbox-font-directories)))
    (unless (and (eq outcome :done) (tuatara.text:octets-at-p octets "%PDF"))
      (refuse "~a" (or (sandbox-outcome-words outcome said :label label :seconds-setting '*page-drawing-seconds*)
                      (format nil "~a drew no pages" label))))
    (tuatara.io:memory-file "tuatara-pages" octets :kept nil)))

(defun no-sandbox-words (status)
  "Why nothing is decoded while the sandbox has STATUS (TUATARA.IO:SANDBOX-STATUS)."
  (case status
    (:missing "no sandbox, bwrap not found (M-x self-check)")
    (:broken "the sandbox cannot run (M-x self-check)")
    (t "decoding is off (*sandbox*)")))

(defun decoder-arguments (arguments values)
  "ARGUMENTS of a decoding program as it is run: each keyword among them
replaced by the arguments VALUES, a plist, gives it (a list of strings,
perhaps empty), the rest kept."
  (mapcan (lambda (a) (if (keywordp a) (copy-list (getf values a)) (list a))) arguments))

(defun picture-damage-words (said)
  "The first line of what a program drawing a picture SAID that tells of the
picture being damaged (cut short, its data corrupt), what it drew being only
part of it, without the program's name and where in its source it said it
(Premature end of JPEG file); NIL when it says nothing of the kind."
  (let ((line (find-if (lambda (line)
                         (cl-ppcre:scan
                          "(?i)premature end|corrupt|truncat|damaged|unexpected end|insufficient image data" line))
                       (uiop:split-string (tuatara.runtime:secrets-hidden (or said "")) :separator '(#\Newline)))))
    (and line (escape-controls
               (string-trim " " (cl-ppcre:regex-replace "(?: [`'(].*| @ .*)$"
                                                        ;; magick:, convert-im6.q16:, gm convert:
                                                        (cl-ppcre:regex-replace "^[a-z][a-z0-9.-]*(?: convert)?: "
                                                                                line "")
                                                        ""))))))

(defparameter *pdf-info-fields*
  '(("Title" "Subject" "Keywords" "Author" "Creator" "Producer" "CreationDate" "ModDate")
    ("Custom Metadata" "Metadata Stream" "Tagged" "UserProperties" "Suspects" "Form" "JavaScript" "Pages"
     "Encrypted" "Page size" "Page rot" "File size" "Optimized" "PDF version"))
  "The fields pdfinfo writes of a PDF, in the order it writes them, each at the
start of a line, as two lists: those holding the PDF's own words, which may
have line breaks in them, then those pdfinfo finds for itself, a line each.")

(defun info-field-index (line names &key (test #'string=))
  "Where among NAMES the name LINE begins with, before its colon, is, names
compared by TEST; NIL when it begins with none of them."
  (let ((colon (position #\: line)))
    (and colon (position (subseq line 0 colon) names :test test))))

(defun info-fields (info)
  "INFO, what an :INFO program printed of a PDF, as its fields in order, each
the text of one: its name, a colon and its value, with the line breaks the
PDF's own words hold. The fields pdfinfo finds for itself (*PDF-INFO-FIELDS*)
are read from the end, a line each, each before the one after it in their
order; a line Name: value naming no field of either list, one a newer pdfinfo
writes, is read past as a field of its own, but one naming a field of either
list in other capitals (PAGES: 9) is the PDF's words. The lines above them
hold the PDF's own words: a line beginning one of those fields after the one
before it in their order begins that field, any other line is part of the
field before.
So the PDF's words never pass for a field pdfinfo found, such as how many
pages it has or whether it has JavaScript; a line of them can pass only for
another field of its own words, or one pdfinfo is not known to write. When no
field pdfinfo finds is read, debug mode says so."
  (destructuring-bind (own found) *pdf-info-fields*
    (let* ((lines (coerce (uiop:split-string info :separator '(#\Newline)) 'vector))
           (end (or (position-if-not (lambda (line) (string= line "")) lines :from-end t) -1))
           (limit (length found))
           (tail '())
           (fields '())
           (last -1))
      (loop while (>= end 0)
            do (let* ((line (aref lines end))
                      (index (info-field-index line found)))
                 (cond ((and index (< index limit)) (setf limit index))
                       ((or index (info-field-index line own)
                            (info-field-index line found :test #'string-equal)
                            (info-field-index line own :test #'string-equal)
                            (not (cl-ppcre:scan "^[A-Z][A-Za-z ]*: " line)))
                        (loop-finish)))
                 (push line tail)
                 (decf end)))
      (when (and (= limit (length found)) (>= end 0))
        (tuatara.runtime:debug-report :file "pdfinfo: none of the fields it finds itself read from its ~d lines"
                                      (1+ end)))
      (loop for i from 0 to end
            for line = (aref lines i)
            for index = (info-field-index line own)
            do (cond ((and index (> index last)) (setf last index) (push line fields))
                     (fields (setf (first fields) (format nil "~a~%~a" (first fields) line)))
                     ((string/= line "") (push line fields))))
      (append (nreverse fields) tail))))

(defvar *info-values-read* nil
  "The fields of the last text an :INFO program printed that INFO-FIELD was
asked of, (INFO . VALUES), VALUES each (NAME . VALUE), so that the fields asked
for one after another are read once.")

(defun info-field (info name)
  "The value of the field NAME in INFO, the text an :INFO program printed, or
NIL: the fields as INFO-FIELDS reads them, so that no words of the PDF stand
in for what the program found. They are read once for the fields asked for
of the same INFO one after another (*INFO-VALUES-READ*)."
  (let* ((kept *info-values-read*)
         (values (if (eq (car kept) info)
                     (cdr kept)
                     (let ((values (loop for field in (info-fields info)
                                         for colon = (position #\: field)
                                         when colon
                                           collect (cons (subseq field 0 colon)
                                                         (string-trim " " (subseq field (1+ colon)))))))
                       (setf *info-values-read* (cons info values))
                       values))))
    (cdr (assoc name values :test #'string=))))

(defun pdf-pages-text (text)
  "TEXT, pages as the text program prints them, a form feed after each, with a
line saying where each page after the first begins; as a second value where
those lines begin, characters of the text, a vector, so that nothing need
look for them in a text whose own words may read the same."
  (let ((pages (uiop:split-string text :separator '(#\Page)))
        (out (make-string-output-stream)) (at 0) (marks '()) (line-start t))
    (when (and (rest pages) (string= "" (string-trim '(#\Newline #\Space) (first (last pages)))))
      (setf pages (butlast pages)))
    (flet ((put (string)
             (write-string string out)
             (incf at (length string))
             (when (plusp (length string))
               (setf line-start (char= (char string (1- (length string))) #\Newline)))))
      (loop for page in pages
            for n from 1
            do (when (> n 1)
                 (put (if line-start (string #\Newline) (format nil "~%~%")))
                 (push at marks)
                 (put (format nil "── Page ~d ──~%~%" n)))
               (put page)))
    (values (get-output-stream-string out) (coerce (nreverse marks) 'simple-vector))))

(defun page-size (info)
  "The width and height of the first page as INFO (what the :INFO program
printed) gives its size and turn, in points, exact, as a list; NIL when INFO
does not say its size."
  (let* ((size (info-field info "Page size"))
         (numbers (and size (ignoring-errors-reported ("reading the page size ~a" size)
                              (let ((words (uiop:split-string size)))
                                (list (parse-decimal (first words)) (parse-decimal (third words)))))))
         (turn (whole-number (info-field info "Page rot"))))
    (when (and numbers (every (lambda (n) (and (realp n) (plusp n))) numbers))
      (if (member turn '(90 270)) (reverse numbers) numbers))))

(defun page-pixels (info width height)
  "The width and height in pixels of the first page, as INFO (what the :INFO
program printed) gives its size and turn (PAGE-SIZE), as large as fits in
WIDTH by HEIGHT; NIL when INFO does not say its size."
  (let ((size (page-size info)))
    (when size
      (destructuring-bind (across down) size
        (let ((scale (min (/ width across) (/ height down))))
          (list (max 1 (round (* across scale))) (max 1 (round (* down scale)))))))))

(defun pages-note (pages)
  "The note over a PDF's text saying how many PAGES it has, as DECODE-PDF gives
its notes, (TEXT . FACE)."
  (cons (format nil ", ~:d page~:p" pages) nil))

(defun decode-pdf (fd &key cancel (limit (expt 2 20)) pixels on-info ((:text text-wanted) t))
  "The text of the PDF open as file descriptor (FD), taken out in the sandbox,
as five values: the text of its first *PDF-TEXT-PAGES* pages, up to LIMIT
octets (1 MB unless given; NIL when there is none); notes about it for a line
over it, each (TEXT . FACE): how many pages, JavaScript and encryption in
:warning (or, in :warning too, that they are not known when the :INFO program
gave nothing), or why there is no text in :comment; and with PIXELS, a list of
the most width and height in pixels, its first page drawn as large as fits
there (a TUATARA.FRONTEND:IMAGE), or NIL; what its :INFO program said of it
\(pages, their size), as text; and where in the text each page after the first
begins (PDF-PAGES-TEXT's second value). Waits for the programs: call it from a
thread working in the background. CANCEL, a cons, stops them when its car
turns true; NIL, NIL, NIL then. ON-INFO, when given, is called with what the
:INFO program said as soon as it has, before the text is taken out. With TEXT
NIL, no text is taken out, only how many pages it has and its first page
drawn."
  (let ((decoder (find-pdf-decoder))
        (notes '())
        (info "")
        (text nil)
        (marks #())
        (unknown nil))
    (flet ((note (text &optional face) (push (cons text face) notes))
           (stopped () (return-from decode-pdf (values nil nil nil)))
           (run (spec values output-limit)
             ;; SPEC's program, its arguments' keywords given by VALUES (DECODER-ARGUMENTS)
             (destructuring-bind (program &rest arguments) spec
               (multiple-value-list
                (tuatara.io:sandbox-run program (decoder-arguments arguments values)
                                        :input fd :cancel cancel :output-limit output-limit)))))
      (let ((why (decoding-unavailable-words decoder "its text" *pdf-decoders*)))
        (when why
          (return-from decode-pdf (values nil (list (cons (format nil ", not decoded: ~a" why) :comment)) nil))))
      ;; how many pages, their size, JavaScript and encryption
      (let ((pages nil) (spec (getf decoder :info)))
        (when (and spec (tuatara.io:sandbox-find-program (first spec)))
          (destructuring-bind (output outcome &optional said &rest ignore) (run spec '() 65536)
            (declare (ignore ignore))
            (when (eq outcome :cancelled) (stopped))
            ;; the PDF's own title and author come first in what pdfinfo prints: one too long hides the rest;
            ;; said after the text's own note, which matters more
            (unless (eq outcome :done)
              (setf unknown (format nil ", JavaScript and encryption not known: ~a"
                                    (sandbox-outcome-words outcome said :label (first spec)))))
            (when (eq outcome :done)
              (setf info (tuatara.text:lenient-string output)
                    pages (whole-number (info-field info "Pages")))
              (when on-info (funcall on-info info))
              (when pages (push (pages-note pages) notes))
              (when (equal "yes" (info-field info "JavaScript")) (note ", with JavaScript" :warning))
              (when (uiop:string-prefix-p "yes" (info-field info "Encrypted")) (note ", encrypted" :warning)))))
        ;; the text
        (let ((program (and text-wanted (first (getf decoder :text)))))
          (destructuring-bind (&optional output outcome said &rest ignore)
              (and program (run (getf decoder :text) (list :pages (list (princ-to-string *pdf-text-pages*))) limit))
            (declare (ignore ignore))
            (case outcome
              ((nil))
              (:cancelled (stopped))
              ((:done :too-much)
               (let ((all (tuatara.text:lenient-string output)))
                 (cond ((string= "" (string-trim *blank-characters* all))
                        (note ", no text in it (pages of pictures?)" :comment))
                       (t
                        (when (or (eq outcome :too-much) (and pages (> pages *pdf-text-pages*)))
                          (note ", the text of its start" :comment))
                        (setf (values text marks) (pdf-pages-text all))))))
              (t (note (format nil ", not decoded: ~a" (sandbox-outcome-words outcome said :label program))
                       :comment)))))
        (when unknown (note unknown :warning)))
      ;; the first page drawn
      (values text (reverse notes)
              (and pixels (decode-pdf-page fd 1 (first pixels) (second pixels) :info info :cancel cancel
                                                                                  :decoder decoder))
              info marks))))

(defun decode-pdf-page (fd page width height &key info cancel (decoder (find-pdf-decoder)))
  "Page PAGE (from 1) of the PDF open as file descriptor (FD), drawn in the
sandbox as large as fits in WIDTH by HEIGHT pixels, as a
TUATARA.FRONTEND:IMAGE; NIL when it could not be drawn, or CANCEL, a cons,
had a true car. INFO, what the :INFO program of DECODER printed, gives the
pages' size; without it the page is drawn WIDTH wide. Waits for the
program: call it from a thread working in the background."
  (let ((spec (getf decoder :page)))
    (when (and spec (eq (tuatara.io:sandbox-status) :ready) (tuatara.io:sandbox-find-program (first spec)))
      (destructuring-bind (across down) (or (page-pixels (or info "") width height) (list width -1))
        (destructuring-bind (program &rest arguments) spec
          (multiple-value-bind (output outcome)
              (tuatara.io:sandbox-run program
                                      (decoder-arguments arguments (list :page (list (princ-to-string page))
                                                                         :width (list (princ-to-string across))
                                                                         :height (list (princ-to-string down))))
                                      :input fd :cancel cancel
                                      ;; its height not known: up to 16 times its width, as a long receipt
                                      :output-limit (+ 4096
                                                       (* 3 across (if (plusp down) down (min 16384 (* 16 across))))))
            (and (eq outcome :done) (decoded-image output))))))))

;;; Pictures: the pixels of an image, made no larger than they are shown

(defparameter *magick-readers* '((:svg . "RSVG"))
  "The readers ImageMagick is told to use for kinds of picture where they are
not the format *IMAGE-FORMATS* names: librsvg itself for a drawing, which
runs no other program.")

(defparameter *picture-filter* '("-filter" "Lanczos")
  "The arguments naming how a picture's pixels are weighed when it is made
smaller. A program left to choose does so by how the picture's colours are kept,
which differs between a picture and a piece cut of it.")

(defparameter *image-decoders*
  (append (mapcar (lambda (program)
                    (list :name "ImageMagick"
                          :program (list* program '(:density :jpeg-hint :layers :input "-auto-orient"
                                                    "-set" "comment" "%wx%h %[colorspace]" "-colorspace" "sRGB"
                                                    :size "-alpha" "on" "-depth" "8" "PAM:-"))
                          :repeats-edges t
                          :jpeg-hint '("-define" "jpeg:size=~dx~d")
                          :readers *magick-readers*
                          :sandbox 'magick-sandbox))
                  '("magick" "convert-im6.q16" "convert-im6.q16hdri"))
          '((:name "GraphicsMagick"
             :program ("gm" "convert" :density :jpeg-hint :limits :input "-auto-orient" "-comment" "%wx%h %r"
                       "-colorspace" "RGB" :size "-depth" "8" "PAM:-")
             :jpeg-hint ("-size" "~dx~d"))))
  "The programs known to turn an image into pixels, the first found used
\(ImageMagick 7's magick, then ImageMagick 6's convert as some systems still
have it, under the same policy, then GraphicsMagick). Each is a list of :NAME,
the package they come in, and :PROGRAM, the program and its arguments. In the
arguments, :INPUT stands for the image on standard input, its format named
\(PNG:-[0], its first frame). The size it has once turned upright, %wx%h, is
written as the comment of the picture made, before that size is changed, with
how its colours are made up (CMYK, which GraphicsMagick calls ColorSeparation).
Those are then made red, green and blue, all that is read of a PAM.
:SIZE stands for how it is made the size asked for: at most so large
\(-resize 640x480>, made no larger than it is), or a part of it cut out
\(PART-CUT-ARGUMENTS), weighed as *PICTURE-FILTER* says; :REPEATS-EDGES is true
for a program that can draw the pixels of a picture's edge again past it.
:DENSITY stands for how finely a drawing (SVG) is drawn before that, -density N,
when asked (nothing otherwise). :LAYERS stands for ImageMagick's word to leave
out the Photoshop layers a TIFF keeps, unless a layer is drawn. :LIMITS stands
for the largest width, height and number of pixels read, for a program with no
policy of its own (GraphicsMagick):
*MAGICK-LARGEST-SIDE*, and the pixels *PICTURE-MEMORY* allows at 32 octets
each. Last, :JPEG-HINT gives, for a JPEG, the arguments of its :JPEG-HINT with
that size. The JPEG is then decoded at the smallest fraction of its size (an
eighth, two eighths...) no smaller than that, from the start, so that a photo
of a hundred megapixels needs little more memory than a small one. It prints
the pixels as a PAM (or PPM) image. :SANDBOX names a function giving what else
the sandbox gives it, as TUATARA.IO:SANDBOX-RUN's :FILES and :ENVIRONMENT.")

(defvar *magick-largest-side* (* 64 1024)
  "The widest and tallest image, in pixels, ImageMagick or GraphicsMagick
reads for a preview; a larger one is refused before its pixels are made.")

(define-setting *picture-memory* (* 4 1024 1024 1024)
  "The most memory the program drawing a large picture is given.
A picture's own size, read from its file, tells how much it needs (about 32
octets a pixel, a hundred-megapixel PNG some 3.9 GB), never less than
*SANDBOX-MEMORY*; one needing more than this is not drawn, and says so. A JPEG
needs little whatever its size, decoded at a fraction of it. A JPEG 2000 or
JPEG XL picture is given time for its size (PICTURE-SECONDS), so this bounds
that too.
- a size: a whole number of octets, or words such as \"8G\"; 4 GB as standard.
- nil: no most; a picture is given what it needs."
  :values (or (member nil) (octets 0 *)))

(defun raf-preview (fd head)
  "The JPEG a Fujifilm raw open as file descriptor (FD), whose first octets
are HEAD, carries of its picture (its header gives where, at octet 84, and
how long, at 88), read with pread; NIL when FD is no such raw or the JPEG
is not where it says."
  (when (and head (tuatara.text:octets-at-p head "FUJIFILMCCD-RAW"))
    (let ((offset (tuatara.text:octets-integer head 84 4 :big-endian t))
          (length (tuatara.text:octets-integer head 88 4 :big-endian t)))
      (when (and offset length (< 0 length (* 64 1024 1024)))
        (let ((jpeg (tuatara.io:read-fd-exactly fd length offset)))
          (and jpeg (tuatara.text:octets-at-p jpeg '(#xFF #xD8 #xFF)) jpeg))))))

(defun tiff-directory-count (fd at big)
  "How many entries the directory at octet AT of the TIFF open as file descriptor (FD) says it
has, its numbers BIG-endian or not; NIL when that cannot be read. An entry takes 12 octets, and where
the next directory is, after the last, 4."
  (let ((octets (tuatara.io:read-fd-exactly fd 2 at)))
    (and octets (tuatara.text:octets-integer octets 0 2 :big-endian big))))

(defun tiff-page-entries (fd head &optional (page 0))
  "The entries, as TUATARA.IO:TIFF-ENTRIES has them, of the directory of PAGE,
from 0, of the TIFF open as file descriptor (FD), whose first octets are HEAD,
each directory on the way read where it stands; the octets of that directory,
and true when its numbers are big-endian. NIL when one cannot be read."
  (let* ((big (/= (aref head 0) 73))
         (at (tuatara.text:octets-integer head 4 4 :big-endian big)))
    (loop for k from 0
          for count = (and at (plusp at) (tiff-directory-count fd at big))
          for directory = (and count (plusp count) (tuatara.io:read-fd-exactly fd (+ 2 (* 12 count)) at))
          while directory
          when (= k page) return (values (tuatara.io:tiff-entries directory :ifd 0 :little (not big)) directory big)
          do (let ((next (tuatara.io:read-fd-exactly fd 4 (+ at 2 (* 12 count)))))
               (setf at (and next (tuatara.text:octets-integer next 0 4 :big-endian big)))))))

(defun tiff-file-size (fd head)
  "The width and height of the first image of the TIFF open as file descriptor
\(FD), whose first octets are HEAD, as two values; NIL when they cannot be read."
  (let* ((entries (tiff-page-entries fd head))
         (width (fourth (assoc 256 entries)))
         (height (fourth (assoc 257 entries))))
    (and width height (values width height))))

(defun tiff-inks-left-out (fd head page)
  "How many inks more than cyan, magenta, yellow and black PAGE, from 0, of the
TIFF open as file descriptor (FD) has, whose first octets are HEAD, which are
not drawn: 0 for a picture of other colours or of another kind, and for one that
cannot be read. What the file says is how opaque each pixel is counts as no ink."
  (or (and head (tuatara.io:tiff-octets-p head)
           (ignoring-errors-reported ("counting the inks of a TIFF")
             (multiple-value-bind (entries directory big) (tiff-page-entries fd head page)
               (destructuring-bind (&optional tag type count (samples 0) where) (assoc 277 entries)
                 (declare (ignore tag count where))
                 ;; SamplesPerPixel is a SHORT; as anything else it is no count to go by
                 (and (eql type 3) (> samples 4) (eql 5 (fourth (assoc 262 entries)))
                      ;; ExtraSamples: 1 and 2 say how opaque
                      (max 0 (- samples 4 (count-if (lambda (kind) (<= 1 kind 2))
                                                    (tiff-value-numbers fd (tuatara.io:fd-size fd) directory big
                                                                        (assoc 338 entries))))))))))
      0))

(defparameter *jpeg-head-read* (* 4 1024 1024)
  "How many octets of a JPEG are read for its size when the first ones hold only
what stands before it (previews, colour profiles, an editor's own data).")

(defun picture-file-size (fd kind head)
  "The width and height in pixels, as two values, that the picture of KIND open
as file descriptor (FD), whose first octets are HEAD, says it has
\(TUATARA.IO:OCTETS-PICTURE-SIZE: 12000 × 9000), not turned upright; NIL when it
says none. A TIFF's first directory and a JPEG's frame header are read where
they stand when that is past HEAD."
  (when head
    (multiple-value-bind (width height) (ignoring-errors-reported ("reading the size of a picture")
                                          (tuatara.io:octets-picture-size head))
      (cond (width (values width height))
            ((tuatara.io:tiff-octets-p head) (tiff-file-size fd head))
            ((and (eq kind :jpeg) (> (or (tuatara.io:fd-size fd) 0) (length head)))
             (ignoring-errors-reported ("reading the size of a JPEG")
               (tuatara.io:octets-picture-size
                (tuatara.io:read-fd-start fd "the picture" (tuatara.io:fd-size fd) *jpeg-head-read*))))))))

(defun octets-kind-of-file (fd octets)
  "What the file open as file descriptor (FD) is by its first OCTETS, as two
values, the words and the keyword of TUATARA.IO:OCTETS-KIND, a TIFF's size
read where its first directory stands when that is past them
(TIFF-FILE-SIZE)."
  (multiple-value-bind (words kind) (tuatara.io:octets-kind octets)
    (if (and (eq kind :tiff) (not (search "×" words)))
        (multiple-value-bind (width height) (ignoring-errors-reported ("reading the size of a TIFF")
                                              (tiff-file-size fd octets))
          (values (if width (format nil "~a, ~a" words (tuatara.io:size-words width height)) words) kind))
        (values words kind))))

(defun picture-memory (kind pixels octets &optional (channels 0))
  "The memory the program drawing a picture of KIND of PIXELS pixels (NIL: not
known; for a JPEG of KIND NIL, those it is decoded to, JPEG-SHRINK), its file
OCTETS long, is given. It is *SANDBOX-MEMORY*, or what a large
one needs, its file read whole first, and four octets a pixel more for each of
its CHANNELS that its decoder keeps apart (a JPEG 2000 picture's components, a
JPEG XL picture's channels). For a JPEG it is the first, decoded at a fraction
of its size. For a camera's raw it is what its file's size calls for, developed
whole, up to *PICTURE-MEMORY*."
  (cond ((eq kind :raw)
         ;; its size not in its first octets (they hold a thumbnail's): reckoned from its file's
         (let ((need (+ (* 1024 1024 1024) (* 64 (or octets 0)))))
           (max (or tuatara-user:*sandbox-memory* 0) (if *picture-memory* (min need *picture-memory*) need))))
        ((and pixels (not (eq kind :jpeg)))
         (max (or tuatara-user:*sandbox-memory* 0)
              (+ (* 512 1024 1024) (* (+ 32 (* 4 channels)) pixels) (or octets 0))))
        (t tuatara-user:*sandbox-memory*)))

(defparameter *pictures-sized-first* '(:jp2 :j2k :jxl)
  "The kinds of picture drawn only when their header, read before anything of
them is decoded (CODED-PICTURE-HEADER), gives their size, and that size is
within what *PICTURE-MEMORY* allows: JPEG 2000 and JPEG XL.")

(defparameter *picture-seconds-per-megapixel* 3/2
  "The seconds, beyond *SANDBOX-SECONDS*, the program drawing a JPEG 2000 or
JPEG XL picture is given for each megapixel its header claims (PICTURE-SECONDS):
a picture of 20 megapixels is given 40 seconds, *SANDBOX-SECONDS* at 10. The
time so grows only as far as the largest picture *PICTURE-MEMORY* lets be
drawn: 138 seconds for one of three components and 85 megapixels, the
largest 4 GB allows.")

(defun picture-seconds (pixels)
  "The seconds, of the clock and of the processor, the program drawing a JPEG
2000 or JPEG XL picture of PIXELS pixels is given: *SANDBOX-SECONDS* and
*PICTURE-SECONDS-PER-MEGAPIXEL* for each megapixel; NIL when
*SANDBOX-SECONDS* is NIL, no limit. A picture larger than *PICTURE-MEMORY*
allows is never drawn, which bounds the time."
  (let ((base tuatara-user:*sandbox-seconds*))
    (when base
      (ceiling (+ base (* *picture-seconds-per-megapixel* (/ pixels 1000000)))))))

(defun coded-picture-header (fd head kind)
  "What the JPEG 2000 or JPEG XL picture of KIND (:jp2 or :j2k, either taken
for both, or :jxl) open as file descriptor (FD), whose first octets are HEAD,
says of itself in its header (TUATARA.IO:J2K-HEADER,
TUATARA.IO:JXL-FILE-HEADER). A file kept in boxes is read from FD where its
codestream begins when that is past HEAD. NIL when its header does not say, or
for another kind."
  (let* ((size (tuatara.io:fd-size fd))
         (read (lambda (at count)
                 (let ((count (and size (min count (- size at)))))
                   (and count (plusp count) (tuatara.io:read-fd-exactly fd count at))))))
    (case kind
      (:jxl (or (tuatara.io:jxl-file-header head)
                (tuatara.io:jxl-file-header head :read read)))
      ((:jp2 :j2k)
       (if (tuatara.text:octets-at-p head '(#xFF #x4F #xFF #x51))
           (tuatara.io:j2k-header head)
           (or (tuatara.io:jp2-header head)
               (let* ((start (tuatara.io:box-contents-start head '("jp2c") :read read))
                      (codestream (and start (funcall read start 65536))))
                 (and codestream (tuatara.io:j2k-header codestream)))))))))

(defun coded-picture-refusal (kind header)
  "Why the JPEG 2000 or JPEG XL picture of KIND whose header
\(CODED-PICTURE-HEADER) is HEADER is not drawn before anything of it is
decoded, in words: no size in its header, or a header no such picture has
\(more tiles or bits than JPEG 2000 allows); NIL when it may be drawn."
  (cond ((not (member kind *pictures-sized-first*)) nil)
        ((null header) "its header gives no size, or is damaged")
        ((and (getf header :tiles) (> (getf header :tiles) 65535))
         (format nil "its header is damaged (~:d tiles, more than JPEG 2000 allows)" (getf header :tiles)))
        ((and (getf header :precision) (> (getf header :precision) 38))
         (format nil "its header is damaged (~d-bit samples, more than JPEG 2000 allows)" (getf header :precision)))))

(defvar *large-picture-turn* (sb-thread:make-semaphore :count 1 :name "tuatara large picture")
  "Held while a large picture is drawn, one given more memory than
*SANDBOX-MEMORY*, so that one such picture is drawn at a time.")

(defun call-in-picture-turn (large cancel function)
  "Call FUNCTION and return what it returns; when LARGE, only once no other
large picture is being drawn (*LARGE-PICTURE-TURN*). NIL, :CANCELLED when
CANCEL, a cons, has its car turn true while it waits."
  (if large
      (loop (when (and cancel (car cancel)) (return (values nil :cancelled nil)))
            (when (sb-thread:wait-on-semaphore *large-picture-turn* :timeout 1/10)
              (return (unwind-protect (funcall function)
                        (sb-thread:signal-semaphore *large-picture-turn*)))))
      (funcall function)))

(defparameter *magick-inner-readers* '("PSD")
  "The readers ImageMagick, shut in, may use besides those of *IMAGE-FORMATS*
when it draws a Photoshop layer a TIFF keeps (inner-pictures.lisp), which PSD
reads; never for any other picture. A Photoshop file itself is not drawn.")

(defparameter *magick-format-modules* '(("ICO" . "ICON") ("PAM" . "PNM"))
  "ImageMagick's modules for the formats Tuatara names, where the module's name
is not the format's. A policy allows a format only with its module as well.")

(defparameter *magick-policy-path* "/etc/tuatara/ImageMagick/policy.xml"
  "Where ImageMagick, shut in, finds the policy Tuatara gives it (MAGICK-SANDBOX).")

(defparameter *magick-policy-mark* "tuatara-policy"
  "The name of a resource limit Tuatara's policy for ImageMagick holds, one no
program asks for: ImageMagick's list of a policy file that holds it is of
Tuatara's (MAGICK-POLICY-CHECK). A limit, as ImageMagick 7.1.2.36 lists nothing
else of a policy; the last of its lines, so that the others were read.")

(defun magick-policy (memory &key layer)
  "The text of the policy Tuatara gives ImageMagick (MAGICK-SANDBOX), MEMORY
the octets the program is given (NIL: no limit), its own limits for memory,
mapped memory and disk set to that, marked as Tuatara's
\(*MAGICK-POLICY-MARK*); with LAYER, for drawing a Photoshop layer a TIFF
keeps, the readers of *MAGICK-INNER-READERS* allowed too."
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<policymap>
  <policy domain=\"resource\" name=\"width\" value=\"~a\"/>
  <policy domain=\"resource\" name=\"height\" value=\"~:*~a\"/>
  <policy domain=\"resource\" name=\"list-length\" value=\"128\"/>
  <policy domain=\"resource\" name=\"thread\" value=\"2\"/>~@[
  <policy domain=\"resource\" name=\"memory\" value=\"~dMiB\"/>
  <policy domain=\"resource\" name=\"map\" value=\"~:*~dMiB\"/>
  <policy domain=\"resource\" name=\"disk\" value=\"~:*~dMiB\"/>~]
  <policy domain=\"delegate\" rights=\"none\" pattern=\"*\"/>
  <policy domain=\"filter\" rights=\"none\" pattern=\"*\"/>
  <policy domain=\"path\" rights=\"none\" pattern=\"@*\"/>
  <policy domain=\"coder\" rights=\"none\" pattern=\"*\"/>
  <policy domain=\"coder\" rights=\"read\" pattern=\"{~{~a~^,~}}\"/>
  <policy domain=\"coder\" rights=\"write\" pattern=\"PAM\"/>
  <policy domain=\"coder\" rights=\"write\" pattern=\"~a\"/>
  <policy domain=\"resource\" name=\"~a\" value=\"1\"/>
</policymap>
" *magick-largest-side* (and memory (max 1 (floor memory (* 1024 1024))))
          (let ((readers (append (mapcar #'cdr *image-formats*) (mapcar #'cdr *magick-readers*)
                                 (and layer *magick-inner-readers*))))
            (append readers (loop for (format . module) in *magick-format-modules*
                                  when (member format readers :test #'string=) collect module)))
          (cdr (assoc "PAM" *magick-format-modules* :test #'string=))
          *magick-policy-mark*))

(defparameter *magick-home-policy-path* "~/.config/ImageMagick/policy.xml"
  "Where ImageMagick reads a policy in its home directory, given Tuatara's
there too (MAGICK-SANDBOX).")

(defun magick-sandbox (&key memory overlays layer)
  "What the sandbox gives ImageMagick: a policy of its own (MAGICK-POLICY,
MEMORY the octets it is given) at *MAGICK-POLICY-PATH*, through
MAGICK_CONFIGURE_PATH, and the same policy in its home directory
\(*MAGICK-HOME-POLICY-PATH*) and in place of each of OVERLAYS, the other policy
files it reads (MAGICK-POLICY-OVERLAYS). Each is a new file: one there already
refuses the run. The policy reads only the formats of *IMAGE-FORMATS* (and
*MAGICK-INNER-READERS* with LAYER, for drawing a Photoshop layer a TIFF keeps)
and writes only PAM pixels. The copy in its home directory is read last, and
the last rule on a format holds: a policy file read without being listed, and
not among OVERLAYS, loosens nothing. It allows no program started \(delegates), no
filters and no file named by @. It allows no image wider or taller than
*MAGICK-LARGEST-SIDE*, two threads at most, and no more memory than it is
given."
  (let ((policy (magick-policy memory :layer layer)))
    (list :files (mapcar (lambda (path) (cons path policy))
                         (list* *magick-policy-path* *magick-home-policy-path* overlays))
          :environment '(("MAGICK_CONFIGURE_PATH" "/etc/tuatara/ImageMagick")))))

(defvar *magick-checked* (make-hash-table :test 'equal :synchronized t)
  "What was found of each decoding program by running it shut in, by what is
asked and the program's path, with the stamp of its file then: the policy
files it reads (MAGICK-POLICY-OVERLAYS), the formats it reads
\(IMAGE-READERS-MISSING). Asked again once the program's file changes.")

(defun decoder-words-before-keywords (decoder)
  "The program of DECODER and the arguments before the first keyword, as it
is run for anything but a picture (-list format)."
  (loop for word in (getf decoder :program) until (keywordp word) collect word))

(defun magick-checked (decoder what function &key (keep (constantly t)))
  "What FUNCTION, a function of no arguments running DECODER's program, gives,
kept in *MAGICK-CHECKED* under WHAT, the program's path and the arguments it
is run with, while the program's file is unchanged; NIL when the program is
not found. What KEEP, a function of it, is false of is not kept."
  (let* ((path (tuatara.io:sandbox-find-program (first (decoder-words-before-keywords decoder))))
         (stamp (and path (tuatara.io:path-stamp path :failure nil)))
         (key (list* what path (rest (decoder-words-before-keywords decoder))))
         (known (and path (gethash key *magick-checked*))))
    (when path
      (if (and known (equalp (car known) stamp))
          (cdr known)
          (let ((value (funcall function)))
            (when (funcall keep value)
              (setf (gethash key *magick-checked*) (cons stamp value)))
            value)))))

(defun magick-policy-sections (lines)
  "The policy files ImageMagick's -list policy LINES name, each (PATH . LINES)
with the lines that follow it, a run of slashes in a path made one;
[built-in] among them."
  (let ((sections '()))
    (dolist (line lines (nreverse sections))
      (let ((line (string-trim '(#\Space #\Tab #\Return) line)))
        (if (uiop:string-prefix-p "Path: " line)
            (push (list (cl-ppcre:regex-replace-all "/+" (subseq line 6) "/")) sections)
            (when sections (push line (cdr (first sections)))))))))

(defun magick-list (decoder what &rest sandbox)
  "What DECODER's program lists of WHAT (-list WHAT: policy, configure,
format), run in the sandbox with SANDBOX, more arguments of
TUATARA.IO:SANDBOX-RUN, as three values: its lines, or NIL when it could not
list them; the outcome of the run; and what it said."
  (let ((words (decoder-words-before-keywords decoder)))
    (multiple-value-bind (output outcome said)
        (apply #'tuatara.io:sandbox-run (first words) (append (rest words) (list "-list" what))
               :output-limit (* 1024 1024) sandbox)
      (values (and (eq outcome :done)
                   (uiop:split-string (tuatara.text:lenient-string output) :separator '(#\Newline)))
              outcome said))))

(defun magick-policy-listed (decoder overlays)
  "The policy files DECODER's program, shut in with Tuatara's policy and
OVERLAYS given it (MAGICK-SANDBOX), lists (-list policy), as
MAGICK-POLICY-SECTIONS gives them; NIL and why not, in words, when it
cannot list them."
  (multiple-value-bind (lines outcome said) (apply #'magick-list decoder "policy" (magick-sandbox :overlays overlays))
    (if (eq outcome :done)
        (magick-policy-sections lines)
        (values nil (format nil "its policies could not be listed: ~a"
                            (sandbox-outcome-words outcome said
                                                   :label (first (decoder-words-before-keywords decoder))))))))

(defun magick-policy-places (paths)
  "PATHS, policy files a program reads, as the files to put Tuatara's in place
of: each where it really is, every link followed, and once; a directory left
out, as no program reads a policy from one."
  (remove-duplicates (loop for path in paths
                           for place = (tuatara.io:real-path-so-far path)
                           unless (eq :directory (tuatara.io:path-kind place)) collect place)
                     :test #'string= :from-end t))

(defun magick-configure-policies (decoder)
  "The policy files in the directories DECODER's program was built to read its
configuration from, as its -list configure names them: the one in its
CONFIGURE_PATH when that directory is there or can be made here, the file there
or not; and those that are there in the others, which the program may read
without listing them. A directory that is neither there nor can be made gets
none, as no policy can be put there for it to read. NIL and why not, in words,
when the program cannot list them."
  (multiple-value-bind (lines outcome said) (magick-list decoder "configure")
    (if (eq outcome :done)
        (loop for line in lines
              for (name) = (tuatara.text:split-words line)
              for value = (and name (string-trim " " (subseq line (+ (search name line) (length name)))))
              for directory = (and value (uiop:string-prefix-p "/" value) (string-right-trim "/" value))
              for policy = (and directory (concatenate 'string directory "/policy.xml"))
              when (and policy
                        (cond ((string= name "CONFIGURE_PATH")
                               (or (eq :directory (tuatara.io:path-kind directory))
                                   (tuatara.io:writable-p (tuatara.io:parent-path directory) :wait nil)))
                              ((member name '("SHARE_PATH" "SHAREARCH_PATH" "DOCUMENTATION_PATH") :test #'string=)
                               (tuatara.io:path-kind policy))))
                collect policy)
        (values nil (format nil "where it reads its policies could not be listed: ~a"
                            (sandbox-outcome-words outcome said
                                                   :label (first (decoder-words-before-keywords decoder))))))))

(defun magick-policy-unlike (sections)
  "The path of a policy file that SECTIONS, as MAGICK-POLICY-SECTIONS gives
them, does not show to hold Tuatara's policy: one listed without
*MAGICK-POLICY-MARK*, or one of Tuatara's own two, the first and the last the
program reads, not listed at all; NIL when every one holds it."
  (flet ((marked-p (section)
           (member (format nil "name: ~a" *magick-policy-mark*) (rest section) :test #'string=)))
    (or (first (find-if (lambda (section) (and (uiop:string-prefix-p "/" (first section)) (not (marked-p section))))
                        sections))
        ;; the one in its home directory, wherever that is
        (find-if-not (lambda (path) (find (string-left-trim "~" path) sections
                                          :key #'first
                                          :test (lambda (end where) (uiop:string-suffix-p where end))))
                     (list *magick-policy-path* *magick-home-policy-path*)))))

(defun magick-policy-check (decoder)
  "The policy files besides Tuatara's own DECODER's program reads, as a list
of the paths and NIL, or of NIL and why it is not to be run, in words: it
cannot list them, or its list, Tuatara's policy given in the place of each,
does not show that they all hold it (MAGICK-POLICY-UNLIKE). Every policy file
it lists is among them but Tuatara's own at *MAGICK-POLICY-PATH* and those in
its own scratch /tmp, which hold only what Tuatara writes there
\(MAGICK-SANDBOX), whatever they hold; so are those in the directories it was
built to read its configuration from (MAGICK-CONFIGURE-POLICIES)."
  (flet ((refused (why) (return-from magick-policy-check (list nil why)))
         (listed (overlays)
           (multiple-value-bind (sections why) (magick-policy-listed decoder overlays)
             (when why (return-from magick-policy-check (list nil why)))
             sections)))
    (multiple-value-bind (built why) (magick-configure-policies decoder)
      (when why (refused why))
      (let* ((places (magick-policy-places built))
             (others (loop for (where) in (listed places)
                           when (and (uiop:string-prefix-p "/" where)
                                     (string/= where *magick-policy-path*)
                                     (not (uiop:string-prefix-p "/tmp/" where)))
                             collect where))
             (overlays (magick-policy-places (append places others)))
             (unlike (magick-policy-unlike (listed overlays))))
        (when unlike
          (refused (format nil "not run, as it does not confirm that it keeps to Tuatara's safety rules ~
                                (its list of ~a lacks them)" unlike)))
        (list overlays nil)))))

(defun magick-policy-overlays (decoder)
  "The policy files besides Tuatara's own that DECODER's program, shut in,
reads (its -list policy), each given Tuatara's policy in its place
\(MAGICK-SANDBOX) and checked to hold it then (MAGICK-POLICY-CHECK), as two
values: the paths, and NIL or why the program is not to be run, in words.
Found once for each program file (MAGICK-CHECKED); a refusal is not kept, as
what brought it may pass."
  (let ((found (magick-checked decoder :policy (lambda () (magick-policy-check decoder))
                               :keep (lambda (found) (null (second found))))))
    (values (first found) (second found))))

(defparameter *image-formats*
  '((:png . "PNG") (:jpeg . "JPEG") (:gif . "GIF") (:webp . "WEBP") (:bmp . "BMP") (:tiff . "TIFF") (:raw . "DNG")
    (:ico . "ICO") (:heif . "HEIC") (:avif . "AVIF") (:svg . "SVG") (:jp2 . "JP2") (:j2k . "J2K") (:jxl . "JXL"))
  "The kinds of image (TUATARA.IO:OCTETS-KIND's keywords) turned into pixels
for a preview, each with the name of its format that the decoding program is
told, so that it reads the file as that and nothing else. A camera's raw is
developed by ImageMagick's LibRaw reader (DNG), whatever its maker. A JPEG 2000
file or codestream is read by its OpenJPEG reader, a JPEG XL one by its libjxl
reader.")

(defparameter *image-format-libraries*
  '((:jpeg "libjpeg" "libjpeg-turbo") (:tiff "libtiff" "libtiff") (:webp "libwebp" "libwebp")
    (:heif "libheif" "libheif") (:avif "libheif" "libheif") (:svg "librsvg" "librsvg") (:raw "LibRaw" "libraw")
    (:jp2 "OpenJPEG" "openjpeg2") (:j2k "OpenJPEG" "openjpeg2") (:jxl "libjxl" "libjxl"))
  "For the kinds of *IMAGE-FORMATS* that the decoding program reads only with
a library of their own, each (KIND LIBRARY ARCH): the library's name, said
when a picture is not shown for the want of it, and Arch's package of it,
which Arch's ImageMagick leaves to be installed beside it (*OUTSIDE-PROGRAMS*
names them all).")

(defun find-image-decoder ()
  "The first of *IMAGE-DECODERS* whose program the sandbox finds, or NIL."
  (find-if (lambda (decoder) (tuatara.io:sandbox-find-program (first (getf decoder :program)))) *image-decoders*))

(defun decoder-format (decoder kind)
  "The name of the format DECODER's program is told to read a picture of KIND
as: its own reader for that kind (:READERS), else the format *IMAGE-FORMATS*
names."
  (cdr (or (assoc kind (getf decoder :readers)) (assoc kind *image-formats*))))

(defun image-readers-missing (decoder)
  "The kinds of *IMAGE-FORMATS* the program of DECODER cannot read here, by
what it lists of the formats it reads (-list format), run in the sandbox
once for each program file (MAGICK-CHECKED); NIL when it reads them all, or
when the sandbox cannot run it."
  (when (eq (tuatara.io:sandbox-status) :ready)
    (let ((listed (magick-checked
                   decoder :formats
                   (lambda ()
                     (multiple-value-bind (lines outcome) (magick-list decoder "format")
                       (if (eq outcome :done)
                           (loop for line in lines
                                 for word = (first (tuatara.text:split-words line))
                                 when word collect (string-right-trim "*" word))
                           :unlisted))))))
      (unless (member listed '(nil :unlisted))
        (loop for (kind) in *image-formats*
              unless (member (decoder-format decoder kind) listed :test #'string-equal) collect kind)))))

(defparameter *test-picture*
  (make-array 69 :element-type '(unsigned-byte 8)
              :initial-contents
              '(137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 2 0 0 0 144 119 83 222 0
                         0 0 12 73 68 65 84 120 218 99 208 9 105 1 0 1 180 1 5 114 122 106 175 0 0 0 0 73 69 78
                         68 174 66 96 130))
  "A PNG picture of one pixel, its colour #2c5484: M-x self-check has it
drawn, to see that pictures are (TEST-PICTURE-WORDS).")

(defun picture-not-shown-words (notes)
  "Why a picture is not shown, from NOTES as DECODE-IMAGE gives them: the
reason alone, in words, or NIL when they give none."
  (loop with mark = ", not shown: "
        for (words) in notes
        when (uiop:string-prefix-p mark words) return (subseq words (length mark))))

(defun test-picture-words ()
  "What came of having *TEST-PICTURE* drawn as any picture is, in words: that
it was, or why not. Waits for the program."
  (multiple-value-bind (image notes) (decode-picture *test-picture* :png 1 1)
    (if image
        "a test picture was drawn"
        (format nil "a test picture was not drawn: ~a" (or (picture-not-shown-words notes) "stopped")))))

(defun image-decoder-words ()
  "What turns images into pixels here, as M-x self-check says it, with the
kinds of picture it has no reader for (IMAGE-READERS-MISSING) and the
library each needs, and whether it draws one (TEST-PICTURE-WORDS); and, for a program with no policy of its own
\(GraphicsMagick), that it reads every format it knows, held only to a size."
  (let ((decoder (find-image-decoder)))
    (if decoder
        (format nil
                "pictures by ~a (~a~:[, no policy of formats: it reads every format it knows~;~])~
                 ~@[, without readers for ~{~a~^, ~}~]; ~a"
                (first (getf decoder :program))
                (getf decoder :name)
                (not (member :limits (getf decoder :program)))
                (mapcar (lambda (kind)
                          (format nil
                                  "~a~@[ (~a)~]"
                                  (cdr (assoc kind *image-formats*))
                                  (second (assoc kind *image-format-libraries*))))
                        (image-readers-missing decoder))
                (test-picture-words))
        (format nil "pictures by none of ~{~a~^, ~}: ~a, or ~{~a~^ or ~}"
                (mapcar (lambda (d) (first (getf d :program))) *image-decoders*)
                (outside-program-install-words :pictures)
                (remove (getf (outside-program :pictures) :name) (mapcar (lambda (d) (getf d :name)) *image-decoders*)
                        :test #'string=)))))

(set-self-check-words :image 'image-decoder-words)

(defun noted-size (line)
  "What LINE, the comment of a picture made by one of *IMAGE-DECODERS*, says of
the picture there was, \"#1200x900 CMYK\", as two values: its size, (WIDTH
HEIGHT), and how its colours were made up, NIL when that is not said; NIL for
any other line."
  (cl-ppcre:register-groups-bind (width height colours) ("^#(\\d{1,9})x(\\d{1,9})(?: (\\w+))?$" line)
    (let ((width (parse-integer width)) (height (parse-integer height)))
      (and (plusp width) (plusp height) (values (list width height) colours)))))

(defun decoded-image (octets)
  "The picture OCTETS hold as a PAM image (P7) of 3 or 4 channels, or of 1 or 2
\(grey, grey and alpha, made 3 and 4: a black-and-white photo), or a PPM (P6),
8 bits to a channel, as a TUATARA.FRONTEND:IMAGE; NIL when they hold anything
else, or fewer pixels than they say. The second value is the size the program
noted in a PAM image's comment that the picture had before it was made this
size, (WIDTH HEIGHT), or NIL."
  (let ((at 0) (length (length octets)))
    (labels ((line ()
               (let ((end (position 10 octets :start at :end (min length (+ at 80)))))
                 (when end
                   (prog1 (tuatara.text:octets-latin-1 octets :start at :end end) (setf at (1+ end))))))
             (field (line name)
               (and line (uiop:string-prefix-p name line)
                    (whole-number line :start (length name))))
             (image (width height channels)
               (let ((count (and width height channels (* width height channels))))
                 (when (and count (< 0 width 16385) (< 0 height 16385) (member channels '(1 2 3 4))
                            (<= (+ at count) length))
                   (if (<= channels 2)
                       ;; grey made the three colours alike, its alpha kept
                       (let ((pixels (make-array (* width height (+ 2 channels)) :element-type '(unsigned-byte 8))))
                         (loop for from from at below (+ at count) by channels
                               for to from 0 by (+ 2 channels)
                               do (let ((grey (aref octets from)))
                                    (setf (aref pixels to) grey (aref pixels (+ to 1)) grey (aref pixels (+ to 2)) grey)
                                    (when (= channels 2) (setf (aref pixels (+ to 3)) (aref octets (1+ from))))))
                         (tuatara.frontend:make-image width height (+ 2 channels) pixels))
                       (tuatara.frontend:make-image width height channels (subseq octets at (+ at count))))))))
      (let ((magic (line)))
        (cond ((equal magic "P7")
               (let (width height depth maxval noted colours)
                 (loop for line = (line)
                       while (and line (not (equal line "ENDHDR")))
                       do (unless noted (setf (values noted colours) (noted-size line)))
                          ;; inks: not red, green and blue, whatever their number
                          (when (uiop:string-prefix-p "TUPLTYPE CMYK" line) (return-from decoded-image nil))
                          (setf width (or (field line "WIDTH ") width)
                                height (or (field line "HEIGHT ") height)
                                depth (or (field line "DEPTH ") depth)
                                maxval (or (field line "MAXVAL ") maxval))
                       finally (unless line (return-from decoded-image nil)))
                 (and (eql maxval 255) (values (image width height depth) noted colours))))
              ((equal magic "P6")
               (let* ((size (line)) (maxval (line))
                      (numbers (and size (handler-case (mapcar #'parse-integer (uiop:split-string size))
                                           (parse-error () nil)))))
                 ;; a size line of two numbers alone, else no picture
                 (and (= (length numbers) 2) (equal maxval "255") (image (first numbers) (second numbers) 3)))))))))

(defun picture-refusal (kind header pixels memory decoder policy-refusal)
  "Why a picture of KIND is not drawn before its program runs, in words, or
NIL when it may be: its HEADER damaged or giving no size
\(CODED-PICTURE-REFUSAL), the MEMORY drawing its PIXELS would take past
*PICTURE-MEMORY*, or POLICY-REFUSAL, why DECODER's program is not to be run
\(MAGICK-POLICY-OVERLAYS)."
  (cond ((coded-picture-refusal kind header))
        ((and memory *picture-memory* (> memory *picture-memory*))
         (format nil "~:[it~;~:*~,1f megapixels~] would take ~a to draw, more than *picture-memory* allows (~a)"
                 (and pixels (/ pixels 1d6)) (octets-words memory) (octets-words *picture-memory*)))
        (policy-refusal (format nil "~a: ~a" (first (getf decoder :program)) policy-refusal))))

(define-record (picture-part (:constructor make-picture-part (own-width own-height width height x y scale))
                             (:copier nil))
  "A part of a picture to draw (DECODE-IMAGE): the picture, upright, is OWN-WIDTH
by OWN-HEIGHT pixels, and the part is cut from X and Y of it made WIDTH by
HEIGHT (MADE-SIZE), a pixel of it SCALE of the screen's (DRAWABLE-SCALE)."
  (own-width 1 :read-only t :documentation "The width in pixels of the whole picture PICTURE-PART is of, upright.")
  (own-height 1 :read-only t :documentation "The height in pixels of the whole picture PICTURE-PART is of, upright.")
  (width 1 :read-only t :documentation "The width in pixels the whole picture would have at the size PICTURE-PART is
drawn at.")
  (height 1 :read-only t :documentation "The height in pixels the whole picture would have at the size PICTURE-PART is
drawn at.")
  (x 0 :read-only t :documentation "Where PICTURE-PART begins from the left, in pixels at the size it is drawn at.")
  (y 0 :read-only t :documentation "Where PICTURE-PART begins from the top, in pixels at the size it is drawn at.")
  (scale 1 :read-only t :documentation "How many pixels, each way, a pixel of the picture takes in PICTURE-PART."))

(defparameter *scale-steps* 256
  "The most pixels of a picture that a whole number of pixels stands for, each
way, when it is drawn smaller (DRAWABLE-SCALE): what is cut for a part of it
begins and ends at as many. More of them come nearer the size asked for, and
have more cut round each part.")

(defun drawable-scale (scale)
  "SCALE, how many pixels, each way, a pixel of a picture is to take, as it is
drawn: itself when it makes the picture no smaller, else the largest fraction no
larger than it whose denominator is no more than *SCALE-STEPS*. So many pixels
of the picture are then a whole number of pixels, whatever the picture's size,
and any part of it can be drawn without the rest (PART-ALONG)."
  (cond ((>= scale 1) scale)
        ((< (* scale *scale-steps*) 1) (/ 1 (ceiling 1 scale)))
        (t (let ((scale (rational scale)))
             ;; between two neighbouring fractions the next is that of their sums
             (loop with low-over = 0 and low-under = 1 and high-over = 1 and high-under = 1
                   for over = (+ low-over high-over) and under = (+ low-under high-under)
                   while (<= under *scale-steps*)
                   do (if (<= over (* scale under))
                          (setf low-over over low-under under)
                          (setf high-over over high-under under))
                   finally (return (/ low-over low-under)))))))

(defun made-size (own scale)
  "How many pixels long OWN pixels of a picture are made at SCALE, as
DRAWABLE-SCALE gives it: made smaller, the last may stand for less of the
picture than the others."
  (max 1 (if (< scale 1) (ceiling (* own scale)) (round (* own scale)))))

(defun jpeg-shrink (part octets)
  "How many times smaller each way than it is a JPEG, OCTETS long, is decoded
to draw PART of it, as two values: 1, 2, 4 or 8, the most that keeps every
detail PART shows, and the least that *PICTURE-MEMORY* has room for; the second
is the larger where memory, not the size drawn, decides."
  (let ((width (picture-part-own-width part)) (height (picture-part-own-height part)))
    (values (or (find-if (lambda (shrink) (<= (* shrink (picture-part-scale part)) 1)) '(8 4 2)) 1)
            (or (find-if (lambda (shrink)
                           (or (null *picture-memory*)
                               (<= (picture-memory nil (ceiling (* width height) (* shrink shrink)) octets)
                                   *picture-memory*)))
                         '(1 2 4))
                8))))

(defun source-pixel (own size at)
  "Which pixel, from 0, of a row or column of OWN pixels is shown at pixel AT
of it made SIZE pixels long, larger, its pixels shown larger and no colour
made up between them: the one under the middle of AT, the earlier of two that
meet there, as ImageMagick's -sample has it for the whole picture."
  (min (1- own) (floor (1- (* (1+ (* 2 at)) own)) (* 2 size))))

(define-record (part-span (:constructor make-part-span (from count past made at length)) (:copier nil))
  "What is cut of a picture's rows or columns for a part of it, or for one of
two pieces the part is joined of (PART-ALONG): COUNT of them from FROM, the last
again PAST times, made MADE, of which LENGTH from AT are kept."
  (from 0 :read-only t :documentation "The first row or column cut.")
  (count 0 :read-only t :documentation "How many rows or columns are cut.")
  (past 0 :read-only t :documentation "How many times the picture's last row or column is drawn again past it.")
  (made 0 :read-only t :documentation "How many those are made.")
  (at 0 :read-only t :documentation "The first of what is made that is kept.")
  (length 0 :read-only t :documentation "How many of what is made are kept."))

(defun part-along (own start length scale repeats-edges)
  "What is cut of a row or column of OWN pixels of a picture made smaller, by
SCALE (DRAWABLE-SCALE), for LENGTH pixels from START of it: one PART-SPAN, or
two, joined. Each begins and ends where a pixel of the picture and one of it
made smaller begin together, past its edge if need be, so that every pixel comes
out as when the whole picture is made smaller at once; a little is cut round
what is kept for the colours of its edges. REPEATS-EDGES is as *IMAGE-DECODERS*
has it: what a program that cannot draws at the picture's end lies less than a pixel
from its place."
  (let* ((step (denominator scale)) (made (numerator scale))
         ;; what a pixel's colour is made of reaches three of its own size away
         (spare (if (= scale 1) 0 4))
         (end (+ start length))
         (from (max 0 (floor (- start spare) made)))
         (to (min (ceiling own step) (ceiling (+ end spare) made)))
         (whole (floor own step))
         ;; as far as the whole steps alone give the colours
         (rim (- (* whole made) spare))
         (tail (max 0 (floor (- rim spare) made))))
    (flet ((cut (from to start length)
             (let* ((past (max 0 (- (* to step) own)))
                    (short (if repeats-edges 0 (floor (* past scale)))))
               (make-part-span (* from step) (- (* (- to from) step) past) (if repeats-edges past 0)
                               (- (* (- to from) made) short) (- start (* from made)) length))))
      (cond ((or (<= to whole) (<= tail from) (not repeats-edges)) (list (cut from to start length)))
            ((<= end rim) (list (cut from whole start length)))
            ;; the edge drawn again needs a copy of what it is joined to: only the last few steps have one made
            (t (list (cut from whole start (- rim start)) (cut tail to rim (- end rim))))))))

(define-record (part-cut (:constructor make-part-cut (own-width own-height larger columns rows)) (:copier nil))
  "How a PICTURE-PART is cut out of its picture, decoded OWN-WIDTH by
OWN-HEIGHT pixels: the COLUMNS and the ROWS cut, PART-SPANs, joined from the
left and the top; LARGER when the pixels cut are made larger here, not by the
program."
  (own-width 0 :read-only t :documentation "The width of the picture as decoded.")
  (own-height 0 :read-only t :documentation "The height of the picture as decoded.")
  (larger nil :read-only t :documentation "True when the picture is shown larger than it is decoded.")
  (columns '() :read-only t :documentation "The columns of pixels cut, one PART-SPAN or two.")
  (rows '() :read-only t :documentation "The rows of pixels cut, one PART-SPAN or two."))

(defun picture-part-cut (part width height shrink repeats-edges)
  "The PART-CUT for PART, WIDTH by HEIGHT pixels, of a picture decoded SHRINK
times smaller each way than it is, by a program with REPEATS-EDGES as
*IMAGE-DECODERS* has it."
  (let* ((own-width (ceiling (picture-part-own-width part) shrink))
         (own-height (ceiling (picture-part-own-height part) shrink))
         (scale (* shrink (picture-part-scale part)))
         (larger (> scale 1)))
    (flet ((along (own size start length)
             (if larger
                 ;; its pixels are made larger here (PART-MADE-LARGER)
                 (let* ((from (source-pixel own size start))
                        (count (- (1+ (source-pixel own size (+ start length -1))) from)))
                   (list (make-part-span from count 0 count 0 count)))
                 (part-along own start length scale repeats-edges))))
      (make-part-cut own-width own-height larger
                     (along own-width (picture-part-width part) (picture-part-x part) width)
                     (along own-height (picture-part-height part) (picture-part-y part) height)))))

(defun part-cut-size (cut)
  "The width and height, a list, of the picture a program gives for CUT, a
PART-CUT."
  (flet ((along (spans) (reduce #'+ spans :key #'part-span-length)))
    (list (along (part-cut-columns cut)) (along (part-cut-rows cut)))))

(defun piece-cut-arguments (column row own-width own-height)
  "The arguments that have a program cut what COLUMN and ROW, PART-SPANs, say of
the picture it has read, OWN-WIDTH by OWN-HEIGHT pixels, as two lists: those that
cut it out, and those that make it its size."
  (let* ((across (part-span-count column)) (down (part-span-count row))
         (right (part-span-past column)) (bottom (part-span-past row))
         (width (part-span-made column)) (height (part-span-made row)))
    (labels ((geometry (width height x y)
               (format nil "~dx~d+~d+~d" width height x y))
             (again (edge size append)
               ;; the last row or column, made as thick as it is to stand past the picture, joined to it
               (list "(" "+clone" "-crop" edge "+repage" "-sample" size ")" append "+repage")))
      (values
       ;; cutting out all of it would only copy it
       (unless (and (= across own-width) (= down own-height))
         (list "-crop" (geometry across down (part-span-from column) (part-span-from row)) "+repage"))
       (append (when (plusp right)
                 (again (geometry 1 down (1- across) 0) (format nil "~dx~d!" right down) "+append"))
               (when (plusp bottom)
                 (again (geometry (+ across right) 1 0 (1- down)) (format nil "~dx~d!" (+ across right) bottom)
                        "-append"))
               (unless (and (= (+ across right) width) (= (+ down bottom) height))
                 (append *picture-filter* (list "-resize" (format nil "~dx~d!" width height))))
               (unless (and (= (part-span-length column) width) (= (part-span-length row) height))
                 (list "+repage" "-crop" (geometry (part-span-length column) (part-span-length row)
                                                   (part-span-at column) (part-span-at row))
                       "+repage")))))))

(defun part-cut-arguments (cut)
  "The arguments that have a program cut CUT, a PART-CUT, out of its picture: in
one piece, or, by one that repeats edges, in two or four, joined."
  (let* ((columns (part-cut-columns cut)) (rows (part-cut-rows cut))
         (pieces (loop for row in rows
                       append (loop for column in columns
                                    collect (multiple-value-list
                                             (piece-cut-arguments column row (part-cut-own-width cut)
                                                                  (part-cut-own-height cut)))))))
    ;; a picture's own place on a larger page (a GIF's frame, a PNG's offset) is let go of, before and between
    (cons "+repage"
          (destructuring-bind ((out size) &rest edges) pieces
            (if (null edges)
                (append out size)
                (append (loop for (out size) in (reverse edges)
                              append (append '("(" "-clone" "0") out size '(")")))
                        ;; the large piece last, the picture let go of first: there is memory for two its size
                        '("(" "-clone" "0") out '(")" "-delete" "0" "(" "+clone") size '(")" "-delete" "-2" "-reverse")
                        (cond ((null (rest rows)) '("+append"))
                              ((null (rest columns)) '("-append"))
                              (t '("(" "-clone" "0,1" "+append" ")" "(" "-clone" "2,3" "+append" ")"
                                   "-delete" "0-3" "-append")))
                        '("+repage")))))))

(defun part-made-larger (image cut part width height)
  "PART, WIDTH by HEIGHT pixels, of IMAGE, what was cut of its picture by CUT:
each pixel of the picture a square of its own colour, where it lies in the
whole picture made that large (SOURCE-PIXEL)."
  (let* ((channels (tuatara.frontend:image-channels image))
         (across (tuatara.frontend:image-width image))
         (from (coerce (tuatara.frontend:image-pixels image) 'tuatara.text:octets))
         (pixels (tuatara.text:make-octets (* channels width height)))
         (places (make-array width :element-type '(unsigned-byte 60)))
         (kept nil))
    (declare (type tuatara.text:octets from pixels) (type (simple-array (unsigned-byte 60) (*)) places)
             (type (integer 3 4) channels) (type (unsigned-byte 31) width height across))
    (dotimes (x width)
      (setf (aref places x) (* channels (- (source-pixel (part-cut-own-width cut) (picture-part-width part)
                                                         (+ (picture-part-x part) x))
                                           (part-span-from (first (part-cut-columns cut)))))))
    (dotimes (y height)
      (let ((row (- (source-pixel (part-cut-own-height cut) (picture-part-height part) (+ (picture-part-y part) y))
                    (part-span-from (first (part-cut-rows cut)))))
            (to (* y width channels)))
        (declare (type (unsigned-byte 60) row to))
        (if (eql row kept)
            ;; the row before it once more
            (replace pixels pixels :start1 to :start2 (- to (* width channels)) :end2 to)
            (let ((start (* row across channels)))
              (declare (type (unsigned-byte 60) start) (optimize speed))
              (dotimes (x width)
                (let ((at (+ start (aref places x))))
                  (declare (type (unsigned-byte 60) at))
                  (dotimes (c channels)
                    (setf (aref pixels to) (aref from (+ at c)))
                    (incf to))))))
        (setf kept row)))
    (tuatara.frontend:make-image width height channels pixels)))

(defun picture-arguments (decoder kind width height &key own enlarge density (frame 0) layer cut (shrink 1))
  "The arguments DECODER's program is run with to draw picture FRAME (from 0)
of a file of KIND no larger than WIDTH by HEIGHT pixels (as DECODE-IMAGE
takes ENLARGE, DENSITY and LAYER), or the part of it CUT, a PART-CUT, says; OWN
a JPEG's own size, (WIDTH HEIGHT), when known, and SHRINK how many times
smaller it is decoded for a part \(JPEG-SHRINK): its :PROGRAM's keywords given (DECODER-ARGUMENTS)."
  (decoder-arguments
   (rest (getf decoder :program))
   (list :input (list (format nil "~a:-[~d]" (decoder-format decoder kind) frame))
         :layers (and (not layer) (list "-define" "tiff:ignore-layers=true"))
         :limits (let ((side (princ-to-string *magick-largest-side*)))
                   (list* "-limit" "Width" side "-limit" "Height" side
                          (and *picture-memory*
                               (list "-limit" "Pixels" (princ-to-string (floor *picture-memory* 32))))))
         :size (if cut
                   (part-cut-arguments cut)
                   (append *picture-filter*
                           (list "-resize" (format nil "~dx~d~:[>~;~]" (max 1 width) (max 1 height) enlarge))))
         :density (and density (list "-density" (princ-to-string density)))
         :jpeg-hint (and (eq kind :jpeg) (getf decoder :jpeg-hint)
                         (destructuring-bind (option value) (getf decoder :jpeg-hint)
                           ;; no larger than the JPEG itself
                           (destructuring-bind (&optional across down) own
                             (flet ((hinted (own most)
                                      (max 1 (if cut (floor (or own most) shrink) (min most (or own most))))))
                               (list option (format nil value (hinted across width) (hinted down height))))))))))

(defun run-picture-decoder (decoder fd arguments width height &key cancel seconds memory octets overlays layer)
  "Run DECODER's program shut in on the picture open as file descriptor (FD),
OCTETS long, with ARGUMENTS (PICTURE-ARGUMENTS), its output held to WIDTH by
HEIGHT pixels, given SECONDS and MEMORY (and the policy OVERLAYS its sandbox
gives in place, and LAYER, MAGICK-SANDBOX), one picture needing more memory than
*SANDBOX-MEMORY* drawn at a time (CALL-IN-PICTURE-TURN): three values, as
TUATARA.IO:SANDBOX-RUN gives them."
  (let ((tuatara-user:*sandbox-memory* memory)
        ;; all of one run's programs together given no less than it
        (tuatara-user:*sandbox-total-memory* (tuatara.io:total-memory-for memory))
        (large (and memory tuatara-user:*sandbox-memory* (> memory tuatara-user:*sandbox-memory*))))
    (call-in-picture-turn
     large cancel
     (lambda ()
       (apply #'tuatara.io:sandbox-run (first (getf decoder :program)) arguments
              :input fd :cancel cancel :seconds seconds :output-limit (+ 4096 (* 4 (max 1 width) (max 1 height)))
              ;; a TIFF read from a pipe is copied to a file of the sandbox's first
              :file-limit (max tuatara.io:*sandbox-file-limit* (+ (* 1024 1024) (or octets 0)))
              (and (getf decoder :sandbox)
                   (funcall (getf decoder :sandbox) :memory memory :overlays overlays :layer layer)))))))

(defun jpeg-on-its-side-p (fd)
  "True when the EXIF of the JPEG open as file descriptor (FD) says its pixels
are kept on their side (an orientation of 5 to 8), so that its width and height
change about when it is turned upright; NIL when none says so in its first
*JPEG-HEAD-READ* octets."
  (ignoring-errors-reported ("reading how a JPEG is turned")
    (let ((octets (tuatara.io:read-fd-start fd "the picture" (tuatara.io:fd-size fd) *jpeg-head-read*)))
      (tuatara.io:jpeg-segments
       octets (lambda (marker start end)
                (and (= marker #xE1)
                     (tuatara.text:octets-at-p octets (format nil "Exif~c~c" #\Nul #\Nul) start)
                     (let ((entry (first (tuatara.io:tiff-entries (subseq octets (min (+ start 6) end) end)
                                                                  :tags '(#x0112)))))
                       (and entry (<= 5 (or (fourth entry) 0) 8)))))))))

(defun upright-size (size upright fd)
  "SIZE, (WIDTH HEIGHT), that of the picture open as file descriptor (FD), as
UPRIGHT, a size of the same picture turned upright, has it: its width and height
changed about when only one of the two is wider than high. A JPEG a little wider
than high, or higher than wide, may come out square when it is decoded smaller:
its EXIF then says whether it was turned (JPEG-ON-ITS-SIDE-P)."
  (destructuring-bind (width height) size
    (destructuring-bind (across down) upright
      (if (cond ((= width height) nil)
                ((= across down) (jpeg-on-its-side-p fd))
                (t (not (eq (> width height) (> across down)))))
          (list height width)
          size))))

(defun print-colours-words (colours inks)
  "What a line over a picture says of COLOURS, how a program told they were made
up (NOTED-SIZE), when they are those of print: that they are not true, and how
many INKS more were left out. NIL for others."
  (when (and colours (or (string= colours "CMYK") (uiop:string-prefix-p "ColorSeparation" colours)))
    (format nil ", CMYK: its colours are approximate~[~:;, ~:*~d more ink~:p left out~]" inks)))

(defun picture-taken (fd output said program kind size shrinks inks &optional part cut width height)
  "What DECODE-IMAGE returns for OUTPUT, which PROGRAM wrote for the picture of
KIND open as file descriptor (FD), SAID what it said meanwhile: SIZE is the size the picture's file says, or
NIL, SHRINKS the two values of JPEG-SHRINK it was decoded by, and INKS how many
of a TIFF's are not drawn (TIFF-INKS-LEFT-OUT). With PART, by
CUT, the part of it WIDTH by HEIGHT pixels; nothing when what came is not of the
size cut, or the picture not of the size PART was reckoned for."
  (multiple-value-bind (image noted colours) (decoded-image output)
    (let ((damage (picture-damage-words said))
          ;; a JPEG decoded smaller than it is has its size from its header, the rest as they were decoded
          (own (if (or (eq kind :jpeg) (null noted)) size noted)))
      (when (and image own)
        (setf own (upright-size own (or noted (list (tuatara.frontend:image-width image)
                                                    (tuatara.frontend:image-height image)))
                                fd)))
      (flet ((taken (words face)
               (values (if (and cut (part-cut-larger cut)) (part-made-larger image cut part width height) image)
                       (append (and words (list (cons words face)))
                               (let ((words (print-colours-words colours inks)))
                                 (and words (list (cons words :comment)))))
                       own))
             (refused (words)
               (values nil (list (cons (format nil ", not shown: ~a ~a" program words) :comment)))))
        (cond ((null image) (refused "gave no picture"))
              ((and cut (not (equal (part-cut-size cut) (list (tuatara.frontend:image-width image)
                                                              (tuatara.frontend:image-height image)))))
               (refused "gave another part of the picture than was asked for"))
              ((and part own (not (equal own (list (picture-part-own-width part) (picture-part-own-height part)))))
               (refused "found the picture to be of another size than before"))
              (damage (taken (format nil ", damaged: ~a" damage) :warning))
              ((< (first shrinks) (second shrinks))
               (taken (format nil ", drawn from 1/~d of its width and height: *picture-memory* allows no more"
                              (second shrinks))
                      :comment))
              (t (taken nil nil)))))))

(defun camera-preview-drawn (preview program width height &rest how)
  "What DECODE-IMAGE returns for a Fujifilm raw PROGRAM did not develop (its
compressed kind, on many cores): PREVIEW, the camera's own JPEG of it
\(RAF-PREVIEW), drawn by WIDTH, HEIGHT and HOW as DECODE-IMAGE takes them, and
said to be that."
  (multiple-value-bind (image notes own) (apply #'decode-octets preview :jpeg width height how)
    (values image
            (cons (cons (format nil ", the JPEG the camera kept in it, not the raw itself, which ~a could not develop"
                                program)
                        :comment)
                  notes)
            own)))

(defun decode-image (fd kind width height &key cancel density enlarge (frame 0) layer part)
  "The picture in the image open as file descriptor (FD), of KIND
\(TUATARA.IO:OCTETS-KIND's keyword), the first or the one FRAME counts from 0
\(a TIFF's page, an animation's frame), turned into pixels in the sandbox, no
larger than WIDTH by HEIGHT pixels (with ENLARGE, as large as fits in them,
its proportions kept, a smaller one made larger; with PART, a PICTURE-PART, the
WIDTH by HEIGHT pixels it says), as three values: the picture (a
TUATARA.FRONTEND:IMAGE), NIL when it could not be made; notes about it for a
line over it, as DECODE-PDF gives them; and its own size in pixels, turned
upright, (WIDTH HEIGHT), or NIL when that is not known. Waits for the program: call
it from a thread working in the background. CANCEL, a cons, stops it when
its car turns true; NIL, NIL then. DENSITY, dots an inch, draws a drawing
\(SVG) that finely before it is sized, for print. LAYER true, FRAME is a
Photoshop layer a TIFF keeps, counted among its pages and layers; else the
layers are left out and FRAME counts its pages alone."
  (let ((decoder (find-image-decoder)))
    (flet ((done (image &optional words)
             (return-from decode-image (values image (and words (list (cons words :comment)))))))
      (unless (assoc kind *image-formats*) (done nil))
      (let ((why (decoding-unavailable-words decoder "pictures" *image-decoders*)))
        (when why (done nil (format nil ", not shown: ~a" why))))
      (let* ((octets (tuatara.io:fd-size fd))
             (head (and octets (ignoring-errors-reported ("reading the head of a picture")
                                 (tuatara.io:read-fd-start fd "the picture" octets 65536))))
             (header (and head (member kind *pictures-sized-first*) (coded-picture-header fd head kind)))
             (size (if header
                       (list (getf header :width) (getf header :height))
                       (multiple-value-list (picture-file-size fd kind head))))
             (size (and (first size) size))
             ;; a JPEG drawn in part is decoded to a known fraction of its size, and given memory for that
             (part-of-jpeg (and part (eq kind :jpeg)))
             (shrinks (if part-of-jpeg (multiple-value-list (jpeg-shrink part octets)) '(1 1)))
             (shrink (reduce #'max shrinks))
             (cut (and part (picture-part-cut part width height shrink (getf decoder :repeats-edges))))
             (pixels (and size (ceiling (reduce #'* size) (* shrink shrink))))
             (seconds (if header (picture-seconds pixels) tuatara-user:*sandbox-seconds*))
             (memory (picture-memory (if part-of-jpeg nil kind) pixels octets
                                     (cond ((getf header :components))
                                           (header (+ 3 (getf header :extra-channels)))
                                           (t 0))))
             ;; the policy files it reads besides Tuatara's, each given Tuatara's
             (policy (multiple-value-list (and (getf decoder :sandbox) (magick-policy-overlays decoder))))
             (program (first (getf decoder :program))))
        (let ((refusal (picture-refusal kind header pixels memory decoder (second policy))))
          (when refusal (done nil (format nil ", not shown: ~a" refusal))))
        (multiple-value-bind (output outcome said)
            (run-picture-decoder decoder fd (picture-arguments decoder kind width height :own size :enlarge enlarge
                                                                                          :density density :frame frame
                                                                                          :layer layer :cut cut
                                                                                          :shrink shrink)
                                 width height :cancel cancel :seconds seconds :memory memory :octets octets
                                              :overlays (first policy) :layer layer)
          (case outcome
            (:cancelled (done nil))
            (:done (picture-taken fd output said program kind size shrinks
                                  (if layer 0 (tiff-inks-left-out fd head frame)) part cut width height))
            (:timeout
             (done nil (if header
                           (format nil ", not shown: ~a was stopped after ~d second~:p, all a picture of ~,1f ~
                                        megapixels is given (*sandbox-seconds* and more for each megapixel)"
                                   program seconds (/ pixels 1d6))
                           (format nil ", not shown: ~a" (sandbox-outcome-words outcome said :label program)))))
            (t
             ;; a TIFF-shaped file LibRaw does not develop, a scanner's say: drawn as a TIFF
             (when (and (eq kind :raw) head (tuatara.io:tiff-octets-p head))
               (return-from decode-image (decode-image fd :tiff width height :cancel cancel :density density
                                                                       :enlarge enlarge :frame frame :layer layer
                                                                       :part part)))
             (let ((preview (and (eq kind :raw) (raf-preview fd head))))
               (when preview
                 (return-from decode-image
                   (camera-preview-drawn preview program width height :cancel cancel :enlarge enlarge :part part))))
             (done nil (if (and (eq outcome :failed) (cl-ppcre:scan "(?i)no decode delegate" (or said "")))
                           (format nil ", not shown: ~a here cannot read ~a pictures~@[: it was built or installed ~
                                        without ~a~]"
                                   program (cdr (assoc kind *image-formats*))
                                   (second (assoc kind *image-format-libraries*)))
                           (format nil ", not shown: ~a" (sandbox-outcome-words outcome said :label program)))))))))))

(defun decode-octets (octets kind width height &rest how)
  "The picture OCTETS hold, of KIND, drawn as DECODE-IMAGE draws a file's, HOW
its keywords and their values: what DECODE-IMAGE returns."
  (tuatara.io:call-with-memory-file "tuatara-picture" octets
                                    (lambda (fd) (apply #'decode-image fd kind width height how))))

(defun decode-picture (octets kind width height
                       &key (cancel (tuatara.runtime:current-job-cancel))
                         enlarge)
  "The picture OCTETS hold, of KIND (TUATARA.IO:OCTETS-KIND's keyword: :jpeg,
:png, :tiff, :jxl, :jp2 for a JPEG 2000 file or :j2k for a bare JPEG 2000
codestream, either read as both, as a PDF's /JPXDecode picture is one or the
other...), turned into pixels in the sandbox as DECODE-IMAGE turns a file's.
It is no larger than WIDTH by HEIGHT pixels (with ENLARGE, as large as fits in
them). Two values come back: a TUATARA.FRONTEND:IMAGE, NIL when it could not
be made, and notes saying why. For a package reading pictures it finds in
other files: only plain pixels come back, checked, the picture itself never
decoded in the editor. Waits for the program: call it from a thread working in
the background; in a job, stopping the job (CANCEL, the job's own by default)
stops it too."
  (multiple-value-bind (image notes) (decode-octets octets kind width height :cancel cancel :enlarge enlarge)
    (values image notes)))

(defun sandboxed-mode-line (editor buffer)
  "What the mode line of a buffer adds when what it shows was made by a
program shut in by the sandbox (its :sandboxed local): Sandboxed, as the
text of a PDF, or the picture of an image or a page."
  (declare (ignore editor))
  (and (tuatara.buffer:buffer-local buffer :sandboxed) "Sandboxed"))

(defun install-decoding ()
  "Have \\[keyboard-quit] stop the work in the background of the buffer at
hand that decodes a file or searches a view (DECODING-JOB), and the mode line
say Sandboxed of a buffer whose view a program shut in made, whichever view
it is."
  (pushnew 'stop-decoding *keyboard-quit-functions*)
  (pushnew 'sandboxed-mode-line *mode-line-functions*))
