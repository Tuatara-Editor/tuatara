;;;; lisp/files/external.lisp --- A file opened in the desktop's own program, on asking.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file can be handed to the program the desktop opens that kind of file
;;;; with (xdg-open), for what the editor does not do: printing, forms,
;;;; playing. That program is not shut in: it reads the file with all it can
;;;; reach. A trusted file is opened where it is, whatever its kind, unless
;;;; it is a program. A file from outside (UNTRUSTED-PATH-P), as one in an
;;;; evidence directory or your downloads, is untrusted: only the kinds of file
;;;; *OPEN-EXTERNALLY-KINDS* names, told by the file's first octets, and only
;;;; when its name does not say it is something else (a program named .jpg is
;;;; refused), opened from a private copy; and a question comes first, unless
;;;; *OPEN-EXTERNALLY-ASK* is NIL, whose third answer trusts that one file.
;;;; The program runs in a session of its own, so that it stays when the
;;;; editor or its terminal goes. The program is chosen by the file's kind,
;;;; never by its name alone.

(in-package #:tuatara.defaults)

(define-setting *open-externally-program* "xdg-open"
  "The program that opens a file in the desktop's own program for its kind, given
the file's name.
It is looked for on the PATH. A kind given its own program in
*OPEN-EXTERNALLY-PROGRAMS* goes there instead.
- a program's name: xdg-open as standard."
  :values string)

(defun opener-words (given)
  "The program and its arguments that GIVEN, the PROGRAM of an entry of
*OPEN-EXTERNALLY-PROGRAMS*, names, a list of strings; NIL when it is not a
program's name, or a list of a name and its arguments."
  (let ((words (if (listp given) given (list given))))
    (and words (alexandria:proper-list-p words) (every #'stringp words) (plusp (length (first words))) words)))

(defun opener-entry-p (entry)
  "True when ENTRY can be an entry of *OPEN-EXTERNALLY-PROGRAMS*: (TYPE . PROGRAM),
or nil, which names nothing."
  (or (null entry)
      (and (consp entry) (typep (car entry) '(or string symbol character))
           (opener-words (cdr entry)) t)))

(define-setting *open-externally-programs* '()
  "Programs to open files and addresses in instead of the one the desktop would
choose (xdg-open), by Multipurpose Internet Mail Extensions (MIME) type as
xdg-mime names them.
A file's type is told by its contents, not its name (*KIND-MIME-TYPES*); the
entry for the exact type wins over one for its group, and a type with none goes
to the desktop's program. The program is run as it is, never by a shell. For
example: '((\"application/pdf\" . \"zathura\") (\"video/*\" \"mpv\" \"--fs\")).
- nil: the desktop's program for every type.
- a list of (TYPE . PROGRAM): TYPE is a MIME type, \"application/pdf\", or a
  group of them, \"video/*\"; for web and mail addresses in Org links,
  \"x-scheme-handler/https\" or \"x-scheme-handler/mailto\". PROGRAM is a
  program's name, looked for on the PATH, or its full path, or a list of it and
  the arguments to give before the file's name."
  :values (list-of (such "(TYPE . PROGRAM)" opener-entry-p)))

(defparameter *kind-mime-types*
  '((:png "image/png") (:jpeg "image/jpeg") (:gif "image/gif") (:webp "image/webp") (:bmp "image/bmp")
    (:tiff "image/tiff") (:bigtiff "image/tiff")
    (:raw "image/x-dcraw")
    (:ico "image/vnd.microsoft.icon")
    (:heif "image/heif")
    (:avif "image/avif")
    (:jp2 "image/jp2") (:j2k "image/x-jp2-codestream") (:jxl "image/jxl")
    (:xcf "image/x-xcf") (:psd "image/vnd.adobe.photoshop") (:svg "image/svg+xml") (:pdf "application/pdf")
    (:mp4 "video/mp4" ("m4a" . "audio/mp4") ("m4b" . "audio/mp4") ("mov" . "video/quicktime") ("qt" . "video/quicktime")
     ("3gp" . "video/3gpp") ("3g2" . "video/3gpp2"))
    (:matroska "video/x-matroska" ("mka" . "audio/x-matroska") ("webm" . "video/webm"))
    (:avi "video/x-msvideo") (:mpeg "video/mpeg") (:mp3 "audio/mpeg")
    (:ogg "audio/ogg" ("ogv" . "video/ogg") ("opus" . "audio/x-opus+ogg") ("spx" . "audio/x-speex+ogg"))
    (:flac "audio/flac") (:wav "audio/x-wav") (:aiff "audio/x-aiff") (:midi "audio/midi")
    (:docx "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
     ("docm" . "application/vnd.ms-word.document.macroEnabled.12")
     ("dotx" . "application/vnd.openxmlformats-officedocument.wordprocessingml.template")
     ("dotm" . "application/vnd.ms-word.template.macroEnabled.12"))
    (:xlsx "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
     ("xlsm" . "application/vnd.ms-excel.sheet.macroEnabled.12")
     ("xltx" . "application/vnd.openxmlformats-officedocument.spreadsheetml.template")
     ("xltm" . "application/vnd.ms-excel.template.macroEnabled.12"))
    (:pptx "application/vnd.openxmlformats-officedocument.presentationml.presentation"
     ("pptm" . "application/vnd.ms-powerpoint.presentation.macroEnabled.12")
     ("potx" . "application/vnd.openxmlformats-officedocument.presentationml.template")
     ("potm" . "application/vnd.ms-powerpoint.template.macroEnabled.12")
     ("ppsx" . "application/vnd.openxmlformats-officedocument.presentationml.slideshow")
     ("ppsm" . "application/vnd.ms-powerpoint.slideshow.macroEnabled.12"))
    (:ole "application/x-ole-storage" ("doc" . "application/msword") ("dot" . "application/msword")
     ("xls" . "application/vnd.ms-excel") ("xlt" . "application/vnd.ms-excel")
     ("ppt" . "application/vnd.ms-powerpoint")
     ("pot" . "application/vnd.ms-powerpoint")
     ("pps" . "application/vnd.ms-powerpoint"))
    (:odt "application/vnd.oasis.opendocument.text") (:ods "application/vnd.oasis.opendocument.spreadsheet")
    (:odp "application/vnd.oasis.opendocument.presentation"))
  "The Multipurpose Internet Mail Extensions (MIME) type of each kind of file
\\[open-externally] may open, by *OPEN-EXTERNALLY-PROGRAMS*: (KIND TYPE
(EXTENSION . TYPE)...), KIND as TUATARA.IO:OCTETS-KIND tells it by the
file's contents, TYPE its type, and where the kind holds more than one sort
of thing (sound or video, a document or its template, an Office document of
before 2007), the type a name ending in EXTENSION has instead (an Ogg file
named .ogv is video/ogg, a compound file named .xls
application/vnd.ms-excel).")

(defun file-mime-type (kind name)
  "The Multipurpose Internet Mail Extensions (MIME) type of a file of KIND, as
its contents tell, named NAME (*KIND-MIME-TYPES*); NIL for a kind with
none."
  (let ((entry (assoc kind *kind-mime-types*)))
    (when entry
      (let ((extension (tuatara.io:native-file-type name)))
        (or (and extension (cdr (assoc extension (cddr entry) :test #'string-equal)))
            (second entry))))))

(defun chosen-program (type)
  "The program *OPEN-EXTERNALLY-PROGRAMS* gives the Multipurpose Internet Mail
Extensions (MIME) type TYPE, the exact type before its group, as three
values: its full path (NIL when it is not found), the arguments to give
before the name, and the program as given; NIL when it gives none."
  (when type
    (let* ((group (concatenate 'string (subseq type 0 (or (position #\/ type) (length type))) "/*"))
           (entry (or (assoc type *open-externally-programs* :test #'string-equal)
                      (assoc group *open-externally-programs* :test #'string-equal))))
      (when entry
        (let ((words (opener-words (cdr entry))))
          (unless words
            (refuse "*open-externally-programs*: the program for ~a is not a name, ~
                    or a list of a name and its arguments"
                   (car entry)))
          (values (tuatara.io:find-program (first words)) (rest words) (first words)))))))

(defun external-opener (type)
  "What opens a file or an address of the Multipurpose Internet Mail
Extensions (MIME) type TYPE outside Tuatara, as four values: the program's
full path (NIL when not found), the arguments to give before the name, the
program as given, and how to speak of it (the desktop's program, or the
program's name). A program of your choosing (*OPEN-EXTERNALLY-PROGRAMS*) comes
before the desktop's (*OPEN-EXTERNALLY-PROGRAM*)."
  (multiple-value-bind (path arguments given) (chosen-program type)
    (if given
        (values path arguments given (tuatara.io:native-file-name given))
        (values (and *open-externally-program* (tuatara.io:find-program *open-externally-program*))
                '() *open-externally-program* "the desktop's program"))))

(defun opener-missing (given type)
  "What to say when GIVEN, the program to open the Multipurpose Internet Mail
Extensions (MIME) type TYPE with, is not found."
  (if (nth-value 2 (chosen-program type))
      (format nil "~a, the program for ~a in *open-externally-programs*, was not found" given type)
      (format nil "~a was not found: install xdg-utils to open files in the desktop's programs" given)))

(define-setting *open-externally-kinds*
  '(:png :jpeg :gif :webp :bmp :tiff :raw :ico :heif :avif :jp2 :j2k :jxl :xcf :psd :pdf
    :mp4 :matroska :avi :mpeg :mp3 :ogg :flac :wav :aiff :midi)
  "The kinds of file \\[open-externally] opens in the desktop's own program when
the file is untrusted (*UNTRUSTED-DIRECTORIES*), as their first octets tell
them. A trusted file is opened whatever its kind, unless it is a program.
Pictures, PDFs, sound and video are the standard. Each is opened after asking,
from a copy only you can read, never the file itself. Office documents (:docx,
:xlsx, :pptx, :odt, :ods, :odp) are left out of the standard list: they can
hold macros, which the program opening one may offer to run. Add them to open
them, and answer no there. :svg is left out too: an SVG image is a document
that can hold a program, which a web browser, the program many desktops open
it in, runs. Office documents of before 2007 (:ole) are best left out: the same
kind is a mail item or an installer.
- a list of keywords, as TUATARA.IO:OCTETS-KIND gives them: :png, :jpeg, :pdf,
  :docx and the like."
  :values (list-of keyword))

(define-setting *open-externally-ask* t
  "Whether \\[open-externally] asks before opening an untrusted file
\(*UNTRUSTED-DIRECTORIES*), or a program wherever it is, in the desktop's own
program, which reads it outside the sandbox. A trusted file is opened without
asking.
- t: it asks; y opens a copy of the file, n opens nothing, and e trusts the
  file this once and opens it itself, whatever its kind.
- nil: it opens a copy of the file at once."
  :values boolean)

(defparameter *program-kinds* '(:elf :pe :mach-o :script :desktop :jar :java-class :wasm :lnk :apk)
  "The kinds of file, as TUATARA.IO:OCTETS-KIND tells them by their contents,
that are programs or start one: \\[open-externally] asks before opening one
wherever it is, as an untrusted file (an AppImage is an :elf).")

(defparameter *program-names*
  '("desktop" "bat" "cmd" "ps1" "vbs" "reg" "flatpakref" "appimage" "pyz" "msi" "exe" "lnk" "apk" "deb" "rpm")
  "The endings of names that the desktop's programs start or install, whatever
the file holds: \\[open-externally] asks before opening a file so named
wherever it is, as an untrusted file. A name only adds caution here, never
trust.")

(defun program-file-p (native)
  "True when the file at NATIVE, links followed, is a program or starts one: of
one of *PROGRAM-KINDS* by its contents, named with one of *PROGRAM-NAMES*'
endings, or a plain file anyone may run (an execute bit set)."
  (let ((stamp (tuatara.io:path-stamp native :failure nil)))
    (and stamp
         (eq :regular (tuatara.io:stamp-kind stamp))
         (or (logtest #o111 (tuatara.io:stamp-mode stamp))
             (let ((ending (tuatara.io:native-file-type (tuatara.io:native-file-name native))))
               (and ending (member ending *program-names* :test #'string-equal)))
             (member (nth-value 1 (file-kind native)) *program-kinds*))
         t)))

(defun open-externally-refusal (path &key also)
  "Why the file at PATH, untrusted, is not opened from a copy in the desktop's
program, as a sentence, or NIL when it may be, with its kind in words and its
keyword as second and third values, the words NIL when it cannot be read;
ALSO, kinds opened this once besides *OPEN-EXTERNALLY-KINDS*."
  (let ((name (tuatara.io:native-file-name path)))
    (multiple-value-bind (words kind why) (file-kind path)
      (cond (why (format nil "~a cannot be read: ~a" name why))
            ((null kind)
             (values (format nil "~a is not a picture, a PDF, a sound or a video by its contents: ~
                                  not opened outside Tuatara" name)
                     (or words "unknown")))
            ((not (or (member kind *open-externally-kinds*) (member kind also)))
             (values (format nil "~a is ~a by its contents: not opened outside Tuatara (*open-externally-kinds*)"
                             name words)
                     words kind))
            ((tuatara.io:kind-name-disagrees-p kind name)
             (values (format nil "~a is ~a by its contents, not what its name says: not opened outside Tuatara"
                             name words)
                     words kind))
            (t (values nil words kind))))))

(defvar *openings* '()
  "Files being copied to be opened in the desktop's program, each (THREAD
. SAID), SAID set to what to say once it is over.")

(defun opened-copies-directory ()
  "Where the copies of files opened in the desktop's programs are kept, for
you alone: opened/ in the cache directory."
  (private-cache-directory "opened/"))

(defun private-copy-path (name)
  "Where a private copy of a file called NAME goes: in a new directory of its
own in OPENED-COPIES-DIRECTORY (NEW-PRIVATE-DIRECTORY), gone a day later,
NAME taken as it is, so it must be a file's name alone. The directory is
made; the copy is not."
  (tuatara.io:path-join (new-private-directory (opened-copies-directory) :hold nil) name))

(defun attachment-file-name (name &optional (fallback "attachment"))
  "NAME, as an attachment or an embedded file calls itself, made a file's name
alone; what follows its last / or \\, control characters and those a name
cannot hold on the drives other systems use (: * ? \" < > |) left out, spaces
and full stops trimmed from its ends, cut to the most a name may take
\(TUATARA.IO:FIT-NAME), its ending kept; FALLBACK for one with nothing left,
or no NAME."
  (let* ((name (or name ""))
         (name (subseq name (1+ (or (position-if (lambda (c) (member c '(#\/ #\\))) name :from-end t) -1))))
         (name (remove-if (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159)
                                          (<= #xD800 (char-code c) #xDFFF)
                                          (find c ":*?\"<>|")))
                          name))
         (name (string-trim " ." name)))
    (if (zerop (length name)) fallback (tuatara.io:fit-name name))))

(defun write-private-copy (name octets)
  "Write OCTETS as a new file called NAME (PRIVATE-COPY-PATH), readable by you
alone and by nothing written again (0400) from the start (WRITE-NEW-FILE); its
path."
  (tuatara.io:write-new-file (private-copy-path name) octets))

(defun start-detached (program arguments &key (label "a program") on-exit)
  "Start PROGRAM with ARGUMENTS in a session of its own (setsid), so that it
stays when the editor or its terminal goes, nothing of the editor's given to
it on standard input, output or error; it is waited for in the background.
ON-EXIT, when given, is called on that waiting thread with the program's exit
status once it ends: its exit code, or the signal that ended it. Returns its
process."
  (let ((process (tuatara.io:start-program (cons program arguments) :session (if on-exit :wait t))))
    (tuatara.runtime:make-guarded-thread (lambda ()
                                           (ignoring-errors-reported ("waiting for ~a" label)
                                             (tuatara.io:wait-for-program process)
                                             (let ((code (sb-ext:process-exit-code process)))
                                               (sb-ext:process-close process)
                                               (when on-exit (funcall on-exit code)))))
                                         :name (format nil "tuatara ~a" label))
    process))

(defun open-copy-externally (native name kind words program &key arguments (label "the desktop's program") execute)
  "What a thread does to open the file NATIVE, told to be KIND, in PROGRAM,
given ARGUMENTS before its name: copy it where only you can read it
(OPENED-COPIES-DIRECTORY), read only; check the copy is still KIND, so that a
file changed after it was looked at is not opened; and open the copy. With
EXECUTE, an evidence file trusted this once whatever its kind, the copy's
SHA-256 is written to the debug log with the file's path. Returns what to say
of it, LABEL naming the program."
  (handling-errors-reported ("opening ~a outside Tuatara" native)
      (progn
        ;; the content copied into a new file of its own: a link is followed to its file, never made again
        (unless (eq :regular (tuatara.io:path-kind native))
          (return-from open-copy-externally (format nil "~a is not a plain file: not opened" name)))
        (let* ((copy (private-copy-path name))
               (place (tuatara.io:parent-path copy))
               (opened nil))
          ;; the private directory goes again whenever the file is not opened from it
          (unwind-protect
               (progn
                 (unless (tuatara.io:copy-regular-file native copy)
                   (return-from open-copy-externally (format nil "~a could not be copied whole: not opened" name)))
                 (tuatara.io:set-path-mode copy #o400)
                 (unless (eq kind (nth-value 1 (file-kind copy)))
                   (return-from open-copy-externally (format nil "~a changed after it was looked at: not opened" name)))
                 (let ((sum (and execute (file-sha256 copy))))
                   (when (and execute (null sum))
                     (return-from open-copy-externally (format nil "~a could not be read whole: not opened" name)))
                   ;; a session of its own (setsid): the program stays when the editor or its terminal goes
                   (start-detached program (append arguments (list copy)) :label "opened file")
                   (setf opened t)
                   (if execute
                       (tuatara.runtime:debug-report :file "trusted this once and opened outside Tuatara: ~a (~a) as ~
                                                            its copy ~a, SHA-256 ~a, with ~a"
                                                     native (or words "of no kind told") copy sum program)
                       (tuatara.runtime:debug-report :file "opened outside Tuatara: ~a (~a) as its copy ~a, with ~a"
                                                     native words copy program))
                   (format nil "Opened ~a in ~a (a copy of it, read only~@[, SHA-256 ~a~])" name label sum)))
            (unless opened
              (ignoring-errors-reported ("deleting ~a" place) (tuatara.io:delete-tree place))))))
    (error (e) (format nil "~a not opened: ~a" name e))))

(defun open-in-place-externally (native name kind words program
                                 &key arguments (label "the desktop's program") execute stamp)
  "What a thread does to open the file NATIVE itself, where it really is,
told to be KIND (NIL when its contents do not say), in PROGRAM, given
ARGUMENTS before its name, STAMP its stamp when that was decided. A file that
is no longer the one looked at (TUATARA.IO:SAME-STATE-P), or, for a trusted
one, has become untrusted or a program meanwhile, is not opened. With EXECUTE,
an untrusted file trusted this once, its SHA-256 is summed first and written to
the debug log with its path, so that the choice can be shown later: the sum
of the file as read before it was opened, which is not opened when it changed
while being summed. The program opens the file again itself, after these
checks; a change in between is not seen. Returns what to say of it, LABEL
naming the program."
  (handling-errors-reported ("opening ~a outside Tuatara" native)
      (let* ((real (tuatara.io:real-path native))
             (now (and real (tuatara.io:path-stamp real :failure nil))))
        (flet ((refused (control)
                 (return-from open-in-place-externally (format nil control name))))
          (unless now (refused "~a is not there: not opened"))
          (unless (or (null stamp) (tuatara.io:same-state-p stamp now))
            (refused "~a changed after it was looked at: not opened"))
          (if execute
              (let ((sum (file-sha256 real)))
                (unless sum (refused "~a could not be read whole: not opened"))
                (unless (tuatara.io:same-state-p now (tuatara.io:path-stamp real :failure nil))
                  (refused "~a changed while it was summed: not opened"))
                (tuatara.runtime:debug-report :file "trusted this once and opened outside Tuatara: ~a (~a), ~
                                                       SHA-256 ~a as read before opening, with ~a"
                                              real (or words "of no kind told") sum program)
                (start-detached program (append arguments (list real)) :label "opened file")
                (format nil "Opened ~a in ~a, trusted (SHA-256 ~a)" name label sum))
              (progn
                (when (or (untrusted-path-p real) (program-file-p real))
                  (refused "~a changed after it was looked at: not opened"))
                (tuatara.runtime:debug-report :file "opened outside Tuatara, trusted: ~a (~a), with ~a"
                                              real (or words kind "of no kind told") program)
                (start-detached program (append arguments (list real)) :label "opened file")
                (format nil "Opened ~a in ~a" name label)))))
    (error (e) (format nil "~a not opened: ~a" name e))))

(defun start-opening (name label work)
  "Run WORK, a function of no arguments giving what to say once the file NAME
is opened in LABEL, the program, on a thread of its own, the editor told
when it is over (OPENINGS-TICK), with *UNTRUSTED-DIRECTORIES* as it was when
it was decided. True."
  (let ((editor *editor*)
        (opening (cons nil nil))
        (untrusted *untrusted-directories*))
    (setf (car opening)
          (tuatara.runtime:make-guarded-thread
           (lambda ()
             (unwind-protect
                  (publish (cdr opening)
                           (handler-case (let ((*untrusted-directories* untrusted)) (funcall work))
                             (serious-condition (e) (format nil "~a not opened: ~a" name e))))
               ;; however it ends, the opening is over and said
               (unless (cdr opening) (publish (cdr opening) (format nil "~a not opened" name)))
               (wake-editor editor)))
           :name "tuatara open outside"))
    (push opening *openings*)
    (message "Opening ~a in ~a..." name label)
    t))

(defun untrusted-answer (name words label refusal &key evidence)
  "How to open the untrusted file NAME, of the kind WORDS, in LABEL, the
program, as the character answered, asked unless *OPEN-EXTERNALLY-ASK* is
NIL: y a private copy, n nothing, e the file itself, trusted this once, or for
EVIDENCE a private copy whatever its kind, so that nothing is written beside
it. The prompt is short; the kind, that the program runs outside the sandbox,
what each answer does and REFUSAL are its details. When REFUSAL says why no
copy may be opened, y is not offered, and with nothing asked the refusal is
said and NIL returned."
  (let ((prompt (format nil "Open ~a in ~a?" name label))
        (e-words (if evidence
                     "a copy of this evidence whatever its kind, which may run what it holds"
                     "the file itself, which may run what it holds")))
    (cond ((not *open-externally-ask*)
           (if refusal (progn (message "~a" refusal) nil) #\y))
          (refusal
           (read-typed-answer prompt '((#\n "no") (#\e "execute"))
                              :fresh t
                              :details (format nil "~a is untrusted, ~a, and opened outside the sandbox.~%~a.~%~%~
                                                    n: nothing is opened.~%e: ~a.~%"
                                               name words refusal e-words)))
          (t
           (read-typed-answer prompt '((#\y "yes") (#\n "no") (#\e "execute"))
                              :fresh t
                              :details (format nil "~a is untrusted, ~a, and opened outside the sandbox.~%~%~
                                                    y: a copy, read only and yours alone.~%~
                                                    n: nothing is opened.~%e: ~a.~%"
                                               name words e-words))))))

(defun looked-at-to-open (native also)
  "What OPEN-EXTERNALLY-FILE has to know of the file at NATIVE before it asks, a
list: whether it is untrusted, whether it may be evidence, its stamp, why it is
not opened, or NIL, its kind in words, NIL when it cannot be read, and its kind;
ALSO as OPEN-EXTERNALLY-REFUSAL has it. Reads the disk."
  (let* ((untrusted (or (untrusted-path-p native) (program-file-p native)))
         (evidence (and untrusted (may-be-evidence-p native)))
         (stamp (tuatara.io:path-stamp native :failure nil)))
    (multiple-value-bind (refusal words kind)
        (if untrusted
            (open-externally-refusal native :also also)
            (multiple-value-bind (words kind why) (file-kind native)
              (values (and why (format nil "~a cannot be read: ~a" (tuatara.io:native-file-name native) why))
                      (or words (and (not why) "unknown"))
                      kind)))
      (list untrusted evidence stamp refusal words kind))))

(defun open-externally-file (path &key also)
  "Open the file at PATH in the desktop's own program for its kind, or the one
*OPEN-EXTERNALLY-PROGRAMS* gives its type, in the background. A trusted file
\(UNTRUSTED-PATH-P) is opened itself, whatever its kind, without asking,
unless it is a program (PROGRAM-FILE-P), which is taken as untrusted wherever
it is. An untrusted file is opened after asking unless *OPEN-EXTERNALLY-ASK*
is NIL, from a copy, read only and yours alone, when it is one
*OPEN-EXTERNALLY-KINDS* names, or ALSO (a Word document Tuatara has just
written, :docx), and its name agrees: the program can change nothing of the
file, not even when it was read, and a file changed after it was looked at is
not opened. Answered e, the untrusted file itself is opened whatever its
kind, or for evidence a private copy of it, its path and SHA-256 written to
the debug log. The file is looked at in the background and waited for, the
editor reading keys (WAIT-FOR-LOOK). Why not is said otherwise. True when the
opening was started."
  (let* ((native (tuatara.io:native (tuatara.io:expand-path path)))
         (name (tuatara.io:native-file-name native)))
    (destructuring-bind (untrusted evidence stamp refusal words kind)
        (wait-for-look (tuatara.runtime:carry-settings '(*untrusted-directories* *open-externally-kinds*)
                                                       (lambda () (looked-at-to-open native also)))
                       (format nil "Looking at ~a" name))
      (if (and refusal (null words))
          (progn (message "~a" refusal) nil)
          (let ((type (and kind (file-mime-type kind name))))
            (multiple-value-bind (program arguments given label) (external-opener type)
              (if (null program)
                  (progn (message "~a" (opener-missing given type)) nil)
                  (case (if untrusted (untrusted-answer name words label refusal :evidence evidence) :trusted)
                    (#\y (start-opening name label
                                        (lambda ()
                                          (open-copy-externally native name kind words program
                                                                :arguments arguments :label label))))
                    (#\e (start-opening name label
                                        (if evidence
                                            (lambda ()
                                              (open-copy-externally native name kind words program
                                                                    :arguments arguments :label label :execute t))
                                            (lambda ()
                                              (open-in-place-externally native name kind words program
                                                                        :arguments arguments :label label
                                                                        :execute t :stamp stamp)))))
                    (:trusted
                     (start-opening name label
                                    (lambda ()
                                      (open-in-place-externally native name kind words program
                                                                :arguments arguments :label label :stamp stamp))))
                    (#\n (message "Not opened") nil)
                    (t nil)))))))))

(defun openings-tick (editor)
  "Tick function: say how the openings in the desktop's programs went; :WAITING
while one is under way, each waking the editor as it ends (*TICK-FUNCTIONS*)."
  (declare (ignore editor))
  (dolist (opening (reverse *openings*))
    (when (cdr opening)
      (setf *openings* (remove opening *openings*))
      (message "~a" (cdr opening))))
  (and *openings* :waiting))

(define-command open-externally (:cursors :once)
  "Open the file shown, in the desktop's own program for its kind (xdg-open),
or the one *OPEN-EXTERNALLY-PROGRAMS* gives its Multipurpose Internet Mail
Extensions (MIME) type, for what Tuatara does not do: printing, forms,
playing. In a list of a directory, the entry on the line; in a PDF's view, the
PDF. That program is not shut in the sandbox. A trusted file is opened where it
is, whatever its kind, without asking, unless it is a program. An untrusted
file, in an evidence directory or one of *UNTRUSTED-DIRECTORIES* (your
downloads), or a program, is opened after asking (*OPEN-EXTERNALLY-ASK*), from
a copy, read only, and only a picture, a PDF, a sound or a video
\(*OPEN-EXTERNALLY-KINDS*), by its contents and with a name that agrees;
answered e, the file itself, whatever its kind, which may run what it holds."
  (let ((path (shown-file (current-buffer) :copy t)))
    (if (null path)
        (message "~a shows no file" (tuatara.buffer:buffer-name (current-buffer)))
        (open-externally-file path))))

(defun external-program-words ()
  "What opens files outside Tuatara here, as M-x self-check says it."
  (let ((program (and *open-externally-program* (tuatara.io:find-program *open-externally-program*))))
    (format nil "~a~@[; ~{~a~^, ~} to programs of your choosing (*open-externally-programs*)~]"
            (program-self-check-words "outside Tuatara" program (format nil "~a not found: ~a" *open-externally-program*
                                                                         (outside-program-install-words :open))
                                      :how "on asking for untrusted files (O in a list or a PDF)")
            (mapcar #'car *open-externally-programs*))))

(defun install-open-externally ()
  "Bind \\`O' in lists of directories and PDFs' views to open the file in the
desktop's program."
  (define-key (symbol-value '*rimu-keymap*) "O" 'open-externally)
  (define-key (symbol-value '*pdf-view-keymap*) "O" 'open-externally)
  (pushnew 'openings-tick *tick-functions*))

(defparameter *mail-address-fields* '("to" "cc" "bcc" "subject" "body" "in-reply-to")
  "The fields of a mailto: address that are handed to the mail program; any
other, attach= or a program's own insert= among them, is left out.")

(defun mail-address-kept-safe (address)
  "ADDRESS, a mailto: address, with only the fields *MAIL-ADDRESS-FIELDS* names
\(in any case, %XX written or not), for a link from a file not trusted could
have the mail program attach or take in any file of yours (attach=, insert=). A
part of the query is left out when, its %XX read, any piece of it between & and
; gives a value to a name not in that list, as a mail program that reads the
escapes before it splits the query would take it; so is all from a question
mark written %3F on, when what follows it would be such a part. Any other
address is given back as it is."
  (let* ((query (position #\? address))
         (to (subseq address 0 query))
         (escaped (search "%3f" to :test #'char-equal)))
    (if (or (not (or query escaped)) (not (uiop:string-prefix-p "mailto:" (string-downcase address))))
        address
        (flet ((allowed-p (part)
                 (every (lambda (piece)
                          (let ((equals (position #\= piece)))
                            (or (null equals)
                                (member (string-trim '(#\Space #\Tab) (string-downcase (subseq piece 0 equals)))
                                        *mail-address-fields* :test #'string=))))
                        (uiop:split-string (tuatara.io:percent-decoded part) :separator "&;"))))
          (let ((kept (and query (remove-if-not #'allowed-p (uiop:split-string (subseq address (1+ query))
                                                                               :separator "&")))))
            (format nil "~a~@[?~{~a~^&~}~]"
                    (if (and escaped (not (allowed-p (subseq to (+ escaped 3))))) (subseq to 0 escaped) to)
                    kept))))))

(defparameter *open-address-schemes* '("http" "https" "ftp" "mailto")
  "The kinds of address, by the scheme they begin with, that OPEN-ADDRESS hands
to another program: web and mail addresses. Any other kind, a file or smb
address among them, is refused.")

(defun address-scheme (address)
  "The scheme ADDRESS begins with, before its first colon, in lower case; an
empty string when it has none."
  (string-downcase (subseq address 0 (or (position #\: address) 0))))

(defun open-address-p (address)
  "True when ADDRESS is of a kind OPEN-ADDRESS hands on (*OPEN-ADDRESS-SCHEMES*)."
  (and (member (address-scheme address) *open-address-schemes* :test #'string=) t))

(defun address-shown (address)
  "ADDRESS short, for a question: its scheme and the host a browser would go to
\(https://example.org), what stands before an @ there left out, as it may be
written to look like another host; for any other kind what comes before a
question mark. It takes 60 columns at most, cut at its start, for a host's
end says whose it is."
  (let* ((address (remove-if (lambda (c) (find c '(#\Tab #\Newline #\Return))) address))
         (scheme (address-scheme address))
         (short (if (member scheme '("http" "https" "ftp") :test #'string=)
                    ;; as a browser reads it: any / and \ after the colon passed over, a \ ending the host as / does
                    (let* ((after (1+ (length scheme)))
                           (start (or (position-if-not (lambda (c) (find c "/\\")) address :start after)
                                      (length address)))
                           (end (or (position-if (lambda (c) (find c "/\\?#")) address :start start)
                                    (length address)))
                           (at (position #\@ address :start start :end end :from-end t)))
                      (format nil "~a://~a" (subseq address 0 (length scheme))
                              (subseq address (if at (1+ at) start) end)))
                    (subseq address 0 (position #\? address)))))
    (if (<= (tuatara.display:string-columns short) 60)
        short
        ;; the last characters that fit after the …
        (let ((from (length short)) (used 1))
          (loop while (plusp from)
                do (let* ((start (tuatara.text:string-cluster-start short from))
                          (more (tuatara.display:string-columns short :start start :end from)))
                     (when (> (+ used more) 60) (return))
                     (incf used more)
                     (setf from start)))
          (concatenate 'string "…" (subseq short from))))))

(defun open-address (address)
  "Hand ADDRESS, a web or mail address, to the desktop's program after asking
\(a link followed in Org or a terminal), or to the one
*OPEN-EXTERNALLY-PROGRAMS* gives its scheme (x-scheme-handler/https,
x-scheme-handler/mailto). An address of any other kind
\(*OPEN-ADDRESS-SCHEMES*) is refused, and that is said."
  (let* ((asked address)
         (address (mail-address-kept-safe address))
         (type (format nil "x-scheme-handler/~a" (address-scheme address))))
    (multiple-value-bind (program arguments given label) (and (open-address-p address) (external-opener type))
      (cond ((not (open-address-p address))
             (message "Links of the kind ~a are not opened: ~a" (address-scheme address) address))
            ((null program) (message "~a" (opener-missing given type)))
            ((not (yes-or-no-p* (format nil "Open ~a in ~a?" (address-shown address) label)
                                :details (format nil "~a~%~%It opens outside Tuatara.~:[~%What it asked for beyond ~
                                                      the address, subject and body is left out.~;~]~%"
                                                 address (string= address asked))))
             (message "Not opened"))
            (t (start-detached program (append arguments (list address)) :label "open address")
               (message "Opened ~a" address))))))
