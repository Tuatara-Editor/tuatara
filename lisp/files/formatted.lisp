;;;; lisp/files/formatted.lisp --- Files with formatted names: found, opened and made.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A formatted name says what a file holds and when it was made:
;;;; 20260927T213446--my-notes-on-the-garden__garden_project.org is the
;;;; identifier (the time it was made), the title, and the keywords, in the
;;;; form other note tools write, so that the names read the same there.

(in-package #:tuatara.defaults)

;;; Options

(define-setting *formatted-file-directory* "~/"
  "The directory of your files with formatted names.
open-file-formatted lists those in it and its subdirectories,
new-file-formatted makes new ones there, and the keywords in their names are
offered for every new file with a formatted name.
- a directory's name: your home directory unless set, (setf
  *formatted-file-directory* \"~/notes/\") in the init file."
  :values directory)

(define-setting *formatted-file-keywords* '()
  "Keywords offered for a new file with a formatted name, besides the keywords in
the names of the files in *FORMATTED-FILE-DIRECTORY*.
Set your own in the init file: (setf *formatted-file-keywords* '(\"project\"
\"garden\")).
- nil: none besides those, as standard.
- a list of texts: the keywords offered."
  :values (list-of string))

(define-setting *formatted-file-sort-keywords* t
  "Whether the keywords of a formatted name are put in alphabetical order.
- t: in alphabetical order.
- nil: as given."
  :values boolean)

(define-setting *formatted-file-prompts* '(:title :subdirectory :keywords :file-type :template)
  "What new-file-formatted asks for a new file, in the order of the list.
- :title: the title.
- :subdirectory: the subdirectory, of *FORMATTED-FILE-DIRECTORY*.
- :keywords: the keywords.
- :file-type: one of *FORMATTED-FILE-TYPES*; when this is not asked,
  *FORMATTED-FILE-TYPE* is used.
- :template: blank, or one of your note templates' files, asked only when there
  are any."
  :values (list-of (member :title :subdirectory :keywords :file-type :template)))

(define-setting *formatted-file-extension* ""
  "The end of a new file's name that find-file-formatted offers when it asks for
one (New file EXTENSION).
Nothing typed there takes it.
- text: as \"org\" or \".org\".
- \"\" or nil: none offered, as standard, when nothing typed gives a name with
  no end."
  :values (or (member nil) string))

(define-setting *formatted-file-type* :org
  "The kind of a new file when *FORMATTED-FILE-PROMPTS* does not ask, and the one
offered first when it does.
- a keyword: the name of a kind in *FORMATTED-FILE-TYPES*, :org as standard."
  :values keyword)

(defparameter *formatted-file-org-header*
  "#+title: {title}
#+date: {date}
#+filetags: {keywords}
#+identifier: {identifier}

#+options: toc:t tags:nil
#+export_exclude_tags: noexport
#+export_select_tags: export
#+property: header-args :mkdirp yes

"
  "The header of a new Org file with a formatted name, as standard.")

(defparameter *formatted-file-text-header*
  "title:      {title}
date:       {date}
tags:       {keywords}
identifier: {identifier}
---------------------------

"
  "The header of a new plain text file with a formatted name, as standard.")

(defparameter *formatted-file-markdown-header*
  "---
title:      {title}
date:       {date}
tags:       {keywords}
identifier: {identifier}
---

"
  "The header of a new Markdown file with a formatted name, as standard.")

(defun formatted-file-type-entry-p (entry)
  "True when ENTRY can be an entry of *FORMATTED-FILE-TYPES*, (NAME EXTENSION STYLE
HEADER)."
  (and (alexandria:proper-list-p entry) (>= (length entry) 4)
       (destructuring-bind (name extension style header &rest more) entry
         (declare (ignore more))
         (and name (symbolp name) (stringp extension) (member style '(:org :text :markdown)) (stringp header)))
       t))

(define-setting *formatted-file-types*
  (list (list :org ".org" :org *formatted-file-org-header*)
        (list :text ".txt" :text *formatted-file-text-header*)
        (list :markdown ".md" :markdown *formatted-file-markdown-header*)
        (list :org-encrypted ".org.gpg" :org *formatted-file-org-header*)
        (list :text-encrypted ".txt.gpg" :text *formatted-file-text-header*)
        (list :markdown-encrypted ".md.gpg" :markdown *formatted-file-markdown-header*))
  "The kinds of files with formatted names.
The kinds ending in .gpg are encrypted when saved, their text never written as
it is; a name ending in .age is refused. SET-FORMATTED-FILE-HEADER changes a
header.
- a list of (NAME EXTENSION STYLE HEADER): the end of the file's name, how its
  header writes the date and keywords, and the header a new file begins with.
  In HEADER, {title}, {date}, {keywords} and {identifier} stand for the file's
  own.
- STYLE :org: writes the date [2026-09-27 Sun 21:34] and the keywords
  :garden:project:.
- STYLE :text: writes 2026-09-27 and garden project.
- STYLE :markdown: writes 2026-09-27T21:34:46+02:00, [\"garden\", \"project\"],
  and the title and identifier in quotes."
  :values (list-of (such "(NAME EXTENSION STYLE HEADER)" formatted-file-type-entry-p)))

(defun tuatara-user:set-formatted-file-header (kind header)
  "Make HEADER the header new files of KIND begin with, KIND a name in
*FORMATTED-FILE-TYPES* (:org, :text, :markdown). In HEADER,
{title}, {date}, {keywords} and {identifier} stand for the file's own:
(set-formatted-file-header :org (format nil \"#+title: {title}~%#+date: {date}~2%\"))."
  (let ((type (assoc kind *formatted-file-types*)))
    (unless type
      (refuse "~s is no kind of file; use one of ~{~(~s~)~^ ~}" kind (mapcar #'first *formatted-file-types*)))
    (setf *formatted-file-types*
          (substitute (list* (first type) (second type) (third type) header (nthcdr 4 type)) type
                      *formatted-file-types*))
    kind))

(defvar *note-templates-directory* nil
  "The directory of your own templates for new notes (NOTE-TEMPLATES-DIRECTORY);
NIL, as standard, for note-templates/ in the configuration directory.")

(defun note-templates-directory ()
  "Where your own templates for new notes are: *NOTE-TEMPLATES-DIRECTORY*, or
note-templates/ in the configuration directory (~/.config/tuatara/note-templates/),
each a file NAME.org (or another ending) whose text a new note begins with
after its header, offered by NAME. In it %date% is today's date (2026-10-05)
and %author% your name."
  (or *note-templates-directory* (config-path "note-templates/")))

(defun formatted-templates ()
  "The templates a new note can begin with: blank, nothing after its header,
as (\"blank\" . \"\"), then each file in NOTE-TEMPLATES-DIRECTORY as (NAME
:FILE PATH), NAME its name without its ending, sorted."
  (let ((directory (directory-name (note-templates-directory))))
    (append (list (cons "blank" ""))
            (sort (loop for (name kind) in (tuatara.io:directory-entries directory)
                        when (and (eq kind :regular) (own-file-name-p name))
                          collect (list (subseq name 0 (or (position #\. name :from-end t) (length name)))
                                        :file (tuatara.io:path-join directory name)))
                  #'string< :key #'first))))

(defun formatted-template-text (template)
  "The text TEMPLATE, an entry of FORMATTED-TEMPLATES, begins a note with:
its own text, or its file's with %date% today's date and %author% your name."
  (let ((value (cdr template)))
    (if (and (consp value) (eq (first value) :file))
        (let* ((text (handling-errors-reported ("reading the template ~a" (first template))
                         (read-file-text (second value))
                       (error (e) (message "The template ~a could not be read: ~a" (first template) e) "")))
               (text (cl-ppcre:regex-replace-all "%date%" text (format-time "%Y-%m-%d" (get-universal-time)))))
          (cl-ppcre:regex-replace-all "%author%" text (lambda (match) (declare (ignore match)) (user-full-name))
                                      :simple-calls t))
        (or value ""))))

;;; Names

(defparameter *title-slug-dropped* "[]{}!@#$%^&*()+'\"?,.|;:~`‘’“”/="
  "Characters left out of the title part of a formatted name.")

(defparameter *keyword-slug-dropped* "[]{}!@#$%^&*()+'\"?,.|;:~`‘’“”/_ =-"
  "Characters left out of a keyword in a formatted name: its words are joined.")

(defun title-slug (title)
  "TITLE as the title part of a formatted name: in lower case, punctuation left
out, spaces, underscores and hyphens made single hyphens, none at either end."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for char across title
          do (cond ((find char *title-slug-dropped*))
                   ((or (char= char #\Space) (char= char #\_) (char= char #\-))
                    (when started (setf pending t)))
                   (t (when pending (write-char #\- out) (setf pending nil))
                      (write-char (char-downcase char) out)
                      (setf started t))))
    (get-output-stream-string out)))

(defun keyword-slug (keyword)
  "KEYWORD as a keyword of a formatted name: in lower case, its words joined,
punctuation left out."
  (string-downcase (remove-if (lambda (char) (find char *keyword-slug-dropped*)) keyword)))

(defun name-keywords (keywords)
  "KEYWORDS (strings) as a formatted name has them: made slugs, empty ones and
repeats dropped, sorted when *FORMATTED-FILE-SORT-KEYWORDS* says so."
  (let ((slugs (remove-duplicates (remove "" (mapcar #'keyword-slug keywords) :test #'string=)
                                  :test #'string= :from-end t)))
    (if *formatted-file-sort-keywords* (sort slugs #'string<) slugs)))

(defun time-identifier (time)
  "The identifier of a file made at universal TIME: 20260927T213446."
  (format-time "%Y%m%dT%H%M%S" time))

(defun identifier-time (identifier)
  "The universal time the IDENTIFIER of a formatted name (20260927T213446)
says, in local time; NIL when it says no time there is."
  (flet ((part (start end) (whole-number identifier :start start :end end)))
    (let ((year (part 0 4)) (month (part 4 6)) (day (part 6 8))
          (hour (part 9 11)) (minute (part 11 13)) (second (part 13 15)))
      (and (valid-date-p year month day) hour minute second (<= 0 hour 23) (<= 0 minute 59) (<= 0 second 59)
           (day-universal-time (day-number year month day) hour minute second)))))

(defun formatted-file-name (identifier title keywords extension &key (most 255))
  "The formatted name of a file: IDENTIFIER, then -- and TITLE's slug, then __
and the KEYWORDS joined by _, then EXTENSION (with its dot), each part left out
when empty, as in 20260927T213446--my-notes__garden_project.org. A title too
long for the name to take MOST octets, as many as a file's name may, is cut at
its end."
  (let ((title (title-slug title))
        (keywords (name-keywords keywords)))
    (flet ((name (title)
             (format nil "~a~:[--~a~;~*~]~:[__~{~a~^_~}~;~*~]~a"
                     identifier (zerop (length title)) title (null keywords) keywords extension)))
      (let ((over (- (tuatara.text:string-octet-length (name title)) most)))
        (name (if (plusp over)
                  (let ((room (max 0 (- (tuatara.text:string-octet-length title) over))))
                    (string-right-trim "-" (tuatara.io:fit-name title :most room)))
                  title))))))

(defun name-extension (name)
  "The end of file NAME that says its kind: .org, or .org.gpg for an encrypted
one; an empty string when it has none."
  (let ((dot (position #\. name :from-end t)))
    (cond ((or (null dot) (zerop dot)) "")
          ((encrypted-name-p name)
           (let ((inner (position #\. name :from-end t :end dot)))
             (if (and inner (plusp inner)) (subseq name inner) (subseq name dot))))
          (t (subseq name dot)))))

(defun identifier-at-start-p (name)
  "True when NAME begins with an identifier: eight digits, T, six digits.
IDENTIFIER-OCTETS-P tells the same of a name still in octets."
  (and (>= (length name) 15)
       (whole-number name :end 8 :digits-only t)
       (char= (char name 8) #\T)
       (whole-number name :start 9 :end 15 :digits-only t)))

(defun name-keyword-list (name)
  "The keywords in the formatted file NAME: after __, up to the next part or
the extension (NAME-PARTS)."
  (nth-value 3 (name-parts name)))

(defparameter *name-part-markers* '("==" "--" "__" "@@")
  "What begins each part of a formatted name after its identifier: == the
signature, -- the title, __ the keywords, @@ an identifier not at the start.")

(defun name-parts (name)
  "The parts of the formatted file NAME, as four values: its identifier, its
signature, its title and its keywords (a list), NIL for those it has not;
20260503T131940==5=2--my-title__garden_project.org has all four."
  (let* ((base (file-name-base-of name))
         (end (length base))
         (identifier nil) (signature nil) (title nil) (keywords nil)
         (pos 0))
    (when (identifier-at-start-p base)
      (setf identifier (subseq base 0 15) pos 15))
    (loop while (< (1+ pos) end)
          do (let ((marker (subseq base pos (+ pos 2))))
               (unless (member marker *name-part-markers* :test #'string=) (return))
               (let* ((next (loop for i from (+ pos 2) below (1- end)
                                  when (member (subseq base i (+ i 2)) *name-part-markers* :test #'string=)
                                    return i
                                  finally (return end)))
                      (text (subseq base (+ pos 2) next)))
                 (cond ((string= marker "==") (setf signature text))
                       ((string= marker "--") (setf title text))
                       ((string= marker "__") (setf keywords (tuatara.text:split-words text "_")))
                       (t (setf identifier text)))
                 (setf pos next))))
    (values identifier signature title keywords)))

(defun identifier-date (identifier)
  "The date an IDENTIFIER (20260927T213446) stands for, as 2026-09-27; the
identifier itself when it is not one."
  (if (and identifier (identifier-at-start-p identifier))
      (format nil "~a-~a-~a" (subseq identifier 0 4) (subseq identifier 4 6) (subseq identifier 6 8))
      (or identifier "")))

(defun formatted-file-type-for (extension)
  "The kind of file in *FORMATTED-FILE-TYPES* whose names end with EXTENSION, or NIL."
  (find extension *formatted-file-types* :key #'second :test #'string-equal))

;;; Headers

(defun header-date (style time)
  "Universal TIME as a header of STYLE writes it: [2026-09-27 Sun 21:34] in
Org, 2026-09-27 in text, 2026-09-27T21:34:46+13:00 in Markdown."
  (ecase style
    (:org (org-timestamp-text time))
    (:text (format-time "%F" time))
    (:markdown (format-time "%FT%T%:z" time))))

(defun header-keywords (style keywords)
  "KEYWORDS (slugs) as a header of STYLE writes them."
  (ecase style
    (:org (if keywords (format nil ":~{~a:~}" keywords) ""))
    (:text (format nil "~{~a~^  ~}" keywords))
    (:markdown (format nil "[~{~s~^, ~}]" keywords))))

(defun fill-header (header values)
  "HEADER with each {name} in VALUES, an alist of (NAME . TEXT), replaced."
  (let ((out (make-string-output-stream)) (i 0))
    (loop
      (let ((open (search "{" header :start2 i)))
        (unless open (write-string header out :start i) (return))
        (let* ((close (position #\} header :start open))
               (value (and close (cdr (assoc (subseq header (1+ open) close) values :test #'string=)))))
          (cond (value (write-string header out :start i :end open)
                       (write-string value out)
                       (setf i (1+ close)))
                (t (write-string header out :start i :end (1+ open))
                   (setf i (1+ open)))))))
    (get-output-stream-string out)))

(defun formatted-file-header-text (type title keywords identifier time)
  "The header a new file of TYPE (an entry of *FORMATTED-FILE-TYPES*) begins with."
  (destructuring-bind (name extension style header) type
    (declare (ignore name extension))
    (let ((quoted (eq style :markdown)))
      (fill-header header
                   (list (cons "title" (if quoted (format nil "~s" title) title))
                         (cons "date" (header-date style time))
                         (cons "keywords" (header-keywords style (name-keywords keywords)))
                         (cons "identifier" (if quoted (format nil "~s" identifier) identifier)))))))

;;; Reading a note's front matter

(defun note-header (lines style &key cut)
  "Where the header of a note is among LINES, its first lines, as three values:
the first line of it, the line after it, and how its fields are written, :ORG
\(#+title: X), :TEXT and :YAML (title: X) or :TOML (title = X). The first two
are the same when it has none: where a header would go. STYLE is the note's
\(*FORMATTED-FILE-TYPES*). In Org the comment lines and the drawer of
properties at the top stay before the header, which is keyword lines, with
comments among them. A text file's is fields, with title or tags among them, and
a line of dashes under them. Markdown's is what stands between two lines of ---
\(YAML) or of +++ (TOML), those lines counted. With CUT, LINES are not all of
the note, and a header they do not see the end of reaches to their end."
  (flet ((bare (n) (and (< n (length lines)) (string-right-trim '(#\Return #\Space #\Tab) (elt lines n))))
         (dashes-p (line) (and (plusp (length line)) (every (lambda (c) (char= c #\-)) line))))
    (ecase style
      (:org
       (let ((at 0) (start 0) (end nil))
         ;; what stays before the header: comments and the drawer, empty lines between them
         (loop for line = (bare at)
               while (and line (or (string= line "") (header-comment-p line) (string-equal line ":PROPERTIES:")))
               do (if (string-equal line ":PROPERTIES:")
                      (let ((closed (loop for n from (1+ at) below (length lines)
                                          when (string-equal (string-left-trim " " (bare n)) ":END:") return n)))
                        (if closed (setf at (1+ closed) start at) (return)))
                      (progn (incf at) (unless (string= line "") (setf start at)))))
         (loop for n from at
               for line = (bare n)
               while (and line (or (header-field-parts line :org) (header-comment-p line)))
               unless (header-comment-p line) do (setf end (1+ n)))
         (if end (values at end :org) (values start start :org))))
      (:text
       (let* ((end (or (loop for n from 0 below (length lines)
                             unless (header-field-parts (bare n) :text) return n)
                       (length lines)))
              (told (loop for n from 0 below end
                            thereis (member (header-field-parts (bare n) :text) '("title" "tags")
                                            :test #'string-equal))))
         (values 0 (cond ((not told) 0) ((dashes-p (bare end)) (1+ end)) (t end)) :text)))
      (:markdown
       (let* ((fence (find (bare 0) '("---" "+++") :test #'equal))
              (closed (and fence (loop for n from 1 below (length lines) when (string= fence (bare n)) return n))))
         (values 0 (cond (closed (1+ closed)) ((and fence cut) (length lines)) (t 0))
                 (if (equal fence "+++") :toml :yaml)))))))

(defun header-comment-p (line)
  "True when LINE of an Org file is a comment: # alone, or before a space."
  (and (uiop:string-prefix-p "#" line) (or (= (length line) 1) (char= (char line 1) #\Space))))

(defun header-field-parts (line syntax)
  "The name of the field LINE of a header gives, written as SYNTAX (NOTE-HEADER)
writes them, and as a second value where what it says begins in LINE; NIL for
another line."
  (multiple-value-bind (start end starts ends)
      ;; each scanner made once, not for every line
      (cl-ppcre:scan (ecase syntax
                       (:org (load-time-value (cl-ppcre:create-scanner "^#\\+([^\\s:]+):[ \\t]*") t))
                       ((:text :yaml) (load-time-value (cl-ppcre:create-scanner "^([\\w-]+)[ \\t]*:[ \\t]*") t))
                       (:toml (load-time-value (cl-ppcre:create-scanner "^([\\w-]+)[ \\t]*=[ \\t]*") t)))
                     line)
    (and start (values (subseq line (aref starts 0) (aref ends 0)) end))))

(defun header-field-names (syntax)
  "What a header written as SYNTAX (NOTE-HEADER) calls the title and the
keywords, as two values."
  (values "title" (if (eq syntax :org) "filetags" "tags")))

(defun without-order-mark (text)
  "TEXT without the byte order mark (BOM) it may begin with, and as a second
value that mark, or an empty string."
  (if (and (plusp (length text)) (char= (char text 0) (code-char #xFEFF)))
      (values (subseq text 1) (subseq text 0 1))
      (values text "")))

(defun front-matter (head style &key (cut (>= (length head) 4096)))
  "The title, the tags and the identifier HEAD, the start of a note, gives in
its front matter, its header (NOTE-HEADER) read as a note of STYLE (:org,
:markdown, :text) has it, as three values: what its #+title:, #+filetags: and
#+identifier: lines say in Org, its title, tags and identifier fields in
Markdown and text, the identifier only when it is one (20260927T213446). A
title in double quotes is read as written in them (\" a quote); the tags a
list of words, as :a:b: in Org, [\"a\", \"b\"] in Markdown, a  b in text. NIL
for a title it has not, or an empty one, for no tags and for no identifier.
Only the first 4096 characters of HEAD are looked at; CUT is true when they
may not be the whole note."
  (let ((lines (mapcar (lambda (line) (string-right-trim '(#\Return #\Space #\Tab) line))
                       (uiop:split-string (without-order-mark (subseq head 0 (min (length head) 4096)))
                                          :separator '(#\Newline))))
        (title nil) (tags nil) (identifier nil))
    (flet ((unquoted (value)
             (if (and (>= (length value) 2) (char= (char value 0) #\") (char= (char value (1- (length value))) #\"))
                 (cl-ppcre:regex-replace-all "\\\\([\"\\\\])" (subseq value 1 (1- (length value))) "\\1")
                 value)))
      (multiple-value-bind (start end syntax) (note-header lines style :cut cut)
        (multiple-value-bind (title-name tags-name) (header-field-names syntax)
          (loop for line in (subseq lines start end)
                ;; what follows the first table of TOML is in that table
                until (and (eq syntax :toml) (uiop:string-prefix-p "[" line))
                do (multiple-value-bind (name from) (header-field-parts line syntax)
                     (cond ((null name))
                           ((and (string-equal name title-name) (null title))
                            (setf title (if (eq syntax :org) (subseq line from) (unquoted (subseq line from)))))
                           ((and (string-equal name tags-name) (null tags))
                            (setf tags (tuatara.text:split-words (string-trim "[]" (subseq line from))
                                                                 (if (eq syntax :org)
                                                                     '(#\: #\Space #\Tab)
                                                                     '(#\, #\" #\' #\Space #\Tab)))))
                           ((and (string-equal name "identifier") (null identifier))
                            (setf identifier (unquoted (subseq line from))))))))))
    (values (and title (plusp (length title)) title)
            tags
            (and identifier (= (length identifier) 15) (identifier-at-start-p identifier)
                 (identifier-time identifier) identifier))))

(defun note-front-matter (path)
  "The title, the tags and the identifier the note at PATH gives in its front
matter (FRONT-MATTER), as three values, read from its first lines as
TUATARA.IO:FILE-HEAD reads them, untouched; NIL for a file of no kind notes
are kept in (*FORMATTED-FILE-TYPES*) or one that cannot be read."
  (let* ((type (formatted-file-type-for (name-extension (tuatara.io:native-file-name path))))
         (octets (and type (tuatara.io:file-head path 4096))))
    (and octets (front-matter (tuatara.text:lenient-string octets) (third type) :cut (>= (length octets) 4096)))))

;;; Listing the notes

(defun formatted-file-group (relative)
  "The group a file with a formatted name is listed under among them: the
subdirectory it is in, else the end of its name that says its kind (org, md,
org.gpg)."
  (let ((slash (position #\/ relative :from-end t)))
    (if slash
        (subseq relative 0 (1+ slash))
        (let ((extension (name-extension relative)))
          (if (plusp (length extension)) (subseq extension 1) "Other files")))))

(defun formatted-file-candidate (relative stamp &optional (now (get-universal-time)))
  "The completion candidate for the file at RELATIVE (its path from
*FORMATTED-FILE-DIRECTORY*, whose STAMP is known or NIL): matched by that path,
listed under its FORMATTED-FILE-GROUP, shown as three columns, its date, its
title and its signature and keywords, with its size and when it last changed
at the right."
  (multiple-value-bind (identifier signature title keywords) (name-parts (tuatara.io:native-file-name relative))
    (make-candidate relative
                    :group (formatted-file-group relative)
                    :columns (list (list (identifier-date identifier) :list-date)
                                   (list (or title "") nil)
                                   (list (format nil "~@[=~a  ~]~{~a~^ ~}" signature keywords)
                                         :completion-formatted-keywords))
                    :annotation (and stamp
                                     (list (list (octets-words (tuatara.io:stamp-size stamp)) :list-size -8)
                                           (list (age-words (tuatara.io:stamp-mtime stamp) now) :list-date -12))))))

(defun formatted-file-entry (relative stamp-of now)
  "The file at RELATIVE, its path from *FORMATTED-FILE-DIRECTORY*, as the
lists of your files with formatted names hold it: (RELATIVE MTIME
CANDIDATE), MTIME when it last changed (0 when unknown), CANDIDATE its
FORMATTED-FILE-CANDIDATE; STAMP-OF, a function, gives what the system says of
the file, NOW the time its age is told from."
  (let ((stamp (funcall stamp-of)))
    (list relative (if stamp (tuatara.io:stamp-mtime stamp) 0) (formatted-file-candidate relative stamp now))))

(defun listed-at-once (root keep entry now)
  "The files LIST-FORMATTED-FILES gives at once, with KEEP and ENTRY as it takes
them and the time NOW, and as a second value true; NIL and NIL when ROOT is not
kept read, or KEEP takes longer than TUATARA.RUNTIME:*SLOW-CALL-SECONDS*."
  (multiple-value-bind (files indexed) (indexed-files root)
    (when indexed
      (let ((left (* tuatara.runtime:*slow-call-seconds* internal-time-units-per-second)))
        (flet ((kept-p (relative)
                 (let ((began (get-internal-real-time)))
                   (prog1 (funcall keep relative)
                     (when (minusp (decf left (- (get-internal-real-time) began)))
                       (tuatara.runtime:leave-as-slow))))))
          (let ((all nil))
            ;; left as slow, ALL stays false
            (values (tuatara.runtime:stoppable-work ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
                      (prog1 (loop for (relative . stamp) in files
                                   when (and (identifier-at-start-p (tuatara.io:native-file-name relative))
                                             (kept-p relative))
                                     collect (let ((stamp stamp)) (funcall entry relative (lambda () stamp) now)))
                        (setf all t)))
                    all)))))))

(defun list-formatted-files (root &key (keep (constantly t)) (entry #'formatted-file-entry))
  "Start listing your files with formatted names in the directory ROOT and
under it, those whose path from ROOT KEEP is true of (a function of it),
each as ENTRY makes it (a function of that path, a function giving the
file's stamp, and the time now; see FORMATTED-FILE-ENTRY). Two values: all of
them at once, the ones changed last first, when ROOT is kept read
\(*INDEXED-DIRECTORIES*), KEEP and ENTRY called here for each file the index
holds, so both are to be quick; else NIL and a GATHERING that finds them in
the background, KEEP and ENTRY called there, nothing read on the editor's
thread. So it is too when a pattern KEEP matches (TUATARA.RUNTIME:STOPPABLE)
takes long here, in one file or in all."
  (let ((now (get-universal-time)))
    (multiple-value-bind (files listed) (listed-at-once root keep entry now)
      (if listed
          (values files nil)
          (values nil
                  (start-gathering
                   "tuatara listing formatted files"
                   (lambda (give cancel)
                     (files-under root :cancel cancel
                                       :each (lambda (path relative)
                                               (when (and (identifier-at-start-p (tuatara.io:native-file-name path))
                                                          (funcall keep relative))
                                                 (funcall give (funcall entry relative
                                                                        (lambda ()
                                                                          (tuatara.io:path-stamp path :failure nil))
                                                                        now))))))))))))

(defun call-with-formatted-files (function &key (root (directory-name *formatted-file-directory*))
                                                 (keep (constantly t)) (predicate #'>) (key #'second))
  "Call FUNCTION while your files with formatted names in ROOT and under it
are listed (LIST-FORMATTED-FILES), those KEEP is true of, and return what it
returns; the listing stops then. FUNCTION is called with two arguments: a
function giving those listed so far, each (RELATIVE MTIME CANDIDATE), in the
order PREDICATE gives their KEY (the ones changed last first as standard), a
list to be read before the source is asked again, which may change it;
and the SOURCE for COMPLETING-READ that takes in those found since in the
background and tells how many there are (all at once when ROOT is kept
read)."
  (multiple-value-bind (kept gathering) (list-formatted-files root :keep keep)
    (let ((entries (stable-sort kept predicate :key key)))
      (unwind-protect
           (funcall function
                    (lambda () entries)
                    (if gathering
                        (gathering-source gathering
                                          (lambda (new)
                                            (when new
                                              ;; merged in place, the list under a new first cons: a list
                                              ;; given before is not to be read once more are found
                                              (let ((merged (merge 'list entries (stable-sort new predicate :key key)
                                                                   predicate :key key)))
                                                (setf entries (cons (car merged) (cdr merged)))))
                                            (length entries)))
                        (lambda () (values nil nil (length entries)))))
        (when gathering (stop-gathering gathering))))))

(defun read-formatted-file (prompt &key (keep (constantly t)) (predicate #'>) (key #'second) none preview)
  "Ask PROMPT for one of your files with formatted names, those in
*FORMATTED-FILE-DIRECTORY* and its subdirectories whose path from there KEEP is
true of, chosen by any part of the name. They are listed under their
subdirectory or their kind, in the order PREDICATE gives their KEY (the ones
changed last first as standard; see CALL-WITH-FORMATTED-FILES). Each is shown as
its date, its title and its keywords, with its size and when it changed at the
right. They are listed in the background as you type, the list growing as they
are found (at once, when the directory is one of *INDEXED-DIRECTORIES*). The
prompt says NONE (\"none in\" the directory as standard) when there are none.
\\<minibuffer>\\[minibuffer-finish] takes the best match once all are listed, or
at once the one you moved to. With PREVIEW and *PREVIEW-FORMATTED-FILES*, the
file selected is shown meanwhile, opened safely. Returns the path of the one
chosen from that directory, or NIL and what was typed when it is none of them."
  (let ((root (directory-name *formatted-file-directory*)))
    (call-with-formatted-files
     (lambda (listed source)
       (let* ((seen nil) (shown '()) (paths '())
              (chosen
                (flet ((fresh (entries)
                         ;; the candidates and the paths made again only when the files listed change
                         (unless (eq entries seen)
                           (setf seen entries shown (mapcar #'third entries) paths (mapcar #'first entries)))))
                  (call-with-window-preview
                      (lambda (candidate made)
                        (preview-file-buffer (concatenate 'string root (candidate-string candidate)) made))
                      (lambda (show)
                        (completing-read prompt
                                         (lambda (input) (declare (ignore input)) (fresh (funcall listed)) shown)
                                         :require-match t :history (lambda () (fresh (funcall listed)) paths)
                                         :separator (code-char 0) :source source
                                         :none (or none (format nil "none in ~a" (abbreviated-path root)))
                                         :preview (and preview *preview-formatted-files* show)))))))
         (if (find chosen (funcall listed) :key #'first :test #'equal)
             chosen
             (values nil chosen))))
     :root root :keep keep :predicate predicate :key key)))

;;; Asking

(defun list-formatted-keywords ()
  "Start finding the keywords in the names of your files with formatted names
(LIST-FORMATTED-FILES), for READ-KEYWORDS: two values, the keywords of each
file at once when the directory is kept read, else NIL and the GATHERING
finding them in the background."
  (list-formatted-files (directory-name *formatted-file-directory*)
                        :entry (lambda (relative stamp-of now)
                                 (declare (ignore stamp-of now))
                                 (name-keyword-list (tuatara.io:native-file-name relative)))))

(defun read-keywords (prompt &optional (listing nil listing-given) details)
  "Ask for keywords with PROMPT, separated by commas, completing each on the
keywords offered: *FORMATTED-FILE-KEYWORDS*, then those in the names of your
files with formatted names, each once, those found in the background while
the question is open (LISTING, what LIST-FORMATTED-KEYWORDS gives as a list,
when started before; what this question takes of it is kept in its first,
for the next question, and the caller stops it; else it is started and
stopped here). \\<minibuffer>\\[minibuffer-finish] takes the
selected one, \\[minibuffer-complete] puts it in, \\[minibuffer-submit-input]
takes what is typed. A keyword typed whole, or the start of one, selects it;
any other word selects the line typed, a new keyword that
\\[minibuffer-finish] takes as typed (READ-SEVERAL). While no keyword is
begun, an empty line comes first, selected: no keywords, or no more. DETAILS
are shown beside the question while it is open. Returns a list of strings."
  (let ((offered '()) (seen (make-hash-table :test 'equal)))
    (flet ((offer (keywords)
             (dolist (keyword keywords)
               (unless (gethash keyword seen)
                 (setf (gethash keyword seen) t)
                 (push keyword offered)))
             (hash-table-count seen)))
      (offer *formatted-file-keywords*)
      (let ((listing (if listing-given listing (multiple-value-list (list-formatted-keywords)))))
        (destructuring-bind (kept gathering) listing
          (mapc #'offer kept)
          (unwind-protect
               (read-several prompt (lambda () (reverse offered))
                             :none "no keywords" :more "no more keywords" :details details
                             :source (and gathering
                                          (gathering-source gathering
                                                            (lambda (new)
                                                              (dolist (keywords new)
                                                                (offer keywords)
                                                                (push keywords (first listing)))
                                                              (hash-table-count seen)))))
            (when (and gathering (not listing-given)) (stop-gathering gathering))))))))

(defun read-formatted-extension ()
  "Ask for the end of a new file's name, as free text: org, md, txt or any
other, with a default; nothing typed takes *FORMATTED-FILE-EXTENSION*, which
the prompt names (default org) when there is one, and a lone dot none. Returns
it with a dot before it (typed or not), or \"\" for none."
  (let* ((offered (string-trim " ." (or *formatted-file-extension* "")))
         (typed (read-string (if (plusp (length offered))
                                 (format nil "New file EXTENSION (default ~a): " offered)
                                 "New file EXTENSION: ")
                             :trim t))
         (text (if (zerop (length typed)) offered (string-trim "." typed))))
    (if (zerop (length text)) "" (concatenate 'string "." text))))

(defun identifier-octets-p (octets)
  "True when OCTETS, a file's name, begin with an identifier as TIME-IDENTIFIER
writes one: eight digits, T and six digits. As IDENTIFIER-AT-START-P, for names
not yet read as text, which a whole directory of them is not worth."
  (and (>= (length octets) 15)
       (loop for i below 15
             always (if (= i 8) (= (aref octets i) 84) (<= 48 (aref octets i) 57)))))

(defun identifiers-taken (directory)
  "The identifiers the names of the files in DIRECTORY begin with, a table of
them, for UNIQUE-IDENTIFIER. Only the names are read, nothing examined.
Complexity: one pass over the names of DIRECTORY."
  (let ((taken (make-hash-table :test 'equal)))
    (dolist (name (tuatara.io:directory-names directory :keep #'identifier-octets-p) taken)
      (setf (gethash (subseq name 0 15) taken) t))))

(defun unique-identifier (directory time &optional (taken (identifiers-taken directory)))
  "The identifier for a file made in DIRECTORY at universal TIME: that of the
next second when a file there has it already. TAKEN, the identifiers there
\(IDENTIFIERS-TAKEN), is read from DIRECTORY unless given; the identifier
given is added to it, so that one table serves many files made there one
after another."
  (loop for identifier = (time-identifier time)
        while (gethash identifier taken)
        do (incf time)
        finally (setf (gethash identifier taken) t)
                (return identifier)))

(defun formatted-file-start-text (type title keywords identifier time template)
  "The text a new file with a formatted name begins with: the header of its
TYPE (an entry of *FORMATTED-FILE-TYPES*, or NIL for none) saying TITLE,
KEYWORDS, IDENTIFIER and TIME, then TEMPLATE's text."
  (concatenate 'string (if type (formatted-file-header-text type title keywords identifier time) "") template))

(defun make-formatted-file (directory title keywords extension
                            &key (template "") (time (get-universal-time)) write header)
  "Make a new buffer for a file in DIRECTORY with a formatted name from TITLE,
KEYWORDS (strings), the time and EXTENSION, beginning with the header of its
kind (*FORMATTED-FILE-TYPES*), or HEADER, a header written as those are, when
given, then TEMPLATE, point after them, and show it. Nothing is written until
it is saved. Returns the buffer, or NIL (said) for a name that says encrypted
but is no .gpg name, or one there already. With WRITE, the file is written at
once instead and its path returned, unless its name says encrypted: that one
is made when its buffer is saved."
  (let* ((directory (directory-name directory))
         (identifier (unique-identifier directory time))
         (name (formatted-file-name identifier title keywords extension))
         (path (concatenate 'string directory name))
         (kind (formatted-file-type-for extension))
         (type (if (and kind header) (list (first kind) (second kind) (third kind) header) kind)))
    (cond ((unencryptable-name-p name)
           (message "~a is not made: only .gpg files can be encrypted" name)
           nil)
          ((tuatara.io:path-stamp path :follow nil)
           (message "~a is there already: not made" (abbreviated-path path))
           nil)
          ((and write (not (encrypted-name-p name)))
           (tuatara.io:write-text-file
            (tuatara.text:string->rope (formatted-file-start-text type title keywords identifier time template))
            path :expected nil)
           path)
          (t
           (let ((buffer (tuatara.io:visit-file path))
                 (text (formatted-file-start-text type title keywords identifier time template)))
             (when (plusp (length text))
               (tuatara.buffer:buffer-insert buffer 0 text)
               (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer)))
             (show-buffer buffer)
             (say-new-file-directory buffer)
             buffer)))))

(defun file-name-base-of (name)
  "NAME without its extension (NAME-EXTENSION)."
  (subseq name 0 (- (length name) (length (name-extension name)))))

(define-command find-file-formatted (:cursors :once)
  "Visit a file, or make a new one with a formatted name. A name that exists is
visited as find-file visits it. The directory typed, taken as it is (the line
typed is selected while it ends in /), makes a new file there, asking its title,
the end of its name (free text, *FORMATTED-FILE-EXTENSION* the default) and its
keywords. A new name asks for a title (the name typed to begin with), the end of
its name when it has none, and keywords, separated by commas
\(\\<minibuffer>\\[minibuffer-complete] completes the one being typed, on those
in *FORMATTED-FILE-KEYWORDS* and in the names of your files). The file is made
in the directory typed, named from them and the time, with the end of the name
typed: 20260927T213446--my-notes-on-the-garden__garden_project.org. It begins
with the header for its kind (*FORMATTED-FILE-TYPES*). A name is an identifier
from the time, -- and the title in lower case with hyphens, __ and the keywords
joined by _. Nothing is written until the file is saved."
  (flet ((ask (title extension)
           ;; the title (TITLE offered), the end of the name unless given, the keywords: three values
           (let* ((title (read-string "New file TITLE: " :initial title))
                  (extension (or extension (read-formatted-extension))))
             (values title extension (read-keywords "New file KEYWORDS: ")))))
    (multiple-value-bind (path new) (read-file-path "Find or create file: " :new-file t :note nil)
      (cond
        (new
         ;; the directory typed: a new file there, all of its name asked
         (multiple-value-bind (title extension keywords) (ask "" nil)
           (make-formatted-file path title keywords extension)))
        (path
         (let ((full (tuatara.io:native (tuatara.io:expand-path path))))
           (if (or (tuatara.io:path-stamp full)
                   (buffer-visiting full))
               (note-visited-path full (visit-path full))
               (multiple-value-bind (directory name) (tuatara.io:path-directory-and-name full)
                 (if (unencryptable-name-p name)
                     (message "~a is not made: only .gpg files can be encrypted" name)
                     ;; a name typed without its end: asked
                     (multiple-value-bind (title extension keywords)
                         (ask (file-name-base-of name)
                              (and (plusp (length (name-extension name))) (name-extension name)))
                       (note-chosen-path full)
                       (make-formatted-file directory title keywords extension)))))))))))

(defvar *formatted-file-subdirectory-history* '()
  "The directories chosen for new files, the latest first.")

(defun list-formatted-subdirectories ()
  "Start finding the subdirectories of *FORMATTED-FILE-DIRECTORY* (hidden ones
left out) in the background, for READ-FORMATTED-SUBDIRECTORY: the GATHERING
giving each, written short (ABBREVIATED-PATH)."
  (let ((root (directory-name *formatted-file-directory*)))
    (start-gathering
     "tuatara listing subdirectories"
     (lambda (give cancel)
       (files-under root :directories t :cancel cancel
                         :each (lambda (path relative)
                                 (declare (ignore relative))
                                 (funcall give (abbreviated-path path))))))))

(defun read-formatted-subdirectory (&optional (gathering (list-formatted-subdirectories)))
  "Ask for a directory of the files: *FORMATTED-FILE-DIRECTORY* or one of its
subdirectories (hidden ones left out), the one chosen last first; the
subdirectories are found in the background while the question is open (by
GATHERING, from LIST-FORMATTED-SUBDIRECTORIES, when started before), the
prompt saying how many so far."
  (let* ((directories (list (abbreviated-path (directory-name *formatted-file-directory*))))
         (tail directories)
         (count 1))
    (unwind-protect
         (completing-read "Select SUBDIRECTORY: " (lambda (input) (declare (ignore input)) directories)
                          :require-match t :history *formatted-file-subdirectory-history*
                          :separator (code-char 0)
                          :source (gathering-source gathering
                                                    (lambda (new)
                                                      (when new
                                                        (setf (cdr tail) (copy-list new)
                                                              tail (last tail))
                                                        (incf count (length new)))
                                                      count)))
      (stop-gathering gathering))))

(defun read-formatted-file-type ()
  "Ask for the kind of a new file, of *FORMATTED-FILE-TYPES* (those that can be
written), *FORMATTED-FILE-TYPE* the default, offered first. Returns the entry."
  (let* ((writable (remove-if (lambda (type) (unencryptable-name-p (concatenate 'string "x" (second type))))
                              *formatted-file-types*))
         (names (mapcar (lambda (type) (string-downcase (symbol-name (first type)))) writable))
         (chosen (completing-read "Select file TYPE: " names
                                  :require-match t
                                  :default (string-downcase (symbol-name *formatted-file-type*)))))
    (find chosen writable :key (lambda (type) (string-downcase (symbol-name (first type)))) :test #'string=)))

(defun read-formatted-template ()
  "The text a new file begins with after its header: asked for among
FORMATTED-TEMPLATES (blank and your note templates' files) when there are
two or more."
  (let ((templates (formatted-templates)))
    (if (rest templates)
        (let ((chosen (completing-read "Note template: " (mapcar #'car templates) :require-match t)))
          (formatted-template-text (assoc chosen templates :test #'string=)))
        (formatted-template-text (first templates)))))

(define-setting *note-template-file-limit* (* 16 1024 1024)
  "The most octets \\[insert-formatted-note-template] reads from a file that is
no note template.
A larger file is refused, and said so.
- a size: a whole number of octets, or words such as \"32M\"; 16 MB as standard."
  :values (octets 0 *))

(defun read-file-text (path)
  "The text of the file at PATH, read as UTF-8 (an octet that is none as ?),
nothing in it acted on; an error says so when it is larger than
*NOTE-TEMPLATE-FILE-LIMIT* octets."
  (tuatara.io:file-text path :limit *note-template-file-limit*
                             :too-large (lambda (name size)
                                          (declare (ignore size))
                                          (refuse "~a is larger than ~a (*note-template-file-limit*): not read"
                                                  (tuatara.io:native-file-name name)
                                                  (octets-words *note-template-file-limit*)))))

(define-command insert-formatted-note-template (:cursors :once)
  "Read a note template, or any file, into the current buffer at point: one
of your templates (blank, and each file in your note templates' directory,
NOTE-TEMPLATES-DIRECTORY), %date% and %author% filled in, or with
\"Another file...\" any file, as it is. The template's file is only read,
never opened, so saving the buffer never writes over it. When the buffer has
text already, asked first."
  (check-writable (current-buffer))
  (let* ((buffer (current-buffer))
         (templates (formatted-templates))
         (other "Another file...")
         (chosen (completing-read "Insert note template: "
                                  (append (mapcar (lambda (tp)
                                                    (make-candidate (first tp)
                                                                    :annotation (if (consp (cdr tp))
                                                                                    "note template"
                                                                                    "nothing")))
                                                  templates)
                                          (list (make-candidate other :annotation "any file, as it is")))
                                  :require-match t)))
    (let* ((path (and (string= chosen other) (read-file-path "Insert file: ")))
           (text (if path
                     (read-file-text (tuatara.io:native (tuatara.io:expand-path path)))
                     (formatted-template-text (assoc chosen templates :test #'string=))))
           (what (if path (tuatara.io:native-file-name path) chosen)))
      (cond ((zerop (length text)) (message "~a is empty: nothing inserted" what))
            ((and (plusp (tuatara.buffer:buffer-size buffer))
                  (not (y-or-n-p* (format nil "Insert ~a at point?" what)
                                  :details (format nil "~a has text already." (tuatara.buffer:buffer-name buffer)))))
             (message "Nothing inserted"))
            (t (let ((at (point)))
                 (tuatara.buffer:buffer-insert buffer at (text-for-buffer text buffer))
                 (goto at)
                 (message "Inserted ~a" what)))))))

(defun ask-formatted-file-answers (&key (title "") skip)
  "Ask what *FORMATTED-FILE-PROMPTS* says, in its order, but the questions
SKIP lists (:subdirectory, say), TITLE offered for the title; the
subdirectories and keywords to offer looked for in the background from the
first question on. Returns the directory (*FORMATTED-FILE-DIRECTORY*, or the
subdirectory chosen), the title, the keywords, the kind of file (an entry of
*FORMATTED-FILE-TYPES*) and the template's text, as five values."
  (let* ((prompts (remove-if (lambda (question) (member question skip)) *formatted-file-prompts*))
         (directory *formatted-file-directory*) (keywords '())
         (type (or (find *formatted-file-type* *formatted-file-types* :key #'first) (first *formatted-file-types*)))
         (template "") ; the blank one
         (subdirectories (and (member :subdirectory prompts) (list-formatted-subdirectories)))
         (keyword-listing (and (member :keywords prompts) (multiple-value-list (list-formatted-keywords)))))
    (unwind-protect
         (dolist (question prompts)
           (ecase question
             (:title (setf title (read-string "New file TITLE: " :initial title)))
             (:subdirectory (setf directory (read-formatted-subdirectory subdirectories))
                            (setf *formatted-file-subdirectory-history*
                                  (pushed-and-kept directory (remove directory *formatted-file-subdirectory-history*
                                                                     :test #'string=))))
             (:keywords (setf keywords (read-keywords "New file KEYWORDS: " keyword-listing)))
             (:file-type (setf type (read-formatted-file-type)))
             (:template (setf template (read-formatted-template)))))
      (when subdirectories (stop-gathering subdirectories))
      (when (second keyword-listing) (stop-gathering (second keyword-listing))))
    (values directory title keywords type template)))

(define-command new-file-formatted (:cursors :once)
  "Make a new file with a formatted name in *FORMATTED-FILE-DIRECTORY*:
asks what *FORMATTED-FILE-PROMPTS* says (as standard the title, the
subdirectory, the keywords, the kind of file and the template), and names it as
find-file-formatted does, with the header for its kind. Nothing is written
until it is saved."
  (multiple-value-bind (directory title keywords type template) (ask-formatted-file-answers)
    (make-formatted-file directory title keywords (second type) :template template)))

(define-command open-file-formatted (:cursors :once)
  "Open one of your files with formatted names, those in
*FORMATTED-FILE-DIRECTORY* and its subdirectories, choosing among them by any
part of the name: listed under their subdirectory or their kind, the ones
changed last first, each as its date, its title and its keywords, with its
size and when it changed at the right. The files are listed in the
background as you type, the list growing as they are found (at once, when
the directory is one of *indexed-directories*);
\\<minibuffer>\\[minibuffer-finish] takes the best match once all are listed,
or at once the one you moved to; with *preview-formatted-files*, the file
selected is shown meanwhile, opened safely. It makes no file:
new-file-formatted makes a new file there, and find-file-formatted a file
with a formatted name anywhere."
  (multiple-value-bind (chosen typed) (read-formatted-file "Open file: " :preview t)
    (if chosen
        (visit-path (concatenate 'string (directory-name *formatted-file-directory*) chosen))
        (message "~a is none of your files with formatted names" typed))))
