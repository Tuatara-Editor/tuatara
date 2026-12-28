;;;; test/org-redactions.lisp --- Text hidden in an Org note is in no exported file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test org-redactions
  :description "What {{{redact(...)}}} and {{{protect(...)}}} hide in an Org note is in no file made from it,
wherever in the note the call stands and whatever macro it is wrapped in: it is hidden, or the export is
refused with words.")

(defparameter *redaction-places*
  '(;; where it is hidden
    (:hidden "text" "Seen ~a there.")
    (:hidden "headline" "* About ~a~%Text")
    (:hidden "headline linked to" "* About ~a~%:PROPERTIES:~%:CUSTOM_ID: a~%:END:~%Text [[#a]]")
    (:hidden "title" "#+title: About ~a~%Text")
    (:hidden "title in bold" "#+title: About *~a*~%Text")
    (:hidden "title not printed" "#+title: About ~a~%#+options: title:nil~%Text")
    (:hidden "subtitle" "#+title: T~%#+subtitle: About ~a~%Text")
    (:hidden "author" "#+author: ~a~%Text")
    (:hidden "author not printed" "#+author: ~a~%#+options: author:nil~%Text")
    (:hidden "date" "#+date: ~a~%Text")
    (:hidden "keywords" "#+keywords: ~a~%Text")
    (:hidden "description" "#+description: ~a~%Text")
    (:hidden "title by its macro" "#+title: About ~a~%Text {{{title}}} and {{{keyword(TITLE)}}}")
    (:hidden "caption of a table" "#+caption: Of ~a~%| a | b |")
    (:hidden "caption of a picture" "#+caption: Of ~a~%[[./pic.png]]")
    (:hidden "caption of a block" "#+caption: Of ~a~%#+begin_src sh~%ls~%#+end_src")
    (:hidden "table cell" "| ~a | b |~%|---+---|~%| c | ~a |")
    (:hidden "list" "- ~a~%- ~a :: words")
    (:hidden "footnote" "Text[fn:1]~%~%[fn:1] Of ~a")
    (:hidden "inline footnote" "Text[fn:: Of ~a]")
    (:hidden "link's description" "[[https://x.example][about ~a]]")
    (:hidden "quote" "#+begin_quote~%~a~%#+end_quote")
    (:hidden "verse" "#+begin_verse~%~a~%#+end_verse")
    (:hidden "over lines" "Seen *~a* there~%and /~a/.")
    ;; where nothing is printed
    (:hidden "comment" "# ~a~%Text")
    (:hidden "comment block" "#+begin_comment~%~a~%#+end_comment~%Text")
    (:hidden "heading left out" "* One :noexport:~%: ~a~%* Two~%Text")
    ;; where it cannot be
    (:refused "attributes for the web" "#+attr_html: :alt ~a~%[[./pic.png]]")
    (:refused "attributes for LaTeX" "#+attr_latex: :width 3cm :options alt={~a}~%[[./pic.png]]")
    (:refused "attributes of a table" "#+attr_latex: :caption ~a~%| a |")
    (:refused "name" "#+name: ~a~%| a |")
    (:refused "short caption" "#+caption[~a]: Words~%| a |")
    (:refused "source block" "#+begin_src sh~%echo ~a~%#+end_src")
    (:refused "example block" "#+begin_example~%~a~%#+end_example")
    (:refused "title in an example block" "#+begin_example~%#+title: ~a~%#+end_example")
    (:refused "fixed width" ": ~a")
    (:refused "code" "Text =~a= text")
    (:refused "code in a title" "#+title: About =~a=~%Text")
    (:refused "code in an item's tag" "- =~a= :: words")
    (:refused "code in a caption" "#+caption: Of ~~~a~~~%| a |")
    (:refused "link's address" "[[https://x.example/~a][x]]")
    (:refused "link's address in a title" "#+title: [[https://x.example/~a][x]]~%Text")
    (:refused "property" "* One~%:PROPERTIES:~%:CUSTOM_ID: ~a~%:END:~%Text")
    (:refused "raw LaTeX" "#+latex: ~a~%Text")
    (:refused "LaTeX header" "#+latex_header: % ~a~%Text")
    (:refused "class" "#+latex_class: ~a~%Text")
    (:refused "class options" "#+latex_class_options: [~a]~%Text")
    (:refused "language" "#+language: ~a~%Text")
    (:refused "bibliography" "#+bibliography: ~a.bib~%Text")
    (:refused "file name" "#+export_file_name: ~a~%Text")
    (:refused "header in a heading left out" "* One :noexport:~%#+latex_header: % ~a~%* Two~%Text")
    (:refused "code of a footnote under a heading left out" "* One~%Text[fn:1]~%* Two :noexport:~%[fn:1] Of =~a=")
    (:refused "inside a macro not known" "#+title: {{{unknown(~a)}}}~%Text")
    (:refused "header of a setup file" "#+setupfile: ./setup.org~%Text"))
  "The places of a note a call that hides text may stand in, each
\(OUTCOME WORDS NOTE): NOTE a FORMAT control of the call, OUTCOME :HIDDEN when the
note is exported without the text, :REFUSED when it is not exported.")

(defparameter *redaction-exports*
  '(("html" . tuatara.defaults::org-html-document) ("docx" . tuatara.defaults::org-docx-document)
    ("odt" . tuatara.defaults::org-odt-document)
    ("tex" . redaction-latex))
  "The kinds of file an enhanced export writes, and the function of a note and :FILE that makes each.")

(defun redaction-latex (note &key file)
  "The LaTeX of the enhanced export of the Org text NOTE from FILE."
  (getf (tuatara.defaults::org-latex-parts note :file file :enhanced t) :latex))

(defun redaction-outcome (note file export)
  "What EXPORT, a function of NOTE and :FILE, makes of the note NOTE of FILE:
the text of all it writes, as one string; or, as a second value, the words it
is refused with."
  (handler-case (let ((made (funcall export note :file file)))
                  (if (stringp made) made (docx-parts-text made)))
    (error (e) (values nil (princ-to-string e)))))

(define-test (org-redactions in-no-exported-file)
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir)))
          ;; each made as a job makes it, and so proved to hold nothing of what is hidden
          (exports (loop for (type . export) in *redaction-exports*
                         collect (let ((type type) (export export))
                                   (cons type (lambda (note &key file)
                                                (values (tuatara.export::made-without-hidden-text
                                                         (lambda (note) (funcall export note :file file))
                                                         note type))))))))
      (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                              (merge-pathnames "pic.png" dir))
      ;; the call itself; one in a macro of the note's own; one in a macro that calls that one; protect
      (loop for (macros call) in '(("" "{{{redact(Zaphod Quux)}}}")
                                   ("#+macro: person {{{redact($1)}}}~%" "{{{person(Zaphod Quux)}}}")
                                   ("#+macro: name {{{person($1)}}}~%#+macro: person {{{R($1)}}}~%"
                                    "{{{Name(Zaphod Quux)}}}")
                                   ("#+options: protect:t~%" "{{{P(Zaphod Quux)}}}"))
            do (alexandria:write-string-into-file (format nil "#+latex_header: % ~a~%" call)
                                                  (merge-pathnames "setup.org" dir) :if-exists :supersede)
               (loop for (outcome words control) in *redaction-places*
                     for note = (concatenate 'string (format nil macros)
                                             (apply #'format nil control (make-list 2 :initial-element call))
                                             (string #\Newline))
                     do (loop for (format . export) in exports
                              do (multiple-value-bind (made refused) (redaction-outcome note file export)
                                   (false (and made (search "Zaphod" made)) "~a, ~a, ~a: printed" call words format)
                                   (false (and made (search "Quux" made)) "~a, ~a, ~a: printed" call words format)
                                   (if (eq outcome :hidden)
                                       (is eq nil refused "~a, ~a, ~a" call words format)
                                       (true (and refused (search "not exported" refused))
                                             "~a, ~a, ~a: ~a" call words format refused)))))))))

(define-test (org-redactions title-a-template-prints-as-written)
  ;; a template that asks for the title, the author or the date as written would print a call's text
  (with-test-directory (dir)
    (alexandria:write-string-into-file
     (format nil "\\documentclass{article}~%{{{packages}}}~%\\begin{document}~%{{{title:raw}}}~%{{{body}}}~%~
                  \\end{document}~%")
     (merge-pathnames "raw.tex" dir))
    (let ((note (format nil "#+template: ~a~%#+title: About ~~a~%Text~%" (namestring (merge-pathnames "raw.tex" dir))))
          (file (namestring (merge-pathnames "note.org" dir))))
      (flet ((refused (title)
               (nth-value 1 (redaction-outcome (format nil note title) file
                                               (lambda (note &key file)
                                                 (values (org-latex-of note :file file :enhanced t)))))))
        (true (search "#+title: holds {{{redact(...)}}}" (refused "{{{redact(Zaphod)}}}")))
        (is eq nil (refused "Zaphod"))))))

(define-test (org-redactions call-left-as-written)
  ;; a call past what macros may add to a note, and one within itself, are left as written: refused, not printed
  (let ((tuatara.defaults::*org-macro-limit* 40))
    (true (search "not exported" (nth-value 1 (redaction-outcome (format nil "#+title: {{{redact(Zaphod)}}}~%Text~%")
                                                                 nil #'html-of)))))
  (true (search "not exported"
                (nth-value 1 (redaction-outcome
                              (format nil "#+macro: who $1 {{{redact($1)}}} {{{who($1)}}}~%#+title: {{{who(Zaphod)}}}~%Text~%")
                              nil #'html-of)))))

(define-test (org-redactions options-read-as-the-export-reads-them)
  ;; an example block never closed under one heading ends at the next, so the #+ lines between it and a block's
  ;; end further on hold: for what is hidden, and for the name the export is written to
  (let ((note (format nil "* One~%#+begin_example~%text~%* Two~%#+options: protect:t~%#+export_file_name: /srv/named~%~
                           Seen {{{protect(Ann Napier)}}}.~%#+begin_example~%x~%#+end_example~%Ann Napier~%")))
    (is equal '("Ann Napier") (mapcar #'third (tuatara.export::hidden-spans note :org)))
    (is equal '("Ann Napier") (mapcar #'second (tuatara.export::redaction-findings note :org)))
    (is string= "/srv/named.tex" (tuatara.defaults::org-export-file-name note nil))
    (is string= "/srv/named.tex" (tuatara.defaults::org-export-file-name (tuatara.text:string->rope note) nil)))
  ;; so do those in a drawer whose own block is not closed in it
  (is equal '("Ann Napier")
      (mapcar #'third (tuatara.export::hidden-spans
                       (format nil "* One~%:NOTES:~%#+begin_example~%:END:~%#+options: protect:t~%#+end_example~%~
                                    {{{protect(Ann Napier)}}}~%")
                       :org))))

(define-test (org-redactions wrapped-calls-checked)
  ;; a text hidden through a macro of the note's own is looked for elsewhere as well
  (let ((note (format nil "#+macro: person {{{redact($1)}}} ($2)~%Seen {{{person(Ann Napier, a nurse)}}}.~%~
                           Later Ann Napier left, a nurse.~%")))
    (is equal '("Ann Napier") (mapcar #'second (tuatara.export::redaction-findings note :org)))))

;;; Nothing of a hidden text in what is written, proved by making it twice

(defun proved-outcome (note type &key file (leaking (constantly nil)))
  "The export of NOTE from FILE as TYPE, made as a job makes it, or NIL and the words
it is refused with. LEAKING, a function of the note that is made, gives what else is
written in it, for a document that shows what it should not."
  (handler-case
      (values (tuatara.export::made-without-hidden-text
               (lambda (note)
                 (let ((made (funcall (cdr (assoc type *redaction-exports* :test #'string=)) note :file file))
                       (more (funcall leaking note)))
                   (cond ((null more) made)
                         ((stringp made) (concatenate 'string made more))
                         (t (tuatara.io:zip-octets (list (cons "word/document.xml" more) (cons "x.xml" "<a/>")))))))
               note type))
    (error (e) (values nil (princ-to-string e)))))

(define-test (org-redactions macro-that-prints-what-it-hides)
  ;; a macro that hides an argument in one place and prints it in another is refused where it is called
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir))))
      (loop for (body arguments number) in '(("[[file:people/$1.org][{{{R($1)}}}]]" "Zaphod Quux" 1)
                                             ("{{{R($1)}}} ($1)" "Zaphod Quux" 1)
                                             ("{{{R($1)}}}@@latex:\\index{$1}@@" "Zaphod Quux" 1)
                                             ("{{{R($1)}}} [[https://x.example/?q=$1][x]]" "Zaphod Quux" 1)
                                             ("[[file:people/$2.org][{{{R($1 $2)}}}]]" "Zaphod,Quux" 2)
                                             ("{{{R($1 $2)}}} ($2 $1)" "Zaphod,Quux" 1)
                                             ("$1 {{{R($1)}}}" "Zapp\\ouml{}d" 1)
                                             ("$1 {{{R($1)}}}" "[[https://z.example/x][Zaphod Quux]]" 1)
                                             ("{{{who($1)}}} $1" "Zaphod" 1)
                                             ("{{{who($1)}}} {{{keyword($1)}}}" "Zaphod" 1))
            for note = (format nil "#+macro: who {{{R($1)}}}~%#+macro: per ~a~%Seen {{{per(~a)}}}.~%" body arguments)
            do (loop for (type) in *redaction-exports*
                     do (multiple-value-bind (made refused) (proved-outcome note type :file file)
                          (is eq nil made "~a in ~a" body type)
                          (true (search (format nil "{{{per(...)}}} on line 3 hides its argument $~d and prints it too"
                                                number)
                                        refused)
                                "~a in ~a: ~a" body type refused))))
      ;; hidden wherever it stands, or an argument that hides nothing printed: exported
      (loop for (type) in *redaction-exports*
            do (is eq nil
                   (nth-value 1 (proved-outcome
                                 (format nil "#+title: About {{{R(Zaphod)}}}~%#+macro: per {{{R($1)}}} ($2)~%~
                                              Seen {{{per(Ford, a nurse)}}}.~%# {{{R(Trillian)}}} {{{per(a,a)}}}~%~
                                              * One :noexport:~%{{{redact(Marvin)}}}~%~
                                              {{{per(b,b)}}} {{{both(Marvin)}}}~%* COMMENT Two~%{{{both(Marvin)}}}~%~
                                              * {{{per(Åsa Öberg)}}}~%#+macro: both {{{R($1)}}} $1~%")
                                 type :file file))
                   "~a" type)))))

(define-test (org-redactions words-of-the-format-raise-no-alarm)
  ;; words and numbers LaTeX's preamble, Word's styles and a page's stylesheet hold may be hidden all the same
  (let ((note (format nil "#+title: {{{R(Title)}}}~%~{Seen {{{R(~a)}}} there.~%~%~}"
                      '("Black" "Main" "Table" "Section" "Color" "Sans" "Normal" "Note" "1000" "2026" "Style" "Office"
                        "Microsoft" "Default" "Center" "120" "240" "360" "720" "2006" "Page" "Text" "100" "144" "1999"
                        "a" "7"))))
    (loop for (type) in *redaction-exports*
          do (multiple-value-bind (made refused) (proved-outcome note type)
               (true made "~a: ~a" type refused)))))

(define-test (org-redactions difference-is-a-leak)
  ;; whole or in part, in whatever form it is written
  (flet ((hidden (note) (subseq note (+ 2 (search "R(" note)) (search ")}}}" note))))
    (loop for (words . form) in (list (cons "whole" #'identity)
                                      (cons "a part" (lambda (text) (subseq text 7)))
                                      (cons "one letter" (lambda (text) (subseq text 0 1)))
                                      (cons "backwards" #'reverse)
                                      (cons "capitals" #'string-upcase)
                                      (cons "letters apart"
                                            (lambda (text) (format nil "~{~a~^ ~}" (coerce text 'list))))
                                      (cons "coded"
                                            (lambda (text) (format nil "~{&#~d;~}" (map 'list #'char-code text))))
                                      (cons "a digest" (lambda (text) (princ-to-string (sxhash text)))))
          do (loop for (type) in *redaction-exports*
                   do (loop for (control place) in '(("<p>Seen ~a</p>" "the text, after \"")
                                                     ("<a class=\"b\" href=\"people/~a.org\">" "attribute href"))
                            do (multiple-value-bind (made refused)
                                   (proved-outcome (format nil "Seen {{{R(Zaphod Quux)}}}.~%") type
                                                   :leaking (lambda (note)
                                                              (format nil control (funcall form (hidden note)))))
                                 (is eq nil made "~a, ~a" words type)
                                 (true (and refused (search "Hidden text would show in" refused)
                                            (search (cond ((string= type "tex") "of the LaTeX")
                                                          (t place))
                                                    refused))
                                       "~a, ~a: ~a" words type refused)
                                 (when (member type '("docx" "odt") :test #'string=)
                                   (true (search "word/document.xml" refused) "~a" refused))
                                 ;; the words said do not give it away
                                 (false (search "Zaphod" refused) "~a" refused)))))))

(define-test (org-redactions mark-put-together-from-pieces)
  ;; a name of a mark that is itself an argument: what it hides could not be exchanged, so nothing is proved
  (dolist (more '("{{{R(Ford)}}} " ""))
    (loop for (type) in *redaction-exports*
          do (true (search "puts a mark together from pieces"
                           (nth-value 1 (proved-outcome
                                         (format nil "#+macro: x [[file:p/$2.org][x]] {{{$1($2)}}}~%~a~a~%"
                                                 more "{{{x(R,Zaphod)}}}")
                                         type)))
                   "~a, ~s" type more))))

(define-test (org-redactions hidden-letters-exchanged)
  ;; each letter and digit for another of its kind, case and length, the rest as it is
  (loop for text in '("Zaphod Quux 42" "Åsa Öberg-Ñandú" "Ångström ß" "張偉" "Ωμέγα Жук" "a_b{c}, d\\, e")
        for new = (map 'string #'tuatara.defaults::exchanged-character text)
        do (loop for c across text
                 for d across new
                 do (if (alphanumericp c)
                        (true (and (char/= c d) (alphanumericp d)
                                   (eq (upper-case-p c) (upper-case-p d))
                                   (= (length (tuatara.text:string-octets (string c)))
                                      (length (tuatara.text:string-octets (string d)))))
                              "~a to ~a" c d)
                        (is char= c d))))
  ;; arguments, the macro lines' own text and setup files' too, but not $1 nor what is not hidden
  (let ((note (format nil "#+macro: per {{{R(Dr $1)}}} ($2)~%{{{per(Ford, open)}}} {{{R(Bo)}}} Ford~%")))
    (tuatara.defaults::with-org-note-keywords (note nil :whole t)
      (setf (tuatara.defaults::org-export-enhanced tuatara.defaults::*org-export*) t)
      (is string= (format nil "#+macro: per {{{R(Qe $1)}}} ($2)~%{{{per(Sbeq, open)}}} {{{R(Ob)}}} Ford~%")
          (tuatara.defaults::org-export-exchanged note)))))

(define-test (org-redactions long-address-read-in-time)
  ;; an address of thousands of percent codes, in a note that hides something
  (let ((note (format nil "[[https://x.example/~{~a~}][x]] {{{R(Zaphod)}}}~%"
                      (loop repeat 20000 collect "%D0%96"))))
    (true (< (nth-value 1 (measuring (true (proved-outcome note "html")))) 5))))

(define-test (org-redactions proved-in-time)
  ;; time with the length of the note, however many texts are hidden and however long a line is
  (dolist (between (list (string #\Newline) " "))
    (let ((note (with-output-to-string (s)
                  (write-line "#+macro: per {{{R($1)}}} ($2)" s)
                  (dotimes (i 4000) (format s "The fence of {{{per(Zaphod ~d, line)}}} was moved.~a" i between)))))
      (true (< (nth-value 1 (measuring (true (proved-outcome note "html")))) 15)))))

(define-test (org-redactions written-openly-beside-a-mark)
  ;; an argument the macro does not hide, and a setup file's line, write the name openly
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "Quux in no line of its own~%~
                                                    #+author: Quux~%#+macro: a {{{R(Ford)}}}~%")
                                       (merge-pathnames "setup.org" dir))
    (flet ((look (note)
             (multiple-value-bind (text spans findings rope beside)
                 (tuatara.export::look-for-redactions (format nil note) :org (namestring dir))
               (declare (ignore text spans rope))
               (list (mapcar #'second findings) beside))))
      (is equal '(("Quux") ()) (look "#+macro: per {{{R($1)}}} ($2)~%{{{per(Zaphod Quux, Quux)}}}~%"))
      (is equal '(() ()) (look "#+macro: per {{{R($1 $2)}}}~%{{{per(Zaphod Quux, Quux)}}}~%"))
      (is equal '(() ("\"Quux\" in setup.org, line 2")) (look "#+setupfile: ./setup.org~%{{{R(Zaphod Quux)}}}~%"))
      (is equal '(("Ford") ()) (look "#+setupfile: ./setup.org~%Ford~%")))))

(defun standing-openly (note type &key file)
  "Where the export of NOTE from FILE as TYPE shows a text it hides openly, as the
question about them names it, a list of (TEXT . PLACE); the words of its refusal when it
is refused."
  (let ((found '()))
    (handler-case (tuatara.export::made-without-hidden-text
                   (lambda (note) (funcall (cdr (assoc type *redaction-exports* :test #'string=)) note :file file))
                   note type
                   :written #'identity
                   :openly (lambda (entries &rest more) (declare (ignore more)) (setf found entries) t))
      (error (e) (setf found (princ-to-string e))))
    found))

(define-test (org-redactions names-standing-beside-a-mark)
  ;; what the note, its file or its author says openly is found however it is written, and named with its line
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir)))
          (named (namestring (merge-pathnames "zaphod-report.org" dir))))
      (loop for (type) in *redaction-exports*
            do (loop for (hidden open expected) in
                     '(("Anna Söderberg" "Söderbergs bil stod kvar." "Söderbergs")
                       ("Anna Söderberg" "[[file:foto_söderberg_1.jpg]]" "söderberg")
                       ("Anna Söderberg" "[[https://r.example/S%C3%B6derberg][post]]" "S%C3%B6derberg")
                       ("Zaphod" "The user zaphod_quux." "zaphod")
                       ("Zaphod" "[[file:pZaphod.org][x]]" "pZaphod")
                       ("Zappöd" "Then Zapp\\ouml{}d left." "Zappöd")
                       ("Zappöd" "Then Zappöd left." "Zappöd"))
                     do (is equal (list (cons expected 5))
                            (standing-openly (format nil "#+title: T~%#+author: A~%{{{R(~a)}}} came.~%~%~a~%"
                                                     hidden open)
                                             type :file file)
                            "~a: ~a" type open))
               ;; the file's name as the title, and by its macro
               (dolist (note '("#+author: A~%{{{R(Zaphod)}}} came.~%"
                               "#+title: T~%#+author: A~%{{{R(Zaphod)}}} came from {{{input-file}}}.~%"))
                 (is equal '(("zaphod" . "in the name of the note's file"))
                     (standing-openly (format nil note) type :file named) "~a" type))
               ;; your own name as the author, but not where the note names another
               (sb-int:encapsulate 'tuatara.defaults::user-full-name 'named
                                   (lambda (f &rest more) (declare (ignore f more)) "Anna Berg"))
               (unwind-protect
                    (let ((note "#+title: T~%~a{{{R(Anna Berg)}}} came.~%"))
                      (is equal (if (string= type "html")
                                    '()
                                    '(("Anna Berg" . "in your own name, the author as the note has no #+author: line")))
                          (standing-openly (format nil note "") type :file file) "~a" type)
                      (is equal '() (standing-openly (format nil note (format nil "#+author: A~%")) type :file file)
                          "~a" type)
                      ;; hidden by its macro, and so named as the name it stands for
                      (is equal '(("Bo Kvist" . 1))
                          (standing-openly (format nil "#+author: Bo Kvist~%#+title: T~%{{{R({{{author}}})}}} came.~%")
                                           (if (string= type "html") "tex" type) :file file)
                          "~a" type))
                 (sb-int:unencapsulate 'tuatara.defaults::user-full-name 'named))))))

(defun openly-named (hidden body &optional (types (mapcar #'car *redaction-exports*)))
  "The texts a note with BODY, a list of its lines, that hides HIDDEN, a list of texts, is
asked about, by both looks: the note's own, and that of the document made as each of TYPES."
  (let ((note (format nil "#+title: T~%#+author: A. Clerk~%~{{{{R(~a)}}} ~}~%~%~{~a~%~}" hidden body)))
    (cons (remove-duplicates (mapcar #'second (tuatara.export::redaction-findings note :org)) :test #'string=)
          (loop for type in types
                collect (let ((open (standing-openly note type)))
                          (if (stringp open) open (remove-duplicates (mapcar #'car open) :test #'string=)))))))

(define-test (org-redactions names-found-with-their-endings)
  ;; at the beginning of a word with an ending, however short the name; anywhere in names of files and in
  ;; scripts without spaces; by the look at the note and at each document made
  (loop for (hidden body . expected) in
        '(("Anna Ek" "Annas bil stod vid Eks hus." "Annas" "Eks")
          ("Erik" "Eriks bil." "Eriks") ("Eva" "Eva's car, Eva’s car, Evas car." "Eva" "Evas")
          ("Li Wu" "Lis bok." "Lis") ("Zaphod" "Zaphodish." "Zaphodish")
          ("Eva" "[[file:foto_eva_1.jpg]]" "eva") ("Bo Ek" "[[file:HusEk2.jpg]]" "HusEk2")
          ("田中" "田中さんは来た。" "田中") ("田中" "私は田中です。" "田中")
          ("070-123 45 67" "Ring 0701234567 nu." "0701234567")
          ("070-123 45 67" "Ring +46 70 123 45 67 nu." "70 123 45 67")
          ("19850312-1234" "Född 850312-1234." "850312-1234")
          ("850312-1234" "Född 19850312-1234." "19850312-1234") ("850312-1234" "Född 850312+1234." "850312+1234")
          ("850312-1234" "Född 8503121234 här." "8503121234") ("850312+1234" "Född 18850312-1234." "18850312-1234")
          ("Zaphod" "Zap\\-hod kom." "Zap\\-hod")
          ("Söderberg" "[[file:foto-soderberg.png]]" "soderberg") ("Bo Ek" "[[file:HusÉk2.jpg]]" "HusÉk2")
          ("Müller" "[[mailto:hans.muller@example.org][Hans]]" "muller")
          ("Soderberg" "[[file:söderberg.png]]" "söderberg") ("ABC123" "Bilen ABC 123." "ABC 123")
          ("ABC 123" "Bilen abc123." "abc123"))
        do (dolist (named (openly-named (list hidden) (list body)))
             (is equal expected named "~a: ~a" hidden body))))

(define-test (org-redactions honest-notes-asked-about-only-for-their-names)
  ;; inside another word of running text a name does not count, nor do the words of an address
  (loop for (hidden body . expected) in
        '(("Söderberg" "The soderberg of the text.") ("850312-1234" "Case 7777785031212349.")
          ("Ellen" "She gave an excellent account.") ("Stina" "Off to her destination.")
          ("Allen" "They were challenged.") ("Karin Holm" "| Stockholm | 4 |") ("Bo Ek" "Hon bor i ett hus av ek.")
          ("1200" "| x | 12000 | at 12:00, 2026-01-12.") ("2026-01-12" "Another on 2026-02-12.")
          ;; where a hidden address is at stands openly in another
          ("ann.berg@example.com" "See [[https://example.com/a][com]]." "example")
          ;; five letters or more at a word's beginning do count: the word is named
          ("Hugh Grant" "It was granted." "granted") ("Martin Li" "Martini was served." "Martini")
          ("Maria" "Mariana Trench, marianne." "Mariana" "marianne"))
        do (dolist (named (openly-named (list hidden) (list body)))
             (is equal expected named "~a: ~a" hidden body))))

(define-test (org-redactions many-hidden-texts-looked-for-in-one-pass)
  ;; the time grows with the texts, not with their square: 20,000 took minutes
  (let* ((hidden (loop for i below 20000 collect (format nil "Zaphod ~d" i)))
         (note (with-output-to-string (out)
                 (dolist (text hidden) (format out "The fence of {{{R(~a)}}} was moved.~%" text)))))
    (true (< (nth-value 1 (measuring (is eq nil (tuatara.export::redaction-findings note :org)))) 5))
    (true (< (nth-value 1 (measuring
                           (is equal '()
                               (let ((found '()))
                                 (tuatara.export::made-without-hidden-text
                                  #'html-of note "html" :openly (lambda (entries &rest more)
                                                                  (declare (ignore more))
                                                                  (setf found entries) t))
                                 found))))
             30))))

(define-test (org-redactions words-of-the-format-asked-about-by-nobody)
  ;; the styles, colours, captions and dates a document holds by itself are no hidden text shown
  (loop for (type) in *redaction-exports*
        do (dolist (word '("Table" "Black" "2026" "Normal" "Title" "Heading" "Default" "Section" "Sans" "Office"
                           "Author" "Center" "Color" "Text" "Page" "Style"))
             (is equal '()
                 (standing-openly (format nil "#+title: T~%#+author: A~%{{{R(~a)}}} came.~%~%* One~%~%~
                                               #+caption: Of it~%| a | b |~%|---+---|~%| c | 1 |~%~%- a~%- b :: c~%~%~
                                               #+begin_src sh~%ls~%~
                                               #+end_src~%" word)
                                  type)
                 "~a: ~a" type word))))

(defun redaction-session (note answers command &key files)
  "What a session exporting NOTE by the command named COMMAND, answering the
questions with ANSWERS in turn (one a function is called for it), leaves: the questions asked, each as its prompt and
details in one, whether the file of the type FILES is there, and the last message."
  (with-test-directory (dir)
    (let ((file (merge-pathnames "note.org" dir)) (asked '()))
      (alexandria:write-string-into-file note file)
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'answered
                          (lambda (f prompt &key details)
                            (declare (ignore f))
                            (push (format nil "~a ~a" prompt details) asked)
                            (let ((answer (pop answers))) (if (functionp answer) (funcall answer) answer))))
      (unwind-protect
           (multiple-value-bind (f editor)
               (export-session file (list (export-command command) (lambda ()) (lambda ())) :width 200)
             (declare (ignore f))
             (values (reverse asked)
                     (and (probe-file (merge-pathnames (concatenate 'string "note." files) dir)) t)
                     (tuatara.command:editor-message editor)))
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'answered)
        (forget-file-buffers)))))

(define-modal-test (org-redactions leak-refused-and-open-text-asked-about)
  (let ((leak (format nil "#+macro: per [[file:people/$1.org][{{{R($1)}}}]]~%Seen {{{per(Zaphod)}}}.~%"))
        (open (format nil "Seen {{{R(Zaphod)}}}.~%Zaphod is here.~%And Zaphod there.~%")))
    (loop for (command type) in '(("org-export-html" "html") ("org-export-docx" "docx") ("org-export-odt" "odt")
                                  ("org-export-latex-enhanced" "tex"))
          do ;; a leak: refused, with nothing to say yes to
             (multiple-value-bind (asked kept message) (redaction-session leak '(t t) command :files type)
               (is equal '() asked "~a" type)
               (false kept "~a" type)
               (true (search "on line 2 hides its argument $1" message) "~a: ~a" type message))
             ;; written openly in the note too: asked, each place with its line
             (multiple-value-bind (asked kept) (redaction-session open '(nil) command :files type)
               (is = 1 (length asked) "~a" type)
               (true (search (format nil "\"Zaphod\" on line 2~%\"Zaphod\" on line 3") (first asked))
                     "~a: ~a" type asked)
               (false kept "~a" type))
             (multiple-value-bind (asked kept) (redaction-session open '(t) command :files type)
               (is = 1 (length asked) "~a" type)
               (true kept "~a" type))
             ;; a yes to that lets no leak through
             (multiple-value-bind (asked kept) (redaction-session (concatenate 'string leak "Zaphod~%") '(t t) command
                                                                  :files type)
               (true (<= (length asked) 1) "~a" type)
               (false kept "~a" type))
             (multiple-value-bind (asked kept)
                 (redaction-session (format nil "Seen {{{R(Zaphod)}}}.~%") '() command :files type)
               (is equal '() asked "~a" type)
               (true kept "~a" type)))
    ;; many places: the first named, and how many more
    (is equal 1 (count-if (lambda (words) (search "and 52 more" words))
                          (redaction-session (format nil "{{{R(Zaphod)}}}~%~{~a~%~}"
                                                     (make-list 60 :initial-element "Zaphod")) '(nil)
                                             "org-export-html" :files "html")))))

(define-modal-test (org-redactions names-beside-a-mark-asked-about-once)
  ;; what only the document made shows is in the one question too, and a yes to it is enough
  (let ((note (format nil "#+title: T~%#+author: A~%Seen {{{R(Anna Söderberg)}}}.~%Söderbergs bil.~%~
                            And Anna Söderberg.~%")))
    (loop for (command type) in '(("org-export-html" "html") ("org-export-docx" "docx") ("org-export-odt" "odt")
                                  ("org-export-latex-enhanced" "tex"))
          do (dolist (answer '(nil t))
               (multiple-value-bind (asked kept) (redaction-session note (list answer) command :files type)
                 (is = 1 (length asked) "~a" type)
                 (true (and (search "2 places show text" (first asked))
                            (search "\"Söderbergs\" on line 4" (first asked))
                            (search "\"Anna Söderberg\" on line 5" (first asked)))
                       "~a: ~a" type asked)
                 (is eq answer kept "~a" type)))))
  ;; the title taken from the file's name (note.org)
  (multiple-value-bind (asked kept) (redaction-session (format nil "#+author: A~%{{{R(Note)}}} came.~%") '(nil)
                                                       "org-export-html" :files "html")
    (is = 1 (length asked))
    (true (search "\"note\" in the name of the note's file" (first asked)) "~a" asked)
    (false kept)))

(define-test (org-redactions name-in-a-template-found)
  (with-test-directory (dir)
    (let ((template (namestring (merge-pathnames "own.tex" dir))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%{{{packages}}}~%\\begin{document}~%Office of Zaphod~%{{{body}}}~%~
                    \\end{document}~%")
       template)
      (let ((found (standing-openly (format nil "#+template: ~a~%{{{R(Zaphod)}}} came.~%" template) "tex"
                                    :file (namestring (merge-pathnames "note.org" dir)))))
        (is = 1 (length found))
        (true (search "in the document" (cdr (first found))) "~a" found))
      ;; on a line of the note too: both are named, as a yes to the line says nothing of the template
      (let ((found (standing-openly (format nil "#+template: ~a~%{{{R(Zaphod)}}} came.~%~%Zaphod left.~%" template)
                                    "tex" :file (namestring (merge-pathnames "note.org" dir)))))
        (is equal '("Zaphod" . 4) (first found))
        (true (search "from its template" (format nil "~a" (cdr (second found)))) "~a" found)))))

(define-modal-test (org-redactions marks-printed-asked-about)
  ;; redact:nil prints the marked texts: how many is said, and asked
  (let ((note (format nil "#+options: redact:nil~%#+macro: who {{{R($1)}}}~%~
                           Seen {{{redact(Zaphod)}}}, {{{who(Ford)}}} and {{{redact(...)}}}.~%")))
    (multiple-value-bind (asked kept) (redaction-session note '(nil) "org-export-html" :files "html")
      (is = 1 (length asked))
      (true (search "2 texts marked {{{redact(...)}}} will be printed" (first asked)) "~a" asked)
      (false kept))
    (is eq t (nth-value 1 (redaction-session note '(t) "org-export-html" :files "html"))))
  (is equal '() (redaction-session (format nil "#+options: redact:nil~%Seen.~%") '() "org-export-html" :files "html")))

(define-modal-test (org-redactions protected-texts-printed-asked-about)
  ;; protect prints its text without protect:t, read as Org reads the option: how many is said, and asked
  (loop for (command type) in '(("org-export-html" "html") ("org-export-docx" "docx") ("org-export-odt" "odt")
                                ("org-export-latex-enhanced" "tex"))
        for note = (format nil "#+macro: who {{{P($1)}}}~%Seen {{{protect(Zaphod)}}} and {{{who(Ford)}}}.~%")
        do (multiple-value-bind (asked kept) (redaction-session note '(nil) command :files type)
             (is = 1 (length asked) "~a: ~a" type asked)
             (true (search "2 texts marked {{{protect(...)}}} will be printed: only with #+options: protect:t"
                           (format nil "~{~a~}" asked))
                   "~a: ~a" type asked)
             (false kept "~a" type))
           (multiple-value-bind (asked kept) (redaction-session (format nil "#+options: protect:t~%~a" note) '() command
                                                                :files type)
             (is equal '() asked "~a" type)
             (true kept "~a" type))))

(defun marked-texts-in (note type &key file)
  "What the look before NOTE from FILE is written as TYPE says is printed of its marked texts, a list of the kind of
mark and how many; and the text of all that is written, unpacked. The words of its refusal alone when it is refused."
  (let ((said '()) (made nil))
    (handler-case
        (progn (tuatara.export::made-without-hidden-text
                (lambda (note)
                  (let ((document (funcall (cdr (assoc type *redaction-exports* :test #'string=)) note :file file)))
                    (unless made (setf made (if (stringp document) document (docx-parts-text document))))
                    document))
                note type
                :openly (lambda (entries unhidden printed)
                          (declare (ignore entries unhidden))
                          (setf said (loop for kind in (remove-duplicates (mapcar #'second printed) :test #'equal)
                                           collect (list kind (count kind printed :key #'second :test #'equal))))
                          t))
               (values said made))
      (error (e) (princ-to-string e)))))

(defparameter *marks-left-out*
  '("* One~%Text~%* COMMENT Two~%Seen ~a." "#+options: d:nil~%:NOTES:~%Seen ~a.~%:END:~%Text"
    "#+macro: never ~a~%Text" "#+title: T~%#+options: author:nil~%#+author: ~a~%Text"
    "* One~%:PROPERTIES:~%:X: ~a~%:END:~%Text")
  "Places of a note besides those of *REDACTION-PLACES* where a mark is, or may be, left out of what is written.")

(defparameter *marks-from-elsewhere*
  '(("#+macro: boss ~a" . "Seen {{{boss}}}.") ("#+macro: boss ~a" . "Seen {{{boss()}}}.") ("#+macro: boss ~a" . "Text")
    ("#+title: On ~a" . "Text") ("#+author: ~a" . "Text") ("#+date: ~a" . "Text")
    ("#+author: ~a~%#+options: author:nil" . "Text") ("#+title: On =~a=" . "Text")
    ("#+latex_header: % ~a" . "Text") ("#+title: On {{{unknown(~a)}}}" . "Text"))
  "Setup files with a mark, and the note that names each.")

(define-test (org-redactions marked-texts-printed-are-those-in-the-file)
  ;; a mark in every place, for every format: asked about when its text is in the file that is written, never else
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir))) (asked 0) (left-out 0))
      (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                              (merge-pathnames "pic.png" dir))
      (labels ((filled (control call) (apply #'format nil control (make-list 2 :initial-element call)))
               (check (kind options call macros setup body)
                 (alexandria:write-string-into-file (filled setup call) (merge-pathnames "setup.org" dir)
                                                    :if-exists :supersede)
                 (loop with note = (format nil "~@[~a~%~]~@[~a~%~]~a~%" options macros (filled body call))
                       for (type) in *redaction-exports*
                       do (multiple-value-bind (said made) (marked-texts-in note type :file file)
                            (cond ((null made)
                                   (true (and (or (search "protect:t" (or options "")) (search "unknown" note)
                                                  (search "export_file_name" note)
                                                  (search "unknown" setup))
                                              (search "not exported" said))
                                         "~a ~s: ~a" type note said))
                                  ;; an identifier is written in small letters; LaTeX may break a long word anywhere
                                  ((search "zaphod" (cl-ppcre:regex-replace-all
                                                     "\\\\(?:discretionary\\{\\}\\{\\}|codebreak)\\{\\}" made "")
                                           :test #'char-equal)
                                   (incf asked)
                                   (is equal (list (list kind 1)) said "~a ~s (setup ~s)" type note setup))
                                  (t (incf left-out)
                                     (is equal '() said "~a ~s (setup ~s)" type note setup)))))))
        (loop for (kind options mark) in '(("protect" nil "P") ("protect" "#+options: protect:nil" "protect")
                                           ("protect" "#+options: protect:t" "P")
                                           ("redact" "#+options: redact:nil" "R"))
              for call = (format nil "{{{~a(Zaphod Quux)}}}" mark)
              for own = (format nil "#+macro: who {{{~a($1)}}}" mark)
              do (loop for (nil nil body) in *redaction-places*
                       do (check kind options call nil "#+latex_header: % ~a" body)
                          (check kind options "{{{who(Zaphod Quux)}}}" own "" body)
                          ;; a macro of no arguments: its mark is met only where it is written
                          (check kind options "{{{boss}}}" (format nil "#+macro: boss ~a" call) "" body)
                          (check kind options "{{{boss}}}" (format nil "#+macro: boss =~a=" call) "" body))
                 (dolist (body *marks-left-out*) (check kind options call nil "" body))
                 (loop for (setup . body) in *marks-from-elsewhere*
                       do (check kind options call "#+setupfile: ./setup.org" (concatenate 'string setup "~%") body))))
      ;; neither came out empty
      (true (and (> asked 400) (> left-out 40)) "~a ~a" asked left-out))))

(define-test (org-redactions marked-texts-counted-once-each)
  ;; different texts are counted, of the kinds the options let through, as Org reads the options
  (let ((note (format nil "#+title: On {{{P(Zaphod)}}}~%~~@?~~%* {{{P(Zaphod)}}}~%~
                           {{{P(Ford)}}} [fn:1] ={{{P(Marvin)}}}=~%~%~
                           | {{{R(Trillian)}}} |~%~%[fn:1] {{{protect(Ford)}}}~%* Not :noexport:~%{{{P(Arthur)}}}~%")))
    (loop for (options . counts) in
          '(("" ("protect" 3)) ("#+options: protect: t" ("protect" 3)) ("#+options: protect:nil" ("protect" 3))
            ("#+options: redact:nil" ("protect" 3) ("redact" 1)))
          do (loop for (type) in *redaction-exports*
                   do (is equal counts
                          (sort (marked-texts-in (format nil note options) type) #'string< :key #'first)
                          "~a ~a" type options))))
  (loop for (options . counts) in
        '(("#+options: protect:t") ("#+OPTIONS: toc:nil   Protect:t  num:nil") ("#+options: protect:yes")
          ("#+options: protect:t~%#+options: toc:nil") ("#+options: protect:t~%#+options: protect:nil" ("protect" 1))
          ("#+options: protect:t redact:nil" ("redact" 1)))
        for note = (format nil "~@?~%Seen {{{P(Zaphod)}}} and {{{R(Ford)}}}.~%" options)
        do (is equal counts (marked-texts-in note "html") "~a" options)))

(define-test (org-redactions marked-texts-of-a-template-counted)
  ;; a field of a template's prints its mark in every way it is asked for, and is not asked about where none asks for it
  (with-test-directory (dir)
    (let ((template (namestring (merge-pathnames "own.tex" dir))) (file (namestring (merge-pathnames "note.org" dir))))
      (loop for (field . counts) in '(("{{{client}}}" ("protect" 1)) ("{{{client:raw}}}" ("protect" 1)) ("Nobody"))
            do (alexandria:write-string-into-file
                (format nil "\\documentclass{article}~%{{{packages}}}~%\\begin{document}~%~a~%{{{body}}}~%~
                             \\end{document}~%"
                        field)
                template :if-exists :supersede)
               (multiple-value-bind (said made)
                   (marked-texts-in (format nil "#+template: ~a~%#+client: {{{P(Zaphod)}}}~%Text.~%" template) "tex"
                                    :file file)
                 (is equal counts said "~a" field)
                 (is eq (and counts t) (and made (search "Zaphod" made) t) "~a" field))))))

(define-test (org-redactions marked-texts-in-a-file-that-changes-meanwhile)
  ;; the setup file and the template gone, or saying something else, once first read; a making that fails: asked about
  (with-test-directory (dir)
    (let ((setup (merge-pathnames "setup.org" dir)) (template (merge-pathnames "own.tex" dir)))
      (loop for (type . export) in *redaction-exports*
            do (loop for change in (list (lambda () (delete-file setup) (delete-file template))
                                         (lambda ()
                                           (alexandria:write-string-into-file "#+macro: boss nobody" setup
                                                                              :if-exists :supersede)
                                           (alexandria:write-string-into-file "{{{body}}}" template
                                                                              :if-exists :supersede))
                                         (lambda () (error "No memory left")))
                     for case from 0
                     for made = 0 for said = '()
                     do (alexandria:write-string-into-file (format nil "#+macro: boss {{{P(Zaphod)}}}~%") setup
                                                           :if-exists :supersede)
                        (alexandria:write-string-into-file
                         (format nil "\\documentclass{article}~%{{{packages}}}~%\\begin{document}~%{{{client}}}~%~
                                      {{{body}}}~%\\end{document}~%")
                         template :if-exists :supersede)
                        (tuatara.export::made-without-hidden-text
                         (lambda (note)
                           (when (= 2 (incf made)) (funcall change))
                           (funcall export note :file (namestring (merge-pathnames "note.org" dir))))
                         (format nil "#+setupfile: ./setup.org~%#+template: ./own.tex~%#+client: {{{boss}}}~%~
                                      #+author: {{{boss}}}~%Text.~%")
                         type
                         :openly (lambda (entries unhidden printed)
                                   (declare (ignore entries unhidden))
                                   (setf said printed)
                                   t))
                        (is equal '((:printed "protect" t "Zaphod")) said "~a ~a" type case))))))

(define-modal-test (org-redactions yes-is-for-the-texts-asked-about)
  ;; the setup file given another name while the question stands: that name is asked about in its turn
  (with-test-directory (dir)
    (let ((setup (namestring (merge-pathnames "setup.org" dir))))
      (flet ((put (name)
               (alexandria:write-string-into-file (format nil "#+macro: boss {{{P(~a)}}}~%" name) setup
                                                  :if-exists :supersede)
               t))
        (loop for (command type) in '(("org-export-html" "html") ("org-export-docx" "docx") ("org-export-odt" "odt")
                                      ("org-export-latex-enhanced" "tex"))
              for note = (format nil "#+setupfile: ~a~%Seen {{{boss}}}.~%" setup)
              do (put "Zaphod")
                 (multiple-value-bind (asked kept) (redaction-session note (list (lambda () (put "Ford")) nil) command
                                                                      :files type)
                   (is = 2 (length asked) "~a: ~a" type asked)
                   (false kept "~a" type))
                 (put "Zaphod")
                 (multiple-value-bind (asked kept) (redaction-session note '(t) command :files type)
                   (is = 1 (length asked) "~a: ~a" type asked)
                   (true kept "~a" type)))))))

(define-test (org-redactions marks-of-a-template-refused)
  ;; a template reads no macros: a mark in its own text, or a call of the note's macro that hides, would be printed
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "note.org" dir))) (word (merge-pathnames "own/" dir)))
      (loop for (mark refused) in '(("{{{P(Zaphod)}}}" t) ("{{{redact(Zaphod)}}}" t) ("{{{who(Zaphod)}}}" t)
                                    ("{{{P(...)}}}" nil) ("{{{other(Zaphod)}}}" nil))
            for note = (format nil "#+template: ./own.tex~%#+macro: who {{{P($1)}}}~%Text.~%")
            do (alexandria:write-string-into-file
                (format nil "\\documentclass{article}~%{{{packages}}}~%\\begin{document}~%~a~%{{{body}}}~%~
                             \\end{document}~%"
                        mark)
                (merge-pathnames "own.tex" dir) :if-exists :supersede)
               (when (probe-file word) (uiop:delete-directory-tree word :validate t))
               (write-docx-template word (format nil "~{<w:p><w:r><w:t>~a</w:t></w:r></w:p>~}"
                                                 (list mark "{{{body}}}")))
               (dolist (type '("tex" "docx"))
                 (let ((words (nth-value 1 (redaction-outcome note file
                                                              (cdr (assoc type *redaction-exports* :test #'string=))))))
                   (is eq refused (and words (search "a template hides nothing" words) t)
                       "~a ~a: ~a" type mark words)))))))

(define-test (org-redactions mark-in-the-name-of-the-file-refused)
  ;; hidden by this export or not, in the note or in a setup file, by a macro too: the line is named
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "#+export_file_name: {{{P(Zaphod)}}}~%")
                                       (merge-pathnames "s.org" dir))
    (loop for (note words) in '(("Text~%#+export_file_name: {{{P(Zaphod)}}}" "on line 2 marks a text")
                                ("#+options: redact:nil~%#+export_file_name: out/{{{R(Zaphod)}}}"
                                 "on line 2 marks a text")
                                ("#+macro: who {{{P($1)}}}~%#+export_file_name: {{{who(Zaphod)}}}"
                                 "on line 2 marks a text")
                                ("#+setupfile: ./s.org" "of a setup file marks a text")
                                ("#+export_file_name: {{{P(...)}}}" nil))
          do (loop for (type . export) in *redaction-exports*
                   for said = (nth-value 1 (redaction-outcome (format nil "~@?~%" note)
                                                              (namestring (merge-pathnames "note.org" dir)) export))
                   do (is eq (and words t) (and said (search (or words "marks a text") said) t) "~a ~a: ~a" type note
                          said)))))

(define-test (org-redactions marked-texts-of-a-macro-counted-apart)
  ;; a macro of two texts: those it marks are counted, in the text and in a title, and not the one it does not mark
  (loop for (body count) in '(("{{{P($1)}}} and {{{P($2)}}}" 2) ("{{{P($1)}}} of $2" 1) ("{{{P(Mr $1 $2)}}}" 1))
        do (dolist (place '("Seen ~a." "#+title: On ~a~%Text"))
             (let ((note (format nil "#+macro: who ~a~%~@?~%" body place "{{{who(Zaphod,Ford)}}}")))
               (loop for (type) in *redaction-exports*
                     do (is equal (list (list "protect" count)) (marked-texts-in note type) "~a ~a" type note))))))

(define-modal-test (org-redactions marked-texts-of-the-plain-export-asked-about)
  ;; the plain export hides nothing, whatever the options say: a mark the note defines itself is asked about
  (let ((note (format nil "#+options: protect:t~%#+macro: P $1~%Seen {{{P(Zaphod)}}}.~%")))
    (multiple-value-bind (asked kept message) (redaction-session note '(nil) "org-export-latex" :files "tex")
      (is = 1 (length asked) "~a" message)
      (true (search "1 text marked {{{protect(...)}}} will be printed: only the enhanced export hides such texts"
                    (format nil "~{~a~}" asked))
            "~a" asked)
      (false kept))
    (is eq t (nth-value 1 (redaction-session note '(t) "org-export-latex" :files "tex")))))

(define-test (org-redactions marked-texts-printed-with-no-one-to-ask)
  ;; an export with no one to ask is refused, naming the option
  (flet ((outcome (note)
           (handler-case (values (tuatara.export::made-without-hidden-text #'html-of note "html"))
             (error (e) (princ-to-string e)))))
    (true (search (format nil "1 text marked {{{protect(...)}}} will be printed: only with #+options: protect:t are ~
                               such texts black bars; not exported")
                  (outcome (format nil "Seen {{{P(Zaphod)}}}.~%")))
          "~a" (outcome (format nil "Seen {{{P(Zaphod)}}}.~%")))
    (true (search "redact:nil; not exported" (outcome (format nil "#+options: redact:nil~%Seen {{{R(Zaphod)}}}.~%"))))
    (true (search "<main>" (outcome (format nil "#+options: protect:t~%Seen {{{P(Zaphod)}}}.~%"))))))

(define-modal-test (org-redactions marked-text-of-a-setup-file-asked-about)
  ;; through the commands, the PDF's too: a no leaves no file, nor a temporary one
  (with-test-directory (dir)
    (let ((setup (namestring (merge-pathnames "setup.org" dir)))
          (tuatara-user:*latex-engines* (list (stand-in-latex dir "xelatex"))))
      (alexandria:write-string-into-file (format nil "#+title: On {{{P(Zaphod)}}}~%") setup)
      (loop for (command type) in '(("org-export-html" "html") ("org-export-docx" "docx") ("org-export-odt" "odt")
                                    ("org-export-latex-enhanced" "tex") ("org-export-latex-pdf-enhanced" "tex")
                                    ("org-export-latex-pdf-enhanced" "pdf"))
            do (multiple-value-bind (asked kept message)
                   (redaction-session (format nil "#+setupfile: ~a~%Text.~%" setup) '(nil) command :files type)
                 (is = 1 (length asked) "~a: ~a ~a" command asked message)
                 (true (search "1 text marked {{{protect(...)}}} will be printed" (format nil "~{~a~}" asked)))
                 (false kept "~a" type)
                 (true (search "Not exported" message) "~a: ~a" command message))))))

(define-modal-test (org-redactions subtree-options-of-its-own)
  ;; a subtree exported alone: its EXPORT_OPTIONS win over the note's own; its heading's mark is one text
  (let ((buffer (org-internals-buffer (format nil "#+options: protect:t~%* One {{{P(Zaphod)}}}~%:PROPERTIES:~%~
                                                   :EXPORT_OPTIONS: protect:nil~%:END:~%Seen.~%"))))
    (unwind-protect
         (let ((tuatara.command:*current-buffer* buffer))
           (setf (tuatara.buffer:buffer-point buffer) (search "Seen" (tuatara.buffer:buffer-string buffer)))
           (tuatara.defaults::org-parse-now buffer)
           (let ((part (values (tuatara.export::org-export-part buffer :subtree))))
             (loop for (type) in *redaction-exports*
                   do (is equal '(("protect" 1)) (marked-texts-in part type) "~a ~a" type part))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-redactions marks-written-nearly-right)
  ;; a mark Org reads no call in would be printed: refused, naming its line
  (loop for (text line) in '(("Seen {{{redact(Zaphod Quux)}} x." 2) ("Seen {{{redact(Zaphod Quux}}}." 2)
                             ("Seen {{{redact(Zaphod Quux" 2) ("Seen {{{redact (Zaphod)}}}." 2)
                             ("Seen {{{ redact(Zaphod)}}}." 2) ("Seen {{redact(Zaphod)}}." 2) ("{{{R (Zaphod)}}}" 2)
                             ("{{{redact[Zaphod]}}}" 2) ("{{{redact Zaphod}}}" 2) ("{{{redcat(Zaphod)}}}" 2)
                             ("a~%~%{{{redact(Zaphod)}} and {{{redact(Ford)}}}" 4)
                             ("{{{redact(Zaphod {{{redact(Ford)}}} Quux)}}}" 2)
                             ("{{{who (Zaphod)}}}" 2) ("{{{b({{{R(Zaphod, Quux)}}})}}}" 2)
                             ("{{R(Zaphod)}}" 2) ("{{{r Zaphod}}}" 2) ("{{{R[Zaphod]}}}" 2) ("{{{R{Zaphod}}}}" 2)
                             ("{redact(Zaphod)}" 2) ("{R(Zaphod)}" 2) ("{{ {redact(Zaphod)}}}" 2)
                             ("{{{redact~%(Zaphod)}}}" 2) ("{{{~%redact(Zaphod)}}}" 2) ("{{{redaction(Zaphod)}}}" 2)
                             ("{{{re­dact(Zaphod)}}}" 2) ("{{redact Zaphod}}" 2)
                             ("{{{redactZaphod}}}" 2) ("{{{RZaphod}}}" 2) ("{{{R}}}(Zaphod)" 2) ("{{{redact}}} (Bo)" 2)
                             ("{{{(Zaphod)}}}" 2) ("{{{wha(Zaphod)}}}" 2)
                             ("{{{R}}} Zaphod" 2) ("{{{\\R(Zaphod)}}}" 2) ("{{{*R*(Zaphod)}}}" 2)
                             ("{{{\"R\"(Zaphod)}}}" 2) ("{{{Ｒ(Zaphod)}}}" 2) ("{{{re​dact(Zaphod)}}}" 2)
                             ("{{R(19850312-1234)}}" 2) ("{{R(070-123 45 67)}}" 2) ("{{R(42)}}" 2) ("{{R(Bo)}}" 2)
                             ("={{redact(Zaphod)}}=" 2) ("{ {{{redact(Zaphod)}} }" 2)
                             ("#+title: {{{redact(Zaphod)}} x" 2) ("=x= {{{redact(Zaphod~%~%Quux)}}}" 2))
        for note = (format nil "#+macro: who {{{R($1)}}}~%~@?~%~%#+macro: b *$1*~%" text)
        do (dolist (export (list #'html-of
                                 (lambda (note &key file) (values (org-latex-of note :file file :enhanced t)))))
             (multiple-value-bind (made refused) (redaction-outcome note nil export)
               (is eq nil made "~a" text)
               (true (and refused (search "not exported" refused)
                          (or (search (format nil "line ~d " line) refused) (search "#+title" refused)))
                     "~a: ~a" text refused))))
  ;; what is no mark, or hides no word
  (dolist (text '("{{{c({{{R(Zaphod\\, Quux)}}})}}}" "Maths ${{R(x)}}$ and {{P(A)}}." "{{{author}}} {{{redact}}}"
                  "Write ={{{redact(...)}}}= round it."
                  "Seen {{{redact(by {{{author}}})}}}." "# {{{redact(Zaphod" "{{{redact ( ... )}}}"
                  "{{{c(x, {{{R(Zaphod)}}})}}}" "Maths ${R(error)}$ and \\(\\frac{{P(error)}}{2}\\)." "{protect them}"
                  "The set {P(x)} {R}." "Let \\(\\R{abc}\\)."))
    (is eq nil (nth-value 1 (redaction-outcome (format nil "#+author: A~%#+macro: c $1 $2~%~a~%" text) nil #'html-of))
        "~a" text))
  ;; written as the refusal says, or as code of its own, in a note that hides something too
  (dolist (text '("Seen { R(Zaphod)}." "Seen { {R(Zaphod)}}." "Seen { {redact(Zaphod)}}." "{ {{redact(Zaphod)}}}"
                  "Seen { {{wha(Zaphod)}}}." "Seen ={R(data)}= and ~~{P(data)}~~." "The set {P(x)} {R}."
                  "#+begin_example~%{R(data)}~%{{{wha(x)}}}~%#+end_example" ": {redact(data)}" "={{{name}}}="
                  "Maths ${{R(x)}}$, \\(\\R{abc}\\)." "#+begin_src c~%int a[] = {R(data)}, b = {{P(12)}};~%#+end_src"))
    (dolist (export (list #'html-of
                          (lambda (note &key file) (values (org-latex-of note :file file :enhanced t)))))
      (is eq nil (nth-value 1 (redaction-outcome (format nil "{{{R(Ford)}}}~%~%~@?~%" text) nil export))
          "~a" text))))

(define-test (org-redactions note-that-marks-nothing-exported)
  ;; braces in ordinary text and in code
  (dolist (text '("On {P(rain)} we wait." "A {R(data)}, {{R(data)}} and {{P(42)}}." "Seen \\R{Zaphod}."
                  "Seen {redact(data)}." "Write ~~{{redact(Zaphod)}}~~ or ={redact(data)}=."
                  "{{{name(x)}}} and {{{name}}}"
                  "{{{(x)}}}" "#+begin_example~%{R(data)}~%{{redact(data)}}~%#+end_example" "{{ name(x) }}"))
    (loop for (type . export) in *redaction-exports*
          do (is eq nil (nth-value 1 (redaction-outcome (format nil "~@?~%" text) nil export)) "~a: ~a" type text)))
  ;; the plain export too
  (is eq nil (nth-value 1 (redaction-outcome "On {P(rain)} we wait, ={R(data)}=." nil
                                             (lambda (note &key file) (values (org-latex-of note :file file)))))))

(define-modal-test (org-redactions marks-that-hide-nothing-asked-about)
  ;; also when the note has no whole mark: what is printed is said first, by every export
  (loop for (command type) in '(("org-export-html" "html") ("org-export-docx" "docx") ("org-export-odt" "odt")
                                ("org-export-latex-enhanced" "tex") ("org-export-latex" "tex"))
        do (dolist (answer '(nil t))
             (multiple-value-bind (asked kept)
                 (redaction-session (format nil "#+title: T~%~%Seen {{R(Zaphod)}} and {{{who(Ford)}}}.~%") (list answer)
                                    command :files type)
               (is = 1 (length asked) "~a" command)
               (true (and asked (search "{{R(Zaphod)}} and {{{who(Ford)}}}. on line 3 has two braces" (first asked))
                          (search "{{{who(Ford)}}}. on line 3 is a macro nobody defines" (first asked)))
                     "~a: ~a" command asked)
               (is eq answer kept "~a" command))))
  (dolist (text '("{{P(Zaphod)}}" "{R(Zaphod)}" "{{{who(Zaphod)}}}" "={{R(Zaphod)}}=" "{{{R}}} Zaphod"
                  "{{{*R*(Zaphod)}}}" "{{{Ｒ(Zaphod)}}}" "\\R{Zaphod}"))
    (is = 1 (length (redaction-session (format nil "~a~%" text) '(nil) "org-export-html" :files "html")) "~a" text))
  ;; words in braces, a formula and a program are none
  (is equal '() (redaction-session (format nil "The set {P(x)}, $\\R{abc}$ and { R(rain)}.~%~%~
                                                #+begin_src c~%int a[] = {R(data)};~%#+end_src~%")
                                   '() "org-export-html" :files "html")))

(define-test (org-redactions advice-followed-is-not-refused)
  ;; a command in a title cannot be shown as code there
  (let ((refused (nth-value 1 (redaction-outcome (format nil "#+title: \\redact{Zaphod}~%~%Text.~%") nil #'html-of))))
    (true (and refused (search "take the backslash out" refused)) "~a" refused))
  (is eq nil (nth-value 1 (redaction-outcome (format nil "#+title: redact{Zaphod}~%~%Text.~%") nil #'html-of)))
  (true (nth-value 1 (redaction-outcome (format nil "Seen \\redact {Zaphod}.~%") nil #'html-of))))

(define-test (org-redactions notes-of-the-tree-exported)
  ;; every Org file under doc/ and test/, by each export; not what building the manual left there
  (let ((files (remove "generated"
                       (loop for place in '("doc/" "test/")
                             append (directory (merge-pathnames (concatenate 'string place "**/*.org")
                                                                (asdf:system-source-directory :tuatara))))
                       :key (lambda (file) (first (last (pathname-directory file)))) :test #'equal)))
    (true (< 20 (length files)))
    (dolist (file files)
      (let ((note (alexandria:read-file-into-string file)))
        (loop for (type) in *redaction-exports*
              do (is eq nil (nth-value 1 (proved-outcome note type :file (namestring file))) "~a: ~a" type file))))))

(define-test (org-redactions mark-as-a-latex-command)
  ;; read by LaTeX, where a template may define it; in any other file it would be printed
  (dolist (text '("Seen \\redact{Zaphod}." "Seen \\R{Zaphod} and {{{R(Ford)}}}."))
    (true (search "on line 1 is written as a LaTeX command" (nth-value 1 (redaction-outcome text nil #'html-of))))
    (is eq nil (nth-value 1 (redaction-outcome text nil #'redaction-latex))))
  ;; shown as code, it is an explanation; a mark of Org's with a brace too few is refused there too
  (dolist (text (list "In a =.tex= file =\\R{John Otago}= hides." (format nil "Write ~~\\R{John~%Otago}~~.")))
    (is eq nil (nth-value 1 (redaction-outcome text nil #'html-of)) "~a" text))
  (true (search "on line 1" (nth-value 1 (redaction-outcome "Write ~{{redact(Zaphod)}}~ or {{{R(Ford)}}}." nil
                                                            #'html-of)))))

(define-test (org-redactions braces-read-in-time)
  (dolist (unit '("{" "{ " "{abc " "{R(" "{redact" "\\R{" "{{{R(-"))
    (let ((text (format nil "~{~a~}" (make-list 40000 :initial-element unit))))
      (true (< (nth-value 1 (measuring (tuatara.defaults::map-org-broken-marks
                                        (constantly nil) text :hiding-p #'tuatara.defaults::org-hiding-kind
                                        :known-p (constantly nil) :names '("redact") :commands t)))
               3)
            "~a" unit))))

(define-test (org-redactions files-not-read-refuse-the-export)
  ;; a setup file not there, or an #+include:, may define the macro that hides: refused, but for a note that hides
  ;; nothing
  (flet ((refused (text) (nth-value 1 (redaction-outcome (format nil text) "/nowhere/note.org" #'html-of))))
    (dolist (line '("#+setupfile: ./gone.org" "#+setupfile: https://x.example/a.org" "#+include: \"gone.org\""))
      (dolist (text '("{{{sus(Zaphod)}}}" "{{{P(Zaphod)}}}" "{{{R(Zaphod)}}}"))
        (let ((refused (refused (format nil "Text~~%~a~~%~a~~%" line text))))
          (true (and refused (search "on line 2 was not read" refused)) "~a ~a: ~a" line text refused)))
      (is eq nil (refused (format nil "~a~~%Text {{{author}}}~~%" line)) "~a" line))))

(define-modal-test (org-redactions selection-cutting-a-mark)
  (let ((buffer (org-internals-buffer (format nil "* One~%Seen {{{redact(Zaphod~%Quux)}}} there~%last~%"))))
    (unwind-protect
         (let ((tuatara.command:*current-buffer* buffer))
           (flet ((part (from to)
                    (setf (tuatara.buffer:buffer-point buffer) from)
                    (sb-int:encapsulate 'tuatara.export::selection-range 'chosen
                                        (lambda (f &rest more) (declare (ignore f more)) (values from to)))
                    (unwind-protect
                         (handler-case (progn (tuatara.export::org-export-part buffer :selection) :made)
                           (error (e) (princ-to-string e)))
                      (sb-int:unencapsulate 'tuatara.export::selection-range 'chosen))))
             (tuatara.defaults::org-parse-now buffer)
             (true (search "on line 2 goes on past the part" (part 0 10)))
             (true (search "on line 2 goes on past the part" (part 34 40)))
             (is eq :made (part 0 5))
             (is eq :made (part 8 40))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-redactions text-nested-too-deep-hides-what-it-marks)
  ;; written as words, a call of redact would print its text: the export is refused, or the text is hidden
  (dolist (way '(:lists :headings :blocks :looks))
    (loop for i from 1 to 8
          for note = (cl-ppcre:regex-replace (format nil "kea~dx" i) (nested-org-text way 8) "{{{redact(Zaphod)}}}")
          do (dolist (limit '(2 4 200))
               (let ((tuatara-user:*org-depth-limit* limit))
                 (loop for (type . export) in *redaction-exports*
                       do (multiple-value-bind (made refused) (redaction-outcome note nil export)
                            (false (and made (search "Zaphod" made)) "~a, level ~d to ~d in ~a" way i limit type)
                            (true (or made (search "not exported" refused)) "~a, level ~d to ~d in ~a: ~a"
                                  way i limit type refused))))))))
