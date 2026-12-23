;;;; test/odt-export.lisp --- Org notes written as OpenDocument texts.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test odt-export
    :description "An Org note is written as an OpenDocument text: an archive whose first octets say what it is, its
parts sound XML, the words of the Word document in it, every style and bookmark it names there, what is
hidden nowhere in it, nor who made it or where unless the note says.")

(defun odt-octets (note &rest arguments)
  "The octets of the OpenDocument text of NOTE, a FORMAT control of ARGUMENTS."
  (values (tuatara.defaults::org-odt-document (apply #'format nil note arguments))))

(defun archive-part (octets name)
  "The part NAME of the archive OCTETS as text."
  (sb-ext:octets-to-string (tuatara.defaults::zip-entry-octets octets (zip-entry-named octets name))
                           :external-format :utf-8))

(defun odt-content-of (note &rest arguments)
  "content.xml of the OpenDocument text of NOTE, a FORMAT control of ARGUMENTS."
  (archive-part (apply #'odt-octets note arguments) "content.xml"))

(defun every-match (pattern text)
  "What the first group of PATTERN matches in TEXT, each once."
  (let ((found '()))
    (cl-ppcre:do-register-groups (match) (pattern text) (pushnew match found :test #'string=))
    found))

(defun document-words (xml)
  "The words of XML, a document's text, in order of the alphabet, its fields' instructions left out."
  (let* ((xml (cl-ppcre:regex-replace-all "(?s)<w:instrText.*?</w:instrText>" xml ""))
         (xml (cl-ppcre:regex-replace-all "</w:p>|</text:[ph]>|<w:(tab|br)/>|<text:(tab|line-break|s)[ /][^>]*>"
                                          xml " ")))
    (sort (remove "" (cl-ppcre:split "[\\s\\x{a0}]+" (cl-ppcre:regex-replace-all "<[^>]*>" xml "")) :test #'string=)
          #'string<)))

(defparameter *odt-note*
  "#+title: The /Survey/
#+subtitle: Of birds
#+author: {{{P(Ann Nelson)}}}
#+date: 2026-01-02
#+options: protect:t toc:2

* Findings
:PROPERTIES:
:CUSTOM_ID: first
:END:
Subject {{{R(John Otago)}}} met *Bo* & /Co/ <<spot>>, two  spaces.[fn:1] See [[Logons]], [[spot]] and
[[https://example.org/?a=1&b=2][the web]].[fn:: Said *here*.]

- one
  - two

    after two
  - three

    | in | list |
- four
1. [@3] third
2. fourth

#+name: Logons
#+caption: Logons
| User | n |
|------+---|
| a | 1 |

#+begin_example
  code   here
#+end_example

** Set in columns
:EXPORT:
columns: 2
:END:
Beside.

* Sideways
:EXPORT:
page: landscape
:END:
Wide.

* Annex :appendix:
Words.

[fn:1] A note about {{{R(Mary Westport)}}}.
"
  "A note with something of each kind.")

(define-test (odt-export odt-archive)
    (let* ((octets (odt-octets *odt-note*))
           (names (mapcar (lambda (e) (getf e :name)) (tuatara.defaults::zip-entries octets)))
           (type "application/vnd.oasis.opendocument.text"))
      ;; the kind of file it is from octet 30 on, stored, with nothing between its name and it
      (is string= (concatenate 'string "mimetype" type)
          (map 'string #'code-char (subseq octets 30 (+ 38 (length type)))))
      (is equal '("mimetype" "META-INF/manifest.xml" "content.xml" "styles.xml" "meta.xml") names)
      ;; each part sound XML, and named in the manifest
      (dolist (name (rest names))
        (true (tuatara.text:xml-parse (archive-part octets name)) "~a" name))
      (dolist (name (nthcdr 2 names))
        (true (search (format nil "full-path=\"~a\"" name) (archive-part octets "META-INF/manifest.xml")) "~a" name))))

(define-test (odt-export odt-hides)
    ;; what is hidden is in no part, a bar of as many letters in its place, in every place words can stand
    (let* ((hidden "{{{R(John Otago)}}}")
           (octets (odt-octets "~a~%* About ~a~%Text ~a[fn:: Note ~a].~%~%#+caption: Of ~a~%| ~a |~%~%- ~a~%~%~
                              #+begin_quote~%~a~%#+end_quote~%[[https://example.org][~a]]~%"
                               "#+title: On {{{R(John Otago)}}}
#+author: {{{P(Ann Nelson)}}}
#+options: protect:t" hidden hidden hidden hidden hidden hidden hidden hidden)))
      (dolist (entry (tuatara.defaults::zip-entries octets))
        (let ((part (archive-part octets (getf entry :name))))
          (dolist (word '("John" "Otago" "Ann" "Nelson"))
            (false (search word part) "~a in ~a" word (getf entry :name)))))
      (true (search ">nnnnnnnnnn</text:span>" (archive-part octets "content.xml")))
      (true (search "[redacted]" (archive-part octets "meta.xml"))))
  (dolist (entry (tuatara.defaults::zip-entries (odt-octets *odt-note*)))
    (false (search "Westport" (archive-part (odt-octets *odt-note*) (getf entry :name))))))

(define-test (odt-export odt-says-nothing-unasked)
    ;; a note that names no author: no name, date or program in what the file says of itself
    (let ((meta (archive-part (odt-octets "Text.~%") "meta.xml")))
      (true (search "<office:meta></office:meta>" meta))))

(define-test (odt-export odt-words-of-the-word-document)
    (let ((docx (tuatara.defaults::org-docx-document *odt-note*))
          (odt (archive-part (odt-octets *odt-note*) "content.xml")))
      ;; a footnote's number is text here, a field there; the contents' title stands in their source too
      (let ((odt (cl-ppcre:regex-replace-all "(?s)<text:(note-citation|table-of-content-source).*?</text:\\1>"
                                             odt "")))
        (is equal (document-words (concatenate 'string (archive-part docx "word/document.xml")
                                               (archive-part docx "word/footnotes.xml")))
            (document-words (cl-ppcre:regex-replace-all "<text:note-body>" odt " "))))))

(define-test (odt-export odt-names-what-it-has)
    (let* ((octets (odt-octets *odt-note*))
           (content (archive-part octets "content.xml"))
           (styles (every-match " style:name=\"([^\"]*)\"" (concatenate 'string content
                                                                        (archive-part octets "styles.xml")))))
      (dolist (name (every-match "(?:text|table|draw|parent|next|visited)(?::|-)style-name=\"([^\"]*)\"" content))
        (true (member name styles :test #'string=) "style ~a" name))
      (dolist (name (every-match "style:master-page-name=\"([^\"]*)\"" content))
        (true (member name styles :test #'string=) "page ~a" name))
      (let ((marks (every-match "<text:bookmark-start text:name=\"([^\"]*)\"" content)))
        (true marks)
        (dolist (name (append (every-match "xlink:href=\"#([^\"]*)\"" content)
                              (every-match "text:ref-name=\"([^\"]*)\"" content)))
          (true (member name marks :test #'string=) "bookmark ~a" name)))
      ;; an item goes on from one written before it
      (let ((items (every-match "xml:id=\"([^\"]*)\"" content)))
        (dolist (name (every-match "text:continue-list=\"([^\"]*)\"" content))
          (true (member name items :test #'string=) "item ~a" name)))))

(define-test (odt-export odt-reads-back)
    ;; Tuatara's own reader of such texts finds the note's words, headings, list and table
    (with-test-directory (dir)
      (let ((path (merge-pathnames "note.odt" dir)))
        (alexandria:write-byte-vector-into-file (coerce (odt-octets *odt-note*) '(vector (unsigned-byte 8))) path)
        (let ((note (tuatara.defaults::odf-read-note (namestring path))))
          (dolist (words '("Findings" "met *Bo*" "two  spaces" "| *User*" "third" "A note about" "code   here"))
            (true (search words note) "~a" words))))))

(define-test (odt-export odt-spaces-and-lines)
    (is string= "<text:s text:c=\"2\"/>a <text:s text:c=\"1\"/>b<text:tab/>c<text:line-break/>&lt;"
        (tuatara.defaults::odt-text (format nil "  a  b~ac~%<" #\Tab)))
  (is string= "" (tuatara.defaults::odt-text "")))

(define-test (odt-export odt-new-pages)
    (flet ((page (style content)
             (first (every-match (format nil "style:name=\"~a\"[^>]*style:master-page-name=\"([^\"]*)\"" style)
                                 content))))
      ;; a turned page begins with its heading, and the page after it is upright again
      (let ((content (odt-content-of "* One~%Text.~%* Wide~%:EXPORT:~%page: landscape~%:END:~%Text.~%~
* Three~%Text.~%")))
        (destructuring-bind (&optional before wide three)
            (cl-ppcre:all-matches-as-strings "(?<=<text:h text:style-name=\")[^\"]*" content)
          (is string= "Heading_20_1" before)
          (is equal "Landscape" (page wide content))
          (is equal "Standard" (page three content))))
      ;; no mark is left, none of a page at the end of the text begins one, and one in the text is not taken for one
      (let ((content (odt-content-of "Text ~aP.~%* Last~%:EXPORT:~%page: landscape~%:END:~%Text.~%"
                                     (code-char #xD800))))
        (false (find (code-char #xD800) content))
        (true (search (format nil "Text ~aP." (code-char #xFFFD)) content))))
  (let ((tuatara.defaults::*office-document* (tuatara.defaults::make-odt))
        (mark (tuatara.defaults::odt-break #\P)))
    (flet ((placed (control &rest arguments)
             (tuatara.defaults::odt-place-breaks (apply #'format nil control arguments))))
      ;; at the end of columns it begins the page after them; at the end of all it is nothing
      (is string= "</text:section><text:p text:style-name=\"P1\">a</text:p>"
          (placed "~a</text:section><text:p text:style-name=\"Standard\">a</text:p>" mark))
      (is string= "<text:p/>" (placed "<text:p/>~a" mark))
      ;; a table is based on no style, for its own is not one that can be
      (let ((table (tuatara.defaults::odt-style "table" :properties "style:width=\"1pt\"")))
        (true (search "<table:table table:style-name=" (placed "~a<table:table table:style-name=\"~a\">" mark table)))
        (is equal '("table" nil "style:width=\"1pt\" fo:break-before=\"page\"")
            (subseq (first (tuatara.defaults::odt-styles tuatara.defaults::*office-document*)) 1 4))))))

(define-test (odt-export odt-lists)
    ;; what is under an item stands between two parts of one list, numbered on
    (let ((content (odt-content-of "3. [@3] three~%~%   | in | it |~%4. four~%")))
      (true (search "text:start-value=\"3\"" content))
      (is = 1 (length (every-match "text:continue-list=\"([^\"]*)\"" content)))
      (true (< (search "three" content) (search "<table:table " content) (search "four" content)))))

(define-test (odt-export odt-picture)
    (with-test-directory (dir)
      (alexandria:write-byte-vector-into-file (coerce (png-octets 2 2) '(vector (unsigned-byte 8)))
                                              (merge-pathnames "pic.png" dir))
      (let ((octets (tuatara.defaults::org-odt-document (format nil "#+caption: Kea~%[[file:pic.png]]~%")
                                                        :file (namestring (merge-pathnames "note.org" dir)))))
        (true (zip-entry-named octets "Pictures/image1.png"))
        (true (search "Pictures/image1.png\" manifest:media-type=\"image/png\""
                      (archive-part octets "META-INF/manifest.xml")))
        (true (search "xlink:href=\"Pictures/image1.png\"" (archive-part octets "content.xml")))
        ;; the note's directory is nowhere in it
        (false (search (string-right-trim "/" (namestring dir)) (docx-text octets))))))

(define-test (odt-export odt-command)
    (with-test-directory (dir)
      (let ((file (merge-pathnames "survey.org" dir)) (made (merge-pathnames "survey.odt" dir)))
        (alexandria:write-string-into-file (format nil "#+title: Survey~%* One~%Subject {{{R(Bo Raglan)}}}.~%") file)
        (let ((f (export-session file (export-command "org-export-odt") :width 200)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Wrote "))
          (true (probe-file made))
          (false (search "Raglan" (docx-text (alexandria:read-file-into-byte-vector made))))))))
