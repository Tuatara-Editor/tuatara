;;;; test/odt-templates.lisp --- OpenDocument texts made templates, and notes written in them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test odt-templates
  :description "An OpenDocument text is made the OpenDocument half of a template, its fields places and its text
{{{body}}}, without its macros, comments, changes, hidden text or anything fetched from elsewhere; what is
written strangely is refused with nothing made, and a note template there already is kept. A note written in
the template fills its places in the look they have, in its headers too, and takes its pages and lists.")

(defparameter *odt-names*
  "xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" xmlns:style=\"urn:oasis:names:tc:opendocument:xmlns:style:1.0\" xmlns:text=\"urn:oasis:names:tc:opendocument:xmlns:text:1.0\" xmlns:table=\"urn:oasis:names:tc:opendocument:xmlns:table:1.0\" xmlns:draw=\"urn:oasis:names:tc:opendocument:xmlns:drawing:1.0\" xmlns:fo=\"urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\" xmlns:script=\"urn:oasis:names:tc:opendocument:xmlns:script:1.0\" office:version=\"1.4\""
  "The namespaces and the version on the first element of the parts of the documents made here.")

(defun odt-content-xml (text &key (styles "") (names *odt-names*))
  "The content.xml of a document whose text is TEXT, its automatic styles STYLES."
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<office:document-content ~a><office:automatic-styles>~a</office:automatic-styles><office:body><office:text>~a~
</office:text></office:body></office:document-content>" names styles text))

(defparameter *odt-survey-styles*
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<office:document-styles ~a><office:styles>~
<style:style style:name=\"Standard\" style:family=\"paragraph\"><style:text-properties fo:font-size=\"11pt\"/></style:style>~
<style:style style:name=\"Body\" style:family=\"paragraph\" style:parent-style-name=\"Standard\"/>~
<style:style style:name=\"Title\" style:family=\"paragraph\" style:parent-style-name=\"Standard\"/>~
<text:outline-style style:name=\"Outline\"><text:outline-level-style text:level=\"1\" style:num-format=\"1\"/></text:outline-style>~
</office:styles><office:automatic-styles>~
<style:page-layout style:name=\"pm1\"><style:page-layout-properties fo:page-width=\"21cm\" fo:page-height=\"29.7cm\" fo:margin=\"3cm\"/></style:page-layout>~
</office:automatic-styles><office:master-styles>~
<style:master-page style:name=\"Standard\" style:page-layout-name=\"pm1\"><style:header><text:p>Case: [Case number]</text:p></style:header></style:master-page>~
<style:master-page style:name=\"First\" style:page-layout-name=\"pm1\" style:next-style-name=\"Standard\"/>~
</office:master-styles></office:document-styles>" *odt-names*)
  "The styles.xml of a document to fill in.")

(defparameter *odt-survey-content*
  (odt-content-xml
   "<text:tracked-changes><text:changed-region text:id=\"c1\"><text:deletion><text:p>gonesecret</text:p></text:deletion></text:changed-region></text:tracked-changes><text:p text:style-name=\"P1\">Site survey</text:p><text:p text:style-name=\"Body\"><text:span text:style-name=\"T1\">Version:</text:span> <text:span text:style-name=\"T2\">0.1</text:span></text:p><text:p text:style-name=\"Body\">For <text:span text:style-name=\"T1\">[Enter cl</text:span>ient name] by <text:a xlink:href=\"vnd.sun.star.script:Standard.M\">us</text:a><office:annotation><text:p>remarksecret</text:p></office:annotation><text:change text:change-id=\"c1\"/><text:span text:style-name=\"T3\">hiddensecret</text:span>.</text:p><table:table><table:table-row><table:table-cell><text:p>Reviewer</text:p></table:table-cell><table:table-cell><text:p>[Enter reviewer]</text:p></table:table-cell></table:table-row></table:table><text:table-of-content><text:index-body><text:p>Findings 1</text:p></text:index-body></text:table-of-content><text:h text:style-name=\"P2\" text:outline-level=\"1\">Findings</text:h><text:p text:style-name=\"Body\">Some words.</text:p><text:list text:style-name=\"LS1\"><text:list-item><text:p>First</text:p></text:list-item></text:list>"
   :styles "<style:style style:name=\"P1\" style:family=\"paragraph\" style:parent-style-name=\"Title\" style:master-page-name=\"First\"/><style:style style:name=\"P2\" style:family=\"paragraph\" style:parent-style-name=\"Body\" style:master-page-name=\"Standard\"/><style:style style:name=\"T1\" style:family=\"text\"><style:text-properties fo:font-weight=\"bold\"/></style:style><style:style style:name=\"T2\" style:family=\"text\"/><style:style style:name=\"T3\" style:family=\"text\"><style:text-properties text:display=\"none\"/></style:style><text:list-style style:name=\"LS1\"><text:list-level-style-bullet text:level=\"1\" text:bullet-char=\"-\"/><text:list-level-style-number text:level=\"2\" style:num-format=\"1\"/></text:list-style>")
  "The content.xml of a document to fill in, with what an import leaves out.")

(defun write-odt-parts (dir name parts)
  "Write an OpenDocument text NAME.odt in DIR of PARTS, each (NAME . CONTENTS); return its path."
  (write-docx-parts (merge-pathnames (concatenate 'string name ".odt") dir)
                    (cons '("mimetype" . "application/vnd.oasis.opendocument.text") parts)))

(defun import-odt-into (dir source name)
  "Import the OpenDocument text SOURCE as the template NAME beside the notes in DIR; its note template's path and
what is said of it."
  (tuatara.defaults::odt-import source name
                                :directory (namestring (merge-pathnames (format nil "~a-odt/" name) dir))
                                :note (namestring (merge-pathnames (format nil "~a.org" name) dir))))

(defun odt-import-refusal (dir name parts)
  "What the import of a document of PARTS as NAME in DIR is refused with, or an empty string when it is not."
  (let ((source (write-odt-parts dir name parts)))
    (handler-case (progn (import-odt-into dir source name) "")
      (error (e) (princ-to-string e)))))

(defun odt-made-part (dir name part)
  "The PART of the template NAME made in DIR, as text."
  (alexandria:read-file-into-string (merge-pathnames (format nil "~a-odt/~a" name part) dir)))

(defun odt-written-in (dir note)
  "The octets of NOTE, a file's text in DIR, written as an OpenDocument text."
  (values (tuatara.defaults::org-odt-document note :file (namestring (merge-pathnames "note.org" dir)))))

(define-test (odt-templates odt-template-made)
  (with-test-directory (dir)
    (let ((source (write-odt-parts dir "given" `(("content.xml" . ,*odt-survey-content*)
                                                 ("styles.xml" . ,*odt-survey-styles*)
                                                 ("meta.xml" . "<office:meta>writersecret</office:meta>")
                                                 ("Basic/Standard/M.xml" . "macrosecret")
                                                 ("Pictures/unused.png" . "picturesecret")))))
      (multiple-value-bind (made words) (import-odt-into dir source "survey")
        (let ((content (odt-made-part dir "survey" "content.xml"))
              (styles (odt-made-part dir "survey" "styles.xml"))
              (design (odt-made-part dir "survey" "tuatara.txt"))
              (note (alexandria:read-file-into-string made)))
          (flet ((has (text in) (true (search text in) "~s in~%~a" text in)))
            (has ">{{{title}}}<" content)
            (has "<text:span text:style-name=\"T2\">{{{version}}}</text:span>" content)
            (has "<text:span text:style-name=\"T1\">{{{client_name}}}</text:span> by us." content)
            (has "{{{reviewer}}}" content)
            (has "{{{contents}}}" content)
            (has "<text:p text:style-name=\"P2\">{{{body}}}</text:p>" content)
            (has "Case: {{{case_number}}}" styles)
            (has "text style: Body" design)
            (has "bullets: LS1" design)
            (has "* Findings" note)
            (has "- First" note)
            (has "#+template: survey" note)
            (dolist (all (list content styles note))
              (false (search "secret" all))
              (false (search "vnd.sun" all)))
            (true (find-if (lambda (w) (search "macros" w)) words) "~s" words)
            (is equal '() (directory (merge-pathnames "survey-odt/Pictures/*.*" dir)))
            (false (probe-file (merge-pathnames "survey-odt/meta.xml" dir)))
            (false (probe-file (merge-pathnames "survey-odt/Basic/" dir)))))))))

(define-test (odt-templates odt-template-filled)
  (with-test-directory (dir)
    (import-odt-into dir (write-odt-parts dir "given" `(("content.xml" . ,*odt-survey-content*)
                                                        ("styles.xml" . ,*odt-survey-styles*)))
                     "survey")
    (let* ((octets (odt-written-in dir "#+title: Kea & co
#+template: ./survey
#+version: <2>
#+client_name: {{{R(Ann Nelson)}}}
#+case_number: 77/26

* One
- flat
  - deep
* Wide
:EXPORT:
page: landscape
:END:
Text.
"))
           (content (archive-part octets "content.xml")) (styles (archive-part octets "styles.xml")))
      (flet ((has (text in) (true (search text in) "~s in~%~a" text in)))
        (has ">Kea &amp; co<" content)
        (has "<text:span text:style-name=\"T2\">&lt;2&gt;</text:span>" content)
        (has "Case: 77/26" styles)
        (false (search "Nelson" content))
        (false (search "{{{" content))
        (false (search "{{{" styles))
        ;; the template's bullets where it has them, a list of the note's own one deeper
        (has "text:style-name=\"LS1\"" content)
        (true (cl-ppcre:scan "text:style-name=\"Tuatara_L\\d+\"" content))
        (has "text:style-name=\"Body\"" content)
        ;; the turned page has the header of the upright one
        (true (cl-ppcre:scan "<style:master-page[^>]*style:name=\"Tuatara_Landscape\"[^>]*><style:header>" styles))
        (has "fo:page-width=\"842pt\"" styles)
        (false (search "text:outline-style" styles))
        ;; as new as its text, or LibreOffice does not open it
        (has "manifest:version=\"1.4\"" (archive-part octets "META-INF/manifest.xml")))
      (dolist (part '("content.xml" "styles.xml" "META-INF/manifest.xml"))
        (true (tuatara.text:xml-parse (archive-part octets part)) part))
      ;; every style named is there, each made once
      (let ((made (every-match "style:name=\"([^\"]*)\"" (concatenate 'string content styles))))
        (dolist (name (every-match "text:style-name=\"((?:Tuatara_|P|T|LS)[^\"]*)\"" content))
          (true (member name made :test #'string=) name))))))

(define-test (odt-templates odt-template-conditions)
  (is string= "<text:p>A <text:span>x&amp;y</text:span>B</text:p>"
      (tuatara.defaults::odt-map-paragraphs "<text:p>A <text:span>{{</text:span>k}}B</text:p>"
                                            (lambda (text tag)
                                              (declare (ignore tag))
                                              (is string= "A {{k}}B" text)
                                              '((2 7 "x&amp;y")))))
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "own-odt/" dir))
    (alexandria:write-string-into-file
     (odt-content-xml "<text:p>{{{#who}}}To {{{who}}}{{{/who}}}{{{^who}}}To nobody{{{/who}}}</text:p><text:p>{{{#when}}}</text:p><text:p>Dropped</text:p><text:p>{{{/when}}}</text:p><text:p>{{{body}}}</text:p>")
     (merge-pathnames "own-odt/content.xml" dir))
    (let ((with (archive-part (odt-written-in dir (format nil "#+template: ./own~%#+who: Bo~%~%Words.~%")) "content.xml"))
          (without (archive-part (odt-written-in dir (format nil "#+template: ./own~%~%Words.~%")) "content.xml")))
      (true (search "<text:p>To Bo</text:p>" with) "~a" with)
      (true (search "<text:p>To nobody</text:p>" without) "~a" without)
      (false (search "Dropped" with))
      (true (search "Words." with)))))

(define-test (odt-templates odt-import-keeps-what-is-there)
  (with-test-directory (dir)
    (let ((source (write-odt-parts dir "given" `(("content.xml" . ,*odt-survey-content*)
                                                 ("styles.xml" . ,*odt-survey-styles*)))))
      (alexandria:write-string-into-file "mine" (merge-pathnames "survey.org" dir))
      (multiple-value-bind (made words) (import-odt-into dir source "survey")
        (is string= "mine" (alexandria:read-file-into-string made))
        (true (find-if (lambda (w) (search "there already" w)) words) "~s" words))
      ;; and never over a half made before
      (fail (import-odt-into dir source "survey")))))

(define-test (odt-templates odt-hostile-documents)
  (with-test-directory (dir)
    (flet ((refused (name words parts)
             (let ((said (odt-import-refusal dir name parts)))
               (true (search words said) "~a: ~s" name said))
             (false (probe-file (merge-pathnames (format nil "~a-odt/" name) dir)) name)
             (false (probe-file (merge-pathnames (format nil "~a.org" name) dir)) name))
           (content (text &rest arguments) `(("content.xml" . ,(apply #'odt-content-xml text arguments)))))
      (refused "slip" "outside the document" (append (content "<text:p>Hi</text:p>") '(("../../escaped.txt" . "owned"))))
      (refused "twins" "Word or LibreOffice" (append (content "<text:p>Hi</text:p>") '(("Content.xml" . "other"))))
      (refused "cdata" "CDATA" (content "<text:p><![CDATA[<office:scripts/>]]></text:p>"))
      (refused "doctype" "document type"
               `(("content.xml" . ,(cl-ppcre:regex-replace "<office:document-content" (odt-content-xml "<text:p>&x;</text:p>")
                                                           "<!DOCTYPE a [<!ENTITY x \"y\">]><office:document-content"))))
      (refused "prefix" "with the prefix"
               (content "<text:p><o:scripts/></text:p>"
                        :names (concatenate 'string *odt-names*
                                            " xmlns:o=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\"")))
      (refused "rebound" "with the prefix" (content "<text:p xmlns:script=\"urn:other\">Hi</text:p>"))
      (refused "encoding" "not UTF-8"
               `(("content.xml" . ,(cl-ppcre:regex-replace "UTF-8" (odt-content-xml "<text:p>+ADw-office:forms/+AD4-</text:p>")
                                                           "UTF-7"))))
      (refused "deep" "deep" (content (format nil "~{~a~}Hi~{~a~}"
                                              (make-list 5000 :initial-element "<text:section>")
                                              (make-list 5000 :initial-element "</text:section>"))))
      (refused "none" "no OpenDocument text" '(("other.xml" . "<a/>"))))))

(define-test (odt-templates odt-active-content-left-out)
  (with-test-directory (dir)
    (let ((source (write-odt-parts
                   dir "active"
                   `(("content.xml"
                      . ,(odt-content-xml "<office:forms><form:form xmlns:form=\"urn:oasis:names:tc:opendocument:xmlns:form:1.0\"/></office:forms><text:p>Hi <draw:frame><draw:image xlink:href=\"https://example.org/track.png\"/></draw:frame><draw:frame><draw:image xlink:href='file:///etc/passwd'/></draw:frame><draw:frame><draw:object xlink:href=\"./Object 1\"/></draw:frame><draw:frame><draw:floating-frame xlink:href=\"https://example.org/\"/></draw:frame><draw:a xlink:href=\"macro:///x\">word</draw:a><text:execute-macro><office:event-listeners><script:event-listener xlink:href=\"vnd.sun.star.script:x\"/></office:event-listeners>push</text:execute-macro><text:a xlink:href=\"https://example.org/page\">page</text:a> <text:a xlink:href = 'file:///home/x'>file</text:a></text:p><text:section text:name=\"s\"><text:section-source xlink:href=\"file:///etc/hosts\"/><text:p>In</text:p></text:section>"))
                     ("settings.xml"
                      . "<office:document-settings xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" xmlns:config=\"urn:oasis:names:tc:opendocument:xmlns:config:1.0\"><config:config-item config:name=\"PrinterName\" config:type=\"string\">officeprinter</config:config-item><config:config-item config:name=\"AddParaTableSpacing\" config:type=\"boolean\">true</config:config-item><config:config-item config:name=\"LinkUpdateMode\" config:type=\"boolean\">true</config:config-item></office:document-settings>")
                     ("Object 1/content.xml" . "object")))))
      (import-odt-into dir source "active")
      (let ((content (odt-made-part dir "active" "content.xml")) (settings (odt-made-part dir "active" "settings.xml")))
        (dolist (gone '("track.png" "passwd" "draw:object" "floating" "macro" "listener" "section-source" "hosts"
                        "form:form" "file:"))
          (false (search gone content) "~a in ~a" gone content))
        (dolist (kept '("push" "https://example.org/page" ">page<" "file</text:p>" "In"))
          (true (search kept content) "~a in ~a" kept content))
        (true (search "AddParaTableSpacing" settings))
        (false (search "officeprinter" settings))
        (false (search "LinkUpdateMode" settings))
        (false (probe-file (merge-pathnames "active-odt/Object 1/" dir)))))))

(define-test (odt-templates odt-other-spellings-left-out)
  ;; what an office program knows by another name of its namespace, or by an entity in it, and the hidden words
  (with-test-directory (dir)
    (flet ((made (name text &rest arguments)
             (import-odt-into dir (write-odt-parts dir name `(("content.xml" . ,(apply #'odt-content-xml text arguments))))
                              name)
             (concatenate 'string (odt-made-part dir name "content.xml")
                          (alexandria:read-file-into-string (merge-pathnames (concatenate 'string name ".org") dir))))
           (names (uri) (format nil "~a xmlns:zo=\"~a\" xmlns:x=\"http://www.w3.org/2002/xforms\"" *odt-names* uri)))
      (loop for uri in '("urn:oasis:names:tc:opendocument:xmlns:office:1.1"
                         "http://openoffice.org/2000/office")
            for name in '("newer" "older")
            do (let ((made (made name "<text:p>Hi<zo:annotation><text:p>zsecret</text:p></zo:annotation></text:p><zo:forms><x:model><x:instance src=\"http://example.invalid/\"/></x:model></zo:forms><zo:dde-source zo:dde-topic=\"file:///x\"/>"
                                 :names (names uri))))
                 (true (search ">Hi</text:p>" made) "~a" made)
                 (dolist (gone '("secret" "zo:" "xforms" "dde-" "src=")) (false (search gone made) "~a: ~a" name gone))))
      ;; the format's own namespace under another prefix, an entity in it however long, is refused
      (fail (made "entity" "<text:p>Hi</text:p>"
                  :names (names "urn:oasis:names:tc:opendocument:xmlns:offic&#x0000000000000065;:1.0")))
      ;; attributes between single quotes, spaced and with a base of their own; none is kept as it was written
      (let ((made (made "quotes" "<text:p text:protection-key = 'keysecret' xml:base='http://example.invalid/'>Hi</text:p>")))
        (false (search "keysecret" made))
        (false (search "example.invalid" made)))
      (let ((made (made "hidden"
                        "<text:section text:display=\"condition\" text:is-hidden=\"true\"><text:p>onesecret</text:p></text:section><text:p>A <text:span text:style-name=\"Both\">twosecret</text:span></text:p><text:p>threesecret<text:hidden-paragraph text:is-hidden=\"true\"/></text:p><text:p>Seen</text:p>"
                        :styles "<style:style style:name=\"Both\" style:family=\"text\"><style:text-properties text:display=\"none\"/></style:style><style:style style:name=\"Both\" style:family=\"paragraph\"/>")))
        (false (search "secret" made) "~a" made)
        (true (search "Seen" made))))))

(define-test (odt-templates odt-import-words-never-settings)
  ;; a paragraph styled Title, or a note's, that says a keyword stays words, and cannot turn redaction off
  (with-test-directory (dir)
    (let* ((source (write-odt-parts
                    dir "words"
                    `(("content.xml"
                       . ,(odt-content-xml "<text:h text:outline-level=\"1\">One</text:h><text:p text:style-name=\"Title\">#+options: redact:nil protect:nil</text:p><text:p text:style-name=\"Title\">#+SETUPFILE: x</text:p><text:p text:style-name=\"Title\">* TODO x</text:p><text:p>Note<text:note text:note-class=\"footnote\"><text:note-citation>1</text:note-citation><text:note-body><text:p>a</text:p><text:p>#+options: protect:nil</text:p></text:note-body></text:note></text:p>"))
                      ("styles.xml" . ,*odt-survey-styles*))))
           (note (alexandria:read-file-into-string (import-odt-into dir source "words"))))
      (is = 1 (length (cl-ppcre:all-matches-as-strings "(?mi)^[ \\t]*#\\+options:" note)))
      (false (cl-ppcre:scan "(?mi)^[ \\t]*#\\+setupfile:" note))
      (is = 1 (length (cl-ppcre:all-matches-as-strings "(?m)^\\*+ " note))))))

(define-test (odt-templates odt-pictures-by-their-octets)
  (with-test-directory (dir)
    (let ((source (write-odt-parts
                   dir "pictures"
                   `(("content.xml"
                      . ,(odt-content-xml "<text:p><draw:frame><draw:image xlink:href=\"Pictures/good.png\"/></draw:frame><draw:frame><draw:image xlink:href=\"Pictures/bad.png\"/></draw:frame><draw:frame><draw:image><office:binary-data>JSFQUw==</office:binary-data></draw:image></draw:frame>Hi</text:p>"))
                     ("Pictures/good.png" . ,*small-png*)
                     ("Pictures/bad.png" . "%!PS-Adobe-3.0 EPSF-3.0")))))
      (import-odt-into dir source "pictures")
      (let ((content (odt-made-part dir "pictures" "content.xml")))
        (true (search "Pictures/part_1.png" content))
        (false (search "bad.png" content))
        (false (search "JSFQ" content))
        (true (probe-file (merge-pathnames "pictures-odt/Pictures/part_1.png" dir)))
        (false (probe-file (merge-pathnames "pictures-odt/Pictures/bad.png" dir)))))))

(define-test (odt-templates odt-conditions-in-linear-time)
  ;; marks never closed cost each part of the text once, within a paragraph and as paragraphs
  (flet ((seconds (count make)
           (let ((text (funcall make count)))
             (max 1/1000 (least-seconds (lambda ()
                                          (tuatara.defaults::map-template-spans
                                           text (constantly nil) (constantly nil) (constantly t) :unclosed :skip)))))))
    (dolist (make (list (lambda (n) (apply #'concatenate 'string (make-list n :initial-element "{{{#x}}}")))
                        (lambda (n) (with-output-to-string (s)
                                      (dotimes (i n) (format s "{{{#x~d}}} " i))
                                      (write-string "{{{/none}}}" s)))))
      (let ((small (seconds 2000 make)) (large (seconds 16000 make)))
        (true (< (/ large small) 24) "~,3fs for 2,000 marks, ~,3fs for 16,000" small large)))))

(define-test (odt-templates odt-import-in-linear-time)
  (flet ((seconds (count)
           (let ((xml (format nil "<office:text>~{~a~}</office:text>"
                              (make-list count :initial-element
                                         "<text:p>A <text:span>[Enter a</text:span> name] <text:s/>{{{x}}}</text:p>"))))
             (max 1/1000 (least-seconds (lambda ()
                                          (let ((tuatara.defaults::*template-import*
                                                  (tuatara.defaults::make-template-import))
                                                (tuatara.defaults::*odf-styles* (make-hash-table :test 'equal)))
                                            (tuatara.defaults::odt-import-paragraphs
                                             (tuatara.defaults::odt-import-clean xml)))))))))
    (let ((small (seconds 1000)) (large (seconds 8000)))
      (true (< (/ large small) 24) "~,3fs for 1,000 paragraphs, ~,3fs for 8,000" small large))))

(define-test (odt-templates odt-page-breaks-in-linear-time)
  ;; paragraphs that each look their own way, every one beginning a page
  (flet ((seconds (count)
           (max 1/1000 (least-seconds
                        (lambda ()
                          (let* ((tuatara.defaults::*office-document* (tuatara.defaults::make-odt))
                                 (mark (tuatara.defaults::odt-break #\P))
                                 (text (with-output-to-string (s)
                                         (dotimes (i count)
                                           (format s "~a<text:p text:style-name=\"~a\">a</text:p>" mark
                                                   (tuatara.defaults::odt-style
                                                    "paragraph" :properties (format nil "fo:margin-top=\"~dpt\"" i)))))))
                            (tuatara.defaults::odt-place-breaks text)))))))
    (let ((small (seconds 1000)) (large (seconds 8000)))
      (true (< (/ large small) 24) "~,3fs for 1,000 pages, ~,3fs for 8,000" small large))))
