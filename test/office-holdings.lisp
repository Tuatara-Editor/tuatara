;;;; test/office-holdings.lisp --- What a crafted office file holds is said in the note read from it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defparameter *ooxml-test-relations* "xmlns='http://schemas.openxmlformats.org/package/2006/relationships'"
  "The namespace of the relations of an Office file the tests make.")

(defparameter *ooxml-test-types* "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  "The start of the types of the relations of an Office file the tests make.")

(defparameter *ooxml-test-w* "xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'"
  "The namespace of a Word document's text, bound to w as Word writes it.")

(defun ooxml-test-octets (main-target &rest parts)
  "The octets of an Office file made for the tests: _rels/.rels naming
MAIN-TARGET its main part, then PARTS, each (NAME . TEXT)."
  (tuatara.defaults::zip-octets
   (cons (cons "_rels/.rels"
               (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/officeDocument' Target='~a'/></Relationships>"
                       *ooxml-test-relations* *ooxml-test-types* main-target))
         parts)))

(defun docx-test-note (&rest parts)
  "The note read from a Word document made of PARTS, its main part
word/document.xml."
  (tuatara.defaults::docx-read-note "test.docx" :octets (apply #'ooxml-test-octets "word/document.xml" parts)))

(defun docx-test-body (body)
  "The part word/document.xml of a Word document whose body is BODY."
  (cons "word/document.xml" (format nil "<w:document ~a><w:body>~a</w:body></w:document>" *ooxml-test-w* body)))

(defun docx-test-paragraph (text &optional (properties ""))
  "A paragraph of a Word document holding TEXT, with PROPERTIES (w:pPr's inside)."
  (format nil "<w:p><w:pPr>~a</w:pPr><w:r><w:t>~a</w:t></w:r></w:p>" properties text))

(defun note-holds (note &rest texts)
  "Check that NOTE holds each of TEXTS."
  (dolist (text texts)
    (true (search text note) "~s not in~%~a" text note)))

(define-test (docx-view xml-names-read-by-namespace)
  ;; a part's names are written with the reader's prefixes whatever the file binds; another namespace under
  ;; one of those prefixes is none of the names looked for, and a prefix never bound is kept
  (let* ((table (let ((table (make-hash-table :test 'equal)))
                  (setf (gethash "urn:main" table) "w" (gethash "urn:bare" table) "")
                  table))
         (tree (tuatara.text:xml-standard-names
                (tuatara.text:xml-parse "<ns0:a xmlns:ns0='urn:main' ns0:v='1'><b xmlns='urn:main'/><w:c xmlns:w='urn:other'/><q:d/><e xmlns='urn:bare' x='2'/></ns0:a>")
                table))
         (root (tuatara.text:xml-root tree)))
    (is equal "w:a" (tuatara.text:xml-name root))
    (is equal "1" (tuatara.text:xml-attribute root "w:v"))
    (is equal '("w:b" "x-w:c" "q:d" "e") (mapcar #'tuatara.text:xml-name (tuatara.text:xml-children root)))
    (is equal "2" (tuatara.text:xml-attribute (fourth (tuatara.text:xml-children root)) "x"))))

(define-test (docx-view word-text-under-any-prefix)
  ;; the text of a Word document is read whatever prefix it binds Word's namespace to, as Word reads it
  (let ((main "http://schemas.openxmlformats.org/wordprocessingml/2006/main"))
    (note-holds (docx-test-note
                 (cons "word/document.xml"
                       (format nil "<ns0:document xmlns:ns0='~a'><ns0:body><ns0:p><ns0:r><ns0:t>Seen by Word</ns0:t></ns0:r></ns0:p></ns0:body></ns0:document>"
                               main)))
                "Seen by Word")
    (note-holds (docx-test-note
                 (cons "word/document.xml"
                       (format nil "<document xmlns='~a'><body><p><r><t>Also seen</t></r></p></body></document>" main)))
                "Also seen")))

(define-test (docx-view macros-and-objects-found-as-word-finds-them)
  ;; a macro project and an embedded object are found by their relations' types and their content types,
  ;; whatever their parts are called, and by their names in any case
  (let ((body (docx-test-body (docx-test-paragraph "Hello"))))
    (note-holds (docx-test-note body
                                (cons "word/_rels/document.xml.rels"
                                      (format nil "<Relationships ~a><Relationship Id='rId9' Type='http://schemas.microsoft.com/office/2006/relationships/vbaProject' Target='data1.bin'/><Relationship Id='rId8' Type='~a/oleObject' Target='media/item1.bin'/></Relationships>"
                                              *ooxml-test-relations* *ooxml-test-types*))
                                (cons "word/data1.bin" "x") (cons "word/media/item1.bin" "x"))
                "- Macros :: yes (word/data1.bin), never run" "- Embedded files :: word/media/item1.bin (not opened)")
    (note-holds (docx-test-note body (cons "word/VBAPROJECT.BIN" "x")) "- Macros :: yes (word/VBAPROJECT.BIN), never run")
    (note-holds (docx-test-note body
                                (cons "[Content_Types].xml"
                                      "<Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Override PartName='/word/x.dat' ContentType='application/vnd.ms-office.vbaProject'/></Types>")
                                (cons "word/x.dat" "x"))
                "- Macros :: yes (word/x.dat), never run")))

(define-test (docx-view field-instructions-shown)
  ;; what a field fetches or runs is shown where it stands and listed first; a HYPERLINK field is a link
  (let* ((w (lambda (text) (format nil "<w:r><w:instrText>~a</w:instrText></w:r>" text)))
         (char (lambda (type) (format nil "<w:r><w:fldChar w:fldCharType='~a'/></w:r>" type)))
         (note (docx-test-note
                (docx-test-body
                 (format nil "<w:p><w:r><w:t>Before </w:t></w:r>~a~a~a~a<w:r><w:t>shown</w:t></w:r>~a~a~a~a<w:fldSimple w:instr=' HYPERLINK &quot;http://elsewhere.example/&quot; '><w:r><w:t>our site</w:t></w:r></w:fldSimple>~a~a~a<w:r><w:t>3</w:t></w:r>~a</w:p>"
                         (funcall char "begin") (funcall w " INCLUDEPICTURE ") (funcall w "\"http://tracker.example/p.png\" ")
                         (funcall char "separate") (funcall char "end")
                         (funcall char "begin") (funcall w " DDEAUTO cmd.exe \"/k calc.exe\" ") (funcall char "end")
                         (funcall char "begin") (funcall w " PAGE ") (funcall char "separate") (funcall char "end"))))))
    (note-holds note
                "[field: INCLUDEPICTURE \"http://tracker.example/p.png\"]shown"
                "[field: DDEAUTO cmd.exe \"/k calc.exe\"]"
                "[[http://elsewhere.example/][our site]]"
                "- Links outside it :: http://elsewhere.example/ (none followed)"
                "- Fields that fetch or run :: DDEAUTO cmd.exe \"/k calc.exe\", INCLUDEPICTURE \"http://tracker.example/p.png\" (none run)")
    ;; a field that only numbers pages keeps its result alone
    (false (search "[field: PAGE" note))))

(define-test (docx-view footnote-heading-stays-text)
  ;; a heading in a footnote is text of the footnote, never a section of the note
  (let ((note (docx-test-note
               (cons "word/footnotes.xml"
                     (format nil "<w:footnotes ~a><w:footnote w:id='1'>~a~a</w:footnote></w:footnotes>" *ooxml-test-w*
                             (docx-test-paragraph "A note.")
                             (docx-test-paragraph "About this document" "<w:outlineLvl w:val='0'/>")))
               (docx-test-body "<w:p><w:r><w:t>Text</w:t></w:r><w:r><w:footnoteReference w:id='1'/></w:r></w:p>"))))
    (note-holds note "About this document")
    (is = 1 (length (cl-ppcre:all-matches-as-strings "(?m)^\\* About this document" note)))))

(defun docx-test-level (level &key (start 1) (form "decimal") (text (format nil "%~d." (1+ level))) (more ""))
  "A w:lvl of a Word document's list: LEVEL, from 0, begun at START (none when NIL), its numbers of FORM written as
TEXT says, MORE of its elements after them."
  (format nil "<w:lvl w:ilvl='~d'>~@[<w:start w:val='~d'/>~]<w:numFmt w:val='~a'/>~a<w:lvlText w:val='~a'/></w:lvl>"
          level start form more text))

(defun docx-test-numbering (abstracts lists)
  "The part word/numbering.xml of a Word document: ABSTRACTS, each the inside of a w:abstractNum numbered from 0, and
LISTS, each (ABSTRACT . OVERRIDES), a w:num numbered from 1."
  (cons "word/numbering.xml"
        (format nil "<w:numbering ~a>~{~a~}~{~a~}</w:numbering>" *ooxml-test-w*
                (loop for inside in abstracts for id from 0
                      collect (format nil "<w:abstractNum w:abstractNumId='~d'>~a</w:abstractNum>" id inside))
                (loop for (abstract . overrides) in lists for id from 1
                      collect (format nil "<w:num w:numId='~d'><w:abstractNumId w:val='~d'/>~{~a~}</w:num>"
                                      id abstract overrides)))))

(defun docx-test-item (text level &optional (list 1) (properties ""))
  "A paragraph holding TEXT, an item of LEVEL of the list numbered LIST, with other PROPERTIES."
  (docx-test-paragraph text (format nil "~a<w:numPr><w:ilvl w:val='~d'/><w:numId w:val='~d'/></w:numPr>"
                                    properties level list)))

(defun docx-test-listed (abstracts lists &rest body)
  "The text of a Word document of BODY, its lists those DOCX-TEST-NUMBERING makes of ABSTRACTS and LISTS."
  (let ((note (docx-test-note (docx-test-numbering abstracts lists)
                              (docx-test-body (format nil "~{~a~}" body)))))
    (subseq note (search "* The text" note))))

(defparameter *docx-test-levels* (format nil "~a~a~a" (docx-test-level 0) (docx-test-level 1) (docx-test-level 2))
  "The first three levels of a Word document's list, each from 1 with a full stop.")

(define-test (docx-view list-numbers-by-list-and-level)
  ;; numbered items count within their own list and level, from their first number again under a new item above,
  ;; and go on after another list and a heading as the document shows them
  (note-holds (docx-test-listed (list *docx-test-levels* *docx-test-levels*) '((0) (1))
                                (docx-test-item "one" 0) (docx-test-item "one a" 1) (docx-test-item "one b" 1)
                                (docx-test-item "two" 0) (docx-test-item "two a" 1) (docx-test-item "other one" 0 2)
                                (docx-test-paragraph "Next part" "<w:outlineLvl w:val='0'/>")
                                (docx-test-item "after one" 0))
              (format nil "1. one~%  1. one a~%  2. one b~%2. two~%  1. two a~%1. other one~%")
              (format nil "3. after one~%")))

(define-test (docx-view list-numbers-as-the-document-shows-them)
  ;; a list begins at its first number, counts on through what stands between its items and in a control, and
  ;; with the other lists of its series, one told to begin again but for its first item
  (let ((parts (list (docx-test-numbering
                      (list (docx-test-level 0 :start 5))
                      '((0) (0) (0 "<w:lvlOverride w:ilvl='0'><w:startOverride w:val='1'/></w:lvlOverride>")))
                     (docx-test-body (concatenate 'string (docx-test-item "one" 0) (docx-test-item "two" 0)
                                                  (docx-test-paragraph "between")
                                                  "<w:tbl><w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl>"
                                                  (docx-test-item "three" 0)
                                                  "<w:sdt><w:sdtContent>" (docx-test-item "four" 0 2)
                                                  "</w:sdtContent></w:sdt>"
                                                  (docx-test-item "again" 0 3) (docx-test-item "and" 0 3))))))
    (note-holds (apply #'docx-test-note parts) (format nil "5. one~%6. two~%") (format nil "7. three~%")
                (format nil "8. four~%") (format nil "1. again~%2. and~%"))
    ;; in a note to write in, the export counts, and is told where it does not begin at 1
    (let ((tuatara.defaults::*office-read-writing* t))
      (note-holds (apply #'docx-test-note parts) (format nil "5. [@5] one~%6. two~%") (format nil "7. [@7] three~%")))))

(define-test (docx-view numbered-headings-are-counted)
  ;; a heading that is an item of a list has a number, shown, and the items under it begin again
  (let ((heading "<w:outlineLvl w:val='0'/>"))
    (note-holds (docx-test-listed (list (format nil "~a~a" (docx-test-level 0) (docx-test-level 1 :text "%1.%2")))
                                  '((0))
                                  (docx-test-item "Scope" 0 1 heading) (docx-test-item "first" 1)
                                  (docx-test-item "second" 1)
                                  (docx-test-item "" 0 1 heading)
                                  (docx-test-item "Terms" 0 1 heading) (docx-test-item "third" 1)
                                  (docx-test-item "item" 0))
                "* [no. 1.] Scope" "1. [no. 1.1] first" "2. [no. 1.2] second" (format nil "2. ~%")
                "* [no. 3.] Terms" "1. [no. 3.1] third" "4. item")))

(define-test (docx-view numbered-paragraphs-in-cells-are-counted)
  ;; an item in a table's cell shows its number there, and the list goes on after the table; one in a table in
  ;; the cell too
  (note-holds (docx-test-listed (list *docx-test-levels*) '((0)) (docx-test-item "a" 0)
                                "<w:tbl><w:tr><w:tc>" (docx-test-item "cell one" 0) (docx-test-item "cell two" 0)
                                "<w:tbl><w:tr><w:tc>" (docx-test-item "inner" 0)
                                "</w:tc></w:tr></w:tbl><w:p/></w:tc><w:tc>"
                                (docx-test-item "deep" 1) "</w:tc></w:tr></w:tbl>" (docx-test-item "b" 0))
              "[no. 2.] cell one [no. 3.] cell two [no. 4.] inner" "[no. 1.] deep" (format nil "5. b~%")))

(define-test (docx-view list-levels-as-the-document-gives-them)
  ;; a level with no number to begin at begins at 0; a list may have a whole level of its own, and a definition
  ;; may only point at another by a style
  (note-holds (docx-test-listed (list (docx-test-level 0 :start nil)) '((0)) (docx-test-item "a" 0)
                                (docx-test-item "b" 0))
              (format nil "0. a~%1. b~%"))
  (note-holds (docx-test-listed (list (docx-test-level 0 :form "bullet" :text "o"))
                                (list (list 0 (format nil "<w:lvlOverride w:ilvl='0'>~a</w:lvlOverride>"
                                                      (docx-test-level 0 :start 7))))
                                (docx-test-item "a" 0) (docx-test-item "b" 0))
              (format nil "7. a~%8. b~%"))
  (note-holds (docx-test-listed (list (format nil "<w:styleLink w:val='L'/>~a" (docx-test-level 0 :start 3))
                                      "<w:numStyleLink w:val='L'/>")
                                '((0) (1))
                                (docx-test-item "a" 0 2) (docx-test-item "b" 0 2))
              (format nil "3. a~%4. b~%"))
  ;; an override's number is the one the level begins at each time it begins
  (note-holds (docx-test-listed (list *docx-test-levels*)
                                '((0 "<w:lvlOverride w:ilvl='1'><w:startOverride w:val='4'/></w:lvlOverride>"))
                                (docx-test-item "a" 0) (docx-test-item "b" 1) (docx-test-item "c" 0)
                                (docx-test-item "d" 1))
              (format nil "1. a~%  4. b~%2. c~%  4. d~%")))

(define-test (docx-view list-levels-begin-again-as-told)
  ;; a level begins again after the level named, or any above it: after none with 0, and after the one above it
  ;; where the one named is below it
  (flet ((level-two (restart)
           (docx-test-listed (list (format nil "~a~a~a" (docx-test-level 0) (docx-test-level 1)
                                           (docx-test-level 2 :more (format nil "<w:lvlRestart w:val='~d'/>" restart))))
                             '((0))
                             (docx-test-item "a" 0) (docx-test-item "b" 1) (docx-test-item "c" 2) (docx-test-item "d" 1)
                             (docx-test-item "e" 2) (docx-test-item "f" 0) (docx-test-item "g" 1)
                             (docx-test-item "h" 2))))
    (note-holds (level-two 0) "1. c" "2. e" "3. h")
    (note-holds (level-two 1) "1. c" "2. e" "1. h")
    (note-holds (level-two 2) "1. c" "1. e" "1. h")
    (note-holds (level-two 7) "1. c" "1. e" "1. h")))

(define-test (docx-view list-numbers-in-their-own-form)
  ;; what the document writes before an item is shown where it is more than its number and a full stop
  (note-holds (docx-test-listed (list (format nil "~a~a~a~a" (docx-test-level 0 :form "upperRoman" :text "§ %1")
                                              (docx-test-level 1 :form "lowerLetter" :text "(%2)" :start 26)
                                              (docx-test-level 2 :text "%1.%2.%3" :more "<w:isLgl/>")
                                              (docx-test-level 3 :form "hebrew1" :text "%4)")))
                                '((0))
                                (docx-test-item "a" 0) (docx-test-item "b" 1) (docx-test-item "c" 1)
                                (docx-test-item "d" 2)
                                (docx-test-item "e" 3))
              "1. [no. § I] a" "26. [no. (z)] b" "27. [no. (aa)] c" "1. [no. 1.27.1] d"
              "1. [no. 1), in the form hebrew1] e")
  (note-holds (docx-test-listed (list (docx-test-level 0 :text "%1)")) '((0)) (docx-test-item "a" 0))
              (format nil "1) a~%")))

(define-test (docx-view list-numbers-not-certain-are-said)
  ;; where the number shown depends on the program, or on whether deleted and hidden words are shown, all there may
  ;; be are given when they are few, and the reason once at the end
  (labels ((marked (text mark) (docx-test-item text 0 1 (format nil "<w:rPr>~a</w:rPr>" mark)))
           (deleted (text) (marked text "<w:del w:id='1' w:author='K'/>"))
           (hidden (text) (marked text "<w:vanish/>"))
           (note (&rest items) (apply #'docx-test-listed (list *docx-test-levels*) '((0)) items)))
    (loop for (item why) in (list (list (deleted "b") "- whether a paragraph whose end a tracked change deleted")
                                  (list (hidden "b") "- whether a hidden paragraph"))
          for note = (note (docx-test-item "a" 0) item (docx-test-item "c" 0) (docx-test-item "d" 0))
          do (note-holds note "1. a" "2. b" "3. [no. 3. or 2.] c" "4. [no. 4. or 3.] d" "* Numbers not certain")
             (is = 1 (occurrences why note))
             (is = 1 (occurrences "- whether" note)))
    ;; both open at once: neither, one or both of them left out
    (let ((note (note (docx-test-item "a" 0) (deleted "b") (hidden "c") (docx-test-item "d" 0))))
      (note-holds note "3. [no. 3. or 2.] c" "4. [no. 4. or 3. or 2.] d")
      (is = 2 (occurrences "- whether" note)))
    ;; more than three: only that it is not certain
    (note-holds (docx-test-listed (list *docx-test-levels*)
                                  '((0) (0 "<w:lvlOverride w:ilvl='0'><w:lvl w:ilvl='0'><w:start w:val='40'/><w:numFmt w:val='decimal'/><w:lvlText w:val='%1.'/></w:lvl></w:lvlOverride>"))
                                  (docx-test-item "a" 0) (deleted "b") (hidden "c") (docx-test-item "d" 0 2))
                "[no. uncertain] d"))
  ;; an item of a level nothing is said of
  (note-holds (docx-test-listed (list (docx-test-level 0)) '((0)) (docx-test-item "a" 1)) "- [no. ?] a"))

(define-test (docx-view list-levels-not-used-yet-raise-no-doubt)
  ;; a level is used by its own items alone: a sub-item before the first shows the number that one begins at, and
  ;; the first begins there, also in a list told to begin again
  (let ((levels (list (format nil "~a~a" (docx-test-level 0) (docx-test-level 1 :text "%1.%2")))))
    (let ((note (docx-test-listed levels '((0)) (docx-test-item "a" 1) (docx-test-item "b" 0) (docx-test-item "c" 1)
                                  (docx-test-item "d" 0))))
      (note-holds note "[no. 1.1] a" (format nil "~%1. b") "[no. 1.1] c" (format nil "~%2. d")
                  "- what a level counts from when it is not used in order")
      (is = 0 (occurrences " or " (subseq note (search "* The text" note) (search "* Numbers" note)))))
    (note-holds (docx-test-listed levels '((0) (0 "<w:lvlOverride w:ilvl='0'><w:startOverride w:val='1'/></w:lvlOverride><w:lvlOverride w:ilvl='1'><w:startOverride w:val='1'/></w:lvlOverride>"))
                                  (docx-test-item "a" 0) (docx-test-item "b" 1 2) (docx-test-item "c" 0 2))
                (format nil "~%1. a") "[no. 1.1] b" (format nil "~%1. c")
                "- what a level counts from when it is not used in order")
    ;; begun again at a sub-item, just after another list of its kind used that level
    (let ((again "<w:lvlOverride w:ilvl='0'><w:startOverride w:val='1'/></w:lvlOverride><w:lvlOverride w:ilvl='1'><w:startOverride w:val='1'/></w:lvlOverride>"))
      (note-holds (docx-test-listed levels `((0) (0 ,again)) (docx-test-item "a" 0) (docx-test-item "b" 1)
                                    (docx-test-item "c" 1 2))
                  "- what a level counts from when it is not used in order")
      (false (search "* Numbers not certain"
                     (docx-test-listed levels `((0) (0 ,again)) (docx-test-item "a" 0) (docx-test-item "b" 1)
                                       (docx-test-item "c" 0 2) (docx-test-item "d" 1 2)))))
    ;; the level's own number alone is shown: said all the same, and never of a list in the usual order
    (flet ((doubt-p (lists &rest items)
             (search "* Numbers not certain" (apply #'docx-test-listed (list *docx-test-levels*) lists items))))
      (true (doubt-p '((0)) (docx-test-item "a" 1) (docx-test-item "b" 0)))
      (true (doubt-p '((0)) (docx-test-item "a" 0) (docx-test-item "b" 2) (docx-test-item "c" 1)))
      (false (doubt-p '((0)) (docx-test-item "a" 0) (docx-test-item "b" 1) (docx-test-item "c" 2) (docx-test-item "d" 1)
                      (docx-test-item "e" 0) (docx-test-item "f" 1))))))

(define-test (docx-view list-numbers-apart-in-each-part)
  ;; a header, a note and a text box count for themselves, the text not going on from them
  (let ((note (docx-test-note
               (docx-test-numbering (list *docx-test-levels*) '((0)))
               (cons "word/_rels/document.xml.rels"
                     (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/header' Target='header1.xml'/></Relationships>"
                             *ooxml-test-relations* *ooxml-test-types*))
               (cons "word/header1.xml" (format nil "<w:hdr ~a>~a~a</w:hdr>" *ooxml-test-w*
                                                (docx-test-item "head one" 0) (docx-test-item "head two" 0)))
               (cons "word/footnotes.xml" (format nil "<w:footnotes ~a><w:footnote w:id='1'>~a</w:footnote><w:footnote w:id='2'>~a</w:footnote></w:footnotes>"
                                                  *ooxml-test-w* (docx-test-item "note one" 0)
                                                  (docx-test-item "note two" 0)))
               (docx-test-body (format nil "~a<w:p><w:r><w:t>x</w:t></w:r><w:r><w:footnoteReference w:id='1'/></w:r><w:r><w:footnoteReference w:id='2'/></w:r></w:p><w:p><w:r><w:pict><w:txbxContent>~a</w:txbxContent></w:pict></w:r></w:p>~a"
                                       (docx-test-item "a" 0) (docx-test-item "boxed" 0) (docx-test-item "b" 0))))))
    (note-holds note "1. head one 2. head two" (format nil "1. a~%") "[text box: 1. boxed]" (format nil "2. b~%")
                "[fn:1] 1. note one"
                ;; whether a note goes on from the one before it differs
                "1. [no. 1. or 2.] note two")))

(define-test (docx-view equations-keep-what-they-say)
  ;; brackets, a root's degree, a sum's sign and limits, an accent and a matrix are part of the formula
  (flet ((run (text) (format nil "<m:r><m:t>~a</m:t></m:r>" text)))
    (loop for (xml words)
            in `((,(format nil "<m:sSup><m:e><m:d><m:e>~a</m:e></m:d></m:e><m:sup>~a</m:sup></m:sSup>" (run "a+b")
                           (run 2))
                  "(a+b)^{2}")
                 (,(format nil "<m:d><m:dPr><m:begChr m:val='|'/><m:endChr m:val=''/><m:sepChr m:val=','/></m:dPr><m:e>~a</m:e><m:e>~a</m:e></m:d>" (run "x") (run "y"))
                  "|x,y")
                 (,(format nil "<m:rad><m:deg>~a</m:deg><m:e>~a</m:e></m:rad>" (run 3) (run "x")) "√[3](x)")
                 (,(format nil "<m:rad><m:radPr><m:degHide m:val='1'/></m:radPr><m:deg/><m:e>~a</m:e></m:rad>"
                           (run "x")) "√(x)")
                 (,(format nil "<m:nary><m:naryPr><m:chr m:val='∑'/></m:naryPr><m:sub>~a</m:sub><m:sup>~a</m:sup><m:e>~a</m:e></m:nary>" (run "i=1") (run "n") (run "i"))
                  "∑_{i=1}^{n}i")
                 (,(format nil "<m:nary><m:sub/><m:sup/><m:e>~a</m:e></m:nary>" (run "x")) "∫x")
                 (,(format nil "<m:func><m:fName>~a</m:fName><m:e>~a</m:e></m:func>" (run "sin") (run "x")) "sin x")
                 (,(format nil "<m:m><m:mPr/><m:mr><m:e>~a</m:e><m:e>~a</m:e></m:mr><m:mr><m:e>~a</m:e><m:e>~a</m:e></m:mr></m:m>" (run 1) (run 2) (run 3) (run 4))
                  "[1, 2; 3, 4]"))
          do (note-holds (docx-test-note (docx-test-body (format nil "<w:p><m:oMath>~a</m:oMath></w:p>" xml)))
                         (format nil "[equation: ~a]" words)))))

(define-test (docx-view links-written-as-fields-read-as-links)
  ;; a link keeps its address however it is written, in the note read and in one to write in
  (let ((body (docx-test-body "<w:p><w:r><w:t>See </w:t></w:r><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText> HYPERLINK </w:instrText></w:r><w:r><w:instrText>&quot;https://example.org/a&quot; </w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>the site</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r><w:r><w:t> now</w:t></w:r></w:p>")))
    (dolist (writing '(nil t))
      (let ((tuatara.defaults::*office-read-writing* writing))
        (note-holds (docx-test-note body) "See [[https://example.org/a][the site]] now"))))
  ;; a field that ends elsewhere, and one within another, are read as before
  (note-holds (docx-test-note (docx-test-body "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText>HYPERLINK &quot;https://example.org/a&quot;</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>the</w:t></w:r></w:p><w:p><w:r><w:t>site</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>"))
              "https://example.org/a" "the" "site"))

(define-test (docx-view links-as-fields-keep-place-and-tip)
  ;; the place in the page a link leads to, and the tip and the frame it has, are in the note
  (flet ((link (instruction)
           (docx-test-note (docx-test-body (format nil "<w:p><w:fldSimple w:instr='~a'><w:r><w:t>words</w:t></w:r></w:fldSimple></w:p>"
                                                   instruction)))))
    (note-holds (link "HYPERLINK &quot;https://good.example/&quot; \\l &quot;part&quot;")
                (format nil "~%[[https://good.example/#part][words]]"))
    (note-holds (link "HYPERLINK &quot;https://good.example/&quot; \\l &quot;part&quot; \\o &quot;a tip&quot;")
                "[field: HYPERLINK \"https://good.example/\" \\​l \"part\" \\​o \"a tip\"][[https://good.example/#part][words]]")))

(define-test (docx-view changes-to-more-than-words-are-said)
  ;; a row, a cell, the end of a paragraph, a place moved from and to, a look, and two people's changes at
  ;; once: each marked where it stands or listed, with who made it
  (let ((who "w:id='9' w:author='Kim' w:date='2026-01-02'"))
    (flet ((body (control &rest arguments)
             (docx-test-note (docx-test-body (cl-ppcre:regex-replace-all "@" (apply #'format nil control arguments)
                                                                         who))))
           (cell (properties words)
             (format nil "<w:tc><w:tcPr>~a</w:tcPr><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:tc>" properties words)))
      (note-holds (body "<w:tbl><w:tr><w:trPr><w:del @/></w:trPr>~a</w:tr><w:tr><w:trPr><w:ins @/></w:trPr>~a</w:tr></w:tbl>"
                        (cell "" "gone") (cell "" "new"))
                  "- Tracked changes :: 2 (listed at the end)" "| +gone+ |" "| _new_ "
                  "- Row deleted by Kim, 2026-01-02 :: gone"
                  "- Row inserted by Kim, 2026-01-02 :: new")
      (note-holds (body "<w:tbl><w:tr>~a~a~a</w:tr></w:tbl>" (cell "<w:cellDel @/>" "gone")
                        (cell "<w:cellIns @/>" "new")
                        (cell "<w:cellMerge @ w:vMerge='cont'/>" "one"))
                  "| +gone+ | _new_ | one |" "- Cell deleted by Kim" "- Cell inserted by Kim"
                  "- Cells merged or split by Kim")
      (note-holds (body "<w:p><w:pPr><w:rPr><w:del @/></w:rPr></w:pPr><w:r><w:t>first</w:t></w:r></w:p>") "first +¶+"
                  "- End of a paragraph deleted by Kim, 2026-01-02 :: first")
      ;; a paragraph put in whole is one change
      (note-holds (body "<w:p><w:pPr><w:rPr><w:ins @/></w:rPr></w:pPr><w:ins @><w:r><w:t>all</w:t></w:r></w:ins></w:p>")
                  "- Tracked changes :: 1 " "_all_")
      (note-holds (body "<w:p><w:moveFrom @><w:r><w:t>there</w:t></w:r></w:moveFrom></w:p><w:p><w:moveTo @><w:r><w:t>there</w:t></w:r></w:moveTo></w:p>")
                  "+there+" "_there_" "- Moved from here by Kim" "- Moved here by Kim")
      (note-holds (body "<w:p><w:pPr><w:pPrChange @><w:pPr/></w:pPrChange></w:pPr><w:r><w:t>set</w:t></w:r></w:p><w:p><w:r><w:rPr><w:vanish/><w:rPrChange @><w:rPr/></w:rPrChange></w:rPr><w:t>secret</w:t></w:r></w:p>")
                  "- Formatting changed by Kim, 2026-01-02 :: set" "[hidden: secret]"
                  "- Hidden by Kim, 2026-01-02 :: secret")
      (note-holds (body "<w:p><c:conflictIns xmlns:c='http://schemas.microsoft.com/office/word/2010/wordml' @><w:r><w:t>mine</w:t></w:r></c:conflictIns><c:conflictDel xmlns:c='http://schemas.microsoft.com/office/word/2010/wordml' @><w:r><w:t>yours</w:t></w:r></c:conflictDel></w:p>")
                  "_mine_" "+yours+" "- Inserted, against another's change by Kim"
                  "- Deleted, against another's change by Kim")
      (note-holds (body "<w:p><m:oMath><w:del @><m:r><m:t>x</m:t></m:r></w:del></m:oMath></w:p>")
                  "- Deleted by Kim, 2026-01-02 :: x"))))

(define-test (docx-view headings-of-no-words-are-none)
  ;; an empty paragraph in a heading's style looks like an empty paragraph, and is read as one
  (let ((note (docx-test-note (docx-test-body (concatenate 'string "<w:p><w:pPr><w:outlineLvl w:val='0'/></w:pPr></w:p>"
                                                           (docx-test-paragraph "Words"))))))
    (note-holds note "Words")
    (false (cl-ppcre:scan "(?m)^\\*+ *$" note) "~a" note)))

(define-test (docx-view marks-stand-against-the-words)
  ;; a tab or a line break at the end of bold words stands outside the marks, which Org reads there alone
  (flet ((marked (text &optional after) (tuatara.defaults::office-marked-text text '(:bold) nil after)))
    (is string= (format nil "*Name*\\\\~%") (marked (format nil "Name\\\\~%") #\A))
    (is string= (format nil "*Name:*~c" #\Tab) (marked (format nil "Name:~c" #\Tab) #\A))
    (is string= (format nil " \\\\~%*a*" ) (marked (format nil " \\\\~%a")))
    (is string= (format nil "\\\\~%") (marked (format nil "\\\\~%")))))

(define-test (docx-view default-style-however-said)
  ;; the style of paragraphs that name none is marked with 1, true or on
  (dolist (true '("1" "true" "on"))
    (let ((tuatara.defaults::*office-reading*
            (tuatara.defaults::docx-reading-of
             "x.docx" (ooxml-test-octets
                       "word/document.xml" (docx-test-body "")
                       (cons "word/styles.xml" (format nil "<w:styles ~a><w:style w:type='paragraph' w:default='~a' w:styleId='N'><w:name w:val='Normal'/></w:style></w:styles>" *ooxml-test-w* true))))))
      (tuatara.defaults::docx-reading-setup)
      (is equal "N" (tuatara.defaults::docx-read-default-style)))))

(define-test (office-view workbook-times-and-months-shown)
  ;; a time early in the day is saved with a power of ten; a format of months alone shows a date
  (flet ((shown (value kind) (tuatara.defaults::sheet-date-text value kind nil)))
    (is string= "01:15:00" (shown "5.2083333333333336E-2" :time))
    (is string= "00:00:01" (shown "1.1574074074074073E-5" :time))
    (is string= "00:00:00" (shown "1E-999" :time))
    (is string= "12:00:00" (shown "0.5" :time))
    (is string= "1.5E+2" (shown "1.5E+2" :date))
    (is string= "2023-03-15" (shown "45000" (tuatara.defaults::sheet-format-kind "mmmm")))
    (is eq :time (tuatara.defaults::sheet-format-kind "mm:ss"))
    (is eq nil (tuatara.defaults::sheet-format-kind "0.00\"m\""))))

(define-test (office-view macros-typed-by-their-ending)
  ;; a part told to be macros by the type of its ending alone is among them; one with a type of its own is not
  (let ((note (tuatara.defaults::docx-read-note
               "test.docx" :octets (tuatara.defaults::zip-octets
                                    (list '("[Content_Types].xml" . "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"bin\" ContentType=\"application/vnd.ms-office.vbaProject\"/><Override PartName=\"/word/b.bin\" ContentType=\"application/x\"/></Types>")
                                          '("word/a.bin" . "x") '("word/b.bin" . "x")
                                          (docx-test-body "<w:p/>"))))))
    (note-holds note "word/a.bin")
    (false (search "word/b.bin" note))))

(define-test (office-view sheet-comments-take-their-room-once)
  ;; the words of a comment on a cell are taken from the room left for the note once
  (let ((tuatara.defaults::*office-reading* (tuatara.defaults::make-docx-reading)))
    (setf (tuatara.defaults::office-reading-room tuatara.defaults::*office-reading*) 1000)
    (let ((words (tuatara.defaults::office-line (make-string 600 :initial-element #\a)))
          (cells (tuatara.defaults::make-sheet-cells 10)))
      (tuatara.defaults::sheet-add-comment cells "A1" words)
      (is = 400 (tuatara.defaults::office-reading-room tuatara.defaults::*office-reading*)))))

(define-test (office-view office-lists-held-to-a-length)
  ;; the names of embedded files are listed as other lists are: at most *office-most-listed*, the rest counted
  (let ((tuatara.defaults::*office-most-listed* 3))
    (note-holds (apply #'docx-test-note (docx-test-body (docx-test-paragraph "x"))
                       (loop for i from 1 to 5 collect (cons (format nil "word/embeddings/o~d.bin" i) "x")))
                "- Embedded files :: word/embeddings/o1.bin, word/embeddings/o2.bin, word/embeddings/o3.bin, and 2 more")))

(define-test (docx-view page-without-size)
  ;; a section that gives no page size says ? for it, not NIL
  (let ((note (docx-test-note (docx-test-body "<w:sectPr><w:pgMar w:top='1440'/></w:sectPr>"))))
    (note-holds note "| 1 | ? × ? cm |")
    (false (search "NIL" note))))

(define-test (office-view heading-words-stay-words)
  ;; a heading read from a document never becomes a task, a commented or archived heading, or one tagged
  ;; to be left out of an export
  (let* ((note (docx-test-note
                (docx-test-body (concatenate 'string
                                             (docx-test-paragraph "COMMENT Findings :noexport:" "<w:outlineLvl w:val='0'/>")
                                             (docx-test-paragraph "TODO [#A] Pay the invoice :ARCHIVE:" "<w:outlineLvl w:val='0'/>")))))
         (headlines '()))
    (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse (subseq note (search "* The text" note)))
                                     (lambda (node)
                                       (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::headline)
                                         (push node headlines))))
    (is = 3 (length headlines))
    (dolist (node headlines)
      (false (tuatara.defaults::org-property node :commentedp))
      (false (tuatara.defaults::org-property node :tags))
      (false (tuatara.defaults::org-property node :todo-keyword))
      (false (tuatara.defaults::org-property node :priority))
      (false (tuatara.defaults::org-property node :archivedp)))))

(defun xlsx-test-note (workbook-inside &rest parts)
  "The note read from an Excel workbook whose xl/workbook.xml holds
WORKBOOK-INSIDE, with PARTS."
  (tuatara.defaults::xlsx-read-note
   "test.xlsx"
   :octets (apply #'ooxml-test-octets "xl/workbook.xml"
                  (cons "xl/workbook.xml"
                        (format nil "<workbook xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main' xmlns:ns5='http://schemas.openxmlformats.org/officeDocument/2006/relationships'>~a</workbook>"
                                workbook-inside))
                  parts)))

(define-test (office-view workbook-holdings-read)
  ;; a workbook's comments, its defined names (Auto_Open among the macros run on events, hidden ones marked)
  ;; and its DDE links are in the note; its sheet is found by a relation id under any prefix
  (let* ((main "xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'")
         (note (xlsx-test-note
                "<sheets><sheet name='Data' sheetId='1' ns5:id='rId1'/></sheets><definedNames><definedName name='_xlnm.Auto_Open' hidden='1'>Data!A1</definedName><definedName name='secret' hidden='1'>\"the hidden words\"</definedName></definedNames>"
                (cons "xl/_rels/workbook.xml.rels"
                      (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/><Relationship Id='rId2' Type='~:*~a/externalLink' Target='externalLinks/externalLink1.xml'/></Relationships>"
                              *ooxml-test-relations* *ooxml-test-types*))
                (cons "xl/worksheets/sheet1.xml"
                      (format nil "<worksheet ~a><sheetData><row r='1'><c r='A1'><v>1</v></c></row></sheetData></worksheet>" main))
                (cons "xl/worksheets/_rels/sheet1.xml.rels"
                      (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/comments' Target='../comments1.xml'/></Relationships>"
                              *ooxml-test-relations* *ooxml-test-types*))
                (cons "xl/comments1.xml"
                      (format nil "<comments ~a><authors><author>Ann</author></authors><commentList><comment ref='B7' authorId='0'><text><r><t>Changed after the audit.</t></r></text></comment></commentList></comments>" main))
                (cons "xl/externalLinks/externalLink1.xml"
                      (format nil "<externalLink ~a><ddeLink ddeService='cmd' ddeTopic='/c calc.exe'/></externalLink>" main)))))
    (note-holds note
                "* Sheet 1: Data" "| 1 | 1 |"
                "- B7 :: by Ann: Changed after the audit."
                "- Defined names :: _xlnm.Auto_Open = Data!A1 (hidden), secret = \"the hidden words\" (hidden)"
                "- Macros run on events :: _xlnm.Auto_Open (never run)"
                "- Data connections :: DDE cmd /c calc.exe (none made)")))

(define-test (office-view workbook-day-zero)
  ;; Excel's day 0 in a date format is shown as Excel shows it
  (is equal "1900-01-00" (tuatara.defaults::sheet-date-text "0" :date nil))
  (is equal "1900-01-01" (tuatara.defaults::sheet-date-text "1" :date nil))
  (is equal "1904-01-01" (tuatara.defaults::sheet-date-text "0" :date t)))

(define-test (office-view presentation-holdings-read)
  ;; a slide's reviewers' comments, old and new, and the words of its chart and its diagram are in the note
  (let* ((p "xmlns:p='http://schemas.openxmlformats.org/presentationml/2006/main' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'")
         (frame (lambda (uri inside)
                  (format nil "<p:graphicFrame><a:graphic><a:graphicData uri='~a'>~a</a:graphicData></a:graphic></p:graphicFrame>"
                          uri inside)))
         (note (tuatara.defaults::pptx-read-note
                "test.pptx"
                :octets (ooxml-test-octets
                         "ppt/presentation.xml"
                         (cons "ppt/presentation.xml"
                               (format nil "<p:presentation ~a><p:sldIdLst><p:sldId id='256' r:id='rId1'/></p:sldIdLst></p:presentation>" p))
                         (cons "ppt/_rels/presentation.xml.rels"
                               (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/slide' Target='slides/slide1.xml'/><Relationship Id='rId2' Type='~:*~a/commentAuthors' Target='commentAuthors.xml'/><Relationship Id='rId3' Type='http://schemas.microsoft.com/office/2018/10/relationships/authors' Target='authors.xml'/></Relationships>"
                                       *ooxml-test-relations* *ooxml-test-types*))
                         (cons "ppt/commentAuthors.xml"
                               (format nil "<p:cmAuthorLst ~a><p:cmAuthor id='0' name='Ann'/></p:cmAuthorLst>" p))
                         (cons "ppt/authors.xml"
                               "<p188:authorLst xmlns:p188='http://schemas.microsoft.com/office/powerpoint/2018/8/main'><p188:author id='{A1}' name='Bo'/></p188:authorLst>")
                         (cons "ppt/slides/slide1.xml"
                               (format nil "<p:sld ~a><p:cSld><p:spTree>~a~a</p:spTree></p:cSld></p:sld>" p
                                       (funcall frame "http://schemas.openxmlformats.org/drawingml/2006/chart"
                                                "<c:chart xmlns:c='http://schemas.openxmlformats.org/drawingml/2006/chart' r:id='rId5'/>")
                                       (funcall frame "http://schemas.openxmlformats.org/drawingml/2006/diagram"
                                                "<dgm:relIds xmlns:dgm='http://schemas.openxmlformats.org/drawingml/2006/diagram' r:dm='rId6'/>")))
                         (cons "ppt/slides/_rels/slide1.xml.rels"
                               (format nil "<Relationships ~a><Relationship Id='rId5' Type='~a/chart' Target='../charts/chart1.xml'/><Relationship Id='rId6' Type='~:*~a/diagramData' Target='../diagrams/data1.xml'/><Relationship Id='rId7' Type='~:*~a/comments' Target='../comments/comment1.xml'/><Relationship Id='rId8' Type='http://schemas.microsoft.com/office/2018/10/relationships/comments' Target='../comments/modernComment1.xml'/></Relationships>"
                                       *ooxml-test-relations* *ooxml-test-types*))
                         (cons "ppt/charts/chart1.xml"
                               "<c:chartSpace xmlns:c='http://schemas.openxmlformats.org/drawingml/2006/chart' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main'><c:chart><c:title><c:tx><c:rich><a:p><a:r><a:t>Losses by year</a:t></a:r></a:p></c:rich></c:tx></c:title><c:ser><c:tx><c:strRef><c:strCache><c:pt idx='0'><c:v>Kept off the books</c:v></c:pt></c:strCache></c:strRef></c:tx></c:ser></c:chart></c:chartSpace>")
                         (cons "ppt/diagrams/data1.xml"
                               "<dgm:dataModel xmlns:dgm='http://schemas.openxmlformats.org/drawingml/2006/diagram' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main'><dgm:ptLst><dgm:pt><dgm:t><a:p><a:r><a:t>Step one</a:t></a:r></a:p></dgm:t></dgm:pt></dgm:ptLst></dgm:dataModel>")
                         (cons "ppt/comments/comment1.xml"
                               (format nil "<p:cmLst ~a><p:cm authorId='0' dt='2026-01-02T03:04:05'><p:text>Take this slide out.</p:text></p:cm></p:cmLst>" p))
                         (cons "ppt/comments/modernComment1.xml"
                               "<p188:cmLst xmlns:p188='http://schemas.microsoft.com/office/powerpoint/2018/8/main' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main'><p188:cm id='{C1}' authorId='{A1}' created='2026-02-03T04:05:06'><p188:txBody><a:p><a:r><a:t>Agreed.</a:t></a:r></a:p></p188:txBody></p188:cm></p188:cmLst>")))))
    (note-holds note
                (format nil "- [chart]~%  - Losses by year~%  - Kept off the books~%")
                (format nil "- [diagram]~%  - Step one~%")
                (format nil "** Comments~%- By Ann, 2026-01-02T03:04:05 :: Take this slide out.~%- By Bo, 2026-02-03T04:05:06 :: Agreed.~%"))))

(defparameter *odf-holdings-namespaces*
  "xmlns:office='urn:oasis:names:tc:opendocument:xmlns:office:1.0' xmlns:text='urn:oasis:names:tc:opendocument:xmlns:text:1.0' xmlns:draw='urn:oasis:names:tc:opendocument:xmlns:drawing:1.0' xmlns:xlink='http://www.w3.org/1999/xlink' xmlns:presentation='urn:oasis:names:tc:opendocument:xmlns:presentation:1.0' xmlns:dc='http://purl.org/dc/elements/1.1/'"
  "The namespaces of the OpenDocument files of these tests.")

(defun odf-holdings-note (kind body &rest parts)
  "The note read from an OpenDocument file whose body is BODY within office:KIND, with PARTS."
  (tuatara.defaults::odf-read-note
   "test.odt"
   :octets (tuatara.defaults::zip-octets
            (list* (cons "mimetype" "application/vnd.oasis.opendocument.text")
                   (cons "content.xml"
                         (format nil "<office:document-content ~a><office:body><office:~a>~a</office:~:*~:*~a></office:body></office:document-content>"
                                 *odf-holdings-namespaces* kind body))
                   parts))))

(define-test (office-view odf-holdings-read)
  ;; an OpenDocument file's OLE object and the stray files it carries are listed, its hidden section and the
  ;; other words of its conditional text marked, its DDE connection listed
  (let ((note (odf-holdings-note
               "text"
               "<text:p>See <draw:frame draw:name='Object1'><draw:object-ole xlink:href='./Object 1'/></draw:frame> here.</text:p><text:dde-connection-decls><text:dde-connection-decl office:name='c1' office:dde-application='cmd' office:dde-topic='/c calc.exe' office:dde-item='x'/></text:dde-connection-decls><text:section text:name='S1' text:display='none'><text:p>Section nobody sees.</text:p></text:section><text:p>Shown <text:conditional-text text:condition='ooow:1==1' text:string-value-if-true='yes' text:string-value-if-false='the other words'>yes</text:conditional-text></text:p><draw:frame><draw:image xlink:href='Pictures/a.png'/></draw:frame>"
               (cons "Object 1" "MZ") (cons "payload.exe" "MZ") (cons "Pictures/a.png" "x"))))
    (note-holds note
                "- Embedded files :: Object 1, payload.exe (not opened)"
                "See [an embedded object: ./Object 1] here."
                (format nil "[hidden section S1:]~%~%Section nobody sees.~%~%[end of hidden section S1]")
                "Shown yes [conditional text, when ooow:1==1: yes; else: the other words]"
                "- Data connections :: cmd /c calc.exe x (none made)")))

(define-test (office-view odf-slide-comments-read)
  ;; a reviewer's comment on an OpenDocument slide is in the note
  (note-holds (odf-holdings-note
               "presentation"
               "<draw:page draw:name='p1'><office:annotation><dc:creator>Ann</dc:creator><dc:date>2026-01-02</dc:date><text:p>Not this figure.</text:p></office:annotation></draw:page>")
              (format nil "** Comments~%- By Ann, 2026-01-02 :: Not this figure.~%")))

(define-test (office-view odf-long-durations-refused)
  ;; a time spent of very many digits is none, read at once
  (is eql 90 (tuatara.defaults::odf-minutes "PT1H30M"))
  (false (tuatara.defaults::odf-minutes (format nil "P~aD" (make-string 100000 :initial-element #\9)))))

(define-test (template-import template-design-read-with-any-line-ends)
  ;; a design file saved with CRLF line ends gives its bullets, numbers and table style as with LF
  (let ((design (tuatara.defaults::template-design
                 (list (cons "tuatara.txt" (tuatara.text:string-octets
                                            (format nil "table style: Grid~c~%bullets: 3~c~%numbers: 4~c~%"
                                                    #\Return #\Return #\Return)))))))
    (is equal "Grid" (getf design :table-style))
    (is equal "3" (getf design :bullets))
    (is equal "4" (getf design :numbers))))

(define-test (template-import template-cell-margin-over-lines)
  ;; a table style's cell margin is found when its XML is written one element a line
  (let ((tuatara.defaults::*office-document* (tuatara.defaults::make-docx))
        (tuatara.defaults::*office-base-size* tuatara.defaults::*office-base-size*)
        (tuatara.defaults::*office-character-ratio* tuatara.defaults::*office-character-ratio*))
    (tuatara.defaults::docx-template-start
     (list (cons "tuatara.txt" (tuatara.text:string-octets (format nil "table style: Grid~%")))
           (cons "word/styles.xml"
                 (tuatara.text:string-octets
                  (format nil "<w:styles><w:style w:type=\"table\" w:styleId=\"Grid\"><w:tblPr><w:tblCellMar>~%  <w:left w:w=\"57\"/>~%</w:tblCellMar></w:tblPr></w:style></w:styles>")))))
    (is eql 57 (getf (tuatara.defaults::docx-design tuatara.defaults::*office-document*) :cell-margin))))

(define-test (template-import template-headers-in-any-case)
  ;; a header named with capitals is among the template's text, where its places are, as it is filled
  (let ((parts (list (cons "word/document.xml" (tuatara.text:string-octets "<w:document><w:t>{{{body}}}</w:t></w:document>"))
                     (cons "word/Header1.xml" (tuatara.text:string-octets "<w:hdr><w:t>{{{logo:path}}}</w:t></w:hdr>")))))
    (true (member "logo" (tuatara.defaults::template-places (tuatara.defaults::docx-template-text parts)) :test #'string=))
    (is equal '("word/Header1.xml") (tuatara.defaults::docx-template-header-names parts))))

(define-test (template-import template-long-place-filled)
  ;; a place of more than 100 characters that the template lists is filled as well
  (let* ((place (format nil "{{{created_on_the_day_the_report_was_signed:date=~a}}}"
                        (make-string 60 :initial-element #\d)))
         (seen '()))
    (true (> (length place) 100))
    (is equal '("created_on_the_day_the_report_was_signed") (tuatara.defaults::template-places place))
    (tuatara.defaults::map-template-text place (lambda (text) (declare (ignore text)))
                                         (lambda (found) (push (getf found :name) seen))
                                         (constantly nil))
    (is equal '("created_on_the_day_the_report_was_signed") seen)))

(define-test (template-import template-parts-turned-into-text-once)
  ;; a template's part is turned into text the first time it is asked for, and that text given after
  (let ((parts (list (cons "word/styles.xml" (tuatara.text:string-octets "<w:styles/>")))))
    (is eq (tuatara.defaults::template-part-text parts "word/styles.xml")
        (tuatara.defaults::template-part-text parts "word/styles.xml"))
    (is equal "<w:styles/>" (tuatara.defaults::template-part-text parts "word/styles.xml"))
    (false (tuatara.defaults::template-part-text parts "word/none.xml"))))

(define-test (template-import imported-fields-never-org-keywords)
  ;; a field of an imported document named as a keyword that changes what a note does gets _field after
  ;; its name; the title, author and date it means to fill keep theirs
  (is equal "options_field" (tuatara.defaults::template-field-key "Options"))
  (is equal "export_file_name_field" (tuatara.defaults::template-field-key "Export file name"))
  (is equal "setupfile_field" (tuatara.defaults::template-field-key "Setupfile"))
  (is equal "latex_class_field" (tuatara.defaults::template-field-key "LaTeX class"))
  (is equal "begin_src_field" (tuatara.defaults::template-field-key "Begin src"))
  (is equal "title" (tuatara.defaults::template-field-key "Title"))
  (is equal "author" (tuatara.defaults::template-field-key "Author"))
  (is equal "surveyor_name" (tuatara.defaults::template-field-key "[Enter surveyor name]"))
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (tuatara.defaults::template-places-in "{{{setupfile}}} {{{case}}}")
    (is equal '("case") (mapcar #'first (tuatara.defaults::template-import-fields tuatara.defaults::*template-import*)))))

(define-test (office-view workbook-drawings-read)
  ;; the words of a text box drawn over a sheet are in the note
  (let ((main "xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'"))
    (note-holds
     (xlsx-test-note
      "<sheets><sheet name='Data' sheetId='1' ns5:id='rId1'/></sheets>"
      (cons "xl/_rels/workbook.xml.rels"
            (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/></Relationships>"
                    *ooxml-test-relations* *ooxml-test-types*))
      (cons "xl/worksheets/sheet1.xml"
            (format nil "<worksheet ~a><sheetData><row r='1'><c r='A1'><v>1</v></c></row></sheetData></worksheet>" main))
      (cons "xl/worksheets/_rels/sheet1.xml.rels"
            (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/drawing' Target='../drawings/drawing1.xml'/></Relationships>"
                    *ooxml-test-relations* *ooxml-test-types*))
      (cons "xl/drawings/drawing1.xml"
            "<xdr:wsDr xmlns:xdr='http://schemas.openxmlformats.org/drawingml/2006/spreadsheetDrawing' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main'><xdr:twoCellAnchor><xdr:sp><xdr:txBody><a:p><a:r><a:t>Words over the cells</a:t></a:r></a:p></xdr:txBody></xdr:sp></xdr:twoCellAnchor></xdr:wsDr>"))
     (format nil "Drawn over it:~%- Words over the cells~%"))))

(defun check-grows-linearly (what function small large)
  "Check that FUNCTION takes time growing with the size it is called with:
called with LARGE, eight times SMALL, it takes less than 24 times what it
takes called with SMALL (a time growing with the square would take 64 times).
WHAT names what the sizes count, for the report."
  (let ((small-seconds (max 1/1000 (least-seconds (lambda () (funcall function small)))))
        (large-seconds (max 1/1000 (least-seconds (lambda () (funcall function large))))))
    (true (< (/ large-seconds small-seconds) 24)
          "~,3fs for ~:d ~a, ~,3fs for ~:d" small-seconds small what large-seconds large)))

(defun xlsx-test-commented-note (authors comments)
  "The note read from an Excel workbook of one sheet, its cell A1 1234, whose
comments' part names AUTHORS and holds COMMENTS, both XML text."
  (let ((main "xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'"))
    (xlsx-test-note
     "<sheets><sheet name='Data' sheetId='1' ns5:id='rId1'/></sheets>"
     (cons "xl/_rels/workbook.xml.rels"
           (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/></Relationships>"
                   *ooxml-test-relations* *ooxml-test-types*))
     (cons "xl/worksheets/sheet1.xml"
           (format nil "<worksheet ~a><sheetData><row r='1'><c r='A1'><v>1234</v></c></row></sheetData></worksheet>" main))
     (cons "xl/worksheets/_rels/sheet1.xml.rels"
           (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/comments' Target='../comments1.xml'/></Relationships>"
                   *ooxml-test-relations* *ooxml-test-types*))
     (cons "xl/comments1.xml"
           (format nil "<comments ~a><authors>~a</authors><commentList>~a</commentList></comments>" main authors comments)))))

(define-test (office-view workbook-comment-authors-of-any-number)
  ;; a comment whose author is numbered below 0, past the authors or with many digits is shown with no author,
  ;; the workbook read as ever; many authors and comments are matched in time growing with their number
  (dolist (id (list "-1" "1" (make-string 50000 :initial-element #\7)))
    (let ((note (xlsx-test-commented-note "<author>Ann</author>"
                                          (format nil "<comment ref='B7' authorId='~a'><text><t>Checked.</t></text></comment>"
                                                  id))))
      (note-holds note "| 1 | 1234 |" "- B7 :: Checked.")))
  (note-holds (xlsx-test-commented-note "<author>Ann</author><author>Bo</author>"
                                        "<comment ref='B7' authorId='1'><text><t>Checked.</t></text></comment>")
              "- B7 :: by Bo: Checked.")
  (check-grows-linearly "authors and comments"
                        (lambda (count)
                          (xlsx-test-commented-note
                           (apply #'concatenate 'string (make-list count :initial-element "<author>A</author>"))
                           (with-output-to-string (s)
                             (dotimes (i count)
                               (format s "<comment ref='B~d' authorId='~d'><text><t>c</t></text></comment>"
                                       (1+ i) (- count i 1))))))
                        2000 16000))

(defun xlsx-test-cells-note (cells defined-names)
  "The note read from an Excel workbook of one sheet of CELLS numbers down its
column A, defining DEFINED-NAMES, XML text."
  (let ((main "xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'"))
    (xlsx-test-note
     (format nil "<sheets><sheet name='Data' sheetId='1' ns5:id='rId1'/></sheets>~a" defined-names)
     (cons "xl/_rels/workbook.xml.rels"
           (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/worksheet' Target='worksheets/sheet1.xml'/></Relationships>"
                   *ooxml-test-relations* *ooxml-test-types*))
     (cons "xl/worksheets/sheet1.xml"
           (format nil "<worksheet ~a><sheetData>~{<row r='~d'><c r='A~:*~d'><v>12345678</v></c></row>~}</sheetData></worksheet>"
                   main (loop for i from 1 to cells collect i))))))

(define-test (office-view workbook-full-note-keeps-defined-names)
  ;; a workbook whose cells fill the note is read, cut where the note is full, its defined names still listed
  (let* ((note (let ((tuatara.defaults::*office-note-size-limit* 2000))
                 (xlsx-test-cells-note 2000 "<definedNames><definedName name='_xlnm.Print_Area' localSheetId='0'>Data!A1:A9</definedName></definedNames>"))))
    (note-holds note "- Defined names :: _xlnm.Print_Area = Data!A1:A9" "* Sheet 1: Data" "The rest is left out")))

(define-test (office-view first-section-held-to-the-note)
  ;; addresses and names of any length in a file's first section are each cut to a value's length and take
  ;; room in the note, which stays within its limit; the first section is read before the text
  (let* ((long (make-string 30000 :initial-element #\a))
         (note (let ((tuatara.defaults::*office-note-size-limit* 30000))
                 (docx-test-note
                  (docx-test-body (format nil "~{~a~}" (loop repeat 1000 collect (docx-test-paragraph (make-string 40 :initial-element #\w)))))
                  (cons "word/_rels/document.xml.rels"
                        (format nil "<Relationships ~a>~{<Relationship Id='rId~d' Type='~a/hyperlink' Target='http://~a~a/' TargetMode='External'/>~}</Relationships>"
                                *ooxml-test-relations*
                                (loop for i from 1 to 20 append (list i *ooxml-test-types* i long))))))))
    (true (< (length note) 33000) "~:d characters" (length note))
    (note-holds note "- Links outside it :: http://10aaa" "aaa…, http://" "The rest is left out")
    (false (search (subseq long 0 3000) note))))

(defun pptx-test-chart-note (words frames)
  "The note read from a PowerPoint presentation of one slide holding FRAMES
drawings of one chart, whose string cache holds WORDS different words."
  (let ((p "xmlns:p='http://schemas.openxmlformats.org/presentationml/2006/main' xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main' xmlns:c='http://schemas.openxmlformats.org/drawingml/2006/chart' xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships'"))
    (tuatara.defaults::pptx-read-note
     "test.pptx"
     :octets (ooxml-test-octets
              "ppt/presentation.xml"
              (cons "ppt/presentation.xml"
                    (format nil "<p:presentation ~a><p:sldIdLst><p:sldId id='256' r:id='rId1'/></p:sldIdLst></p:presentation>" p))
              (cons "ppt/_rels/presentation.xml.rels"
                    (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/slide' Target='slides/slide1.xml'/></Relationships>"
                            *ooxml-test-relations* *ooxml-test-types*))
              (cons "ppt/slides/slide1.xml"
                    (format nil "<p:sld ~a><p:cSld><p:spTree>~a</p:spTree></p:cSld></p:sld>"
                            p (apply #'concatenate 'string
                                     (make-list frames :initial-element "<p:graphicFrame><a:graphic><a:graphicData uri='http://schemas.openxmlformats.org/drawingml/2006/chart'><c:chart r:id='rId2'/></a:graphicData></a:graphic></p:graphicFrame>"))))
              (cons "ppt/slides/_rels/slide1.xml.rels"
                    (format nil "<Relationships ~a><Relationship Id='rId2' Type='~a/chart' Target='../charts/chart1.xml'/></Relationships>"
                            *ooxml-test-relations* *ooxml-test-types*))
              (cons "ppt/charts/chart1.xml"
                    (with-output-to-string (s)
                      (write-string "<c:chartSpace xmlns:c='http://schemas.openxmlformats.org/drawingml/2006/chart'><c:strCache>" s)
                      (dotimes (i words) (format s "<c:pt><c:v>w~d</c:v></c:pt>" i))
                      (write-string "</c:strCache></c:chartSpace>" s)))))))

(define-test (office-view chart-words-bounded-in-time)
  ;; a chart's string cache of many words is read in time growing with them, at most *office-most-listed* of
  ;; them listed and the rest counted; a chart drawn many times is read once
  (let ((note (pptx-test-chart-note 600 1)))
    (note-holds note (format nil "  - w499~%  - And 100 more (*office-most-listed*)~%"))
    (false (search "w500" note)))
  (check-grows-linearly "words" (lambda (count) (pptx-test-chart-note count 1)) 5000 40000)
  (let ((texts 0))
    (sb-int:encapsulate 'tuatara.text:xml-all-text 'counted
                        (lambda (function &rest arguments) (incf texts) (apply function arguments)))
    (unwind-protect (pptx-test-chart-note 2000 16)
      (sb-int:unencapsulate 'tuatara.text:xml-all-text 'counted))
    (true (< texts 4000) "~:d texts read for 2,000 words drawn 16 times" texts)))

(define-test (docx-view xml-names-by-namespace-in-time)
  ;; many namespaces bound on one element over many elements of a prefix never bound are read in time growing
  ;; with them; a binding ends with its element
  (let ((table (let ((table (make-hash-table :test 'equal))) (setf (gethash "urn:main" table) "w") table)))
    (check-grows-linearly "bindings and elements"
                          (lambda (count)
                            (tuatara.text:xml-standard-names
                             (tuatara.text:xml-parse
                              (with-output-to-string (s)
                                (write-string "<r" s)
                                (dotimes (i count) (format s " xmlns:n~d='urn:n~d'" i i))
                                (write-string ">" s)
                                (dotimes (i (* 10 count)) (write-string "<q:e/>" s))
                                (write-string "</r>" s)))
                             table))
                          1000 8000)
    (let ((root (tuatara.text:xml-root
                 (tuatara.text:xml-standard-names
                  (tuatara.text:xml-parse "<r><a xmlns:m='urn:main'><m:b/></a><m:c/></r>") table))))
      (is equal '("w:b") (mapcar #'tuatara.text:xml-name (tuatara.text:xml-children (first (tuatara.text:xml-children root)))))
      (is equal "m:c" (tuatara.text:xml-name (second (tuatara.text:xml-children root)))))))

(define-test (docx-view many-lists-and-relations-in-time)
  ;; many numbered lists of one item each, and many relations to parts that hold text, are read in time growing
  ;; with their number
  (flet ((numbering (count)
           (format nil "<w:numbering ~a><w:abstractNum w:abstractNumId='0'><w:lvl w:ilvl='0'><w:numFmt w:val='decimal'/></w:lvl></w:abstractNum>~{<w:num w:numId='~d'><w:abstractNumId w:val='0'/></w:num>~}</w:numbering>"
                   *ooxml-test-w* (loop for i from 1 to count collect i))))
    (check-grows-linearly "lists"
                          (lambda (count)
                            (docx-test-note
                             (cons "word/numbering.xml" (numbering count))
                             (docx-test-body
                              (with-output-to-string (s)
                                (dotimes (i count)
                                  (write-string (docx-test-paragraph "x" (format nil "<w:numPr><w:ilvl w:val='0'/><w:numId w:val='~d'/></w:numPr>" (1+ i)))
                                                s))))))
                          2000 16000))
  (check-grows-linearly "relations"
                        (lambda (count)
                          (docx-test-note
                           (docx-test-body (docx-test-paragraph "x"))
                           (cons "word/_rels/document.xml.rels"
                                 (format nil "<Relationships ~a>~{<Relationship Id='rId~d' Type='~a/glossaryDocument' Target='glossary/g~d.xml'/>~}</Relationships>"
                                         *ooxml-test-relations*
                                         (loop for i from 1 to count append (list i *ooxml-test-types* i))))))
                        4000 32000))

(define-test (docx-view hyperlink-address-after-switches)
  ;; a HYPERLINK field's address is found after its switches too, \l, \o and \t taking an argument and \m and
  ;; \n none; one to a place within the document alone is quiet, one of no address is shown as a field
  (flet ((reach (instruction) (multiple-value-list (tuatara.defaults::docx-field-reach instruction))))
    (is equal '(:link "http://x.example/" t) (reach "HYPERLINK \\o \"tip\" \"http://x.example/\""))
    (is equal '(:link "http://y.example/" t) (reach "HYPERLINK \\n \\t \"_blank\" \"http://y.example/\""))
    (is equal '(:link "http://z.example/#part" nil) (reach "HYPERLINK \"http://z.example/\" \\l \"part\""))
    (is equal '(:quiet) (reach "HYPERLINK \\l \"part\""))
    (is equal '(nil) (reach "HYPERLINK \\o \"tip\"")))
  (let ((note (docx-test-note
               (docx-test-body "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText>HYPERLINK \\o \"tip\" \"http://tracker.example/x\"</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>click</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>"))))
    (note-holds note "- Links outside it :: http://tracker.example/x (none followed)")))

(define-test (office-view heading-words-after-blanks-stay-words)
  ;; a heading read from a document whose words begin with a space, or with a keyword of your own of any
  ;; letters, is never a task or a commented heading
  (let ((tuatara.defaults::*org-standard-todo-keywords* '(("TODO" "ÄNDRA" "later") . ("DONE"))))
    (let* ((note (docx-test-note
                  (docx-test-body (concatenate 'string
                                               (docx-test-paragraph " TODO [#A] Pay the invoice" "<w:outlineLvl w:val='0'/>")
                                               (docx-test-paragraph "  COMMENT Findings" "<w:outlineLvl w:val='0'/>")
                                               (docx-test-paragraph "ÄNDRA budget" "<w:outlineLvl w:val='0'/>")
                                               (docx-test-paragraph "later on" "<w:outlineLvl w:val='0'/>")))))
           (headlines '()))
      (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse (subseq note (search "* The text" note)))
                                       (lambda (node)
                                         (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::headline)
                                           (push node headlines))))
      (is = 5 (length headlines))
      (dolist (node headlines)
        (false (tuatara.defaults::org-property node :commentedp))
        (false (tuatara.defaults::org-property node :todo-keyword))
        (false (tuatara.defaults::org-property node :priority))))))

(define-test (docx-view field-instructions-read-one-way)
  ;; a field whose instruction goes on into the next paragraph, and a field deleted in a tracked change, are
  ;; read alike for the text and for the first section's lists
  (let ((note (docx-test-note
               (docx-test-body
                (concatenate 'string
                             "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText>HYPERLINK</w:instrText></w:r></w:p>"
                             "<w:p><w:r><w:instrText> \"http://split.example/\"</w:instrText></w:r><w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>click</w:t></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>"
                             "<w:p><w:del w:author='A'><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:delInstrText>INCLUDETEXT \"http://deleted.example/x\"</w:delInstrText></w:r><w:r><w:fldChar w:fldCharType='end'/></w:r></w:del></w:p>")))))
    (note-holds note "- Links outside it :: http://split.example/ (none followed)"
                "INCLUDETEXT \"http://deleted.example/x\" (none run)"
                "[field: HYPERLINK \"http://split.example/\"]")
    (is = 2 (count-line-matches "\\[field: " note) "~a" note)))

(define-test (office-view odf-files-in-its-directories-listed)
  ;; files an OpenDocument file carries in its own directories are listed unless they are its own: a picture
  ;; its text shows, its thumbnail, its manifest; its dialogues are listed with its macros
  (let ((note (odf-holdings-note
               "text"
               "<text:p>Words</text:p><draw:frame><draw:image xlink:href='Pictures/shown.png'/></draw:frame>"
               (cons "Pictures/shown.png" "x") (cons "Pictures/payload.exe" "MZ") (cons "Thumbnails/thumbnail.png" "x")
               (cons "Thumbnails/run.bat" "x") (cons "META-INF/manifest.xml" "<m/>") (cons "META-INF/extra.bin" "x")
               (cons "Dialogs/Standard/Dialog1.xml" "<d/>"))))
    (note-holds note
                "- Embedded files :: META-INF/extra.bin, Pictures/payload.exe, Thumbnails/run.bat (not opened)"
                "Dialogs/Standard/Dialog1.xml")
    (false (search "shown.png," note))
    (false (search "thumbnail.png" note))))

(define-test (docx-view chunk-of-another-document-marked)
  ;; a chunk of another document Word shows within the text is said to be there, where it stands
  (let ((note (docx-test-note
               (docx-test-body (concatenate 'string (docx-test-paragraph "Before")
                                            "<w:altChunk xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/relationships' r:id='rId9'/>"
                                            (docx-test-paragraph "After")))
               (cons "word/_rels/document.xml.rels"
                     (format nil "<Relationships ~a><Relationship Id='rId9' Type='~a/aFChunk' Target='chunk.html'/></Relationships>"
                             *ooxml-test-relations* *ooxml-test-types*))
               (cons "word/chunk.html" "<html>Hidden words</html>"))))
    (note-holds note (format nil "Before~%~%[a chunk of another document shown here: word/chunk.html, not read]~%~%After"))))

(define-test (template-import imported-fields-never-keywords-of-other-programs)
  ;; a field named as a keyword another Org program acts on gets _field after its name too
  (dolist (name '("Link" "Tags" "Priorities" "Columns" "HTML head" "Startup" "Constants"))
    (true (uiop:string-suffix-p (tuatara.defaults::template-field-key name) "_field")
          "~a: ~a" name (tuatara.defaults::template-field-key name))))

(define-test (docx-view long-numbers-read-as-none)
  ;; a page size, a font size and a list level of sixty digits are no numbers: the note is read all the same, and
  ;; an attribute of hundreds of thousands of digits costs no more to read than a short one
  (let ((nines (make-string 60 :initial-element #\9)))
    (note-holds (docx-test-note
                 (docx-test-body
                  (format nil "~a<w:p><w:pPr><w:numPr><w:ilvl w:val='~a'/><w:numId w:val='1'/></w:numPr></w:pPr>~
                               <w:r><w:rPr><w:sz w:val='~a'/></w:rPr><w:t>Sized</w:t></w:r></w:p>~
                               <w:sectPr><w:pgSz w:w='~a' w:h='~a'/><w:pgMar w:top='~a'/></w:sectPr>"
                          (docx-test-paragraph "Long numbers") nines nines nines nines nines)))
                "Long numbers" "Sized"))
  (let* ((digits (make-string 400000 :initial-element #\7))
         (start (monotonic-seconds)))
    (docx-test-note (docx-test-body (format nil "<w:p><w:r><w:rPr><w:sz w:val='~a'/></w:rPr><w:t>x</w:t></w:r></w:p>~
                                                 <w:sectPr><w:pgSz w:w='~a' w:h='16838'/></w:sectPr>"
                                            digits digits)))
    (true (< (- (monotonic-seconds) start) 1))))

(define-test (docx-view parts-found-by-their-relations)
  ;; comments, footnotes and styles kept under other names than Word's usual ones are read by the main part's
  ;; relations to them, as Word finds them
  (let ((w *ooxml-test-w*))
    (note-holds (docx-test-note
                 (docx-test-body (format nil "~a<w:p><w:r><w:t>Text</w:t></w:r><w:r><w:commentReference w:id='1'/></w:r>~
                                              <w:r><w:footnoteReference w:id='2'/></w:r></w:p>"
                                         (docx-test-paragraph "Findings" "<w:pStyle w:val='Big'/>")))
                 (cons "word/_rels/document.xml.rels"
                       (format nil "<Relationships ~a>~
                                    <Relationship Id='rC' Type='~a/comments' Target='notes/c.xml'/>~
                                    <Relationship Id='rF' Type='~a/footnotes' Target='notes/f.xml'/>~
                                    <Relationship Id='rS' Type='~a/styles' Target='look/s.xml'/></Relationships>"
                               *ooxml-test-relations* *ooxml-test-types* *ooxml-test-types* *ooxml-test-types*))
                 (cons "word/notes/c.xml"
                       (format nil "<w:comments ~a><w:comment w:id='1' w:author='Mallory'><w:p><w:r><w:t>hidden remark~
                                    </w:t></w:r></w:p></w:comment></w:comments>" w))
                 (cons "word/notes/f.xml"
                       (format nil "<w:footnotes ~a><w:footnote w:id='2'><w:p><w:r><w:t>moved note</w:t></w:r></w:p>~
                                    </w:footnote></w:footnotes>" w))
                 (cons "word/look/s.xml"
                       (format nil "<w:styles ~a><w:style w:styleId='Big'><w:name w:val='heading 1'/></w:style>~
                                    </w:styles>" w)))
                "- Comments :: 1" "Comment by Mallory: hidden remark" "moved note" "** Findings")))

(define-test (docx-view terms-from-the-file-end-at-their-own-colons)
  ;; a name the file gives, written in a list item's term, never ends the term itself with a :: of its own
  (let ((note (docx-test-note
               (docx-test-body "<w:p><w:ins w:author='Alice :: Deleted by Bob' w:date='2026-01-02'><w:r><w:t>new</w:t>~
                                </w:r></w:ins></w:p>"))))
    (note-holds note "- Inserted by Alice : Deleted by Bob, 2026-01-02 :: new")
    (false (search "Alice :: Deleted" note) "~a" note)))

(define-test (docx-view comment-author-takes-room-in-the-note)
  ;; a comment's author and date are shortened as every value the file gives is
  (let* ((tuatara-user:*office-value-length-limit* 40)
         (note (docx-test-note
                (docx-test-body "<w:p><w:r><w:t>Text</w:t></w:r><w:r><w:commentReference w:id='1'/></w:r></w:p>")
                (cons "word/comments.xml"
                      (format nil "<w:comments ~a><w:comment w:id='1' w:author='~a'><w:p><w:r><w:t>remark</w:t>~
                                   </w:r></w:p></w:comment></w:comments>"
                              *ooxml-test-w* (make-string 5000 :initial-element #\a))))))
    (note-holds note "Comment by aaaa")
    (false (search (make-string 41 :initial-element #\a) note) "~a" (subseq note 0 (min 3000 (length note))))))

(defun spelled-in-capitals (name count)
  "COUNT ways of writing NAME, a part's name, each with other letters of its file's name in capitals."
  (let ((letters (loop for i from (1+ (or (position #\/ name :from-end t) -1)) below (position #\. name :from-end t)
                       when (alpha-char-p (char name i)) collect i)))
    (loop for n below count
          collect (let ((written (copy-seq name)))
                    (loop for i in letters
                          for bit from 0
                          when (logbitp bit n) do (setf (char written i) (char-upcase (char written i))))
                    written))))

(define-test (docx-view part-under-many-spellings-kept-once)
  ;; a part its relations name in many ways is unpacked, read and kept once, in each kind of office file
  (let* ((names (spelled-in-capitals "header1.xml" 40))
         (octets (apply #'ooxml-test-octets "word/document.xml"
                        `(,(docx-test-body (docx-test-paragraph "Kea"))
                          ("word/_rels/document.xml.rels"
                           . ,(format nil "<Relationships ~a>~{<Relationship ~a/>~}</Relationships>"
                                      *ooxml-test-relations*
                                      (loop for name in names
                                            for n from 0
                                            collect (format nil "Id='r~d' Type='~a/header' Target='~a'" n
                                                            *ooxml-test-types* name))))
                          ("word/_rels/header1.xml.rels"
                           . ,(format nil "<Relationships ~a/>" *ooxml-test-relations*))
                          ("word/header1.xml"
                           . ,(format nil "<w:hdr ~a><w:p><w:r><w:t>Weka</w:t></w:r></w:p></w:hdr>" *ooxml-test-w*)))))
         (reading nil))
    (let ((note (progn (sb-int:encapsulate 'tuatara.defaults::docx-reading-setup 'kept
                                           (lambda (function)
                                             (setf reading tuatara.defaults::*office-reading*)
                                             (funcall function)))
                       (unwind-protect (tuatara.defaults::docx-read-note "/x/a.docx" :octets octets)
                         (sb-int:unencapsulate 'tuatara.defaults::docx-reading-setup 'kept)))))
      (is = 1 (count-line-matches "Weka" note)))
    (is = 1 (loop for name being the hash-keys of (tuatara.defaults::office-reading-parts reading)
                  count (and (stringp name) (string-equal name "word/header1.xml")))))
  (dolist (namespaces (list tuatara.defaults::*ooxml-namespaces* tuatara.defaults::*odf-namespaces*))
    (let* ((tuatara.defaults::*office-reading*
             (tuatara.defaults::office-reading-of
              "/x/a" :namespaces namespaces
                     :octets (tuatara.defaults::zip-octets
                              `(("Pictures/kea.png" . ,*small-png*)
                                ("content.xml" . "<a><b/></a>")
                                ("_rels/content.xml.rels"
                                 . ,(format nil
                                            "<Relationships ~a><Relationship Id='r1' Type='x' Target='CONTENT.xml'/>~
</Relationships>" *ooxml-test-relations*))))))
           (names (spelled-in-capitals "content.xml" 20)))
      (flet ((kept-once (reader)
               (let ((first (funcall reader (first names))))
                 (true first)
                 (true (every (lambda (name) (eq first (funcall reader name))) names)))))
        (kept-once #'tuatara.defaults::office-reading-part)
        (kept-once #'tuatara.defaults::office-reading-text)
        (kept-once #'tuatara.defaults::office-part-relations))
      (is string= "content.xml" (getf (first (tuatara.defaults::office-part-relations "content.xml")) :target))
      (dolist (name (spelled-in-capitals "Pictures/kea.png" 8))
        (true (tuatara.defaults::office-picture-part-p name)))
      (is = 1 (hash-table-count (tuatara.defaults::office-reading-pictures tuatara.defaults::*office-reading*)))
      ;; a part that is not there is none, and nothing is kept of its name
      (false (tuatara.defaults::office-reading-part "other.xml"))
      (false (tuatara.defaults::office-reading-text "other.xml"))
      (is = 1 (hash-table-count (tuatara.defaults::office-reading-texts tuatara.defaults::*office-reading*))))))
