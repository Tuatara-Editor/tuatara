;;;; test/foreign-damage.lisp --- Files made elsewhere, damaged: read as far as they go and said to be, or refused.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Every reader of a file nobody vouches for is given it cut short, with
;;;; octets changed, with counts and places that are not so, with parts that
;;;; name each other and nested as deep as is read. Each time it ends soon with
;;;; what it read, or with words for a person, and leaves nothing behind. More
;;;; rounds: TUATARA_DAMAGE_ROUNDS, a number the usual rounds are multiplied by.

(in-package #:tuatara.tests)

(define-test foreign-damage
  :description "Office, OpenDocument, LaTeX and PDF files, pictures and archives that are damaged or made to
mislead: each reader ends in good time with what it could read, said to be damaged, or with why it cannot, never
with an error of Lisp's own, and leaves no file open and none behind.")

(defun damage-rounds (usual)
  "How many rounds a test of USUAL ones makes: more with TUATARA_DAMAGE_ROUNDS set to a number."
  (* usual (or (parse-integer (or (sb-posix:getenv "TUATARA_DAMAGE_ROUNDS") "") :junk-allowed t) 1)))

(defparameter *words-of-lisp*
  (cl-ppcre:create-scanner
   (format nil "~{~a~^|~}" '("The value\\s" "is not of type" "out of bounds" "bounding ind" "unbound" "undefined"
                             "The function" "#<" "SB-" "TUATARA\\." "COMMON-LISP" "argument count" "division by zero"
                             ":EXTERNAL-FORMAT")))
  "Matches what an error of Lisp's own says, which is nothing to a person.")

(defun reading-trouble (function &key (most-made 600))
  "What is wrong with how FUNCTION, one reading of a damaged file, ends, in
words: an error of Lisp's own, no end within ten seconds, or more than MOST-MADE
MB of memory made; NIL when it ends well. The text it gives, or NIL with an error
for a person, is the second value, the error's words the third."
  (let ((before (bytes-consed)) (text nil) (said nil) (trouble nil))
    (handler-case (sb-ext:with-timeout 10 (setf text (funcall function)))
      (sb-ext:timeout () (setf trouble "no end within ten seconds"))
      ((or error sb-sys:interactive-interrupt storage-condition) (e)
        (setf said (tuatara.runtime:condition-words e))
        (unless (or (typep e '(or tuatara.runtime:refusal tuatara.io:zip-error)) (eq (type-of e) 'simple-error))
          (setf trouble (format nil "~(~a~): ~a" (type-of e) said)))))
    (let ((made (- (bytes-consed) before)))
      (when (> made (* most-made 1024 1024)) (setf trouble (format nil "~:d octets of memory made" made))))
    (loop for words in (list text said)
          while (null trouble)
          do (when (stringp words)
               (let ((at (cl-ppcre:scan *words-of-lisp* words)))
                 (when at (setf trouble (subseq words (max 0 (- at 60)) (min (length words) (+ at 80))))))))
    (values trouble text said)))

(defun changed-octets (octets random)
  "OCTETS with a few of them changed as RANDOM, a random state, has it: one
replaced, a bit turned, a run made all ones or zeros, some taken out or put
in twice."
  (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (loop repeat (1+ (random 3 random))
          do (let* ((n (length octets)) (at (random (max 1 n) random)) (end (min n (+ at 1 (random 8 random)))))
               (when (plusp n)
                 (setf octets
                       (ecase (random 5 random)
                         (0 (let ((new (copy-seq octets))) (setf (aref new at) (random 256 random)) new))
                         (1 (let ((new (copy-seq octets)))
                              (setf (aref new at) (logxor (aref new at) (ash 1 (random 8 random))))
                              new))
                         (2 (fill (copy-seq octets) (if (zerop (random 2 random)) 255 0) :start at :end end))
                         (3 (concatenate '(simple-array (unsigned-byte 8) (*)) (subseq octets 0 at) (subseq octets end)))
                         (4 (concatenate '(simple-array (unsigned-byte 8) (*)) (subseq octets 0 end)
                                         (subseq octets at))))))))
    octets))

(defun check-changed (what read octets rounds seed)
  "Check that READ, a function of octets, ends well (READING-TROUBLE) for each
of ROUNDS damaged forms of OCTETS, the first of them made with the random seed
SEED, the next with the one after: what fails names its seed. WHAT names the file."
  (is equal '()
      (loop for seed from seed repeat rounds
            for damaged = (changed-octets octets (sb-ext:seed-random-state seed))
            for trouble = (reading-trouble (lambda () (funcall read damaged)))
            when trouble collect (list :seed seed trouble))
      "~a" what))

;;; Office and OpenDocument files

(defun damage-samples ()
  "Whole office files, each (NAME READ PARTS): READ the function that reads
one from its octets, PARTS its parts as ZIP-OCTETS takes them."
  (flet ((reader (function name) (lambda (octets) (funcall function name :octets octets)))
         (ways (ways)
           (format nil "~{~a~}" (ways-filled ways))))
    (list (list "Word" (reader #'tuatara.defaults::docx-read-note "a.docx")
                (cons (cons "_rels/.rels"
                            (format nil "<Relationships ~a><Relationship Id='rId1' Type='~a/officeDocument' Target='word/document.xml'/></Relationships>"
                                    *ooxml-test-relations* *ooxml-test-types*))
                      (docx-words-parts (first *docx-word-places*) (ways *docx-word-ways*))))
          (list "Word, with styles" (reader #'tuatara.defaults::docx-read-note "a.docx") (docx-report-parts))
          (list "Excel" (reader #'tuatara.defaults::xlsx-read-note "a.xlsx") *xlsx-test-parts*)
          (list "PowerPoint" (reader #'tuatara.defaults::pptx-read-note "a.pptx") *pptx-test-parts*)
          (list "OpenDocument text" (reader #'tuatara.defaults::odf-read-note "a.odt")
                (odf-test-parts "text" (ways *odt-word-ways*)))
          (list "OpenDocument spreadsheet" (reader #'tuatara.defaults::odf-read-note "a.ods")
                (odf-test-parts "spreadsheet"
                                (format nil "<table:table table:name='A'><table:table-row>~a</table:table-row></table:table>"
                                        (ways *ods-word-ways*))))
          (list "OpenDocument presentation" (reader #'tuatara.defaults::odf-read-note "a.odp")
                (odf-test-parts "presentation" (format nil "<draw:page>~a</draw:page>" (ways *odp-word-ways*)))))))

(defun zip-with-part (parts part new)
  "The octets of a zip archive of PARTS, the one named PART holding NEW instead."
  (tuatara.io:zip-octets (loop for (name . held) in parts collect (cons name (if (string= name part) new held)))))

(defun note-words (note)
  "The words of NOTE, a list, each once."
  (remove-duplicates (cl-ppcre:all-matches-as-strings "\\w{3,}" note) :test #'string=))

(define-test (foreign-damage office-files-cut-short)
  ;; the file itself, cut anywhere: its list of parts is at its end, so it is refused
  (loop for (name read parts) in (damage-samples)
        for octets = (tuatara.io:zip-octets parts)
        do (is equal '()
               (loop with n = (length octets)
                     for i from 0 below (damage-rounds 40)
                     for end = (floor (* i n) (damage-rounds 40))
                     for (trouble text) = (multiple-value-list
                                           (reading-trouble (lambda () (funcall read (subseq octets 0 end)))))
                     when (or trouble text) collect (list end trouble))
               "~a" name)))

(define-test (foreign-damage office-parts-cut-short)
  ;; one part of it cut short, the archive whole: refused, or every word still there, or said to be damaged
  (loop for (name read parts) in (damage-samples)
        for whole = (note-words (funcall read (tuatara.io:zip-octets parts)))
        do (is equal '()
               (loop for (part . text) in parts
                     for steps = (damage-rounds 12)
                     when (cl-ppcre:scan "\\.(?:xml|rels)$" part)
                       append (loop for i from 0 below steps
                                    for end = (floor (* i (length text)) steps)
                                    for damaged = (zip-with-part parts part (subseq text 0 end))
                                    for (trouble note) = (multiple-value-list
                                                          (reading-trouble (lambda () (funcall read damaged))))
                                    for lost = (and note (not (search "* Damaged" note))
                                                    (set-difference whole (note-words note) :test #'string=))
                                    when (or trouble lost)
                                      collect (list part end trouble (subseq lost 0 (min 5 (length lost))))))
               "~a" name)))

(define-test (foreign-damage office-files-with-octets-changed)
  ;; the archive's own octets, and those of a part of it with its check right
  (loop for (name read parts) in (damage-samples)
        for seed from 4100 by 100
        do (check-changed name read (tuatara.io:zip-octets parts) (damage-rounds 30) seed)
           (is equal '()
               (loop for (part . text) in parts
                     for n from (* 1000 seed)
                     append (loop for seed from n by 100 repeat (damage-rounds 6)
                                  for damaged = (zip-with-part
                                                 parts part
                                                 (changed-octets (tuatara.text:string-octets text)
                                                                 (sb-ext:seed-random-state seed)))
                                  for trouble = (reading-trouble (lambda () (funcall read damaged)))
                                  when trouble collect (list part :seed seed trouble)))
               "~a" name)))

(defun put-le (octets at count value)
  "OCTETS, a copy, with VALUE written at AT in COUNT octets, the lowest first."
  (let ((new (copy-seq octets)))
    (dotimes (i count new) (setf (aref new (+ at i)) (ldb (byte 8 (* 8 i)) value)))))

(define-test (foreign-damage zip-records-that-are-not-so)
  ;; what an archive says of its entries, wrong in each field: refused with words for a person
  (let* ((octets (tuatara.io:zip-octets (list (cons "a.xml" "<a>one</a>") (cons "b.xml" "<b>two</b>")
                                              (cons "c.xml" "<c>three</c>"))))
         (end (- (length octets) 22))
         (directory (octets-integer-at octets (+ end 16)))
         (entry (search (tuatara.text:string-octets "b.xml") octets :start2 directory)) ; the second one's name
         (record (- entry 46)))
    (flet ((read-all (octets)
             (loop for entry in (tuatara.io:zip-entries octets)
                   collect (getf entry :name)
                   do (tuatara.io:zip-entry-octets octets entry))))
      (is equal '("a.xml" "b.xml" "c.xml") (read-all octets))
      (loop for (what at count value) in (list (list "more entries than there are" (+ end 10) 2 9)
                                               (list "fewer entries than there are" (+ end 10) 2 2)
                                               (list "no entries" (+ end 10) 2 0)
                                               (list "a directory past the end" (+ end 16) 4 #x7FFFFFFF)
                                               (list "a directory at the end" (+ end 16) 4 end)
                                               (list "a size too large" (+ record 24) 4 #x7FFFFFFF)
                                               (list "a size a little too large" (+ record 24) 4 11)
                                               (list "a packed size too large" (+ record 20) 4 #x7FFFFFFF)
                                               (list "a way of packing not known" (+ record 10) 2 99)
                                               (list "said to be deflated" (+ record 10) 2 8)
                                               (list "a place past the end" (+ record 42) 4 #x7FFFFFFF)
                                               (list "a place that is no entry's" (+ record 42) 4 3)
                                               (list "a name past the end" (+ record 28) 2 #xFFFF)
                                               (list "another check" (+ record 16) 4 1)
                                               (list "locked" (+ record 8) 2 1))
            do (multiple-value-bind (trouble names said)
                   (reading-trouble (lambda () (read-all (put-le octets at count value))))
                 (false trouble "~a: ~a" what trouble)
                 (false names "~a: read as ~s" what names)
                 (true said "~a" what)))
      ;; two entries of one place are the same octets under two names: the check of the second is not theirs
      (true (nth-value 2 (reading-trouble (lambda () (read-all (put-le octets (+ record 42) 4 0)))))))))

(defun octets-integer-at (octets at)
  "The whole number written in four octets of OCTETS at AT, the lowest first."
  (loop for i below 4 sum (ash (aref octets (+ at i)) (* 8 i))))

(define-test (foreign-damage parts-that-name-each-other)
  ;; a part shown in itself, styles made of each other, notes within themselves: each read once, and to an end
  (flet ((ends (what function)
           (multiple-value-bind (trouble note said) (reading-trouble function)
             (false trouble "~a: ~a" what trouble)
             (true (or said (< (length note) 100000)) "~a" what)
             (or note ""))))
    (let ((self "<w:p><w:r><w:t>kea</w:t><w:footnoteReference w:id='1'/><w:endnoteReference w:id='1'/><w:commentReference w:id='1'/></w:r></w:p>"))
      (dolist (place *docx-word-places*)
        (true (search "kea" (ends (first place) (lambda () (docx-words-note place self)))))))
    (ends "a header that is the document"
          (lambda ()
            (docx-words-note (first *docx-word-places*) "<w:p/><w:sectPr><w:headerReference r:id='rIdSelf'/></w:sectPr>"
                             :relations (format nil "<Relationship Id='rIdSelf' Type='~a/header' Target='document.xml'/>"
                                                *ooxml-test-types*))))
    (ends "styles of each other"
          (lambda ()
            (docx-words-note
             (first *docx-word-places*) "<w:p><w:pPr><w:pStyle w:val='A'/></w:pPr><w:r><w:rPr><w:rStyle w:val='A'/></w:rPr><w:t>kea</w:t></w:r></w:p>"
             :parts (list (cons "word/styles.xml"
                                (format nil "<w:styles ~a>~{<w:style w:styleId='~a'><w:name w:val='~:*~a'/><w:basedOn w:val='~a'/><w:link w:val='~:*~a'/></w:style>~}</w:styles>"
                                        *docx-words-namespaces* '("A" "B" "B" "A")))))))
    (ends "styles of a spreadsheet of each other"
          (lambda ()
            (odf-test-note "text" "<text:p text:style-name='A'><text:span text:style-name='A'>kea</text:span></text:p>"
                           :automatic (format nil "~{<style:style style:name='~a' style:family='~a' style:parent-style-name='~a'/>~}"
                                              '("A" "text" "B" "B" "text" "A" "A" "paragraph" "A")))))
    (dolist (target '("workbook.xml" "worksheets/sheet1.xml" "../_rels/.rels" "worksheets" "" "%2e%2e/x" "//" "../../../../etc/passwd"))
      (ends (list "a sheet, its strings and its styles at" target)
            (lambda ()
              (xlsx-test-note "<sheets><sheet name='a' sheetId='1' ns5:id='rId1'/><sheet name='b' sheetId='2' ns5:id='rId1'/></sheets>"
                              (cons "xl/_rels/workbook.xml.rels"
                                    (format nil "<Relationships ~a>~:{<Relationship Id='rId~a' Type='~a/~a' Target='~a'/>~}</Relationships>"
                                            *ooxml-test-relations*
                                            (loop for type in '("worksheet" "sharedStrings" "styles" "person" "externalLink")
                                                  for id from 1 collect (list id *ooxml-test-types* type target))))
                              (cons "xl/worksheets/sheet1.xml"
                                    "<worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData/></worksheet>")))))))

(define-test (foreign-damage nested-as-deep-as-is-read)
  ;; what may stand in itself, a hundred elements deep, as deep as is read, and deeper: read, or refused in words
  (loop for (what read before inside after)
          in (list (list "controls" :docx "<w:sdt><w:sdtContent>" "<w:p><w:r><w:t>kea</w:t></w:r></w:p>" "</w:sdtContent></w:sdt>")
                   (list "tables" :docx "<w:tbl><w:tr><w:tc>" "<w:p><w:r><w:t>kea</w:t></w:r></w:p>" "</w:tc></w:tr></w:tbl>")
                   (list "choices" :docx "<mc:AlternateContent><mc:Choice>" "<w:p><w:r><w:t>kea</w:t></w:r></w:p>" "</mc:Choice></mc:AlternateContent>")
                   (list "text boxes" :docx "<w:p><w:r><w:pict><w:txbxContent>" "<w:p><w:r><w:t>kea</w:t></w:r></w:p>" "</w:txbxContent></w:pict></w:r></w:p>")
                   (list "changes" :docx "<w:ins>" "<w:p><w:r><w:t>kea</w:t></w:r></w:p>" "</w:ins>")
                   (list "fractions" :docx "<m:oMath><m:f><m:num>" "<m:r><m:t>kea</m:t></m:r>" "</m:num></m:f></m:oMath>")
                   (list "sections" :odt "<text:section text:name='s' text:display='none'>" "<text:p>kea</text:p>" "</text:section>")
                   (list "lists" :odt "<text:list><text:list-item>" "<text:p>kea</text:p>" "</text:list-item></text:list>")
                   (list "tables of a text" :odt "<table:table><table:table-row><table:table-cell>" "<text:p>kea</text:p>" "</table:table-cell></table:table-row></table:table>")
                   (list "groups" :odt "<draw:g>" "<draw:rect><text:p>kea</text:p></draw:rect>" "</draw:g>")
                   (list "footnotes" :odt "<text:p><text:note><text:note-body>" "<text:p>kea</text:p>" "</text:note-body></text:note></text:p>")
                   (list "groups of a slide" :pptx "<p:grpSp>" "<p:sp><p:txBody><a:p><a:r><a:t>kea</a:t></a:r></a:p></p:txBody></p:sp>" "</p:grpSp>"))
        for levels = (count #\< before)
        do (loop for deep in (list 100 (- tuatara.text::*xml-deepest* 12) 100000)
                 do (let ((xml (with-output-to-string (s)
                                 (loop repeat (floor deep levels) do (write-string before s))
                                 (write-string inside s)
                                 (loop repeat (floor deep levels) do (write-string after s)))))
                      (multiple-value-bind (trouble note said)
                          (reading-trouble (lambda ()
                                             (ecase read
                                               (:docx (docx-words-note (first *docx-word-places*) xml))
                                               (:odt (odf-test-note "text" xml))
                                               (:pptx (pptx-words-note (list xml))))))
                        (false trouble "~a, ~d deep: ~a" what deep trouble)
                        (true (or said (search "kea" note)) "~a, ~d deep" what deep))))))

;;; Pictures, sounds and PDFs

(define-test (foreign-damage told-files-with-octets-changed)
  ;; what a picture, a sound or a PDF says of itself, some of it changed: read, or said not to be, in words
  (loop for (name octets) in (append (whole-samples)
                                     (list (list "PDF of two saves" (two-saves-pdf)))
                                     (loop for file in (directory (asdf:system-relative-pathname
                                                                   :tuatara "test/pdf-reader/*.pdf"))
                                           collect (list (pathname-name file) (alexandria:read-file-into-byte-vector file))))
        for seed from 7000 by 100
        do (check-changed name #'said-of octets (damage-rounds 25) seed)))

;;; LaTeX documents

(define-test (foreign-damage latex-documents-damaged)
  ;; cut short or changed: a template and its note, or neither and why; nothing else written, no file left open
  (with-test-directory (dir)
    (let ((octets (tuatara.text:string-octets *survey-latex*)) (rounds (damage-rounds 40))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      (is equal '()
          (loop for i from 0 below (* 2 rounds)
                for here = (ensure-directories-exist (merge-pathnames (format nil "~d/" i) dir))
                for source = (write-test-octets-file
                              (merge-pathnames "a.tex" here)
                              (if (< i rounds)
                                  (subseq octets 0 (floor (* i (length octets)) rounds))
                                  (changed-octets octets (sb-ext:seed-random-state (+ 8000 i)))))
                for (trouble made said) = (multiple-value-list
                                           (reading-trouble
                                            (lambda ()
                                              (tuatara.defaults::latex-import
                                               (namestring source) "a" :tex (namestring (merge-pathnames "t/a.tex" here))
                                                                       :note (namestring (merge-pathnames "n/a.org" here)))
                                              (alexandria:read-file-into-string (merge-pathnames "n/a.org" here)))))
                for files = (length (remove-if-not #'pathname-name (directory (merge-pathnames "**/*.*" here))))
                when (or trouble (if made (< files 3) (or (null said) (/= files 1))))
                  collect (list i trouble files said)))
      (is equal '() (open-files-under dir)))))

(defun open-files-under (directory)
  "The names under DIRECTORY that this process has open."
  (loop for name in (directory-names "/proc/self/fd/")
        for leads = (ignore-errors (sb-posix:readlink (concatenate 'string "/proc/self/fd/" name)))
        when (and leads (search (tuatara.io:native directory) leads)) collect leads))

;;; What is read from a file on the drive

(define-test (foreign-damage files-read-leave-nothing-behind)
  ;; whole or not, each reader closes the file it read and leaves no other: nothing beside it, nothing in the
  ;; directory of temporary files
  (with-test-directory (dir)
    ;; the program that reads one shut in, made for the first of a run of tests alone, is not timed
    (metadata-of (namestring (write-test-octets-file (merge-pathnames "a.bin" dir)
                                                     (tuatara.io:zip-octets *xlsx-test-parts*))))
    (with-environment-variable ("TMPDIR" (namestring (ensure-directories-exist (merge-pathnames "tmp/" dir))))
      (loop for (name nil parts) in (damage-samples)
            for octets = (tuatara.io:zip-octets parts)
            do (loop for (kind some) in (list (list "whole" octets) (list "cut" (subseq octets 0 (floor (length octets) 2))))
                     do (let ((path (namestring (write-test-octets-file (merge-pathnames "a.bin" dir) some))))
                          (false (reading-trouble (lambda ()
                                                    (funcall (cond ((search "Word" name) #'tuatara.defaults::docx-read-note)
                                                                   ((search "Excel" name) #'tuatara.defaults::xlsx-read-note)
                                                                   ((search "PowerPoint" name) #'tuatara.defaults::pptx-read-note)
                                                                   (t #'tuatara.defaults::odf-read-note))
                                                             path)))
                                 "~a, ~a" name kind)
                          (false (reading-trouble (lambda () (metadata-of path))) "~a, ~a" name kind))))
      (is equal '() (open-files-under dir))
      (is equal '("a.bin" "tmp") (sort (directory-names dir) #'string<))
      (is equal '() (directory-names (merge-pathnames "tmp/" dir))))))

;;; Archives

(define-test (foreign-damage archives-cut-short-or-changed)
  ;; never unpacked as if whole with less than it holds; what unpacking wrote in is taken away
  (with-operations-tree (dir)
    (alexandria:write-string-into-file (format nil "~{~a ~}" (loop for i below 4000 collect (* i i i)))
                                       (here dir "sub/c.txt") :if-exists :supersede)
    (loop for (name format . more) in '(("a.zip" "zip") ("a.7z" "7zip") ("a.tar" "pax") ("a.tar.gz" "pax" "-z")
                                        ("a.cpio" "newc"))
          do (apply #'bsdtar-make (here dir name) format (append more (list "-C" (namestring dir) "a.txt" "b.txt" "sub"))))
    (flet ((held (out)
             (loop for name in '("a.txt" "b.txt" "sub/c.txt")
                   collect (let ((path (here out name)))
                             (and (probe-file path) (alexandria:read-file-into-byte-vector path))))))
      (let ((whole (held dir)) (round 0))
        (dolist (name '("a.zip" "a.7z" "a.tar" "a.tar.gz" "a.cpio"))
          (let ((octets (alexandria:read-file-into-byte-vector (here dir name))))
            (flet ((try (what octets)
                     (let ((archive (write-test-octets-file (here dir (format nil "damaged-~a" name)) octets))
                           (out (here dir (format nil "out-~d/" (incf round)))))
                       (multiple-value-bind (trouble done said)
                           (reading-trouble (lambda ()
                                              (tuatara.defaults::extract-archive (namestring archive) (namestring out))
                                              "done"))
                         (false trouble "~a ~a: ~a" name what trouble)
                         ;; done, and nothing said: all of it is there, as it was
                         (when done (is equalp whole (held out) "~a ~a" name what))
                         (true (or done said) "~a ~a" name what)
                         (false (and (probe-file out)
                                     (find-if #'tuatara.defaults::unpacking-name-p (directory-names out)))
                                "~a ~a" name what)))))
              (try "whole" octets)
              (loop for part in '(1/10 1/2 9/10)
                    do (try part (subseq octets 0 (floor (* part (length octets))))))
              (loop repeat (damage-rounds 2)
                    do (let ((new (copy-seq octets)) (at (floor (length octets) 3)))
                         ;; within what sub/c.txt holds
                         (setf (aref new (+ at round)) (logxor #x5A (aref new (+ at round))))
                         (unless (member name '("a.tar" "a.cpio") :test #'string=) ; no check of what a file holds
                           (try (list "changed at" (+ at round)) new)))))))))))
