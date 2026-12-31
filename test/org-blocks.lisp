;;;; test/org-blocks.lisp --- Org's dynamic blocks, tables of contents and formatted blocks.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test (org toc-as-toc-org)
  ;; each file of test/org/toc/, Org's and Markdown's, given its table of contents as Emacs's toc-org gives it
  ;; (tools/toc-oracle.el)
  (true (directory (merge-pathnames "test/org/toc/*.org" (asdf:system-source-directory :tuatara))))
  (true (directory (merge-pathnames "test/org/toc/*.md" (asdf:system-source-directory :tuatara))))
  (dolist (path (append (directory (merge-pathnames "test/org/toc/*.org" (asdf:system-source-directory :tuatara)))
                        (directory (merge-pathnames "test/org/toc/*.md" (asdf:system-source-directory :tuatara)))))
    (let* ((markdown (string-equal (pathname-type path) "md"))
           (text (alexandria:read-file-into-string path :external-format :utf-8))
           (expected (alexandria:read-file-into-string (make-pathname :type "expected" :defaults path)
                                                       :external-format :utf-8))
           (made (multiple-value-bind (start end replacement) (tuatara.defaults::toc-change text :markdown markdown)
                   (if (integerp start) (concatenate 'string (subseq text 0 start) replacement (subseq text end)) text))))
      (is string= expected made "~a" (file-namestring path))
      ;; and made again, it stays as it is
      (is eq (if (string= expected text) (tuatara.defaults::toc-change text :markdown markdown) :same)
          (let ((again (tuatara.defaults::toc-change made :markdown markdown))) (if (integerp again) :changed again))
          "~a again" (file-namestring path)))))

(define-test (org toc-many-headlines-of-one-title-in-time)
  ;; four thousand headlines called Notes, and one whose own title is a numbered anchor: one try each
  (let* ((text (format nil "* Contents :TOC:~%* Notes 2~%~{* ~a~%~}" (make-list 4000 :initial-element "Notes")))
         (replacement nil)
         (seconds (least-seconds (lambda () (setf replacement (nth-value 2 (tuatara.defaults::toc-change text)))))))
    (true (< seconds 1/2) "~,2f s" seconds)
    (true (search "[[#notes-2][Notes 2]]" replacement))
    (true (search "[[#notes-1][Notes]]" replacement))
    (true (search "[[#notes-3][Notes]]" replacement))
    (false (search "[[#notes-2][Notes]]" replacement))
    (true (search "[[#notes-4000][Notes]]" replacement))))

(define-test (org toc-looked-for-on-headline-lines)
  ;; :toc in prose does not have the note read and its headlines gone through on saving; a tagged headline does
  (let ((prose (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "toc-prose")
                                           :text (format nil "Words about :toc tags.~%* Only a headline~%")))
        (tagged (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "toc-tagged")
                                            :text (format nil "* Contents :TOC:~%* One~%"))))
    (unwind-protect
         (progn
           (multiple-value-bind (made calls) (counting-calls (tuatara.defaults::org-text-now)
                                               (tuatara.defaults::toc-update prose :quiet t))
             (false made)
             (is = 0 calls))
           (true (let ((tuatara.defaults::*current-buffer* tagged)) (tuatara.defaults::toc-update tagged :quiet t)))
           (true (search "[[#one][One]]" (tuatara.buffer:buffer-string tagged))))
      (tuatara.buffer:kill-buffer prose)
      (tuatara.buffer:kill-buffer tagged))))

(define-test (org dblock-params-read-past-an-empty-list)
  ;; an empty list is a value like any other: what follows it is read too
  (is equal '(:scope nil :maxlevel 3 :block "today")
      (tuatara.defaults::dblock-read-params ":scope () :maxlevel 3 :block today")))

(define-test (org clocktable-match-made-once)
  ;; a clock table's :match is made into its predicate once for the table and all its steps
  (let ((tuatara.defaults::*clocktable-parses* (make-hash-table :test 'equal)))
    (multiple-value-bind (predicate calls)
        (counting-calls (tuatara.defaults::org-match-predicate)
          (tuatara.defaults::clocktable-match-predicate "+work")
          (tuatara.defaults::clocktable-match-predicate "+work"))
      (true predicate)
      (is = 1 calls))))

(define-test (org toc-leaves-out-standard-keywords)
  ;; WAIT and CANCELLED, standard keywords, are left out of a table of contents as TODO and DONE are
  (let ((replacement (nth-value 2 (tuatara.defaults::toc-change (format nil "* Contents :TOC:~%* WAIT Call~%* CANCELLED Fence~%")))))
    (true (search "Call" replacement) "~s" replacement)
    (true (search "Fence" replacement) "~s" replacement)
    (false (search "WAIT" replacement) "~s" replacement)
    (false (search "CANCELLED" replacement) "~s" replacement)))

(define-test (org toc-of-headlines-too-deep-looks-at-few)
  ;; headlines deeper than the table goes cost no work of their own, and the table is as if they were not there
  (flet ((note (deep)
           (with-output-to-string (s)
             (format s "* Contents :TOC:~%")
             (dolist (head '("Kea" "Moa :noexport_1:" "COMMENT Tui" "Weka"))
               (format s "* ~a~%** Same~%" head)
               (dotimes (i deep) (format s "*** Same [[a][~d]] :tag:~%" i))))))
    (flet ((lines (text) (mapcar #'first (tuatara.defaults::toc-entries text)))
           (work (text) (nth-value 1 (counting-calls (tuatara.defaults::org-links-as-labels)
                                       (tuatara.defaults::toc-entries text)))))
      (is equal (lines (note 0)) (lines (note 50)))
      (is = 5 (length (lines (note 0))) "~s" (lines (note 0)))
      (is = (work (note 0)) (work (note 50))))))

(define-modal-test (org toc-not-made-is-said-with-the-save)
  ;; why a save made no table is said beside the words of the save, which take its place
  ;; (a save that took long says between them how long)
  (with-test-directory (dir)
    (let ((path (namestring (put-file (merge-pathnames "style.org" dir) (format nil "* C :TOC_2_plain:~%* Kea~%")))))
      (let ((f (run-keys "j A ! ESC C-x C-s" :file path :width 160 :height 12)))
        (true (message-says f "Wrote" "style.org" "; The table of contents is not made: no style \"plain\"")))
      (forget-file-buffers))))

(define-test (org line-ends-looked-up-only-where-they-differ)
  ;; what is put in place of lines that end with newlines alone is put in as it is, however many lines there are; in a
  ;; file with carriage returns each line keeps its end
  (loop for (old crlf wanted calls) in (list (list "a~%b~%" nil "b~%c~%" 0)
                                             (list "a^~%b^~%" t "b^~%c^~%" 1)
                                             (list "a~%b^c~%" nil "b^c~%" 1))
        do (flet ((text (control) (substitute #\Return #\^ (format nil control))))
             (let ((buffer (org-internals-buffer (text old))))
               (when crlf (setf (tuatara.buffer:buffer-line-ending buffer) :crlf))
               (multiple-value-bind (kept looked)
                   (counting-calls (tuatara.defaults::org-line-ends-matched)
                     (tuatara.defaults::org-line-ends-kept buffer 0 (tuatara.buffer:buffer-size buffer)
                                                           (text "b~%c~%")))
                 (is string= (text wanted) kept "~s" old)
                 (is = calls looked "~s" old))
               (tuatara.buffer:kill-buffer buffer)))))

(define-modal-test (org toc-in-markdown)
  ;; saving a Markdown file makes its table again; its links lead to their headings, RET and C-c C-o
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "readme.md" dir))))
      (alexandria:write-string-into-file (format nil "# Readme~%## Contents <!-- :TOC: -->~%## Install~%Text.~%## Use~%Words.~%") path)
      ;; changed, then saved: an unchanged buffer is not saved, as in Emacs
      (progn (run-keys "A ! C-g C-x C-s" :file path :width 80 :height 12)
        (is string= (format nil "# Readme!~%## Contents <!-- :TOC: -->~%- [Readme!](#readme)~%  - [Install](#install)~%  - [Use](#use)~%~%## Install~%Text.~%## Use~%Words.~%")
            (alexandria:read-file-into-string path))
        (forget-file-buffers))
      ;; RET in NORMAL state on [Use](#use), C-c C-o on [Install](#install)
      (let ((editor (nth-value 1 (run-keys "j j j j l l l l l RET" :file path :width 80 :height 12))))
        (is = (search "## Use" (session-text editor)) (session-point editor)))
      (forget-file-buffers)
      (let ((editor (nth-value 1 (run-keys "j j j l l l l l C-c C-o" :file path :width 80 :height 12))))
        (is = (search "## Install" (session-text editor)) (session-point editor)))
      (forget-file-buffers)
      ;; off: saved as it is
      (let ((tuatara-user:*markdown-toc-on-save* nil))
        (alexandria:write-string-into-file (format nil "# A~%## C :TOC:~%## B~%") path :if-exists :supersede)
        (run-keys "A ! C-g C-x C-s" :file path :width 80 :height 12)
        (forget-file-buffers)
        (is string= (format nil "# A!~%## C :TOC:~%## B~%") (alexandria:read-file-into-string path)))))
  ;; a link's place on its line, label and target
  (is equal '("Use" "#use") (multiple-value-list (tuatara.defaults::markdown-link-at "- [Use](#use) x" 4)))
  (false (tuatara.defaults::markdown-link-at "- [Use](#use) x" 14))
  (is equal '("pic" "a.png") (multiple-value-list (tuatara.defaults::markdown-link-at "![pic](a.png \"title\")" 2))))

(define-modal-test (org toc-kept-and-followed)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "toc.org" dir)))
      (flet ((in-file (keys)
               (let ((b (tuatara.buffer:find-buffer "toc.org")))
                 (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))
               (nth-value 1 (run-keys (format nil "C-x C-f C-a C-k ~a RET ~a" (rimu-typed (namestring file)) keys)
                                      :width 120 :height 20)))
             (point-line (editor)
               (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                 (tuatara.buffer:buffer-string b
                                               :start (tuatara.buffer:buffer-line-start b
                                                                                        (tuatara.buffer:buffer-point b))
                                                 :end (tuatara.buffer:buffer-line-end b (tuatara.buffer:buffer-point b))))))
        ;; saving makes the table again, under the headline tagged :TOC:
        (alexandria:write-string-into-file (format nil "* Contents :TOC:~%~%* Same~%* Same~%** Child~%* Other [1/2]~%") file)
        (in-file "g e O * SPC N e w ESC C-x C-s")
        (is string= (format nil "* Contents :TOC:~%- [[#same][Same]]~%- [[#same-1][Same]]~%  - [[#child][Child]]~%- [[#other-12][Other]]~%- [[#new][New]]~%~%* Same~%* Same~%** Child~%* Other [1/2]~%* New~%")
            (alexandria:read-file-into-string file))
        ;; its links lead to their headlines, the second of two of a title to the second
        (is string= "* Same" (point-line (in-file "j j l l l RET")))
        (is = 8 (let ((editor (in-file "j j l l l RET")))
                  (tuatara.buffer:buffer-line-number (tuatara.display:window-buffer (tuatara.command:editor-window editor))
                                                     (session-point editor))))
        (is string= "* Other [1/2]" (point-line (in-file "j j j j l l l RET")))
        ;; the titles style, :TOC_2_org:, leads by the title as the table lists it
        (alexandria:write-string-into-file (format nil "* Contents :TOC_2_org:~%~%* Other [1/2]~%") file
                                           :if-exists :supersede)
        (in-file "g e O * SPC N e w ESC C-x C-s")
        (true (search "- [[Other][Other]]" (alexandria:read-file-into-string file)))
        (is string= "* Other [1/2]" (point-line (in-file "j l l l RET")))
        ;; lines ending with CR LF: the table's too
        (alexandria:write-string-into-file (format nil "* Contents :TOC:~c~%~c~%* A~c~%" #\Return #\Return #\Return) file :if-exists :supersede)
        (in-file "g e O * SPC B ESC C-x C-s")
        (is string= (format nil "* Contents :TOC:~c~%- [[#a][A]]~c~%- [[#b][B]]~c~%~c~%* A~c~%* B~c~%"
                            #\Return #\Return #\Return #\Return #\Return #\Return)
            (alexandria:read-file-into-string file))
        ;; with *org-toc-on-save* nil, saving leaves it; M-x org-update-toc makes it
        (alexandria:write-string-into-file (format nil "* Contents :TOC:~%~%* A~%") file :if-exists :supersede)
        (let ((tuatara-user:*org-toc-on-save* nil))
          (in-file "g e O * SPC B ESC C-x C-s")
          (false (search "[[#a]" (alexandria:read-file-into-string file)))
          (in-file "M-x o r g - u p d a t e - t o c RET C-x C-s")
          (true (search "- [[#a][A]]" (alexandria:read-file-into-string file))))
        (let ((b (tuatara.buffer:find-buffer "toc.org")))
          (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))))))

(defun dblock-masked (text)
  "TEXT with the time its clock tables were made at left out, in any language."
  (cl-ppcre:regex-replace-all "(?m)^(#\\+CAPTION: [^[\\n]*)\\[[^]]*\\]" text "\\1[...]"))

(define-test (org dblocks-as-org)
  ;; each file of test/org/dblock/ with its clock tables made as Org makes them (tools/dblock-oracle.el):
  ;; read in that directory, the agenda the files of multi/ there
  (let* ((dir (merge-pathnames "test/org/dblock/" (asdf:system-source-directory :tuatara)))
         (tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
         (tuatara-user:*no-file-directory* (tuatara.io:native dir))
         (tuatara-user:*org-agenda-files* (list (concatenate 'string (tuatara.io:native dir) "multi/"))))
    (true (directory (merge-pathnames "test/org/dblock/*.org" (asdf:system-source-directory :tuatara))))
    (dolist (path (directory (merge-pathnames "test/org/dblock/*.org" (asdf:system-source-directory :tuatara))))
      (let* ((text (alexandria:read-file-into-string path :external-format :utf-8))
             (expected (alexandria:read-file-into-string (make-pathname :type "expected" :defaults path)
                                                         :external-format :utf-8)))
        (is string=
            (dblock-masked expected)
            (dblock-masked (org-text-after "M-x o r g - u p d a t e - a l l - d b l o c k s RET" text))
            "~a" (file-namestring path))))))

(define-modal-test (org dblocks-step-needs-times)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (text (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%#+BEGIN: clocktable :step day~%old~%#+END:~%")))
    ;; a step with neither a block nor both times leaves the block as it was, and says so
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 4 j C-c C-x C-u"
                                              :text text
                                              :width 100
                                              :height 12)
      (is string= text (session-text editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "needs a :block")))
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 4 j C-c C-x C-u"
                                              :text (cl-ppcre:regex-replace ":step day" text
                                                                            ":step fortnight :block today")
                                              :width 100
                                              :height 12)
      (is string= (cl-ppcre:regex-replace ":step day" text ":step fortnight :block today") (session-text editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "not one Org knows")))
    ;; (2 . ?t) and \\n read as Emacs reads them
    (is equal (list :sort (cons 2 #\t) :header (format nil "x~%y"))
        (tuatara.defaults::dblock-read-params ":sort (2 . ?t) :header \"x\\ny\""))))

(define-modal-test (org blocks-read-nothing-they-should-not)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026)))
    ;; a glob matched in a pass: a pattern that would take for ever as a regular expression ends at once
    (true (tuatara.defaults::glob-match "*.org" "notes.org"))
    (false (tuatara.defaults::glob-match "*.org" "notes.txt"))
    (true (tuatara.defaults::glob-match "a?c*" "abcdef"))
    (false (tuatara.defaults::glob-match "a?c" "abcd"))
    (true (tuatara.defaults::glob-match "**x" "aaaax"))
    (true (tuatara.defaults::glob-match "" ""))
    (let ((start (thread-cpu-time)))
      (false (tuatara.defaults::glob-match (format nil "~30@{*~}a" nil) (make-string 2000 :initial-element #\b)))
      (true (< (- (thread-cpu-time) start) internal-time-units-per-second)))
    ;; a block's :scope names only agenda files or files beside its own: another is left out, and said
    (let ((text (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%#+BEGIN: clocktable :scope (\"/dev/zero\" \"/etc/hostname\")~%#+END:~%")))
      (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 4 j C-c C-c"
                                                :text text
                                                :width 120
                                                :height 12)
        (true (search "*Total time*" (session-text editor)))
        (false (search "*File time*" (session-text editor)))
        (true (tuatara.frontend.fake:fake-frame-showing f "/etc/hostname out"))))
    ;; a pattern in a block's :match that could take for ever is not run, and no headline is counted in its place
    (let ((text (format nil "* A :work:~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%#+BEGIN: clocktable :match \"{(a*)*b}\"~%#+END:~%")))
      (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 4 j C-c C-c"
                                                :text text
                                                :width 120
                                                :height 12)
        (is string= text (session-text editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "is not run"))))
    ;; steps that would go on for ever stop, and say so; a block Org does not know leaves the block as it is
    (let ((text (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%#+BEGIN: clocktable :step day :tstart \"<1900-01-01 Mon>\" :tend \"<2030-01-01 Tue>\"~%#+END:~%")))
      (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 4 j C-c C-c"
                                                :text text
                                                :width 120
                                                :height 12)
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "stops at 1000 steps"))))
    (let ((text (format nil "* A~%#+BEGIN: clocktable :block thiswek~%old~%#+END:~%")))
      (is string= text (org-text-after "C-u 1 j C-c C-c" text)))
    (let ((text (format nil "* A~%#+BEGIN: clocktable :step week :wstart 7 :block thismonth~%old~%#+END:~%")))
      (true (search "Weekly report" (org-text-after "C-u 1 j C-c C-c" text))))
    ;; numbers and keywords of a size no file gives
    (is equal
        (list :maxlevel "123456789012345678901234567890")
        (tuatara.defaults::dblock-read-params ":maxlevel 123456789012345678901234567890"))))

(define-modal-test (org blocks-run-patterns-that-end)
  ;; a pattern in a block's :match that cannot take for ever selects as a typed one does
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (text (format nil "* A :work:~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%* B :home:~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 10:00]--[2026-10-02 Fri 12:00] =>  2:00~%:END:~%#+BEGIN: clocktable :match \"{^wo}\"~%#+END:~%")))
    (let ((after (org-text-after "C-u 8 j C-c C-c" text)))
      (true (search "| A " after) "~a" after)
      (false (search "| B " after) "~a" after))))

(define-modal-test (org refused-pattern-leaves-its-block)
  ;; a match or a pattern that is refused is not one that is absent: the block stays as it was, and with all blocks
  ;; made again the last thing said is why
  (let ((clocked (format nil "* A :work:~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%"))
        (good (format nil "#+BEGIN: clocktable :match \"work\"~%#+END:~%")))
    (loop for (params why)
            in `((,(format nil "clocktable :match \"{~a}\"" (make-string 2100 :initial-element #\b))
                  "is not run: not run from a file: it is longer than 2,000 characters")
                 ("clocktable :match \"{(a*)*b}\"" "a repeat of a part that itself repeats")
                 ("clocktable :match \"work and home\"" "The match cannot be read from")
                 ("clocktable :match (\"work\")" "its :match is not read: write it as a string")
                 ("clocktable :step day :block 2026-10 :match \"{(}\"" "The match's {(} is not run")
                 ("formatted-links :regexp \"(a+)+b\"" "a repeat of a part that itself repeats"))
          for block = (format nil "#+BEGIN: ~a~%old~%#+END:~%" params)
          do (is string= (concatenate 'string clocked block)
                 (org-text-after "C-u 4 j C-c C-c" (concatenate 'string clocked block)) "~a" params)
             (true (search why (last-message)) "~a: ~a" params (last-message))
             (let ((after (org-text-after "M-x o r g - u p d a t e - a l l - d b l o c k s RET"
                                          (concatenate 'string clocked block good))))
               (true (search block after) "~a" after)
               (true (search "| A " after) "~a" after)
               (true (uiop:string-prefix-p "Made 1 of 2 dynamic blocks again. The " (last-message)) "~a" (last-message))
               (true (search why (last-message)) "~a: ~a" params (last-message))))
    ;; of several left, the first is told and the others counted
    (let ((bad (format nil "#+BEGIN: clocktable :match \"{(a*)*b}\"~%#+END:~%")))
      (org-text-after "M-x o r g - u p d a t e - a l l - d b l o c k s RET"
                      (concatenate 'string clocked bad good bad))
      (true (uiop:string-prefix-p "Made 1 of 3 dynamic blocks again. The dynamic block clocktable: " (last-message))
            "~a" (last-message))
      (true (uiop:string-suffix-p (last-message) " (and 1 more, in *Messages*)") "~a" (last-message)))))

(define-test (org block-parameters-nested-without-end)
  ;; brackets nested past any use read as nothing, never as deep as the stack goes
  (is eq :read
      (handler-case (progn (tuatara.defaults::dblock-read-params (make-string 200000 :initial-element #\())
                           :read)
        (storage-condition () :stack))))

(define-test (org toc-tags-read-in-a-pass)
  (is equal '("TOC" "x") (tuatara.defaults::toc-line-tags "* Contents :TOC:x:"))
  (is equal '("toc_3_org") (tuatara.defaults::toc-line-tags "* Contents <-- :toc_3_org: -->"))
  (is equal '("toc") (tuatara.defaults::toc-line-tags "* Contents x:toc:"))
  (false (tuatara.defaults::toc-line-tags "* Contents :toc"))
  (is string= "TOC_3_org" (tuatara.defaults::toc-tag-of "* C :a:TOC_3_org:b:"))
  (false (tuatara.defaults::toc-tag-of "* C :tocx:"))
  (is string= "* Head" (tuatara.defaults::toc-without-tags "* Head  :a:b:  "))
  (is string= "* Head" (tuatara.defaults::toc-without-tags "* Head:a:"))
  (is string= "* Head :a" (tuatara.defaults::toc-without-tags "* Head :a"))
  (is string= "* Head" (tuatara.defaults::toc-without-tags "* Head ::"))
  ;; a line of a million colons is looked at once
  (let ((start (thread-cpu-time)))
    (tuatara.defaults::toc-without-tags (concatenate 'string "* " (make-string 1000000 :initial-element #\:) "x"))
    (true (< (- (thread-cpu-time) start) internal-time-units-per-second))))

(define-test (org toc-depth-from-options)
  ;; a plain :toc: tag goes as deep as #+options: toc:N says; a number in the tag wins over it,
  ;; and with no number on the options line the setting's depth stands
  (let ((tuatara.defaults::*org-toc-max-depth* 2))
    (flet ((titles (head)
             (mapcar (lambda (entry) (string-trim " -" (first entry)))
                     (tuatara.defaults::toc-entries
                      (format nil "~a~%* TOC :toc:~%* lvl 1~%** lvl 2~%*** lvl 3~%" head)))))
      (is equal '("[[#lvl-1][lvl 1]]" "[[#lvl-2][lvl 2]]" "[[#lvl-3][lvl 3]]") (titles "#+options: toc:4 tags:nil"))
      (is = 3 (length (titles (format nil "#+OPTIONS: toc:1 tags:nil~%#+options: toc:3"))))
      (is = 2 (length (titles "#+options: toc:t tags:nil")))
      (is = 2 (length (titles "#+options: tags:nil")))
      (is = 1 (length (tuatara.defaults::toc-entries
                       (format nil "#+options: toc:4~%* TOC :TOC_1:~%* lvl 1~%** lvl 2~%")))))))

;; the keywords of the file's own lines are looked up as words, in upper or lower case, whatever characters they hold
(define-test (org toc-without-todo-words)
  (flet ((titles (first &rest headlines)
           ;; each entry a link to the headline, its title the label
           (mapcar (lambda (entry) (subseq (first entry) (+ 2 (search "][" (first entry))) (search "]]" (first entry))))
                   (tuatara.defaults::toc-entries (format nil "~a~%* TOC :TOC:~%~{* ~a~%~}" first headlines)))))
    (is equal '("one" "two" "WAITING three" "TODO" "TODOS x")
        (titles "" "TODO one" "done   two" "WAITING three" "TODO" "TODOS x"))
    (is equal '("one" "two" "TODO three")
        (titles "#+TODO: A.B(a) | C++(c@/!)" "A.B one" "c++ two" "TODO three"))
    (is equal '("AxB one") (titles "#+TODO: A.B | C" "AxB one"))))

(define-test (org subtasks-reopened-by-whole-words)
  ;; a sub-task is opened again when its first word is one of the done keywords, all of it and as written
  (multiple-value-bind (lines opened)
      (tuatara.defaults::org-subtasks-reopened
       (list "** D.NE one" "** DxNE two" "** D.NEX three" "**  DONE" "** done four" (format nil "** DONE~cfive" #\Tab) "text DONE")
       '("D.NE" "DONE") "TODO")
    (is = 3 opened)
    (is equal (list "** TODO one" "** DxNE two" "** D.NEX three" "**  TODO" "** done four"
                    (format nil "** TODO~cfive" #\Tab) "text DONE")
        lines)))

(define-test (org clocktable-keeps-a-bar-in-its-cell)
  ;; a bar in a title or a link does not add a column: sorting and formulas act on the column asked for
  (let ((tables (list (list nil 150
                            (list (list 1 "Call A | B" 60 nil nil nil)
                                  (list 1 "[[file:a|b.org::*x][t]]" 90 nil nil nil))))))
    (let ((rows (tuatara.defaults::clocktable-rows-for tables '())))
      (is equal '("Call A | B" "1:00") (nth 4 rows))
      (is equal '("[[file:a|b.org::*x][t]]" "1:30") (nth 5 rows))
      (true (every (lambda (row) (or (eq row :rule) (= 2 (length row)))) rows)))
    (let* ((text (tuatara.defaults::clocktable-text (tuatara.defaults::clocktable-rows-for tables '()) '(:sort (2 . #\T))))
           (first-call (search "Call A | B" text))
           (first-link (search "file:a|b.org" text)))
      (true (and first-call first-link (< first-link first-call)) "~a" text))
    (let ((text (tuatara.defaults::clocktable-text (tuatara.defaults::clocktable-rows-for tables '(:formula "%"))
                                                   '(:formula "%"))))
      (true (search "40.0" text) "~a" text))))

(define-modal-test (org clocktable-archives-and-returns)
  (let* ((directory (tuatara.io:native (merge-pathnames "test/org/dblock/" (asdf:system-source-directory :tuatara))))
         (tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
         (tuatara-user:*no-file-directory* directory)
         (tuatara-user:*org-agenda-files* (list (concatenate 'string directory "multi/")))
         (a (concatenate 'string directory "multi/a.org")))
    ;; an agenda file's archive, found as Org finds it: NAME_archive beside it, or what #+ARCHIVE: names; beside it only
    (is equal
        (list (concatenate 'string directory "multi/a.org_archive"))
        (tuatara.defaults::org-archive-files-of a "* x"))
    (is equal '() (tuatara.defaults::org-archive-files-of a (format nil "#+ARCHIVE: /etc/hostname::~%* x~%")))
    (is equal
        (list (concatenate 'string directory "multi/b.org"))
        (tuatara.defaults::org-archive-files-of a (format nil "#+ARCHIVE: b.org::* Done~%")))
    ;; its time among the agenda's files
    (let ((new (org-text-after "SPC O b" (format nil "#+BEGIN: clocktable :scope agenda-with-archives :maxlevel 1 :fileskip0 t~%#+END:~%"))))
      (true (search "| a.org_archive " new))
      (true (search "Archived task" new))
      (true (search "0:40" new)))
    ;; a formatter of your own, and one that is not there
    (tuatara-user:define-clocktable-formatter "mine" (tables params)
      (format nil
              "~d file~:p, ~d minutes, ~a~%"
              (length tables)
              (reduce #'+ tables :key #'second)
              (getf params :maxlevel)))
    (let ((text (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:30] =>  1:30~%:END:~%#+BEGIN: clocktable :formatter \"mine\" :maxlevel 3~%#+END:~%")))
      (true (search (format nil "~%1 file, 90 minutes, 3~%") (org-text-after "SPC O b" text)))
      (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-u 4 j C-c C-c"
                                                :text (cl-ppcre:regex-replace "mine" text "theirs")
                                                :width 100
                                                :height 12)
        (true (search "*Total time*" (session-text editor)))
        (true (tuatara.frontend.fake:fake-frame-showing f "No clock table formatter is named theirs")))))
  ;; the carriage returns found in the text itself, as the stripped text has them, a chunk's edge between a return and
  ;; its newline too
  (dolist (text (list (format nil "a~C~%b~C~%" #\Return #\Return)
                      (format nil "é中~C~%x~Cy~%~C" #\Return #\Return #\Return)
                      (format nil "~C~%~C~%" #\Return #\Return) "plain" (format nil "end~C" #\Return)
                      (concatenate 'string
                                   (make-string 1048575 :initial-element #\a)
                                   (string #\Return)
                                   (string #\Newline) "b")
                      (concatenate 'string
                                   (make-string 1048574 :initial-element #\é)
                                   (string #\Return)
                                   (string #\Return)
                                   (string #\Newline))))
    (is equalp (nth-value 1 (tuatara.defaults::org-strip-returns text))
        (tuatara.defaults::org-returns-in-rope (tuatara.text:string->rope text)))))

(define-modal-test (org dblocks-kept)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (text (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%#+BEGIN: clocktable :block today~%#+END:~%")))
    ;; C-c C-c on its #+BEGIN: line, C-c C-x C-u anywhere in it, SPC O b for all
    (dolist (keys '("C-u 4 j C-c C-c" "C-u 5 j C-c C-x C-u" "SPC O b"))
      (true (search "| A            | 1:00   |" (org-text-after keys text)) "~a" keys))
    ;; point after the block stays on its text; all blocks made again are one step to undo
    (let ((two (format nil "~a~%#+BEGIN: clocktable :block today~%#+END:~%after~%" text)))
      (let ((editor (nth-value 1 (run-keys "M-x o r g - m o d e RET M-> SPC O b" :text two :width 100 :height 20))))
        (let ((new (session-text editor)))
          (is = 2 (count "| A            | 1:00   |" (cl-ppcre:split "\\n" new) :test #'string=))
          (is = (length new) (session-point editor))))
      (is string= two
          (session-text (nth-value 1
                                   (run-keys-in-turns '("M-x o r g - m o d e RET SPC O b" "u")
                                                      :text two
                                                      :width 60
                                                      :height 12)))))
    ;; a writer of one's own, its parameters read as data
    (tuatara-user:define-dblock-writer "hello"
        (params)
      (format nil "Hello, ~a ~s~%" (getf params :who) (getf params :n)))
    (is string= (format nil "#+BEGIN: hello :who \"you\" :n 3~%Hello, you 3~%#+END:~%")
        (org-text-after "C-c C-c" (format nil "#+BEGIN: hello :who \"you\" :n 3~%#+END:~%")))
    ;; no writer of that name: said, the block left as it is
    (is string=
        (format nil "#+BEGIN: nosuch~%old~%#+END:~%")
        (org-text-after "C-c C-c" (format nil "#+BEGIN: nosuch~%old~%#+END:~%")))
    ;; what a file writes after a block's name is never run: #. and (lisp forms) are words and lists
    (is equal
        '(:a "#." ("error") :b ("x" 1) :c "file")
        (tuatara.defaults::dblock-read-params ":a #.(error) :b (\"x\" 1) :c file"))
    (remhash "hello" tuatara.defaults::*dblock-writers*)))

(defun formatted-notes-directory ()
  "The notes of test/org/formatted/notes/, as a native directory name ending with a slash."
  (tuatara.io:native (merge-pathnames "test/org/formatted/notes/" (asdf:system-source-directory :tuatara))))

(define-modal-test (org formatted-blocks-as-denote)
  ;; each note of test/org/formatted/notes/ named --case- with its blocks made as denote-org makes
  ;; them (tools/formatted-oracle.el), the notes there the notes directory
  (let ((tuatara-user:*org-tags-column* 0)
        (tuatara.defaults::*formatted-file-directory* (formatted-notes-directory))
        (cases (directory (merge-pathnames "test/org/formatted/notes/*--case-*.org"
                                           (asdf:system-source-directory :tuatara)))))
    (is = 6 (length cases))
    (unwind-protect
         (dolist (path cases)
           (let* ((name (second (cl-ppcre:split "--case-|__" (file-namestring path))))
                  (expected (alexandria:read-file-into-string
                             (merge-pathnames (format nil "test/org/formatted/expected/~a.org" name)
                                              (asdf:system-source-directory :tuatara))
                             :external-format :utf-8))
                  (editor (nth-value 1 (run-keys "SPC O b" :file (namestring path) :width 100 :height 20))))
             ;; but for what a block with headings says of its text
             (is string= expected (cl-ppcre:regex-replace-all " :made \"[^\"]*\"" (session-text editor) "") "~a" name)
             (forget-file-buffers)))
      (forget-file-buffers))))

(define-test (org formatted-blocks-own)
  (let ((tuatara-user:*org-tags-column* 0)
        (tuatara.defaults::*formatted-file-directory* (formatted-notes-directory)))
    (flet ((made (first) (org-text-after "C-c C-c" (format nil "~a~%#+END:~%" first)))
           (links (text) (cl-ppcre:all-matches-as-strings "denote:[0-9T]+" text)))
      ;; Tuatara's names read their regular expressions as its searches do: groups, smart case
      (is equal '("denote:20260102T090000" "denote:20260103T090000")
          (links (made "#+BEGIN: formatted-links :regexp \"(beta|gamma)-\"")))
      (is equal '() (links (made "#+BEGIN: formatted-links :regexp \"_ALPHA\"")))
      (is = 4 (length (links (made "#+BEGIN: formatted-links :regexp \"_alpha\""))))
      ;; Denote's read them as Emacs writes them, case ignored
      (is = 4 (length (links (made "#+BEGIN: denote-links :regexp \"_ALPHA\""))))
      (is equal '() (links (made "#+BEGIN: denote-links :regexp \"(beta|gamma)-\"")))
      ;; a note that links to none of them misses them all with Tuatara's name; none with Denote's, as Denote has it
      (is = 4 (length (links (made "#+BEGIN: formatted-missing-links :regexp \"_alpha\""))))
      (is = 0 (length (links (made "#+BEGIN: denote-missing-links :regexp \"_alpha\""))))
      ;; made again, the missing links are the same: the block's own links are not the note's
      (let ((once (made "#+BEGIN: formatted-missing-links :regexp \"_alpha\"")))
        (is = 4 (length (links (org-text-after "C-c C-c" once)))))
      ;; :not-regexp reads the path from the notes directory, as :regexp does, not the directories above it
      (is = 4 (length (links (made "#+BEGIN: formatted-links :regexp \"_alpha\" :not-regexp \"formatted\""))))
      ;; a block of notes' text with no :regexp says it needs one and is left as it was
      (dolist (kind '("formatted-files" "formatted-files-as-headings"))
        (let ((text (format nil "#+BEGIN: ~a~%old~%#+END:~%" kind)))
          (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-c C-c" :text text :width 100 :height 12)
            (is string= text (session-text editor) "~a" kind)
            (true (tuatara.frontend.fake:fake-frame-showing f "needs a :regexp") "~a" kind))))
      ;; what is no regular expression, or a list as Emacs's rx writes one, leaves the block as it was, and says so
      (dolist (first '("#+BEGIN: formatted-links :regexp \"(unclosed\"" "#+BEGIN: denote-links :regexp \"\\\\(unclosed\""
                       "#+BEGIN: denote-links :regexp (or \"a\" \"b\")"))
        (let ((text (format nil "~a~%old~%#+END:~%" first)))
          (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-c C-c" :text text :width 100 :height 12)
            (is string= text (session-text editor) "~a" first)
            (true (or (tuatara.frontend.fake:fake-frame-showing f "no regular expression")
                      (tuatara.frontend.fake:fake-frame-showing f "write it as a string"))
                  "~a" first))))
      ;; a buffer with no file has no backlinks: said, the block as it was
      (let ((text (format nil "#+BEGIN: formatted-backlinks~%old~%#+END:~%")))
        (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-c C-c" :text text :width 100 :height 12)
          (is string= text (session-text editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "no identifier"))))
      ;; a sequence no file has: said, the block as it was
      (let ((text (format nil "#+BEGIN: formatted-sequence :sequence \"9\" :depth 2~%old~%#+END:~%")))
        (is string= text (org-text-after "C-c C-c" text)))
      ;; Tuatara's names label a note once, its signature kept with a date; Denote's keep Denote's labels
      (let ((once (made "#+BEGIN: formatted-sequence :sequence \"1\" :depth 2")))
        (true (search "[1  Alpha root]]" once) "~a" once)
        (false (search "1: 1" once) "~a" once))
      (true (search "[1=1  Beta child (2026-01-02)]]"
                    (made "#+BEGIN: formatted-links :regexp \"beta-child\" :include-date t")))
      ;; a separator goes on a line of its own; a headline with its tags left out ends with its title
      (let ((joined (made "#+BEGIN: formatted-files :regexp \"beta-child|delta\" :file-separator \"===\"")))
        (true (search (format nil "~%===~%") joined) "~a" joined))
      (let ((headings (made "#+BEGIN: formatted-files-as-headings :regexp \"beta-child\" :exclude-tags t")))
        (true (search (format nil "* Beta child~%") headings) "~a" headings))
      ;; a sort word that is none is said, the order left
      (multiple-value-bind (f editor)
          (run-keys "M-x o r g - m o d e RET C-c C-c"
                    :text (format nil "#+BEGIN: formatted-links :regexp \"_alpha\" :sort-by-component tilte~%#+END:~%")
                    :width 100 :height 12)
        (true (search "denote:" (session-text editor)))
        (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "is not one of")))
      ;; backlinks: a #+name: line with :block-name; a parameter the kind does not read is said
      (with-test-directory (dir)
        (let ((tuatara.defaults::*formatted-file-directory* (namestring dir))
              (target (merge-pathnames "20260101T090000--target__x.org" dir)))
          (alexandria:write-string-into-file "[[denote:20260101T090000]]" (merge-pathnames "20260102T090000--linker__x.org" dir))
          (alexandria:write-string-into-file
           (format nil "#+BEGIN: formatted-backlinks :block-name \"back\" :regexp \"x\"~%#+END:~%") target)
          (multiple-value-bind (f editor) (run-keys "C-c C-c" :file (namestring target) :width 100 :height 12)
            (let ((text (session-text editor)))
              (true (search (format nil "#+name: back~%- [[denote:20260102T090000]") text) "~a" text))
            (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "does not read :regexp")))
          (forget-file-buffers)))
      ;; only notes' text is read into a block, never another kind of file
      (with-test-directory (dir)
        (let ((tuatara.defaults::*formatted-file-directory* (namestring dir)))
          (alexandria:write-string-into-file "#+title: A note" (merge-pathnames "20260101T090000--note__x.org" dir))
          (alexandria:write-string-into-file "binary" (merge-pathnames "20260101T090001--picture__x.png" dir))
          (let ((new (made "#+BEGIN: formatted-files :regexp \"_x\"")))
            (true (search "A note" new))
            (false (search "binary" new))))))))

(define-test (org emacs-regexes-translated)
  (flet ((tr (regex) (tuatara.defaults::org-regexp-to-ppcre regex))
         (matches (regex text) (and (cl-ppcre:scan (tuatara.defaults::org-regexp-to-ppcre regex) text) t)))
    (is string= "(beta|gamma)-" (tr "\\(beta\\|gamma\\)-"))
    (is string= "\\(a\\)\\|b" (tr "(a)|b"))
    (is string= "(?:x)" (tr "\\(?:x\\)"))
    (is string= "(x)" (tr "\\(?2:x\\)"))
    (is string= "a{2,3}" (tr "a\\{2,3\\}"))
    (is string= "\\Ab\\z" (tr "\\`b\\'"))
    (true (matches "^\\*" "*star"))
    (true (matches "a^b" "a^b"))
    (true (matches "x$" "x"))
    (true (matches "a$b" "a$b"))
    (true (matches "*a" "*a"))
    (true (matches "[]a]" "]"))
    (true (matches "[\\]" "\\"))
    (true (matches "[[:digit:]]+" "123"))
    (false (matches "^[[:digit:]]+$" "12a"))
    (true (matches "[[:alpha:]]" "é"))
    (true (matches "\\s." "a,b"))
    (false (tr "[[:nosuchclass:]]"))
    (true (matches "\\s-+" "  "))
    (true (matches "\\<word\\>" "a word here"))
    (false (matches "\\<word\\>" "swordfish"))
    (true (matches "\\(a\\)\\1" "aa"))
    (true (matches "\\." "."))
    (false (matches "\\." "x"))
    ;; what Tuatara cannot read so is refused, never guessed
    (false (tr "\\ca"))
    (false (tr "a\\"))
    (false (tr "\\(unclosed"))))

(defvar *slow-writer-go* nil
  "True once the slow writer of the tests may finish.")

(define-modal-test (org dblocks-in-the-background)
  ;; a writer that takes its time: the editor goes on meanwhile, and the block is put in where it is then
  (tuatara-user:define-dblock-writer "slow" (params)
    (declare (ignore params))
    (loop until *slow-writer-go* do (tuatara.defaults::dblock-progress 1/2) (sleep 0.01))
    (format nil "made~%"))
  (flet ((session (text turns)
           ;; TURNS: keys, :go to let the writer finish, or a function called in its turn
           (setf *slow-writer-go* nil)
           (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 12)))
             (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
               (when scratch (tuatara.buffer:kill-buffer scratch)))
             (tuatara.buffer:make-buffer "*scratch*" :text text)
             (tuatara.frontend.fake:fake-queue-keys f "M-x o r g - m o d e RET")
             (dolist (turn turns)
               (cond ((eq turn :go)
                      (tuatara.frontend.fake:fake-queue-event f (lambda () (setf *slow-writer-go* t))))
                     ((functionp turn) (tuatara.frontend.fake:fake-queue-event f turn))
                     (t (tuatara.frontend.fake:fake-queue-keys f turn))))
             (let ((tuatara.defaults::*dblock-wait* 0))
               (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                       :buffer (tuatara.buffer:find-buffer "*scratch*")))))))
    (unwind-protect
         (let ((text (format nil "top~%#+BEGIN: slow~%old~%#+END:~%end~%")))
           ;; typed above the block while it is made: the block put in below what was typed, point kept on it
           (multiple-value-bind (f editor) (session text '("j C-c C-c" "k i n e w SPC C-g" :go))
             (is string= (format nil "new top~%#+BEGIN: slow~%made~%#+END:~%end~%") (session-text editor))
             (is = 4 (session-point editor))
             (true (processing-shown f)))
           ;; its #+BEGIN: line changed meanwhile, not by a command (a command asks first,
           ;; test/job-guards.lisp): left as it is, and said
           (multiple-value-bind (f editor)
               (session text (list "j C-c C-c"
                                   (lambda ()
                                     (let ((b (tuatara.buffer:find-buffer "*scratch*")))
                                       (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-line-end b 4) "x")))
                                   :go))
             (is string= (format nil "top~%#+BEGIN: slowx~%old~%#+END:~%end~%") (session-text editor))
             (true (tuatara.frontend.fake:fake-frame-showing f "changed while it was made")))
           ;; stopped from the list of jobs: the block as it was
           (setf *slow-writer-go* nil)
           (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 12)))
             (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
               (when scratch (tuatara.buffer:kill-buffer scratch)))
             (tuatara.buffer:make-buffer "*scratch*" :text text)
             (tuatara.frontend.fake:fake-queue-keys f "M-x o r g - m o d e RET j C-c C-c")
             (tuatara.frontend.fake:fake-queue-event
              f (lambda ()
                  (let ((job (find "*scratch*" (tuatara.defaults::running-jobs)
                                   :key (lambda (job) (tuatara.buffer:buffer-name (tuatara.runtime:job-buffer job)))
                                   :test #'string=)))
                    (true job)
                    (when job (tuatara.runtime:job-stop job)))))
             (let* ((editor (let ((tuatara.defaults::*dblock-wait* 0))
                              (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                            :buffer (tuatara.buffer:find-buffer "*scratch*")))))
               (is string= text (session-text editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "Stopped: the dynamic blocks are as they were")))))
      (setf *slow-writer-go* t)
      (remhash "slow" tuatara.defaults::*dblock-writers*))))

(define-modal-test (org dblocks-put-in)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (tuatara.defaults::*formatted-file-directory* (formatted-notes-directory)))
    ;; C-c C-x x offers the kinds of block; a clock table of the subtree, two levels, as Org's org-clock-report
    (let ((new (org-text-after "C-u 3 j C-c C-x x c l o c k t a b l e RET"
                               (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%"))))
      (true (search (format nil "#+BEGIN: clocktable :scope subtree :maxlevel 2~%#+CAPTION:") new))
      (true (search "| A            | 1:00   |" new)))
    ;; before the first headline, the file; on a line with text, the block on a line after it
    (true (search (format nil "intro~%#+BEGIN: clocktable :scope file :maxlevel 2~%")
                  (org-text-after "M-x o r g - c l o c k - r e p o r t RET" (format nil "intro~%* A~%"))))
    ;; links to the files a regular expression matches, the block as denote-org's commands write it
    (let ((new (org-text-after "M-x i n s e r t - f o r m a t t e d - l i n k s - b l o c k RET _ a l p h a RET" "")))
      (true (search "#+BEGIN: formatted-links :regexp \"_alpha\" :not-regexp nil :excluded-dirs-regexp nil :sort-by-component nil :reverse-sort nil :id-only nil :include-date nil" new))
      (true (search "- [[denote:20260101T090000][1  Alpha root]]" new)))
    ;; the files of a sequence, its file chosen and its levels given
    (let ((new (org-text-after "M-x i n s e r t - f o r m a t t e d - s e q u e n c e - b l o c k RET C-a C-k a l p h a RET C-a C-k 2 RET" "")))
      (true (search "#+BEGIN: formatted-sequence :sequence \"1\" :depth 2" new))
      (true (search "  - [[denote:20260102T090000][1=1  Beta child]]" new)))))

(define-test (org source-block-at)
  ;; a source block from its #+begin_src line to its #+end_src line, as the parse has it
  (let* ((text (format nil "Before~%#+begin_src sh~%echo~%#+end_src~%~%After~%"))
         (tree (tuatara.defaults::org-parse text)))
    (false (tuatara.defaults::org-node-of-type-at tree 2 'tuatara.defaults::src-block))
    (true (tuatara.defaults::org-node-of-type-at tree (search "begin" text) 'tuatara.defaults::src-block))
    (true (tuatara.defaults::org-node-of-type-at tree (search "echo" text) 'tuatara.defaults::src-block))
    (true (tuatara.defaults::org-node-of-type-at tree (+ 3 (search "#+end_src" text)) 'tuatara.defaults::src-block))
    (false (tuatara.defaults::org-node-of-type-at tree (search "After" text) 'tuatara.defaults::src-block))))

(define-test (org dblock-copies-only-edited-org-and-named-files)
  ;; an edited file mapped from disk is copied for a block only when it is an Org buffer or has a formatted name:
  ;; a data file larger than a block reads is not copied on the editor's thread
  (with-test-directory (dir)
    (let* ((names '("big.csv" "notes.org" "20261129T101010--plain-note.txt"))
           (paths (mapcar (lambda (name) (namestring (merge-pathnames name dir))) names))
           (buffers (loop for name in names
                          for path in paths
                          collect (let ((buffer (tuatara.buffer:make-buffer
                                                 (tuatara.buffer:unique-buffer-name name)
                                                 :text (make-string 5000 :initial-element #\x))))
                                    (setf (tuatara.buffer:buffer-file buffer) path
                                          (tuatara.buffer:buffer-mapping buffer) :mapped)
                                    (when (search ".org" name)
                                      (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::org-mode))
                                    (tuatara.buffer:buffer-mark-saved buffer -1)
                                    buffer))))
      (unwind-protect
           (let ((sources (tuatara.defaults::dblock-snapshot-sources)))
             (false (nth-value 1 (gethash (first paths) sources)) "a data file edited is read from disk")
             (is = 5000 (length (gethash (second paths) sources)) "an Org buffer edited is copied")
             (is = 5000 (length (gethash (third paths) sources)) "a formatted-name note edited is copied"))
        (dolist (buffer buffers)
          (setf (tuatara.buffer:buffer-mapping buffer) nil)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (org formatted-blocks-nested-repeats-refused)
  ;; a note's own pattern that repeats a repeated part is never run: the block stays as it was
  (let ((tuatara.defaults::*formatted-file-directory* (formatted-notes-directory)))
    (dolist (first '("#+BEGIN: formatted-links :regexp \"(a+)+$\""
                     "#+BEGIN: formatted-links :not-regexp \"(x*)*y\""
                     "#+BEGIN: denote-links :excluded-dirs-regexp \"\\\\(a+\\\\)+$\""))
      (let ((text (format nil "~a~%old~%#+END:~%" first)))
        (is string= text (org-text-after "C-c C-c" text) "~a" first)))))

(define-test (org toc-looked-for-in-place)
  ;; a buffer with no :TOC has its text searched in place, never taken whole, when it is saved
  (let ((buffer (tuatara.buffer:make-buffer "no-toc" :text (format nil "* One~%Text~%* Two~%")))
        (calls 0))
    (sb-int:encapsulate 'tuatara.defaults::org-text-now 'counting
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect (false (tuatara.defaults::toc-update buffer :quiet t))
      (sb-int:unencapsulate 'tuatara.defaults::org-text-now 'counting))
    (is = 0 calls)))

(define-test (org tangle-target-one-rule)
  ;; the files source blocks are written to and the files a language server sees them under are named
  ;; by one rule: :tangle YES is a file of that name, as in Org, and yes for a language with no ending
  ;; listed gives the language's own name
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "note.org" dir)))
           (text (format nil "#+begin_src python :tangle yes~%x = 1~%#+end_src~%#+begin_src python :tangle YES~%y = 2~%#+end_src~%"))
           (tuatara.defaults::*code-file-extensions* '()))
      (alexandria:write-string-into-file text file)
      (let ((buffer (tuatara.io:visit-file file)))
        (unwind-protect
             (let ((written (mapcar (lambda (code) (tuatara.io:native-file-name (tuatara.defaults::code-file-path code)))
                                    (tuatara.defaults::org-code-files
                                     (tuatara.defaults::org-parse-tree (tuatara.defaults::org-parse-now buffer)) file)))
                   (seen (tuatara.lsp::org-blocks-tangle-files buffer (tuatara.defaults::org-src-language "python"))))
               (is equal '("note.python" "YES") written)
               (is equal written seen))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (org sequence-children-of-a-lettered-sequence)
  ;; the files under one whose sequence has letters (1a) are listed with it, numbered as it is
  (let ((files (mapcar (lambda (name) (cons (concatenate 'string "/notes/" name) name))
                       '("20260101T090000==1a--one.org" "20260101T090001==1a1--two.org"
                         "20260101T090002==1b--three.org" "20260101T090003==1=1--four.org"))))
    (is equal '("1a" "1a1")
        (mapcar #'tuatara.defaults::formatted-signature (tuatara.defaults::formatted-sequence-family "1a" files)))
    (is equal '("1" "1=1")
        (mapcar #'tuatara.defaults::formatted-signature
                (tuatara.defaults::formatted-sequence-family "1" (cons (cons "/notes/x" "20260101T090004==1--x.org")
                                                                       files))))))

(define-test (org property-lines-under-headlines-read)
  ;; a #+PROPERTY: line under a headline counts for the whole file, as in Org
  (let* ((text (format nil "* Code~%#+begin_src sh~%echo~%#+end_src~%* Settings~%#+PROPERTY: header-args :tangle out.sh~%"))
         (tree (tuatara.defaults::org-parse text)))
    (is string= ":tangle out.sh" (tuatara.defaults::org-file-properties-read tree "header-args"))))

(define-modal-test (org dblock-own-content-not-hidden)
  ;; a block whose line says :content or :name of its own is made all the same, from its own text
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (text (format nil "* A~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%~
                           #+BEGIN: clocktable :content \"x\" :name other~%old~%#+END:~%")))
    (let ((after (org-text-after "C-u 4 j C-c C-c" text)))
      (true (search "*Total time*" after) "~a" after)
      (false (search "old" after) "~a" after))))

(define-test (org backlinks-to-a-heading-alone)
  ;; a link to intro-2 is none to intro
  (with-test-directory (dir)
    (flet ((note (name text)
             (let ((path (merge-pathnames name dir)))
               (alexandria:write-string-into-file text path)
               (cons (tuatara.io:native path) name))))
      (let ((links (note "20260103T090000--links.org" (format nil "[[denote:20260102T090000::#intro][x]]~%")))
            (bare (note "20260104T090000--bare.md"
                        (format nil "---~%title: T~%---~%[x](denote:20260102T090000::#intro)~%")))
            (other (note "20260105T090000--other.org" (format nil "[[denote:20260102T090000::#intro-2][x]]~%"))))
        (is equal (list links bare)
            (tuatara.defaults::formatted-heading-backlinks "20260102T090000" "intro" (list links bare other)))))))

(define-test (org markdown-fences-read-one-way)
  ;; a fence of one kind inside a block of the other ends nothing, for filling as for the table of contents
  (let* ((text (format nil "```~%~~~~~~~%code here~%```~%prose here~%"))
         (buffer (tuatara.buffer:make-buffer "*fences*" :text text)))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::markdown-mode)
           (flet ((verbatim (words)
                    (and (tuatara.defaults::mode-verbatim-line-p (tuatara.defaults::buffer-major-mode buffer) buffer
                                                                 (search words text))
                         t)))
             (is eq t (verbatim "code here"))
             (is eq nil (verbatim "prose here"))))
      (tuatara.buffer:kill-buffer buffer)))
  (flet ((after (&rest lines)
           (let ((fence nil)) (dolist (line lines fence) (setf fence (tuatara.defaults::markdown-fence-after line fence))))))
    (is equal "```" (after "```lisp"))
    (is equal nil (after "```lisp" "```"))
    (is equal "````" (after "````" "```"))
    (is equal "```" (after "```" "``` x"))
    (is equal nil (after "```words``` in a line"))
    (is equal nil (after "    ```"))
    (is equal "~~~" (tuatara.defaults::markdown-fence-after "      ~~~" nil :most-spaces nil))))

(define-test (org formatted-blocks-inserted)
  ;; the four commands that ask for what a new block holds: its #+BEGIN: line, its text as C-c C-c makes it,
  ;; the answers that make none, and a buffer that takes none
  (with-test-directory (dir)
    (dolist (note (uiop:directory-files (formatted-notes-directory)))
      (uiop:copy-file note (merge-pathnames (file-namestring note) dir)))
    (let ((tuatara-user:*org-tags-column* 0)
          (tuatara.defaults::*modal-editing* nil)
          (tuatara.defaults::*formatted-file-directory* (tuatara.io:native dir))
          (org "M-x o r g - m o d e RET"))
      (unwind-protect
           (progn
             (loop for (command name sort) in '(("insert-formatted-missing-links-block" "formatted-missing-links" nil)
                                                ("insert-formatted-files-block" "formatted-files" "title")
                                                ("insert-formatted-files-as-headings-block"
                                                 "formatted-files-as-headings" "title"))
                   do (let* ((text (session-text
                                    (nth-value 1 (run-keys-in-turns
                                                  (list (format nil "~a ~a ~a RET~@[ ~a RET~]" org
                                                                (command-keys command) (typed-keys "_alpha")
                                                                (and sort (typed-keys sort))))))))
                             (begin (subseq text 0 (or (position #\Newline text) 0))))
                        (true (uiop:string-prefix-p (format nil "#+BEGIN: ~a :regexp \"_alpha\"" name) begin)
                              "~a: ~a" command begin)
                        (when sort
                          (true (search ":sort-by-component title" begin) "~a" begin))
                        (is string= (org-text-after "C-c C-c" (format nil "~a~%#+END:~%" begin)) text "~a" command)
                        (true (< (+ (length begin) 20) (length text)) "~a made nothing" command)))
             ;; backlinks are of the file at hand
             (let* ((note (find "beta-child" (uiop:directory-files dir) :key #'namestring
                                                                        :test (lambda (w n) (search w n))))
                    (text (session-text
                           (nth-value 1 (run-keys (format nil "M-> ~a" (command-keys "insert-formatted-backlinks-block"))
                                                  :file (namestring note) :width 100 :height 20)))))
               (true (search (format nil "~%#+BEGIN: formatted-backlinks") text) "~a" text)
               (true (search "[[denote:" text :start2 (or (search "#+BEGIN: formatted-backlinks" text) 0)) "~a" text))
             (forget-file-buffers)
             ;; no answer, C-g, and a read-only buffer: nothing put in
             (let ((links (command-keys "insert-formatted-missing-links-block")))
               (loop for (keys said) in (list (list (format nil "~a RET" links) "No regular expression given")
                                              (list (format nil "~a C-g" links) nil)
                                              (list (format nil "C-x C-q ~a ~a RET" links (typed-keys "_alpha")) nil))
                     do (multiple-value-bind (f editor) (run-keys (format nil "~a ~a" org keys) :width 100)
                          (is string= "" (session-text editor) "~a" keys)
                          (when said (is equal said (echo-text f))))))
             (multiple-value-bind (f editor)
                 (run-keys (format nil "~a ~a RET" (command-keys "insert-formatted-missing-links-block")
                                   (typed-keys "_alpha"))
                           :width 100)
               (is string= "" (session-text editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "Dynamic blocks are Org's"))))
        (forget-file-buffers)))))
