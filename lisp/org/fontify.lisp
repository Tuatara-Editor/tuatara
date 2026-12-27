;;;; lisp/org/fontify.lisp --- Org's colours: the shown part of a buffer coloured from its parse.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What the window shows of an Org buffer is coloured from the parses of
;;;; its parts in sight (parts.lisp), each parsed again after a change within
;;;; it, at once while it is small and in the background when it is large;
;;;; the whole buffer's parse is kept in parse.lisp. The colours are those
;;;; Emacs's Org gives: headlines by level, TODO keywords, priorities and
;;;; tags, the keyword lines, blocks, drawers, planning, tables, lists'
;;;; checkboxes and terms, and in text, emphasis, code, links, timestamps,
;;;; footnotes, macros and the rest.

(in-package #:tuatara.defaults)

(define-setting *org-startup-indented* t
  "Whether Org files open in the indented view (\\[org-indent-mode]).
In the indented view each line is shown indented by the level of the headline
it is under and a headline's stars but the last are hidden; the file itself
stays as it is. #+STARTUP: indent and noindent in a file say otherwise for
it, \\[org-indent-mode] for the buffer.
- t: in the indented view.
- nil: as they are written."
  :values boolean)

(defparameter *org-startup-read-limit* (* 1024 1024)
  "How far into an Org buffer, in octets, its #+STARTUP: lines are looked for.")

(defun org-startup-options (buffer)
  "The words of BUFFER's #+STARTUP: lines (overview, indent, ...), in order
and in lower case: every such line in its first *ORG-STARTUP-READ-LIMIT*
octets, a line cut there read as far as that, the lines of its blocks
\(#+begin_ to #+end_) passed over. The text is read where it is kept, a window
at a time; only those lines are copied out of it.
Complexity: O(the octets read)."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (limit (min (tuatara.text:rope-octet-length rope) *org-startup-read-limit*))
         (keywords #("#+STARTUP:" "#+BEGIN_" "#+END_"))
         (window (make-array 65536 :element-type '(unsigned-byte 8)))
         ;; where the reading is: at a line's start, in KEYWORD (MATCHED octets of it, which of
         ;; KEYWORDS known from its third), in a #+STARTUP: line's words (VALUE), or past a line that
         ;; is none; IN-BLOCK between a #+begin_ line and its #+end_
         (state :start) (matched 0) (keyword nil) (value nil) (in-block nil)
         (words '()))
    (flet ((take ()
             (setf words
                   (append words
                           (remove ""
                                   (cl-ppcre:split "\\s+"
                                                   (string-downcase (tuatara.text:octets-string (subseq value 0))))
                                   :test #'string=)))))
      (loop for from from 0 below limit by (length window)
            for to = (min limit (+ from (length window)))
            do (tuatara.text:rope-copy-into rope from to window)
               (loop for i below (- to from)
                     for octet = (aref window i)
                     do (ecase state
                          (:start (case octet
                                    ((10 13 32 9))
                                    (35 (setf state :keyword matched 1 keyword nil))
                                    (t (setf state :skip))))
                          (:keyword
                           (let ((c (code-char octet)))
                             (when (and (= matched 2) (null keyword))
                               (setf keyword (find c keywords :key (lambda (k) (char k 2)) :test #'char-equal)))
                             (let ((k (or keyword "#+")))
                               (cond ((member octet '(10 13)) (setf state :start))
                                     ((and (< matched (length k)) (char-equal c (char k matched)))
                                      (when (and (= (incf matched) (length k)) keyword)
                                        (cond ((eq k (svref keywords 1)) (setf in-block t state :skip))
                                              ((eq k (svref keywords 2)) (setf in-block nil state :skip))
                                              (in-block (setf state :skip))
                                              (t (setf state :value
                                                       value (make-array 16 :element-type '(unsigned-byte 8)
                                                                            :adjustable t :fill-pointer 0))))))
                                     (t (setf state :skip))))))
                          (:value (if (member octet '(10 13))
                                      (progn (take) (setf state :start))
                                      (vector-push-extend octet value)))
                          (:skip (when (member octet '(10 13)) (setf state :start))))))
      (when (eq state :value) (take)))
    words))

(defparameter *org-startup-words*
  '(("overview" :visibility "fold every heading but the first level; the same as fold")
    ("fold" :visibility "the same as overview")
    ("content" :visibility "show every heading, and no text")
    ("showall" :visibility "show everything; the same as nofold")
    ("nofold" :visibility "the same as showall")
    ("hidedrawers" :drawers "fold the drawers and notes of the tasks")
    ("showdrawers" :drawers "leave the drawers and notes open")
    ("indent" :indent "show the lines indented by the level of their heading")
    ("noindent" :indent "show the lines as they are written")
    ("literallinks" :links "show links as written")
    ("descriptivelinks" :links "show links as their labels")
    ("inlineimages" :pictures "show the pictures the note links to among its lines")
    ("noinlineimages" :pictures "do not show them")
    ("latexpreview" :pictures "show the formulas as pictures")
    ("nolatexpreview" :pictures "do not show them"))
  "The words a #+STARTUP: line takes, each its name, the kind of choice it
makes (the last word of a kind wins) and what it does. Other words are passed over.")

(defun org-startup-choice (options kind)
  "Of the #+STARTUP: words OPTIONS (ORG-STARTUP-OPTIONS), the last that makes
the choice KIND (:VISIBILITY, :DRAWERS, :INDENT, :LINKS or :PICTURES; see
*ORG-STARTUP-WORDS*), as the last such word says in Org; NIL when none does."
  (find-if (lambda (word) (eq kind (second (assoc word *org-startup-words* :test #'string=)))) options :from-end t))

(define-setting *org-bullets* '("◉" "○" "✸" "✿")
  "The signs Org headlines show in place of their last star, by level.
The file keeps its stars.
- a list of signs: the first for the first level, and round again past the
  last.
- nil: the stars shown."
  :values (list-of string))

(define-setting *org-list-bullets* nil
  "The signs list items show in place of their bullets.
Numbered items keep their numbers; the file keeps its bullets.
- a list of (BULLET . SIGN): each bullet shown as its sign, as in
  '((\"-\" . \"•\") (\"+\" . \"◦\") (\"*\" . \"▸\")).
- nil, as standard: the bullets shown as written."
  :values (list-of (cons string string)))

(define-setting *org-checkbox-signs* nil
  "The signs list items' checkboxes show.
\\[org-act-here] ticks them as before; the file keeps [ ], [-] and [X].
- a list of (CHECKBOX . SIGN): each checkbox shown as its sign followed by a
  space, so that a sign drawn wider than one column shows whole, as in
  '((\"[ ]\" . \"☐\") (\"[-]\" . \"◐\") (\"[X]\" . \"☑\")).
- nil, as standard: the checkboxes shown as written."
  :values (list-of (cons string string)))

(define-setting *org-hide-leading-stars* t
  "Whether a headline's stars but the last are hidden.
This is with *ORG-BULLETS* or in the indented view.
- t: hidden.
- nil: shown faint (the :org-leading-stars face)."
  :values boolean)

(defun org-indented-p (buffer)
  "True when BUFFER, an Org buffer, is shown in the indented view."
  (tuatara.buffer:buffer-local buffer 'org-indent))

(define-setting *org-link-descriptive* t
  "Whether Org links are shown as their labels.
\\[org-toggle-link-display] changes it for a buffer.
- t: [[target][label]] shown as label and [[target]] as target, and
  entities as their characters, \\dollar{} as $.
- nil: shown as written."
  :values boolean)

(defun org-todo-keyword-face-entry-p (entry)
  "True when ENTRY can be an entry of *ORG-TODO-KEYWORD-FACES*: (KEYWORD . FACE),
or nil."
  (or (null entry)
      (and (consp entry) (typep (car entry) '(or string symbol character))
           (tuatara.display:faces-named-p (cdr entry)))))

(define-setting *org-todo-keyword-faces*
    '(("WAIT" . :org-wait) ("CANCELLED" . :org-cancelled) ("CANCELED" . :org-cancelled))
  "The TODO keywords with a face of their own, each (KEYWORD . FACE).
The faces are used in an Org file's headlines and in the agenda: WAIT in
:org-wait, CANCELLED in :org-cancelled. Any other keyword is in :org-todo
while its task is open and in :org-done once it is closed. Add your own:
(push '(\"NEXT\" . :org-wait) *org-todo-keyword-faces*)."
  :values (list-of (such "(KEYWORD . FACE)" org-todo-keyword-face-entry-p)))

(defun org-todo-keyword-face (keyword done)
  "The face of the TODO keyword KEYWORD, of a task closed when DONE is true:
its own in *ORG-TODO-KEYWORD-FACES*, else :org-done or :org-todo."
  (or (cdr (assoc keyword *org-todo-keyword-faces* :test #'string=))
      (if done :org-done :org-todo)))

;;; Colouring

(defvar *org-buffer* nil
  "The buffer being coloured.")

(defun org-level-face (level)
  "The face of headlines of LEVEL: :org-level-1 to :org-level-8, and past the
eighth the first again."
  (aref #(:org-level-1 :org-level-2 :org-level-3 :org-level-4 :org-level-5 :org-level-6 :org-level-7 :org-level-8)
        (rem (1- level) 8)))

(defvar *org-ranges* '()
  "The colours being collected for the rows shown, each (START END FACE) in octets, the latest last.")

(defvar *org-view* nil
  "What is known of the part of the buffer being coloured, an ORG-VIEW.")

(defvar *org-shown* '(0 . 0)
  "The characters being coloured, (START . END).")

(defvar *org-src-blocks* '()
  "The source blocks among the rows being coloured, each (LANGUAGE FROM TO),
FROM and TO the octets of their code.")

(define-setting *org-src-languages*
  '(("emacs-lisp" . "elisp") ("C++" . "cpp") ("sqlite" . "sql") ("spec" . "rpmspec")
    ("sshclientconfig" . "ssh_client_config") ("conf" . "ini") ("desktop" . "ini") ("ash" . "bash")
    ("dash" . "bash") ("ksh" . "bash") ("mksh" . "bash") ("posix" . "bash") ("screen" . "bash")
    ("text" . nil) ("fundamental" . nil) ("calc" . nil))
  "The language each name a source block is given means, each (NAME . LANGUAGE).
This is for names Org gives that are not the language's own
(#+begin_src emacs-lisp); LANGUAGE nil for none. Any other name is the
language of that name, else the one a file ending in .NAME is in. Add your
own: (push '(\"kitty\" . \"ini\") *org-src-languages*)."
  :values (list-of (cons string (or (member nil) string))))

(defparameter *org-face-kinds*
  '((:org-level-1 . "markup.heading") (:org-level-2 . "markup.heading") (:org-level-3 . "markup.heading")
    (:org-level-4 . "markup.heading") (:org-level-5 . "markup.heading") (:org-level-6 . "markup.heading")
    (:org-level-7 . "markup.heading") (:org-level-8 . "markup.heading") (:org-headline-done . "markup.heading")
    (:org-archived . "markup.heading") (:org-leading-stars . "markup.heading") (:org-document-title . "markup.heading")
    (:comment . "comment") (:org-meta-line . "comment") (:org-block-begin-line . "comment")
    (:org-block-end-line . "comment") (:org-document-info-keyword . "comment") (:org-document-info . "string")
    (:org-todo . "keyword") (:org-done . "keyword") (:org-wait . "keyword") (:org-cancelled . "keyword")
    (:org-priority . "keyword") (:org-log-note . "comment")
    (:org-special-keyword . "keyword") (:org-scheduled-keyword . "keyword") (:org-deadline-keyword . "keyword")
    (:org-drawer . "keyword") (:org-tag . "tag")
    (:org-bold . "markup.bold") (:org-italic . "markup.italic") (:org-underline . "markup.underline")
    (:org-link . "markup.link") (:org-cite . "markup.link") (:org-footnote . "markup.link")
    (:org-target . "markup.link")
    (:org-code . "markup.raw") (:org-verbatim . "markup.raw") (:org-block . "markup.raw")
    (:org-latex-and-related . "markup.raw") (:org-table . "markup.raw") (:org-quote . "markup.quote")
    (:org-verse . "markup.quote") (:org-checkbox . "markup.list") (:org-list-dt . "markup.list")
    (:org-date . "constant") (:org-macro . "constant") (:org-macro-text . "markup.link") (:org-formula . "constant")
    (:org-property-value . "attribute"))
  "What each of Org's faces colours, named as the colouring rules of
languages name what they capture, for the sparse style's levels
\(*SPARSE-LEVELS*): a face not here is coloured only at level 4.")

(defvar *org-colouring-level* nil
  "While Org text is coloured in the sparse style, its level, 0 in the style
none; NIL in the rich style.")

(defvar *org-faces-coloured* (cons nil nil)
  "Whether each of Org's faces is coloured at each level of the sparse style,
as ORG-FACE-COLOURED-P worked it out: (SPARSE-LEVELS . TABLE), TABLE by face
a vector of the answers for levels 0 to 4, :UNKNOWN for one not asked yet,
for the *SPARSE-LEVELS* that were in force.")

(defun org-face-coloured-p (face)
  "True when FACE is put on Org text in the style it is coloured in
\(*ORG-COLOURING-LEVEL*); the hidden stars of the indented view are hidden in
every style. Each answer is worked out once for each level."
  (or (null *org-colouring-level*)
      (eq face :org-hide)
      (let ((kept *org-faces-coloured*)
            (level (min 4 *org-colouring-level*)))
        (unless (eq (car kept) *sparse-levels*)
          (setf kept (setf *org-faces-coloured*
                           (cons *sparse-levels* (make-hash-table :test 'eq :synchronized t)))))
        (let* ((answers (or (gethash face (cdr kept))
                            (setf (gethash face (cdr kept)) (make-array 5 :initial-element :unknown))))
               (answer (svref answers level)))
          (if (eq answer :unknown)
              (setf (svref answers level)
                    (let ((kind (cdr (assoc face *org-face-kinds*))))
                      (if kind
                          (and (plusp level) (sparse-colours-p kind level))
                          (>= level 4))))
              answer)))))

(defun org-colour (from to face)
  "Colour the characters FROM below TO in FACE, as far as they are shown and
the style Org is coloured in has FACE (ORG-FACE-COLOURED-P)."
  (let ((from (max from (car *org-shown*))) (to (min to (cdr *org-shown*))))
    (when (and (< from to) (org-face-coloured-p face))
      (push (list (org-view-byte *org-buffer* *org-view* from) (org-view-byte *org-buffer* *org-view* to) face)
            *org-ranges*))))

(defparameter *org-element-types*
  '(org-data section headline babel-call center-block clock comment comment-block diary-sexp drawer
    dynamic-block example-block export-block fixed-width footnote-definition horizontal-rule item keyword
    latex-environment node-property paragraph plain-list planning property-drawer quote-block
    special-block src-block table table-row verse-block)
  "The types of Org's elements, as against its objects.")

(defun org-content-end (node)
  "Where NODE's own text ends, before the blank lines (or spaces) after it."
  (if (member (org-node-type node) *org-element-types*)
      (org-end-of-content (org-node-end node) (org-node-begin node))
      (org-node-written-end node)))

(defun org-shown-p (node)
  "True when some of NODE is in the characters being coloured."
  (and (< (org-node-begin node) (cdr *org-shown*)) (> (org-node-end node) (car *org-shown*))))

(defun org-fontify (node)
  "Collect the colours of NODE and of what is in it, as far as it is shown."
  (when (org-shown-p node)
    (let ((type (org-node-type node)))
      (case type
        (headline (org-fontify-headline node))
        (keyword (org-fontify-keyword node))
        (src-block (org-fontify-block node :org-block) (org-note-src-block node))
        ((example-block export-block comment-block) (org-fontify-block node :org-block))
        (quote-block (org-fontify-block node :org-quote))
        (verse-block (org-fontify-block node :org-verse))
        ((center-block special-block dynamic-block) (org-fontify-block node nil))
        ((drawer property-drawer) (org-fontify-drawer node))
        (node-property (org-fontify-node-property node))
        ((planning clock) (org-fontify-planning node))
        (comment (org-colour (org-node-post-affiliated node) (org-content-end node) :comment))
        (fixed-width (org-colour (org-node-post-affiliated node) (org-content-end node) :org-code))
        (table (org-fontify-table node))
        (footnote-definition (org-fontify-footnote-definition node))
        (item (when (org-state-note-p node)
                ;; wholly in :org-log-note, its timestamp and note too
                (org-colour (org-node-begin node) (org-content-end node) :org-log-note)
                (return-from org-fontify))
              (org-fontify-item node))
        ((babel-call latex-environment diary-sexp horizontal-rule)
         (org-colour (org-node-post-affiliated node) (org-content-end node)
                     (if (eq type 'latex-environment) :org-latex-and-related :org-meta-line))))
      (when (member type *org-element-types*)
        (org-fontify-affiliated node))
      (org-fontify-object node)
      (org-children-in-range node (car *org-shown*) (cdr *org-shown*) #'org-fontify))))

(defun org-fontify-affiliated (node)
  "The keyword lines naming or captioning NODE, before it, in :org-meta-line."
  (let ((begin (org-node-begin node)) (after (org-node-post-affiliated node)))
    (when (and after (< begin after))
      (org-colour begin after :org-meta-line))))

(defun org-fontify-headline (node)
  "A headline: its line in its level's face, its TODO keyword, priority and
tags in theirs, its title in :org-headline-done when its task is done, the
objects of its title."
  (let* ((text *org-text*)
         (begin (org-node-begin node))
         (line-end (string-line-end text begin))
         (level (org-property node :level))
         (keyword (org-property node :todo-keyword))
         (title-begin (org-property node :title-begin))
         (title-end (org-property node :title-end)))
    (org-colour begin line-end (org-level-face level))
    ;; an indented view, or bullets, hide all its stars but the last, as Org's org-hide-leading-stars, or show them
    ;; faint
    (when (and (> level 1) (or (org-indented-p *org-buffer*) *org-bullets*))
      (org-colour begin (+ begin level -1) (if *org-hide-leading-stars* :org-hide :org-leading-stars)))
    (when (org-property node :archivedp)
      (org-colour begin line-end :org-archived))
    (when keyword
      (let ((at (search keyword text :start2 (+ begin level) :end2 line-end)))
        (when at
          (let ((done (eq (org-property node :todo-type) 'done)))
            (org-colour at (+ at (length keyword)) (org-todo-keyword-face keyword done))
            (when (and done title-begin) (org-colour title-begin line-end :org-headline-done))))))
    (when (org-property node :priority)
      (let ((at (search "[#" text :start2 (+ begin level) :end2 line-end)))
        (when at (org-colour at (+ at 4) :org-priority))))
    (when (org-property node :tags)
      (let ((at (and title-end (position #\: text :start title-end :end line-end))))
        (when at (org-colour at (1+ (or (position #\: text :end line-end :from-end t) at)) :org-tag))))
    (dolist (object (org-property node :title))
      (org-fontify object))))

(defparameter *org-info-keywords* '("TITLE" "SUBTITLE" "AUTHOR" "DATE" "EMAIL" "DESCRIPTION" "LANGUAGE")
  "The keywords that say what an Org document is: its key in
:org-document-info-keyword, its value as the document's own.")

(defun org-fontify-keyword (node)
  "A keyword line: an Org document's title, author and the like in their
faces, any other in :org-meta-line."
  (let* ((start (org-node-post-affiliated node))
         (end (org-content-end node))
         (key (org-property node :key))
         (colon (position #\: *org-text* :start start :end end)))
    (if (and colon (member key *org-info-keywords* :test #'string=))
        (progn (org-colour start (1+ colon) :org-document-info-keyword)
               (org-colour (1+ colon) end (if (string= key "TITLE") :org-document-title :org-document-info)))
        (org-colour start end :org-meta-line))))

(defun org-block-body-range (node)
  "Where the lines between the first and the last line of NODE, a block or a
drawer, lie in *ORG-TEXT*: two values, the start of its second line and the
start of its last line. The second is NODE's start when it has one line."
  (let ((start (org-node-post-affiliated node)))
    (values (min (length *org-text*) (1+ (string-line-end *org-text* start)))
            (org-line-start (max start (1- (org-content-end node)))))))

(defun org-fontify-block (node body-face)
  "A block: its first and last lines in :org-block-begin-line and
:org-block-end-line, what is between in BODY-FACE (none when NIL)."
  (let ((start (org-node-post-affiliated node))
        (content-end (org-content-end node)))
    (multiple-value-bind (first-end last-start) (org-block-body-range node)
      (org-colour start first-end :org-block-begin-line)
      (when (> last-start start)
        (when (and body-face (< first-end last-start))
          (org-colour first-end last-start body-face))
        (org-colour last-start content-end :org-block-end-line)))))

(defun org-note-src-block (node)
  "Note NODE, a source block with a language, for its code to be coloured as that language."
  (let ((language (org-property node :language)))
    (when language
      (multiple-value-bind (from to) (org-block-body-range node)
        (when (< from to)
          (push (list language
                      (org-view-byte *org-buffer* *org-view* from)
                      (org-view-byte *org-buffer* *org-view* to))
                *org-src-blocks*))))))

(defun org-src-language (name)
  "The language of a source block given NAME, as *ORG-SRC-LANGUAGES* says, or NIL."
  (let ((alias (assoc name (setting-in-force '*org-src-languages*) :test #'string-equal)))
    (if alias
        (and (cdr alias) (language-for-injection (cdr alias)))
        (or (language-for-injection name)
            (and (every (lambda (c) (or (alphanumericp c) (find c "-_+"))) name)
                 (language-for-injection (list :filename (format nil "x.~a" name))))))))

(defmethod mode-code-blocks ((mode org-mode) buffer start end &optional wait)
  "The source blocks of BUFFER reaching the lines from the one holding START
to the one holding END, in a language a major mode edits (named as
*ORG-SRC-LANGUAGES* says), as the parses of the parts they are in have them.
With WAIT the parse of a part behind its text is waited for (ORG-VIEWS);
without, none come from such a part."
  (let* ((rope (tuatara.buffer:buffer-text buffer))
         (start (tuatara.text:rope-line-start rope start))
         (end (tuatara.text:rope-line-end rope end))
         (blocks '()))
    (dolist (view (org-views buffer start end wait))
      (when (org-view-current view)
        (let* ((text (org-view-text view))
               (*org-text* text)
               (from (min (length text) (org-view-char buffer view (max start (org-view-from view)))))
               (to (min (length text) (org-view-char buffer view (min end (org-view-to view))))))
          (labels ((walk (node)
                     (if (eq (org-node-type node) 'src-block)
                         (let* ((name (org-property node :language))
                                (language (and name (plusp (length name)) (org-src-language name)))
                                (code-mode (and language (first (language-modes language)))))
                           (when code-mode
                             (multiple-value-bind (code-start code-end) (org-block-body-range node)
                               (when (< code-start code-end)
                                 (push (list (org-view-byte buffer view code-start) (org-view-byte buffer view code-end)
                                             code-mode)
                                       blocks)))))
                         (org-children-in-range node from (1+ to) #'walk))))
            (walk (org-view-tree view))))))
    (nreverse blocks)))

(defun org-src-highlights (buffer rope blocks first last)
  "The colours of the code of BLOCKS (as *ORG-SRC-BLOCKS* has them) in their
languages, from octet FIRST below LAST of ROPE, each language in its own
colouring style; a block's code is read around what is shown as
TUATARA.SYNTAX:INJECTION-WINDOW says. As a second value, NIL when a block was
left plain because the program parsing BUFFER's text was not running yet: it
is started in the background, and the editor redrawn once it is. Called within
TUATARA.SYNTAX:CALL-WITH-INJECTIONS-KEPT, so that the code is parsed once for
each change of the text, and on the editor's thread in the background."
  (let ((whole t))
    (values
     (loop for (name from to) in blocks
           for language = (org-src-language name)
           for start = (max first from)
           for end = (min last to)
           when (and language (< start end))
             append (multiple-value-bind (style level) (language-colouring language)
                      (unless (eq style :none)
                        (multiple-value-bind (window-from window-to)
                            (tuatara.syntax:injection-window rope start end from to)
                          (when (< window-from window-to)
                            ;; parsed by the program parsing this buffer's text, as its own
                            (let ((helper (tuatara.syntax:buffer-helper-soon buffer)))
                              (unless helper (setf whole nil))
                              (let ((tuatara.syntax:*helper* (or helper :none))
                                    (tuatara.syntax:*parsing-buffer* buffer))
                                (tuatara.syntax:language-highlights (injection-resolver style level)
                                                                    (symbol-name (language-name language))
                                                                    (list (cons window-from window-to))
                                                                    rope start end))))))))
     whole)))

(defun org-fontify-drawer (node)
  "A drawer: its first and last lines in :org-drawer; in an :EXPORT: drawer each
setting as a property is, its name in :org-special-keyword (in :error when it
names no setting, ORG-EXPORT-SETTING-NAME-P) and its value in :org-property-value."
  (let ((start (org-node-post-affiliated node))
        (content-end (org-content-end node)))
    (multiple-value-bind (first-end last-start) (org-block-body-range node)
      (org-colour start (string-line-end *org-text* start) :org-drawer)
      (when (> last-start start)
        (org-colour last-start content-end :org-drawer)
        (when (string-equal (org-property node :drawer-name) "EXPORT")
          (loop for line = first-end then (1+ end)
                for end = (string-line-end *org-text* line)
                while (< line last-start)
                do (let ((colon (position #\: *org-text* :start line :end end)))
                     (when colon
                       (let ((name (string-trim *org-blanks* (subseq *org-text* line colon))))
                         (org-colour line (1+ colon) (if (org-export-setting-name-p name) :org-special-keyword :error))
                         (org-colour (1+ colon) end :org-property-value))))))))))

(defun org-fontify-node-property (node)
  "A property: its :KEY: in :org-special-keyword, its value in :org-property-value."
  (let* ((start (org-node-begin node))
         (end (string-line-end *org-text* start))
         (first (position #\: *org-text* :start start :end end))
         (second (and first (position #\: *org-text* :start (1+ first) :end end))))
    (when second
      (org-colour first (1+ second) :org-special-keyword)
      (org-colour (1+ second) end :org-property-value))))

(defun org-fontify-planning (node)
  "A planning or clock line: SCHEDULED: and DEADLINE: in the colours the
agenda gives them (:org-scheduled-keyword, :org-deadline-keyword), so that
they stand apart from the text under them, CLOSED: and CLOCK: in
:org-special-keyword; its timestamps in :org-date."
  (let* ((start (org-node-post-affiliated node))
         (end (string-line-end *org-text* start)))
    (cl-ppcre:do-matches (s e "(?:CLOSED|DEADLINE|SCHEDULED|CLOCK):" *org-text* nil :start start :end end)
      (org-colour s e (case (char *org-text* s)
                        (#\S :org-scheduled-keyword)
                        (#\D :org-deadline-keyword)
                        (t :org-special-keyword))))
    (cl-ppcre:do-matches (s e *org-one-timestamp-scanner* *org-text* nil :start start :end end)
      (org-colour s e :org-date))))

(defun org-fontify-table (node)
  "A table: its rows in :org-table, its formulas in :org-formula."
  (let ((rows-end (or (org-node-contents-end node) (org-content-end node))))
    (org-colour (org-node-post-affiliated node) rows-end :org-table)
    (when (< rows-end (org-content-end node))
      (org-colour rows-end (org-content-end node) :org-formula))))

(defun org-fontify-footnote-definition (node)
  "A footnote definition: its [fn:LABEL] in :org-footnote."
  (let* ((start (org-node-post-affiliated node))
         (close (position #\] *org-text* :start start :end (string-line-end *org-text* start))))
    (when close (org-colour start (1+ close) :org-footnote))))

(defun org-state-note-p (item)
  "True when ITEM, a list item, notes a change of a task's state, as a task's
log keeps it: - State \"DONE\" from \"TODO\" [2026-10-01 Thu 18:00]."
  (let* ((text *org-text*)
         (start (org-node-begin item))
         (end (string-line-end text start))
         (at (or (position-if-not #'space-or-tab-char-p text :start start :end end) end))
         (mark "- State \""))
    (tuatara.text:string-at-p mark text at end)))

(defun org-fontify-item (node)
  "An item: its checkbox in :org-checkbox, a description's term in :org-list-dt."
  (let* ((start (org-node-begin node))
         (end (string-line-end *org-text* start))
         (after-bullet (org-item-after-bullet node *org-text*)))
    (when (org-property node :checkbox)
      (let ((at (search "[" *org-text* :start2 after-bullet :end2 end)))
        (when at (org-colour at (+ at 3) :org-checkbox))))
    (let ((separator (search " ::" *org-text* :start2 after-bullet :end2 end)))
      (when (and separator (org-property node :tag))
        (org-colour (or (and (org-property node :checkbox)
                             (let ((c (search "]" *org-text* :start2 after-bullet :end2 end))) (and c (+ c 2))))
                        after-bullet)
                    separator :org-list-dt)))))

(defun org-fontify-object (node)
  "An object in text: its face, over the whole of it."
  (let ((face (case (org-node-type node)
                (bold :org-bold) (italic :org-italic) (underline :org-underline)
                (code :org-code) (verbatim :org-verbatim)
                ((link radio-target) :org-link) (timestamp :org-date)
                ((latex-fragment entity) :org-latex-and-related)
                (macro :org-macro) (target :org-target)
                (footnote-reference :org-footnote) (citation :org-cite)
                (statistics-cookie :org-checkbox)
                ((inline-src-block inline-babel-call) :org-code)
                (export-snippet :org-meta-line))))
    (when face
      (org-colour (org-node-begin node) (org-node-written-end node) face))
    ;; what a call shows, between its parentheses, as a link's label shows
    (when (and (eq face :org-macro) (org-property node :args))
      (let ((open (+ (org-node-begin node) 3 (length (org-property node :key)) 1))
            (close (- (org-node-end node) (org-node-post-blank node) 4)))
        (when (< open close)
          (org-colour open close :org-macro-text))))))

(defmethod mode-own-colouring ((mode org-mode))
  "Org mode's colouring is its own, made from its parse."
  'org-mode)

(defun org-view-colours (buffer view first last style-level)
  "The colours of the Org text of BUFFER from octet FIRST below LAST, within
the part VIEW (an ORG-VIEW) knows, in the style STYLE-LEVEL (NIL rich, else
the sparse style's level): a list of lists of (START END FACE) in octets, in
order, code in its language's colours as a list after them when the parse is
of the text as it is now. The answer is kept, the last *COLOURS-KEPT* for each
buffer, and given again while the text, its parse, the range, the style, the
indented view and the settings colouring it are as they were; it is not
copied, so nothing may change it."
  (let ((key (list (org-view-tree view) (org-view-from view) (org-view-to view) (org-view-current view)
                   (tuatara.buffer:buffer-version buffer) first last style-level *sparse-levels*
                   (org-indented-p buffer) *org-bullets* *org-hide-leading-stars* *org-todo-keyword-faces*
                   (setting-in-force '*org-src-languages*)
                   (car tuatara.syntax:*rules-generation*))))
    (tuatara.syntax:keep-lately
     key
     (let* ((rope (tuatara.buffer:buffer-text buffer))
            (text (org-view-text view))
            (from (max first (org-view-from view)))
            (to (min last (tuatara.text:rope-octet-length rope) (org-view-to view)))
            (*org-buffer* buffer)
            (*org-colouring-level* style-level)
            (*org-text* text)
            (*org-view* view)
            (*org-ranges* '())
            (*org-src-blocks* '())
            ;; a parse of the text before a change, kept while the new one is made, is not past its end
            (*org-shown* (cons (min (length text) (org-view-char buffer view from))
                               (min (length text) (org-view-char buffer view to)))))
       (org-fontify (org-view-tree view))
       (let ((ranges (nreverse *org-ranges*)))
         (if (and *org-src-blocks* (not (eql style-level 0)) (org-view-current view))
             (multiple-value-bind (code whole) (org-src-cached-highlights buffer rope from to)
               ;; code coloured before the program parsing it was running is not kept
               (if whole
                   (list ranges code)
                   (return-from org-view-colours (list ranges code))))
             (list ranges))))
     (tuatara.buffer:buffer-local buffer 'org-colours))))

(defmethod mode-syntax-highlights ((mode org-mode) buffer rows)
  "The colours of the Org text of BUFFER in ROWS, the rows shown, from the
parses of the parts of it they show (ORG-VIEWS)."
  (let ((rope (tuatara.buffer:buffer-text buffer))
        (style-level (multiple-value-bind (style level) (colouring-rule mode)
                       (case style (:rich nil) (:none 0) (t level)))))
    (when (and (plusp (length rows)) (tuatara.text:rope-indexed-p rope))
      ;; only the text the rows show: what a fold or a search filter hides between them is not looked at
      (loop with bytes = (tuatara.text:rope-octet-length rope)
            for (first . last) in (tuatara.display:shown-ranges rows :buffer buffer)
            append (loop for view in (org-views buffer first (min last bytes))
                         append (org-view-colours buffer view first last style-level))))))

(defun org-src-cached-highlights (buffer rope first last)
  "ORG-SRC-HIGHLIGHTS for *ORG-SRC-BLOCKS* of BUFFER from octet FIRST below
LAST, kept and given again while the text, the range, the blocks, the rules
compiled and the code worked on in the background are as they were; the
last eight ranges asked for are kept, but not those made before the program
parsing the code was running. True as a second value when the colours are
kept and no code is being parsed or coloured in the background, so that
they are final."
  (let ((version (tuatara.buffer:buffer-version buffer))
        (whole t))
    (multiple-value-bind (ranges later)
        (flet ((colours (round)
                 (setf whole t)
                 (block made
                   (tuatara.syntax:keep-lately
                    (list version first last *org-src-blocks* (car tuatara.syntax:*rules-generation*) round)
                    (multiple-value-bind (ranges complete) (org-src-highlights buffer rope *org-src-blocks* first last)
                      (unless complete
                        (setf whole nil)
                        (return-from made ranges))
                      ranges)
                    (tuatara.buffer:buffer-local buffer 'org-src-colours)
                    :most 8))))
          (declare (dynamic-extent #'colours))
          (tuatara.syntax:call-with-injections-kept buffer version #'colours))
      (values ranges (and whole (not later))))))
