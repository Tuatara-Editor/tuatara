;;;; lisp/search/look-alikes.lisp --- The places that look like what is searched for and that a search does not find.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-s l asks for a pattern, as every question that takes one does, and
;;;; lists where the text would match it but for odd spaces, invisible
;;;; characters, how letters with marks are written, or letters drawn alike
;;;; (TUATARA.SYNTAX:LOOK-ALIKE-PLACES), each with its line and the characters
;;;; that differ by name. The search is a job of the buffer (WORK-LATER).

(in-package #:tuatara.defaults)

(defparameter *look-alikes-most* 2000
  "The most places \\[search-look-alikes] lists; how many there are in all is
said.")

(defparameter *look-alikes-line* 160
  "The most characters of a line that the list of look-alikes shows, the place
in the middle of them when the line is longer.")

(define-record (look-alike (:constructor make-look-alike (buffer anchor line text differs part)) (:copier nil))
  "A place that looks like what was searched for (\\[search-look-alikes]), as
the list shows it."
  (buffer nil :read-only t :documentation "The buffer a LOOK-ALIKE is in.")
  (anchor nil :read-only t :documentation "Where in its buffer a LOOK-ALIKE begins, kept as the text changes.")
  (line 0 :type fixnum :read-only t :documentation "The line, from 0, a LOOK-ALIKE begins on.")
  (text "" :type string :read-only t :documentation "The line of a LOOK-ALIKE, or the part around it.")
  (differs "" :type string :read-only t :documentation "The characters a LOOK-ALIKE differs in, in words.")
  (part nil :read-only t :documentation "True when the search finds a part of a LOOK-ALIKE."))

(define-major-mode look-alikes-mode special-mode
  "The places that look like what was searched for and that a search for it does
not find, or finds only in part, as \\[search-look-alikes] lists them: the
number and text of the line, invisible characters shown as their codes, and
under it the characters that differ, each with its code point and name.
\\<look-alikes-mode>\\[list-visit] goes to the place in another window,
\\[list-visit-other] shows it there, the list staying selected, and
\\[quit-window] closes the list."
  :lighter "Look-alikes" :interactive nil)

(defmethod list-entry-noun ((mode look-alikes-mode))
  "A place."
  "place")

(defmethod visit-entry ((mode look-alikes-mode) list place other)
  "Go to PLACE in another window, or with OTHER show it there."
  (declare (ignore list))
  (let* ((buffer (look-alike-buffer place))
         (position (and (live-buffer-p buffer) (anchor-in buffer (look-alike-anchor place)))))
    (if position
        (keeping-list-selected other (lambda () (show-buffer-position buffer position :other t)))
        (message "Its buffer is gone"))))

(defun differing-words (characters)
  "CHARACTERS, those a place differs in, in words: each itself, or its code when
it draws nothing, with its code point and Unicode name."
  (if characters
      (format nil "~{~a~^, ~}"
              (mapcar (lambda (char)
                        (let ((label (code-point-label char)) (name (unicode-name char)))
                          (format nil "~@[~a ~]~a~@[ ~a~]"
                                  (unless (or (tuatara.display:invisible-code-p (char-code char))
                                              (tuatara.text:raw-byte-code-p (char-code char))
                                              (sb-unicode:whitespace-p char)
                                              (member (sb-unicode:general-category char) '(:mn :me :cc)))
                                    char)
                                  label (and (plusp (length name)) name))))
                      characters))
      "written alike: it lacks an invisible character of the pattern, or what is around it differs"))

(defun line-around (rope start end)
  "The line of ROPE holding START as the list of look-alikes shows it, invisible
characters as their codes: a part of it around START when it is longer than
*LOOK-ALIKES-LINE*. END is where the place that begins at START ends. No more of
the line is read than may be shown."
  (let* ((reach (* 4 *look-alikes-line*))
         (low (max 0 (- start (floor reach 2))))
         (before (tuatara.text:rope-find-line-end-backward rope :start low :end start))
         (from (if before (1+ before) (tuatara.text:rope-char-start rope low)))
         (high (min (tuatara.text:rope-octet-length rope) (+ (max start (min end (+ start reach))) reach)))
         (to (or (tuatara.text:rope-find-line-end rope :start start :end high)
                 (tuatara.text:rope-char-start rope high)))
         (head (tuatara.text:rope-string rope :start from :end start))
         (rest (tuatara.text:rope-string rope :start start :end (max start to)))
         (kept (max 0 (- (length head) (floor *look-alikes-line* 3)))))
    (when (<= (+ (length head) (length rest)) *look-alikes-line*) (setf kept 0))
    (let ((most (- *look-alikes-line* (- (length head) kept))))
      (format nil "~:[~;…~]~a~:[~;…~]"
              (or (plusp kept) (and (null before) (plusp from)))
              (escape-controls (string-left-trim '(#\Space #\Tab)
                                                 (concatenate 'string (subseq head kept)
                                                              (subseq rest 0 (min most (length rest))))))
              (> (length rest) most)))))

(defun matcher-collector (matcher rope bound)
  "What gives the matches of MATCHER in ROPE a few at a time, the text past BOUND
not seen (TUATARA.SYNTAX:MATCHES-COLLECTOR)."
  (tuatara.syntax:matches-collector
   (lambda (take start end)
     (declare (type function take))
     (map-matcher-matches (lambda (s e m g) (declare (ignore m g)) (funcall take s e))
                          rope matcher start end :bound bound))))

(defun look-for-look-alikes (buffer version start end text regex matcher)
  "Look in the text of BUFFER at VERSION from START below END for what looks like
TEXT, a regular expression when REGEX is true, MATCHER finding what is written
as TEXT has it. Called on a thread of the job's own. Three values: the places
listed, each a LOOK-ALIKE; how many there are in all; and words for what was not
looked for, a list."
  (let* ((rope (tuatara.text:version-rope version))
         (tuatara.syntax:*scan-cut-short* (list nil :quiet))
         (pattern (tuatara.syntax:compile-look-alikes (pattern-regex text regex) (matcher-fold matcher) (length text)))
         (cancel (tuatara.runtime:current-job-cancel)))
    (multiple-value-bind (places total unsure joined cuts)
        (tuatara.syntax:look-alike-places
         rope pattern
         (matcher-collector matcher rope end)
         :start start :end end :most *look-alikes-most* :threads (sort-workers nil)
         :stop (lambda () (car cancel)))
      (values (loop for (s e part) in places
                    collect (make-look-alike
                             buffer (tuatara.text:make-anchor version s) (tuatara.text:byte->line rope s)
                             (line-around rope s e)
                             (differing-words
                              (tuatara.syntax:look-alike-differences
                               pattern
                               (tuatara.text:rope-string
                                rope :start s :end (tuatara.text:rope-char-start rope (min e (+ s 4096))))
                               (and (not regex) text)))
                             part))
              (if (numberp total) total 0)
              (append (tuatara.syntax:look-alike-pattern-as-written pattern)
                      (and unsure (plusp unsure)
                           (list (format nil "~:d place~:p of nothing but letters drawn like digits" unsure)))
                      (and joined (plusp joined)
                           (list (format nil "~:d character~:p for two letters (ﬁ, ß) across a set, a group, a repeat, ~
                                              a lookahead or a long row"
                                         joined)))
                      (and cuts
                           (list (format nil "~:d stretch~:*~[es~;~:;es~] where the pattern takes too long, ~
                                              the first on line ~:d"
                                         (length cuts)
                                         (user-count-number (tuatara.text:byte->line rope (first cuts)) :line))))
                      (let ((short (longest-match-words (car tuatara.syntax:*scan-cut-short*))))
                        (and short (list short))))))))

(defun as-written-words (as-written)
  "Words for AS-WRITTEN, what of a pattern look-alikes were not looked for and
what of the text is not listed; NIL when there is none."
  (and as-written (format nil "Look-alikes left out: ~{~a~^; ~}" as-written)))

(defun list-look-alikes (buffer words places total as-written select)
  "List PLACES, the first of TOTAL that look like WORDS in BUFFER, in a buffer of
their own, shown in another window and selected when SELECT, with AS-WRITTEN,
what was not looked for."
  (let ((list (buffer-in-mode "*Look-alikes*" 'look-alikes-mode))
        (head (list (format nil "~a: ~:d place~:p like ~a that a search for it does not find, ~
                                 or finds only in part~@[, the first ~:d listed~]~%"
                            (escape-controls (tuatara.buffer:buffer-name buffer)) total words
                            (and (< (length places) total) (length places))))))
    (tuatara.io:keep-text-as list buffer)
    (when as-written (setf head (append head (list (format nil "~a~%" (as-written-words as-written))))))
    (render-pieces list
                   (append head (list (string #\Newline))
                           (loop for place in places
                                 collect (format nil "~:d: ~a~%" (user-count-number (look-alike-line place) :line)
                                                 (look-alike-text place))
                                 collect (format nil "    ~a~:[~;; found in part~]~%" (look-alike-differs place)
                                                 (look-alike-part place))))
                   :entries (coerce (loop for place in places collect place collect nil) 'simple-vector)
                   :first-line (1+ (length head)) :point :first-entry)
    (if select (pop-to-buffer list) (display-buffer list))
    (message "~:d place~:p like ~a listed in *Look-alikes*" (length places) words)))

(define-command search-look-alikes (:cursors :once)
  "List the places of the buffer that look like what is searched for and that a
search for it does not find, or finds only in part, as
\\[regex-search-forward] finds only what is written as the pattern is. Asked for
as a regular expression; \\<pattern>\\[search-toggle-regex] switches to literal
text. Listed are places that would match but for:
- a no-break space or another odd space where a space is looked for, or the
  other way round, but not a tab, which \\s finds;
- invisible characters: a soft hyphen, the zero-width ones, the byte-order mark,
  the marks that set the direction of text, the variation selectors;
- a letter with an accent or other mark written in one character or as the letter
  and its marks;
- two letters written as one character: the ligature of f and i, ß for ss, œ, æ,
  the ellipsis for three dots;
- a letter that is drawn like another: Cyrillic, Greek, full-width and
  mathematical letters for Latin ones and for each other, such letters for the
  digits 0, 3 and 6, other hyphens and dashes, apostrophes, quotation marks and
  slashes, but not a Latin O for 0 or l for 1. Where case is ignored, like either
  case of the letter.
The list gives each place's line and, by name and code point, the characters
that differ, and whether the search finds a part of it;
\\<look-alikes-mode>\\[list-visit] goes to the place. The table of letters drawn
alike is a small one, so a place not listed may still hold others.

A place counts as found when one match of the search holds all of it that can be
seen: where ID \\d+ stops at ID 12 as a zero-width space stands before the 34, the
place is listed. A match that begins behind an invisible character, as the dot
finds the letter after one, holds it too.

In a regular expression this holds for its letters, its sets ([a-z]), \\s and
\\d. The dot, a set turned round ([^a], \\S) and .{4} count the characters seen,
those invisible not among them; each place begins where the last ended, or where
the match of the search that holds it ends. Look for the word itself, without a
dot or a count beside it, when a disguised one must not be missed. \\b stands
where a word begins or ends as it is seen, whatever invisible character is
there. A letter drawn like a digit counts for one of a set or \\d where a digit
stands in the same place, so that the words of a Russian text are not listed as
numbers. Said above the list when it left something out: a back-reference, a
lookbehind, a negative lookahead, a condition, a named pattern ([[:ipv4:]]) and
a character property (\\p{L}), all taken as written; how many characters for two
letters the text has that would stand across a set, a group, a repeat, a
lookahead's edge or a long row of such letters; how many places are nothing but
letters drawn like digits; and how many stretches were passed over, as the
pattern took more than two seconds on a line or a part of a long one. A pattern
longer than 4,000 characters is not looked for, which is said, nor one too large
once all that looks like it is written out. A place that begins or ends inside a
character for two letters is listed with the whole of it.

The whole buffer is searched, the lines search filters hide too, or the part it
is narrowed to. It goes on in the background (\\[stop-job] stops it); the first
2,000 places are listed and the rest counted. Nothing is changed."
  (let ((buffer (current-buffer)))
    (when (tuatara.display:hex-view-p buffer) (refuse "No look-alikes in the hex view"))
    (multiple-value-bind (text regex) (read-pattern "look-alikes of")
      (when (zerop (length text)) (refuse "Nothing to look for"))
      (let ((matcher (make-pattern-matcher text :regex regex))
            (words (tuatara.display:shorten-told (escape-controls text) 40))
            (version (tuatara.buffer:buffer-version buffer))
            (within t))
        (multiple-value-bind (start end) (tuatara.buffer:buffer-bounds buffer)
          (take-in-soon
           (work-later buffer (format nil "looking for look-alikes of ~a" words)
                       (lambda ()
                         (multiple-value-list
                          (look-for-look-alikes buffer version start end text regex matcher)))
                       (lambda (found)
                         (destructuring-bind (places total as-written) found
                           (if places
                               (list-look-alikes buffer words places total as-written within)
                               (message "Nothing looks like ~a that a search for it does not find~@[. ~a~]"
                                        words (as-written-words as-written))))))
           *sort-wait* "Looking for look-alikes" "the list comes when it is done"))
        (setf within nil)))))

(defun install-look-alikes ()
  "Give the list of look-alikes the keys of a list whose entries are opened."
  (entry-list-keys 'look-alikes-mode "the list of look-alikes (\\[search-look-alikes])"))
