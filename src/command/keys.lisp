;;;; src/command/keys.lisp --- Keys named in text: \[command] and the rest.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Documentation, help and messages name a command's keys as \[COMMAND], and
;;;; are shown with the keys that run it at the time, so that a key bound anew
;;;; is the one they name. The keys written in are marked, so that wherever
;;;; the text goes afterwards (put together with more by FORMAT, cut to a
;;;; sentence, wrapped) the places that show it can take the marks out and
;;;; colour the keys.

(in-package #:tuatara.command)

(defvar *text-spans* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The coloured parts of texts UNMARK-KEYS made, by text: each a list of
(START END FACE) in characters.")

(defun text-spans (text)
  "The coloured parts UNMARK-KEYS found in TEXT, each (START END FACE) in
characters; NIL for any other text."
  (and (stringp text) (values (gethash text *text-spans*))))

(defun unmark-keys (text &optional (face :help-key-binding))
  "TEXT without the marks SUBSTITUTE-COMMAND-KEYS puts round keys, and as a
second value the parts that were keys, each (START END FACE) in characters of
the text returned, FACE being :HELP-KEY-BINDING unless given; those are kept
for the text returned (TEXT-SPANS). TEXT itself when it has no marks."
  (if (or (not (stringp text)) (not (find-if #'key-mark-p text)))
      (values text (text-spans text))
      (let ((out (make-string-output-stream)) (spans '()) (position 0) (open nil))
        (loop for c across text
              do (cond ((char= c +key-open+) (setf open position))
                       ((char= c +key-close+)
                        (when (and open (< open position)) (push (list open position face) spans))
                        (setf open nil))
                       (t (write-char c out) (incf position))))
        ;; a key cut short, by a sentence cut or a line's end, goes on to the end
        (when (and open (< open position)) (push (list open position face) spans))
        (let ((plain (get-output-stream-string out)) (spans (nreverse spans)))
          (setf (gethash plain *text-spans*) spans)
          (values plain spans)))))

(defun mark-key (text)
  "TEXT between the marks of a key written into a text (SUBSTITUTE-COMMAND-KEYS),
the editor's own (MARKED-TEXT-P)."
  (note-marked-text (concatenate 'string (string +key-open+) text (string +key-close+))))

;;; Whose marks are read

(defvar *marked-texts* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The texts the editor wrote keys into itself (MARKED-TEXT-P), as keys.")

(defun note-marked-text (text)
  "Note TEXT as one the editor wrote keys into itself (MARKED-TEXT-P), when it
has any. TEXT."
  (when (and (stringp text) (find-if #'key-mark-p text))
    (setf (gethash text *marked-texts*) t))
  text)

(defun marked-text-p (text)
  "True when TEXT is a string the editor wrote keys into itself
\(SUBSTITUTE-COMMAND-KEYS with :MARKS, FORMAT-WITH-KEYS, MARK-KEY), so that
FORMAT-WITH-KEYS, given it as an argument, keeps its keys. The marks in any
other argument, a file's name or text from elsewhere, are written as their
code there (ESCAPE-KEY-MARKS). A text made from such a text (by a stream, by
CONCATENATE) is another text, not noted."
  (and (stringp text) (values (gethash text *marked-texts*))))

(defun marks-traded (text &key into from)
  "TEXT with each mark of a key in it written as its code, <FDD0> or <FDD1>,
or made the characters INTO gives, (OPEN . CLOSE); and the characters FROM
gives, (OPEN . CLOSE), made the marks of a key. TEXT itself when it holds none
of these. Complexity: O(length of TEXT)."
  (flet ((traded-p (c)
           (or (key-mark-p c) (and from (or (char= c (car from)) (char= c (cdr from)))))))
    (if (not (find-if #'traded-p text))
        text
        (with-output-to-string (out)
          (loop for c across text
                do (cond ((and from (char= c (car from))) (write-char +key-open+ out))
                         ((and from (char= c (cdr from))) (write-char +key-close+ out))
                         ((not (key-mark-p c)) (write-char c out))
                         (into (write-char (if (char= c +key-open+) (car into) (cdr into)) out))
                         (t (write-string (tuatara.display:invisible-code-display (char-code c)) out))))))))

(defun escape-key-marks (text)
  "TEXT, a string from elsewhere (a file's name or words, what a program or a
server says), with each mark of a key in it written as its code, <FDD0> or
<FDD1>, so that no part of it is read as a key where help, a list or a message
shows the keys written into a text, and every character it has is shown; TEXT
itself when it has none. Complexity: O(length of TEXT)."
  (marks-traded text))

;;; Finding a command's keys

(defgeneric host-key-keymaps (host)
  (:documentation "The keymaps \\=\\[COMMAND] looks in, in order, when the text has not named
one with \\=\\<KEYMAP> (or after that one): the global keymap, then the NORMAL
state's keymap; on the core's own host, the editor's global keymap alone.")
  (:method ((host tuatara.runtime:host))
    (and *editor* (list (editor-global-keymap *editor*)))))

(defgeneric host-keymap-named (host name)
  (:documentation "The keymap \\=\\<NAME> and \\=\\{NAME} mean, NAME a string, or NIL when
there is none, as on the core's own host always.")
  (:method ((host tuatara.runtime:host) name)
    (declare (ignore name))
    nil))

(defun key-keymaps (keymap)
  "Where \\=\\[COMMAND] looks for COMMAND's keys: KEYMAP first when the text
named one, then the keymaps of HOST-KEY-KEYMAPS."
  (let ((standard (host-key-keymaps tuatara.runtime:*host*)))
    (if keymap (cons keymap (remove keymap standard)) standard)))

(defun key-description< (a b)
  "True when the key description A (C-x C-f) is named before B where a command
has both: the fewer keys first, then the shorter to read, then by name."
  (let ((na (count #\Space a)) (nb (count #\Space b)))
    (or (< na nb)
        (and (= na nb) (< (length a) (length b)))
        (and (= na nb) (= (length a) (length b)) (string< a b)))))

(defun command-key (command keymaps)
  "The keys that run COMMAND in the first of KEYMAPS that has any, as a key
description (C-x C-f), the first by KEY-DESCRIPTION<; NIL when none has."
  (dolist (map keymaps nil)
    (let ((keys (where-is command (list map))))
      (when keys
        (return (first (sort (copy-list keys) #'key-description<)))))))

(defun keymap-summary (keymap)
  "KEYMAP's keys, each on a line with the command it runs, keys marked."
  (let ((lines '()))
    (map-keymap-bindings (lambda (keys command)
                           (push (cons (tuatara.frontend:key-sequence-description keys) command) lines))
                         (list keymap))
    (let* ((lines (sort lines #'string< :key #'car))
           (width (reduce #'max lines :key (lambda (l) (length (car l))) :initial-value 0)))
      (format nil "~:{~a~va~(~a~)~%~}"
              (mapcar (lambda (l) (list (mark-key (car l)) (+ 2 (- width (length (car l)))) "" (cdr l)))
                      lines)))))

;;; The text

(defun valid-key-text-p (text)
  "True when TEXT is a key sequence (C-x C-f, RET, <f5>), or M-x and a
command's name."
  (or (and (> (length text) 4) (string= "M-x " text :end2 4))
      (and (plusp (length text))
           (handler-case (progn (tuatara.frontend:parse-key-sequence text) t)
             (simple-error () nil)))))

(defvar *substituted-texts* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "What SUBSTITUTE-COMMAND-KEYS gave lately, by the text it was given: for each
a list of (STAMP KEYMAPS MARKS FOR-FORMAT RESULT), STAMP saying how the
keymaps and the commands were then.")

(defun escape-format-tildes (text)
  "TEXT with each ~ doubled, to be written as it is by FORMAT as part of a
control string."
  (cl-ppcre:regex-replace-all "~" text "~~"))

(defun keys-to-write-p (string)
  "True when STRING is a text WRITE-COMMAND-KEYS changes: one naming keys (a
backslash in it), or holding a mark of a key the editor did not write
\(MARKED-TEXT-P). Complexity: O(length of STRING)."
  (and (stringp string)
       (or (find #\\ string)
           (and (find-if #'key-mark-p string) (not (marked-text-p string))))
       t))

(defun substitute-command-keys (string &key keymap marks for-format)
  "STRING with keys written in, as WRITE-COMMAND-KEYS writes them (which see
for KEYMAP, MARKS and FOR-FORMAT): worked out once for a text while the
keymaps and the commands stay as they are, and given again after that.
Complexity: O(1) for a text done before, else that of WRITE-COMMAND-KEYS."
  (if (not (keys-to-write-p string))
      string
      (let ((stamp (cons *keymaps-generation* (hash-table-count *commands*)))
            (keymaps (key-keymaps keymap))
            (marks (and marks t))
            (for-format (and for-format t))
            (done (gethash string *substituted-texts*)))
        (or (fifth (find-if (lambda (entry)
                              (and (equal (first entry) stamp) (equal (second entry) keymaps)
                                   (eq (third entry) marks) (eq (fourth entry) for-format)))
                            done))
            (let ((result (write-command-keys string :keymap keymap :marks marks :for-format for-format)))
              (setf (gethash string *substituted-texts*)
                    (cons (list stamp keymaps marks for-format result)
                          (loop for entry in done
                                for i below 3
                                when (equal (first entry) stamp) collect entry)))
              result)))))

(defun write-command-keys (string &key keymap marks for-format)
  "STRING with keys written in. \\=\\[COMMAND] becomes the keys that run
COMMAND, or M-x COMMAND where none do, looked for in the keymap \\=\\<KEYMAP>
named last before it, then in the global keymap and the NORMAL state's keymap
\(a major mode's keys only where its keymap is named, as \\=\\<buffers-mode>).
\\=\\{KEYMAP} becomes a list of KEYMAP's keys and the commands they run.
\\=\\`KEYS' becomes KEYS. \\=\\= keeps the character after it as it is.
KEYMAP, when given, is where to look before any \\=\\<KEYMAP>.
With MARKS the keys come between marks for UNMARK-KEYS, which the places that
show text take out, colouring the keys. Without it, the text comes plain, its
keys' parts kept for it (TEXT-SPANS). With FOR-FORMAT a ~ in what is written
in is doubled, STRING being a control string for FORMAT.
A mark of a key in STRING is a character of it, written as its code, <FDD0> or
<FDD1> (ESCAPE-KEY-MARKS), unless STRING is a text the editor wrote keys into
itself (MARKED-TEXT-P), whose keys stay keys."
  (if (not (keys-to-write-p string))
      string
      (let ((out (make-string-output-stream)) (i 0) (n (length string)) (map keymap)
            (own (marked-text-p string)))
        (flet ((put-key (text)
                 (write-char +key-open+ out)
                 (write-string (if for-format (escape-format-tildes text) text) out)
                 (write-char +key-close+ out))
               (closing (char start)
                 (position char string :start start)))
          (loop while (< i n)
                do (let ((c (char string i))
                         (next (and (< (1+ i) n) (char string (1+ i)))))
                     (cond ((key-mark-p c)
                            (if own
                                (write-char c out)
                                (write-string (tuatara.display:invisible-code-display (char-code c)) out))
                            (incf i))
                           ((not (and (char= c #\\) next (find next "=[<{`")))
                            (write-char c out) (incf i))
                           ;; \= keeps the next character as it is
                           ((char= next #\=)
                            (when (< (+ i 2) n) (write-char (char string (+ i 2)) out))
                            (incf i 3))
                           ((char= next #\[)
                            (let ((close (closing #\] (+ i 2))))
                              (if (null close)
                                  (progn (write-char c out) (incf i))
                                  (let* ((name (subseq string (+ i 2) close))
                                         (command (command-symbol name))
                                         (key (and command (command-key command (key-keymaps map)))))
                                    (put-key (or key (format nil "M-x ~(~a~)" name)))
                                    (setf i (1+ close))))))
                           ((or (char= next #\<) (char= next #\{))
                            (let ((close (closing (if (char= next #\<) #\> #\}) (+ i 2))))
                              (if (null close)
                                  (progn (write-char c out) (incf i))
                                  (let ((named (host-keymap-named tuatara.runtime:*host*
                                                                  (subseq string (+ i 2) close))))
                                    (if (char= next #\<)
                                        (setf map named)
                                        (when named
                                          (let ((summary (keymap-summary named)))
                                            (write-string (if for-format (escape-format-tildes summary) summary) out))))
                                    (setf i (1+ close))))))
                           ;; \`KEYS'
                           (t
                            (let ((close (closing #\' (+ i 2))))
                              (if (and close (valid-key-text-p (subseq string (+ i 2) close)))
                                  (progn (put-key (subseq string (+ i 2) close))
                                         (setf i (1+ close)))
                                  (progn (write-char c out) (incf i))))))))
          (let ((text (get-output-stream-string out)))
            (if marks (note-marked-text text) (values (unmark-keys text))))))))
