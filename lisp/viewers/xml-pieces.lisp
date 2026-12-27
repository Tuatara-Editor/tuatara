;;;; lisp/viewers/xml-pieces.lisp --- What of a piece of XML its report does not show.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; XML read as a tree loses what is in no element: comments, instructions, a
;;;; document type, text between elements that take none, what stands after the
;;;; end. MAP-REPORT-XML-PIECES goes through all of it, and XML-RESIDUE takes away
;;;; what the report shows and what the format needs, and gives the rest, so that
;;;; it can be told (LEAVE-WORDS) wherever in the XML it stands.

(in-package #:tuatara.defaults)

(defun map-report-xml-pieces (function text)
  "Call FUNCTION with each piece of TEXT, XML, as TUATARA.TEXT:MAP-XML-PIECES does,
as far as the report being made may cost more (REPORT-SPENT-P)."
  (let ((count 0))
    (block nil
      (tuatara.text:map-xml-pieces (lambda (kind start end)
                                     (when (and (zerop (mod (incf count) 256)) (report-spent-p 256)) (return))
                                     (funcall function kind start end))
                                   text))))

(defun xml-piece-text (text kind start end)
  "The words of the piece of XML TEXT of KIND from START below END, as MAP-XML-PIECES
gives it, without the marks around it, its entities read where it has any."
  (flet ((within (opening closing)
           (let ((from (min end (+ start opening)))) (subseq text from (max from (- end closing))))))
    (ecase kind
      (:text (tuatara.text:xml-text-value (within 0 0)))
      (:cdata (within 9 3))
      (:comment (within 4 3))
      (:instruction (within 2 2))
      (:declaration (within 2 1))
      ((:tag :end-tag) (within 1 1)))))

(defparameter *xml-blanks* '(#\Space #\Tab #\Newline #\Return)
  "The characters XML takes as white space: a space, a tab, a newline and a carriage return, no other.")

(defun xml-blank-p (text)
  "True when TEXT is empty or blanks alone."
  (every (lambda (c) (member c *xml-blanks*)) text))

(defun xml-trimmed (text)
  "TEXT without the blanks around it, its first 2,001 characters: what of a text two of them are compared by."
  (let ((text (string-trim *xml-blanks* text)))
    (if (> (length text) 2001) (subseq text 0 2001) text)))

(defparameter *xml-most-attributes* 10000
  "The most attributes of one tag taken apart: what stands after them is told as it is.")

(defun xml-tag-parts (text start end)
  "The name of the tag of XML TEXT from START below END, its attributes, each
\(NAME . VALUE) with the entities read, *XML-MOST-ATTRIBUTES* at most, and what in
it is neither, a string."
  (let* ((inside (string-right-trim "/" (xml-piece-text text :tag start end)))
         (space (or (position-if (lambda (c) (member c *xml-blanks*)) inside) (length inside)))
         (attributes '()) (at space) (count 0)
         (rest (with-output-to-string (rest)
                 (cl-ppcre:do-scans (from to starts ends "([^\\s=\"']+)\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)')" inside
                                     nil :start space)
                   (when (> (incf count) *xml-most-attributes*) (return))
                   (write-string inside rest :start at :end from)
                   (let ((value (if (aref starts 1) 1 2)))
                     (push (cons (subseq inside (aref starts 0) (aref ends 0))
                                 (tuatara.text:xml-text-value (subseq inside (aref starts value) (aref ends value))))
                           attributes))
                   (setf at to))
                 (write-string inside rest :start at))))
    (values (subseq inside 0 space) (nreverse attributes) (string-trim *xml-blanks* rest))))

(defparameter *xml-most-left* 10000
  "The most pieces of one XML told of each on its own: those after them are told as one stretch.")

(defun leave-of-xml (left start end name words)
  "Add to LEFT, a cons (COUNT . PIECES), the piece from START below END, NAME what
it is and WORDS what it says; past *XML-MOST-LEFT* the last is made to reach to END."
  (cond ((< (car left) *xml-most-left*) (incf (car left)) (push (list start end name words) (cdr left)))
        (t (let ((last (second left)))
             (setf (second last) (max end (second last)) (third last) "what stands from here on, in many places")))))

(defparameter *known-instructions*
  (flet ((attribute (name values)
           ;; in quotation marks of either kind
           (format nil "~a=(?:\"~a\"|'~:*~a')" name values)))
    (let ((packet (format nil "xpacket\\s+~a\\s+~a" (attribute "begin" (format nil "(?:~c|ï»¿)?" (code-char #xFEFF)))
                          (attribute "id" "W5M0MpCehiHzreSzNTczkc9d")))
          (octets (attribute "bytes" "\\d{0,9}")) (encoding (attribute "encoding" "(?:UTF|utf)-(?:8|16|32)")))
      (cl-ppcre:create-scanner
       (format nil "^(?:~{~a~^|~})\\s*$"
               (list (format nil "~a(?:\\s+~a)?(?:\\s+~a)?" packet octets encoding)
                     (format nil "~a\\s+~a\\s+~a" packet encoding octets)
                     (format nil "xpacket\\s+~a" (attribute "end" "[rw]"))
                     (format nil "adobe-xap-filters\\s+~a" (attribute "esc" "(?:CR|LF|CRLF)"))
                     (format nil "xml\\s+~a(?:\\s+~a)?(?:\\s+~a)?" (attribute "version" "1\\.[01]")
                             (attribute "encoding" "(?i:utf-8|utf-16|us-ascii|iso-8859-1)")
                             (attribute "standalone" "(?:yes|no)")))))))
  "Matches the instructions XML and XMP themselves write: they say nothing of the file.")

(defun known-instruction-p (words)
  "True when WORDS, what stands within an instruction of XML, are one of *KNOWN-INSTRUCTIONS*."
  (and (< (length words) 400) (cl-ppcre:scan *known-instructions* words) t))

(defun xml-residue (text shown-p known-p)
  "What of the XML TEXT its report does not show, in order, each (START END NAME
WORDS), NAME what it is in words. SHOWN-P is a function of a text (XML-TRIMMED),
true for one the report shows; KNOWN-P one of the name of an element, or of an
attribute and its value, true for what the format needs and that says nothing."
  (let ((residue (list 0)) (run '()))
    (labels ((left (start end name words) (leave-of-xml residue start end name words))
             (blanks (start end)
               ;; rows of blanks that may spell something, in whatever they stand
               (multiple-value-bind (from to) (odd-blanks text start end)
                 (when from (left from to "blanks of several kinds, which may say something" nil))))
             (end-run ()
               ;; the text from one tag to the next is one, whatever comments stand in it
               (when run
                 (unless (funcall shown-p (xml-trimmed (if (rest run)
                                                         (format nil "~{~a~}" (mapcar #'third (reverse run)))
                                                         (third (first run)))))
                   (loop for (start end words) in run
                         unless (xml-blank-p words) do (left start end "text its elements do not call for" words)))
                 (loop for (start end) in run do (blanks start end))
                 (setf run '())))
             (tag (start end)
               (multiple-value-bind (name attributes rest) (xml-tag-parts text start end)
                 (unless (or (funcall known-p name) (funcall shown-p (tuatara.text:xml-unprefixed name)))
                   (left start end "an element with no place there" name))
                 (loop for (attribute . value) in attributes
                       unless (or (funcall known-p attribute value)
                                  (and (funcall shown-p (tuatara.text:xml-unprefixed attribute))
                                       (funcall shown-p (xml-trimmed value))))
                         do (left start end (format nil "the attribute ~a" attribute) value))
                 (when (plusp (length rest)) (left start end "what is no attribute in a tag" rest))
                 (blanks start end))))
      (map-report-xml-pieces
       (lambda (kind start end)
         (ecase kind
           ((:text :cdata) (push (list start end (xml-piece-text text kind start end)) run))
           ((:tag :end-tag) (end-run) (when (eq kind :tag) (tag start end)))
           ((:comment :instruction :declaration)
            (let ((words (xml-piece-text text kind start end)))
              (unless (and (eq kind :instruction) (known-instruction-p words))
                (left start end (ecase kind (:comment "a comment") (:instruction "an instruction")
                                  (:declaration "a document type"))
                      words))))))
       text)
      (end-run))
    (stable-sort (nreverse (cdr residue)) #'< :key #'first)))

(defun leave-words (start end name words)
  "Tell of the octets from START below END of the part being read, NAME in words,
that the report does not show them, and how WORDS, what they say, begin."
  (let ((words (and words (string-trim *xml-blanks* words))))
    (account-for start end :text
                 (format nil "~a~@[, ~s~]" name
                         (and words (subseq words 0 (min 60 (length words))))))))

(defun account-for-xml (text residue places name)
  "Account for the XML TEXT, all of it read but its RESIDUE (XML-RESIDUE), which is
told as left in NAME. PLACES is a function of a list of places in TEXT, rising,
that gives where in the part being read they stand."
  (let* ((marks (sort (remove-duplicates (append (list 0 (length text)) (mapcar #'first residue)
                                                 (mapcar #'second residue)))
                      #'<))
         (at (alexandria:alist-hash-table (mapcar #'cons marks (funcall places marks)))) (reached 0))
    (flet ((place (mark) (gethash mark at)))
      (loop for (start end what words) in residue
            do (when (< reached start) (account-for (place reached) (place start) :read))
               (leave-words (place start) (place end) (format nil "~a in ~a" what name) words)
               (setf reached (max reached end)))
      (account-for (place reached) (place (length text)) :read))))

(defun text-places (text start width)
  "A function of a list of places in TEXT, rising, giving the octets they stand at,
TEXT beginning at the octet START and WIDTH being 1 when it is kept in UTF-8, 2 in
UTF-16, 4 in UTF-32."
  (lambda (marks)
    (let ((at start) (reached 0))
      (loop for mark in marks
            do (loop for i from reached below mark
                     do (let ((code (char-code (char text i))))
                          (incf at (ecase width
                                     (1 (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))
                                     (2 (if (< code #x10000) 2 4))
                                     (4 4)))))
               (setf reached mark)
            collect at))))
