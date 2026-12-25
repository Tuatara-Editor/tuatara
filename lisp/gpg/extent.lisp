;;;; lisp/gpg/extent.lisp --- Whether a file holds one OpenPGP message and nothing besides.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; gpg takes the first message it finds and passes over what stands before,
;;;; after or within it, often without a word: text around an armoured block, a
;;;; header of the armour, octets after the packets. OPENPGP-EXTENT reads the
;;;; packets themselves, nothing decrypted, and tells whether all of a file is
;;;; the message gpg spoke of. Of signed text gpg leaves some out as well, the
;;;; blanks at a line's end or the rest of a long line, though it is shown with
;;;; the rest: UNSIGNED-LINE-WORDS finds such lines.

(in-package #:tuatara.defaults)

(defparameter *openpgp-most-unpacked* (* 64 1024 1024)
  "The most octets the packed text of a signed file is unpacked to when it is
looked at for more than what was signed (OPENPGP-EXTENT).")

(defparameter *openpgp-most-packets* 100000
  "The most packets of a file OPENPGP-EXTENT looks at.")

;;; Packets

(defun openpgp-packet-in (rope at)
  "The OpenPGP packet at octet AT of ROPE, as three values: its tag, where it
ends, and for packed data (tag 8) the parts its body is in, each (START . END);
NIL when no whole packet is there."
  (let* ((size (tuatara.text:rope-octet-length rope))
         (first (tuatara.text:rope-octet rope at))
         (parts '()))
    (flet ((header (from)
             ;; the lengths after the first are read as if the packet's first octet stood before each
             (let ((octets (tuatara.text:rope-octets rope :start from :end (min size (+ from 6)))))
               (setf (aref octets 0) first)
               (multiple-value-bind (tag body length) (tuatara.io:openpgp-packet-header octets 0)
                 (values tag (and body (+ from body)) length)))))
      (multiple-value-bind (tag body length) (header at)
        (flet ((part (end) (when (eql tag 8) (push (cons body end) parts))))
          (loop
            (when (or (null tag) (> body size)) (return nil))
            (let ((end (cond (length (+ body length))
                             ((logbitp 6 first) (+ body (ash 1 (logand 31 (tuatara.text:rope-octet rope (1- body))))))
                             ;; the old form without a length runs to the end
                             (t size))))
              (cond ((> end size) (return nil))
                    ((or length (not (logbitp 6 first)))
                     (part end)
                     (return (values tag end (nreverse parts))))
                    (t (part end)
                       (multiple-value-setq (tag body length) (header (1- end))))))))))))

(defun openpgp-state-after (state tag expecting)
  "Where in a message of the kind EXPECTING a packet of TAG leads from STATE,
which is :START before the first and :DONE or :ALONE where the message may end;
NIL when no such packet stands there."
  (ecase expecting
    (:signature (and (= tag 2) :done))
    (:encrypted (case tag
                  ((1 3) (and (eq state :start) :start))
                  ((18 20) (and (eq state :start) :done))))
    ;; the signers told of before the text and the signatures after it, or the old way all signatures before it;
    ;; within an encryption the text may also stand alone
    ((:signed :content)
     (case tag
       (4 (and (member state '(:start :signers)) :signers))
       (2 (if (eq state :done) :done (and (member state '(:start :signatures)) :signatures)))
       (11 (cond ((member state '(:signers :signatures)) :done)
                 ((and (eq expecting :content) (eq state :start)) :alone)))))))

(defun openpgp-unpacked-extent (rope parts expecting)
  "What OPENPGP-PACKETS-EXTENT tells of the message, EXPECTING its kind, in the
packed data of ROPE that is in PARTS, each (START . END). What was copied or
unpacked for it is wiped, as it may be the text of an encrypted message."
  (let ((size (loop for (start . end) in parts sum (- end start))) (packed nil) (text nil))
    (if (or (zerop size) (> size *openpgp-most-unpacked*) (not (heap-room-p (* 2 *openpgp-most-unpacked*))))
        :unseen
        (unwind-protect
             (let ((around (progn
                             (setf packed (tuatara.text:make-octets size))
                             (loop with at = 0
                                   for (start . end) in parts
                                   do (tuatara.text:rope-copy-into rope start end packed at)
                                      (incf at (- end start)))
                             ;; ZIP is deflated data alone, ZLIB has two octets before it and a checksum of four after
                             (case (aref packed 0) (1 '(1 . 0)) (2 '(3 . 4)))))
                   (end 0))
               (if (null around)
                   :unseen
                   (handler-case
                       (progn
                         (setf (values text end)
                               (tuatara.io:inflate packed :start (min size (car around))
                                                          :limit *openpgp-most-unpacked*))
                         (if (= (+ end (cdr around)) size)
                             (openpgp-packets-extent (tuatara.text:make-rope text) expecting t)
                             :more))
                     (tuatara.io:zip-error () :unseen))))
          (when packed (fill packed 0))
          (when text (fill text 0))))))

(defun openpgp-packets-extent (rope expecting &optional unpacked)
  "What OPENPGP-EXTENT tells of the packets ROPE holds, UNPACKED true for those
of packed data."
  (let ((size (tuatara.text:rope-octet-length rope)) (at 0) (state :start))
    (loop repeat *openpgp-most-packets*
          while (< at size)
          do (multiple-value-bind (tag end parts) (openpgp-packet-in rope at)
               (cond ((null tag) (return-from openpgp-packets-extent :more))
                     ;; a marker, which says nothing
                     ((and (= tag 10) (= (- end at) 5)
                           (equalp (tuatara.text:rope-octets rope :start (+ at 2) :end end) #(80 71 80))))
                     ((and (= tag 8) (member expecting '(:signed :content)) (eq state :start))
                      (return-from openpgp-packets-extent
                        (cond ((< end size) :more)
                              (unpacked :unseen)
                              (t (openpgp-unpacked-extent rope parts expecting)))))
                     ((setf state (openpgp-state-after state tag expecting)))
                     (t (return-from openpgp-packets-extent :more)))
               (setf at end)))
    (cond ((< at size) :unseen)
          ((member state '(:done :alone)) :whole)
          (t :more))))

;;; Lines of signed text gpg does not hash whole

(defparameter *signed-line-reach* 19993
  "The most octets of one line gpg hashes of a file with a signature made in text
mode: it passes over the rest without a word. Of text it clear-signs it cuts
each line there, and the rest is gone from what it writes.")

(defun unsigned-line-kind (length escaped begins ending controls returned kind)
  "What of a line gpg leaves out of what it hashes: :LONG, its end; :ENDING, the
control characters among those it ends in; :ESCAPE, a \"- \" put before it that
is not needed; :BLANKS, the spaces and tabs it ends in and nothing else; NIL
when it hashes it all. The line has LENGTH octets without its line end, BEGINS
the first of them; ESCAPED is true when it begins with \"- \", ENDING how many it
ends in that gpg cuts away, CONTROLS how many of those are no space or tab,
RETURNED true when the last is a carriage return, taken for a part of the line
end. KIND is as UNSIGNED-LINE-WORDS takes it."
  (let* ((escaped (and escaped (eq kind :clear)))
         (blanks (if returned (1- ending) ending))
         (controls (if returned (1- controls) controls))
         (start (if escaped 2 0)))
    (cond ((> (- length start (if returned 1 0)) *signed-line-reach*) :long)
          ((plusp controls) :ending)
          ((and escaped
                (not (tuatara.text:octets-at-p begins "-" 2 (min length (length begins))))
                (not (tuatara.text:octets-at-p begins "From " 2 (min length (length begins)))))
           :escape)
          ((plusp blanks) :blanks))))

(defun unsigned-line-words (rope start end kind)
  "The first line of ROPE's text from START below END that a signature of KIND
does not cover whole, and what of it is left out, in words, with how many more
such lines there are; NIL when every line is covered. KIND is :CLEAR for the
text of a clear-signed message, :PLAIN for text to be clear-signed, and :TEXT
for a file signed in text mode by a signature of its own. What kind of line end
a line has is never signed, and is not told of. The blanks an honest line may
end in, as the \"-- \" before the name in a mail does, are no part of these: a
second value is true when some line ends in blanks that are not signed. For
:PLAIN those are any octets gpg leaves out there, which can be taken away first
\(WITHOUT-LINE-END-BLANKS)."
  (let* ((cut (make-array 256 :element-type 'bit :initial-element 0))
         (begins (tuatara.text:make-octets 7))
         (line 0) (length 0) (ending 0) (controls 0) (last 0) (first nil) (count 0) (blanks nil))
    (declare (type fixnum line length ending controls count) (type (unsigned-byte 8) last))
    (dolist (octet (if (eq kind :text) '(0 13) '(0 9 13 32))) (setf (sbit cut octet) 1))
    (flet ((line-ends ()
             (let ((left (and (plusp length)
                              (unsigned-line-kind length (and (> length 1) (tuatara.text:octets-at-p begins "- "))
                                                  begins ending controls (= last 13) kind))))
               (cond ((null left))
                     ((or (eq left :blanks) (and (eq left :ending) (eq kind :plain))) (setf blanks t))
                     (t (incf count)
                        (unless first (setf first (list left (user-count-number line :line))))))
               (incf line)
               (setf length 0 ending 0 controls 0 last 0))))
      ;; a rope of a mapped file keeps no count of its lines
      (tuatara.text:do-rope-windows (block low high) (rope 0 start)
        (incf line (count 10 block :end (- high low))))
      (tuatara.text:do-rope-windows (block low high) (rope start end)
        (tuatara.runtime:job-check-stop)
        (loop for i of-type fixnum from 0 below (- high low)
              do (let ((octet (aref block i)))
                   (if (= octet 10)
                       (line-ends)
                       (progn (when (< length 7) (setf (aref begins length) octet))
                              (incf length)
                              (if (= 1 (sbit cut octet))
                                  (progn (incf ending)
                                         (unless (or (= octet 32) (= octet 9)) (incf controls)))
                                  (setf ending 0 controls 0))
                              (setf last octet))))))
      (when (plusp length) (line-ends)))
    (values (when first
              (destructuring-bind (left number) first
                (format nil "~a~[~:;~:*, nor all of ~d more line~:p~]"
                        (ecase left
                          (:long (format nil "line ~d from its octet ~:d on" number (1+ *signed-line-reach*)))
                          (:ending (format nil "the control characters line ~d ends in" number))
                          (:escape (format nil "the \"- \" before line ~d" number)))
                        (1- count))))
            blanks)))

(defun without-line-end-blanks (octets)
  "A copy of OCTETS, text, without what gpg would leave unsigned at the end of
each line when it clear-signs it: spaces, tabs, zeros, and the carriage returns
but the one of a line end. In a job, asking it to stop ends it."
  (let ((new (tuatara.text:make-octets (length octets))) (size 0) (kept 0))
    (declare (type fixnum size kept) (type tuatara.text:octets octets new))
    ;; KEPT is how much of NEW stays when the line ends here
    (flet ((end-line ()
             (when (and (< kept size) (= 13 (aref new (1- size))))
               (setf (aref new kept) 13)
               (incf kept))
             (fill new 0 :start kept :end size)
             (setf size kept)))
      (loop for octet across octets
            for at of-type fixnum from 0
            do (when (zerop (logand at #xFFFFF)) (tuatara.runtime:job-check-stop))
               (when (= octet 10) (end-line))
               (setf (aref new size) octet)
               (incf size)
               (unless (or (= octet 0) (= octet 9) (= octet 13) (= octet 32)) (setf kept size)))
      (end-line))
    (prog1 (subseq new 0 size) (fill new 0))))

;;; Armour

(defun openpgp-armour-line (rope at)
  "The line of ROPE that starts at octet AT, as text without the blanks at its
end, and where the next one starts; NIL for the text of a line longer than gpg
reads of one."
  (let* ((size (tuatara.text:rope-octet-length rope))
         (end (or (tuatara.text:rope-find-any-octet rope '(10) :start at) size)))
    (values (and (<= (- end at) *signed-line-reach*)
                 (string-right-trim '(#\Space #\Tab #\Return)
                                    (tuatara.text:lenient-string (tuatara.text:rope-octets rope :start at :end end))))
            (min size (1+ end)))))

(defun openpgp-header-p (line)
  "True when LINE, text of an armoured block, is a header of its armour: a name,
a colon and a blank, and what may be nothing."
  (let ((colon (position #\: line)))
    (and colon (plusp colon)
         (or (= (1+ colon) (length line)) (char= (char line (1+ colon)) #\Space)))))

(defun openpgp-after-headers (rope at &optional (header-p #'openpgp-header-p))
  "Where the text after the headers of an armoured block starts, the headers
beginning at octet AT of ROPE and an empty line ending them, and the headers'
lines; NIL when a line before the empty one is none that HEADER-P, a function
of its text, takes, or there is none."
  (loop with headers = '()
        do (multiple-value-bind (line next) (openpgp-armour-line rope at)
             (cond ((equal line "") (return (values (and (< at next) next) (nreverse headers))))
                   ((not (and line (< at next) (funcall header-p line))) (return (values nil (nreverse headers)))))
             (push line headers)
             (setf at next))))

(defun openpgp-radix-octets (octets)
  "What the lines of base64 in OCTETS, the body of an armour, stand for, its
checksum (=XXXX) left out; NIL when anything else stands among them. In a job,
it ends when the job is asked to stop."
  (declare (type tuatara.text:octets octets))
  (flet ((blank-p (octet) (member octet '(9 10 13 32))))
    (declare (inline blank-p))
    (let* ((end (1+ (or (position-if-not #'blank-p octets :from-end t) -1)))
           (line (1+ (or (position 10 octets :end end :from-end t) -1))))
      (when (and (= (- end line) 5) (= 61 (aref octets line)))
        (setf end (1+ (or (position-if-not #'blank-p octets :end line :from-end t) -1))))
      (let ((data (loop with at = end repeat 2
                        while (and (plusp at) (= 61 (aref octets (1- at)))) do (decf at)
                        finally (return at))))
        (declare (type fixnum data))
        (and (loop for i of-type fixnum from 0 below data
                   ;; hundreds of megabytes take seconds
                   do (when (zerop (logand i #xFFFFF)) (tuatara.runtime:job-check-stop))
                   always (let ((octet (aref octets i))) (or (tuatara.text:base64-value octet) (blank-p octet))))
             (progn (tuatara.runtime:job-check-stop)
                    (tuatara.text:base64-octets octets :end end)))))))

(defparameter *gpg-version-line*
  (concatenate 'string "\\AVersion: GnuPG v[0-9]{1,2}(\\.[0-9]{1,3}){0,2}"
               "( \\((GNU/Linux|MingW32|Darwin|Cygwin|FreeBSD|OpenBSD|NetBSD)\\))?\\z")
  "The header gpg itself long wrote in the armour of what it made, a regular
expression: its own words, with no room in them for any others.")

(defun openpgp-header-words (headers)
  "What is to be said of HEADERS, lines in the armour of something signed, which
nobody signed, as two values: :MORE and words quoting the first that is not the
one gpg writes (*GPG-VERSION-LINE*), or else :WHOLE and that line, when there."
  (flet ((quoted (line)
           (let ((shown (tuatara.display:escape-controls line)))
             (if (> (length shown) 100) (concatenate 'string (subseq shown 0 100) "...") shown))))
    (let ((other (find-if-not (lambda (line) (cl-ppcre:scan *gpg-version-line* line)) headers)))
      (cond (other (values :more (format nil "a line of its armour: ~a" (quoted other))))
            (headers (values :whole (first headers)))
            (t :whole)))))

(defun openpgp-block-extent (rope at kind expecting &key signed-text)
  "What OPENPGP-EXTENT tells of the armoured block of KIND (MESSAGE, SIGNATURE)
whose first line ends before octet AT of ROPE. Of a detached signature there may
be several blocks, one after another, as of a file several people signed. With
SIGNED-TEXT, true when the block is what vouches for text, its armour's headers
are told of (OPENPGP-HEADER-WORDS)."
  (multiple-value-bind (body headers) (openpgp-after-headers rope at)
    (let* ((closing (format nil "-----END PGP ~a-----" kind))
           (end (and body (tuatara.syntax:search-forward rope (tuatara.text:string-octets closing) :start body)))
           (next (and (integerp end)
                      (tuatara.text:rope-skip-octets rope (+ end (length closing)) tuatara.text:*blank-octets*))))
      (cond ((null next) :more)
            ((not (heap-room-p (* 3 (- end body)))) :unseen)
            (t (tuatara.runtime:job-check-stop)
               (let* ((packets (openpgp-radix-octets (tuatara.text:rope-octets rope :start body :end end)))
                      (extent (if packets
                                  (openpgp-packets-extent (tuatara.text:make-rope packets) expecting)
                                  :more)))
                 (cond ((not (eq extent :whole)) extent)
                       ((= next (tuatara.text:rope-octet-length rope))
                        (if signed-text (openpgp-header-words headers) :whole))
                       ((and (eq expecting :signature) (not signed-text))
                        (multiple-value-bind (line after) (openpgp-armour-line rope next)
                          (if (equal line "-----BEGIN PGP SIGNATURE-----")
                              (openpgp-block-extent rope after kind expecting)
                              :more)))
                       (t :more))))))))

(defun openpgp-hash-header-p (line)
  "True when LINE is the header of clear-signed text naming the hashes used, all
of them ones gpg knows."
  (and (uiop:string-prefix-p "Hash: " line)
       (loop for name in (uiop:split-string (subseq line 6) :separator ",")
             always (member (string-trim " " name)
                            '("MD5" "SHA1" "RIPEMD160" "SHA224" "SHA256" "SHA384" "SHA512" "SHA3-256" "SHA3-512")
                            :test #'string=))))

(defun openpgp-clear-extent (rope at)
  "What OPENPGP-EXTENT tells of clear-signed text in ROPE, its first line ending
before octet AT."
  (let* ((text (openpgp-after-headers rope at #'openpgp-hash-header-p))
         (opening "-----BEGIN PGP SIGNATURE-----")
         ;; the line end before it with it: the signature begins a line
         (signature (and text (tuatara.syntax:search-forward
                               rope (tuatara.text:string-octets (format nil "~%~a" opening)) :start (1- text)))))
    (if (not (integerp signature))
        :more
        (multiple-value-bind (line next) (openpgp-armour-line rope (1+ signature))
          (multiple-value-bind (extent words)
              (if (equal line opening) (openpgp-block-extent rope next "SIGNATURE" :signature :signed-text t) :more)
            (multiple-value-bind (left blanks)
                (and (eq extent :whole) (unsigned-line-words rope text (max text (1+ signature)) :clear))
              (if left (values :more left) (values extent words blanks))))))))

(defun openpgp-armour-extent (rope expecting)
  "What OPENPGP-EXTENT tells of ROPE when it holds text, not packets."
  (multiple-value-bind (line next)
      (openpgp-armour-line rope (tuatara.text:rope-skip-octets rope 0 tuatara.text:*blank-octets*))
    (flet ((begins-p (kind) (equal line (format nil "-----BEGIN PGP ~a-----" kind))))
      (cond ((and (eq expecting :signature) (begins-p "SIGNATURE"))
             (openpgp-block-extent rope next "SIGNATURE" :signature))
            ((and (member expecting '(:encrypted :signed)) (begins-p "MESSAGE"))
             (openpgp-block-extent rope next "MESSAGE" expecting :signed-text (eq expecting :signed)))
            ((and (eq expecting :signed) (begins-p "SIGNED MESSAGE")) (openpgp-clear-extent rope next))
            (t :more)))))

(defun openpgp-extent (rope expecting)
  "Whether ROPE, armoured or not, holds one OpenPGP message of the kind
EXPECTING and nothing besides: :WHOLE when it does, :MORE when something stands
before, after or within it that is no part of the message or was not signed, or
it is no such message at all, :UNSEEN when that cannot be told, as of a signed
file packed by bzip2 or unpacking to more than *OPENPGP-MOST-UNPACKED*. As a
second value, with :MORE, words for what was not signed, when they can say
which; with :WHOLE, a line of the armour that nobody signed, when gpg itself
writes it. A third value is true when lines of clear-signed text end in blanks,
which gpg does not sign. EXPECTING is :ENCRYPTED, :SIGNED, :SIGNATURE for detached signatures
alone, or :CONTENT for what an encryption holds, a text with its signatures or
without. White space around an armoured block is nothing. A header of the
armour, which nobody signed, is something besides a signed message, but not
besides an encrypted one or a detached signature. Nothing is decrypted and no
signature checked: that is gpg's."
  (cond ((zerop (tuatara.text:rope-octet-length rope)) :more)
        ((logbitp 7 (tuatara.text:rope-octet rope 0)) (openpgp-packets-extent rope expecting))
        (t (openpgp-armour-extent rope expecting))))

(defun call-with-file-text (path stamp function)
  "Call FUNCTION with the text of the file at PATH, a rope good only until it
returns, its access time left alone, and give back its values; NIL when STAMP,
the file's as it should be, is NIL or no longer the file's, and when it cannot
be read, which is reported."
  (values-list
   (tuatara.runtime:ignoring-errors-reported ("looking at what is in ~a" path)
     (and stamp
          (multiple-value-bind (rope mapping)
              (tuatara.io:scratch-file-text (tuatara.io:open-for-reading path t :accept '(:regular))
                                            (tuatara.io:stamp-size stamp) path)
            (let ((found (unwind-protect (multiple-value-list (funcall function rope))
                           (when mapping (tuatara.text:close-mapping mapping)))))
              (and (tuatara.io:same-state-p stamp (tuatara.io:path-stamp path)) found)))))))

(defun file-openpgp-extent (path expecting stamp)
  "What OPENPGP-EXTENT tells of the file at PATH; :UNSEEN when it cannot be read
or is no longer as it was at STAMP."
  (multiple-value-bind (extent words)
      (call-with-file-text path stamp (lambda (rope) (openpgp-extent rope expecting)))
    (values (or extent :unseen) words)))
