;;;; lisp/viewers/file-account.lisp --- What of a file was read for the report of it, octet by octet, and at what cost.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each reader of a kind of file says with ACCOUNT-FOR what it did with every
;;;; stretch it came to: read, known to hold no words (picture data, tables for
;;;; decoding), or not read. What no reader spoke of is not read either, so
;;;; that nothing can be passed over in silence, not even by a reader that
;;;; forgets it: ACCOUNT-STRETCHES lays the stretches side by side from the
;;;; file's first octet to its last, and CALL-WITH-FILE-ACCOUNTED has those not
;;;; read listed in the report. No stretch is said to hold no words by the name of
;;;; its part alone: ACCOUNT-FOR-TABLE goes by how long the format says a table is,
;;;; and looks through one whose length it does not tell.
;;;;
;;;; REPORT-ROOM-P is asked before anything is unpacked or made into text, and
;;;; REPORT-SPENT-P in every long walk: one allowance of memory and of work for all
;;;; readers of one file, the work counted, so that a report does not hang on how
;;;; fast the machine is.

(in-package #:tuatara.defaults)

;;; What a report may cost

(defparameter *report-most-octets* (* 64 1024 1024)
  "The most octets of a file made into text or unpacked for the report of what
it says of itself, all its readers together: the rest is said not to be read.")

(defparameter *report-most-steps* (* 32 1024 1024)
  "The most steps taken for the report of a file, all its readers together: one
for each part of it met, and one for every 16 octets looked through again or
made into text. What is not come to is said not to be read. Counted, and not
timed, so that a file has the same report wherever it is made.")

(defparameter *report-most-seconds* 60
  "The seconds after which the report of a file is cut short even so, on a
machine too slow for *REPORT-MOST-STEPS*, and said to be cut by time.")

(define-record (report-room (:constructor make-report-room
                                (&aux (left *report-most-octets*) (steps *report-most-steps*)
                                      (until (+ (get-internal-real-time)
                                                (* *report-most-seconds* internal-time-units-per-second)))))
                            (:predicate nil)
                            (:copier nil))
  "What the report of one file may still cost."
  (left 0 :documentation "The octets that may still be made into text or unpacked.")
  (steps 0 :documentation "The steps that may still be taken (*REPORT-MOST-STEPS*), below 0 when they are spent.")
  (until 0 :documentation "The time, as GET-INTERNAL-REAL-TIME has it, after which nothing more is begun.")
  (refused '() :documentation "What was refused and said, each (PART . FORMAT), so that it is said once."))

(defvar *report-room* nil
  "While what a file says of itself is read, the REPORT-ROOM its readers share.")

(defmacro with-report-room (&body body)
  "Do BODY, which makes the report of one file, its readers sharing one
allowance of memory and work (REPORT-ROOM-P), that of the report around
it when there is one."
  `(let ((*report-room* (or *report-room* (make-report-room)))) ,@body))

(defun report-room-p (octets &key walked)
  "True when OCTETS more of a file may be made into text or unpacked for the
report of it, or with WALKED, only looked through again; they are then counted
as spent. Asked before the memory is taken, with no figure a file gives of
itself. When there is no room, or no more steps may be taken, that is said of
the part being read (PART-ENDED). Always true where no report is being made."
  (let ((room *report-room*))
    (cond ((null room) t)
          ((report-spent-p (octets-steps octets)) nil)
          (walked t)
          ((<= octets (report-room-left room)) (decf (report-room-left room) octets) t)
          (t (refuse-once "stopped there: no more than ~a of a file is made into text or unpacked ~
                           (*report-most-octets*)" (octets-words *report-most-octets*))))))

(defun octets-steps (octets)
  "The steps that looking through OCTETS, a number of them, counts as (*REPORT-MOST-STEPS*)."
  (1+ (ash octets -4)))

(defun count-steps (steps)
  "Count STEPS as taken for the report being made."
  (when *report-room* (decf (report-room-steps *report-room*) steps)))

(defun refuse-once (format &rest arguments)
  "Say FORMAT with ARGUMENTS of the part being read, which goes no further
\(PART-ENDED), once for each part, however often it is refused. Returns NIL."
  (let ((refused (cons (first *part-read*) format)))
    (unless (and *report-room* (member refused (report-room-refused *report-room*) :test #'equal))
      (when *report-room* (push refused (report-room-refused *report-room*)))
      (apply #'part-ended :limit nil format arguments))))

(defun report-spent-p (&optional (steps 1))
  "True when the report being made may cost no more, STEPS counted first, the
parts of the file met since this was last asked (*REPORT-MOST-STEPS*); that is
said of the part being read. Asked now and then in every walk through a file
that may be long, which ends then; what it did not come to is told as not read.
A job asked to stop ends here."
  (tuatara.runtime:job-check-stop)
  (count-steps steps)
  (let ((room *report-room*))
    (cond ((null room) nil)
          ((minusp (report-room-steps room))
           (refuse-once "stopped there: the file is made of more parts than are gone through (*report-most-steps*)")
           t)
          ((> (get-internal-real-time) (report-room-until room))
           (refuse-once "was cut by time: a report takes no longer than ~d seconds (*report-most-seconds*); made ~
                         again it may say more" *report-most-seconds*)
           t))))

(defun give-report-room-back (octets)
  "Count OCTETS asked for with REPORT-ROOM-P and not needed as not spent."
  (when *report-room* (incf (report-room-left *report-room*) octets)))

;;; What was done with each stretch

(defparameter *file-claims-most* 200000
  "The most stretches of a file kept account of: what is past them is said not
to be read.")

(define-record (file-account (:constructor make-file-account (size)) (:copier nil))
  "What the readers of a file of SIZE octets did with each stretch of it."
  (size 0 :documentation "The octets of the file.")
  (claims '() :documentation "What was said of its stretches, each (START END HOW NAME), the last first.")
  (count 0 :documentation "How many claims there are.")
  (xmp '() :documentation "The places (START . END) that the file's own structure says hold XMP.")
  (rdf '() :documentation "The places of RDF that is read whatever marks it has, each (START END WIDTH ORDER), the
last two as XMP-TEXT takes them, the last first."))

(defvar *file-account* nil
  "While all of a file is read for a report, its FILE-ACCOUNT; NIL where none is kept.")

(defun account-for (start end how &optional name)
  "Say what was done with the octets from START below END of the part being read
\(READING-PART). HOW is
- :READ, what they say is in the report, or they are the frame it is kept in;
- :WORDLESS, their format says they hold no words: picture data, sound, tables;
- :NOT-READ, they are NAME, in words, which is not read;
- :TEXT, the same, NAME saying how the words there begin (LEAVE-TEXT);
- :WITHIN, they are NAME, and what no other call says of a part of them was not
  read.
Where calls differ, what was read counts as read, then what was not as not
read. Of what was unpacked only what is not read is said, as it has no octets of
its own in the file. Returns NIL. Constant time."
  (let ((account *file-account*))
    (when (and account (< start end))
      (multiple-value-bind (stretches packed) (file-stretches start end)
        (if packed
            (when (member how '(:not-read :text))
              (part-ended (if (eq how :text) :text :limit) start "kept ~a, ~:d octets, which are not read" name
                          (- end start)))
            (loop for (from . to) in stretches
                  do (add-claim account (max 0 from) (min to (file-account-size account)) how name)))))
    (when (and (null account) (eq how :text) (< start end))
      (part-ended :text start "kept ~a, ~:d octets, which are not read" name (- end start))))
  nil)

(defun add-claim (account start end how name)
  "Add to ACCOUNT that the octets of the file from START below END are HOW, NAME, as ACCOUNT-FOR takes them."
  (count-steps 1)
  (let ((last (first (file-account-claims account))))
    (cond ((>= start end))
          ((and last (= (second last) start) (eq (third last) how) (equal (fourth last) name))
           (setf (second last) end))
          ((< (file-account-count account) *file-claims-most*)
           (incf (file-account-count account))
           (push (list start end how name) (file-account-claims account)))
          (t (refuse-once "came in more than ~:d pieces: those after them are listed as not read ~
                           (*file-claims-most*)" *file-claims-most*)))))

(defun account-for-xmp (start end name)
  "Say that the octets from START below END, counted as ACCOUNT-FOR does, are
kept as XMP by the file's own structure, under NAME: XMP-SECTIONS reads them
even when they lack the marks XMP is otherwise known by."
  (account-for start end :within name)
  (when (and *file-account* (< start end) (< (length (file-account-xmp *file-account*)) 1000))
    (multiple-value-bind (stretches packed) (file-stretches start end)
      ;; one in several pieces is looked for there by its marks alone
      (unless (or packed (rest stretches)) (push (first stretches) (file-account-xmp *file-account*)))))
  nil)

;;; Tables: what holds numbers alone

(defun table-end (octets start end size)
  "Where the table in OCTETS from START, which its file gives as far as END, ends
by its format's rules, before or past END, NIL when they do not say. SIZE is how
many octets it takes; (HEADER AT ITEM), those before its items, where among them
the number of its items stands, in four octets, and those of one item; or the name of a
function of OCTETS, START and END giving where it ends."
  (etypecase size
    (null nil)
    (integer (+ start size))
    (cons (destructuring-bind (header at item) size
            (and (<= (+ start at 4) end)
                 (+ start header (* item (tuatara.text:octets-integer octets (+ start at) 4 :big-endian t))))))
    (symbol (funcall size octets start end))))

(defun account-for-table (octets start end size name &key colours)
  "Account for a table of numbers, NAME in words, in OCTETS from START below END.
It ends where its format says (TABLE-END, which takes SIZE), and what stands
after that is said not to be read. It holds no words when none are seen in it
\(WORDS-IN), else it is said not to be read either; with COLOURS it is not
looked through, as the numbers of colours may all be those of letters."
  (let* ((by-rule (table-end octets start end size)) (to (if (and by-rule (<= start by-rule end)) by-rule end))
         (words (and *file-account* (not colours) (words-in octets start to))))
    (count-steps (octets-steps (- end start)))
    (if words
        (account-for start to :text
                     (format nil "~a, among whose numbers something looks like words, ~s" name
                             (words-hint octets start to)))
        (account-for start to :wordless "picture data and tables"))
    (account-for to end :within (format nil "what stands after the numbers of ~a" name))))

(defun account-for-spare (start end name)
  "Account for the octets from START below END that a format keeps free in NAME: zeros, or something not read."
  (account-for start end :within (format nil "the octets kept free in ~a" name)))

(defun claims-in-order (claims how)
  "Those of CLAIMS that are HOW, in the order of the file, none over another: where two meet, the first has it."
  (let ((reached 0))
    (loop for (from to nil name) in (sort (remove-if-not (lambda (of) (eq of how)) claims :key #'third)
                                          #'< :key #'first)
          for start = (max from reached)
          when (< start to)
            collect (list start (setf reached to) how name))))

(defun innermost-claims (claims)
  "Those of CLAIMS that are :WITHIN, in the order of the file, none over another: where one lies in another, it has it."
  (let ((around '()) (at 0) (laid '()))
    (flet ((lay (end)
             ;; the innermost begun has what is up to END, then the one around it
             (loop while around
                   for (nil to how name) = (first around)
                   do (when (< at (min to end)) (push (list at (min to end) how name) laid) (setf at (min to end)))
                      (if (<= to end) (pop around) (return)))
             (setf at (max at end))))
      (dolist (claim (sort (remove-if-not (lambda (of) (eq of :within)) claims :key #'third)
                           (lambda (one other)
                             (or (< (first one) (first other))
                                 (and (= (first one) (first other)) (> (second one) (second other)))))))
        (lay (first claim))
        (push claim around))
      (lay (reduce #'max around :key #'second :initial-value at)))
    (nreverse laid)))

(defun laid-under (over under)
  "The stretches of OVER, and those of UNDER where OVER has none, in order; both are in order, none over another."
  (let ((laid '()))
    (loop for (start end how name) in under
          do (loop while (and over (<= (second (first over)) start))
                   do (push (pop over) laid))
             (loop while (and over (< (first (first over)) end))
                   do (destructuring-bind (from to &rest rest) (first over)
                        (declare (ignore rest))
                        (when (< start from) (push (list start from how name) laid))
                        (setf start (max start to))
                        (if (<= to end) (push (pop over) laid) (return))))
             (when (< start end) (push (list start end how name) laid)))
    (nreconc laid over)))

(defparameter *between-parts*
  "what stands between its parts and none of them names"
  "What the octets of a file are called that no part of it names, more parts coming after them.")

(defparameter *past-parts* "what follows the last of its parts"
  "What the octets at the end of a file are called that no part of it names.")

(defun account-stretches (account blank-p)
  "Every stretch of the file of ACCOUNT from its first octet to its last, none
over another, each (START END HOW NAME), HOW being :READ, :WORDLESS, :TEXT or
:NOT-READ. What no reader spoke of is :WORDLESS when BLANK-P, a function of
where it starts and ends, finds one octet repeated there and no other, else
:NOT-READ. Time grows as the claims and their sorting."
  (let ((whole (make-hash-table :test 'equal)) (laid '()) (stretches '()))
    (loop for (start end how) in (file-account-claims account)
          when (eq how :within) do (setf (gethash (cons start end) whole) t))
    (dolist (how '(:read :text :not-read :wordless))
      (setf laid (laid-under laid (claims-in-order (file-account-claims account) how))))
    (setf laid (laid-under laid (innermost-claims (file-account-claims account))))
    (loop for (start end how name) in (laid-under laid (list (list 0 (file-account-size account) :rest nil)))
          for (now . words) = (cond ((not (member how '(:within :rest))) (cons how name))
                                    ((funcall blank-p start end) (cons :wordless "one octet repeated"))
                                    ((eq how :rest)
                                     (cons :not-read
                                           (if (= end (file-account-size account)) *past-parts* *between-parts*)))
                                    ((or (gethash (cons start end) whole) (uiop:string-prefix-p "what " name))
                                     (cons :not-read name))
                                    (t (cons :not-read (format nil "what is left of ~a" name))))
          for last = (first stretches)
          do (if (and last (eq (third last) now) (equal (fourth last) words))
                 (setf (second last) end)
                 (push (list start end now words) stretches)))
    (nreverse stretches)))

(defparameter *stretches-named* 5
  "The most places of one part of a file not read that are told one by one.")

(defparameter *ordinary-parts*
  '("its colour profile" "the blanks that fill up its XMP" "MakerNote" "PrintImageMatching" "Photoshop's resource"
    "the EXIF thumbnail" "Tag 0x")
  "How the names begin of those parts not read that many an honest file has: they are told together, on one line.")

(defparameter *blanks-words* "are zeros, spaces, tabs and line ends alone"
  "What is said of a stretch of several kinds of blanks, in words that follow which.")

(defparameter *parts-named-alone*
  '("its colour profile" "MakerNote" "its pages, pictures" "the drawing" "the text Raw profile type")
  "How the names begin of those parts not read that hold words as a rule, or are
seen when the file is opened: they are named, and not looked through for words.")

(defun name-begins-p (name beginnings)
  "True when NAME begins as one of BEGINNINGS does."
  (some (lambda (begins) (uiop:string-prefix-p begins name)) beginnings))

(defun stretch-words (name places kind-at)
  "What is said of the stretches at PLACES, each (START END), that hold NAME and
were not read. KIND-AT, a function of a start and an end, gives what the octets
there are, in words that follow which, or NIL."
  (flet ((octets (place) (- (second place) (first place))))
    (format nil "~a, ~@[~a~]~{~:d octet~:p from octet ~:d~^; ~}~@[; and ~:d more place~:p~]~@[, ~a~]"
            name
            (and (rest places) (format nil "~:d places, ~:d octets in all: " (length places)
                                       (reduce #'+ places :key #'octets)))
            (loop for place in places repeat *stretches-named* collect (octets place) collect (first place))
            (let ((more (- (length places) *stretches-named*))) (and (plusp more) more))
            (let ((kind (funcall kind-at (first (first places)) (second (first places)))))
              (and kind (format nil "~:[which~;the first of which~] ~a" (rest places) kind))))))

(defun tell-stretches (stretches kind-at hint-at)
  "Have those of STRETCHES (ACCOUNT-STRETCHES) that were not read told with how
the reading of the file's parts ended (*PART-ENDINGS*). First every one that
holds words, by itself, with how they begin (TELL-TEXT): HINT-AT, a function of a
start and an end, gives that and where, or NIL. Then the others, each name once,
with its places and sizes, those of *ORDINARY-PARTS* on one line,
*PART-ENDINGS-MOST* names at most, the rest summed up. KIND-AT as STRETCH-WORDS
takes it."
  (let ((names '()) (places (make-hash-table :test 'equal)))
    (loop for (start end how name) in stretches
          when (member how '(:not-read :text))
            ;; programs leave room in it to write in later, lines of spaces
            do (when (and (uiop:string-prefix-p "what is left of the XMP" name)
                          (equal (funcall kind-at start end) *blanks-words*))
                 (setf name "the blanks that fill up its XMP"))
               (multiple-value-bind (hint at)
                   (and (eq how :not-read) (not (name-begins-p name *parts-named-alone*)) (funcall hint-at start end))
                 (cond ((or hint (eq how :text))
                        (tell-text *part-endings*
                                   (format nil "~a~@[, where something looks like words, ~a~]"
                                           (stretch-words name (list (list start end)) (constantly nil))
                                           (and hint (format nil "~s at octet ~:d" hint at)))))
                       (t (unless (gethash name places) (push name names))
                          (push (list start end) (gethash name places))))))
    (tell-wordless-parts (nreverse names) places kind-at)))

(defun tell-wordless-parts (names places kind-at)
  "Tell of the parts NAMES that were not read and hold no words, PLACES their
stretches by their names, as TELL-STRETCHES does, KIND-AT as given there."
  (flet ((tell (words) (push (cons :limit words) (part-endings-told *part-endings*)))
         (size (names) (loop for name in names
                             sum (loop for (start end) in (gethash name places) sum (- end start))))
         (ordinary-p (name) (name-begins-p name *ordinary-parts*)))
    (let ((ordinary (remove-if-not #'ordinary-p names)) (others (remove-if #'ordinary-p names)))
      (when ordinary
        (tell (format nil "~{~a (~:d octet~:p from octet ~:d)~^, ~}~@[ and ~:d more part~:p (~:d octets)~]"
                      (loop for name in ordinary
                            repeat *stretches-named*
                            collect name collect (size (list name))
                            collect (first (first (last (gethash name places)))))
                      (let ((more (nthcdr *stretches-named* ordinary))) (and more (length more)))
                      (size (nthcdr *stretches-named* ordinary)))))
      (loop for (name . more) on others
            for told from 1
            do (tell (stretch-words name (reverse (gethash name places)) kind-at))
               (when (and more (= told *part-endings-most*))
                 (tell (format nil "~:d other part~:p, ~:d octets in all, the first from octet ~:d" (length more)
                               (size more)
                               (loop for name in more minimize (first (first (last (gethash name places)))))))
                 (return))))))

(defun octets-words-at (octets start end)
  "What the octets of OCTETS from START below END are, where that can be told, in
words that follow which: what kind of file they begin as, or that they are blanks
alone; NIL else."
  (cond ((loop for i from start below end always (member (aref octets i) '(0 9 10 13 32)))
         (if (plain-filling-p (remove #\Nul (latin-1-text octets start end)))
             *blanks-words*
             "are spaces, tabs and line ends mixed, which may say something"))
        ((>= (- end start) 8)
         (multiple-value-bind (words kind)
             (tuatara.io:octets-kind (subseq octets start (min end (+ start tuatara.io:+binary-sample+))))
           (and kind (not (tuatara.io:text-kind-p kind)) (format nil "begin as this does: ~a" words))))))

(defun call-with-file-accounted (function octets size &optional tail (tail-at 0))
  "Call FUNCTION, which reads for a report the file of SIZE octets that begins
with OCTETS, an account kept of what is done with every octet (ACCOUNT-FOR), and
return its values; the stretches not read are told with how the reading of its
parts ended. TAIL, the octets from TAIL-AT on, is what else of the file is in
hand. *PART-ENDINGS* is bound."
  (let ((*file-account* (make-file-account size)))
    (flet ((in-hand (start end)
             ;; the vector that has the octets from START below END, and where START is in it
             (cond ((<= end (length octets)) (values octets start))
                   ((and tail (>= start tail-at)) (values tail (- start tail-at))))))
      (multiple-value-prog1 (funcall function)
        (tell-stretches
         (account-stretches *file-account*
                            (lambda (start end)
                              (multiple-value-bind (part at) (in-hand start end)
                                (and part (not (find (aref part at) part :start at :end (+ at (- end start))
                                                                         :test #'/=))))))
         (lambda (start end)
           ;; what begins where the file does begins as the file does
           (multiple-value-bind (part at) (in-hand start end)
             (and part (plusp start) (octets-words-at part at (+ at (- end start))))))
         (lambda (start end)
           (multiple-value-bind (part at) (in-hand start end)
             (when (and part (report-room-p (- end start) :walked t))
               (multiple-value-bind (hint place) (words-hint part at (+ at (- end start)))
                 (and hint (values hint (+ start (- place at)))))))))))))
