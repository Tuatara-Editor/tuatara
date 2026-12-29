;;;; src/frontend/messages.lisp --- What a remote frontend and its client say to each other.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The painter interface carried over a local socket. Each message is a
;;;; 4-octet length, a 1-octet kind and its fields in a fixed order: numbers
;;;; least significant octet first, text as UTF-8 after its length in octets.
;;;; This file is the one place the format is written and read. Nothing read
;;;; is trusted: every length, count and number is held to its bound before
;;;; it is used, and a message that breaks one is a MALFORMED-MESSAGE, which
;;;; ends that connection and nothing else.

(in-package #:tuatara.frontend)

;;; Kinds and bounds

(defconstant +protocol+ 13
  "The number of the messages' format, said first both ways: a client and an
editor of different numbers, or of different builds, do not talk.")

(defparameter *message-kinds*
  '((:hello 1 1024 1024)
    ;; from a client to the editor
    (:attach 2 1048576 nil) (:facts 3 65536 nil) (:event 4 65536 nil) (:answer 5 65536 nil) (:detach 6 64 nil)
    (:no-window 7 2048 nil) (:picture-taken 8 64 nil) (:status-asked 9 64 nil)
    (:given-up 10 64 nil)
    ;; from the editor to a client
    (:frame 16 nil 16777216) (:names 17 nil 1048576) (:faces 18 nil 1048576) (:picture 19 nil 64)
    (:title 20 nil 65536) (:selection 21 nil 16777216) (:toggle 22 nil 64) (:raise 23 nil 64)
    (:ask 24 nil 65536) (:exit 25 nil 2048) (:refused 26 nil 4096) (:take-back 27 nil 64) (:settings 28 nil 4096)
    (:another 29 nil 256) (:picture-begin 30 nil 64) (:picture-piece 31 nil 32864) (:picture-forget 32 nil 64)
    (:bell 33 nil 64) (:status 34 nil 64))
  "Each kind of message as (NAME CODE FROM-CLIENT FROM-EDITOR): its name, its
number on the wire, and the most octets it may take as the editor reads it
from a client and as a client reads it from the editor, NIL where it is never
sent that way.")

(defconstant +most-columns+ 4096 "The most columns a remote screen may have.")
(defconstant +most-rows+ 2048 "The most rows a remote screen may have.")
(defconstant +most-names+ 4096 "The most face names one connection numbers.")
(defconstant +most-characters+ 1048576
  "The most octets of a row's text, and so the most characters its spans reach into.")
(defconstant +most-place+ 65535 "The most a cell of a picture, or the cursor, is from the screen's or picture's first.")
(defconstant +most-text+ 16777216 "The most octets of text pasted, or of a clipboard, carried at once.")
(defconstant +text-piece+ 60000 "The most octets of text one message from a client carries; more goes in pieces.")
(defconstant +most-pictures+ 16 "The most pictures a client keeps; both ends let go of the oldest first.")
(defconstant +most-picture-octets+ 268435456 "The most octets of pixels of one picture.")
(defconstant +most-far-picture-octets+ 134217728
  "The most octets of pixels of one picture sent to a client on another machine.")
(defconstant +most-far-pictures-kept+ 268435456
  "The most octets of pixels of the pictures a client on another machine keeps at once.")
(defconstant +most-far-picture-side+ 16384
  "The most pixels either way of a picture sent to a client on another machine.")
(defconstant +far-picture-piece+ 32768
  "The most octets of a picture one message to a client on another machine carries.")
(defconstant +far-pictures-in-flight+ 131072
  "How many octets of a picture a client on another machine may have not yet
taken when another piece is sent: with that piece, at most this and
+FAR-PICTURE-PIECE+ less one stand between a key and what it shows.")
(defconstant +most-pictures-unpacking+ 4
  "The most pictures a client on another machine unpacks at once: the one
coming, and those it was told to forget that are not done yet. Past it, reading
what the editor sends waits for one to be done.")

(define-condition malformed-message (error)
  ((reason :initarg :reason :reader malformed-message-reason
           :documentation "What was wrong with the message, in words."))
  (:report (lambda (condition stream)
             (format stream "A malformed message: ~a" (malformed-message-reason condition))))
  (:documentation "Signalled when what the other end of a connection sent breaks the format or one of its
bounds; the connection is ended."))

(setf (documentation 'malformed-message-reason 'function) "What was wrong with the message of CONDITION, in words.")

(define-condition message-timeout (malformed-message) ()
  (:documentation "Signalled when the other end of a connection says nothing by the deadline it was given; the
connection is ended."))

(defun malformed (control &rest arguments)
  "Signal a MALFORMED-MESSAGE whose reason FORMAT makes of CONTROL and ARGUMENTS."
  (error 'malformed-message :reason (apply #'format nil control arguments)))

(defun kind-code (kind)
  "The number on the wire of the message kind KIND (*MESSAGE-KINDS*)."
  (second (assoc kind *message-kinds*)))

;;; Writing

(define-record (outbox (:constructor make-outbox (&optional (size 4096) &aux (octets (tuatara.text:make-octets size))))
                      (:copier nil))
  "Messages written and not yet sent: the first FILL octets of OCTETS, and
DESCRIPTORS, each (AT . FD), the open file descriptor (FD) passed with the
octet at AT."
  (octets nil :type tuatara.text:octets
          :documentation "The octets of BOX's messages, the first OUTBOX-FILL of them written.")
  (fill 0 :type fixnum :documentation "How many octets of messages BOX holds.")
  (descriptors '() :type list :documentation "The descriptors BOX passes, each (AT . FD), newest first."))

(setf (documentation 'make-outbox 'function) "An empty OUTBOX with room for SIZE octets before it grows.")

(declaim (inline outbox-room))
(defun outbox-room (box count)
  "Where the next COUNT octets go in BOX, room made for them."
  (declare (type outbox box) (type fixnum count))
  (let ((at (outbox-fill box)) (octets (outbox-octets box)))
    (when (> (+ at count) (length octets))
      (let ((larger (tuatara.text:make-octets (max (+ at count) (* 2 (length octets))))))
        (replace larger octets :end2 at)
        (setf (outbox-octets box) larger)))
    (setf (outbox-fill box) (+ at count))
    at))

(defconstant +roomy-box+ (* 1024 1024)
  "Octets past which the room of a box grown for one large message (a frame,
a paste) is given back once it is empty.")

(defun empty-outbox (box)
  "Make BOX empty, giving back the room a large message made it take
\(+ROOMY-BOX+)."
  (setf (outbox-fill box) 0)
  (when (> (length (outbox-octets box)) +roomy-box+)
    (setf (outbox-octets box) (tuatara.text:make-octets 65536))))

(defun put-number (box value count &key big-endian)
  "Put the integer VALUE in COUNT octets of BOX, least significant first, or
most significant first with BIG-ENDIAN, a negative one as two's complement."
  (declare (type outbox box) (type integer value) (type (integer 1 8) count))
  (let ((at (outbox-room box count)))
    (tuatara.text:octets-put-integer (outbox-octets box) value count :at at :big-endian big-endian)))

(defun put-octets (box octets &optional (start 0) (end (length octets)))
  "Put OCTETS from START below END in BOX as they are."
  (let ((at (outbox-room box (- end start))))
    (replace (outbox-octets box) octets :start1 at :start2 start :end2 end)))

(defun put-bounded (box value most)
  "Put VALUE, an integer, in 4 octets of BOX, as 0 when less and as MOST when
more: a place on the screen or in a row, which the reading end holds to MOST."
  (put-number box (max 0 (min most value)) 4))

(defun put-text (box string &optional most)
  "Put STRING in BOX as UTF-8 after its length in octets, in 4 octets; with
MOST, only as much of it as takes at most MOST octets, cut at a character, as
the reading end takes no more."
  (let ((at (outbox-room box 4)))
    (multiple-value-bind (octets end) (tuatara.text:put-string-octets string (outbox-octets box) (+ at 4))
      (setf (outbox-octets box) octets
            (outbox-fill box) (if (and most (> (- end at 4) most))
                                  (loop for cut downfrom (+ at 4 most) above (+ at 4)
                                        unless (tuatara.text:continuation-byte-p (aref octets cut)) return cut
                                        finally (return (+ at 4)))
                                  end))
      (end-message box at))))

(defun begin-message (box kind)
  "Begin a message of KIND (*MESSAGE-KINDS*) at the end of BOX; where it
begins, for END-MESSAGE."
  (let ((at (outbox-fill box)))
    (put-number box 0 4)
    (put-number box (kind-code kind) 1)
    at))

(defun end-message (box at)
  "End the message of BOX begun at AT (BEGIN-MESSAGE), or a text put at AT
\(PUT-TEXT): write over the 4 octets of BOX at AT how many octets BOX holds
after them."
  (tuatara.text:octets-put-integer (outbox-octets box) (- (outbox-fill box) at 4) 4 :at at))

(defun message-fits-p (box at)
  "True when the message of BOX from AT on, the last there, is no longer than
the editor takes one of its kind from a client (*MESSAGE-KINDS*)."
  (let ((entry (find (aref (outbox-octets box) (+ at 4)) *message-kinds* :key #'second)))
    (<= (- (outbox-fill box) at 4) (or (third entry) 0))))

(defun outbox-cut (box start end)
  "Take the octets of BOX from START below END out of it, those after moved
down, and the descriptors to be passed with them, closed."
  (let ((octets (outbox-octets box)) (gone (- end start)))
    (replace octets octets :start1 start :start2 end :end2 (outbox-fill box))
    (decf (outbox-fill box) gone)
    (when (outbox-descriptors box)
      (close-descriptors (loop for (at . fd) in (outbox-descriptors box) when (<= start at (1- end)) collect fd))
      (setf (outbox-descriptors box)
            (loop for (at . fd) in (outbox-descriptors box)
                  unless (<= start at (1- end)) collect (cons (if (>= at end) (- at gone) at) fd))))))

;;; Reading

(define-record (inbox (:constructor make-inbox (fd side &key (octets (tuatara.text:make-octets 65536))
                                                         (end 0) deadline))
                     (:copier nil))
  "What the other end of a connection has sent, read from FD (NIL when
OCTETS hold all there is) by SIDE, :EDITOR for the editor reading a client
and :CLIENT for a client reading the editor: OCTETS from START below END not
yet read as messages; the message being read has its next field at AT and
ends at STOP. DESCRIPTORS are those passed and not yet taken, at most
MOST-DESCRIPTORS of them (NIL: as SIDE takes them); DEADLINE, an internal
real time past which waiting for more is given up (NIL: none)."
  (fd nil :documentation "The socket INBOX reads, or NIL when its octets are all there is.")
  (side :editor :type (member :editor :client)
        :documentation "Who reads INBOX: :EDITOR, from a client, or :CLIENT, from the editor.")
  (octets (tuatara.text:make-octets 65536) :type tuatara.text:octets :documentation "The octets INBOX has read.")
  (start 0 :type fixnum :documentation "Where INBOX's octets not yet read as messages begin.")
  (end 0 :type fixnum :documentation "Where INBOX's octets read so far end.")
  (at 0 :type fixnum :documentation "Where the next field of the message being read is in INBOX's octets.")
  (stop 0 :type fixnum :documentation "Where the message being read ends in INBOX's octets.")
  (descriptors '() :type list :documentation "The descriptors passed to INBOX and not yet taken, oldest first.")
  (most-descriptors nil
                    :documentation "The most descriptors INBOX takes passed and not yet
taken, or NIL for as many as its side takes.")
  (deadline nil :documentation "When INBOX gives up waiting for more, an internal real time, or NIL."))

(setf (documentation 'make-inbox 'function)
      "An INBOX reading what FD sends, for SIDE (:EDITOR or :CLIENT); with FD NIL, OCTETS below END are all there is.")

(defun close-descriptors (descriptors)
  "Close each of DESCRIPTORS, open file descriptors."
  (dolist (fd descriptors)
    (tuatara.runtime:ignoring-errors-reported ("closing descriptor ~d" fd) (sb-posix:close fd))))

(defun fill-inbox (inbox wanted)
  "Read into INBOX until at least WANTED octets are there not yet read as
messages, waiting for them; NIL when the other end has gone first. More
descriptors passed than its side takes are malformed."
  (loop while (< (- (inbox-end inbox) (inbox-start inbox)) wanted)
        do (let ((fd (inbox-fd inbox)) (octets (inbox-octets inbox)))
             (unless fd (return-from fill-inbox nil))
             ;; what is not yet read moved to the front, and room made for the rest; the room a large
             ;; message took given back once it is read
             (when (plusp (inbox-start inbox))
               (let ((left (- (inbox-end inbox) (inbox-start inbox))))
                 (when (and (> (length octets) +roomy-box+) (<= (max left wanted) 65536))
                   (setf octets (setf (inbox-octets inbox) (replace (tuatara.text:make-octets 65536) octets
                                                                     :start2 (inbox-start inbox)
                                                                     :end2 (inbox-end inbox)))
                         (inbox-start inbox) 0 (inbox-end inbox) left))
                 (replace octets octets :start2 (inbox-start inbox) :end2 (inbox-end inbox))
                 (setf (inbox-end inbox) left (inbox-start inbox) 0)))
             (when (< (length octets) wanted)
               (let ((larger (tuatara.text:make-octets wanted)))
                 (replace larger octets :end2 (inbox-end inbox))
                 (setf (inbox-octets inbox) (setf octets larger))))
             (multiple-value-bind (got descriptors cut errno)
                 (tuatara.io:with-octets-sap (sap octets)
                   (tuatara.io:receive-with-descriptors fd (sb-sys:sap+ sap (inbox-end inbox))
                                                        (- (length octets) (inbox-end inbox))))
               (when descriptors
                 (setf (inbox-descriptors inbox) (append (inbox-descriptors inbox) descriptors)))
               ;; the editor takes none from a client but with its attach (standard input); a client one
               ;; for each picture, a few at a time: past that, every one passed is closed at once
               (when (or cut (> (length (inbox-descriptors inbox))
                                (or (inbox-most-descriptors inbox)
                                    (if (eq (inbox-side inbox) :editor) 0 +most-pictures+))))
                 (close-descriptors (shiftf (inbox-descriptors inbox) '()))
                 (malformed "descriptors passed, more than are taken"))
               (cond ((plusp got) (incf (inbox-end inbox) got))
                     ((zerop got) (return-from fill-inbox nil))
                     ((= errno sb-posix:eintr))
                     ((= errno sb-posix:eagain)
                      (let ((deadline (inbox-deadline inbox)))
                        (when (and deadline (tuatara.runtime:deadline-passed-p deadline))
                          (error 'message-timeout :reason "nothing said in time"))
                        ;; with no deadline, woken only by what comes or by the socket shut
                        (tuatara.io:poll-fd fd tuatara.io:+pollin+ (and deadline
                                                      (max 1 (ceiling (* 1000 (tuatara.runtime:seconds-left
                                                                               deadline))))))))
                     (t (return-from fill-inbox nil))))))
  t)

(defun read-message (inbox)
  "The kind of the next message INBOX has, read whole, its fields to be taken
in order with the TAKE- functions; NIL when the other end has gone. A message
of an unknown kind, of a kind never sent this way, or longer than its kind
may be, is malformed."
  (unless (fill-inbox inbox 5) (return-from read-message nil))
  (let* ((octets (inbox-octets inbox)) (start (inbox-start inbox))
         (length (tuatara.text:octets-integer octets start 4))
         (code (aref octets (+ start 4)))
         (entry (find code *message-kinds* :key #'second))
         (most (and entry (if (eq (inbox-side inbox) :editor) (third entry) (fourth entry)))))
    (unless most (malformed "a message of kind ~d, which is not taken here" code))
    (unless (<= 1 length most) (malformed "a message of kind ~(~a~), ~d octets, past its ~d" (first entry) length most))
    (unless (fill-inbox inbox (+ 4 length)) (return-from read-message nil))
    (let ((start (inbox-start inbox)))
      (setf (inbox-at inbox) (+ start 5) (inbox-stop inbox) (+ start 4 length) (inbox-start inbox) (+ start 4 length)))
    (first entry)))

(defun take-place (inbox count)
  "Where the next COUNT octets of the message being read begin in INBOX's
octets, taken; malformed when the message ends before them."
  (let ((at (inbox-at inbox)))
    (unless (<= (+ at count) (inbox-stop inbox)) (malformed "a message cut short"))
    (setf (inbox-at inbox) (+ at count))
    at))

(defun take-number (inbox count &key big-endian)
  "The unsigned integer in the next COUNT octets of the message being read
from INBOX, least significant first, or with BIG-ENDIAN most significant
first."
  (tuatara.text:octets-integer (inbox-octets inbox) (take-place inbox count) count :big-endian big-endian))

(defun take-signed (inbox count)
  "The signed integer in the next COUNT octets of the message being read from
INBOX, as two's complement."
  (let ((value (take-number inbox count)))
    (if (logbitp (1- (* 8 count)) value) (- value (ash 1 (* 8 count))) value)))

(defun take-bounded (inbox count least most what)
  "The unsigned integer in the next COUNT octets from INBOX, malformed unless
from LEAST to MOST; WHAT names it in the reason."
  (let ((value (take-number inbox count)))
    (unless (<= least value most) (malformed "~a ~d, past its bounds ~d to ~d" what value least most))
    value))

(defun take-text (inbox most)
  "The text next in the message being read from INBOX, at most MOST octets;
what is not UTF-8 in it read as raw bytes."
  (let* ((length (take-bounded inbox 4 0 most "a text of"))
         (at (take-place inbox length)))
    (tuatara.text:octets-string (inbox-octets inbox) :start at :end (+ at length))))

(defun take-count (inbox count most each)
  "A count in the next COUNT octets from INBOX, at most MOST, of things each
taking at least EACH octets of what is left of the message."
  (let ((value (take-bounded inbox count 0 most "a count of")))
    (unless (<= (* value each) (- (inbox-stop inbox) (inbox-at inbox)))
      (malformed "a count of ~d, more than the message holds" value))
    value))

(defun message-read (inbox)
  "Malformed unless the message being read from INBOX has no octets left."
  (unless (= (inbox-at inbox) (inbox-stop inbox))
    (malformed "~d octets left over at a message's end" (- (inbox-stop inbox) (inbox-at inbox)))))

;;; Saying hello

(defun put-hello (box)
  "Put a hello in BOX: the format's number and this build's version line."
  (let ((at (begin-message box :hello)))
    (put-number box +protocol+ 4)
    (put-text box (tuatara:version-line) 512)
    (end-message box at)))

(defun take-hello (inbox)
  "Read a hello from INBOX, whose message has begun; the other end's version
line, or NIL when its format or build differs from this one's, with what it
runs in words as a second value."
  (let ((protocol (take-number inbox 4))
        (line (take-text inbox 512)))
    (message-read inbox)
    (cond ((/= protocol +protocol+) (values nil (format nil "~a, with messages of format ~d" line protocol)))
          ((string/= line (tuatara:version-line)) (values nil line))
          (t line))))

;;; Facts: what a client's screen is, for the editor's questions

(define-record (facts (:constructor make-facts ()) (:copier copy-facts))
  "What a client said of its screen, from which the editor's questions to a
remote frontend are answered. WINDOW is true for a window of its own, else a
terminal. WIDTH and HEIGHT are in cells. COLOURS is what it can show.
CELL-WIDTH and CELL-HEIGHT are in pixels, or NIL. IMAGES is true when it shows
pictures. REORDERS is true when it turns right-to-left text round itself.
STYLE is the desktop's, :dark, :light or NIL. FONT-STEPS is a number, or NIL.
DESCRIPTION is words for where it shows the editor. SELF-CHECK is (LABEL . TEXT)
pairs. FONTS and FONT-FACES are as FRONTEND-FONTS and FRONTEND-FONT-FACES give
them."
  (window nil :documentation "True when the client's screen is a window of its own.")
  (width 80 :type fixnum :documentation "The client's screen's width in cells.")
  (height 24 :type fixnum :documentation "The client's screen's height in cells.")
  (colours 256 :documentation "How many colours the client can show.")
  (cell-width nil :documentation "A cell's width in pixels, or NIL.")
  (cell-height nil :documentation "A cell's height in pixels, or NIL.")
  (images nil :documentation "True when the client shows pictures.")
  (reorders nil :documentation "True when the client turns right-to-left text round itself.")
  (style nil :documentation "The desktop's style the client knows, :dark, :light or NIL.")
  (style-words nil :documentation "What the client says of how it knows the desktop's style, or NIL.")
  (font-steps nil :documentation "The steps the client's font is scaled by, or NIL.")
  (description nil :documentation "Where the client shows the editor, in words, or NIL.")
  (self-check '() :documentation "What the client says of itself for \\[self-check],
\(LABEL . TEXT) pairs.")
  (fonts '() :documentation "The fixed-width font families the client can show.")
  (font-faces '() :documentation "The font families and their variants the client can show."))

(setf (documentation 'make-facts 'function) "FACTS of an 80 by 24 terminal of 256 colours, as standard."
      (documentation 'copy-facts 'function) "A copy of FACTS, to be changed where the original is not."
      (documentation 'facts-p 'function) "True when OBJECT is FACTS.")

(defconstant +most-path+ 4096 "The most octets of a path a client names.")
(defconstant +most-font-steps+ 64 "The most steps a font is scaled up or down by, either way.")
(defconstant +most-font-name+ 256 "The most octets of the name of a font or a font family.")
(defconstant +most-description+ 1024 "The most octets of what a frontend says it is, or of a message's words.")
(defconstant +most-self-check-lines+ 64 "The most lines of a frontend's self-check report.")
(defconstant +most-self-check-text+ 4096 "The most octets of one line of a frontend's self-check report.")
(defconstant +most-fonts+ 8192 "The most fonts or font families a frontend lists.")
(defconstant +most-variants+ 256 "The most variants a font family lists.")
(defconstant +most-variant-font+ 512 "The most octets of the name of a font variant's font.")
(defconstant +most-files+ 4096 "The most files a client names to its editor.")
(defconstant +most-variables+ 128 "The most environment variables a client passes to its editor.")
(defconstant +most-variable-name+ 128 "The most octets of an environment variable's name.")
(defconstant +most-notes+ 8 "The most notes a client sends with its request.")
(defconstant +most-note+ 1024 "The most octets of one note.")
(defconstant +most-frames+ 16 "The most frames a client asks for.")
(defconstant +most-word+ 64 "The most characters of the word a window is asked for by.")
(defconstant +most-dropped+ 1024
  "The most files dropped on a window opened at once, and the most one message names.")
(defconstant +most-dropped-name+ 4096 "The most octets of the name of a file dropped.")

(defparameter *request-flags* #(:wait :stop :safe :hex :standard-input :joins :far)
  "The flags of a request, by the bit each has in a message: the bit of the
flag at place N is 2 to the N.")

(defparameter *key-flags* #(:ctrl :meta :shift :special :place)
  "The flags of a key event, by the bit each has in a message, as the
*REQUEST-FLAGS* have theirs.")

(defparameter *facts-flags* #(:images :reorders)
  "The flags of a frontend's facts, by the bit each has in a message, as the
*REQUEST-FLAGS* have theirs.")

(defparameter *face-flags* #(:bold :italic :reverse :dim :extend)
  "The flags of a face, by the bit each has in a message, as the
*REQUEST-FLAGS* have theirs.")

(defun put-flags (box count flags &rest names-and-values)
  "Put in COUNT octets of BOX the flags of NAMES-AND-VALUES, each a name of
FLAGS (*REQUEST-FLAGS* and the others) then true when it is set."
  (declare (dynamic-extent names-and-values))
  (put-number box (loop for (name value) on names-and-values by #'cddr
                        when value sum (ash 1 (position name flags)))
              count))

(defun take-flags (inbox count flags what)
  "The flags in the next COUNT octets from INBOX, for FLAG-SET-P, malformed
when one is set that FLAGS (*REQUEST-FLAGS* and the others) does not name;
WHAT names them in the reason."
  (take-bounded inbox count 0 (1- (ash 1 (length flags))) what))

(defun flag-set-p (flags name taken)
  "True when the flag NAME of FLAGS is set in TAKEN (TAKE-FLAGS)."
  (logbitp (position name flags) taken))

(defparameter *styles* #(nil :dark :light)
  "The desktop's styles, by their numbers in a message.")

(defun put-facts (box frontend &key whole)
  "Put what FRONTEND is (FACTS) in BOX, as fields of a message; with WHOLE,
its self-check and its fonts too: :ALL for all of them, :FAMILIES for its font
families without their variants, :NO-FONTS for its self-check alone."
  (multiple-value-bind (width height) (frontend-size frontend)
    (multiple-value-bind (cell-width cell-height) (frontend-cell-pixels frontend)
      (let ((steps (frontend-font-steps frontend)))
        (put-number box (if steps 1 0) 1)
        (put-number box (min +most-columns+ (max 1 width)) 2)
        (put-number box (min +most-rows+ (max 1 height)) 2)
        (put-number box (max 0 (min (frontend-colour-count frontend) 16777216)) 4)
        (put-number box (if cell-width (min 65535 (max 1 (round cell-width))) 0) 2)
        (put-number box (if cell-height (min 65535 (max 1 (round cell-height))) 0) 2)
        (put-flags box 1 *facts-flags* :images (frontend-images-p frontend)
                                       :reorders (frontend-reorders-text-p frontend))
        (multiple-value-bind (style words) (frontend-desktop-style frontend)
          (put-number box (or (position style *styles*) 0) 1)
          (put-text box (or words "") +most-description+))
        (put-number box (if steps (max (- +most-font-steps+) (min +most-font-steps+ steps)) 0) 2)
        (put-text box (or (frontend-description frontend) "") +most-description+)
        (when whole
          (let ((lines (frontend-self-check frontend)))
            (put-number box (min +most-self-check-lines+ (length lines)) 2)
            (loop for (label . text) in lines repeat +most-self-check-lines+
                  do (put-text box (princ-to-string label) +most-description+)
                     (put-text box (princ-to-string text) +most-self-check-text+)))
          (let ((fonts (and (not (eq whole :no-fonts)) (frontend-fonts frontend))))
            (put-number box (min +most-fonts+ (length fonts)) 4)
            (loop for font in fonts repeat +most-fonts+ do (put-text box font +most-font-name+)))
          (let ((families (and (not (eq whole :no-fonts)) (frontend-font-faces frontend))))
            (put-number box (min +most-fonts+ (length families)) 4)
            (loop for (family fixed variants) in families repeat +most-fonts+
                  do (put-text box family +most-font-name+)
                     (put-number box (if fixed 1 0) 1)
                     (when (eq whole :families) (setf variants '()))
                     (put-number box (min +most-variants+ (length variants)) 2)
                     (loop for (name font) in variants repeat +most-variants+
                           do (put-text box name +most-font-name+) (put-text box font +most-variant-font+)))))))))

(defun take-facts (inbox &key whole)
  "Read FACTS from INBOX, as PUT-FACTS put them, WHOLE as given there."
  (let ((facts (make-facts)))
    (setf (facts-window facts) (= 1 (take-bounded inbox 1 0 1 "a kind of screen"))
          (facts-width facts) (take-bounded inbox 2 1 +most-columns+ "a width")
          (facts-height facts) (take-bounded inbox 2 1 +most-rows+ "a height")
          (facts-colours facts) (take-bounded inbox 4 0 16777216 "a count of colours"))
    (let ((cell-width (take-number inbox 2)) (cell-height (take-number inbox 2)))
      (when (and (plusp cell-width) (plusp cell-height))
        (setf (facts-cell-width facts) cell-width (facts-cell-height facts) cell-height)))
    (let ((flags (take-flags inbox 1 *facts-flags* "a screen's flags")))
      (setf (facts-images facts) (flag-set-p *facts-flags* :images flags)
            (facts-reorders facts) (flag-set-p *facts-flags* :reorders flags)))
    (setf (facts-style facts) (svref *styles* (take-bounded inbox 1 0 (1- (length *styles*)) "a style")))
    (let ((words (take-text inbox +most-description+)))
      (setf (facts-style-words facts) (and (plusp (length words)) words)))
    (let ((steps (take-signed inbox 2)))
      (unless (<= (- +most-font-steps+) steps +most-font-steps+) (malformed "font steps ~d" steps))
      (when (facts-window facts) (setf (facts-font-steps facts) steps)))
    (let ((description (take-text inbox +most-description+)))
      (setf (facts-description facts) (and (plusp (length description)) description)))
    (when whole
      (setf (facts-self-check facts)
            (loop repeat (take-count inbox 2 +most-self-check-lines+ 8)
                  collect (cons (take-text inbox +most-description+) (take-text inbox +most-self-check-text+)))
            (facts-fonts facts)
            (loop repeat (take-count inbox 4 +most-fonts+ 4) collect (take-text inbox +most-font-name+))
            (facts-font-faces facts)
            (loop repeat (take-count inbox 4 +most-fonts+ 7)
                  collect (list (take-text inbox +most-font-name+) (= 1 (take-bounded inbox 1 0 1 "a fixed width"))
                                (loop repeat (take-count inbox 2 +most-variants+ 8)
                                      collect (list (take-text inbox +most-font-name+)
                                                    (take-text inbox +most-variant-font+)))))))
    facts))

;;; Settings: how the editor's init file has a client's screen shown

(defparameter *display-settings*
  '((tuatara-user:*gui-font* :font) (tuatara-user:*gui-padding* :padding)
    (tuatara-user:*window-colours-from-desktop* :boolean)
    (tuatara-user:*gui-renderer* (:gl :vulkan :cairo nil) :at-start)
    (tuatara-user:*tui-padding* :padding) (tuatara-user:*tui-pictures* (:auto t nil))
    (tuatara-user:*tui-mouse* :boolean) (tuatara-user:*tui-colours* (:auto :24-bit 256 16 8 nil))
    (tuatara-user:*kitty-keyboard* (:auto t nil) :at-start) (tuatara-user:*altgr-as-meta* :boolean)
    (tuatara-user:*mouse* :boolean))
  "The settings a client's window or terminal is shown by, which the editor
reads from its init file and tells its clients, each (NAME KIND [:AT-START]):
KIND, :FONT for a font's name or NIL, :PADDING for room round the text,
:BOOLEAN, or the list of values it may take, its standard first. One said
:AT-START is taken as the client's screen opens, and not changed after.")

(defun font-name-p (name)
  "True when NAME may name a client's font: text of at most 256 octets with
no control character in it."
  (and (stringp name) (<= (tuatara.text:string-octet-length name) 256)
       (notany (lambda (c) (tuatara.text:control-code-p (char-code c))) name)))

(defun take-font-name (inbox)
  "A font's name read from INBOX, or NIL for none; malformed when it holds a
control character (FONT-NAME-P)."
  (let ((font (take-text inbox 256)))
    (unless (font-name-p font)
      (malformed "a font named with a control character"))
    (and (plusp (length font)) font)))

(defun setting-now (name)
  "The value of the display setting NAME here, :UNSET when it has none."
  (if (boundp name) (symbol-value name) :unset))

(defun put-settings (box)
  "Put in BOX, as fields of a message, the values of *DISPLAY-SETTINGS* here;
one unset, or of a value it may not take, is left as the client has it."
  (loop for (name kind) in *display-settings*
        for value = (setting-now name)
        do (case kind
             (:font (let ((given (or (null value) (font-name-p value))))
                      (put-number box (if given 1 0) 1)
                      (when given (put-text box (or value "")))))
             (:padding (put-number box (if (eq value :unset) 0 1) 1)
              (unless (eq value :unset)
                (dolist (side (multiple-value-list (padding-sides value)))
                  (put-number box (min 999 side) 2))))
             (:boolean (put-number box (cond ((eq value :unset) 0) (value 2) (t 1)) 1))
             (t (put-number box (let ((n (position value kind))) (if n (1+ n) 0)) 1)))))

(defun take-settings (inbox)
  "Read the settings of a message from INBOX, as PUT-SETTINGS put them: each
given as (NAME . VALUE), in the order of *DISPLAY-SETTINGS*."
  (prog1 (loop for (name kind) in *display-settings*
               for value = (case kind
                             (:font (if (zerop (take-bounded inbox 1 0 1 "a setting's flag"))
                                        :unset
                                        (take-font-name inbox)))
                             (:padding (if (zerop (take-bounded inbox 1 0 1 "a setting's flag"))
                                           :unset
                                           (loop repeat 4 collect (take-bounded inbox 2 0 999 "padding"))))
                             (:boolean (case (take-bounded inbox 1 0 2 "a setting") (0 :unset) (1 nil) (t t)))
                             (t (let ((n (take-bounded inbox 1 0 (length kind) "a setting")))
                                  (if (zerop n) :unset (nth (1- n) kind)))))
               unless (eq value :unset)
                 collect (cons name value))
    (message-read inbox)))

;;; What a client asks for as it attaches

(define-record (request (:constructor make-request (&key directory terminal environment files safe hex standard-input
                                                         diff merge (frames 1) wait stop joins far agent notes))
                       (:copier nil))
  "What a client asks of the editor as it attaches, beside what its screen
is. DIRECTORY is the directory it was started in, an absolute path. TERMINAL is
the device of its terminal (/dev/pts/3), or NIL. ENVIRONMENT is its variables
the editor keeps for it, each (NAME . VALUE). FILES is each (PATH LINE COLUMN),
an absolute path and the line and column to go to as typed, or NIL. SAFE and HEX are
true to open them so. STANDARD-INPUT is true when its standard input is passed
with the attach to be read into a buffer (on the editor's side, the
descriptor). DIFF is the two paths to compare, MERGE the four to merge, or
NIL. FRAMES is how many frames to open. WAIT is true when the program that
started it waits for the files to be done with. STOP is true when it asks the
editor to stop. JOINS is the word the editor gave a client asking it for
another window, which this connection then is (FRONTEND-ANOTHER), or NIL.
FAR is true when the client is on another machine, its connection carried by
ssh. Such a client passes no descriptor and names no terminal, and its paths
are the editor's machine's. AGENT, for such a client, is the socket on the
editor's machine its ssh connection brings the desk's agent to, for the
programs of its frames alone, or NIL. NOTES is what its connection said, at
most eight lines, to be shown in its frame."
  (directory nil :documentation "The directory the client of REQUEST was started in.")
  (terminal nil :documentation "The device of the client's terminal, or NIL.")
  (environment '() :documentation "The client's variables kept for it, each (NAME . VALUE).")
  (files '() :documentation "The files the client opens, each (PATH LINE COLUMN).")
  (safe nil :documentation "True when the client's files open safely.")
  (hex nil :documentation "True when the client's files open in the hex view.")
  (standard-input nil
                  :documentation "True when the client's standard input is read into a
buffer; on the editor's side, its descriptor.")
  (diff nil :documentation "The two paths the client compares, or NIL.")
  (merge nil :documentation "The four paths the client merges, or NIL.")
  (frames 1 :type fixnum :documentation "How many frames the client opens.")
  (wait nil :documentation "True when the client waits for its files to be done with.")
  (stop nil :documentation "True when the client asks the editor to stop.")
  (joins nil :documentation "The word of the window the editor asked the client for that this connection is, or NIL.")
  (far nil :documentation "True when the client is on another machine, reached over ssh.")
  (agent nil :documentation "The socket of the desk's agent for a far client's frames, or NIL.")
  (notes '() :documentation "What the client's connection said, to show in its frame."))

(setf (documentation 'make-request 'function) "A REQUEST of a client, as its keywords give it.")

(defun refuse-unsendable-request (request)
  "Refuse, in words, REQUEST when it names more files or variables than the
editor takes, or a path longer than it takes: PUT-REQUEST would cut them."
  (when (> (length (request-files request)) +most-files+)
    (tuatara.runtime:refuse "At most ~:d files can be opened at once" +most-files+))
  (when (> (length (request-environment request)) +most-variables+)
    (tuatara.runtime:refuse "At most ~:d environment variables can be passed on" +most-variables+))
  (dolist (path (append (mapcar #'first (request-files request)) (request-diff request) (request-merge request)))
    (when (> (tuatara.text:string-octet-length path) +most-path+)
      (tuatara.runtime:refuse "A path of more than ~:d octets cannot be opened" +most-path+))))

(defun put-request (box request)
  "Put REQUEST in BOX, as fields of a message; what is past the bounds the
editor reads with (TAKE-REQUEST) is cut, texts, files, variables and notes
alike. REFUSE-UNSENDABLE-REQUEST says so before it is sent, and
PUT-FACTS-MESSAGE when the whole is more than one message may take."
  (put-flags box 2 *request-flags* :wait (request-wait request) :stop (request-stop request)
                                   :safe (request-safe request) :hex (request-hex request)
                                   :standard-input (request-standard-input request)
                                   :joins (request-joins request) :far (request-far request))
  (put-number box (max 1 (min +most-frames+ (request-frames request))) 1)
  (put-text box (or (request-directory request) "/") +most-path+)
  (put-text box (or (request-terminal request) "") 256)
  (let ((environment (request-environment request)))
    (put-number box (min (length environment) +most-variables+) 2)
    (loop for (name . value) in environment
          repeat +most-variables+
          do (put-text box name +most-variable-name+) (put-text box value +most-path+)))
  (let ((files (request-files request)))
    (put-number box (min (length files) +most-files+) 2)
    (loop for (path line column) in files
          repeat +most-files+
          do (put-text box path +most-path+)
             (put-number box (if line (1+ line) 0) 4)
             (put-number box (if column (1+ column) 0) 4)))
  (loop for paths in (list (request-diff request) (request-merge request))
        for most in '(2 4)
        do (put-number box (min (length paths) most) 1)
           (loop for path in paths repeat most do (put-text box path +most-path+)))
  (when (request-joins request)
    (put-text box (request-joins request) +most-word+))
  (put-text box (or (request-agent request) "") 256)
  (let ((notes (subseq (request-notes request) 0 (min +most-notes+ (length (request-notes request))))))
    (put-number box (length notes) 1)
    (dolist (note notes) (put-text box note +most-note+))))

(defun put-no-window (box word words)
  "Put a message in BOX telling the editor the window asked for by WORD is not
opened, why being WORDS."
  (let ((at (begin-message box :no-window)))
    (put-text box word +most-word+)
    (put-text box words +most-description+)
    (end-message box at)))

(defun window-word-p (word)
  "True when WORD may be the word a window asked for is known by: one to 64
ASCII letters and digits."
  (and (stringp word) (<= 1 (length word) +most-word+)
       (every (lambda (c) (and (< (char-code c) 128) (alphanumericp c))) word)))

(defun put-status-asked (box)
  "Add to BOX the message that asks the editor how it stands (PUT-STATUS), in
place of attaching."
  (end-message box (begin-message box :status-asked)))

(defun put-status (box status)
  "Add to BOX the message that says how the editor stands, STATUS a plist:
:PID its process id, :STARTED the universal time it started, :CLIENTS how
many clients show it and :UNSAVED how many of its buffers hold changes not
saved."
  (let ((at (begin-message box :status)))
    (put-number box (getf status :pid) 4)
    (put-number box (max 0 (- (getf status :started) tuatara.dates:+unix-epoch+)) 4)
    (put-number box (getf status :clients) 4)
    (put-number box (getf status :unsaved) 4)
    (end-message box at)))

(defun take-status (inbox)
  "Read the editor's status from INBOX, whose message has begun, as PUT-STATUS
put it: the same plist."
  (prog1 (list :pid (take-number inbox 4) :started (+ (take-number inbox 4) tuatara.dates:+unix-epoch+)
               :clients (take-number inbox 4) :unsaved (take-number inbox 4))
    (message-read inbox)))

(defun take-path (inbox what)
  "An absolute path read from INBOX, of at most +MOST-PATH+ octets with no
NUL in it; malformed otherwise, WHAT naming it in the reason."
  (let ((path (take-text inbox +most-path+)))
    (unless (and (plusp (length path)) (char= (char path 0) #\/) (not (find (code-char 0) path)))
      (malformed "~a that is no absolute path" what))
    path))

(defun environment-name-p (name)
  "True when NAME is written as an environment variable's name: capitals,
digits and underscores, not first a digit."
  (and (plusp (length name))
       (every (lambda (c) (or (char<= #\A c #\Z) (char<= #\0 c #\9) (char= c #\_))) name)
       (not (digit-char-p (char name 0)))))

(defun take-request (inbox)
  "Read a REQUEST from INBOX, as PUT-REQUEST put it; malformed when a client
on another machine (REQUEST-FAR) names a terminal or passes its standard
input."
  (let* ((flags (take-flags inbox 2 *request-flags* "a request's flags"))
         (frames (take-bounded inbox 1 1 +most-frames+ "a count of frames"))
         (directory (take-path inbox "a directory"))
         (terminal (let ((device (take-text inbox 256)))
                     (cond ((zerop (length device)) nil)
                           ((and (uiop:string-prefix-p "/dev/" device) (not (find (code-char 0) device))
                                 (not (search "/.." device)))
                            device)
                           (t (malformed "a terminal that is no device")))))
         (environment (loop repeat (take-count inbox 2 +most-variables+ 8)
                            collect (let ((name (take-text inbox +most-variable-name+))
                                          (value (take-text inbox +most-path+)))
                                      (unless (environment-name-p name) (malformed "a variable named ~s" name))
                                      (when (find (code-char 0) value) (malformed "a variable holding a NUL"))
                                      (cons name value))))
         (files (loop repeat (take-count inbox 2 +most-files+ 13)
                      collect (let ((path (take-path inbox "a file")) (line (take-number inbox 4))
                                    (column (take-number inbox 4)))
                                (list path (and (plusp line) (1- line)) (and (plusp column) (1- column))))))
         (diff (loop repeat (take-bounded inbox 1 0 2 "a count of files to compare")
                     collect (take-path inbox "a file to compare")))
         (merge (loop repeat (take-bounded inbox 1 0 4 "a count of files to merge")
                      collect (take-path inbox "a file to merge")))
         (joins (and (flag-set-p *request-flags* :joins flags)
                     (let ((word (take-text inbox +most-word+)))
                       (unless (window-word-p word) (malformed "a window asked for by a word of other characters"))
                       word)))
         (agent (let ((path (take-text inbox 256)))
                  (cond ((zerop (length path)) nil)
                        ((and (uiop:string-prefix-p "/" path) (not (find (code-char 0) path))) path)
                        (t (malformed "an agent's socket not named from the root")))))
         (notes (loop repeat (take-bounded inbox 1 0 +most-notes+ "a count of notes")
                      collect (take-text inbox +most-note+))))
    (unless (member (length diff) '(0 2)) (malformed "~d files to compare" (length diff)))
    (unless (member (length merge) '(0 4)) (malformed "~d files to merge" (length merge)))
    ;; nothing but octets crosses ssh, and a terminal there is no terminal here
    (when (and (flag-set-p *request-flags* :far flags)
               (or terminal (flag-set-p *request-flags* :standard-input flags)))
      (malformed "a client on another machine passing a terminal or its standard input"))
    (when (and agent (not (flag-set-p *request-flags* :far flags)))
      (malformed "a client on this machine naming an agent"))
    (make-request :directory directory :terminal terminal :environment environment :files files
                  :safe (flag-set-p *request-flags* :safe flags)
                  :hex (flag-set-p *request-flags* :hex flags)
                  :standard-input (flag-set-p *request-flags* :standard-input flags)
                  :diff diff :merge merge :frames frames
                  :wait (flag-set-p *request-flags* :wait flags)
                  :stop (flag-set-p *request-flags* :stop flags)
                  :joins joins :far (flag-set-p *request-flags* :far flags) :agent agent :notes notes)))

;;; Events, from a client

(defparameter *special-keys*
  #(:enter :tab :backspace :escape :up :down :left :right :home :end :page-up :page-down :delete :insert
    :f1 :f2 :f3 :f4 :f5 :f6 :f7 :f8 :f9 :f10 :f11 :f12 :wheel-up :wheel-down
    :down-mouse-1 :drag-mouse-1 :up-mouse-1 :mouse-2 :double-mouse-1 :triple-mouse-1)
  "The keys that are no character (KEY-BASE), by their numbers in a message.
The order is the wire's: a key is only ever added at the end.")

(defparameter *event-kinds* #(:key :resize :paste :drop :close :focus)
  "The kinds of event a client sends, by their numbers in a message.")

(defun sendable-event-p (event)
  "True when EVENT is of a kind a client sends (*EVENT-KINDS*), a key's base
a character or one of *SPECIAL-KEYS*."
  (and (find (event-kind event) *event-kinds*)
       (or (not (eq (event-kind event) :key))
           (characterp (key-base (event-key event)))
           (find (key-base (event-key event)) *special-keys*))
       t))

(defun dropped-names (event)
  "The names of the files of EVENT, files dropped, that can be opened, whole:
the editor refuses any other."
  (loop for file in (event-files event)
        for name = (if (pathnamep file) (namestring file) file)
        when (and (dropped-name-p name) (<= (tuatara.text:string-octet-length name) +most-dropped-name+))
          collect name))

(defun name-pieces (names)
  "NAMES in order as a list of lists, each of at most +MOST-DROPPED+ names
taking at most +TEXT-PIECE+ octets in a message; one, empty, for no names."
  (let ((pieces '()) (piece '()) (count 0) (octets 0))
    (dolist (name names)
      ;; each name after its length, in 4 octets (PUT-TEXT)
      (let ((n (+ 4 (tuatara.text:string-octet-length name))))
        (when (or (= count +most-dropped+) (> (+ octets n) +text-piece+))
          (push (nreverse piece) pieces)
          (setf piece '() count 0 octets 0))
        (push name piece)
        (incf count)
        (incf octets n)))
    (nreverse (cons (nreverse piece) pieces))))

(defun put-event (box event)
  "Put EVENT, which SENDABLE-EVENT-P says can be sent, in BOX: one message, or
for a paste or files dropped as many as its text or the files' names take,
each within the most its kind may take."
  (case (event-kind event)
    (:paste (loop for (piece . more) on (text-pieces (event-text event))
                  do (put-event-message box event :piece piece :more more)))
    (:drop (loop for (piece . more) on (name-pieces (dropped-names event))
                 do (put-event-message box event :piece piece :more more)))
    (t (put-event-message box event))))

(defun put-event-message (box event &key piece more)
  "Put one event message of EVENT in BOX (PUT-EVENT); of a paste PIECE, the
part of its text it carries, of files dropped the names it carries, MORE true
when more follows in the next."
  (let ((at (begin-message box :event)))
    (put-number box (position (event-kind event) *event-kinds*) 1)
    (ecase (event-kind event)
      (:key (let* ((key (event-key event)) (base (key-base key))
                   (column (key-column key)) (row (key-row key)) (place (and column row t)))
              (put-flags box 1 *key-flags* :ctrl (key-ctrl key) :meta (key-meta key) :shift (key-shift key)
                                           :special (not (characterp base)) :place place)
              (if (characterp base)
                  (put-number box (char-code base) 4)
                  (put-number box (position base *special-keys*) 1))
              ;; a place may be outside the text: above the window in a drag, in a terminal's padding
              (when place
                (put-number box (max -32768 (min 32767 column)) 2)
                (put-number box (max -32768 (min 32767 row)) 2))))
      (:resize (put-number box (min +most-columns+ (max 1 (event-width event))) 2)
               (put-number box (min +most-rows+ (max 1 (event-height event))) 2))
      (:paste (put-number box (if more 1 0) 1)
              (put-text box piece +text-piece+))
      (:drop (put-number box (if more 1 0) 1)
             (put-number box (max 0 (min 65535 (or (event-column event) 0))) 2)
             (put-number box (max 0 (min 65535 (or (event-row event) 0))) 2)
             (put-number box (length piece) 2)
             (dolist (name piece) (put-text box name)))
      ((:close :focus)))
    (end-message box at)))

(defun take-more (inbox)
  "True when what the message being read from INBOX carries goes on in the next."
  (= 1 (take-bounded inbox 1 0 1 "a flag saying more follows")))

(defun take-event (inbox)
  "Read an event from INBOX, as PUT-EVENT-MESSAGE put it, naming no frame;
a paste as two values, its text's piece and true when more of it follows, the
event then made by the caller once it has all; files dropped likewise as an
event of the files this message names, and true when more follow."
  (let ((kind (svref *event-kinds* (take-bounded inbox 1 0 (1- (length *event-kinds*)) "an event kind"))))
    (multiple-value-prog1
        (ecase kind
          (:key (let* ((flags (take-flags inbox 1 *key-flags* "a key's flags"))
                       (place (flag-set-p *key-flags* :place flags))
                       (base (if (flag-set-p *key-flags* :special flags)
                                 (svref *special-keys* (take-bounded inbox 1 0 (1- (length *special-keys*)) "a key"))
                                 (let ((code (take-bounded inbox 4 0 (1- char-code-limit) "a character")))
                                   (or (code-char code) (malformed "no character ~d" code)))))
                       (column (and place (take-signed inbox 2)))
                       (row (and place (take-signed inbox 2))))
                  (make-event :key :key (make-key base :ctrl (flag-set-p *key-flags* :ctrl flags)
                                                       :meta (flag-set-p *key-flags* :meta flags)
                                                       :shift (flag-set-p *key-flags* :shift flags)
                                                       :column column :row row))))
          (:resize (make-event :resize :width (take-bounded inbox 2 1 +most-columns+ "a width")
                                       :height (take-bounded inbox 2 1 +most-rows+ "a height")))
          (:paste (let ((more (take-more inbox)))
                    (values (take-text inbox +text-piece+) more)))
          (:drop (let* ((more (take-more inbox))
                        (column (take-number inbox 2)) (row (take-number inbox 2))
                        (files (loop repeat (take-count inbox 2 +most-dropped+ 4)
                                     collect (take-text inbox +most-dropped-name+))))
                   (unless (every #'dropped-name-p files)
                     (malformed "a file dropped whose name is empty or holds a control character"))
                   (values (make-event :drop :files files :column column :row row) more)))
          ((:close :focus) (make-event kind)))
      (message-read inbox))))

;;; Answers, from a client

(defparameter *questions* #(:clipboard :primary :font :font-steps :lend :renderers :measure-drawing)
  "What the editor asks a client, by their numbers in a message: the text of
its clipboard or primary selection, the font it chose given a name, the font
steps it took given a number, whether it gave its terminal back to be lent
to a program, words to show there given (1 when it did), the ways its window
can be drawn (RENDERERS-TEXT), and how it draws one of them, measured
\(FIGURES-TEXT).")

;;; How a client's window draws, said in words

(defconstant +most-renderer-word+ 16 "The most octets of a way of drawing named in a message.")

(defconstant +most-figures-text+ 256 "The most octets of the figures of a window measured.")

(defun renderer-word (renderer)
  "RENDERER, one of *RENDERERS* or NIL, as a message names it (RENDERER-NAME):
\"gl\", or \"\" for NIL."
  (or (renderer-name renderer) ""))

(defun word-renderer (word)
  "The way of drawing (*RENDERERS*) WORD names, as RENDERER-WORD wrote it, or
NIL for any other word: none is made from what a message says."
  (first (find word *renderers* :key #'second :test #'string=)))

(defun renderers-text (renderers in-use)
  "RENDERERS, ways of drawing (*RENDERERS*), and IN-USE, the one asked for or
NIL, as one line of words: \"gl vulkan / gl\"."
  (format nil "~{~a~^ ~} / ~a" (mapcar #'renderer-word renderers) (renderer-word in-use)))

(defun renderers-from-text (text)
  "The ways of drawing and, as a second value, the one asked for that TEXT
names, as RENDERERS-TEXT wrote them; words it does not know left out."
  (let* ((slash (position #\/ text))
         (words (tuatara.text:split-words (subseq text 0 (or slash (length text))))))
    (values (remove nil (mapcar #'word-renderer words))
            (and slash (word-renderer (string-trim " " (subseq text (1+ slash))))))))

(defun figures-text (figures)
  "FIGURES, how a window drew when measured (FRONTEND-MEASURE-DRAWING), as one
line: what drew it, the keys, the frames, then the median and the slowest
times in microseconds; NIL for none."
  (when (and figures (realp (getf figures :median)) (realp (getf figures :slowest)))
    (let ((name (remove-if-not #'alphanumericp (princ-to-string (or (getf figures :renderer) "")))))
      (format nil "~a ~d ~d ~d ~d" (if (plusp (length name)) (subseq name 0 (min 64 (length name))) "-")
              (getf figures :keys 0) (getf figures :frames 0)
              (round (* 1000 (getf figures :median))) (round (* 1000 (getf figures :slowest)))))))

(defun figures-from-text (text)
  "The figures (FRONTEND-MEASURE-DRAWING) TEXT says, as FIGURES-TEXT wrote
them, or NIL when it says something else: every number read as digits alone,
the name as letters and digits alone."
  (let* ((words (tuatara.text:split-words text))
         (numbers (mapcar (lambda (word) (tuatara.text:whole-number word :digits-only t :most-digits 9)) (rest words))))
    (when (and (= 5 (length words))
               (<= 1 (length (first words)) 64)
               (or (string= (first words) "-") (every #'alphanumericp (first words)))
               (every #'identity numbers))
      (destructuring-bind (keys frames median slowest) numbers
        (list :renderer (if (string= (first words) "-") nil (first words))
              :keys keys :frames frames :median (/ median 1000.0) :slowest (/ slowest 1000.0))))))

(defun put-answer (box request answer &key more)
  "Put the answer to request number REQUEST in BOX: ANSWER, NIL, a text (a
piece of it, MORE true when more follows) or an integer."
  (let ((at (begin-message box :answer)))
    (put-number box request 4)
    (etypecase answer
      (null (put-number box 0 1))
      (string (put-number box 1 1) (put-number box (if more 1 0) 1) (put-text box answer +text-piece+))
      (integer (put-number box 2 1) (put-number box (max (- +most-font-steps+) (min +most-font-steps+ answer)) 2)))
    (end-message box at)))

(defun take-answer-message (inbox)
  "Read an answer from INBOX, as PUT-ANSWER put it: its request's number, the
answer, and true when it is a piece of text with more to follow. An integer
is taken within the bounds of a font's steps (+MOST-FONT-STEPS+ either way),
whatever was sent."
  (let ((request (take-number inbox 4)))
    (multiple-value-prog1
        (ecase (take-bounded inbox 1 0 2 "an answer's kind")
          (0 (values request nil nil))
          (1 (let ((more (= 1 (take-bounded inbox 1 0 1 "an answer's flag"))))
               (values request (take-text inbox +text-piece+) more)))
          (2 (values request (max (- +most-font-steps+) (min +most-font-steps+ (take-signed inbox 2))) nil)))
      (message-read inbox))))

;;; Face names, numbered for each connection

(define-record (face-names (:constructor make-face-names ()) (:copier nil))
  "The numbers the messages of one connection give face names by: TABLE from
each name to its number, from 1 in the order the names were first given one
\(0 is no face); FRESH, the names numbered since they were last sent, newest
first."
  (table (make-hash-table :test 'eq) :read-only t :documentation "The number of each face name of NAMES, by name.")
  (count 0 :type fixnum :documentation "How many face names NAMES has numbered.")
  (fresh '() :type list :documentation "The face names NAMES numbered since last sent, newest first."))

(setf (documentation 'make-face-names 'function) "FACE-NAMES with no name numbered yet."
      (documentation 'face-names-p 'function) "True when OBJECT is FACE-NAMES.")

(defun face-name-number (names name)
  "The number NAME, a face name, has in NAMES, given one when it has none; 0
for NIL, and for any name past the +MOST-NAMES+ first."
  (cond ((null name) 0)
        ((gethash name (face-names-table names)))
        ((not (and (symbolp name) (<= (tuatara.text:string-octet-length (symbol-name name)) 128))) 0)
        ((< (face-names-count names) +most-names+)
         (push name (face-names-fresh names))
         (setf (gethash name (face-names-table names)) (incf (face-names-count names))))
        (t 0)))

(defun put-names (box names)
  "Put a message in BOX naming the face names NAMES numbered since it last
did, if any."
  (when (face-names-fresh names)
    (let ((at (begin-message box :names)) (fresh (reverse (face-names-fresh names))))
      (put-number box (length fresh) 2)
      (dolist (name fresh)
        (put-number box (gethash name (face-names-table names)) 2)
        (put-text box (symbol-name name) 128))
      (end-message box at)
      (setf (face-names-fresh names) '()))))

(sb-ext:defglobal **face-names-made** (list 0)
  "How many face names from the editors at the other end of connections this
process has made keywords of, which last as long as it does, in a list.")

(defun received-face-name (name)
  "The face name NAME, as the editor at the other end gave it, stands for here:
the keyword of that name there is, or a new one while this process has made
fewer than +MOST-NAMES+ of them; else NAME itself, a string, which no face
has."
  (or (find-symbol name :keyword)
      (and (< (car **face-names-made**) +most-names+)
           (progn (sb-ext:atomic-incf (car **face-names-made**))
                  (intern name :keyword)))
      name))

(defun take-names (inbox names)
  "Read the face names of a message from INBOX into NAMES, a vector of them
by number; each number is given a name once."
  (loop repeat (take-count inbox 2 +most-names+ 6)
        do (let ((number (take-bounded inbox 2 1 +most-names+ "a face name's number"))
                 (name (take-text inbox 128)))
             (when (svref names number) (malformed "the face name ~d given twice" number))
             (setf (svref names number) (received-face-name name))))
  (message-read inbox))

(defun put-face-spec (box names spec)
  "Put the face spec SPEC, a face name, a list of them or NIL, in BOX, its
names as their NAMES numbers."
  (cond ((null spec) (put-number box 0 1))
        ((atom spec) (put-number box 1 1) (put-number box (face-name-number names spec) 2))
        (t (let ((count (min 255 (length spec))))
             (put-number box 2 1)
             (put-number box count 1)
             (loop for name in spec repeat count do (put-number box (face-name-number names name) 2))))))

(defun take-face-name (inbox names)
  "A face name read from INBOX by its number in NAMES, a vector of names."
  (let ((number (take-bounded inbox 2 0 +most-names+ "a face name's number")))
    (if (zerop number)
        nil
        (or (svref names number) (malformed "the face name ~d, never given" number)))))

(defun take-face-spec (inbox names)
  "A face spec read from INBOX, as PUT-FACE-SPEC put it."
  (ecase (take-bounded inbox 1 0 2 "a face spec")
    (0 nil)
    (1 (take-face-name inbox names))
    (2 (loop repeat (take-count inbox 1 255 2) collect (take-face-name inbox names)))))

;;; Colours, proportions and spans

(defun put-colour (box colour)
  "Put COLOUR, as faces take colours, in BOX; anything else as none."
  (let ((basic (and (keywordp colour) (position colour tuatara.display:*basic-colour-names*))))
    (cond (basic (put-number box 1 1) (put-number box basic 1))
          ((and (integerp colour) (<= 0 colour 255)) (put-number box 2 1) (put-number box colour 1))
          ((tuatara.display:parse-hex-colour colour) (put-number box 3 1) (put-text box colour))
          (t (put-number box 0 1)))))

(defun take-colour (inbox)
  "A colour read from INBOX, as PUT-COLOUR put it."
  (ecase (take-bounded inbox 1 0 3 "a colour")
    (0 nil)
    (1 (svref tuatara.display:*basic-colour-names*
              (take-bounded inbox 1 0 (1- (length tuatara.display:*basic-colour-names*)) "a colour")))
    (2 (take-number inbox 1))
    (3 (let ((colour (take-text inbox 7)))
         (unless (tuatara.display:parse-hex-colour colour) (malformed "a colour that is no #rrggbb"))
         colour))))

(defun put-proportion (box value most)
  "Put VALUE, a rational from 0 to MOST whose denominator is at most 65535 (a
scale, a shift in rows, a picture's place or size), in BOX; anything else as 0."
  (let ((value (if (and (rationalp value) (<= 0 value most) (<= (denominator value) 65535)) value 0)))
    (put-number box (numerator value) 4)
    (put-number box (denominator value) 2)))

(defun take-proportion (inbox most)
  "A rational read from INBOX, as PUT-PROPORTION put it, at most MOST."
  (let* ((numerator (take-number inbox 4))
         (denominator (take-bounded inbox 2 1 65535 "a denominator"))
         (value (/ numerator denominator)))
    (unless (<= value most) (malformed "a proportion of ~a, past ~d" value most))
    value))

(defun put-spans (box names spans)
  "Put SPANS, each (START END FACE), in BOX."
  (put-number box (min +most-characters+ (length spans)) 4)
  (loop for (start end face) in spans repeat +most-characters+
        do (put-bounded box start +most-characters+) (put-bounded box end +most-characters+)
           (put-face-spec box names face)))

(defun take-spans (inbox names)
  "Spans read from INBOX, as PUT-SPANS put them."
  (loop repeat (take-count inbox 4 +most-characters+ 9)
        collect (list (take-bounded inbox 4 0 +most-characters+ "a span's start")
                      (take-bounded inbox 4 0 +most-characters+ "a span's end")
                      (take-face-spec inbox names))))

;;; Faces, as the editor has them

;; Both ends are of one build, the other refused at its hello (TAKE-HELLO), so
;; a way added at the end reaches no client that cannot read it.
(defparameter *underlines* #(nil t :wave :dotted :box :bar)
  "The ways a face is underlined, by their numbers in a message.")

(defun put-face (box names face)
  "Put FACE, a face of TUATARA.DISPLAY, in BOX: its name, colours, flags,
underline, font, height and the face it inherits from, names as their NAMES
numbers."
  (put-number box (face-name-number names (tuatara.display:face-name face)) 2)
  (put-colour box (tuatara.display:face-fg face))
  (put-colour box (tuatara.display:face-bg face))
  (put-flags box 1 *face-flags* :bold (tuatara.display:face-bold face) :italic (tuatara.display:face-italic face)
                                :reverse (tuatara.display:face-reverse face) :dim (tuatara.display:face-dim face)
                                :extend (tuatara.display:face-extend face))
  (put-number box (or (position (tuatara.display:face-underline face) *underlines*) 1) 1)
  (put-colour box (tuatara.display:face-underline-colour face))
  (let ((font (tuatara.display:face-font face)))
    (put-text box (if (and (stringp font) (<= (tuatara.text:string-octet-length font) 256)) font "")))
  (put-proportion box (or (tuatara.display:face-height face) 0) 3)
  (put-number box (face-name-number names (tuatara.display:face-inherit face)) 2))

(defun take-face (inbox names)
  "A face read from INBOX, as PUT-FACE put it, as a list: its name, then its
attributes as SET-FACE-ATTRIBUTES takes them."
  (let ((name (or (take-face-name inbox names) (malformed "a face with no name")))
        (fg (take-colour inbox)) (bg (take-colour inbox))
        (flags (take-flags inbox 1 *face-flags* "a face's flags"))
        (underline (svref *underlines* (take-bounded inbox 1 0 (1- (length *underlines*)) "an underline")))
        (underline-colour (take-colour inbox))
        (font (take-font-name inbox))
        (height (take-proportion inbox 3))
        (inherit (take-face-name inbox names)))
    (list name :fg fg :bg bg :bold (flag-set-p *face-flags* :bold flags) :italic (flag-set-p *face-flags* :italic flags)
               :reverse (flag-set-p *face-flags* :reverse flags) :dim (flag-set-p *face-flags* :dim flags)
               :extend (flag-set-p *face-flags* :extend flags)
               :underline underline :underline-colour underline-colour
               :font font :height (and (> height 1) (min height 3))
               :inherit (and (symbolp inherit) inherit))))

;;; A frame, painted: what the painter interface was called with between its beginning and its end

(defparameter *cursor-shapes* #(:block :bar :underline :hidden)
  "The cursor's shapes, by their numbers in a message.")

(defun put-row-call (box names row string face spans scales over parts)
  "Put in BOX the painting of ROW (FRONTEND-PUT-ROW with STRING, FACE, SPANS,
SCALES, OVER and PARTS)."
  (put-number box 1 1)
  (put-number box row 2)
  (put-text box string +most-characters+)
  (put-face-spec box names face)
  (put-spans box names spans)
  (put-number box (min 4096 (length scales)) 2)
  (loop for (start end scale shift height) in scales repeat 4096
        do (put-bounded box start +most-columns+) (put-bounded box end +most-columns+)
           (put-proportion box scale 3) (put-proportion box shift +most-rows+) (put-proportion box height 3))
  (put-number box (min 4096 (length over)) 2)
  (loop for (left text over-spans) in over repeat 4096
        do (put-bounded box left +most-columns+) (put-text box text +most-characters+) (put-spans box names over-spans))
  (put-number box (min 4096 (length parts)) 2)
  (loop for part in parts repeat 4096 do (put-bounded box part +most-columns+)))

(defun put-kept-row-call (box row)
  "Put in BOX the painting of ROW as the frame before painted it."
  (put-number box 2 1)
  (put-number box row 2))

(defun put-cursor-call (box row column shape colour)
  "Put in BOX the cursor placed (FRONTEND-SET-CURSOR with ROW, COLUMN, SHAPE and COLOUR)."
  (put-number box 3 1)
  (put-number box (max (- +most-place+) (min +most-place+ row)) 4)
  (put-number box (max (- +most-place+) (min +most-place+ column)) 4)
  (put-number box (or (position shape *cursor-shapes*) 0) 1)
  (put-colour box colour))

(defun put-picture-call (box id row column columns rows offset)
  "Put in BOX the picture numbered ID shown (FRONTEND-PUT-IMAGE with ROW,
COLUMN, COLUMNS, ROWS and OFFSET, each a whole number of cells or, placed
exactly in a window, parts of one); its pixels go in messages of their own
\(PUT-PICTURE, or for a client on another machine PUT-PICTURE-BEGIN)."
  (put-number box 4 1)
  (put-number box id 4)
  (put-proportion box row +most-rows+)
  (put-proportion box column +most-columns+)
  (put-proportion box columns +most-columns+)
  (put-proportion box rows +most-rows+)
  (put-number box (if offset 1 0) 1)
  (when offset
    (put-proportion box (first offset) +most-place+)
    (put-proportion box (second offset) +most-place+)))

(defun take-row-call (inbox names)
  "A row's painting read from INBOX, as PUT-ROW-CALL put it: (ROW STRING
FACE SPANS SCALES OVER PARTS)."
  (list (take-bounded inbox 2 0 (1- +most-rows+) "a row")
        (take-text inbox +most-characters+)
        (take-face-spec inbox names)
        (take-spans inbox names)
        (loop repeat (take-count inbox 2 4096 26)
              collect (list (take-bounded inbox 4 0 +most-columns+ "a column")
                            (take-bounded inbox 4 0 +most-columns+ "a column")
                            (take-proportion inbox 3) (take-proportion inbox +most-rows+) (take-proportion inbox 3)))
        (loop repeat (take-count inbox 2 4096 12)
              collect (list (take-bounded inbox 4 0 +most-columns+ "a column")
                            (take-text inbox +most-characters+) (take-spans inbox names)))
        (loop repeat (take-count inbox 2 4096 4) collect (take-bounded inbox 4 0 +most-columns+ "a column"))))

(defun take-place-signed (inbox)
  "A signed place read from INBOX, as the cursor's row or column, held to
+MOST-PLACE+ either way."
  (let ((value (take-signed inbox 4)))
    (unless (<= (- +most-place+) value +most-place+) (malformed "a place of ~d" value))
    value))

(defun take-frame (inbox names kept pictures)
  "The calls of a frame read from INBOX, in order, each (:ROW ROW STRING FACE
SPANS SCALES OVER PARTS), (:CURSOR ROW COLUMN SHAPE COLOUR) or (:PICTURE
IMAGE ROW COLUMN COLUMNS ROWS OFFSET). KEPT, a vector of the rows painted
last by row, is brought up to date and gives each row painted as before;
PICTURES, a list of the pictures sent, gives each picture by its number."
  (loop until (= (inbox-at inbox) (inbox-stop inbox))
        collect (ecase (take-bounded inbox 1 1 4 "a call")
                  (1 (let ((call (take-row-call inbox names)))
                       (setf (svref kept (first call)) call)
                       (cons :row call)))
                  (2 (let ((row (take-bounded inbox 2 0 (1- +most-rows+) "a row")))
                       (cons :row (or (svref kept row) (malformed "row ~d painted as before, never painted" row)))))
                  (3 (list :cursor (take-place-signed inbox) (take-place-signed inbox)
                           (svref *cursor-shapes* (take-bounded inbox 1 0 (1- (length *cursor-shapes*)) "a shape"))
                           (take-colour inbox)))
                  (4 (let* ((id (take-number inbox 4))
                            (image (or (find id pictures :key #'image-id) (malformed "picture ~d, never sent" id)))
                            (row (take-proportion inbox +most-rows+))
                            (column (take-proportion inbox +most-columns+))
                            (columns (take-proportion inbox +most-columns+))
                            (rows (take-proportion inbox +most-rows+))
                            (offset (and (= 1 (take-bounded inbox 1 0 1 "an offset's flag"))
                                         (list (take-proportion inbox +most-place+)
                                               (take-proportion inbox +most-place+)))))
                       (list :picture image row column columns rows offset))))))

;;; Pictures

(defun put-picture (box image let-go)
  "Put a message in BOX sending IMAGE: its number, size and channels, its
pixels passed as a sealed file in memory with it, and the number of the
picture the client lets go of to keep it, LET-GO, or NIL for none."
  (let* ((pixels (image-pixels image))
         (octets (if (typep pixels 'tuatara.text:octets) pixels (coerce pixels 'tuatara.text:octets)))
         (fd (tuatara.io:memory-file "tuatara picture" octets :kept nil))
         (at (begin-message box :picture)))
    (push (cons at fd) (outbox-descriptors box))
    (put-number box (image-id image) 4)
    (put-number box (image-width image) 4)
    (put-number box (image-height image) 4)
    (put-number box (image-channels image) 1)
    (put-number box (if let-go 1 0) 1)
    (put-number box (or let-go 0) 4)
    (end-message box at)))

(defun take-picture (inbox)
  "A picture read from INBOX, as PUT-PICTURE put it, its pixels from the
first descriptor passed, and as a second value the number of the picture to
let go of, or NIL; malformed unless that file is sealed and holds the pixels
its size says, no more and no less."
  (let* ((id (take-number inbox 4))
         (width (take-bounded inbox 4 1 +most-picture-side+ "a picture's width"))
         (height (take-bounded inbox 4 1 +most-picture-side+ "a picture's height"))
         (channels (take-bounded inbox 1 3 4 "a picture's channels"))
         (letting-go (= 1 (take-bounded inbox 1 0 1 "a flag")))
         (let-go (let ((number (take-number inbox 4))) (and letting-go number)))
         (count (* width height channels)))
    (message-read inbox)
    (unless (<= count +most-picture-octets+) (malformed "a picture of ~d octets" count))
    (let ((fd (or (pop (inbox-descriptors inbox)) (malformed "a picture with no pixels passed"))))
      (unwind-protect
           (let ((size (tuatara.io:sealed-file-size fd)))
             (unless (eql size count) (malformed "a picture's pixels, ~a octets for ~d" size count))
             (let ((pixels (tuatara.text:make-octets count)))
               (unless (= count (tuatara.io:read-fd-at fd pixels 0)) (malformed "a picture's pixels cut short"))
               (values (%make-image width height channels pixels id) let-go)))
        (close-descriptors (list fd))))))

;;; Pictures for a client on another machine: a descriptor does not cross ssh, so the pixels go as bytes.
;;; The pixels are packed by DEFLATE; what a client unpacks is only ever rows of pixels,
;;; no picture format and nothing that is drawn by a program.

(defun rows-against-above (pixels stride &key back)
  "PIXELS, a picture's rows of STRIDE octets, in a vector of their own, each
octet less the octet above it (the first row as it is), which packs much
smaller; with BACK, changed in place from that again to the pixels."
  (declare (type tuatara.text:octets pixels) (type (and fixnum (integer 1)) stride))
  (let* ((length (length pixels))
         (out (if back pixels (tuatara.text:make-octets length))))
    (declare (type tuatara.text:octets out) (type fixnum length))
    (if back
        (loop for at of-type fixnum from stride below length
              do (setf (aref out at) (logand 255 (+ (aref out at) (aref out (- at stride))))))
        (progn
          (replace out pixels :end2 (min stride length))
          (loop for at of-type fixnum from stride below length
                do (setf (aref out at) (logand 255 (- (aref pixels at) (aref pixels (- at stride))))))))
    out))

(defun packed-picture (image)
  "The octets IMAGE is sent as to a client on another machine: its rows
against those above (ROWS-AGAINST-ABOVE), deflated."
  (let ((pixels (image-pixels image)))
    (tuatara.io:deflate (rows-against-above (if (typep pixels 'tuatara.text:octets)
                                                pixels
                                                (coerce pixels 'tuatara.text:octets))
                                            (* (image-width image) (image-channels image))))))

(defconstant +first-picture-room+ 65536
  "How many octets of room a picture coming from another machine is given at
first: the room grows only as its pieces come.")

(define-record (arriving-picture (:constructor make-arriving-picture
                                    (id width height channels total
                                     &aux (octets (tuatara.text:make-octets (min total +first-picture-room+)))))
                                (:copier nil))
  "A picture coming to a client from an editor on another machine: its ID,
size and CHANNELS, the TOTAL of its packed octets, and OCTETS, the first
FILLED of them come so far, in order. Once all have come it is unpacked by
THREAD, unless CANCELLED, told to forget it meanwhile."
  (id 0 :type (unsigned-byte 32) :read-only t :documentation "The number the picture arriving is sent by.")
  (width 0 :type fixnum :read-only t :documentation "The picture arriving's width in pixels.")
  (height 0 :type fixnum :read-only t :documentation "The picture arriving's height in pixels.")
  (channels 0 :type fixnum :read-only t :documentation "The octets of each pixel of the picture arriving.")
  (total 0 :type fixnum :read-only t :documentation "How many packed octets the picture arriving goes in.")
  (octets nil :type tuatara.text:octets :documentation "The packed octets of the picture arriving
come so far, and room.")
  (filled 0 :type fixnum :documentation "How many of the picture arriving's packed octets have come.")
  (cancelled nil :documentation "True when the client was told to forget
the picture unpacking.")
  (thread nil :documentation "The thread unpacking the picture arriving, once it is whole."))

(setf (documentation 'make-arriving-picture 'function)
      "An ARRIVING-PICTURE of TOTAL packed octets, given room for the first of them.")

(defun put-picture-begin (box id width height channels total)
  "Begin sending in BOX the picture numbered ID, WIDTH by HEIGHT pixels of
CHANNELS octets each, packed in TOTAL octets to follow (PUT-PICTURE-PIECE-OF)."
  (let ((at (begin-message box :picture-begin)))
    (put-number box id 4)
    (put-number box width 4)
    (put-number box height 4)
    (put-number box channels 1)
    (put-number box total 4)
    (end-message box at)))

(defun take-picture-begin (inbox)
  "An ARRIVING-PICTURE read from INBOX, as PUT-PICTURE-BEGIN put it, held to
the size and octets a client takes from another machine before any room is
made for it. Malformed when past them."
  (let* ((id (take-number inbox 4))
         (width (take-bounded inbox 4 1 +most-far-picture-side+ "a picture's width"))
         (height (take-bounded inbox 4 1 +most-far-picture-side+ "a picture's height"))
         (channels (take-bounded inbox 1 3 4 "a picture's channels"))
         (count (* width height channels))
         ;; packed octets may pass the pixels a little, a block's words stored for what does not pack
         (total (take-bounded inbox 4 1 (+ count (ash count -12) 4096) "a picture's packed octets")))
    (message-read inbox)
    (unless (<= count +most-far-picture-octets+) (malformed "a picture of ~d octets" count))
    (make-arriving-picture id width height channels total)))

(defun put-picture-piece-of (box id octets start end)
  "Put in BOX the fields of the next octets of the picture numbered ID: OCTETS
from START below END, where START is how many were sent before."
  (put-number box id 4)
  (put-number box start 4)
  (put-octets box octets start end))

(defun take-picture-piece (inbox arriving)
  "Read the next octets of the picture ARRIVING from INBOX, as
PUT-PICTURE-PIECE-OF put them, in order and within its octets; true when they
were the last. Malformed for a piece of any other picture or place."
  (let ((id (take-number inbox 4)) (start (take-number inbox 4)))
    (unless (= id (arriving-picture-id arriving)) (malformed "a piece of picture ~d, while another comes" id))
    (unless (= start (arriving-picture-filled arriving)) (malformed "a piece of a picture from octet ~d" start))
    (let* ((count (- (inbox-stop inbox) (inbox-at inbox)))
           (total (arriving-picture-total arriving))
           (end (+ start count)))
      (unless (and (plusp count) (<= end total)) (malformed "a piece of ~d octets, past its picture" count))
      (when (> end (length (arriving-picture-octets arriving)))
        (setf (arriving-picture-octets arriving)
              (replace (tuatara.text:make-octets (min total
                                                      (max end (* 2 (length (arriving-picture-octets arriving))))))
                       (arriving-picture-octets arriving) :end2 start)))
      (replace (arriving-picture-octets arriving) (inbox-octets inbox)
               :start1 start :start2 (take-place inbox count) :end2 (inbox-stop inbox))
      (setf (arriving-picture-filled arriving) end)
      (= end total))))

(defun arrived-picture (arriving)
  "The picture ARRIVING, whole, as the IMAGE it stands for: unpacked to
exactly the pixels its size says and no more. Malformed when it does not
unpack to that."
  (let* ((stride (* (arriving-picture-width arriving) (arriving-picture-channels arriving)))
         (count (* stride (arriving-picture-height arriving)))
         (pixels (handler-case (tuatara.io:inflate (arriving-picture-octets arriving)
                                                   :end (arriving-picture-filled arriving) :limit count :size count)
                   (tuatara.io:zip-error (condition) (malformed "a picture that does not unpack: ~a" condition)))))
    (unless (= (length pixels) count) (malformed "a picture of ~d octets, for ~d" (length pixels) count))
    (%make-image (arriving-picture-width arriving) (arriving-picture-height arriving)
                 (arriving-picture-channels arriving)
                 (rows-against-above pixels stride :back t) (arriving-picture-id arriving))))
