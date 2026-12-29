;;;; lisp/editing/enchant.lisp --- Words checked by enchant, on a thread of its own, the answers kept.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; enchant (libenchant-2) chooses a speller for each language, nuspell,
;;;; hunspell, aspell or another, finds its dictionaries, and keeps the
;;;; personal word lists (~/.config/enchant/LANGUAGE.dic), the same lists
;;;; Emacs's jinx adds to. It is called directly, no speller program started.
;;;; Its calls are made on one thread only, which owns it: a word asked about
;;;; is answered there and the answer kept, so that the editor looks it up
;;;; again without waiting. The way of checking is jinx's (minad/jinx, by
;;;; Daniel Mendler), which binds enchant directly too.

(in-package #:tuatara.defaults)

(defvar *enchant-library* "libenchant-2.so.2"
  "The enchant library spelling is checked with; one that cannot be loaded
leaves the editor without spelling, which says so.")

(defvar *spelling-answers* (make-hash-table :test 'equal :synchronized t)
  "For each list of languages, as their names joined by spaces, a table of the
words asked about: :RIGHT, :WRONG, or :ASKED while the answer is on its way.")

(defvar *speller* nil
  "The thread enchant is called on, and its mailbox of work, a cons; NIL until spelling is first wanted.")

(defvar *speller-lock* (sb-thread:make-mutex :name "speller")
  "Held while the speller thread is started.")

(defvar *enchant-broker* nil
  "enchant's broker, made on the speller thread, which alone uses it; NIL before.")

(defvar *enchant-dictionaries* (make-hash-table :test 'equal)
  "On the speller thread: each language asked for, its enchant dictionary or :MISSING.")

(defparameter *longest-word* 64
  "Characters a word may have to be checked; a longer run of letters is not a word to spell.")

(defvar *spelling-draining* nil
  "True while the speller has been given SPELLING-DRAIN to run.")

(defvar *spelling-wanted-lock* (sb-thread:make-mutex :name "spelling wanted")
  "Held while *SPELLING-WANTED*, *SPELLING-WAITING* and *SPELLING-DRAINING* are
read or changed.")

(defun speller-mailbox ()
  "The speller thread's mailbox, the thread started the first time."
  (sb-thread:with-mutex (*speller-lock*)
    ;; a speller thread that ended (its memory exhausted, say) is started again
    (when (and *speller* (not (sb-thread:thread-alive-p (car *speller*))))
      (setf *speller* nil *enchant-broker* nil)
      (clrhash *enchant-dictionaries*)
      (sb-thread:with-mutex (*spelling-wanted-lock*) (setf *spelling-draining* nil)))
    (cdr (or *speller*
             (let ((mailbox (sb-concurrency:make-mailbox :name "speller")))
               (setf *speller*
                     (cons (tuatara.runtime:make-guarded-thread
                            (lambda ()
                              (loop (let ((work (sb-concurrency:receive-message mailbox)))
                                      (handler-case (funcall work)
                                        (error (e)
                                          (tuatara.runtime:debug-report :spelling "~a"
                                                                        (tuatara.runtime:failure-words e)))))))
                            :name "tuatara speller" :kept t)
                           mailbox)))))))

(defun speller-run (function)
  "Have the speller thread call FUNCTION, of no arguments, after the work
given it before; returns a cons whose car is set to FUNCTION's value and whose
cdr to T once it has run (read it with PUBLISHED before the car)."
  (let ((answer (cons nil nil)))
    (sb-concurrency:send-message (speller-mailbox)
                                 (lambda () (unwind-protect (setf (car answer) (funcall function))
                                              (publish (cdr answer) t))))
    answer))

(defun languages-key (languages)
  "LANGUAGES, a list of names such as \"en_NZ\", as the key of *SPELLING-ANSWERS*."
  (format nil "~{~a~^ ~}" languages))

(defun spelling-table (languages &optional buffer)
  "The answers kept for LANGUAGES: those of *SPELLING-ANSWERS*, or for the
words of BUFFER when it holds decrypted text (TUATARA.IO:BUFFER-PLAINTEXT-P)
a table of its own, which goes when it is killed (SPELLING-FORGET-BUFFER)."
  (let ((key (languages-key languages))
        (tables (if (and buffer (tuatara.io:buffer-plaintext-p buffer))
                    (or (tuatara.buffer:buffer-local buffer :spelling-answers)
                        (setf (tuatara.buffer:buffer-local buffer :spelling-answers)
                              (make-hash-table :test 'equal :synchronized t)))
                    *spelling-answers*)))
    (or (gethash key tables)
        (setf (gethash key tables) (make-hash-table :test 'equal :synchronized t)))))

(defun spelling-forget-buffer (buffer)
  "Drop the answers kept for the words of BUFFER alone (SPELLING-TABLE)."
  (setf (tuatara.buffer:buffer-local buffer :spelling-answers) nil))

(defun enchant-p ()
  "True when enchant is loaded, loading it the first time (FOREIGN-LIBRARY-P)."
  (and *enchant-library* (foreign-library-p *enchant-library*)))

(tuatara.runtime:define-c-function ("enchant_broker_init" %enchant-broker-init) :pointer
  "A new enchant broker, which finds the dictionaries.")

(tuatara.runtime:define-c-function ("enchant_broker_request_dict" %enchant-request-dictionary) :pointer
  "BROKER's dictionary for the language named TAG (en_NZ), or a null pointer."
  (broker :pointer) (tag :string))

(tuatara.runtime:define-c-function ("enchant_dict_check" %enchant-check) :int
  "0 when DICTIONARY takes WORD as spelt right, above 0 when it does not, below
0 for an error; LENGTH -1 for the whole of WORD."
  (dictionary :pointer) (word :string) (length sb-alien:long))

(tuatara.runtime:define-c-function ("enchant_dict_suggest" %enchant-suggest) :pointer
  "DICTIONARY's suggestions for WORD, a list of strings whose length goes
where COUNT points; LENGTH -1 for the whole of WORD."
  (dictionary :pointer) (word :string) (length sb-alien:long) (count :pointer))

(tuatara.runtime:define-c-function ("enchant_dict_free_string_list" %enchant-free-list) :void
  "Free LIST, suggestions DICTIONARY gave."
  (dictionary :pointer) (list :pointer))

(tuatara.runtime:define-c-function ("enchant_dict_add_to_session" %enchant-add-to-session) :void
  "Have DICTIONARY take WORD as right while the editor runs; LENGTH -1 for the whole of WORD."
  (dictionary :pointer) (word :string) (length sb-alien:long))

(tuatara.runtime:define-c-function ("enchant_dict_add" %enchant-add) :void
  "Have DICTIONARY take WORD as right from now on, in its personal word list;
LENGTH -1 for the whole of WORD."
  (dictionary :pointer) (word :string) (length sb-alien:long))

(defun enchant-dictionary (language)
  "On the speller thread: LANGUAGE's enchant dictionary, asked for the first
time it is wanted; NIL when enchant has none for it."
  (unless *enchant-broker*
    (setf *enchant-broker* (%enchant-broker-init)))
  (let ((dictionary (or (gethash language *enchant-dictionaries*)
                        (setf (gethash language *enchant-dictionaries*)
                              (let ((pointer (%enchant-request-dictionary *enchant-broker* language)))
                                (if (tuatara.runtime:null-pointer-p pointer) :missing pointer))))))
    (and (not (eq dictionary :missing)) dictionary)))

(defun enchant-right-p (dictionary word)
  "On the speller thread: true when DICTIONARY takes WORD as spelt right, or
cannot tell (an error of the dictionary's): only a word it knows to be wrong is
marked."
  (<= (%enchant-check dictionary word -1) 0))

(defun enchant-suggestions (dictionary word)
  "On the speller thread: what DICTIONARY suggests for WORD, best first, as strings."
  (sb-alien:with-alien ((count sb-alien:unsigned-long 0))
    (let ((list (%enchant-suggest dictionary word -1 (sb-alien:alien-sap (sb-alien:addr count)))))
      (unless (tuatara.runtime:null-pointer-p list)
        (prog1 (loop with strings = (sb-alien:sap-alien list (* (sb-alien:c-string :external-format :utf-8)))
                     for i below count
                     collect (sb-alien:deref strings i))
          (%enchant-free-list dictionary list))))))

(defun enchant-add (dictionary word &key session)
  "On the speller thread: have DICTIONARY take WORD as right from now on, in
its personal word list, kept on disk; with SESSION, only while the editor runs."
  (if session
      (%enchant-add-to-session dictionary word -1)
      (%enchant-add dictionary word -1)))

(defun spelling-of (languages word)
  "On the speller thread: :RIGHT when one of LANGUAGES' dictionaries takes
WORD as right, else :WRONG; :RIGHT when none of them has a dictionary."
  (let ((dictionaries (remove nil (mapcar #'enchant-dictionary languages))))
    (if (or (null dictionaries) (some (lambda (d) (enchant-right-p d word)) dictionaries)) :right :wrong)))

(defvar *spelling-generation* (list 0)
  "In its car, a count of the times answers about words came in or a word was
taken as right: what a window was found to show spelt wrong before a change
of it may differ.")

(defun spelling-known (languages word &optional buffer)
  "What is known of WORD's spelling in LANGUAGES, among the answers kept for
BUFFER's words (SPELLING-TABLE): :RIGHT, :WRONG, or NIL while it has not been
answered."
  (let ((answer (gethash word (spelling-table languages buffer))))
    (and (not (eq answer :asked)) answer)))

(defparameter *spelling-answers-limit* 500000
  "Words whose answers are kept for one list of languages; past it they are
dropped, and the words shown asked about again, so that reading through a
file of many different words does not fill the memory.")

(defparameter *spelling-backlog* 4
  "Lots of words asked about that may wait for the speller; an older one is
dropped when a newer comes, its words asked again only if they are shown
again: the words on the screen are answered first, however fast it moves.")

(defvar *spelling-wanted* '()
  "The lots of words waiting for the speller, newest first, each (LANGUAGES
TABLE SECRET . WORDS), SECRET true for words of a text kept secret; taken
newest first by SPELLING-DRAIN.")

(defvar *spelling-waiting* '()
  "The buffers showing words that had no answer when they were last shown,
since the editor was last woken with answers (SPELLING-ANSWERED). While there
are any, SPELLING-DRAIN runs or is about to.")

(defun spelling-answered (buffers)
  "On the speller thread: have the editor show the answers in BUFFERS, those
whose words waited for some."
  (sb-ext:atomic-incf (car *spelling-generation*))
  (when buffers
    (ignoring-errors-reported ("waking the editor for the spelling")
      (tuatara.runtime:host-wake tuatara.runtime:*host* buffers))))

(defun spelling-drain ()
  "On the speller thread: answer the lots of words waiting, the newest first,
the editor woken after each for the buffers with words waiting, until none is
left. A buffer waiting for a later lot asks again as it is shown. A lot whose
words cannot be answered (the speller failing) has them taken as right, so
that they are not asked again and again, and the words after it are still
answered. Ended another way, the words of the lot in hand are left unasked, to
be asked again when they are shown."
  (let ((done nil) (lot nil))
    (unwind-protect
         (loop
           (setf lot (sb-thread:with-mutex (*spelling-wanted-lock*)
                       ;; a buffer that came to wait as the last lot was answered: once more round, for it alone
                       (or (pop *spelling-wanted*)
                           (and *spelling-waiting* (list '() nil nil))
                           (progn (setf *spelling-draining* nil) nil))))
           (unless lot (setf done t) (return))
           (destructuring-bind (languages table secret . words) lot
             (handler-case
                 (dolist (w words)
                   (when (eq (gethash w table) :asked) (setf (gethash w table) (spelling-of languages w))))
               (error (e)
                 (let ((*secret-at-hand* (or *secret-at-hand* secret)))
                   (tuatara.runtime:debug-report :spelling "~a" (tuatara.runtime:failure-words e)))
                 (dolist (w words) (when (eq (gethash w table) :asked) (setf (gethash w table) :right))))))
           (setf lot nil)
           (spelling-answered (sb-thread:with-mutex (*spelling-wanted-lock*) (shiftf *spelling-waiting* '()))))
      ;; ended any other way: the words in hand left unasked, and the next asked about start it again
      (unless done
        (when lot
          (let ((table (second lot)))
            (dolist (w (cdddr lot)) (when (eq (gethash w table) :asked) (remhash w table)))))
        (sb-thread:with-mutex (*spelling-wanted-lock*) (setf *spelling-draining* nil))))))

(defun spelling-ask (languages words &optional buffer)
  "Have WORDS checked in LANGUAGES on the speller thread, those not yet asked
about among the answers kept for BUFFER's words (SPELLING-TABLE); when they
are answered, also those asked about for another buffer, the frames showing
BUFFER are drawn again (SPELLING-ANSWERED). The newest asked are answered
first (*SPELLING-BACKLOG*). Returns true when some were asked about; nothing
is asked, or marked as asked, without enchant."
  (let ((table (and (enchant-p) (spelling-table languages buffer))))
    (when (and table (> (hash-table-count table) *spelling-answers-limit*)) (clrhash table))
    (let ((new '()))
      (when table
        (dolist (w words)
          (unless (gethash w table)
            (setf (gethash w table) :asked)
            (push w new))))
      (when (and table words (or new buffer))
        (let ((start nil))
          (sb-thread:with-mutex (*spelling-wanted-lock*)
            (when buffer (pushnew buffer *spelling-waiting*))
            (when new (push (list* languages table *secret-at-hand* new) *spelling-wanted*))
            ;; the oldest lots over the backlog: dropped, their words to be asked again when shown
            (let ((old (nthcdr *spelling-backlog* *spelling-wanted*)))
              (when old
                (setf *spelling-wanted* (ldiff *spelling-wanted* old))
                (loop for (nil old-table nil . old-words) in old
                      do (dolist (w old-words) (when (eq (gethash w old-table) :asked) (remhash w old-table))))))
            (unless *spelling-draining* (setf *spelling-draining* t start t)))
          (when start (speller-run #'spelling-drain)))
        (and new t)))))

(defun spelling-suggest (languages word)
  "Suggestions for WORD from LANGUAGES' dictionaries, worked out on the
speller thread: returns what SPELLER-RUN does, its car a list of (SUGGESTION
. LANGUAGE), the best of each language first, none twice."
  (speller-run (lambda ()
                 (let ((seen '()))
                   (loop for language in languages
                         for dictionary = (enchant-dictionary language)
                         when dictionary
                           append (loop for s in (enchant-suggestions dictionary word)
                                        unless (member s seen :test #'string=)
                                          collect (progn (push s seen) (cons s language))))))))

(defun spelling-add (languages word language &key session buffer)
  "Have WORD taken as right: added to LANGUAGE's personal word list, kept on
disk; with SESSION, to every one of LANGUAGES' dictionaries until the editor
quits. Done on the speller thread; the answers kept say so at once, BUFFER's
among them (SPELLING-TABLE)."
  ;; right at once wherever the dictionaries it went into are asked: LANGUAGE's, or for the session LANGUAGES'
  (let ((into (if session languages (list language))))
    (flet ((mark (tables)
             (maphash (lambda (key table)
                        (when (and (intersection into (uiop:split-string key :separator " ") :test #'string=)
                                   (eq (gethash word table) :wrong))
                          (setf (gethash word table) :right)))
                      tables)))
      (mark *spelling-answers*)
      (dolist (b tuatara.buffer:*buffers*)
        (let ((own (tuatara.buffer:buffer-local b :spelling-answers)))
          (when own (mark own))))))
  (setf (gethash word (spelling-table languages buffer)) :right)
  (sb-ext:atomic-incf (car *spelling-generation*))
  ;; the word may be shown in any buffer
  (incf *display-generation*)
  (speller-run (lambda ()
                 (if session
                     (dolist (l languages)
                       (let ((d (enchant-dictionary l))) (when d (enchant-add d word :session t))))
                     (let ((d (enchant-dictionary language))) (when d (enchant-add d word)))))))
