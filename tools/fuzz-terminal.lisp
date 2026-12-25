;;;; tools/fuzz-terminal.lisp --- Fuzz the terminal library with a program's output.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded by tools/fuzz-lisp.sh terminal, after tools/fuzz-common.lisp. Each
;;;; round makes a program's output of pieces chosen at random from SEED (links,
;;;; columns changed, scroll regions, the other screen, pictures, colours, marks
;;;; on characters, clears, cursor moves, resets), spoils it one time in three,
;;;; and gives it to a new terminal as M-x terminal's reader does, in blocks,
;;;; the terminal resized between them, its screen drawn and its text read. A
;;;; resize is written in the output as a title of its own (RESIZE-OCTETS), so
;;;; that the octets kept hold the whole round. A failure is an error, a round
;;;; past the deadline, the heap growing past the cap, or the process taking
;;;; more than *MOST-MEMORY* octets. The library ends the process when it finds
;;;; itself wrong: build/fuzz/terminal-home/last.bin (*LAST-OUTPUT*) then holds
;;;; the round's output.

(defpackage #:tuatara.fuzz-terminal
  (:use #:cl #:tuatara.fuzz)
  (:documentation "The terminal library's fuzzer, run by tools/fuzz-lisp.sh terminal."))

(in-package #:tuatara.fuzz-terminal)

(check-reaches)

(defparameter *most-memory* (* 3 1024 1024 1024)
  "The most octets of memory the process may have at once, the Lisp heap among them.")

(defparameter *last-output*
  (merge-pathnames "last.bin" (uiop:ensure-directory-pathname (sb-ext:posix-getenv "FUZZ_HOME")))
  "The file that holds the output of the round under way.")

(defun one-of (&rest things)
  "One of THINGS, chosen at random."
  (nth (pick (length things)) things))

(defun some-number ()
  "A number as a sequence may carry it: small mostly, at times one at the edge of what a field holds."
  (case (pick 12)
    (0 (one-of 0 65535 65536 2147483647 4294967295))
    (1 (pick 100000))
    (2 (pick 1000))
    (t (pick 140))))

(defun control (&rest parts)
  "A control sequence: ESC [ and PARTS, each written as PRINC does."
  (format nil "~c[~{~a~}" #\Escape parts))

(defun string-sequence (kind text)
  "The sequence ESC KIND TEXT, ended as strings are (ESC \\)."
  (format nil "~c~a~a~c\\" #\Escape kind text #\Escape))

(defun line-ends (count)
  "COUNT ends of lines, as a terminal's program writes them."
  (format nil "~v@{~a~:*~}" (max 1 count) (coerce '(#\Return #\Newline) 'string)))

(defun links ()
  "Many links, most to an address of their own, with ends of lines among them."
  (with-output-to-string (out)
    (let ((from (pick 5000)) (long (if (zerop (pick 10)) (pick 2000) 0)) (same (zerop (pick 6))))
      (dotimes (i (one-of (pick 20) (pick 400) (pick 2500)))
        (write-string (string-sequence "]" (format nil "8;~a;https://e/~d~a"
                                                   (if (zerop (pick 8)) (format nil "id=~d" (pick 50)) "")
                                                   (if same from (+ from i))
                                                   (make-string (if (plusp long) (pick long) 0) :initial-element #\y)))
                      out)
        (write-string (one-of "a" "a" "a" "b漢" "word") out)
        (unless (zerop (pick 20)) (write-string (string-sequence "]" "8;;") out))
        (when (zerop (pick 300)) (write-string (line-ends (pick 220)) out))))))

(defun columns ()
  "The columns made 132 or 80 by the program, allowed first."
  (format nil "~a~a" (if (zerop (pick 5)) "" (control "?40h")) (control "?3" (one-of "h" "l"))))

(defun colours ()
  "Characters each of a look of its own."
  (with-output-to-string (out)
    (dotimes (i (one-of (pick 20) (pick 1500)))
      (write-string (control (one-of 38 48 58) ";2;" (pick 256) ";" (pick 256) ";" (pick 256) "m"
                             (one-of "x" "漢" (control (pick 10) "mz")))
                    out))))

(defun marks ()
  "Characters with marks on them, and emoji joined into one."
  (with-output-to-string (out)
    (dotimes (i (one-of (pick 10) (pick 400)))
      (write-char (one-of #\a #\漢 (code-char #x1F468)) out)
      (dotimes (k (one-of 1 3 (pick 40)))
        (write-char (one-of (code-char (+ #x300 (pick 100))) (code-char #x200D) (code-char #xFE0F)
                            (code-char #x1F469))
                    out)))))

(defun moves ()
  "The cursor moved, and lines and characters put in, taken out, cleared and scrolled."
  (with-output-to-string (out)
    (dotimes (i (1+ (pick 30)))
      (write-string (one-of (control (some-number) ";" (some-number) "H")
                            (control (some-number)
                                     (one-of "A" "B" "C" "D" "E" "F" "G" "I" "L" "M" "P" "S" "T" "X" "Z" "@" "b" "d"
                                             "e" "`"))
                            (control (one-of 0 1 2 3 22) (one-of "J" "K")) (control "?" (pick 4) (one-of "J" "K"))
                            (format nil "~c~a" #\Escape (one-of "M" "D" "E" "7" "8" "H" "#8" "V" "W" "=" "(0" "(B"))
                            (control (pick 3) "\"q") (control (one-of 0 3) "g")
                            (string (code-char (one-of 7 8 9 11 12 14 15))))
                    out)
      (when (zerop (pick 3))
        (write-string (make-string (pick 300) :initial-element (one-of #\w #\漢 #\Space)) out)))))

(defun regions ()
  "The rows and columns that scroll set, and what is in them scrolled."
  (format nil "~a~a~a~a~a"
          (one-of "" (control "?69h") (control "?6h") (control "?69l"))
          (control (pick 30) ";" (some-number) "r") (one-of "" (control (pick 60) ";" (some-number) "s"))
          (moves) (line-ends (pick 60))))

(defun screens ()
  "The other screen shown or left, or another mode set."
  (control "?" (one-of 47 1047 1048 1049 7 45 5 1 25 66 1000 1003 1006 1007 2004 2026 2027 2031 2048)
           (one-of "h" "h" "l" "s" "r")))

(defun picture ()
  "A picture sent, shown, moved, taken away or made of many, small or saying it is large."
  (let ((id (pick 12)))
    (flet ((keys (&rest keys)
             ;; each key now and then left out, or given a number of any size
             (format nil "~{~a=~a~^,~}"
                     (loop for (key value) on keys by #'cddr
                           unless (and (> (length keys) 2) (zerop (pick 6)))
                             append (list key (if (and (integerp value) (zerop (pick 10))) (some-number) value))))))
      (string-sequence
       "_G"
       (case (pick 8)
         ((0 1) (format nil "~a;~a" (keys "a" (one-of "t" "T" "q") "f" (one-of 24 32) "s" 1 "v" 1 "i" id "q" (pick 3))
                        (one-of "AAAA" "AAAAAA==" "" "!!")))
         (2 (format nil "~a;eJxjZ2cHAAAtABY=" (keys "a" "T" "f" 24 "s" (one-of 1 10000) "v" (one-of 1 10000) "o" "z"
                                                    "i" id "m" (pick 2) "C" 1)))
         ((3 4) (keys "a" "p" "i" id "p" (pick 20) "c" (pick 300) "r" (pick 200) "x" (pick 3) "y" (pick 3) "w" (pick 3)
                      "h" (pick 3) "X" (pick 30) "Y" (pick 30) "z" (- (pick 10) 5) "U" (pick 2) "P" (pick 12)
                      "Q" (pick 20) "H" (- (pick 20) 10) "V" (- (pick 20) 10)))
         (5 (keys "a" "d" "d" (one-of "a" "A" "i" "I" "c" "C" "p" "P" "x" "X" "y" "Y" "z" "Z" "r" "R" "n" "f" "F")
                  "i" id "x" (pick 100) "y" (pick 100) "z" 0 "p" (pick 20)))
         (6 (format nil "~a;AAAA" (keys "a" "f" "i" id "f" 24 "s" 1 "v" 1 "r" (pick 4) "c" (pick 4) "z" 40)))
         (t (format nil "~a;AAAA" (keys "m" (pick 2) "q" 2))))))))

(defun pictures ()
  "Pictures, with text and ends of lines among them."
  (with-output-to-string (out)
    (dotimes (i (one-of 3 (pick 40) (pick 300)))
      (write-string (picture) out)
      (when (zerop (pick 4))
        (write-string (one-of (line-ends (pick 30)) (moves) (control "38;5;" (pick 12) "m")
                              (format nil "~c~c" (code-char #x10EEEE) (code-char #x305)))
                      out)))))

(defun told ()
  "What a program says of itself or asks: titles, directories, colours, prompts, its keys, its size."
  (one-of (string-sequence "]" (format nil "~a;~a" (one-of 0 2 4 7 9 10 11 21 22 52 104 133 777 1337 5522 (some-number))
                                       (one-of "?" "A" "D;0" "c;AAAA" "file:///tmp" "1;?" "#fff" "")))
          (string-sequence "P" (one-of "+q544e" "$qm" "$qr" "1$tx" "1000p" "tmux;x"))
          (control (one-of ">" "=" "<" "?") (some-number) "u")
          (control (one-of "c" ">c" "6n" "5n" "18t" "?996n" ">q" "!p" "4h" "20h"))
          (control "8;" (some-number) ";" (some-number) "t")
          (format nil "~cc" #\Escape)))

(defun resize-octets ()
  "A title that has SHOW resize the terminal."
  (string-sequence "]" (format nil "tuatara-resize;~d;~d" (1+ (one-of (pick 10) (pick 200) (pick 400)))
                               (1+ (one-of (pick 3) (pick 60) (pick 120))))))

(defun output (round)
  "A program's output for ROUND, as octets, spoilt one time in three."
  (declare (ignore round))
  (let ((octets (tuatara.text:string-octets
                 (with-output-to-string (out)
                   (dotimes (i (+ 2 (pick 25)))
                     (write-string (funcall (one-of #'links #'links #'columns #'columns #'colours #'marks #'moves
                                                    #'regions #'screens #'pictures #'told #'resize-octets
                                                    #'resize-octets #'resize-octets
                                                    (lambda () (line-ends (pick 300)))))
                                   out))))))
    (if (zerop (pick 3)) (spoil-octets octets) octets)))

(defun give (emulator octets)
  "Give OCTETS to EMULATOR's library as its reader does, a block at a time, then draw the screen."
  (let ((leaving tuatara.terminal-emulator::*leaving-the-other-screen*)
        (most tuatara.terminal-emulator::*terminal-read-size*)
        (held 0)
        (at 0))
    (tuatara.io:with-foreign-memory (buffer (+ most (length leaving)))
      (flet ((put (from start end to)
               (loop for i from start below end for k from to do (setf (sb-sys:sap-ref-8 buffer k) (aref from i)))))
        (put leaving 0 (length leaving) most)
        (loop while (< at (length octets))
              do (let ((end (min (length octets) (+ at (1+ (pick (- most held 1)))))))
                   (put octets at end held)
                   (tuatara.terminal-emulator::with-emulator-turn (emulator)
                     (setf held (tuatara.terminal-emulator::write-to-library emulator buffer (+ held (- end at))
                                                                             (sb-sys:sap+ buffer most)))
                     (tuatara.terminal-emulator::keep-placements-within-bounds emulator)
                     (tuatara.terminal-emulator::sync-input-state emulator))
                   (setf at end)))))
    (tuatara.terminal-emulator::emulator-frame emulator (lambda (&rest row) (declare (ignore row)))
                                               :all (zerop (pick 2)))))

(defun most-memory ()
  "The most octets of memory this process has had at once."
  (with-open-file (in "/proc/self/status")
    (loop for line = (read-line in)
          when (uiop:string-prefix-p "VmHWM:" line)
            return (* 1024 (parse-integer line :start 6 :junk-allowed t)))))

(defun show (octets how round)
  "Show OCTETS, the output of ROUND, in a terminal of its own, resized where they say, then read its whole text."
  (declare (ignore how round))
  (alexandria:write-byte-vector-into-file octets *last-output*
                                          :if-exists :supersede)
  (let ((emulator (tuatara.terminal-emulator::start-emulator "sleep" '("600") :pictures t
                                                                              :cell-width 10 :cell-height 20))
        (text (map 'string #'code-char octets))
        (at 0))
    (unwind-protect
         (progn
           (cl-ppcre:do-scans (start end starts ends "\\x1b\\]tuatara-resize;(\\d{1,4});(\\d{1,4})\\x1b\\\\"
                              text)
             (give emulator (subseq octets at start))
             (flet ((size (k) (max 1 (parse-integer text :start (aref starts k) :end (aref ends k)))))
               (tuatara.terminal-emulator::emulator-resize emulator (size 0) (size 1) 10 20))
             (when (zerop (pick 4)) (tuatara.terminal-emulator::compress-emulator emulator))
             (setf at end))
           (give emulator (subseq octets at))
           (tuatara.terminal-emulator::emulator-text emulator :styled (zerop (pick 2))))
      (tuatara.terminal-emulator::stop-emulator emulator)))
  (when (> (most-memory) *most-memory*)
    (error "the process has had ~:d octets of memory" (most-memory))))

(run-rounds #'output #'show :what "outputs"
                            :summary (lambda () (format nil "~:d MB of memory at most" (floor (most-memory) 1048576))))
