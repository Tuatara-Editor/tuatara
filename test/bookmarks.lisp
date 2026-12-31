;;;; test/bookmarks.lisp --- Places in files kept by name, between sessions (bookmarks).
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test bookmarks
  :description "C-x m m keeps where point is in a file under a name, C-x m b goes back there in a later session, found again when the text above it changed, and C-x m l manages them as the buffer list does buffers: marks, deleting, renaming.")

(defun bookmark-of (name path &optional categories)
  "A bookmark called NAME at the start of the file at PATH, in CATEGORIES."
  (tuatara.defaults::bookmark-record name path 0 "" categories nil))

(define-test (bookmarks set-and-jump)
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (path (merge-pathnames "notes.txt" dir)))
      (alexandria:write-string-into-file (format nil "one~%two~%three~%") path)
      (unwind-protect
           (progn
             ;; on the second line's second character, kept under the file's name
             (run-keys "C-n C-f C-x m m RET RET" :file (namestring path) :width 80)
             (forget-file-buffers)
             (let ((kept (tuatara.defaults::find-bookmark "notes.txt")))
               (is equal (list "notes.txt" (tuatara.io:native path) 5) (subseq kept 0 3))
               (is string= (format nil "wo~%three~%") (fourth kept)))
             ;; lines put above it meanwhile: found again by the text after it
             (alexandria:write-string-into-file (format nil "zero~%one~%two~%three~%") path :if-exists :supersede)
             (let ((editor (nth-value 1 (run-keys "C-x m b n o t e s RET" :width 80))))
               (is = 10 (session-point editor)))
             (forget-file-buffers)
             ;; the list: renamed, then deleted
             (multiple-value-bind (f editor) (run-keys "C-x m l" :width 120 :height 12)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "notes.txt"))
               (true (tuatara.frontend.fake:fake-frame-showing f "File or directory")))
             (run-keys "C-x m l r C-a C-k t o d o RET" :width 120 :height 12)
             (false (tuatara.defaults::find-bookmark "notes.txt"))
             (true (tuatara.defaults::find-bookmark "todo"))
             (run-keys "C-x m l d x y e s RET" :width 120 :height 12)
             (false (tuatara.defaults::find-bookmark "todo")))
        (forget-file-buffers)
        (dolist (name (tuatara.defaults::bookmark-names))
          (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name)))))))

(define-test (bookmarks lines-read-back)
  ;; a bookmark's line and back, names and paths with tabs, newlines and backslashes kept apart
  (let ((bookmark (list (format nil "a\\b~%c") "/tmp/x y/z.txt" 42 (format nil "after~%it") '() nil)))
    (is equal bookmark (tuatara.defaults::parse-bookmark-line (tuatara.defaults::bookmark-line bookmark))))
  ;; with categories, and a line written before there were any
  (let ((bookmark (list "n" "/tmp/z.txt" 7 "x" '("work" "home") nil)))
    (is equal bookmark (tuatara.defaults::parse-bookmark-line (tuatara.defaults::bookmark-line bookmark))))
  (is equal '("n" "/p" 3 "x" () nil)
      (tuatara.defaults::parse-bookmark-line (format nil "3~cn~c/p~cx" #\Tab #\Tab #\Tab)))
  ;; set in a file opened safely: kept so, with or without categories
  (dolist (bookmark (list (list "s" "/tmp/e.txt" 1 "x" '() t) (list "s" "/tmp/e.txt" 1 "x" '("case") t)))
    (is equal bookmark (tuatara.defaults::parse-bookmark-line (tuatara.defaults::bookmark-line bookmark))))
  (false (tuatara.defaults::parse-bookmark-line "x	name	/path	text"))
  (false (tuatara.defaults::parse-bookmark-line "12	name")))

(defun wait-for-bookmark-kinds ()
  "Wait, five seconds at most, for the look at the bookmarks' files to end."
  (loop repeat 500 while tuatara.defaults::*bookmark-kinds-looking* do (sleep 0.01)))

(define-test (bookmarks kinds-looked-at-away-from-the-editor)
  ;; the manager never asks the disk what a bookmark's file is on the editor's thread
  (with-test-directory (dir)
    (let ((threads '()) (here sb-thread:*current-thread*))
      (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                        (list (bookmark-of "seen" (namestring (merge-pathnames "seen.txt" dir)))))
      (sb-int:encapsulate 'tuatara.defaults::file-place-kind 'where
                          (lambda (function path) (push sb-thread:*current-thread* threads) (funcall function path)))
      (unwind-protect
           (multiple-value-bind (f editor) (run-keys (list "C-x m l" #'wait-for-bookmark-kinds :tick)
                                                     :width 120 :height 14)
             (declare (ignore f))
             (true threads)
             (false (member here threads))
             (true (cl-ppcre:scan "seen +gone" (session-text editor))))
        (sb-int:unencapsulate 'tuatara.defaults::file-place-kind 'where)
        (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list "seen"))))))

(define-test (bookmarks managed-as-buffers)
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil))
      (flet ((keep (name path) (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                                                  (list (bookmark-of name (namestring path))))))
        (unwind-protect
             (progn
               (alexandria:write-string-into-file "a" (merge-pathnames "a.txt" dir))
               (keep "gone" (merge-pathnames "missing.txt" dir))
               (keep "directory" dir)
               (keep "alpha" (merge-pathnames "a.txt" dir))
               ;; the latest first, each with its kind, a summing-up line
               (multiple-value-bind (f editor) (run-keys (list "C-x m l" #'wait-for-bookmark-kinds :tick)
                                                         :width 120 :height 14)
                 (declare (ignore f))
                 (let ((text (session-text editor)))
                   (let ((rows (subseq text (search "alpha" text))))
                     (true (< (search "alpha" rows) (search "directory" rows) (search "gone " rows)) "~a" text))
                   (true (cl-ppcre:scan "alpha +file" text))
                   (true (cl-ppcre:scan "directory +directory" text))
                   (true (cl-ppcre:scan "gone +gone" text))
                   (true (search "3 bookmarks" text))
                   (true (search "1 gone" text))))
               ;; m marks (>), U takes the marks off, D deletes the marked after asking
               (multiple-value-bind (f editor) (run-keys "C-x m l m" :width 120 :height 14)
                 (declare (ignore f))
                 (true (cl-ppcre:scan "(?m)^  > +alpha" (session-text editor))))
               (multiple-value-bind (f editor) (run-keys "C-x m l m U" :width 120 :height 14)
                 (declare (ignore f))
                 (false (cl-ppcre:scan "(?m)^  > +alpha" (session-text editor))))
               (run-keys "C-x m l m m D y e s RET" :width 120 :height 14)
               (is equal '("gone") (tuatara.defaults::bookmark-names))
               ;; none marked: D deletes the one on the line
               (run-keys "C-x m l D y e s RET" :width 120 :height 14)
               (is equal '() (tuatara.defaults::bookmark-names)))
          (dolist (name (tuatara.defaults::bookmark-names))
            (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name))))))))

(define-test (bookmarks in-categories)
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (file (namestring (merge-pathnames "a.txt" dir))))
      (alexandria:write-string-into-file "a" file)
      (flet ((keep (name &rest categories)
               (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                                 (list (bookmark-of name file categories))))
             (shown (keys)
               ;; each from a list with no section folded
               (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
                 (when list (tuatara.buffer:kill-buffer list)))
               (session-text (nth-value 1 (run-keys keys :width 120 :height 20)))))
        (unwind-protect
             (progn
               (keep "plain")
               (keep "home-only" "home")
               (keep "both" "work" "home")
               ;; a section a category, in the order of their names, then those in none; one in two in both
               (let ((text (shown "C-x m l")))
                 (true (< (search "▾ home (2)" text)
                          (search "▾ work (1)" text)
                          (search "▾ No category (1)" text)) "~a" text)
                 (is = 2 (count-matches "both " text))
                 (true (search "2 categories" text))
                 ;; a line of air after a section's last bookmark
                 (true (cl-ppcre:scan "home-only [^\\n]*\\n\\n▾ work" text)))
               ;; TAB on a heading folds its section, again unfolds; S-TAB all
               (let ((text (shown "C-x m l C-p TAB")))
                 (true (search "▸ home (2)" text))
                 (false (search "home-only" text)))
               (true (search "home-only" (shown "C-x m l C-p TAB TAB")))
               (let ((text (shown "C-x m l S-TAB")))
                 (true (search "▸ work" text))
                 (false (search "plain " text)))
               ;; deleted from work, still in home; from home then, gone
               (shown "C-x m l C-n C-n C-n C-n d x y e s RET")
               (is equal '("home") (tuatara.defaults::bookmark-categories (tuatara.defaults::find-bookmark "both")))
               (shown "C-x m l d x y e s RET")
               (false (tuatara.defaults::find-bookmark "both"))
               ;; categories set where it stands: the order kept
               (let ((order (tuatara.defaults::bookmark-names)))
                 (tuatara.defaults::set-bookmark-categories (tuatara.defaults::find-bookmark "plain") '("new"))
                 (is equal order (tuatara.defaults::bookmark-names))
                 (is equal '("new") (tuatara.defaults::bookmark-categories (tuatara.defaults::find-bookmark "plain")))))
          (dolist (name (tuatara.defaults::bookmark-names))
            (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name))))))))


(define-test (bookmarks categories-asked)
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (path (merge-pathnames "notes.txt" dir)))
      (alexandria:write-string-into-file (format nil "one~%") path)
      (unwind-protect
           (progn
             ;; set: asked after the name, a new one typed
             (run-keys "C-x m m RET w o r k C-j RET" :file (namestring path) :width 100)
             (forget-file-buffers)
             (is equal '("work") (tuatara.defaults::bookmark-categories (tuatara.defaults::find-bookmark "notes.txt")))
             ;; c in the manager: its own written in first, another added
             (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
               (when list (tuatara.buffer:kill-buffer list)))
             (run-keys "C-x m l c h o m e C-j RET" :width 100 :height 16)
             (is equal '("work" "home")
                 (tuatara.defaults::bookmark-categories (tuatara.defaults::find-bookmark "notes.txt")))
             ;; set again, none chosen: its categories kept
             (run-keys "C-x m m RET RET" :file (namestring path) :width 100)
             (forget-file-buffers)
             (is equal '("work" "home")
                 (tuatara.defaults::bookmark-categories (tuatara.defaults::find-bookmark "notes.txt"))))
        (forget-file-buffers)
        (dolist (name (tuatara.defaults::bookmark-names))
          (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name)))))))

(define-test (bookmarks safe-stays-safe)
  ;; a bookmark set in a file opened safely opens it safely again
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (path (merge-pathnames "evidence.txt" dir)))
      (alexandria:write-string-into-file (format nil "one~%two~%") path)
      (unwind-protect
           (progn
             (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET C-n C-x m m RET RET" (rimu-typed (namestring path)))
                       :width 160)
             (true (sixth (tuatara.defaults::find-bookmark "evidence.txt")))
             (forget-file-buffers)
             (let ((editor (nth-value 1 (run-keys "C-x m b e v i d e n c e RET" :width 160))))
               (true (tuatara.io:safe-visit-p (session-buffer editor)))
               (is = 4 (session-point editor))))
        (forget-file-buffers)
        (dolist (name (tuatara.defaults::bookmark-names))
          (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name)))))))

(define-test (bookmarks inside-a-character)
  ;; text of three-octet characters: the place and the text after it kept and
  ;; found again on the characters' starts, an octet inside one never read from
  (let ((b (tuatara.buffer:make-buffer "euros" :text (make-string 100 :initial-element (code-char #x20AC)))))
    (unwind-protect
         (progn
           (is string= (make-string 32 :initial-element (code-char #x20AC)) (tuatara.defaults::text-after-place b 3))
           (is string= (make-string 32 :initial-element (code-char #x20AC)) (tuatara.defaults::text-after-place b 4))
           (flet ((found (offset context)
                    (tuatara.defaults::file-place-found b (tuatara.defaults::make-file-place "x" offset context nil))))
             (is = 3 (found 4 (string (code-char #x20AC))))
             (is = 3 (found 5 "not there"))
             (is = 300 (found 1000 ""))))
      (tuatara.buffer:kill-buffer b))))

(define-test (bookmarks long-context-cut-where-read)
  ;; a bookmarks file from elsewhere with a context of any length: only its first characters are kept and
  ;; looked for, so a jump never searches the buffer for a long one
  (let* ((length tuatara.defaults::*file-place-context-length*)
         (long (concatenate 'string (make-string 100000 :initial-element #\a) "b"))
         (read (tuatara.defaults::parse-bookmark-line (format nil "0~cn~c/p~c~a" #\Tab #\Tab #\Tab long))))
    (is = length (length (fourth read))))
  (let ((b (tuatara.buffer:make-buffer "as" :text (format nil "~a~%here: the text after it, and more of it"
                                                         (make-string (* 256 1024) :initial-element #\a)))))
    (unwind-protect
         (flet ((found (offset context)
                  (tuatara.defaults::file-place-found b (tuatara.defaults::make-file-place "x" offset context nil))))
           ;; found by its first characters, what follows them not looked for
           (is = (1+ (* 256 1024))
               (found 0 (format nil "here: the text after it, and more of it~a" (make-string 50 :initial-element #\z))))
           ;; a context of a's and a b over a's: found at once, not after a search of minutes
           (let ((start (monotonic-seconds)))
             (found 7 (concatenate 'string (make-string 2000 :initial-element #\a) "b"))
             (true (< (- (monotonic-seconds) start) 2))))
      (tuatara.buffer:kill-buffer b))))

(define-test (bookmarks gone-said-so)
  ;; a bookmark whose file is gone: said so, no new file made, the order kept
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (missing (namestring (merge-pathnames "missing.txt" dir)))
          (here (namestring (merge-pathnames "here.txt" dir))))
      (alexandria:write-string-into-file "x" here)
      (unwind-protect
           (progn
             (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "gone" missing)))
             (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "here" here)))
             (multiple-value-bind (f editor) (run-keys "C-x m b g o n e RET" :width 120)
               (true (tuatara.frontend.fake:fake-frame-showing f "is no longer there"))
               (false (equal "missing.txt" (tuatara.buffer:buffer-name (session-buffer editor)))))
             (false (find missing tuatara.buffer:*buffers* :key #'tuatara.buffer:buffer-file :test #'equal))
             (false (probe-file missing))
             (is equal '("here" "gone") (tuatara.defaults::bookmark-names)))
        (forget-file-buffers)
        (dolist (name (tuatara.defaults::bookmark-names))
          (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name)))))))

(define-test (bookmarks no-category-named-so)
  ;; a category called as the section of those in none is a section of its own:
  ;; folded alone, and a bookmark deleted from it stays in its other categories
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (file (namestring (merge-pathnames "a.txt" dir))))
      (alexandria:write-string-into-file "a" file)
      (flet ((shown (keys)
               (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
                 (when list (tuatara.buffer:kill-buffer list)))
               (session-text (nth-value 1 (run-keys keys :width 120 :height 20)))))
        (unwind-protect
             (progn
               (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "plain" file)))
               (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                                 (list (bookmark-of "named" file '("No category" "work"))))
               (let ((text (shown "C-x m l C-p TAB")))
                 (true (search "▸ No category (1)" text) "~a" text)
                 (true (search "▾ No category (1)" text) "~a" text))
               ;; line 3: named, in the category called No category
               (shown "C-x m l d x y e s RET")
               (is equal '("work") (tuatara.defaults::bookmark-categories (tuatara.defaults::find-bookmark "named")))
               (true (tuatara.defaults::find-bookmark "plain")))
          (dolist (name (tuatara.defaults::bookmark-names))
            (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name))))))))

(define-test (bookmarks rename-asks-before-replacing)
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (one (namestring (merge-pathnames "one.txt" dir)))
          (two (namestring (merge-pathnames "two.txt" dir))))
      (alexandria:write-string-into-file "1" one)
      (alexandria:write-string-into-file "2" two)
      (flet ((manage (keys)
               (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
                 (when list (tuatara.buffer:kill-buffer list)))
               (run-keys keys :width 120 :height 20)))
        (unwind-protect
             (progn
               (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "one" one)))
               (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "two" two)))
               ;; two, the latest, renamed one: no keeps both
               (manage "C-x m l r C-a C-k o n e RET n o RET")
               (is equal '("one" "two") (sort (tuatara.defaults::bookmark-names) #'string<))
               (manage "C-x m l r C-a C-k o n e RET y e s RET")
               (is equal '("one") (tuatara.defaults::bookmark-names))
               (is string= two (second (tuatara.defaults::find-bookmark "one"))))
          (dolist (name (tuatara.defaults::bookmark-names))
            (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name))))))))

(define-test (bookmarks marks-counted-and-shown)
  ;; C-u 2 m marks two; a mark in a folded section is shown before it is acted on
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (file (namestring (merge-pathnames "a.txt" dir))))
      (alexandria:write-string-into-file "a" file)
      (flet ((manage (keys)
               (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
                 (when list (tuatara.buffer:kill-buffer list)))
               (session-text (nth-value 1 (run-keys keys :width 120 :height 20)))))
        (unwind-protect
             (progn
               (dolist (name '("x" "y" "z"))
                 (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                                   (list (bookmark-of name file '("c1")))))
               (let ((text (manage "C-x m l C-u 2 m")))
                 (is = 2
                     (count-if (lambda (l) (uiop:string-prefix-p "  >" l))
                               (uiop:split-string text :separator '(#\Newline)))))
               ;; z, the latest, marked for deletion; the section folded; x unfolds it and asks
               (let ((text (manage "C-x m l d C-p TAB x y e s RET")))
                 (false (tuatara.defaults::find-bookmark "z"))
                 (true (search "▾ c1" text) "~a" text)
                 (true (search "x " text))))
          (dolist (name (tuatara.defaults::bookmark-names))
            (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name))))))))

(define-test (bookmarks other-window-on-a-heading)
  ;; o on a section's heading folds the section, as RET does
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (file (namestring (merge-pathnames "a.txt" dir))))
      (alexandria:write-string-into-file "a" file)
      (unwind-protect
           (progn
             (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "x" file '("c1"))))
             (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
               (when list (tuatara.buffer:kill-buffer list)))
             (let ((text (session-text (nth-value 1 (run-keys "C-x m l C-p o" :width 120 :height 20)))))
               (true (search "▸ c1" text) "~a" text)))
        (dolist (name (tuatara.defaults::bookmark-names))
          (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name)))))))

(define-test (bookmarks kinds-by-native-names)
  ;; what a bookmark keeps a place in, its name taken as it is: a [ or * in it only a character
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (directory (concatenate 'string root "case [1]*"))
           (file (concatenate 'string root "notes [old].txt")))
      (tuatara.io:ensure-directories (concatenate 'string directory "/"))
      (tuatara.io:write-private-file file "x")
      (is string= "directory" (tuatara.defaults::file-place-kind directory))
      (is string= "file" (tuatara.defaults::file-place-kind file))
      (is string= "gone" (tuatara.defaults::file-place-kind (concatenate 'string root "none"))))))

(define-test (bookmarks no-plaintext-kept-of-a-place)
  ;; a place in an encrypted file's text keeps none of that text, only where it is
  (let ((b (tuatara.buffer:make-buffer "notes.org.gpg" :text "the secret words")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-file b) "/nowhere/notes.org.gpg"
                 (tuatara.io:buffer-plaintext-p b) t)
           (let ((place (tuatara.defaults::file-place-here b 4)))
             (is string= "" (tuatara.defaults::file-place-context place))
             (is = 4 (tuatara.defaults::file-place-offset place)))
           (is string= "" (tuatara.defaults::text-after-place b 0)))
      (tuatara.buffer:kill-buffer b))))

(define-test (bookmarks remote-kind-said-at-once)
  ;; a bookmark on another machine says so on the first draw; while the others are looked at, the last
  ;; line says so rather than that none is gone
  (with-test-directory (dir)
    (let ((gate (sb-thread:make-semaphore)))
      (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                        (list (bookmark-of "far" "/ssh:nohost:/etc/hosts")
                                              (bookmark-of "near" (namestring (merge-pathnames "near.txt" dir)))))
      (sb-int:encapsulate 'tuatara.defaults::file-place-kind 'held
                          (lambda (function path)
                            (unless (tuatara.defaults::remote-name-p path)
                              (sb-thread:wait-on-semaphore gate :timeout 10))
                            (funcall function path)))
      (unwind-protect
           (let ((text (session-text (nth-value 1 (run-keys "C-x m l" :width 120 :height 14)))))
             (true (cl-ppcre:scan "far +remote" text) "~a" text)
             (true (search "looking for those gone" text) "~a" text))
        (sb-thread:signal-semaphore gate 10)
        (sb-int:unencapsulate 'tuatara.defaults::file-place-kind 'held)
        (wait-for-bookmark-kinds)
        (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list "far" "near"))))))

(define-test (bookmarks lines-written-as-before)
  ;; the lines of the lists kept between sessions are joined by one function and read as they were written
  (flet ((tabs (&rest fields) (format nil (format nil "~~{~~a~~^~c~~}" #\Tab) fields)))
    (is string= (tabs "5" "n" "/p" "ctx") (tuatara.defaults::bookmark-line (list "n" "/p" 5 "ctx")))
    (is string= (tabs "5" "n" "/p" "ctx" "a,b" "safe")
        (tuatara.defaults::bookmark-line (list "n" "/p" 5 "ctx" '("a" "b") t)))
    (is string= (tabs "5" "n" "/p" "ctx" "" "safe") (tuatara.defaults::bookmark-line (list "n" "/p" 5 "ctx" nil t)))
    (is string= (tabs "json" "on") (tuatara.defaults::print-grammar-answer (cons "json" t)))
    (is string= (tabs "json" "off") (tuatara.defaults::print-grammar-answer (cons "json" nil)))
    (is equal '("a" "b" "") (tuatara.defaults::state-line-fields (tuatara.defaults::state-fields-line '("a" "b" ""))))))

(defun forget-all-bookmarks ()
  "Forget every bookmark, and kill the bookmark manager."
  (let ((list (tuatara.buffer:find-buffer "*Bookmarks*")))
    (when list (tuatara.buffer:kill-buffer list)))
  (dolist (name (tuatara.defaults::bookmark-names))
    (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks* (list name))))

(defun wait-for-unbuffered-jobs ()
  "Wait, five seconds at most, for the jobs of no buffer to end."
  (loop repeat 500 while (find-if #'tuatara.runtime:job-running-p (tuatara.runtime:jobs-of nil)) do (sleep 0.01)))

(defun bookmarks-file (path text)
  "Write TEXT to the file at PATH, a native name, and return PATH."
  (alexandria:write-string-into-file text path)
  path)

(define-test (bookmarks exported-marked-or-all)
  ;; e in the manager copies out the marked bookmarks, or all with none marked, never over a file there
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*modal-editing* nil)
           (out (namestring (merge-pathnames "out" dir)))
           (keys (format nil "e ~a RET" (typed-keys out))))
      (flet ((keep-three ()
               (dolist (name '("x" "y" "z"))
                 (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                                   (list (bookmark-of name "/notes/a.txt"))))))
        (unwind-protect
             (progn
               (keep-three)
               ;; z, the latest, marked
               (run-keys (list (concatenate 'string "C-x m l m " keys) #'wait-for-unbuffered-jobs :tick) :width 120)
               (is equal '("z") (mapcar #'first (tuatara.defaults::read-bookmarks-file out)))
               ;; none marked: all of them, into a new file beside the first
               (forget-all-bookmarks)
               (keep-three)
               (run-keys (list (concatenate 'string "C-x m l " keys) #'wait-for-unbuffered-jobs :tick) :width 120)
               (is equal '("z") (mapcar #'first (tuatara.defaults::read-bookmarks-file out)))
               (is equal '("z" "y" "x") (mapcar #'first (tuatara.defaults::read-bookmarks-file
                                                         (namestring (merge-pathnames "out (2)" dir)))))
               ;; elsewhere, by M-x: all of them
               (with-test-buffer (b "*elsewhere*" :text "x")
                 (is equal '("z" "y" "x") (mapcar #'first (tuatara.defaults::bookmarks-to-export b)))))
          (forget-all-bookmarks))))))

(define-test (bookmarks export-refused-in-evidence)
  ;; nothing is written in an evidence directory
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*modal-editing* nil)
           (evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir))))
           (out (concatenate 'string evidence "out")))
      (unwind-protect
           (with-evidence-directories ((list evidence))
             (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "x" "/notes/a.txt")))
             (multiple-value-bind (f editor)
                 (run-keys (list (format nil "M-x ~a RET ~a RET" (typed-keys "bookmark-export") (typed-keys out))
                                 #'wait-for-unbuffered-jobs :tick :tick)
                           :width 120)
               (declare (ignore editor))
               (true (message-says f "nothing written")))
             (is equal '() (tuatara.io:directory-entries evidence)))
        (forget-all-bookmarks)))))

(define-test (bookmarks exported-and-read-back)
  ;; an export is a bookmarks file: read back by the import as by the state list, a later version's too
  (with-test-directory (dir)
    (let* ((bookmarks (list (list (format nil "a\\b~%c") "/tmp/x y/z.txt" 42 (format nil "after~%it") '("work") t)
                            (list "plain" "/notes/p.txt" 0 "" '() nil)
                            (list "raw" (format nil "/case/~c.bin" (code-char #xDCFF)) 3 "x" '() nil)))
           (text (tuatara.defaults::bookmarks-file-text bookmarks))
           (path (bookmarks-file (namestring (merge-pathnames "exported" dir)) "")))
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence (tuatara.text:string-octets text) out))
      (true (uiop:string-prefix-p "# tuatara bookmarks 1" text))
      (multiple-value-bind (read bad) (tuatara.defaults::read-bookmarks-file path)
        (is equal bookmarks read)
        (is = 0 bad))
      (is equal bookmarks (tuatara.defaults::read-state-file tuatara.defaults::*bookmarks* path))
      ;; a later release's file, with a field more and a line of a new kind
      (let ((later (bookmarks-file (namestring (merge-pathnames "later" dir))
                                   (format nil "# tuatara bookmarks 2~%5	n	/p	ctx		safe	MORE~%@new	kind~%"))))
        (multiple-value-bind (read bad) (tuatara.defaults::read-bookmarks-file later)
          (is equal '(("n" "/p" 5 "ctx" () t)) read)
          (is = 0 bad))))))

(defun import-answering (theirs answer &optional (bad 0))
  "Import THEIRS with each question answered ANSWER, and return the words said
and the questions asked, each (OURS THEIRS FREE)."
  (let ((asked '()))
    (values (tuatara.defaults::import-bookmarks theirs bad
                                                (lambda (ours their free)
                                                  (push (list ours their free) asked)
                                                  (if (eq answer :quit) (error 'tuatara.runtime:quit) answer)))
            (reverse asked))))

(define-test (bookmarks imported-each-way)
  ;; the same skipped, a new one added, one of a name you have asked about
  (flet ((ours ()
           (forget-all-bookmarks)
           (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                             (list (bookmark-of "same" "/x") (bookmark-of "differs" "/y")
                                                   (bookmark-of "differs<2>" "/w"))))
         (theirs () (list (bookmark-of "same" "/x") (bookmark-of "new" "/gone/n.txt")
                          (tuatara.defaults::bookmark-record "differs" "/z" 5 "" '() nil))))
    (unwind-protect
         (progn
           (ours)
           (multiple-value-bind (words asked) (import-answering (theirs) :ours 2)
             (is string= "Bookmarks imported: 1 added, 2 skipped, 0 replaced, 0 renamed; 2 bad lines" words)
             (is = 1 (length asked))
             (is string= "differs<3>" (third (first asked))))
           (is equal '("new" "same" "differs" "differs<2>") (tuatara.defaults::bookmark-names))
           (is equal "/y" (second (tuatara.defaults::find-bookmark "differs")))
           (ours)
           (is string= "Bookmarks imported: 1 added, 1 skipped, 1 replaced, 0 renamed; 0 bad lines"
               (import-answering (theirs) :theirs))
           (is equal '("new" "same" "differs" "differs<2>") (tuatara.defaults::bookmark-names))
           (is equal "/z" (second (tuatara.defaults::find-bookmark "differs")))
           (ours)
           (is string= "Bookmarks imported: 1 added, 1 skipped, 0 replaced, 1 renamed; 0 bad lines"
               (import-answering (theirs) :both))
           (is equal "/y" (second (tuatara.defaults::find-bookmark "differs")))
           (is equal "/z" (second (tuatara.defaults::find-bookmark "differs<3>")))
           ;; C-g at a question: nothing changed
           (ours)
           (fail (import-answering (theirs) :quit) 'tuatara.runtime:quit)
           (is equal '("same" "differs" "differs<2>") (tuatara.defaults::bookmark-names)))
      (forget-all-bookmarks))))

(define-test (bookmarks imported-from-other-machines-asked)
  ;; bookmarks on machines not known are added only when agreed to, asked once for all of them
  (let ((theirs (list (bookmark-of "here" "/x") (bookmark-of "far" "/ssh:far.example:/f")
                      (bookmark-of "farther" "/ssh:far.example:/g") (bookmark-of "other" "/ssh:other.example:/h")))
        (asked '()))
    (flet ((import-agreeing (answer)
             (forget-all-bookmarks)
             (setf asked '())
             (tuatara.defaults::import-bookmarks theirs 0 (lambda (ours their free)
                                                             (declare (ignore ours their free))
                                                             :ours)
                                                 :agree-hosts (lambda (hosts count)
                                                                (push (list hosts count) asked)
                                                                answer))))
      (unwind-protect
           (progn
             (is string= (format nil "Bookmarks imported: 1 added, 0 skipped, 0 replaced, 0 renamed, ~
                                      3 on other machines left out; 0 bad lines")
                 (import-agreeing nil))
             (is equal '((("far.example" "other.example") 3)) asked)
             (is equal '("here") (tuatara.defaults::bookmark-names))
             (is string= "Bookmarks imported: 4 added, 0 skipped, 0 replaced, 0 renamed; 0 bad lines"
                 (import-agreeing t))
             (is = 4 (length (tuatara.defaults::bookmark-names)))
             ;; none on another machine: nothing asked
             (forget-all-bookmarks)
             (setf asked '())
             (tuatara.defaults::import-bookmarks (list (bookmark-of "here" "/x")) 0 (constantly :ours)
                                                 :agree-hosts (lambda (&rest arguments) (push arguments asked) nil))
             (false asked))
        (forget-all-bookmarks)))))

(define-test (bookmarks conflict-place-words-on-one-line)
  ;; a path read from a file cannot put lines of its own into the question about it
  (let ((words (tuatara.defaults::bookmark-place-words
                (bookmark-of "forged" (format nil "/a~%Yours: /b")))))
    (false (find #\Newline words))
    (true (search "^J" words))))

(define-test (bookmarks import-reads-data-only)
  ;; bad lines skipped and counted; a link, a FIFO or a directory refused unread
  (with-test-directory (dir)
    (flet ((path (name) (namestring (merge-pathnames name dir))))
      (let ((file (bookmarks-file (path "in")
                                  (format nil "# tuatara bookmarks 1~%# a comment~%0	good	/g	x~%garbage~%12	name~%~
                                               3	relative	notes/r.txt	x~%0		/no-name	x~%@later~%"))))
        (multiple-value-bind (read bad) (tuatara.defaults::read-bookmarks-file file)
          (is equal '("good") (mapcar #'first read))
          (is = 4 bad))
        (true (stringp (nth-value 1 (tuatara.defaults::read-bookmarks-file
                                     (bookmarks-file (path "other") (format nil "# tuatara places 1~%0	g	/g~%"))))))
        (sb-posix:symlink file (path "link"))
        (sb-posix:mkfifo (path "fifo") #o600)
        (ensure-directories-exist (merge-pathnames "d/" dir))
        (dolist (name '("link" "fifo" "d"))
          (multiple-value-bind (read words) (tuatara.defaults::read-bookmarks-file (path name))
            (false read)
            (true (search "not read" words) "~a" words)))))))

(define-test (bookmarks imported-from-the-manager)
  ;; i in the manager: asked about one of your names, theirs kept beside it; a file not here kept, said gone
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*modal-editing* nil)
           (missing (namestring (merge-pathnames "not-here.txt" dir)))
           (file (bookmarks-file (namestring (merge-pathnames "in" dir))
                                 (tuatara.defaults::bookmarks-file-text
                                  (list (bookmark-of "mine" "/elsewhere") (bookmark-of "far" missing))))))
      (unwind-protect
           (progn
             (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks* (list (bookmark-of "mine" "/here")))
             (multiple-value-bind (f editor)
                 (run-keys (list (format nil "C-x m l i ~a RET" (typed-keys file)) #'wait-for-unbuffered-jobs :tick
                                 "b" #'wait-for-bookmark-kinds :tick)
                           :width 120 :height 14)
               (true (tuatara.frontend.fake:fake-frame-showing f "1 added, 0 skipped, 0 replaced, 1 renamed"))
               (true (cl-ppcre:scan "far +gone" (session-text editor)) "~a" (session-text editor)))
             (is equal "/here" (second (tuatara.defaults::find-bookmark "mine")))
             (is equal "/elsewhere" (second (tuatara.defaults::find-bookmark "mine<2>")))
             (is equal missing (second (tuatara.defaults::find-bookmark "far"))))
        (forget-all-bookmarks)))))

(define-test (bookmarks deleted-by-name)
  ;; C-x m d forgets the bookmark named and no other; C-g and a name that is none forget nothing; with none
  ;; kept it says so
  (with-test-directory (dir)
    (let ((tuatara.defaults::*modal-editing* nil)
          (path (tuatara.io:native (merge-pathnames "n.txt" dir))))
      (alexandria:write-string-into-file "one" path)
      (flet ((names () (sort (copy-list (tuatara.defaults::bookmark-names)) #'string<))
             (forget () (tuatara.defaults::state-list-drop tuatara.defaults::*bookmarks*
                                                           (tuatara.defaults::bookmark-names)))
             (typed (keys) (run-keys keys :width 100)))
        (unwind-protect
             (progn
               (forget)
               (multiple-value-bind (f editor) (typed "C-x m d")
                 (declare (ignore editor))
                 (true (tuatara.frontend.fake:fake-frame-showing
                        f (tuatara.command:substitute-command-keys "No bookmarks (\\[bookmark-set] sets one)"))
                       "the key named as it is typed"))
               (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                                 (mapcar (lambda (name) (bookmark-of name path))
                                                         '("kea" "tui two" "weka 中")))
               (typed (format nil "C-x m d ~a C-g" (typed-keys "kea")))
               (typed "C-x m d z z z RET C-g")
               (is equal '("kea" "tui two" "weka 中") (names))
               (multiple-value-bind (f editor) (typed (format nil "C-x m d ~a RET" (typed-keys "tui two")))
                 (declare (ignore editor))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Bookmark tui two deleted")))
               ;; and so it stays in the file
               (tuatara.defaults::finish-state-writes)
               (is equal '("kea" "weka 中") (names)))
          (forget))))))
