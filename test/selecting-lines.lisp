;;;; test/selecting-lines.lisp --- The whole lines a selection touches, one way for every command.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test selecting-lines
  :description "The whole lines a selection touches: the same lines for sorting and filtering as for a line
selection's delete, a folded headline whole with its body.")

(defparameter *folded-lines* (format nil "b~%* head~%body1~%body2~%a~%")
  "Lines with a headline whose body (the two lines after it) a fold hides, from octet 8 to 20.")

(define-test (selecting-lines folded-headline-whole)
  ;; the selection ends on a folded headline: the lines it touches are the headline and
  ;; all its fold hides, for flush-lines as for a line selection
  (multiple-value-bind (f editor)
      (run-keys-in-turns '("") :text *folded-lines* :folds '((8 . 20)) :point 5 :mark 0)
    (declare (ignore f))
    (let ((b (session-buffer editor)))
      (is equal '(0 21) (multiple-value-list (tuatara.defaults::selected-lines b)))
      (is equal '(0 . 21) (tuatara.defaults::whole-lines-span b 0 5))))
  (is string= (format nil "b~%* head~%a~%")
      (session-text (nth-value 1 (run-keys-in-turns '("M-x f l u s h - l i n e s RET b o d y RET")
                                                    :text *folded-lines* :folds '((8 . 20)) :point 5 :mark 0))))
  ;; without a fold, the lines as they are
  (multiple-value-bind (f editor) (run-keys-in-turns '("") :text *folded-lines* :point 5 :mark 0)
    (declare (ignore f))
    (is equal '(0 9) (multiple-value-list (tuatara.defaults::selected-lines (session-buffer editor))))))

(define-test (selecting-lines cursors-on-shown-lines)
  ;; cursors put on the selected lines: one on each line a window shows, none on the lines
  ;; a folded headline hides, for a line selection and for a rectangle
  (with-modal-layer
    (is string= (format nil "Xb~%X* head~%body1~%body2~%Xa~%")
        (session-text (nth-value 1 (run-keys-in-turns '("V j j t I X C-g" "") :text *folded-lines*
                                                                               :folds '((8 . 20))))))
    (is string= (format nil "bX~%*X head~%body1~%body2~%aX~%")
        (session-text (nth-value 1 (run-keys-in-turns '("m v j j t i X C-g" "") :text *folded-lines*
                                                                                :folds '((8 . 20))))))))

(define-test (selecting-lines cursors-past-limit-on-shown-lines)
  ;; past *cursors-limit*, the cursors held in sight and the lines written in the background
  ;; alike pass over the lines a folded headline hides
  (with-modal-layer
    (let ((text (format nil "* head~%body1~%body2~%b~%c~%d~%")))
      (dolist (limit '(1 3))
        (let ((tuatara-user:*cursors-limit* limit))
          (is string= (format nil "X* head~%body1~%body2~%Xb~%Xc~%Xd~%")
              (session-text (nth-value 1 (run-keys-in-turns '("V j j j t I X C-g" "") :text text
                                                                                        :folds '((6 . 18)))))
              "limit ~d" limit))))))

(defun selections-after-keys (turns &rest keys)
  "The selections MAP-SELECTIONS gives after the key sequences TURNS, each a
list (START END KIND), in a session RUN-KEYS-IN-TURNS runs with KEYS."
  (let ((seen '()))
    (apply #'run-keys-in-turns
           (append turns (list (lambda ()
                                 (tuatara.defaults::map-selections (lambda (&rest selection) (push selection seen))
                                                                   (tuatara.defaults::current-buffer)))
                               ""))
           keys)
    (nreverse seen)))

(define-test (selecting-lines each-selection-with-its-kind)
  ;; the selections a package acts on: point, selected text, whole lines, and one for each
  ;; cursor, those past the limit held out of sight among them
  (with-modal-layer
    (let ((text (format nil "abcdef~%abcdef~%abcdef~%")))
      (loop for (turns expected) in '((() ((2 2 :point)))
                                      (("v l l") ((2 4 :text)))
                                      (("V j") ((0 14 :lines)))
                                      (("V j j t") ((0 0 :point) (7 7 :point) (14 14 :point)))
                                      (("V j j t v l") ((0 1 :text) (7 8 :text) (14 15 :text)))
                                      (("V j j t V") ((0 7 :lines) (7 14 :lines) (14 21 :lines))))
            do (is equal expected (selections-after-keys turns :text text :point 2) "~s" turns))
      (let ((tuatara-user:*cursors-limit* 1))
        (is equal '((0 0 :point) (7 7 :point) (14 14 :point))
            (selections-after-keys '("V j j t") :text text :point 2) "past the limit"))))
  (is equal '((1 5 :text)) (selections-after-keys '() :text "abcdef" :point 5 :mark 1)))

(define-test (selecting-lines rectangle-rows-each-a-selection)
  ;; a rectangle is given row by row, as a block of cursors would select it; a row short of its columns left out
  (with-modal-layer
    (is equal '((2 4 :text) (12 14 :text))
        (selections-after-keys '("m v j j l") :text (format nil "abcdef~%ab~%abcdef~%") :point 2))))

(define-test (selecting-lines selections-dropped-cursors-kept)
  ;; a command done with the selections ends each of them, leaving every cursor where it is
  (with-modal-layer
    (let ((text (format nil "abcdef~%abcdef~%abcdef~%"))
          (drop (lambda () (tuatara.defaults::drop-selections (tuatara.defaults::current-buffer)))))
      (loop for (turns kinds) in '((("v l l") (:point))
                                   (("V j") (:point))
                                   (("V j j t v l") (:point :point :point))
                                   (("V j j t V") (:point :point :point)))
            do (is equal kinds (mapcar #'third (selections-after-keys (append turns (list drop "")) :text text :point 2))
                   "~s" turns))))
  (is equal '((5 5 :point))
      (selections-after-keys (list (lambda () (tuatara.defaults::drop-selections (tuatara.defaults::current-buffer))) "")
                             :text "abcdef" :point 5 :mark 1)))
