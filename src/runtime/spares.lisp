;;;; src/runtime/spares.lisp --- Vectors and other things kept to be used again, so that work makes no garbage.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

;;; Spares

(define-record (spares (:constructor make-spares (make &key (keep-p (constantly t)))) (:copier nil))
  "Things kept to be used again, buffers above all, so that work done piece
after piece on several cores makes no new ones: MAKE, a function of none,
makes one when none is kept; KEEP-P, a function of one, says whether one given
back is worth keeping."
  (make nil :type function :documentation "The function of none making one of SPARES when none is kept.")
  (keep-p nil :type function :documentation "The function saying whether one given back to SPARES is kept.")
  (items (make-array 4 :adjustable t :fill-pointer 0)
   :type (and vector (not simple-array))
   :documentation "The ones SPARES keeps, in a vector that grows only when more are given back than
it ever held, so that taking and giving back make nothing.")
  (lock (sb-thread:make-mutex :name "tuatara spares") :documentation "The lock guarding SPARES's items."))

(setf (documentation 'make-spares 'function) "Return SPARES that makes each with MAKE and keeps
those KEEP-P is true of.")

(defun take-spare (spares)
  "One of SPARES, kept or newly made."
  (or (sb-thread:with-mutex ((spares-lock spares))
        (let ((items (spares-items spares)))
          (and (plusp (fill-pointer items)) (vector-pop items))))
      (funcall (spares-make spares))))

(defun give-back-spare (spares item)
  "Keep ITEM in SPARES to be used again, when it is worth keeping."
  (when (funcall (spares-keep-p spares) item)
    (sb-thread:with-mutex ((spares-lock spares)) (vector-push-extend item (spares-items spares))))
  nil)

(defmacro with-spare ((var spares) &body body)
  "Run BODY with VAR bound to one of SPARES (TAKE-SPARE), given back after
however BODY ends; BODY must not keep it."
  (let ((s (gensym "SPARES")))
    `(let* ((,s ,spares) (,var (take-spare ,s)))
       (unwind-protect (progn ,@body) (give-back-spare ,s ,var)))))

;;; Scratch vectors

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *scratch-on-stack* (and (member :c-stack-is-control-stack sb-impl:+internal-features+) t)
    "True when WITH-SCRATCH-VECTORS, as it is compiled, makes each of its vectors
on the stack, where it costs nothing to make and leaves nothing behind: so on
x86-64, whose stack the garbage collector reads as it finds it. Elsewhere, as
on 64-bit ARM, a vector of octets, characters or bits cannot stand on the
stack, and WITH-SCRATCH-VECTORS lends one kept for the calling thread
instead."))

(defconstant +scratch-slots+ 16
  "How many vectors each thread keeps to lend again (WITH-SCRATCH-VECTORS).")

(defconstant +scratch-kept-octets+ 131072
  "The most octets of memory one vector given back takes up for its thread to
keep it (WITH-SCRATCH-VECTORS); a larger one is left to the garbage collector.")

(define-record (scratch-store (:constructor make-scratch-store ()) (:copier nil))
  "The vectors one thread keeps to lend again (WITH-SCRATCH-VECTORS), touched
by that thread alone."
  (vectors (make-array +scratch-slots+ :initial-element nil) :type simple-vector
   :documentation "Each vector kept, or NIL in a slot holding none.")
  (next 0 :type fixnum
   :documentation "The slot of the vectors kept that one given back takes when every slot holds one."))

(defvar *scratch-store* nil
  "The calling thread's SCRATCH-STORE, bound for the thread's work
\(WITH-SCRATCH-STORE); NIL in a thread that has none.")

(defmacro with-scratch-store (&body body)
  "Run BODY with a SCRATCH-STORE of its own for the calling thread, which
WITH-SCRATCH-VECTORS lends from, unless the thread has one already; return what
BODY returns. A thread's work is run so: MAKE-GUARDED-THREAD's, and the
program's own as it starts. Makes the store, a few hundred octets, once."
  `(flet ((body () ,@body))
     (declare (dynamic-extent #'body))
     (if *scratch-store*
         (body)
         (let ((*scratch-store* (make-scratch-store))) (body)))))

(defmacro %lend-scratch-vector (length element-type)
  "A simple vector of ELEMENT-TYPE (not evaluated) and of LENGTH taken from
those the calling thread keeps, or made when it keeps none such or has no
store."
  (let ((n (gensym "N")) (store (gensym "STORE")) (vectors (gensym "VECTORS")) (i (gensym "I"))
        (vector (gensym "VECTOR")))
    `(let ((,n ,length) (,store *scratch-store*))
       (declare (type array-length ,n))
       (or (and ,store
                (let ((,vectors (scratch-store-vectors ,store)))
                  (loop for ,i of-type fixnum below +scratch-slots+
                        for ,vector = (svref ,vectors ,i)
                        when (and (typep ,vector '(simple-array ,element-type (*)))
                                  (= (length ,vector) ,n)
                                  (eq ,vector (sb-ext:compare-and-swap (svref ,vectors ,i) ,vector nil)))
                          return ,vector)))
           (make-array ,n :element-type ',element-type)))))

(defun give-back-scratch-vector (vector)
  "Keep VECTOR, lent by WITH-SCRATCH-VECTORS, for the calling thread to lend
again: in an empty slot of its store, else in place of one kept before. One
larger than +SCRATCH-KEPT-OCTETS+ is not kept, nor any in a thread with no
store."
  (let ((store *scratch-store*))
    (when (and store (<= (sb-ext:primitive-object-size vector) +scratch-kept-octets+))
      (let ((vectors (scratch-store-vectors store)))
        (unless (loop for i of-type fixnum below +scratch-slots+
                        thereis (null (sb-ext:compare-and-swap (svref vectors i) nil vector)))
          (let ((next (scratch-store-next store)))
            (setf (svref vectors next) vector
                  (scratch-store-next store) (mod (1+ next) +scratch-slots+)))))))
  nil)

(defmacro with-scratch-vectors (bindings &body body)
  "Run BODY with each variable of BINDINGS bound in turn, as LET* binds, to a
simple vector for BODY's use alone, and return what BODY returns. Each binding
is (VARIABLE LENGTH &key ELEMENT-TYPE INITIAL-ELEMENT): LENGTH and
INITIAL-ELEMENT are evaluated, ELEMENT-TYPE is a type, not evaluated,
\(UNSIGNED-BYTE 8) when not given. The vector has exactly LENGTH elements of
ELEMENT-TYPE, each INITIAL-ELEMENT when given, else of no value to count on,
as MAKE-ARRAY leaves them. BODY must not keep a vector after it ends.

On x86-64 (*SCRATCH-ON-STACK*) each vector is made on the stack, as a
DYNAMIC-EXTENT declaration makes it: nothing is made in the heap. Elsewhere a
vector is lent from the store of the calling thread (WITH-SCRATCH-STORE) and
given back however BODY ends, so that a call made again and again makes
nothing once the store keeps a vector of each length and type it asks for: a
vector bound twice at once, here or in a call within BODY, is two vectors. No
lock is taken. A thread made by MAKE-GUARDED-THREAD and the program's first
thread have a store; any other, such as a library's thread calling into Lisp,
is given a new vector each time, which becomes garbage. A store keeps up to
+SCRATCH-SLOTS+ vectors, each of at most +SCRATCH-KEPT-OCTETS+, the oldest
given up for a new one. Taking a vector looks at each kept one, at most
+SCRATCH-SLOTS+; with INITIAL-ELEMENT it also takes time in LENGTH, as making
one does."
  (let ((specs (loop for binding in bindings
                     collect (destructuring-bind (variable length &key (element-type '(unsigned-byte 8))
                                                                       (initial-element nil initial-p))
                                 binding
                               (list variable length element-type initial-element initial-p)))))
    (if *scratch-on-stack*
        `(let* ,(loop for (variable length element-type initial-element initial-p) in specs
                      collect `(,variable (make-array ,length :element-type ',element-type
                                                              ,@(when initial-p `(:initial-element ,initial-element)))))
           (declare (dynamic-extent ,@(mapcar #'first specs)))
           ,@body)
        (labels ((lend (left)
                   (if (null left)
                       ;; bound again together, for BODY's own declarations
                       `(let ,(loop for (variable) in specs collect (list variable variable))
                          (declare ,@(loop for (variable nil element-type) in specs
                                           collect `(type (simple-array ,element-type (*)) ,variable)))
                          ,@body)
                       (destructuring-bind (variable length element-type initial-element initial-p) (first left)
                         `(let ((,variable (%lend-scratch-vector ,length ,element-type)))
                            ,@(when initial-p `((fill ,variable ,initial-element)))
                            (unwind-protect ,(lend (rest left))
                              (give-back-scratch-vector ,variable)))))))
          (lend specs)))))
