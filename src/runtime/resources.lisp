;;;; src/runtime/resources.lisp --- Where Tuatara's files are, the memory it has, and C libraries loaded when needed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

;;; Memory run out

(defun heap-exhausted-p (condition)
  "True when CONDITION is Steel Bank Common Lisp (SBCL)'s of its heap having no
room for what was asked: an error, and a STORAGE-CONDITION, as running out of
stack is one, which leaves nothing behind."
  (typep condition 'sb-kernel::heap-exhausted-error))

(defun heap-short-p (&optional (used (sb-kernel:dynamic-usage)))
  "True when USED octets, by default those in use now, are more than half of the
heap: a collection of garbage copies what is in use, and from there on may find
no room to copy it to, which ends the program with nothing signalled."
  (> used (floor (sb-ext:dynamic-space-size) 2)))

(defvar *room-still-short* nil
  "True when the collection made as memory ran out left the heap short
\(MAKE-ROOM-AFTER), until MAKE-ROOM-AGAIN has made another.")

(defun make-room-after (condition)
  "When CONDITION says the heap ran out (HEAP-EXHAUSTED-P), collect all garbage
at once if the heap is still short (HEAP-SHORT-P); true when CONDITION says so.
Called where CONDITION is handled, once the calls that took the memory are left:
what they held is garbage then, but SBCL would collect it only after as much
again was made, and until then the next small piece of memory another thread
asks for ends the whole program. One thing larger than the heap, refused,
leaves nothing behind to collect. What a word left on the stack still points to
is kept, now and then all that was taken: MAKE-ROOM-AGAIN collects that later."
  (when (heap-exhausted-p condition)
    (when (heap-short-p)
      (sb-ext:gc :full t)
      (setf *room-still-short* (heap-short-p)))
    t))

(defun make-room-again ()
  "Collect all garbage once more when the collection made as memory ran out left
the heap short (MAKE-ROOM-AFTER) and it still is. Called from the command loop,
where the calls that ran out of memory, and what they left on the stack, are
gone."
  (when *room-still-short*
    (setf *room-still-short* nil)
    (when (heap-short-p) (sb-ext:gc :full t))))

;;; Where Tuatara's files are

(defparameter *source-tree*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-parent-directory-pathname
    (uiop:pathname-directory-pathname #.(or *compile-file-truename* *load-truename*))))
  "The source tree Tuatara runs from: where what it reads is found when it
does not stand beside the program. Running from its sources, the tree they
are in; the saved program, the tree whose build/ it stands in, else its own
directory (PROGRAM-SOURCE-TREE): a saved program never looks where it was
built, nor keeps that place.")

(defun program-source-tree (program)
  "The source tree the program at PROGRAM (a pathname) stands in: the
directory above PROGRAM's when that holds tuatara.asd, as build/tuatara in a
source tree does; else PROGRAM's own directory, as in a release."
  (let* ((own (uiop:pathname-directory-pathname program))
         (above (uiop:pathname-parent-directory-pathname own)))
    (if (probe-file (merge-pathnames "tuatara.asd" above)) above own)))

(defun forget-source-tree ()
  "Forget the source tree, so that a saved program does not keep the place it
was built in; it finds its own as it starts (FIND-SOURCE-TREE)."
  (setf *source-tree* nil))

(defun find-source-tree ()
  "Set *SOURCE-TREE* for the saved program as it starts, from where it stands
\(PROGRAM-SOURCE-TREE)."
  (setf *source-tree* (and sb-ext:*runtime-pathname*
                           (program-source-tree (sb-ext:parse-native-namestring sb-ext:*runtime-pathname*)))))

(pushnew 'forget-source-tree sb-ext:*save-hooks*)
(pushnew 'find-source-tree sb-ext:*init-hooks*)

(defun resource-directories (beside source &key existing)
  "The directories Tuatara looks in, in order, for what it reads besides its
program: BESIDE (a directory name ending in /) beside the program, as a
release lays it out, then SOURCE in the source tree (*SOURCE-TREE*); with
EXISTING, only those that exist."
  (let ((all (remove nil (list (and sb-ext:*runtime-pathname*
                                    (merge-pathnames beside
                                                     (uiop:pathname-directory-pathname
                                                      (sb-ext:parse-native-namestring sb-ext:*runtime-pathname*))))
                               (and *source-tree* (merge-pathnames source *source-tree*))))))
    (if existing (remove-if-not #'uiop:directory-exists-p all) all)))

(defun own-variable (name)
  "The value of the environment variable NAME as the editor itself has it,
or NIL when it has none: what the editor's own directories, time zone, terminal
and switches are read from. A program started for someone else is given their
variables where they came with a request (PROGRAM-VARIABLE); this one never
follows them."
  (sb-posix:getenv name))

;;; Memory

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

;;; C libraries loaded when first needed

(defvar *foreign-libraries* (make-hash-table :test 'equal :synchronized t)
  "Each C library asked for by name: :LOADED, or :MISSING when it could not be loaded.")

(defun foreign-library-p (name)
  "True when the C library NAME (a file name the system's loader finds, such
as \"libenchant-2.so.2\", or a full path) is loaded, loading it the first time
it is asked for. It is not kept in a saved image; each run loads it again when
first needed."
  (eq :loaded (or (gethash name *foreign-libraries*)
                  (setf (gethash name *foreign-libraries*)
                        (handler-case (progn (sb-alien:load-shared-object name :dont-save t) :loaded)
                          (error () :missing))))))

(defun forget-foreign-libraries ()
  "Forget the C libraries loaded, which a saved image does not keep, so that
the program loads them again when it next needs them."
  (clrhash *foreign-libraries*))

(pushnew 'forget-foreign-libraries sb-ext:*save-hooks*)

(declaim (inline null-pointer null-pointer-p))
(defun null-pointer ()
  "The null foreign pointer."
  (sb-sys:int-sap 0))

(defun null-pointer-p (pointer)
  "True when POINTER, a foreign pointer, is null."
  (zerop (sb-sys:sap-int pointer)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun c-type (type)
    "The alien type DEFINE-C-FUNCTION takes TYPE for: :pointer, :int, :uint,
:short, :uint8, :uint16, :uint32, :uint64, :long, :ulong, :size, :double,
:float, :void, :boolean (a truth value as an int, GLib's gboolean), :bool (a
truth value of one octet, C's bool) and :string (text, in UTF-8); any other
TYPE is taken as an alien type itself."
    (case type
      (:pointer 'sb-sys:system-area-pointer)
      (:int 'sb-alien:int)
      (:uint 'sb-alien:unsigned-int)
      (:short 'sb-alien:short)
      (:uint8 '(sb-alien:unsigned 8))
      (:uint16 '(sb-alien:unsigned 16))
      (:uint32 '(sb-alien:unsigned 32))
      (:uint64 '(sb-alien:unsigned 64))
      (:long 'sb-alien:long)
      ((:ulong :size) 'sb-alien:unsigned-long)
      (:double 'sb-alien:double)
      (:float 'sb-alien:single-float)
      (:void 'sb-alien:void)
      (:boolean '(sb-alien:boolean 32))
      (:bool '(sb-alien:boolean 8))
      (:string '(sb-alien:c-string :external-format :utf-8))
      (t type))))

(defmacro define-c-function ((c-name name) result &body arguments)
  "Define NAME, a function calling the C function C-NAME, which returns RESULT:
ARGUMENTS, after an optional docstring, are each (ARGUMENT TYPE), the types
C-TYPE knows. NAME declared inline (DECLAIM INLINE) before it is defined, a
call of it costs what the bare call does and makes no garbage, as the system
calls the editor makes on every key need. The library holding C-NAME is not
loaded by NAME: its callers load it first (FOREIGN-LIBRARY-P, as
LOAD-GTK-LIBRARIES and LOAD-NCURSES do). A :string argument may be any string,
given as WITH-C-STRING gives it; a :string result is read as SAP-STRING reads
it, NIL for a null pointer. Those two are TUATARA.IO's, which reads and writes
text: a function taking or giving a :string is defined once it is loaded."
  (let* ((names (mapcar #'first (remove-if #'stringp arguments)))
         (documentation (list (if (stringp (first arguments))
                                  (pop arguments)
                                  (format nil "Call the C function ~a~@[ with ~{~(~a~)~^, ~}~] and return what it ~
                                               returns." c-name names))))
         (saps (loop for (argument type) in arguments
                     collect (if (eq type :string) (gensym (symbol-name argument)) argument)))
         (call `(sb-alien:alien-funcall
                 (sb-alien:extern-alien ,c-name
                                        (function ,(c-type (if (eq result :string) :pointer result))
                                                  ,@(loop for (nil type) in arguments
                                                          collect (c-type (if (eq type :string) :pointer type)))))
                 ,@saps))
         (body (if (eq result :string)
                   (let ((pointer (gensym "POINTER")))
                     `(let ((,pointer ,call))
                        (unless (null-pointer-p ,pointer) (sap-string ,pointer))))
                   call)))
    ;; each string written for C around the call, the result read before they go
    (loop for (argument type) in (reverse arguments)
          for sap in (reverse saps)
          when (eq type :string)
            do (setf body `(with-c-string (,sap ,argument) ,body)))
    `(defun ,name ,names
       ,@documentation
       ,body)))

;;; The system's C functions the runtime calls itself

(declaim (inline %flock %lock-place %sysconf))

(define-c-function ("flock" %flock) :int (fd :int) (operation :int))
(define-c-function ("fcntl" %lock-place) :int (fd :int) (command :int) (lock :pointer))
(define-c-function ("sysconf" %sysconf) :long (name :int))
(define-c-function ("gettid" %gettid) :int)
(define-c-function ("getpriority" %getpriority) :int (which :int) (who :uint))
(define-c-function ("setpriority" %setpriority) :int (which :int) (who :uint) (priority :int))
(define-c-function ("sched_getaffinity" %sched-getaffinity) :int (pid :int) (size :size) (mask :pointer))

;;; The machine's memory

(sb-ext:defglobal **physical-memory** nil
  "The octets of memory the machine has, once asked (PHYSICAL-MEMORY).")

(defun physical-memory ()
  "The octets of memory the machine has, as the system says (its pages times
a page's size), or 0 when it does not say; asked of it once."
  (or **physical-memory**
      (setf **physical-memory**
            (let ((pages (%sysconf 85)) (size (%sysconf 30)))      ; _SC_PHYS_PAGES, _SC_PAGESIZE
              (if (and (plusp pages) (plusp size)) (* pages size) 0)))))

(defun forget-physical-memory ()
  "Have the machine's memory asked again when next wanted, as for a program
saved to run on another machine."
  (setf **physical-memory** nil))

(pushnew 'forget-physical-memory sb-ext:*save-hooks*)

;;; Reading nested data from a file

(defvar *reading-depth* 0
  "How many levels deep the readers of nested data from a file are now, on
this thread (WITH-DEPTH-LIMIT).")

(defmacro with-depth-limit ((limit &optional (what "The data")) &body body)
  "Run BODY one level of nesting deeper, as a reader of nested data from a
file does on going into a list, an element or an object, and return what it
returns. When that makes more than LIMIT levels, BODY is not run: it is
refused (REFUSE), WHAT, a phrase, saying what is nested too deep. Levels are
counted on each thread, by every reader under way on it."
  `(let ((*reading-depth* (1+ *reading-depth*)))
     (when (> *reading-depth* ,limit)
       (refuse "~a is nested more than ~d deep" ,what ,limit))
     ,@body))

;;; Searching a sorted run

(defmacro bisect ((var low high) before)
  "The first index from LOW below HIGH for which BEFORE, a form evaluated with
VAR bound to an index, is false, BEFORE being true for every index before
that one and false for every one after (a sorted run searched by halves);
HIGH when it is true for all. LOW and HIGH are evaluated once; no function is
called for each step."
  (let ((lo (gensym "LO")) (hi (gensym "HI")))
    `(let ((,lo ,low) (,hi ,high))
       (declare (type fixnum ,lo ,hi))
       (loop while (< ,lo ,hi)
             do (let ((,var (ash (+ ,lo ,hi) -1)))
                  (declare (type fixnum ,var))
                  (if ,before (setf ,lo (1+ ,var)) (setf ,hi ,var))))
       ,lo)))

(defun first-index-at-or-after (vector value)
  "The first index of VECTOR, integers never decreasing, whose element is at
least VALUE; its length when none."
  (bisect (mid 0 (length vector)) (< (aref vector mid) value)))

(defun last-index-at-or-before (vector value)
  "The last index of VECTOR, integers never decreasing, whose element is at
most VALUE; 0 when none is (or VECTOR is empty)."
  (max 0 (1- (bisect (mid 0 (length vector)) (<= (aref vector mid) value)))))
