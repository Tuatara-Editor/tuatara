;;;; src/runtime/resources.lisp --- Where Tuatara's files are, the memory it has, and C libraries loaded when needed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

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
:short, :uint8, :uint16, :uint32, :uint64, :long, :ulong, :size, :double, :float, :void, :boolean (a
truth value as an int, GLib's gboolean), :bool (a truth value of one octet,
C's bool) and :string (text, in UTF-8); any other TYPE is taken as an alien
type itself."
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
  "Define NAME, a function calling the C function C-NAME, which returns
RESULT: ARGUMENTS, after an optional docstring, are each (ARGUMENT TYPE), the
types C-TYPE knows. NAME declared inline (DECLAIM INLINE) before it is
defined, a call of it costs what the bare call does and makes no garbage, as
the system calls the editor makes on every key need. The library holding C-NAME is not loaded by
NAME: its callers load it first (FOREIGN-LIBRARY-P, as LOAD-GTK-LIBRARIES and
LOAD-NCURSES do). A :string argument may be any string, given as
WITH-C-STRING gives it; a :string result is read as SAP-STRING reads it, NIL
for a null pointer. Those two are TUATARA.IO's, which reads and writes text:
a function taking or giving a :string is defined once it is loaded."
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

(declaim (inline %flock %sysconf))

(define-c-function ("flock" %flock) :int (fd :int) (operation :int))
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
