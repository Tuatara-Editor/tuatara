;;;; src/runtime/c-functions.lisp --- Calling C: libraries loaded when first needed, and functions of theirs.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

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
