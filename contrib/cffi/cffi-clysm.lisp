;;;; cffi-clysm.lisp — the CFFI backend of Clysm's native programs
;;;; (docs/NATIVE.md, "The C FFI"); added to CFFI by contrib/fixups.lisp.
;;;;
;;;; Pointers are integers (the addresses), as in CFFI's backend for
;;;; Allegro.  A foreign function is found with dlsym when it is first called
;;;; at each place (after CFFI's LOAD-FOREIGN-LIBRARY has opened its library
;;;; with RTLD_GLOBAL) and called through its address
;;;; (SYS::%C-CALL-POINTER), whose signature is known when the call is
;;;; compiled, as CFFI's types are.  A callback is a C function that the
;;;; translation makes for its signature (SYS::%C-CALLBACK): no libffi.
;;;;
;;;; In the WebAssembly image that builds a native program (`clysm build
;;;; --target native` loads the systems into it), what this file defines can
;;;; be loaded and used: C does nothing there and gives 0 (libraries are not
;;;; opened, foreign memory and callbacks have the address 0, a foreign
;;;; function is not found); the program does it again when it starts.

(in-package #:cffi-sys)

(pushnew 'flat-namespace *features*)

;;; ------------------------------------------------------------
;;; Pointers
;;; ------------------------------------------------------------

(defmacro %clysm-native-p ()
  "True in the native program, false in the image that builds it."
  `(eql 1 (sys::%c-op "native" "i()")))

(defun %clysm-touch (x)
  "X, referred to until here (the collector does not free it before)."
  x)

(defun canonicalize-symbol-name-case (name)
  (declare (string name))
  (string-upcase name))

(deftype foreign-pointer () '(unsigned-byte 64))

(declaim (inline pointerp pointer-eq null-pointer null-pointer-p inc-pointer make-pointer pointer-address))
(defun pointerp (ptr) (typep ptr '(unsigned-byte 64)))
(defun pointer-eq (ptr1 ptr2) (= ptr1 ptr2))
(defun null-pointer () 0)
(defun null-pointer-p (ptr) (eql ptr 0))
(defun inc-pointer (ptr offset) (+ ptr offset))
(defun make-pointer (address) address)
(defun pointer-address (ptr) ptr)

;;; ------------------------------------------------------------
;;; Foreign types: LP64 (Linux x86-64, macOS arm64)
;;; ------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *clysm-type-letters*
    '((:char . #\c) (:unsigned-char . #\C) (:short . #\s) (:unsigned-short . #\S)
      (:int . #\i) (:unsigned-int . #\I) (:long . #\l) (:unsigned-long . #\L)
      (:long-long . #\l) (:unsigned-long-long . #\L)
      (:int8 . #\c) (:uint8 . #\C) (:int16 . #\s) (:uint16 . #\S)
      (:int32 . #\i) (:uint32 . #\I) (:int64 . #\l) (:uint64 . #\L)
      (:float . #\f) (:double . #\d) (:pointer . #\p) (:void . #\v)))

  (defun clysm-type-letter (type)
    (or (cdr (assoc type *clysm-type-letters*))
        (error "CFFI on Clysm: no foreign type ~S" type)))

  (defun clysm-sig (rettype types &optional variadic-from)
    "The signature of SYS::%C-CALL for the CFFI types."
    (with-output-to-string (o)
      (write-char (clysm-type-letter rettype) o)
      (write-char #\( o)
      (loop for ty in types for i from 0
            do (when (eql i variadic-from) (write-char #\. o))
               (write-char (clysm-type-letter ty) o))
      (write-char #\) o))))

(defun %foreign-type-size (type-keyword)
  "The size in octets of a foreign type."
  (ecase (clysm-type-letter type-keyword)
    ((#\c #\C) 1) ((#\s #\S) 2) ((#\i #\I #\f) 4) ((#\l #\L #\d #\p) 8) (#\v 0)))

(defun %foreign-type-alignment (type-keyword)
  "The alignment in octets of a foreign type."
  (max 1 (%foreign-type-size type-keyword)))

;;; ------------------------------------------------------------
;;; Memory
;;; ------------------------------------------------------------

(defmacro %clysm-mem-ref (ptr type offset)
  (let ((c (clysm-type-letter type)))
    `(sys::%c-op "load" ,(format nil "~C(p)" c) (+ ,ptr ,offset))))

(defmacro %clysm-mem-set (value ptr type offset)
  (let ((c (clysm-type-letter type)))
    `(sys::%c-op "store" ,(format nil "v(p~C)" c) (+ ,ptr ,offset) ,value)))

(defmacro %clysm-type-case (type &body clauses)
  "CLAUSES (a template of TY) for each type, chosen when the code runs."
  `(ecase ,type
     ,@(loop for (ty) in *clysm-type-letters*
             unless (eq ty :void)
               collect `(,ty ,(subst ty 'ty (first clauses))))))

(defun %mem-ref (ptr type &optional (offset 0))
  (%clysm-type-case type (%clysm-mem-ref ptr ty offset)))

(defun %mem-set (value ptr type &optional (offset 0))
  (%clysm-type-case type (%clysm-mem-set value ptr ty offset))
  value)

(define-compiler-macro %mem-ref (&whole form ptr type &optional (offset 0))
  (if (constantp type)
      `(%clysm-mem-ref ,ptr ,(eval type) ,offset)
      form))

(define-compiler-macro %mem-set (&whole form value ptr type &optional (offset 0))
  (if (constantp type)
      (let ((v (gensym "VALUE")))
        `(let ((,v ,value)) (%clysm-mem-set ,v ,ptr ,(eval type) ,offset) ,v))
      form))

(defun %foreign-alloc (size)
  "Allocate SIZE octets of foreign memory (malloc)."
  (let ((p (sys::%c-call "malloc" "p(L)" (max size 1))))
    (when (and (eql p 0) (%clysm-native-p)) (error "CFFI: cannot allocate ~D octets" size))
    p))

(defun foreign-free (ptr)
  "Free memory allocated by %FOREIGN-ALLOC."
  (sys::%c-call "free" "v(p)" ptr)
  nil)

(defmacro with-foreign-pointer ((var size &optional size-var) &body body)
  "Bind VAR to SIZE octets of foreign memory during BODY."
  (let ((size-var (or size-var (gensym "SIZE"))))
    `(let* ((,size-var ,size)
            (,var (%foreign-alloc ,size-var)))
       (declare (ignorable ,size-var))
       (unwind-protect (progn ,@body)
         (foreign-free ,var)))))

(defun make-shareable-byte-vector (size)
  "A Lisp vector of SIZE octets for WITH-POINTER-TO-VECTOR-DATA (objects do
not move in a native program)."
  (make-array size :element-type '(unsigned-byte 8)))

(defmacro with-pointer-to-vector-data ((ptr-var vector) &body body)
  "Bind PTR-VAR to the address of the elements of the simple specialized
VECTOR (valid while VECTOR is referred to: it is, during BODY)."
  (let ((v (gensym "VECTOR")))
    `(let* ((,v ,vector)
            (,ptr-var (sys::%c-op "data" "p(o)" ,v)))
       (multiple-value-prog1 (progn ,@body) (%clysm-touch ,v)))))

;;; ------------------------------------------------------------
;;; Foreign functions
;;; ------------------------------------------------------------

(defun foreign-funcall-type-and-args (args)
  "(values types arguments rettype) of the arguments of %FOREIGN-FUNCALL."
  (let ((return-type :void) (types nil) (fargs nil))
    (loop while args
          do (let ((type (pop args)))
               (if (null args)
                   (setf return-type type)
                   (progn (push type types) (push (pop args) fargs)))))
    (values (nreverse types) (nreverse fargs) return-type)))

(defun %clysm-function-address (cell name)
  "The address of the foreign function NAME, kept in CELL once found."
  (unless (%clysm-native-p) (return-from %clysm-function-address 0))
  (or (car cell)
      (setf (car cell)
            (or (%foreign-symbol-pointer name nil)
                (error "CFFI: the foreign function ~A is not defined (is its library loaded?)" name)))))

(defun %clysm-callable (types)
  (mapcar (lambda (ty) (if (eq ty :void) (error "CFFI: an argument of type :VOID") ty)) types))

(defmacro %clysm-funcall (name types fargs rettype variadic-from)
  `(sys::%c-call-pointer ,(clysm-sig rettype (%clysm-callable types) variadic-from)
                         ,(if (stringp name)
                              `(%clysm-function-address (load-time-value (list nil)) ,name)
                              `(or (%foreign-symbol-pointer ,name nil)
                                   (if (%clysm-native-p)
                                       (error "CFFI: the foreign function ~A is not defined" ,name)
                                       0)))
                         ,@fargs))

(defun defcfun-helper-forms (name lisp-name rettype args types options)
  "The prelude and the call of a function of DEFCFUN (as CFFI's own, which
it defines only when this is not defined when it is loaded)."
  (declare (ignore lisp-name))
  (values '()
          `(%foreign-funcall ,name ,(append (mapcan #'list types args) (list rettype)) ,@options)))

(defmacro %foreign-funcall (name args &key library convention)
  "Call the foreign function NAME with ARGS (types and values, then the type
of the result)."
  (declare (ignore library convention))
  (multiple-value-bind (types fargs rettype) (foreign-funcall-type-and-args args)
    `(%clysm-funcall ,name ,types ,fargs ,rettype nil)))

(defmacro %foreign-funcall-pointer (ptr args &key convention)
  "Call the foreign function at the address PTR."
  (declare (ignore convention))
  (multiple-value-bind (types fargs rettype) (foreign-funcall-type-and-args args)
    `(sys::%c-call-pointer ,(clysm-sig rettype (%clysm-callable types)) ,ptr ,@fargs)))

(defmacro %foreign-funcall-varargs (name fixed-args varargs &rest args &key convention library)
  (declare (ignore convention library))
  (multiple-value-bind (types fargs rettype) (foreign-funcall-type-and-args (append fixed-args varargs))
    `(%clysm-funcall ,name ,types ,fargs ,rettype ,(floor (length fixed-args) 2))))

(defmacro %foreign-funcall-pointer-varargs (pointer fixed-args varargs &rest args &key convention)
  (declare (ignore convention))
  (multiple-value-bind (types fargs rettype) (foreign-funcall-type-and-args (append fixed-args varargs))
    `(sys::%c-call-pointer ,(clysm-sig rettype (%clysm-callable types) (floor (length fixed-args) 2))
                           ,pointer ,@fargs)))

;;; ------------------------------------------------------------
;;; Callbacks
;;; ------------------------------------------------------------

(defmacro %defcallback (name rettype arg-names arg-types body &key convention)
  "Define the callback NAME: a C function of the types that calls BODY."
  (declare (ignore convention))
  (let ((frame (gensym "FRAME")))
    `(progn
       (setf (get ',name 'clysm-callback)
             (sys::%register-c-callback
              (sys::%c-callback ,(format nil "~A::~A" (package-name (symbol-package name)) (symbol-name name))
                                ,(clysm-sig rettype arg-types))
              (lambda (,frame)
                (let ,(loop for a in arg-names for ty in arg-types for i from 1
                            collect `(,a (%mem-ref ,frame ,ty ,(* 8 i))))
                  (declare (ignorable ,@arg-names))
                  ,(if (eq rettype :void)
                       body
                       `(%mem-set ,body ,frame ,rettype 0))))))
       ',name)))

(defun %clysm-register-callback (address function)
  (when (%clysm-native-p) (sys::%register-c-callback address function))
  address)

(defun %callback (name)
  (or (get name 'clysm-callback)
      (error "Undefined callback: ~S" name)))

;;; ------------------------------------------------------------
;;; Foreign libraries (dlopen, native/rt/posix.c)
;;; ------------------------------------------------------------

(defun native-namestring (pathname)
  (namestring (translate-logical-pathname pathname)))

(defun %clysm-c-string (string)
  "STRING as the octets of a C string (UTF-8 and a NUL)."
  (let ((octets nil))
    (loop for ch across (string string)
          for c = (char-code ch)
          do (cond ((< c #x80) (push c octets))
                   ((< c #x800) (push (logior #xC0 (ash c -6)) octets) (push (logior #x80 (logand c #x3F)) octets))
                   ((< c #x10000)
                    (push (logior #xE0 (ash c -12)) octets) (push (logior #x80 (logand (ash c -6) #x3F)) octets)
                    (push (logior #x80 (logand c #x3F)) octets))
                   (t (push (logior #xF0 (ash c -18)) octets) (push (logior #x80 (logand (ash c -12) #x3F)) octets)
                      (push (logior #x80 (logand (ash c -6) #x3F)) octets) (push (logior #x80 (logand c #x3F)) octets))))
    (push 0 octets)
    (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents (nreverse octets))))

(defun %clysm-from-c-string (address)
  "The string of the C string at ADDRESS (its octets as characters: for
messages)."
  (if (eql address 0)
      ""
      (with-output-to-string (o)
        (loop for i from 0
              for c = (%mem-ref address :unsigned-char i)
              until (zerop c)
              do (write-char (code-char c) o)))))

(defun %load-foreign-library (name path)
  "Open the foreign library at PATH (dlopen, RTLD_GLOBAL); its handle."
  (declare (ignore name))
  (if (%clysm-native-p)
      (let* ((s (%clysm-c-string path))
             (handle (sys::%c-call "clysm_dlopen" "p(p)" (sys::%c-op "data" "p(o)" s))))
        (%clysm-touch s)
        (when (eql handle 0)
          (error "cannot load the foreign library ~A: ~A" path
                 (%clysm-from-c-string (sys::%c-call "clysm_dlerror" "p()"))))
        handle)
      ;; (the image that builds a native program)
      path))

(defun %close-foreign-library (handle)
  (when (and (%clysm-native-p) (integerp handle))
    (sys::%c-call "clysm_dlclose" "i(p)" handle))
  t)

(defun %foreign-symbol-pointer (name library)
  "The address of the foreign symbol NAME, or NIL."
  (declare (ignore library))
  (when (%clysm-native-p)
    (let* ((s (%clysm-c-string name))
           (p (sys::%c-call "clysm_dlsym" "p(p)" (sys::%c-op "data" "p(o)" s))))
      (%clysm-touch s)
      (if (eql p 0) nil p))))
