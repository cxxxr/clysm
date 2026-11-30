;;; CFFI in a native program (tests/native/run.sh): calls, memory, strings,
;;; a callback, a library opened at run time
;;; build: --system cffi --eval (cffi-basic::main)
(defpackage :cffi-basic (:use :cl))
(in-package :cffi-basic)

(cffi:defcfun ("strlen" c-strlen) :unsigned-long (s :string))
(cffi:defcfun ("abs" c-abs) :int (x :int))
(cffi:defcfun ("cos" c-cos) :double (x :double))

(cffi:defcallback compare :int ((a :pointer) (b :pointer))
  (- (cffi:mem-ref a :int) (cffi:mem-ref b :int)))

(defun main ()
  (print (c-strlen "hello, world"))
  (print (c-abs -42))
  (print (c-cos 0d0))
  (print (plusp (cffi:foreign-funcall "getpid" :int)))
  (print (and (member :64-bit *features*) (or (member :x86-64 *features*) (member :arm64 *features*)) t))
  (cffi:with-foreign-object (v :int 5)
    (loop for x in '(5 3 9 1 7) for i from 0 do (setf (cffi:mem-aref v :int i) x))
    (cffi:foreign-funcall "qsort" :pointer v :unsigned-long 5 :unsigned-long 4
                                  :pointer (cffi:callback compare) :void)
    (print (loop for i below 5 collect (cffi:mem-aref v :int i))))
  (let ((s (cffi:foreign-string-alloc "日本語")))
    (print (cffi:foreign-string-to-lisp s))
    (cffi:foreign-free s))
  (cffi:with-foreign-pointer-as-string (buf 64)
    (cffi:foreign-funcall "snprintf" :pointer buf :unsigned-long 64 :string "%d-%s" :int 7 :string "x" :int)
    (print (cffi:foreign-string-to-lisp buf)))
  (cffi:load-foreign-library '(:or "libz.so.1" "libz.so" "libz.dylib"))
  (print (stringp (cffi:foreign-funcall "zlibVersion" :string)))
  (terpri))
