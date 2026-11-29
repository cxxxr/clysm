;;; An infinity is printed as #.SYSTEM::DOUBLE-FLOAT-POSITIVE-INFINITY (and
;;; the negative and single ones), constants of a package every image has,
;;; so the text reads back as the same float (SBCL writes SB-EXT, which
;;; Clysm has not), with any case of the readtable, a pprint dispatch of
;;; symbols and a local nickname SYSTEM.  The text read in a
;;; source file and a literal infinity compiled into the module are the
;;; same floats.  The infinities are made by the runtime's unchecked double
;;; operations, so the expected output is in infinity-read-back.expected.

(defvar *inf* (sys::%dexpt2 2000))
(defvar *infs* (list *inf* (- *inf*) (coerce *inf* 'single-float) (- (coerce *inf* 'single-float))))

(defun round-trip (x)
  (let* ((text (prin1-to-string x))
         (back (let ((*read-eval* t)) (read-from-string text))))
    (list text (eql back x) (type-of back))))

(dolist (x *infs*) (print (round-trip x)))
(dolist (case '(:downcase :invert :preserve))
  (let ((*readtable* (copy-readtable nil)))
    (setf (readtable-case *readtable*) case)
    (print (cons case (mapcar (lambda (x) (second (round-trip x))) *infs*)))))
(print (let ((*package* (find-package "SYSTEM"))) (round-trip *inf*)))

;; not through a pprint dispatch of symbols; SYSTEM a local nickname of another package
(let ((*print-pprint-dispatch* (copy-pprint-dispatch nil)) (*print-pretty* t))
  (set-pprint-dispatch 'symbol (lambda (s x) (declare (ignore x)) (write-string "42" s)))
  (print (write-to-string *inf* :readably t :pretty t)))
(defpackage "INF-TEST" (:use "COMMON-LISP") (:local-nicknames ("SYSTEM" "COMMON-LISP")))
(print (let ((*package* (find-package "INF-TEST"))) (cdr (round-trip (- *inf*)))))

(defpackage "INF-TEST-2" (:use "COMMON-LISP")
  (:local-nicknames ("SYSTEM" "COMMON-LISP") ("SYS" "COMMON-LISP") ("CLYSM-SYS" "COMMON-LISP")))
(print (let ((*package* (find-package "INF-TEST-2")))
         (list (handler-case (write-to-string *inf* :readably t) (print-not-readable () :not-readable))
               (prin1-to-string *inf*))))

(defpackage "INF-TEST-3" (:use "COMMON-LISP") (:import-from "SYSTEM" "DOUBLE-FLOAT-POSITIVE-INFINITY")
  (:local-nicknames ("SYSTEM" "COMMON-LISP") ("SYS" "COMMON-LISP") ("CLYSM-SYS" "COMMON-LISP")))
(print (let ((*package* (find-package "INF-TEST-3"))) (write-to-string *inf* :readably t)))

;; read by the compiler, and compiled as literals
(defmacro literal (form) (eval form))
(print (equal *infs* (list #.sys::double-float-positive-infinity #.sys::double-float-negative-infinity
                           #.sys::single-float-positive-infinity #.sys::single-float-negative-infinity)))
(print (equal *infs* (list (literal sys::double-float-positive-infinity) (literal sys::double-float-negative-infinity)
                           (literal sys::single-float-positive-infinity) (literal sys::single-float-negative-infinity))))
(print (equal *infs* (list sys::double-float-positive-infinity sys::double-float-negative-infinity
                           sys::single-float-positive-infinity sys::single-float-negative-infinity)))
(print (list (> sys::double-float-positive-infinity most-positive-double-float)
             (< sys::single-float-negative-infinity most-negative-single-float)))
