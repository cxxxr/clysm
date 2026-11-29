;;; An infinity is printed as #.SYSTEM::DOUBLE-FLOAT-POSITIVE-INFINITY (and
;;; the negative and single ones), constants of a package every image has,
;;; so the text reads back as the same float (SBCL writes SB-EXT, which
;;; Clysm has not).  The infinities are made by the runtime's unchecked
;;; double operations, so the expected output is in
;;; infinity-read-back.expected.

(defvar *inf* (sys::%dexpt2 2000))

(dolist (x (list *inf* (- *inf*) (coerce *inf* 'single-float) (- (coerce *inf* 'single-float))))
  (let* ((text (prin1-to-string x))
         (back (let ((*read-eval* t)) (read-from-string text))))
    (print (list text (eql back x) (type-of back)))))
(print (list (eql sys::double-float-positive-infinity *inf*)
             (> sys::double-float-positive-infinity most-positive-double-float)
             (< sys::single-float-negative-infinity most-negative-single-float)))
