;;; The quotient alone of FLOOR, TRUNCATE, CEILING and ROUND of a single (by
;;; nothing, a single or a fixnum) and of fixnums (by nothing, or CEILING and
;;; ROUND by a fixnum not zero) is computed inline (issue #145): the results
;;; are those of the general functions, with the helper for a quotient that
;;; is not a fixnum and for a zero divisor.

(defmacro define-quotients (name type op &rest divisor)
  `(defun ,name (x ,@(when (and divisor (symbolp (first divisor))) divisor))
     (declare (type ,type x) ,@(when (and divisor (symbolp (first divisor))) `((type ,(second divisor) ,(first divisor))))
              (optimize (speed 3)))
     (values (,op x ,@(when divisor (list (if (symbolp (first divisor)) (first divisor) (first divisor))))))))

(defmacro define-all (type &rest divisor)
  `(list ,@(loop for op in '(truncate floor ceiling round)
                 collect (let ((name (intern (format nil "Q-~A-~A-~A" type op divisor))))
                           `(progn (define-quotients ,name ,type ,op ,@(when divisor (list (first divisor))))
                                   (function ,name))))))

;; a single by nothing and by 3
(defvar *s1* (define-all single-float))
(defvar *s3* (define-all single-float 3))
(defun s-by (op x y) (declare (single-float x) (fixnum y) (optimize (speed 3)))
  (ecase op (0 (values (truncate x y))) (1 (values (floor x y))) (2 (values (ceiling x y))) (3 (values (round x y)))))
(defun s-by-s (op x y) (declare (single-float x y) (optimize (speed 3)))
  (ecase op (0 (values (truncate x y))) (1 (values (floor x y))) (2 (values (ceiling x y))) (3 (values (round x y)))))
(defvar *singles* '(0.0 -0.0 0.5 -0.5 1.5 -1.5 2.5 -2.5 2.4999998 7.0 -7.0 7.5 -7.5 1e6 -1e6 123456.78
                    5.368709e8 -5.368709e8 1e9 -1e9 1e20 -1e20 8.5 -8.5 4.5))
(dolist (x *singles*)
  (print (list x (mapcar (lambda (f) (funcall f x)) *s1*) (mapcar (lambda (f) (funcall f x)) *s3*)
               (loop for op below 4 collect (s-by op x -2)) (loop for op below 4 collect (s-by-s op x 0.75))
               (loop for op below 4 collect (s-by-s op x -2.5)))))
(print (handler-case (s-by 1 1.5 0) (division-by-zero () :division-by-zero)))
(print (handler-case (s-by-s 3 1.5 0.0) (division-by-zero () :division-by-zero)))

;; fixnums: by nothing, and CEILING and ROUND by a constant and by a variable
(defvar *f1* (define-all (integer -536870912 536870911)))
(defvar *f3* (define-all (integer -536870912 536870911) 3))
(defvar *f-3* (define-all (integer -536870912 536870911) -3))
(defun f-by (op x y) (declare (type (integer -536870912 536870911) x) (type (integer 1 1000) y) (optimize (speed 3)))
  (ecase op (2 (values (ceiling x y))) (3 (values (round x y)))))
(defun f-by-neg (op x y) (declare (type (integer -1000 1000) x) (type (integer -1000 -1) y) (optimize (speed 3)))
  (ecase op (2 (values (ceiling x y))) (3 (values (round x y)))))
(dolist (x '(0 1 -1 2 -2 3 -3 4 -4 5 -5 6 -6 7 -7 9 -9 10 -10 15 -15 536870911 -536870912))
  (print (list x (mapcar (lambda (f) (funcall f x)) *f1*) (mapcar (lambda (f) (funcall f x)) *f3*)
               (mapcar (lambda (f) (funcall f x)) *f-3*)
               (loop for y in '(1 2 4 7) append (list (f-by 2 x y) (f-by 3 x y)))
               (when (<= -1000 x 1000) (loop for y in '(-1 -2 -4 -7) append (list (f-by-neg 2 x y) (f-by-neg 3 x y)))))))
(defun f-by-neg2 (op x y)
  (declare (type (integer -536870912 536870911) x) (type (integer -1000 -2) y) (optimize (speed 3)))
  (ecase op (0 (values (truncate x y))) (1 (values (floor x y))) (2 (values (ceiling x y))) (3 (values (round x y)))))
(dolist (x '(-536870912 536870911 -7 7 0 -5 5))
  (print (list x (loop for y in '(-2 -3 -1000) collect (loop for op below 4 collect (f-by-neg2 op x y))))))
(print (mapcar (lambda (f) (funcall f -536870912.0)) *s1*))
(print (mapcar (lambda (f) (funcall f 536870912.0)) *s1*))
(print (loop for op below 4 collect (s-by-s op most-positive-single-float 25.0)))
(print (loop for op below 4 collect (s-by-s op -1e20 3.0)))
(print (loop for op below 4 collect (s-by op 3e9 7)))
(print (handler-case (s-by-s 1 most-positive-single-float 0.5) (floating-point-overflow () :overflow)))
