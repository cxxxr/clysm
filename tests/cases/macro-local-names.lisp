;;; Macros whose expanders bind variables, parameters and local functions
;;; named as the functions the compiler replaces in code it evaluates itself
;;; (GENSYM, INTERN, MACROEXPAND-1, CONSTANTP...): only the calls are
;;; replaced, not the bindings, lambda lists, CASE keys or slots that begin
;;; with those names (DO-DECODED-ARGLIST of micros: LET of GENSYM in an FLET
;;; in a DEFMACRO).
(defmacro dc (x &body clauses)
  (declare (ignore x))
  (flet ((gen (clause)
           (destructuring-bind ((&optional arg) . body) (cdr clause)
             (let ((gensym (gensym "A+")))
               `(dolist (,gensym '(1 2)) (let (,@(when arg `((,arg ,gensym)))) ,@body))))))
    `(progn ,@(mapcar #'gen clauses))))
(defun f () (let ((r 0)) (dc nil (:x (a) (incf r a))) r))
(print (f))

(defmacro let-named ()
  (let ((gensym 1) (intern 2))
    (let* ((constantp (+ gensym intern)))
      (list 'quote (list gensym intern constantp)))))
(print (let-named))

(defmacro params (&optional (gensym 10) &key (intern (gensym)))
  (list 'quote (list gensym (symbolp intern))))
(print (params))
(print (params 3 :intern 4))

(defmacro loops ()
  (let ((r nil))
    (dolist (gensym '(a b)) (push gensym r))
    (dotimes (intern 2) (push intern r))
    (do ((find-symbol 0 (1+ find-symbol))) ((= find-symbol 2)) (push find-symbol r))
    (multiple-value-bind (gensym intern) (values :x :y) (push (list gensym intern) r))
    (list 'quote (nreverse r))))
(print (loops))

(defmacro keys (x)
  (list 'quote
        (list (case x ((gensym) :gensym-key) ((intern find-symbol) :package-key) (t :other))
              (cond (x :true)))))
(print (keys gensym))
(print (keys find-symbol))
(print (keys other))

(defmacro lambdas ()
  (list 'quote (mapcar (lambda (gensym) (* 2 gensym)) '(1 2 3))))
(print (lambdas))

(defmacro handlers ()
  (list 'quote
        (handler-case (error "boom")
          (error (gensym) (declare (ignore gensym)) :caught))))
(print (handlers))

(defmacro still-replaced ()
  ;; (the calls are still those of the compiler: a fresh symbol, uninterned)
  (let ((g (gensym "X")) (h (funcall #'gensym)))
    (list 'quote (list (symbol-package g) (symbol-package h) (constantp 1)))))
(print (still-replaced))
