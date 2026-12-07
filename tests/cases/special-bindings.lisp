;; Dynamic bindings: many specials at once (in a native program, symbols of
;; the same bucket of its table of bindings, native/rt/os.c), a binding stack
;; that grows while bindings are live, non-local exits through bindings, and
;; SET / SYMBOL-VALUE / BOUNDP / MAKUNBOUND of bound specials.
(defvar *a* :global-a)
(defvar *b* :global-b)
(defparameter *syms*
  (loop for i below 2500
        collect (let ((s (intern (format nil "SPECIAL-BINDINGS-~D" i))))
                  (proclaim `(special ,s))
                  (setf (symbol-value s) (- i))
                  s)))

;; every symbol bound, each read back, some written, then all unbound
(defun many ()
  (progv *syms* (loop for i below 2500 collect i)
    (let ((ok 0))
      (loop for s in *syms* for i from 0
            when (eql (symbol-value s) i) do (incf ok))
      (loop for s in *syms* for i from 0 when (evenp i) do (set s (* 2 i)))
      (let ((sum 0))
        (loop for s in *syms* for i from 0
              do (incf sum (if (evenp i) (- (symbol-value s) (* 2 i)) (- (symbol-value s) i))))
        (list ok sum)))))
(print (many))
(print (loop for s in *syms* for i from 0 count (eql (symbol-value s) (- i))))

;; nested bindings of symbols of one bucket and others, innermost first
(defun nested (syms depth)
  (if (zerop depth)
      (loop for s in syms collect (symbol-value s))
      (progv syms (loop for s in syms collect (list depth (symbol-value s)))
        (nested syms (1- depth)))))
(print (nested (subseq *syms* 0 5) 3))

;; a deep recursion binding *a* and *b* at each level (the stack grows)
(defun deep (n)
  (if (zerop n)
      (list *a* *b*)
      (let ((*a* n) (*b* (list n *a*)))
        (let ((r (deep (1- n))))
          (unless (and (eql *a* n) (equal *b* (list n (if (= n 3000) :global-a (1+ n)))))
            (error "wrong binding at ~D: ~S ~S" n *a* *b*))
          r))))
(print (deep 3000))
(print (list *a* *b*))

;; a THROW out of 2000 levels of bindings, then the global values
(defun deep-throw (n)
  (let ((*a* n))
    (if (zerop n) (throw 'out (list *a* *b*)) (deep-throw (1- n)))))
(print (catch 'out (let ((*b* :thrown)) (deep-throw 2000))))
(print (list *a* *b*))

;; SETQ of a bound special, and of the global value after the binding
(defun setq-bound ()
  (let ((*a* 1))
    (setq *a* 2)
    (let ((*a* 3)) (setq *a* 4))
    (list *a* (symbol-value '*a*))))
(print (setq-bound))
(setq *a* :new-global)
(print *a*)

;; BOUNDP and MAKUNBOUND of a bound special: the binding is unbound, not the
;; global value
(defvar *c* :global-c)
(print (let ((*c* 1)) (makunbound '*c*) (boundp '*c*)))
(print (list (boundp '*c*) *c*))

;; a function's special parameters
(defun spec-params (*a* *b*) (list *a* *b* (symbol-value '*a*)))
(print (spec-params 10 20))
(print (list *a* *b*))
