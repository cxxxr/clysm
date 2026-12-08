;;;; types.lisp — flow-sensitive type inference over the AST
;;;;
;;;; Before a lambda is compiled, its body is interpreted abstractly: every
;;;; lexical variable of the lambda that is not both captured and assigned has
;;;; a type at each point of the body (assignments update it, tests refine it:
;;;; in the true branch of (< i n) with N an integer at most 99, I is at most
;;;; 98), loops (TAGBODY) are iterated to a fixed point with widening.  The
;;;; type of every node is recorded for the code generator, and every variable
;;;; gets the union of the values it is bound and assigned to, from which its
;;;; representation is chosen (a raw f64 or i32 local instead of an eqref).
;;;;
;;;; A type is a set of kinds (bits) and, for its integers, a range [lo, hi]
;;;; (NIL = unbounded).  Double-floats are split by sign so that (sqrt x) of a
;;;; double that is not MINUSP is known to be a double.

(in-package :clysm)

(defconstant +k-int+ 1)
(defconstant +k-ratio+ 2)
(defconstant +k-single+ 4)
(defconstant +k-dpos+ 8)                ; double-float, not MINUSP (also -0.0, NaN)
(defconstant +k-dneg+ 16)               ; double-float, MINUSP
(defconstant +k-complex+ 32)
(defconstant +k-char+ 64)
(defconstant +k-null+ 128)
(defconstant +k-sym+ 256)               ; symbols other than NIL
(defconstant +k-cons+ 512)
(defconstant +k-string+ 1024)           ; simple strings ($string)
(defconstant +k-svec+ 2048)             ; simple vectors ($vector)
(defconstant +k-func+ 4096)
(defconstant +k-other+ 8192)
(defconstant +k-limbs+ 16384)           ; bignum digit arrays ($limbs)
(defconstant +k-cdouble+ 32768)          ; complex numbers with double-float parts ($complex-d)
(defconstant +k-csingle+ 65536)          ; complex numbers with single-float parts ($complex-s)
(defconstant +k-all+ 131071)
(defconstant +k-double+ 24)
(defconstant +k-float+ 28)
(defconstant +k-rational+ 3)
(defconstant +k-real+ 31)
(defconstant +k-number+ 98367)           ; the reals and the three kinds of complex numbers
(defconstant +k-anycomplex+ 98336)
(defconstant +k-bool+ 384)
(defconstant +k-list+ 640)

(defstruct (ty (:constructor %ty (bits lo hi &optional cls))) (bits 0) (lo nil) (hi nil)
  (cls nil))   ; for instances only: the name of a structure class they belong to

;;; Types are not changed once made, and most of those made are of a few
;;; kinds with no range and no class (the type of NIL, of a symbol, of
;;; anything but NIL...: 3 million a compilation of the runtime): one object
;;; for each set of kinds.
(defvar *kinds-types* (make-hash-table) "bits -> the type of those kinds, no range, no class")

(defun kinds-ty (bits)
  (or (gethash bits *kinds-types*)
      (setf (gethash bits *kinds-types*) (%ty bits nil nil))))

(defun mkty (bits &optional lo hi cls)
  (if (logtest bits +k-int+)
      (if (and lo hi (> lo hi))
          (kinds-ty (logandc2 bits +k-int+))
          (%ty bits lo hi))
      ;; a class describes the +k-other+ part (with simple vectors or strings
      ;; for the class of arrays of any rank, see VEC-TY)
      (let ((cls (and cls (logtest bits +k-other+)
                      (zerop (logandc2 bits (logior +k-other+ +k-svec+ +k-string+)))
                      (or (= bits +k-other+) (anyrank-class-p cls))
                      cls)))
        (if cls (%ty bits nil nil cls) (kinds-ty bits)))))

(defvar *ty-top* (%ty +k-all+ nil nil))
(defvar *ty-bottom* (%ty 0 nil nil))
(defvar *ty-bool* (%ty +k-bool+ nil nil))
(defvar *ty-fixnum* (%ty +k-int+ +most-negative-fixnum+ +most-positive-fixnum+))
(defvar *ty-index* (%ty +k-int+ 0 (1- +most-positive-fixnum+)))
(defvar *ty-number* (%ty +k-number+ nil nil))
(defvar char-code-limit* 1114112)

(defun ty-bottom-p (ty) (zerop (ty-bits ty)))
(defun ty-int-p (ty) (logtest (ty-bits ty) +k-int+))
(defun ty-only-p (ty mask) (and (not (ty-bottom-p ty)) (zerop (logandc2 (ty-bits ty) mask))))

(defun bound-min (a b) (and a b (min a b)))
(defun bound-max (a b) (and a b (max a b)))

(defun ty-union (a b)
  (cond ((eq a b) a)
        ((ty-bottom-p a) b)
        ((ty-bottom-p b) a)
        ;; (the usual case of joined environments: nothing to make)
        ((ty-equal a b) a)
        (t (let ((ia (ty-int-p a)) (ib (ty-int-p b)))
             (mkty (logior (ty-bits a) (ty-bits b))
                   (cond ((and ia ib) (bound-min (ty-lo a) (ty-lo b))) (ia (ty-lo a)) (t (ty-lo b)))
                   (cond ((and ia ib) (bound-max (ty-hi a) (ty-hi b))) (ia (ty-hi a)) (t (ty-hi b)))
                   (if (eq (ty-cls a) (ty-cls b))
                       (ty-cls a)
                       (union-array-class a b)))))))

(defun struct-class-includes-p (child parent)
  "The structure class named CHILD includes (:INCLUDE, directly or not) the
one named PARENT, as its description known at compile time says
(runtime/struct.lisp)."
  (and child (symbolp child) parent (symbolp parent)
       (let ((d (get child 'clysm-sys::%struct-description)))
         (and (consp d) (null (car d)) (member parent (nth 7 d)) t))))

(defun ty-intersect (a b)
  (mkty (logand (ty-bits a) (ty-bits b))
        (cond ((null (ty-lo a)) (ty-lo b)) ((null (ty-lo b)) (ty-lo a)) (t (max (ty-lo a) (ty-lo b))))
        (cond ((null (ty-hi a)) (ty-hi b)) ((null (ty-hi b)) (ty-hi a)) (t (min (ty-hi a) (ty-hi b))))
        ;; (an object of a structure class that is found to be of one the
        ;; class includes, by an accessor or a predicate of that one, is
        ;; still of its class)
        (let ((ca (ty-cls a)) (cb (ty-cls b)))
          (cond ((null cb) ca)
                ((and ca (struct-class-includes-p ca cb)) ca)
                (t cb)))))

(defun ty-remove (ty mask) (mkty (logandc2 (ty-bits ty) mask) (ty-lo ty) (ty-hi ty)))

(defun ty-equal (a b)
  (and (= (ty-bits a) (ty-bits b)) (eq (ty-cls a) (ty-cls b))
       (or (not (ty-int-p a)) (and (eql (ty-lo a) (ty-lo b)) (eql (ty-hi a) (ty-hi b))))))

(defun ty-in-range-p (ty lo hi)
  "TY is only integers within [LO, HI]."
  (and (ty-only-p ty +k-int+) (ty-lo ty) (ty-hi ty) (>= (ty-lo ty) lo) (<= (ty-hi ty) hi)))

(defun ty-fixnum-p (ty) (ty-in-range-p ty +most-negative-fixnum+ +most-positive-fixnum+))
(defun ty-eq-comparable-p (ty)
  "EQL of a value of TY and anything is EQ: TY holds no number that is
boxed (an integer only within the fixnums)."
  (and (not (ty-bottom-p ty))
       (zerop (logand (ty-bits ty) (logandc2 +k-number+ +k-int+)))
       (or (not (ty-int-p ty))
           (and (ty-lo ty) (ty-hi ty)
                (>= (ty-lo ty) +most-negative-fixnum+) (<= (ty-hi ty) +most-positive-fixnum+)))))
(defun ty-int32-p (ty) (ty-in-range-p ty (- (expt 2 31)) (1- (expt 2 31))))
(defun ty-int64-p (ty) (ty-in-range-p ty (- (expt 2 63)) (1- (expt 2 63))))
(defun ty-double-p (ty) (ty-only-p ty +k-double+))
(defun ty-single-p (ty) (ty-only-p ty +k-single+))
(defun ty-cdouble-p (ty) (ty-only-p ty +k-cdouble+))
(defun ty-csingle-p (ty) (ty-only-p ty +k-csingle+))
(defun ty-nonneg-p (ty)
  "Every real in TY is >= 0 (or a double that is not MINUSP)."
  (and (zerop (logand (ty-bits ty) (logior +k-ratio+ +k-single+ +k-dneg+ +k-anycomplex+)))
       (or (not (ty-int-p ty)) (and (ty-lo ty) (>= (ty-lo ty) 0)))))

(defun int-ty (lo hi) (mkty +k-int+ lo hi))

(defun const-ty (x)
  (cond ((null x) (mkty +k-null+))
        ((symbolp x) (mkty +k-sym+))
        ((integerp x) (int-ty x x))
        ((typep x 'ratio) (mkty +k-ratio+))
        ((typep x 'double-float) (mkty (if (minusp x) +k-dneg+ +k-dpos+)))
        ((floatp x) (mkty +k-single+))
        ((complexp x) (mkty (typecase (realpart x)
                              (double-float +k-cdouble+) (single-float +k-csingle+) (t +k-complex+))))
        ((characterp x) (mkty +k-char+))
        ((consp x) (mkty +k-cons+))
        ((simple-string-p x) (mkty +k-string+))
        ((simple-vector-p x) (mkty +k-svec+))
        ((simple-bit-vector-p x) (vec-ty :bits))
        (t (mkty +k-other+))))

;;; Simple arrays of a known storage kind (layout.lisp *storage-kinds*): a
;;; simple vector is +k-svec+, a simple string +k-string+; the specialized
;;; vectors and the two-dimensional simple arrays are +k-other+ with a class:
;;; the storage's Wasm type name (:f64vec ...) for a vector, a keyword naming
;;; the kind (:md2-f64vec ...) for a two-dimensional array.
(defparameter *md2-classes*
  (loop for k in *storage-kinds*
        collect (cons (first k) (intern (concatenate 'string "MD2-" (symbol-name (first k))) :keyword))))

(defparameter *anyrank-classes*
  (loop for k in *storage-kinds*
        collect (cons (first k) (intern (concatenate 'string "ARR-" (symbol-name (first k))) :keyword))))
(defun union-array-class (a b)
  "The class of simple arrays of any rank over one kind of storage when A
and B are only simple arrays over that kind (a vector and an array of any
rank: the two branches of an inline MAKE-ARRAY of a size of unknown type),
else NIL."
  (let ((mask (logior +k-other+ +k-svec+ +k-string+)))
    (when (and (zerop (logandc2 (ty-bits a) mask)) (zerop (logandc2 (ty-bits b) mask)))
      (let ((ka (ty-array-kind a)))
        (when (and ka (eq ka (ty-array-kind b)))
          (cdr (assoc ka *anyrank-classes*)))))))

(defun anyrank-class-p (cls) (and (rassoc cls *anyrank-classes*) t))

(defun anyrank-ty (kind)
  "Simple arrays over a storage of KIND, of any rank (the vectors are the storage itself)."
  (mkty (logior +k-other+ (case kind (:vector +k-svec+) (:string +k-string+) (t 0)))
        nil nil (cdr (assoc kind *anyrank-classes*))))

(defun ty-array-kind (ty)
  "When TY is only simple arrays over one kind of storage: the kind, and :VEC
(vectors), :MD2 (two-dimensional arrays) or :ANY (any rank)."
  (let ((cls (ty-cls ty)))
    (cond ((ty-bottom-p ty) nil)
          ((ty-vec-kind ty) (values (ty-vec-kind ty) :vec))
          ((ty-md2-kind ty) (values (ty-md2-kind ty) :md2))
          ((and cls (rassoc cls *anyrank-classes*)) (values (car (rassoc cls *anyrank-classes*)) :any)))))

(defun vec-ty (kind)
  (case kind
    (:vector (mkty +k-svec+))
    (:string (mkty +k-string+))
    (t (mkty +k-other+ nil nil kind))))
(defun md2-ty (kind) (mkty +k-other+ nil nil (cdr (assoc kind *md2-classes*))))

(defun ty-vec-kind (ty)
  "The storage kind when TY is only simple vectors of one kind, else NIL."
  (cond ((ty-only-p ty +k-svec+) :vector)
        ((ty-only-p ty +k-string+) :string)
        ((and (ty-only-p ty +k-other+) (ty-cls ty) (storage-kind-info (ty-cls ty))) (ty-cls ty))))
(defun ty-md2-kind (ty)
  "The storage kind when TY is only two-dimensional simple arrays over one kind of storage."
  (and (ty-only-p ty +k-other+) (ty-cls ty) (car (rassoc (ty-cls ty) *md2-classes*))))

(defun storage-elt-ty (kind)
  "The type of the elements of a storage of KIND."
  (destructuring-bind (name et wt lo hi) (storage-kind-info kind)
    (declare (ignore name et wt))
    (case kind
      (:vector *ty-top*)
      (:string (mkty +k-char+))
      (:f32vec (mkty +k-single+))
      (:f64vec (mkty +k-double+))
      (t (int-ty lo hi)))))

(defun deftype-expansion (spec)
  "The expansion of SPEC when it names a type defined by DEFTYPE (known to the
compiler: in the file being compiled, or in the image), else NIL."
  (let* ((name (if (consp spec) (car spec) spec))
         (expander (and (symbolp name) name (get name 'clysm-sys::%deftype))))
    (when expander
      (let ((r (ignore-errors (list (funcall expander (if (consp spec) (cdr spec) nil))))))
        (and r (not (equal (car r) spec)) (car r))))))

(defun expand-deftypes (spec &optional (depth 0))
  (let ((e (and (< depth 8) (deftype-expansion spec))))
    (if e (expand-deftypes e (1+ depth)) spec)))

(defun array-spec-ty (et dims)
  "The type of (SIMPLE-ARRAY ET DIMS)."
  (let ((kind (storage-kind-of-element-type (expand-deftypes et)))
        (rank (cond ((integerp dims) dims) ((listp dims) (length dims)))))
    (cond ((or (null kind) (eq et '*)) *ty-top*)
          ((eql rank 1) (vec-ty kind))
          ((eql rank 2) (md2-ty kind))
          ((eq dims '*) (anyrank-ty kind))
          (t (mkty +k-other+)))))

(defun declared-integer-intersection (spec)
  "The exact interval of a nonempty intersection of contiguous integer types."
  (let ((range nil))
    (labels ((visit (form)
               (let ((type (expand-deftypes form)))
                 (cond ((and (consp type) (eq (car type) 'and))
                        (and (cdr type) (every #'visit (cdr type))))
                       ((if (consp type)
                            (member (car type) '(integer signed-byte unsigned-byte))
                            (member type '(integer fixnum bit signed-byte unsigned-byte)))
                        (let ((leaf (declared-ty type)))
                          (setf range (if range (ty-intersect range leaf) leaf))))))))
      (when (and (visit spec) (not (ty-bottom-p range)))
        range))))

(defun declared-ty (spec)
  "The type of the Lisp type specifier SPEC (an over-approximation)."
  (let* ((spec (expand-deftypes spec))
         (name (if (consp spec) (car spec) spec)))
    (flet ((int-range (lo hi)
             (int-ty (cond ((integerp lo) lo) ((and (consp lo) (integerp (car lo))) (1+ (car lo))))
                     (cond ((integerp hi) hi) ((and (consp hi) (integerp (car hi))) (1- (car hi)))))))
      (case name
        (fixnum *ty-fixnum*)
        (integer (if (consp spec) (int-range (second spec) (third spec)) (int-ty nil nil)))
        (unsigned-byte (int-ty 0 (if (and (consp spec) (integerp (second spec))) (1- (expt 2 (second spec))) nil)))
        (signed-byte (if (and (consp spec) (integerp (second spec)))
                         (int-ty (- (expt 2 (1- (second spec)))) (1- (expt 2 (1- (second spec)))))
                         (int-ty nil nil)))
        (bit (int-ty 0 1))
        (double-float (mkty +k-double+))
        ((single-float short-float) (mkty +k-single+))
        (float (mkty +k-float+))
        (rational (mkty +k-rational+))
        (real (mkty +k-real+))
        (number (mkty +k-number+))
        (complex (mkty (cond ((not (consp spec)) +k-anycomplex+)
                             ((member (second spec) '(double-float long-float)) +k-cdouble+)
                             ((member (second spec) '(single-float short-float)) +k-csingle+)
                             (t +k-anycomplex+))))
        ((character base-char standard-char) (mkty +k-char+))
        (cons (mkty +k-cons+))
        (list (mkty +k-list+))
        (null (mkty +k-null+))
        (symbol (mkty (logior +k-null+ +k-sym+)))
        ((simple-string simple-base-string) (mkty +k-string+))
        (simple-vector (mkty +k-svec+))
        (simple-bit-vector (vec-ty :bits))
        (simple-array (cond ((and (consp spec) (consp (cdr spec)) (consp (cddr spec)) (null (cdddr spec)))
                             (array-spec-ty (second spec) (third spec)))
                            ((and (consp spec) (consp (cdr spec)) (null (cddr spec)))
                             (array-spec-ty (second spec) '*))
                            (t *ty-top*)))
        (function (mkty +k-func+))
        (and
         ;; Only intersect integer intervals. Other restrictions (e.g.
         ;; SATISFIES) must keep their ordinary runtime type check.
         (or (declared-integer-intersection spec) *ty-top*))
        (or (if (and (consp spec) (cdr spec))
                (reduce #'ty-union (mapcar #'declared-ty (cdr spec)))
                *ty-top*))
        ;; an instance of a structure class (or of one including it)
        (t (if (struct-class-type-p spec) (mkty +k-other+ nil nil spec) *ty-top*))))))

(defun ftype-useful-spec-p (spec)
  "Whether the compiler makes something of the type SPEC of an FTYPE (src/frontend.lisp)."
  (and spec (not (eq spec t))
       (let ((ty (ignore-errors (declared-ty spec))))
         ;; (not a structure class: the checks would cost what they save)
         (and ty (/= (ty-bits ty) +k-all+) (not (struct-class-type-p (ty-cls ty)))))))

(defun type-test-form (var spec)
  "A form true when the value of the variable VAR is of the type SPEC (one of
which DECLARED-TY knows something)."
  (let* ((exp (or (ignore-errors (expand-deftypes spec)) spec))
         (ty (ignore-errors (declared-ty exp))))
    ;; (an integer test the compiler leaves out where the type of the value shows it holds)
    (cond ((integer-decl-p exp) (integer-decl-test var exp))
          ;; (a compound FUNCTION type is not one for TYPEP: the value is a function)
          ((and (consp exp) (eq (car exp) 'function)) `(functionp ,var))
          ((and ty (= (ty-bits ty) +k-svec+) (null (ty-cls ty))) `(clysm-sys::%simple-vector-p ,var))
          ((and ty (= (ty-bits ty) +k-string+) (null (ty-cls ty))) `(clysm-sys::%simple-string-p ,var))
          ((and (consp exp) (eq (car exp) 'or) (cdr exp)
                (every (lambda (s) (let ((ty (ignore-errors (declared-ty s)))) (and ty (/= (ty-bits ty) +k-all+))))
                       (cdr exp)))
           `(or ,@(mapcar (lambda (s) (type-test-form var s)) (cdr exp))))
          (t (let ((pred (cdr (assoc exp '((simple-vector . clysm-sys::%simple-vector-p) (cons . consp) (list . listp)
                                            (symbol . symbolp) (function . functionp) (null . null)
                                            (character . characterp) (simple-string . clysm-sys::%simple-string-p)
                                            (double-float . clysm-sys::%double-float-p))
                                     :test #'equal))))
               (if pred `(,pred ,var) `(typep ,var ',spec)))))))

;;; ------------------------------------------------------------
;;; Arithmetic
;;; ------------------------------------------------------------

(defun range-op (op alo ahi blo bhi)
  (ecase op
    (:add (values (and alo blo (+ alo blo)) (and ahi bhi (+ ahi bhi))))
    (:sub (values (and alo bhi (- alo bhi)) (and ahi blo (- ahi blo))))
    (:mul (if (and alo ahi blo bhi)
              (let ((ps (list (* alo blo) (* alo bhi) (* ahi blo) (* ahi bhi))))
                (values (reduce #'min ps) (reduce #'max ps)))
              (values nil nil)))))

(defun arith-ty (op a b)
  "The type of (OP A B) for OP in :add :sub :mul :div (the result of a call that returns)."
  (let ((ab (ty-bits a)) (bb (ty-bits b)) (bits 0) (lo nil) (hi nil) (int-unbounded nil))
    (when (or (not (logtest ab +k-number+)) (not (logtest bb +k-number+)))
      (return-from arith-ty *ty-bottom*))
    (when (or (logtest ab +k-complex+) (logtest bb +k-complex+))
      (return-from arith-ty *ty-number*))
    (flet ((has (bits k) (logtest bits k)))
      ;; integer x integer
      (when (and (has ab +k-int+) (has bb +k-int+))
        (if (eq op :div)
            (setf bits (logior bits +k-int+ +k-ratio+) int-unbounded t)
            (progn (setf bits (logior bits +k-int+))
                   (multiple-value-setq (lo hi) (range-op op (ty-lo a) (ty-hi a) (ty-lo b) (ty-hi b))))))
      ;; ratios
      (when (or (and (has ab +k-ratio+) (has bb +k-rational+))
                (and (has bb +k-ratio+) (has ab +k-rational+)))
        (setf bits (logior bits +k-int+ +k-ratio+) int-unbounded t))
      ;; single floats
      (when (or (and (has ab +k-single+) (has bb (logior +k-rational+ +k-single+)))
                (and (has bb +k-single+) (has ab (logior +k-rational+ +k-single+))))
        (setf bits (logior bits +k-single+)))
      ;; doubles
      (when (or (and (has ab +k-double+) (has bb +k-real+))
                (and (has bb +k-double+) (has ab +k-real+)))
        (setf bits (logior bits
                           (if (and (member op '(:add :mul :div)) (ty-nonneg-p a) (ty-nonneg-p b))
                               +k-dpos+
                               +k-double+))))
      ;; complex numbers with float parts (the result is one too)
      (let ((cf (logior +k-cdouble+ +k-csingle+)))
        (when (or (and (has ab +k-cdouble+) (has bb (logior +k-real+ cf)))
                  (and (has bb +k-cdouble+) (has ab (logior +k-real+ cf)))
                  (and (has ab +k-csingle+) (has bb +k-double+))
                  (and (has bb +k-csingle+) (has ab +k-double+)))
          (setf bits (logior bits +k-cdouble+)))
        (when (or (and (has ab +k-csingle+) (has bb (logior +k-rational+ +k-single+ +k-csingle+)))
                  (and (has bb +k-csingle+) (has ab (logior +k-rational+ +k-single+ +k-csingle+))))
          (setf bits (logior bits +k-csingle+))))
      (if int-unbounded (mkty bits nil nil) (mkty bits lo hi)))))

(defun negate-ty (a)
  (let ((r (arith-ty :sub (int-ty 0 0) a)))
    (if (logtest (ty-bits a) +k-double+) (mkty (logior (ty-bits r) +k-double+) (ty-lo r) (ty-hi r)) r)))

(defun bit-bound (lo hi)
  "N such that [LO, HI] is within [-2^N, 2^N), or NIL."
  (and lo hi (max (integer-length lo) (integer-length hi))))

(defun logical-ty (op a b)
  (if (not (and (ty-int-p a) (ty-int-p b)))
      *ty-bottom*
      (let* ((a (ty-intersect a (int-ty nil nil))) (b (ty-intersect b (int-ty nil nil)))
             (na (and (ty-lo a) (>= (ty-lo a) 0))) (nb (and (ty-lo b) (>= (ty-lo b) 0)))
             (ka (bit-bound (ty-lo a) (ty-hi a))) (kb (bit-bound (ty-lo b) (ty-hi b))))
        (cond ((and (eq op :and) na nb) (int-ty 0 (cond ((null (ty-hi a)) (ty-hi b)) ((null (ty-hi b)) (ty-hi a))
                                                           (t (min (ty-hi a) (ty-hi b))))))
              ((and (eq op :and) na) (int-ty 0 (ty-hi a)))
              ((and (eq op :and) nb) (int-ty 0 (ty-hi b)))
              ((and ka kb)
               (let ((k (max ka kb)))
                 (if (and na nb) (int-ty 0 (1- (expt 2 k))) (int-ty (- (expt 2 k)) (1- (expt 2 k))))))
              (t (int-ty nil nil))))))

(defun ash-ty (a c)
  (if (not (and (ty-int-p a) (ty-int-p c)))
      *ty-bottom*
      (let ((lo (ty-lo a)) (hi (ty-hi a)) (clo (ty-lo c)) (chi (ty-hi c)))
        (cond ((and clo chi (<= chi 0) lo hi)
               ;; right shift: the range shrinks toward 0 / -1
               (int-ty (min 0 (ash lo clo) (ash lo chi)) (max 0 (ash hi clo) (ash hi chi))))
              ((and clo chi (>= clo 0) (<= chi 64) lo hi)
               (int-ty (min (ash lo clo) (ash lo chi)) (max (ash hi clo) (ash hi chi))))
              (t (int-ty nil nil))))))

;;; ------------------------------------------------------------
;;; Result types of primitives and known functions
;;; ------------------------------------------------------------

(defvar *ti-rules* (make-hash-table :test 'eq) "name -> fn (arg-types) -> result type")
(defvar *ti-test-rules* (make-hash-table :test 'eq)
  "name -> fn (arg-types) -> list of (argument-index true-type false-type)")
(defvar *ti-noreturn* (make-hash-table :test 'eq))

(defmacro def-ti-rule (names (args) &body body)
  `(let ((fn (lambda (,args) (declare (ignorable ,args)) ,@body)))
     (dolist (n ',(if (listp names) names (list names))) (setf (gethash n *ti-rules*) fn))))

(defmacro def-ti-test (names (args) &body body)
  `(let ((fn (lambda (,args) (declare (ignorable ,args)) ,@body)))
     (dolist (n ',(if (listp names) names (list names))) (setf (gethash n *ti-test-rules*) fn))))

(dolist (s '(error clysm-sys::%type-error clysm-sys::%signal-type-error)) (setf (gethash s *ti-noreturn*) t))

(def-ti-rule + (a) (if (= (length a) 2) (arith-ty :add (first a) (second a)) *ty-number*))
(def-ti-rule - (a) (case (length a)
                     (1 (negate-ty (first a)))
                     (2 (arith-ty :sub (first a) (second a)))
                     (t *ty-number*)))
(def-ti-rule * (a) (if (= (length a) 2) (arith-ty :mul (first a) (second a)) *ty-number*))
(def-ti-rule / (a) (if (= (length a) 2) (arith-ty :div (first a) (second a)) *ty-number*))
(def-ti-rule 1+ (a) (arith-ty :add (first a) (int-ty 1 1)))
(def-ti-rule 1- (a) (arith-ty :sub (first a) (int-ty 1 1)))
(def-ti-rule logand (a) (if (= (length a) 2) (logical-ty :and (first a) (second a)) (int-ty nil nil)))
(def-ti-rule logior (a) (if (= (length a) 2) (logical-ty :or (first a) (second a)) (int-ty nil nil)))
(def-ti-rule logxor (a) (if (= (length a) 2) (logical-ty :xor (first a) (second a)) (int-ty nil nil)))
(def-ti-rule ash (a) (ash-ty (first a) (second a)))
(def-ti-rule (clysm-sys::%fx+ clysm-sys::%fx- clysm-sys::%fx* clysm-sys::%fxlogand clysm-sys::%fxlogior
              clysm-sys::%fxlogxor clysm-sys::%fxtruncate clysm-sys::%fxrem clysm-sys::%fxash-left
              clysm-sys::%fxash-right)
    (a) *ty-fixnum*)
(def-ti-rule (< > <= >= = /= eq eql equal not null consp atom listp symbolp functionp characterp zerop
              plusp minusp evenp oddp integerp floatp realp numberp rationalp stringp simple-string-p
              vectorp simple-vector-p arrayp keywordp char= char< char> char<= char>= char/=
              char-equal string= clysm-sys::fixnump clysm-sys::%bignump clysm-sys::%ratiop
              clysm-sys::%single-float-p clysm-sys::%double-float-p clysm-sys::%complexp
              clysm-sys::%complex-d-p clysm-sys::%complex-s-p
              clysm-sys::%simple-string-p clysm-sys::%simple-vector-p clysm-sys::%instancep
              simple-bit-vector-p clysm-sys::double-float-p clysm-sys::single-float-p clysm-sys::ratiop
              clysm-sys::bignump clysm-sys::%integerp
              boundp fboundp clysm-sys::%fx< clysm-sys::%fx> clysm-sys::%fx<= clysm-sys::%fx>=
              clysm-sys::%fx= typep)
    (a) *ty-bool*)
(def-ti-rule (char-code clysm-sys::%char-code char-int) (a) (int-ty 0 (1- char-code-limit*)))
(def-ti-rule (code-char char schar clysm-sys::%schar char-upcase char-downcase) (a) (mkty +k-char+))
(def-ti-rule (length clysm-sys::%svlength clysm-sys::%string-length clysm-sys::%bytes-length
              clysm-sys::%bits-length clysm-sys::%f64vec-length array-total-size clysm-sys::%mdarray-dim1
              clysm-sys::%instance-nslots array-dimension fill-pointer array-row-major-index)
    (a) (int-ty 0 (1- +most-positive-fixnum+)))
(def-ti-rule (clysm-sys::%aref1 svref row-major-aref clysm-sys::%aref2) (a)
  (let ((k (ty-array-kind (first a)))) (if k (storage-elt-ty k) *ty-top*)))
;; a store returns the value (and returns only when it is of the element type)
(def-ti-rule (clysm-sys::%aset1 clysm-sys::%svset clysm-sys::%row-major-aset) (a)
  (let ((k (ty-array-kind (first a))))
    (if k (ty-intersect (third a) (storage-elt-ty k)) (third a))))
(def-ti-rule clysm-sys::%aset2 (a)
  (let ((k (ty-array-kind (first a))))
    (if k (ty-intersect (fourth a) (storage-elt-ty k)) (fourth a))))
(def-ti-rule (clysm-sys::%cd-real clysm-sys::%cd-imag) (a) (mkty +k-double+))
(def-ti-rule (clysm-sys::%cs-real clysm-sys::%cs-imag) (a) (mkty +k-single+))
(def-ti-rule clysm-sys::%make-complex-d (a) (mkty +k-cdouble+))
(def-ti-rule clysm-sys::%make-complex-s (a) (mkty +k-csingle+))
(def-ti-rule complex (a)
  (let ((r (first a)) (i (or (second a) (int-ty 0 0))) (rs (logior +k-rational+ +k-single+)))
    (cond ((not (and (ty-only-p r +k-real+) (ty-only-p i +k-real+))) *ty-number*)
          ((or (ty-double-p r) (ty-double-p i)) (mkty +k-cdouble+))
          ((and (or (ty-single-p r) (ty-single-p i)) (ty-only-p r rs) (ty-only-p i rs)) (mkty +k-csingle+))
          (t *ty-number*))))
(def-ti-rule (realpart imagpart) (a)
  (let ((x (first a)))
    (cond ((ty-cdouble-p x) (mkty +k-double+))
          ((ty-csingle-p x) (mkty +k-single+))
          (t (mkty +k-real+)))))
(def-ti-rule conjugate (a)
  (let ((x (first a))) (if (or (ty-cdouble-p x) (ty-csingle-p x)) x *ty-number*)))
(def-ti-rule cons (a) (mkty +k-cons+))
(def-ti-rule (clysm-sys::%make-limbs clysm-sys::%bignum-mag clysm-sys::%limbs-prefix) (a) (mkty +k-limbs+))
(def-ti-rule clysm-sys::%lref (a) *ty-fixnum*)
(def-ti-rule clysm-sys::%llen (a) (int-ty 0 (1- +most-positive-fixnum+)))
(def-ti-rule clysm-sys::%lset (a) (third a))

;;; After a call of these that returns, the argument is of that type (they
;;; signal an error otherwise): name -> list of (argument-index . type)
(defvar *ti-asserts* (make-hash-table :test 'eq))
(dolist (e (list (list '(clysm-sys::%lref clysm-sys::%lset clysm-sys::%llen) (mkty +k-limbs+))
                 (list '(car cdr first rest) (mkty +k-list+))
                 (list '(rplaca rplacd clysm-sys::%setcar clysm-sys::%setcdr) (mkty +k-cons+))
                 (list '(clysm-sys::%svref clysm-sys::%set-svref clysm-sys::%svlength svref clysm-sys::%svset)
                       (mkty +k-svec+))
                 (list '(schar clysm-sys::%scharset) (mkty +k-string+))))
  (dolist (name (first e)) (setf (gethash name *ti-asserts*) (list (cons 0 (second e))))))
(def-ti-rule (list list*) (a) (mkty +k-list+))
(def-ti-rule (make-string clysm-sys::%make-string string-upcase string-downcase) (a) (mkty +k-string+))
(def-ti-rule clysm-sys::%make-simple-vector (a) (mkty +k-svec+))
(def-ti-rule (sqrt) (a)
  (let ((x (first a)))
    (cond ((and (ty-double-p x) (ty-nonneg-p x)) (mkty +k-dpos+))
          ((ty-double-p x) (mkty (logior +k-dpos+ +k-cdouble+)))
          (t *ty-number*))))
(def-ti-rule (float) (a)
  (let ((x (first a)) (proto (second a)))
    (flet ((sign (bits) (if (and (logtest (ty-bits x) +k-real+) (ty-nonneg-p x)) (logandc2 bits +k-dneg+) bits)))
      (cond ((and proto (ty-double-p proto)) (mkty (sign +k-double+)))
            ((and proto (ty-single-p proto)) (mkty +k-single+))
            ((and (null proto) (ty-double-p x)) x)
            ((and (null proto) (ty-only-p x (logior +k-rational+ +k-single+))) (mkty +k-single+))
            (t (mkty (sign +k-float+)))))))
(def-ti-rule (abs) (a)
  (let ((x (first a)))
    (cond ((or (ty-double-p x) (ty-cdouble-p x)) (mkty +k-dpos+))
          ((or (ty-single-p x) (ty-csingle-p x)) (mkty +k-single+))
          ((ty-only-p x +k-int+)
           (let ((lo (ty-lo x)) (hi (ty-hi x)))
             (int-ty (cond ((and lo (>= lo 0)) lo) ((and hi (<= hi 0)) (- hi)) (t 0))
                     (and lo hi (max (abs lo) (abs hi))))))
          (t (mkty +k-real+)))))
(def-ti-rule (sin cos tan) (a)
  (if (and (= (length a) 1) (ty-double-p (first a))) (mkty +k-double+) *ty-number*))
(def-ti-rule (exp) (a)
  (if (ty-double-p (first a)) (mkty +k-dpos+) *ty-number*))
(def-ti-rule (max min) (a)
  (if (and (= (length a) 2) (ty-only-p (first a) +k-int+) (ty-only-p (second a) +k-int+))
      (ty-union (first a) (second a))
      (cond ((every (lambda (x) (ty-double-p x)) a) (mkty +k-double+))
            ((every (lambda (x) (ty-single-p x)) a) (mkty +k-single+))
            (t (mkty +k-real+)))))
(def-ti-rule (floor truncate ceiling round) (a)
  (let ((x (first a)) (d (second a)))
    (cond ((and (ty-only-p x +k-int+) (or (null d) (and (ty-only-p d +k-int+) (ty-lo d) (> (ty-lo d) 0))))
           (let ((dlo (if d (ty-lo d) 1)))
             (int-ty (and (ty-lo x) (if (>= (ty-lo x) 0) 0 (ty-lo x)))
                     (and (ty-hi x) (if (<= (ty-hi x) 0) 0 (ceiling (ty-hi x) dlo))))))
          ;; a negative divisor: |quotient| <= ceiling(|number| / |divisor|)
          ((and (ty-only-p x +k-int+) (ty-lo x) (ty-hi x) (ty-only-p d +k-int+) (ty-hi d) (< (ty-hi d) 0))
           (let ((m (ceiling (max (abs (ty-lo x)) (abs (ty-hi x))) (- (ty-hi d))))) (int-ty (- m) m)))
          (t (int-ty nil nil)))))
(def-ti-rule (mod) (a)
  (let ((x (first a)) (d (second a)))
    (cond ((and (ty-only-p x +k-int+) (ty-only-p d +k-int+) (ty-lo d) (ty-hi d) (> (ty-lo d) 0))
           (if (and (ty-lo x) (>= (ty-lo x) 0) (ty-hi x))
               (int-ty 0 (min (ty-hi x) (1- (ty-hi d))))
               (int-ty 0 (1- (ty-hi d)))))
          ((and (ty-only-p x +k-int+) (ty-only-p d +k-int+)) (int-ty nil nil))
          (t (mkty +k-real+)))))
(def-ti-rule (rem) (a)
  (let ((x (first a)) (d (second a)))
    (cond ((and (ty-only-p x +k-int+) (ty-only-p d +k-int+) (ty-lo d) (ty-hi d))
           (let ((m (1- (max (abs (ty-lo d)) (abs (ty-hi d))))))
             (int-ty (if (and (ty-lo x) (>= (ty-lo x) 0)) 0 (- m))
                     (if (and (ty-hi x) (<= (ty-hi x) 0)) 0 m))))
          ((and (ty-only-p x +k-int+) (ty-only-p d +k-int+)) (int-ty nil nil))
          (t (mkty +k-real+)))))
(def-ti-rule (integer-length) (a) (int-ty 0 nil))
(def-ti-rule (logcount) (a) (int-ty 0 nil))

;;; ------------------------------------------------------------
;;; Numeric library: result types (the code is in the "Numeric library" part
;;; of typed.lisp and in the helpers of prims.lisp)
;;; ------------------------------------------------------------

(defun float-divmod-types-p (tys)
  "One or two argument types: doubles, or 32-bit integers with a double."
  (and (<= 1 (length tys) 2)
       (some #'ty-double-p tys)
       (every (lambda (ty) (or (ty-double-p ty) (ty-int32-p ty))) tys)))

;; MOD / REM with a double: a double
(let ((old-mod (gethash 'mod *ti-rules*)) (old-rem (gethash 'rem *ti-rules*)))
  (def-ti-rule (mod) (a) (if (float-divmod-types-p a) (mkty +k-double+) (funcall old-mod a)))
  (def-ti-rule (rem) (a) (if (float-divmod-types-p a) (mkty +k-double+) (funcall old-rem a))))
(def-ti-rule (ffloor fceiling ftruncate fround) (a)
  (if (float-divmod-types-p a) (mkty +k-double+) (mkty +k-float+)))
;; (the number of bits of an integer is a fixnum)
(def-ti-rule (integer-length logcount) (a)
  (let ((x (first a)))
    (if (and (ty-only-p x +k-int+) (ty-lo x) (ty-hi x))
        (int-ty 0 (max (integer-length (ty-lo x)) (integer-length (ty-hi x))))
        (int-ty 0 +most-positive-fixnum+))))

(def-ti-rule (isqrt) (a)
  (let ((x (first a)))
    (if (and (ty-only-p x +k-int+) (ty-lo x) (ty-hi x) (>= (ty-lo x) 0))
        (int-ty (isqrt (ty-lo x)) (isqrt (ty-hi x)))
        (int-ty 0 nil))))
(def-ti-rule (clysm-sys::%gcd) (a)
  ;; at most the larger magnitude
  (let ((x (first a)) (y (second a)))
    (if (and (ty-only-p x +k-int+) (ty-only-p y +k-int+) (ty-lo x) (ty-hi x) (ty-lo y) (ty-hi y))
        (int-ty 0 (max (abs (ty-lo x)) (abs (ty-hi x)) (abs (ty-lo y)) (abs (ty-hi y))))
        (int-ty 0 nil))))
(def-ti-rule (clysm-sys::%lcm2) (a) (int-ty 0 nil))
;; (the parts of a rational are integers: sums of them can be integer accumulators)
(def-ti-rule (numerator clysm-sys::%ratio-num) (a) (int-ty nil nil))
(def-ti-rule (denominator clysm-sys::%ratio-den) (a) (int-ty 1 nil))

(def-ti-rule (atan) (a)
  (cond ((and (= (length a) 1) (ty-double-p (first a))) (mkty +k-double+))
        ((and (= (length a) 2) (float-divmod-types-p a)) (mkty +k-double+))
        (t *ty-number*)))
(def-ti-rule (sinh cosh tanh asinh) (a)
  (if (ty-double-p (first a)) (mkty +k-double+) *ty-number*))
;; (the logarithm of a double that is not MINUSP is a double; of others, maybe complex)
(def-ti-rule (log) (a)
  (if (and (= (length a) 1) (ty-double-p (first a)) (ty-nonneg-p (first a))) (mkty +k-double+) *ty-number*))
(def-ti-rule (expt) (a)
  (let ((b (first a)) (p (second a)))
    (cond ((and (ty-double-p b) (ty-nonneg-p b) (ty-double-p p)) (mkty +k-dpos+))
          ((and (ty-only-p b +k-int+) (ty-only-p p +k-int+) (ty-lo p) (>= (ty-lo p) 0)) (int-ty nil nil))
          (t *ty-number*))))

(defun numeric-mv-types (name node)
  "Types of the values of a call of a numeric function, or NIL."
  (let ((tys (mapcar #'node-ty (cddr node))))
    (cond ((and (member name '(floor truncate ceiling round)) (float-divmod-types-p tys))
           (list (node-ty node) (mkty +k-double+)))
          ((and (member name '(ffloor fceiling ftruncate fround)) (float-divmod-types-p tys))
           (list (mkty +k-double+) (mkty +k-double+))))))


;;; Tests: each rule returns a list of (argument-index true-type false-type);
;;; the argument (when it is a variable) is intersected with the type in that branch.
(defun ty-not (ty) (lambda (x) (ty-remove x (ty-bits ty))))

(defun cmp-refinements (op a b)
  "(OP A B) for OP in :lt :le :eq; returns refinements for A and B."
  (let* ((real (mkty +k-real+))
         (ai (ty-only-p (ty-intersect a real) +k-int+))
         (bi (ty-only-p (ty-intersect b real) +k-int+)))
    (flet ((upper (hi) (mkty +k-all+ nil hi))
           (lower (lo) (mkty +k-all+ lo nil))
           (r (x) (ty-intersect x real)))
      (ecase op
        (:lt (list (list 0 (r (if bi (ty-intersect real (upper (and (ty-hi b) (1- (ty-hi b))))) real))
                         (r (if bi (ty-intersect real (lower (ty-lo b))) real)))
                   (list 1 (r (if ai (ty-intersect real (lower (and (ty-lo a) (1+ (ty-lo a))))) real))
                         (r (if ai (ty-intersect real (upper (ty-hi a))) real)))))
        (:le (list (list 0 (r (if bi (ty-intersect real (upper (ty-hi b))) real))
                         (r (if bi (ty-intersect real (lower (and (ty-lo b) (1+ (ty-lo b))))) real)))
                   (list 1 (r (if ai (ty-intersect real (lower (ty-lo a))) real))
                         (r (if ai (ty-intersect real (upper (and (ty-hi a) (1- (ty-hi a))))) real)))))
        (:eq (let ((num *ty-number*))
               (list (list 0 (if bi (ty-union (ty-remove num +k-int+) (ty-intersect b (int-ty nil nil))) num) num)
                     (list 1 (if ai (ty-union (ty-remove num +k-int+) (ty-intersect a (int-ty nil nil))) num) num))))))))

(defun swap-refinements (refs)
  (mapcar (lambda (r) (list (- 1 (first r)) (second r) (third r))) refs))

(def-ti-test (< clysm-sys::%fx<) (a) (cmp-refinements :lt (first a) (second a)))
(def-ti-test (> clysm-sys::%fx>) (a) (swap-refinements (cmp-refinements :lt (second a) (first a))))
(def-ti-test (<= clysm-sys::%fx<=) (a) (cmp-refinements :le (first a) (second a)))
(def-ti-test (>= clysm-sys::%fx>=) (a) (swap-refinements (cmp-refinements :le (second a) (first a))))
(def-ti-test (= clysm-sys::%fx=) (a) (cmp-refinements :eq (first a) (second a)))
(def-ti-test zerop (a) (list (list 0 (ty-union (ty-remove *ty-number* +k-int+) (int-ty 0 0)) *ty-number*)))
(def-ti-test plusp (a) (list (list 0 (ty-remove (mkty +k-real+ 1 nil) +k-dneg+) (mkty +k-real+ nil 0))))
(def-ti-test minusp (a) (list (list 0 (ty-remove (mkty +k-real+ nil -1) +k-dpos+)
                                    (ty-remove (mkty +k-real+ 0 nil) +k-dneg+))))
(def-ti-test (evenp oddp) (a) (list (list 0 (int-ty nil nil) (int-ty nil nil))))
(def-ti-test clysm-sys::%structure-typep (a) nil)
(def-ti-test (null not) (a) (list (list 0 (mkty +k-null+) (ty-remove *ty-top* +k-null+))))
(macrolet ((pred (names mask &optional exact)
             `(def-ti-test ,names (a) (list (list 0 (mkty ,mask)
                                                  ,(if exact `(ty-remove *ty-top* ,mask) '*ty-top*))))))
  (pred consp +k-cons+ t)
  (pred listp +k-list+ t)
  (pred (symbolp) (logior +k-null+ +k-sym+) t)
  (pred (characterp) +k-char+ t)
  (pred (functionp) +k-func+ t)
  (pred (integerp clysm-sys::%integerp) +k-int+ t)
  (pred (rationalp) +k-rational+ t)
  (pred (floatp) +k-float+ t)
  (pred (realp) +k-real+ t)
  (pred (numberp) +k-number+ t)
  (pred (clysm-sys::%double-float-p clysm-sys::double-float-p) +k-double+ t)
  (pred (clysm-sys::%single-float-p clysm-sys::single-float-p) +k-single+ t)
  (pred (clysm-sys::%ratiop clysm-sys::ratiop) +k-ratio+ t)
  (pred (clysm-sys::%complexp) +k-anycomplex+ t)
  (pred (clysm-sys::%complex-d-p) +k-cdouble+ t)
  (pred (clysm-sys::%complex-s-p) +k-csingle+ t)
  (pred (clysm-sys::%simple-string-p) +k-string+ t)
  (pred (clysm-sys::%simple-vector-p simple-vector-p) +k-svec+ t)
  (pred (clysm-sys::%bignump clysm-sys::bignump) +k-int+))
(def-ti-test atom (a) (list (list 0 (ty-remove *ty-top* +k-cons+) (mkty +k-cons+))))

;;; The kinds of objects that SYS::%TYPE-CODE tells apart (runtime/types.lisp,
;;; +TYPE-CODES+): the type of each, and whether it is all of those bits
;;; (so that a false test removes them).
(defparameter *type-code-tys*
  (vector (cons *ty-fixnum* nil) (cons (mkty +k-char+) t) (cons (mkty +k-cons+) t) (cons (mkty +k-null+) t)
          (cons (mkty +k-sym+) t) (cons (mkty +k-other+) nil) (cons (mkty +k-string+) t) (cons (mkty +k-svec+) t)
          (cons (mkty +k-double+) t) (cons (mkty +k-func+) t) (cons (int-ty nil nil) nil) (cons (mkty +k-ratio+) t)
          (cons (mkty +k-single+) t) (cons (mkty +k-anycomplex+) t) (cons (mkty +k-other+) nil)
          (cons (mkty +k-other+) nil) (cons (mkty +k-other+) nil) (cons (mkty (logior +k-other+ +k-limbs+)) nil)))

(defun type-code-mask-tys (mask)
  "The types of the objects whose kinds are in MASK, and of those that are
surely not of them (for the branch where the test is false)."
  (let ((in *ty-bottom*) (out-bits 0))
    (loop for i from 0 below (length *type-code-tys*)
          when (logbitp i mask)
            do (let ((e (svref *type-code-tys* i)))
                 (setf in (ty-union in (car e)))
                 (when (cdr e) (setf out-bits (logior out-bits (ty-bits (car e)))))))
    ;; (the fixnums and the bignums: all the integers; all the kinds of other objects)
    (when (and (logbitp 0 mask) (logbitp 10 mask)) (setf out-bits (logior out-bits +k-int+)))
    (when (every (lambda (i) (logbitp i mask)) '(5 14 15 16 17))
      (setf out-bits (logior out-bits +k-other+ +k-limbs+)))
    (values in (ty-remove *ty-top* out-bits))))

(def-ti-rule clysm-sys::%type-code (a) (int-ty 0 17))
;; (the index of an entry of a hash table, or -1)
(def-ti-rule clysm-sys::%ht-scan-prim (a) (int-ty -1 536870911))
(def-ti-rule clysm-sys::%ht-fill-count (a) (int-ty 0 536870911))
(def-ti-rule (clysm-sys::%ht-keys-vector clysm-sys::%ht-vals-vector) (a) (mkty +k-svec+))
(def-ti-test clysm-sys::%kind-in (a)
  (let ((m (third a)))
    (when (and (ty-int-p m) (ty-lo m) (eql (ty-lo m) (ty-hi m)))
      (multiple-value-bind (in out) (type-code-mask-tys (ty-lo m))
        (list (list 0 in out))))))
(def-ti-test clysm-sys::%kind-is (a)
  (let ((m (second a)))
    (when (and (ty-int-p m) (ty-lo m) (eql (ty-lo m) (ty-hi m)))
      (list (list 0 (type-code-mask-tys (ty-lo m)) *ty-top*)))))
(def-ti-test clysm-sys::fixnump (a) (list (list 0 *ty-fixnum* *ty-top*)))

;;; ------------------------------------------------------------
;;; Abstract interpretation
;;; ------------------------------------------------------------

(defvar *node-types* (make-hash-table :test 'eq) "node -> type (union over all visits)")
(defvar *ti-lam* nil "the lambda being analyzed")
(defvar *ti-slots* nil "lvar -> index into the environment vector")
(defvar *ti-nslots* 0)
(defvar *env* nil "vector of types indexed by slot, or :BOTTOM when unreachable")
(defvar *ti-regions* nil "active regions collecting assigned types: vectors of types")
(defvar *ti-exits* nil "blk/tb -> exit record")
(defvar *ti-uwps* nil "active unwind-protect cleanups: (depth . assigned-lvars)")
(defvar *ti-depth* 0)
(defvar *ti-aliases* nil
  "(copy-slot . root-slot)...: variables bound by a LET to another variable of the
function, neither assigned while the binding lasts (LET-ALIASES): what a test
learns of either holds of the other (ENDP's compiler macro binds its
argument; the list variable of a DO is then a cons in the body).")
(defvar *ti-analyzed* (make-hash-table :test 'eq))
(defvar *ti-let-vars* nil)

(defstruct texit (env :bottom) (ty *ty-bottom*) depth (tags nil))

(defvar *version-lvar-tys* nil
  "In a loop's version with the guards of copies taken as true: an alist
(variable . type) of the variables typed for that version (VERSION-TYPED-VARS
in codegen.lisp), whose references have that type there.")

(defvar *version-fdual-vars* nil
  "In a loop's version with the guards taken as true: the unboxed double
variables (FDUAL-LOCAL) bound outside the loop that are doubles there; their
f64 local holds the value throughout the version (normalised on entry, every
store writes it and clears the eqref local).")

;;; What the compiler notes about a node (its type in *NODE-TYPES*; what
;;; COLD-BRANCH-P and ARM-RECURSES of codegen.lisp found) is in EQ hash tables
;;; keyed by the node, a cons: its hash is the object's identity, which costs
;;; a call to the host and an entry in the host's table of identities on
;;; Clysm (a third of the inference's time went there; a new entry is 0.3 to
;;; 2 microseconds as that table grows), and an address that the collector
;;; changes on SBCL.  A node that names a variable (a reference, an
;;; assignment, the LET that binds it first), or whose first part does
;;; (NODE-KEY-LVAR: (car x), (if (null x) ...); 71% of the lookups with the
;;; former), keeps its notes in the variable instead: a record (key count .
;;; vector) for each table, where KEY names the table (the table itself for
;;; the types; the tables of the copies of a function for given types,
;;; codegen.lisp, are dropped with the copy: DROP-LVAR-NODE-TYPES) and the
;;; vector holds the nodes, each followed by its note.  The first
;;; +LVAR-NODE-NOTES-MAX+ nodes of a variable are there, the others in the
;;; table as before, with the nodes that lead to no variable (constants,
;;; calls of constants).  Nodes are not changed in a way that changes the
;;; variable they lead to once something is noted about them (checked with
;;; every note kept in a table too, over a compilation of the runtime).
(defconstant +lvar-node-notes-max+ 24)

(declaim (inline lvar-node-record))
(defun node-key-lvar (node)
  "The variable that keeps what is noted about NODE, or NIL: the variable
that NODE names, or the one that its first part does (the first argument
of a call or of a primitive, the test of an IF, the first form of a PROGN,
the form of a THE), to three parts down: (car x), (if (null x) ...),
(+ (car x) 1)."
  (let ((depth 0))
    (declare (fixnum depth))
    (loop
      (unless (consp node) (return nil))
      (case (car node)
        ((:lref :lset) (let ((lv (second node))) (return (and (lvar-p lv) lv))))
        (:let (let* ((b (second node)) (lv (and (consp b) (consp (car b)) (car (car b)))))
                (return (and (lvar-p lv) lv))))
        ((:prim :call :lcall :the) (setq node (third node)))
        ((:if :progn) (setq node (second node)))
        (t (return nil)))
      (when (> (setq depth (+ depth 1)) 3) (return nil)))))

(defun node-note-index (node rec)
  "The index of NODE's value in the vector of the record REC, or -1."
  (let ((vec (cddr rec)) (n (* 2 (the fixnum (cadr rec)))))
    (declare (simple-vector vec) (fixnum n))
    (do ((i 0 (+ i 2))) ((>= i n) -1)
      (declare (fixnum i))
      (when (eq (svref vec i) node) (return (+ i 1))))))

(defun lvar-node-record (lv key)
  "The record (key count . vector) of LV for the table named by KEY, or
NIL: the vector holds COUNT nodes, each followed by what is noted about it
(a vector, not a list: its elements are together in memory)."
  (do ((r (lvar-ntys lv) (cdr r))) ((null r) nil)
    (when (eq (car (car r)) key) (return (car r)))))

(defun node-note (node key table)
  "What is noted about NODE in TABLE (named by KEY), or NIL."
  (let ((lv (node-key-lvar node)))
    (if lv
        (let ((rec (lvar-node-record lv key)))
          (and rec
               (let ((i (node-note-index node rec)))
                 (declare (fixnum i))
                 (cond ((>= i 0) (svref (cddr rec) i))
                       ((>= (the fixnum (cadr rec)) +lvar-node-notes-max+) (values (gethash node table)))
                       (t nil)))))
        (values (gethash node table)))))

(defun set-node-note (node key table value)
  (let ((lv (node-key-lvar node)))
    (if lv
        (let ((rec (lvar-node-record lv key)))
          (if rec
              (let ((i (node-note-index node rec)) (count (cadr rec)) (vec (cddr rec)))
                (declare (fixnum i count) (simple-vector vec))
                (cond ((>= i 0) (setf (svref vec i) value))
                      ((>= count +lvar-node-notes-max+) (setf (gethash node table) value))
                      (t (when (>= (* 2 count) (length vec))
                           (let ((new (make-array (min (* 2 +lvar-node-notes-max+) (* 2 (length vec)))
                                                  :initial-element nil)))
                             (replace new vec)
                             (setf vec new (cddr rec) new)))
                         (setf (svref vec (* 2 count)) node
                               (svref vec (+ (* 2 count) 1)) value
                               (cadr rec) (+ count 1))
                         value)))
              (let ((vec (make-array 6 :initial-element nil)))
                (setf (svref vec 0) node (svref vec 1) value)
                (push (list* key 1 vec) (lvar-ntys lv))
                value)))
        (setf (gethash node table) value))))

(defun node-type (node)
  "The type noted for NODE in *NODE-TYPES*, or NIL.  (That of a constant
is the type of its value, which is not noted.)"
  (if (and (consp node) (eq (car node) :const))
      (const-ty (second node))
      (node-note node *node-types* *node-types*)))

(defun set-node-type (node ty)
  (if (and (consp node) (eq (car node) :const))
      ty
      (set-node-note node *node-types* *node-types* ty)))

(defun clear-node-type (node)
  (let ((lv (node-key-lvar node)))
    (if lv
        (let ((rec (lvar-node-record lv *node-types*)))
          (when rec
            (let ((i (node-note-index node rec)))
              (declare (fixnum i))
              (cond ((>= i 0) (setf (svref (cddr rec) i) nil))
                    ((>= (the fixnum (cadr rec)) +lvar-node-notes-max+) (remhash node *node-types*))))))
        (remhash node *node-types*))))

(defun drop-lvar-node-types (lvars table)
  "Forget the node types that LVARS keep for TABLE, which is dropped."
  (dolist (lv lvars)
    (when (lvar-ntys lv)
      (setf (lvar-ntys lv) (delete table (lvar-ntys lv) :key #'car :test #'eq)))))

(defun node-ty (node)
  (when (and *version-lvar-tys* (consp node) (eq (car node) :lref) (assumed-guards-active-p))
    (let ((e (assoc (second node) *version-lvar-tys*)))
      (when e (return-from node-ty (cdr e)))))
  (let ((ty (or (node-type node) *ty-top*)))
    (if (and (consp node) (member (car node) '(:if :let :block :progn :the :prim))
             (assumed-guards-active-p))
        (assumed-node-ty node ty)
        ty)))

(defun assumed-tail-kinds ()
  ;; (with variables typed for the version, arithmetic on them and the
  ;; variables themselves have types of their own there)
  (if *version-lvar-tys* '(:if :let :block :progn :the :prim :lref) '(:if :let :block :progn :the)))

(defun assumed-node-ty (node ty)
  "In code compiled with guards of copies taken as true (a loop's version,
codegen.lisp): the type of the copy for an IF of such a guard, and for the
forms ending in one."
  (let ((refined (case (car node)
                   (:if (when (assumed-guard-p (second node)) (node-ty (third node))))
                   ((:let :block :the) (let ((tail (third node)))
                                         (when (and (consp tail) (member (car tail) (assumed-tail-kinds)))
                                           (node-ty tail))))
                   ;; (arithmetic on doubles that the copies gave: a double)
                   (:prim (when (and (not (ty-double-p ty)) (spec-op-node-p node)
                                     (member (prim-name (second node)) '(+ - * /))
                                     (every (lambda (a) (ty-double-p (node-ty a))) (cddr node)))
                            (mkty +k-double+)))
                   (:progn (let ((tail (car (last node))))
                             (when (and (consp tail) (member (car tail) (assumed-tail-kinds)))
                               (node-ty tail)))))))
    (if refined (ty-intersect ty refined) ty)))

(defun note-ty (node ty)
  (let ((old (node-type node)))
    (set-node-type node (if old (ty-union old ty) ty))))

(defun env-copy (env) (if (eq env :bottom) :bottom (copy-seq env)))
(defun env-join (a b)
  (cond ((eq a :bottom) (env-copy b))
        ((eq b :bottom) (env-copy a))
        (t (let ((r (make-array (length a))))
             (dotimes (i (length a) r) (setf (svref r i) (ty-union (svref a i) (svref b i))))))))
(defun env-njoin (a b)
  "ENV-JOIN of two environments that nothing else refers to: A is changed in place."
  (cond ((eq a :bottom) b)
        ((eq b :bottom) a)
        (t (dotimes (i (length a) a) (setf (svref a i) (ty-union (svref a i) (svref b i)))))))
(defun env-equal (a b)
  (cond ((eq a :bottom) (eq b :bottom))
        ((eq b :bottom) nil)
        (t (every #'ty-equal a b))))

(defparameter *widen-lo* (list 0 -1 +most-negative-fixnum+ (- (expt 2 31)) (- (expt 2 63))))
(defparameter *widen-hi* (list 0 +most-positive-fixnum+ (1- (expt 2 31)) (1- (expt 2 63)) (1- (expt 2 64))))

(defun widen-ty (old new)
  (let ((u (ty-union old new)))
    (if (and (ty-int-p u) (ty-int-p old))
        (mkty (ty-bits u)
              (let ((l (ty-lo u)))
                (if (or (null l) (and (ty-lo old) (>= l (ty-lo old)))) l
                    (find-if (lambda (x) (<= x l)) *widen-lo*)))
              (let ((h (ty-hi u)))
                (if (or (null h) (and (ty-hi old) (<= h (ty-hi old)))) h
                    (find-if (lambda (x) (>= x h)) *widen-hi*))))
        u)))

(defun env-widen (old new)
  (cond ((eq old :bottom) (env-copy new))
        ((eq new :bottom) (env-copy old))
        (t (let ((r (make-array (length old))))
             (dotimes (i (length old) r) (setf (svref r i) (widen-ty (svref old i) (svref new i))))))))

(defun ti-slot (lv) (gethash lv *ti-slots*))

(defun lvar-static-ty (lv)
  (if (or (lvar-special lv) (boxed-p lv)) *ty-top* (or (lvar-type lv) *ty-top*)))

(defvar *ti-lvar-log* nil
  "The variables whose type was noted, with their type before: (lvar . type), latest first.")

(defun note-lvar-ty (lv ty)
  (push (cons lv (lvar-type lv)) *ti-lvar-log*)
  (setf (lvar-type lv) (if (lvar-type lv) (ty-union (lvar-type lv) ty) ty)))

;;; A loop is analyzed several times, the last time with the types that hold;
;;; what the earlier passes recorded outside of the loop (the environments of
;;; exits to enclosing blocks and tags, the types assigned in enclosing
;;; regions, the types of variables) is undone before each pass.
(defun ti-save-outer-state (own)
  (list *ti-lvar-log*
        (let ((r nil))
          (maphash (lambda (target rec)
                     (declare (ignore target))
                     (unless (eq rec own)
                       (push (list rec (texit-env rec) (texit-ty rec) (copy-alist (texit-tags rec))) r)))
                   *ti-exits*)
          r)
        (mapcar (lambda (region) (cons region (copy-seq region))) *ti-regions*)))

(defun ti-restore-outer-state (saved)
  (destructuring-bind (log exits regions) saved
    (loop until (eq *ti-lvar-log* log)
          do (let ((e (pop *ti-lvar-log*))) (setf (lvar-type (car e)) (cdr e))))
    (loop for (rec env ty tags) in exits
          do (setf (texit-env rec) env (texit-ty rec) ty (texit-tags rec) (copy-alist tags)))
    (loop for (region . copy) in regions do (replace region copy))))

(defun decl-ty (lv ty)
  "TY restricted to the type declared for LV (but not to nothing: a value not
of the declared type, as the NIL a variable is bound to before its first
value, keeps its type, so that the code after is not taken to be unreachable)."
  (if (lvar-decl lv)
      (let ((d (ty-intersect ty (declared-ty (lvar-decl lv)))))
        (if (and (ty-bottom-p d) (not (ty-bottom-p ty))) ty d))
      ty))

(defun ti-bind (lv value-ty)
  (let ((ty (decl-ty lv value-ty)))
   (unless (lvar-special lv)
    (note-lvar-ty lv ty)
    (let ((k (ti-slot lv)))
      (when (and k (not (eq *env* :bottom)))
        (setf (svref *env* k) ty))))))

(defun ti-assign (lv value-ty)
  (let ((ty (decl-ty lv value-ty)))
  (note-lvar-ty lv ty)
  (let ((k (ti-slot lv)))
    (when k
      (dolist (r *ti-regions*) (setf (svref r k) (ty-union (svref r k) ty)))
      (unless (eq *env* :bottom) (setf (svref *env* k) ty))))))

(defun new-region () (make-array *ti-nslots* :initial-element *ty-bottom*))
(defun region-env (entry region)
  "ENTRY with every variable widened by the values assigned in REGION."
  (if (eq entry :bottom) :bottom
      (let ((r (make-array (length entry))))
        (dotimes (i (length entry) r) (setf (svref r i) (ty-union (svref entry i) (svref region i)))))))

;;; slots: the variables bound by the lambda itself (not inside nested lambdas)
(defun ti-collect (node)
  (labels ((add (lv)
             (when (and (not (lvar-special lv)) (not (boxed-p lv)) (not (ti-slot lv)))
               (setf (gethash lv *ti-slots*) *ti-nslots*)
               (incf *ti-nslots*)))
           (walk (n)
             (when (consp n)
               (case (car n)
                 (:let (dolist (b (second n)) (add (car b)) (push (car b) *ti-let-vars*) (walk (cdr b)))
                  (walk (third n)))
                 ;; (the variables of MULTIPLE-VALUE-BIND get a representation like those of LET)
                 (:mvbind (dolist (lv (second n)) (add lv) (push lv *ti-let-vars*))
                  (walk (third n)) (walk (fourth n)))
                 (t (map-subnodes #'walk n))))))
    (walk node)))

(defun map-subnodes (fn node)
  "Call FN on the subnodes of NODE evaluated in the same function."
  (case (car node)
    ((:const :lref :sref :fref :symtab :lambda :go) nil)
    ((:lset :sset) (funcall fn (third node)))
    ((:if :progn :values) (mapc fn (cdr node)))
    (:let (dolist (b (second node)) (funcall fn (cdr b))) (funcall fn (third node)))
    (:mvbind (funcall fn (third node)) (funcall fn (fourth node)))
    ((:call :lcall :prim) (mapc fn (cddr node)))
    ((:funcall :mvcall :apply) (mapc fn (cdr node)))
    ((:flet :labels) (funcall fn (third node)))
    (:block (funcall fn (third node)))
    (:return-from (funcall fn (third node)))
    (:tagbody (dolist (s (third node)) (mapc fn (cdr s))))
    ((:catch :throw :unwind-protect :mvprog1) (funcall fn (second node)) (funcall fn (third node)))
    (:the (funcall fn (third node)))
    (:ltv (funcall fn (second node)))
    (:progv (mapc fn (cdr node)))
    ((:wasm :wasm-test) (mapc fn (if (eq (car node) :wasm) (third node) (second node))))
    (:defun (funcall fn (third node)))
    (t nil)))

(defun assigned-lvars (node)
  (let ((r nil))
    (labels ((walk (n)
               (when (consp n)
                 (when (eq (car n) :lset) (pushnew (second n) r))
                 (map-subnodes #'walk n))))
      (walk node))
    r))

(defun infer-lam (lam &optional param-types)
  "Analyze LAM's body (once).  PARAM-TYPES: the types of the required parameters."
  (unless (gethash lam *ti-analyzed*)
    (setf (gethash lam *ti-analyzed*) t)
    (let ((*ti-lam* lam) (*ti-slots* (make-hash-table :test 'eq)) (*ti-nslots* 0) (*ti-let-vars* nil)
          (*ti-lvar-log* nil) (*ti-aliases* nil)
          (*ti-regions* nil) (*ti-exits* (make-hash-table :test 'eq)) (*ti-uwps* nil) (*ti-depth* 0))
      (let ((params (append (lam-req lam)
                            (loop for (lv nil sv) in (lam-opt lam) collect lv when sv collect sv)
                            (when (lam-rest lam) (list (lam-rest lam)))
                            (loop for (nil lv nil sv) in (lam-keys lam) collect lv when sv collect sv))))
        (dolist (lv params)
          (when (and (not (lvar-special lv)) (not (boxed-p lv)))
            (setf (gethash lv *ti-slots*) *ti-nslots*) (incf *ti-nslots*)))
        (ti-collect (lam-body lam))
        (let ((*env* (make-array *ti-nslots* :initial-element *ty-top*)))
          (loop for lv in params for i from 0
                do (let ((ty (decl-ty lv (if (< i (length param-types)) (nth i param-types) *ty-top*))))
                     (note-lvar-ty lv ty)
                     (let ((k (ti-slot lv))) (when k (setf (svref *env* k) ty)))))
          (ti (lam-body lam)))
        (dolist (lv (lam-req lam)) (setf (lvar-rep lv) (choose-rep lv)))
        (dolist (lv *ti-let-vars*) (setf (lvar-rep lv) (choose-rep lv)))))))

;;; A variable that only holds simple vectors of one storage kind lives in a
;;; local of that reference type: the representation (:REF kind), one object
;;; per kind so that representations compare with EQ.
(defparameter *ref-reps* (loop for k in *storage-kinds* collect (cons (first k) (list :ref (first k)))))
(defun ref-rep (kind) (cdr (assoc kind *ref-reps*)))
;;; A variable that only holds two-dimensional simple arrays over one storage
;;; kind lives in a local for the header, with its storage, dimensions and
;;; offset in further locals (the header of a simple array does not change):
;;; the representation (:MD2 kind).
(defparameter *md2-reps* (loop for k in *storage-kinds* collect (cons (first k) (list :md2 (first k)))))
(defun md2-rep (kind) (cdr (assoc kind *md2-reps*)))

(defun choose-rep (lv)
  (let ((ty (lvar-type lv)))
    (cond ((or (null ty) (ty-bottom-p ty) (lvar-special lv) (boxed-p lv)) nil)
          ((ty-vec-kind ty) (ref-rep (ty-vec-kind ty)))
          ((ty-md2-kind ty) (md2-rep (ty-md2-kind ty)))
          ((ty-double-p ty) :f64)
          ((ty-single-p ty) :f32)
          ;; a complex number of floats: its two parts in two locals
          ((ty-cdouble-p ty) :c64)
          ((ty-csingle-p ty) :c32)
          ((ty-int32-p ty) :i32)
          ((ty-int64-p ty) :i64)
          ((ty-in-range-p ty 0 #xffffffffffffffff) :u64)
          (t nil))))

(defun ti (node)
  (if (eq *env* :bottom)
      *ty-bottom*
      (let ((ty (ti-1 node)))
        (note-ty node ty)
        ty)))

(defun ti-args (nodes) (mapcar #'ti nodes))

(defun ti-1 (node)
  (case (car node)
    (:const (const-ty (second node)))
    (:lref (let ((lv (second node)))
             (let ((k (ti-slot lv)))
               (if k (svref *env* k) (lvar-static-ty lv)))))
    (:lset (let ((ty (ti (third node)))) (ti-assign (second node) ty) ty))
    (:sref *ty-top*)
    (:sset (ti (third node)))
    (:if (multiple-value-bind (et ef) (ti-cond (second node))
           (setf *env* et)
           (let* ((ta (ti (third node))) (ea *env*))
             (setf *env* ef)
             (let ((tb (ti (fourth node))))
               (setf *env* (env-njoin ea *env*))
               (ty-union ta tb)))))
    (:progn (let ((ty (mkty +k-null+))) (dolist (n (cdr node) ty) (setf ty (ti n)))))
    (:let (let ((tys (loop for b in (second node) collect (ti (cdr b)))))
            (loop for b in (second node) for ty in tys do (ti-bind (car b) ty))
            (let ((*ti-aliases* (if (eq *env* :bottom) *ti-aliases* (let-aliases node))))
              (ti (third node)))))
    (:mvbind (destructuring-bind (lvars vnode body) (cdr node)
               (let ((ty (ti vnode)) (mvs (mv-types vnode)))
                 (loop for lv in lvars for i from 0
                       do (ti-bind lv (cond ((and mvs (< i (length mvs))) (nth i mvs))
                                            (mvs (mkty +k-null+))
                                            ((= i 0) (ty-union ty (mkty +k-null+)))
                                            (t *ty-top*))))
                 (ti body))))
    (:lambda (mkty +k-func+))
    (:fref (mkty +k-func+))
    (:call (let ((tys (ti-args (cddr node))) (sym (second node)))
             (cond ((gethash sym *ti-noreturn*) (setf *env* :bottom) *ty-bottom*)
                   ((eq sym 'make-array) (make-array-ty (cddr node)))
                   ;; the square of a double is not MINUSP (so its square root is a double)
                   ((and (eq sym '*) (= (length tys) 2) (ty-double-p (first tys))
                         (eq (car (third node)) :lref) (equal (third node) (fourth node)))
                    (mkty +k-dpos+))
                   ((gethash sym *ti-rules*)
                    (if (some #'ty-bottom-p tys) *ty-bottom* (funcall (gethash sym *ti-rules*) tys)))
                   (t (let ((lam (known-global-lam sym)))
                        (cond (lam (or (raw-call-return-ty lam tys) (lam-return-ty lam)))
                              ;; in the image: the constructor of a structure defined
                              ;; before (registered by DEFSTRUCT, lib/live-image.lisp)
                              ((and *live-mode* (gethash sym *struct-constructors*)
                                    (not (gethash sym *notinline*)))
                               (mkty +k-other+ nil nil (gethash sym *struct-constructors*)))
                              (t *ty-top*)))))))
    (:prim (let ((tys (ti-args (cddr node))) (name (prim-name (second node))))
             ;; after a structure slot access, the object is of that structure class
             (when (member name '(clysm-sys::%struct-ref clysm-sys::%struct-set
                                  clysm-sys::%struct-iref clysm-sys::%struct-iset
                                  clysm-sys::%struct-tref clysm-sys::%struct-tset))
               (let ((x (third node)) (cls (struct-class-node-name (fourth node))))
                 (when (and cls (eq (car x) :lref) (ti-slot (second x)) (not (eq *env* :bottom)))
                   (setf *env* (nrefine-env *env* (ti-slot (second x)) (mkty +k-other+ nil nil cls))))))
             (let ((asserts (gethash name *ti-asserts*)))
               (when asserts
                 (loop for (i . ty) in asserts
                       do (let ((x (nth i (cddr node))))
                            (when (and x (eq (car x) :lref) (ti-slot (second x)) (not (eq *env* :bottom)))
                              (setf *env* (nrefine-env *env* (ti-slot (second x)) ty)))))))
             (cond ((eq (prim-kind (second node)) :test) *ty-bool*)
                   ((gethash name *ti-noreturn*) (setf *env* :bottom) *ty-bottom*)
                   ;; the square of a double is not MINUSP (so its square root is a double)
                   ((and (eq name '*) (= (length tys) 2) (ty-double-p (first tys))
                         (eq (car (third node)) :lref) (equal (third node) (fourth node)))
                    (mkty +k-dpos+))
                   ;; a slot of a structure declared DOUBLE-FLOAT (src/typed.lisp)
                   ((and (eq name 'clysm-sys::%struct-tref) (= (length (cddr node)) 4)
                         (eq (car (fifth node)) :const) (integerp (second (fifth node)))
                         (eq (car (sixth node)) :const) (consp (second (sixth node)))
                         (eq (nth (second (fifth node)) (second (sixth node))) :d))
                    (mkty +k-double+))
                   ;; a slot declared of a structure type
                   ((struct-slot-node-ty node))
                   ((and (member name '(clysm-sys::%make-instance clysm-sys::%make-struct clysm-sys::%make-tstruct))
                         (struct-class-node-name (third node)))
                    (mkty +k-other+ nil nil (struct-class-node-name (third node))))
                   ((gethash name *ti-rules*)
                    (if (some #'ty-bottom-p tys) *ty-bottom* (funcall (gethash name *ti-rules*) tys)))
                   (t *ty-top*))))
    ((:funcall :mvcall :apply) (ti-args (cdr node)) *ty-top*)
    (:lcall (ti-args (cddr node)) *ty-top*)
    ((:flet :labels) (dolist (f (second node)) (note-lvar-ty (fun-lvar f) (mkty +k-func+)))
     (ti (third node)))
    (:block (ti-block node))
    (:return-from (destructuring-bind (blk value) (cdr node)
                    (let ((ty (ti value)))
                      (when (eq (blk-lam blk) *ti-lam*) (ti-exit blk ty nil))
                      (setf *env* :bottom)
                      *ty-bottom*)))
    (:tagbody (ti-tagbody node))
    (:go (destructuring-bind (tb idx) (cdr node)
           (when (eq (tb-lam tb) *ti-lam*) (ti-exit tb nil idx))
           (setf *env* :bottom)
           *ty-bottom*))
    (:catch (ti (second node))
     (let* ((entry (env-copy *env*)) (region (new-region))
            (*ti-depth* (1+ *ti-depth*)))
       (let ((*ti-regions* (cons region *ti-regions*))) (ti (third node)))
       (setf *env* (env-join *env* (region-env entry region)))
       *ty-top*))
    (:throw (ti (second node)) (ti (third node)) (setf *env* :bottom) *ty-bottom*)
    (:unwind-protect
     (let* ((entry (env-copy *env*)) (region (new-region))
            (ty (let ((*ti-regions* (cons region *ti-regions*))
                      (*ti-depth* (1+ *ti-depth*))
                      (*ti-uwps* (cons (cons (1+ *ti-depth*) (assigned-lvars (third node))) *ti-uwps*)))
                  (ti (second node)))))
       (let ((normal-bottom (eq *env* :bottom)))
         (setf *env* (env-join *env* (region-env entry region)))
         (ti (third node))
         (when normal-bottom (setf *env* :bottom))
         ty)))
    (:mvprog1 (let ((ty (ti (second node)))) (ti (third node)) ty))
    (:the (ty-intersect (ti (third node)) (declared-ty (second node))))
    (:ltv (ti (second node)))
    (:progv (ti (second node)) (ti (third node)) (ti (fourth node)))
    (:wasm (ti-args (third node))
     (ecase (second node)
       (:eqref *ty-top*)
       ((nil) (mkty +k-null+))
       (:i32 (mkty (logior +k-int+ +k-char+) +most-negative-fixnum+ +most-positive-fixnum+))
       (:bool *ty-bool*)))
    (:wasm-test (ti-args (second node)) *ty-bool*)
    (:symtab (mkty +k-cons+))
    (:defun (ti (third node)) (mkty +k-sym+))
    (:values (let ((tys (ti-args (cdr node)))) (if tys (first tys) (mkty +k-null+))))
    (t *ty-top*)))

(defun make-array-ty (args)
  "The type of (MAKE-ARRAY . ARGS): a simple array of a known storage kind
when there are no other options than the element type and the initial element
or contents; a vector or a two-dimensional array when the dimensions tell."
  (let* ((dims (first args)) (keys (rest args))
         (rank (cond ((ty-only-p (node-ty dims) +k-int+) 1)
                     ((and (eq (car dims) :const) (listp (second dims))) (length (second dims)))
                     ((and (member (car dims) '(:call :prim)) (eq (node-op-name dims) 'list))
                      (length (cddr dims)))
                     ;; (LIST a b ...) as the compiler converts it
                     ((and (eq (car dims) :wasm) (equal (car (fourth dims)) '(:nil))
                           (= (length (cdr (fourth dims))) (length (third dims)))
                           (every (lambda (i) (equal i '(:struct.new :cons))) (cdr (fourth dims))))
                      (length (third dims))))))
    (if (and (evenp (length keys))
             (loop for (k v) on keys by #'cddr
                   always (and (eq (car k) :const)
                               (or (member (second k) '(:initial-element :initial-contents))
                                   (and (eq (second k) :element-type) (eq (car v) :const))))))
        (let* ((et (loop for (k v) on keys by #'cddr
                         when (eq (second k) :element-type) return (list (second v))))
               (kind (if et (storage-kind-of-element-type (car et)) :vector)))
          (cond ((null kind) (mkty (logior +k-svec+ +k-string+ +k-other+)))
                ((null rank) (anyrank-ty kind))
                ((= rank 1) (vec-ty kind))
                ((= rank 2) (md2-ty kind))
                (t (mkty +k-other+))))
        (mkty (logior +k-svec+ +k-string+ +k-other+)))))

(defvar *ti-in-progress* nil "the lambdas being analyzed")
(defvar *ti-shared* nil
  "While a copy of a function is analyzed with types of its parameters (in
tables of its own): the tables of the compilation, (node-types . analyzed),
in which the return types of the functions it calls are found and kept.
They do not depend on the types of the copy's parameters: each function is
analyzed once, not again for every copy of a function that calls it.")

(defun lam-return-ty (lam)
  "The type of the values LAM returns (its body analyzed first if needed)."
  (cond ((or (eq lam *ti-lam*) (member lam *ti-in-progress*)) *ty-top*)
        (*ti-shared*
         (let ((*node-types* (car *ti-shared*)) (*ti-analyzed* (cdr *ti-shared*)) (*ti-shared* nil))
           (lam-return-ty lam)))
        (t (unless (gethash lam *ti-analyzed*)
             (let ((*ti-in-progress* (cons *ti-lam* *ti-in-progress*)))
               (inline-calls lam)
               (infer-lam lam)))
           (or (node-type (lam-body lam)) *ty-top*))))

(defun mv-types (node)
  "Types of the values of NODE when known (a list), else NIL."
  (case (car node)
    (:values (mapcar #'node-ty (cdr node)))
    ((:call :prim)
     (let ((name (if (eq (car node) :call) (second node) (prim-name (second node)))))
       (when (numeric-mv-types name node) (return-from mv-types (numeric-mv-types name node)))
       (when (member name '(floor truncate ceiling round))
         (let ((tys (mapcar #'node-ty (cddr node))))
           (when (and (every (lambda (x) (ty-only-p x +k-int+)) tys) (<= 1 (length tys) 2))
             (list (node-ty node)
                   (if (= (length tys) 1) (int-ty 0 0)
                       (let ((d (second tys)))
                         (if (and (ty-lo d) (ty-hi d))
                             (let ((m (max (abs (ty-lo d)) (abs (ty-hi d)))))
                               (if (and (eq name 'floor) (> (ty-lo d) 0)) (int-ty 0 (1- m)) (int-ty (- m) m)))
                             (int-ty nil nil))))))))))
    (t nil)))

(defun ti-exit (target ty idx)
  "Record the current environment as flowing to TARGET (a blk, or a tb with tag IDX)."
  (let ((rec (gethash target *ti-exits*)))
    (when rec
      ;; (the environment itself where it is only joined, which makes a new
      ;; one: a copy at every exit was 70 MB of a compilation of the runtime)
      (let ((env *env*) (own nil))
        ;; unwind-protect cleanups between here and the target may assign variables
        (dolist (u *ti-uwps*)
          (when (> (car u) (texit-depth rec))
            (unless (eq env :bottom)
              (dolist (lv (cdr u))
                (let ((k (ti-slot lv)))
                  (when k
                    (unless own (setq env (env-copy env) own t))
                    (setf (svref env k) *ty-top*)))))))
        (if idx
            (let ((cell (assoc idx (texit-tags rec))))
              (if cell
                  (setf (cdr cell) (env-join (cdr cell) env))
                  (push (cons idx (if own env (env-copy env))) (texit-tags rec))))
            (setf (texit-env rec) (env-join (texit-env rec) env)
                  (texit-ty rec) (ty-union (texit-ty rec) ty)))))))

(defun ti-block (node)
  (destructuring-bind (blk body) (cdr node)
    (let* ((rec (make-texit :depth *ti-depth*))
           (entry (env-copy *env*))
           (region (and (blk-nonlocal blk) (new-region))))
      (setf (gethash blk *ti-exits*) rec)
      (let ((ty (let ((*ti-regions* (if region (cons region *ti-regions*) *ti-regions*)))
                  (ti body))))
        (setf *env* (env-join *env* (texit-env rec)))
        (setf ty (ty-union ty (texit-ty rec)))
        (when region
          (setf *env* (env-join *env* (region-env entry region)) ty *ty-top*))
        ty))))

(defun ti-tagbody (node)
  (destructuring-bind (tb segments) (cdr node)
    (let* ((rec (make-texit :depth *ti-depth*))
           (entry (env-copy *env*))
           (region (and (tb-nonlocal tb) (new-region)))
           (heads (make-array (length segments) :initial-element :bottom))
           (saved (ti-save-outer-state rec)))
      (setf (gethash tb *ti-exits*) rec)
      (let ((*ti-regions* (if region (cons region *ti-regions*) *ti-regions*)))
        (loop for iter from 0
              do (let ((changed nil))
                   (ti-restore-outer-state saved)
                   (setf *env* (env-copy entry))
                   (loop for (idx . forms) in segments for k from 0
                         do (when (> k 0)
                              (let* ((in (env-join *env* (or (cdr (assoc idx (texit-tags rec))) :bottom)))
                                     (in (if region (env-join in (region-env entry region)) in))
                                     (new (if (> iter 1) (env-widen (svref heads k) in) (env-join (svref heads k) in))))
                                (unless (env-equal new (svref heads k))
                                  (setf changed t (svref heads k) new))
                                (setf *env* (env-copy new))))
                            (dolist (f forms) (ti f)))
                   (when (not changed)
                     (when (> iter 1) (ti-tagbody-narrow node rec entry region heads saved))
                     (return))
                   (when (> iter 30)
                     ;; no fixed point: forget what is known about every variable in the loop
                     (dotimes (k (length heads))
                       (unless (eq (svref heads k) :bottom)
                         (setf (svref heads k) (make-array *ti-nslots* :initial-element *ty-top*))))
                     (ti-restore-outer-state saved)
                     (setf *env* (env-copy entry))
                     (loop for (nil . forms) in segments for k from 0
                           do (when (> k 0)
                                (setf *env* (make-array *ti-nslots* :initial-element *ty-top*)))
                              (dolist (f forms) (ti f)))
                     (return)))))
      (mkty +k-null+))))

(defun clear-node-types (node)
  (when (consp node)
    (clear-node-type node)
    (map-subnodes #'clear-node-types node)))

(defun ti-tagbody-narrow (node rec entry region heads saved)
  "HEADS is a fixed point reached by widening.  Recompute the loop heads once
from it (still a fixed point, and narrower), then analyze the body again
with them, replacing the node types of the widened iterations."
  (let* ((segments (third node)) (n (length segments))
         (new (make-array n :initial-element :bottom)))
    (ti-restore-outer-state saved)
    (setf (texit-tags rec) nil)
    (setf *env* (env-copy entry))
    (loop for (nil . forms) in segments for k from 0
          do (when (> k 0)
               (setf (svref new k) (env-copy *env*))
               (setf *env* (env-copy (svref heads k))))
             (dolist (f forms) (ti f)))
    (loop for (idx) in segments for k from 0
          when (> k 0)
            do (let ((in (env-join (svref new k) (or (cdr (assoc idx (texit-tags rec))) :bottom))))
                 (setf (svref new k) (if region (env-join in (region-env entry region)) in))))
    (dolist (s segments) (mapc #'clear-node-types (cdr s)))
    (ti-restore-outer-state saved)
    (setf (texit-tags rec) nil)
    (setf *env* (env-copy entry))
    (loop for (nil . forms) in segments for k from 0
          do (when (> k 0) (setf *env* (env-copy (svref new k))))
             (dolist (f forms) (ti f)))))

(defun let-aliases (node)
  "*TI-ALIASES* for the body of the LET NODE."
  (let ((new nil) (assigned :unknown))
    (dolist (bd (second node))
      (let ((v (car bd)) (init (cdr bd)))
        (when (and (eq (car init) :lref) (not (lvar-mutated v)) (ti-slot v) (ti-slot (second init))
                   (not (eq v (second init))))
          ;; Most copies are of immutable variables: no walk is needed.
          ;; Otherwise include later initializers, which may change the source.
          (when (and (lvar-mutated (second init)) (eq assigned :unknown))
            (setf assigned (assigned-lvars node)))
          (unless (and (lvar-mutated (second init)) (member (second init) assigned))
            (let* ((source (ti-slot (second init)))
                   (root (or (cdr (assoc source *ti-aliases*)) source)))
              (push (cons (ti-slot v) root) new))))))
    (if new (append new *ti-aliases*) *ti-aliases*)))

(defun ti-cond (node)
  "TI-COND-1, with each outcome shared by unchanged LET copies."
  (multiple-value-bind (et ef) (ti-cond-1 node)
    ;; All edges name the root directly: intersect into it, then copy its
    ;; type back. No hash lookups, reversed lists, or copies of equal types
    ;; at every test (a large cost in the compiler running in the image).
    (when *ti-aliases*
      (dolist (e (if (eq et ef) (list et) (list et ef)))
        (unless (eq e :bottom)
          (dolist (al *ti-aliases*)
            (let ((a (svref e (cdr al))) (b (svref e (car al))))
              (unless (eq a b)
                (let ((new (if (ty-equal a b) a (ty-intersect a b))))
                  (unless (ty-bottom-p new) (setf (svref e (cdr al)) new))))))
          (dolist (al *ti-aliases*)
            (setf (svref e (car al)) (svref e (cdr al)))))))
    (values et ef)))

(defun ti-cond-1 (node)
  "Analyze NODE as a test; returns the environments when it is true and false.
They are the caller's own (it stores into them), and the environment on entry
is one of them where it can be (not a copy of it: the copies of the
environments were 600 MB of a compilation of the runtime, three to five for
each IF): the callers set *ENV* next."
  (if (eq *env* :bottom)
      (values :bottom :bottom)
      (case (car node)
        (:const (if (second node) (values *env* :bottom) (values :bottom *env*)))
        (:if (destructuring-bind (c a b) (cdr node)
               (multiple-value-bind (ct cf) (ti-cond c)
                 (setf *env* ct)
                 (multiple-value-bind (at af) (ti-cond a)
                   (setf *env* cf)
                   (multiple-value-bind (bt bf) (ti-cond b)
                     (setf *env* :bottom)
                     (values (env-njoin at bt) (env-njoin af bf)))))))
        (:progn (if (cdr node)
                    (progn (dolist (n (butlast (cdr node))) (ti n))
                           (ti-cond (car (last node))))
                    (values :bottom *env*)))
        (:let
         ;; (or a b) is (let ((g a)) (if g g b))
         (let ((b (second node)) (body (third node)))
           (if (and (= (length b) 1) (eq (car body) :if)
                    (equal (second body) `(:lref ,(car (first b))))
                    (equal (third body) `(:lref ,(car (first b)))))
               (progn
                 (ti-bind (car (first b)) *ty-top*)
                 (multiple-value-bind (at af) (ti-cond (cdr (first b)))
                   (setf *env* af)
                   (multiple-value-bind (bt bf) (ti-cond (fourth body))
                     (setf *env* :bottom)
                     (note-ty (third body) *ty-top*) (note-ty (second body) *ty-top*)
                     (values (env-njoin at bt) bf))))
               ;; any other LET: its body is the test
               (let ((tys (loop for bd in b collect (ti (cdr bd)))))
                 (loop for bd in b for ty in tys do (ti-bind (car bd) ty))
                 (if (eq *env* :bottom)
                     (values :bottom :bottom)
                     (let ((*ti-aliases* (let-aliases node)))
                       (ti-cond body)))))))
        (:lref (let ((ty (ti node)) (k (ti-slot (second node))))
                 (declare (ignore ty))
                 (if k
                     (let ((ef (refine-env *env* k (mkty +k-null+))))
                       (values (nrefine-env *env* k (ty-remove *ty-top* +k-null+)) ef))
                     (values *env* (env-copy *env*)))))
        ((:prim :call)
         (let* ((name (if (eq (car node) :prim) (prim-name (second node)) (second node)))
                (rule (and (symbolp name) (gethash name *ti-test-rules*)))
                (args (cddr node)))
           (if (null rule)
               (progn (ti node)
                      ;; a test the types of its arguments decide (%SIMPLE-ARRAY-P
                      ;; of a declared vector in ELT's expansion): the other
                      ;; branch is not reached, and is not in the type of the IF
                      (case (and (not (eq *env* :bottom)) (known-test-result name args))
                        (:true (values *env* :bottom))
                        (:false (values :bottom *env*))
                        (t (values *env* (env-copy *env*)))))
               (let ((tys (ti-args args)))
                 (note-ty node *ty-bool*)
                 (if (eq *env* :bottom)
                     (values :bottom :bottom)
                     (let ((ef (env-copy *env*)) (et *env*))
                       (when (and (member name '(eq eql)) (= (length args) 2))
                         ;; (eq x 'const)
                         (loop for i from 0 for a in args for other in (reverse args)
                               do (when (and (eq (car a) :lref) (ti-slot (second a)) (eq (car other) :const))
                                    (setf et (nrefine-env et (ti-slot (second a)) (const-ty (second other))))
                                    (when (null (second other))
                                      (setf ef (nrefine-env ef (ti-slot (second a)) (ty-remove *ty-top* +k-null+)))))))
                       (when (and (eq name 'clysm-sys::%structure-typep) (eq (car (first args)) :lref)
                                  (ti-slot (second (first args))) (struct-class-node-name (second args)))
                         (setf et (nrefine-env et (ti-slot (second (first args)))
                                               (mkty +k-other+ nil nil (struct-class-node-name (second args))))))
                       (dolist (r (funcall rule tys))
                         (let ((a (nth (first r) args)))
                           (when (and a (eq (car a) :lref) (ti-slot (second a)))
                             (let ((k (ti-slot (second a))))
                               (setf et (nrefine-env et k (second r))
                                     ef (nrefine-env ef k (third r)))))))
                       (values et ef)))))))
        (t (ti node) (values *env* (env-copy *env*))))))

(defun struct-slot-type-spec (node)
  "For a read of a slot (%STRUCT-REF, %STRUCT-IREF, %STRUCT-TREF of a constant
index) of a structure class known at compile time: the slot's declared type,
else NIL; second value, the slot's entry (runtime/struct.lisp)."
  (when (member (prim-name (second node)) '(clysm-sys::%struct-ref clysm-sys::%struct-iref clysm-sys::%struct-tref))
    (let* ((args (cddr node)) (cls (struct-class-node-name (second args))) (i (third args)))
      (when (and cls i (eq (car i) :const) (integerp (second i)))
        (let* ((desc (get cls 'clysm-sys::%struct-description))
               (slot (and (consp desc) (null (car desc)) (listp (second desc))
                          (find (second i) (second desc) :key (lambda (s) (and (consp s) (nth 4 s)))))))
          (and (consp slot) (values (third slot) slot)))))))

(defun struct-slot-array-kind (node)
  "For a read of a slot declared a simple array of one kind of storage (a
SIMPLE-VECTOR, a SIMPLE-STRING, a (SIMPLE-ARRAY (SIGNED-BYTE 32) (*))): the
storage kind and the slot's type, else NIL."
  (let ((type (struct-slot-type-spec node)))
    (when (and type (not (and (symbolp type) (struct-class-type-p type))))
      (let* ((ty (ignore-errors (declared-ty type)))
             (kind (and ty (ty-vec-kind ty))))
        (when kind (values kind type ty))))))

(defun struct-slot-node-ty (node)
  "For a read of a slot declared of the type of a structure class, which the
constructors and the SETF of the accessors check where they write it (the
slot's entry says so: runtime/struct.lisp, %SLOT-WITH-CHECK): that type,
trusted; declared a simple array of one kind of storage: that type, which
the read checks (STRUCT-SLOT-CHECK-CODE: a value of another type signals a
TYPE-ERROR there, it does not trap where it is used), else NIL."
  (multiple-value-bind (type slot) (struct-slot-type-spec node)
    (cond ((null type) nil)
          ((let ((checked (nth 5 slot)))
             (and checked (symbolp checked) (not (member checked '(:array :integer))) (struct-class-type-p checked)))
           (mkty +k-other+ nil nil (nth 5 slot)))
          ;; Use checked integer bounds for fixnums and for fields whose
          ;; physical representation already supplies an unboxed i64.
          ((and (eq (nth 5 slot) :integer) (consp (nth 6 slot)))
           (let ((ty (ignore-errors (declared-ty (nth 6 slot)))))
             (and ty (or (ty-fixnum-p ty)
                         (and (eq (prim-name (second node)) 'clysm-sys::%struct-tref)
                              (eq (car (sixth node)) :const)
                              (case (nth (nth 4 slot) (second (sixth node)))
                                (:i (ty-int64-p ty))
                                (:u (ty-in-range-p ty 0 #xffffffffffffffff)))))
                  ty)))
          ((and (symbolp type) (struct-class-type-p type)) nil)
          (t (multiple-value-bind (kind spec ty) (struct-slot-array-kind node)
               (declare (ignore spec))
               (and kind ty))))))

(defun struct-class-node-name (node)
  "NODE is (LOAD-TIME-VALUE (FIND-CLASS 'NAME)): NAME."
  (and (eq (car node) :ltv)
       (let ((f (second node)))
         (and (eq (car f) :call) (eq (second f) 'find-class) (= (length f) 3)
              (eq (car (third f)) :const) (symbolp (second (third f)))
              (second (third f))))))

(defun nrefine-env (env k ty)
  "REFINE-ENV of an environment that is the caller's own: changed in place."
  (if (eq env :bottom) :bottom
      (let ((new (ty-intersect (svref env k) ty)))
        (if (ty-bottom-p new)
            :bottom
            (progn (setf (svref env k) new) env)))))

(defun refine-env (env k ty)
  (if (eq env :bottom) :bottom
      (let ((new (ty-intersect (svref env k) ty)))
        (if (ty-bottom-p new)
            :bottom
            (let ((e (copy-seq env))) (setf (svref e k) new) e)))))
