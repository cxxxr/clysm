;;;; native/wasm-c.lisp — a WebAssembly module (native/wasm-read.lisp) to C
;;;;
;;;; The native back end: Clysm compiles a program to a Wasm module as for
;;;; every other target, and this translates the module to C, which the C
;;;; compiler compiles with the runtime of native/rt/ (the allocator and
;;;; collector, non-local exits, the host's functions).  See docs/NATIVE.md.
;;;;
;;;; Values: i32 -> u32, i64 -> u64, f32, f64, v128 -> a vector of two u64,
;;;; and every reference -> R (an uintptr_t): NULL is 0, an i31 is
;;;; (value << 2) | 2, a signed 63-bit immediate has its low bit set,
;;;; a function reference is the address of its C function, and other
;;;; references point into the
;;;; heap, whose first word is its type id (TID).  A struct's fields follow
;;;; the header in order, each at its natural alignment (a subtype's fields
;;;; begin with its supertype's, so they are at the same offsets); an
;;;; array's length is the second half of the header word and its elements
;;;; follow.  Type ids number the struct types first, then the array types,
;;;; each subtype tree in preorder, so that a ref.test of a type is one
;;;; range check of the TID.
;;;;
;;;; The operand stack is C variables, one per depth and kind (s3r, s3i...),
;;;; as in wabt's wasm2c; blocks are C blocks and labels, branches gotos.
;;;; try_table is a setjmp (RT_SETJMP) on a handler that rt_throw longjmps to.
;;;; return_call is a call with __attribute__((musttail)), but in a
;;;; function that has a try_table (where GCC cannot tail-call), a call
;;;; and a return.

(in-package :clysm-native)

(defvar *m*)
(defvar *symbol-type* nil)
(defvar *integer-box-type* nil)
(defvar *binding-functions* nil)
(defvar *tls-numbers* nil)
(defvar *out*)
(defvar *tids*)        ; type index -> (lo . hi)
(defvar *nstruct-tids*)
(defvar *ntids*)
(defvar *layouts*)     ; type index -> list of offsets of the fields (structs), or the element size (arrays)
(defvar *struct-sizes*)
(defvar *global-exprs*) ; global index -> C lvalue
(defvar *stable* nil
  "True: the functions are written into parts that do not depend on the
numbers of the functions and the globals (write-stable-parts), for the
cache of native/build.sh")

;;; ------------------------------------------------------------
;;; Types
;;; ------------------------------------------------------------

(defun mtype (i) (aref (wmod-types *m*) i))
(defun func-type (f) (mtype (wfunc-type-index f)))
(defun mfunc (i) (aref (wmod-funcs *m*) i))

(defun vclass (vt)
  (case vt (:i32 :i) (:i64 :l) (:f32 :f) (:f64 :d) (:v128 :v) ((:i8 :i16) :i) (t :r)))

(defun ctype (class)
  (ecase class (:i "u32") (:l "u64") (:f "f32") (:f "f32") (:d "f64") (:v "v128") (:r "R")))

(defun storage-ctype (st)
  (case st (:i8 "u8") (:i16 "u16") (:i32 "u32") (:i64 "u64") (:f32 "f32") (:f64 "f64") (:v128 "v128") (t "R")))

(defun storage-size (st)
  (case st (:i8 1) (:i16 2) ((:i32 :f32) 4) (:v128 16) (t 8)))

(defun ref-storage-p (st) (and (consp st) (eq (car st) :ref)))

(defun func-heap-type-p (ht)
  (or (member ht '(:func :nofunc)) (and (integerp ht) (eq (wtype-kind (mtype ht)) :func))))

(defun traced-storage-p (st)
  "Whether a field of storage type ST holds a reference the collector follows."
  (and (ref-storage-p st) (not (func-heap-type-p (third st)))))

(defun assign-tids ()
  (let* ((types (wmod-types *m*)) (n (length types))
         (children (make-array n :initial-element nil))
         (tid 1))
    (setf *tids* (make-array n :initial-element nil))
    (loop for i from (1- n) downto 0
          for ty = (aref types i)
          when (wtype-super ty) do (push i (aref children (wtype-super ty))))
    (labels ((visit (i)
               (let ((lo tid))
                 (incf tid)
                 (dolist (c (aref children i)) (visit c))
                 (setf (aref *tids* i) (cons lo (1- tid))))))
      (dolist (kind '(:struct :array))
        (dotimes (i n)
          (let ((ty (aref types i)))
            (when (and (eq (wtype-kind ty) kind) (null (wtype-super ty))) (visit i))))
        (when (eq kind :struct) (setf *nstruct-tids* tid))))
    (setf *ntids* tid)))

(defun compute-layouts ()
  (let* ((types (wmod-types *m*)) (n (length types))
         (g (export-index "native_instance" 3))
         (base (when g (third (first (aref (wmod-globals *m*) g)))))
         (instance-tids (when base (aref *tids* base))))
    (when base
      (unless (and (eq (wtype-kind (mtype base)) :struct)
                   (null (wtype-super (mtype base)))
                   (= 3 (length (wtype-fields (mtype base))))
                   (equal '(:i32 t) (third (wtype-fields (mtype base)))))
        (error "native_instance must identify the common Lisp instance prefix")))
    (setf *layouts* (make-array n :initial-element nil)
          *struct-sizes* (make-array n :initial-element 0))
    (dotimes (i n)
      (let ((ty (aref types i)))
        (case (wtype-kind ty)
          (:struct
           (let ((off 8) (offs nil)
                 (instance (and instance-tids
                                (<= (car instance-tids) (car (aref *tids* i)) (cdr instance-tids)))))
             ;; All instances share the same mutable i32 hash field. It fits
             ;; beside the native type ID, including when accessed via a base type.
             (loop for f in (wtype-fields ty) for index from 0
                   for sz = (storage-size (first f))
                   do (if (and instance (= index 2))
                          (push 4 offs)
                          (progn
                            (setf off (* (ceiling off (min sz 8)) (min sz 8)))
                            (push off offs)
                            (incf off sz))))
             (setf (aref *layouts* i) (coerce (nreverse offs) 'vector)
                   (aref *struct-sizes* i) (* 8 (ceiling off 8)))))
          (:array (setf (aref *layouts* i) (storage-size (first (first (wtype-fields ty)))))))))))

(defun block-arity (bt)
  "(values param-classes result-classes) of a block type."
  (cond ((null bt) (values nil nil))
        ((and (consp bt) (eq (car bt) :type))
         (let ((ty (mtype (second bt))))
           (values (mapcar #'vclass (wtype-params ty)) (mapcar #'vclass (wtype-results ty)))))
        (t (values nil (list (vclass bt))))))

;;; ------------------------------------------------------------
;;; Emission state of a function
;;; ------------------------------------------------------------

(defvar *stack*)       ; classes of the operand stack, top first
(defvar *labels*)      ; label records, innermost first
(defvar *tries*)       ; names of the handlers of the try_tables around, innermost first
(defvar *slots*)       ; (depth . class) used -> t
(defvar *label-counter*)
(defvar *func*)        ; the wfunc being emitted
(defvar *local-classes*)
(defvar *has-try*)
(defvar *results*)     ; result classes of the function
(defvar *multi-result*) ; the C struct type of a function of several results, or NIL
(defvar *handlers*)     ; the names of the handlers of the function's try_tables

(defstruct lab name kind arity base tries)
(defvar *musttail* "RT_MUSTTAIL")

(defvar *slot-arrays* nil
  "True where the slots are elements of an array for each class (the
initializers of the globals: a long constant, such as a quoted list of
thousands of elements, is that many slots deep, and C compilers take long
over that many variables).")

(defun slot (depth class)
  (setf (gethash (cons depth class) *slots*) t)
  (if *slot-arrays*
      (format nil "S~(~A~)[~D]" class depth)
      (format nil "s~D~(~A~)" depth class)))

(defvar *depth-cache* (cons nil 0)
  "(stack . its length): the depth of a stack that was pushed or popped last,
without counting it again (a long constant is thousands of values deep).")

(defun depth ()
  (if (eq (car *depth-cache*) *stack*)
      (cdr *depth-cache*)
      (let ((d (length *stack*)))
        (setf *depth-cache* (cons *stack* d))
        d)))

(defun push-val (class)
  (let* ((d (depth)) (s (slot d class)))
    (push class *stack*)
    (setf *depth-cache* (cons *stack* (1+ d)))
    s))

(defun pop-val ()
  (let ((d (depth)) (class (pop *stack*)))
    (unless class (error "wasm-c: operand stack underflow in function ~D" (wfunc-index *func*)))
    (setf *depth-cache* (cons *stack* (1- d)))
    (slot (1- d) class)))

(defun top-class () (first *stack*))

(defun emit (fmt &rest args)
  (apply #'format *out* fmt args)
  (terpri *out*))

(defun new-label (prefix) (format nil "~A~D" prefix (incf *label-counter*)))

(defun local-name (i) (format nil "l~D" i))

(defun mr-type (type-index) (format nil "MR~D" type-index))

(defun mr-typedef (type-index name)
  (format nil "typedef struct { ~{~A v~D; ~}} ~A;"
          (loop for r in (wtype-results (mtype type-index)) for k from 0 collect (ctype (vclass r)) collect k)
          name))

;;; ------------------------------------------------------------
;;; Branches
;;; ------------------------------------------------------------

(defun restore-handler-code (target-tries)
  "Code setting rt_handler for a jump from *TRIES* to a place where TARGET-TRIES are."
  (let ((exited (ldiff *tries* target-tries)))
    (if exited (format nil "rt_handler = ~A.prev; " (car (last exited))) "")))

(defun branch-code (lab)
  "A jump to the label LAB, with the values it takes from the top of the stack."
  (with-output-to-string (s)
    (let* ((arity (lab-arity lab)) (n (length arity)) (d (depth)))
      (loop for c in arity for i from 0
            for to = (+ (lab-base lab) i) for from = (+ (- d n) i)
            unless (= to from)
              do (format s "~A = ~A; " (slot to c) (slot from c)))
      (write-string (restore-handler-code (lab-tries lab)) s)
      (format s "goto ~A;" (lab-name lab)))))

(defun nth-label (k)
  (or (nth k *labels*) (error "wasm-c: no label ~D" k)))

(defun return-code ()
  (with-output-to-string (s)
    (when *tries* (write-string (restore-handler-code nil) s))
    (let* ((n (length *results*)) (d (depth)))
      (cond ((zerop n) (write-string "return;" s))
            ((= n 1) (format s "return ~A;" (slot (1- d) (first *results*))))
            (t (format s "{ ~A r_; " *multi-result*)
               (loop for c in *results* for i from 0
                     do (format s "r_.v~D = ~A; " i (slot (+ (- d n) i) c)))
               (write-string "return r_; }" s))))))

;;; ------------------------------------------------------------
;;; Operators
;;; ------------------------------------------------------------

(defparameter *ops* (make-hash-table))

(macrolet ((def (classes result &rest pairs)
             `(progn ,@(loop for (op fmt) on pairs by #'cddr
                             collect `(setf (gethash ,op *ops*) (list ,fmt ',classes ,result))))))
  (def (:i :i) :i
    :i32.add "~A + ~A" :i32.sub "~A - ~A" :i32.mul "~A * ~A"
    :i32.and "~A & ~A" :i32.or "~A | ~A" :i32.xor "~A ^ ~A"
    :i32.shl "~A << (~A & 31)" :i32.shr_u "~A >> (~A & 31)" :i32.shr_s "(u32)((i32)~A >> (~A & 31))"
    :i32.rotl "rt_rotl32(~A, ~A)" :i32.rotr "rt_rotr32(~A, ~A)"
    :i32.div_s "rt_div_s32(~A, ~A)" :i32.div_u "rt_div_u32(~A, ~A)"
    :i32.rem_s "rt_rem_s32(~A, ~A)" :i32.rem_u "rt_rem_u32(~A, ~A)"
    :i32.eq "~A == ~A" :i32.ne "~A != ~A" :i32.lt_u "~A < ~A" :i32.gt_u "~A > ~A"
    :i32.le_u "~A <= ~A" :i32.ge_u "~A >= ~A"
    :i32.lt_s "(i32)~A < (i32)~A" :i32.gt_s "(i32)~A > (i32)~A"
    :i32.le_s "(i32)~A <= (i32)~A" :i32.ge_s "(i32)~A >= (i32)~A")
  (def (:i) :i
    :i32.eqz "~A == 0" :i32.clz "rt_clz32(~A)" :i32.ctz "rt_ctz32(~A)" :i32.popcnt "(u32)__builtin_popcount(~A)"
    :i32.extend8_s "(u32)(i32)(int8_t)~A" :i32.extend16_s "(u32)(i32)(int16_t)~A")
  (def (:l :l) :l
    :i64.add "~A + ~A" :i64.sub "~A - ~A" :i64.mul "~A * ~A"
    :i64.and "~A & ~A" :i64.or "~A | ~A" :i64.xor "~A ^ ~A"
    :i64.shl "~A << (~A & 63)" :i64.shr_u "~A >> (~A & 63)" :i64.shr_s "(u64)((i64)~A >> (~A & 63))"
    :i64.rotl "rt_rotl64(~A, ~A)" :i64.rotr "rt_rotr64(~A, ~A)"
    :i64.div_s "rt_div_s64(~A, ~A)" :i64.div_u "rt_div_u64(~A, ~A)"
    :i64.rem_s "rt_rem_s64(~A, ~A)" :i64.rem_u "rt_rem_u64(~A, ~A)")
  (def (:l :l) :i
    :i64.eq "~A == ~A" :i64.ne "~A != ~A" :i64.lt_u "~A < ~A" :i64.gt_u "~A > ~A"
    :i64.le_u "~A <= ~A" :i64.ge_u "~A >= ~A"
    :i64.lt_s "(i64)~A < (i64)~A" :i64.gt_s "(i64)~A > (i64)~A"
    :i64.le_s "(i64)~A <= (i64)~A" :i64.ge_s "(i64)~A >= (i64)~A")
  (def (:l) :i :i64.eqz "~A == 0" :i32.wrap_i64 "(u32)~A")
  (def (:l) :l
    :i64.clz "rt_clz64(~A)" :i64.ctz "rt_ctz64(~A)" :i64.popcnt "(u64)__builtin_popcountll(~A)"
    :i64.extend8_s "(u64)(i64)(int8_t)~A" :i64.extend16_s "(u64)(i64)(int16_t)~A"
    :i64.extend32_s "(u64)(i64)(i32)~A")
  (def (:i) :l :i64.extend_i32_s "(u64)(i64)(i32)~A" :i64.extend_i32_u "(u64)~A")
  (def (:f :f) :f
    :f32.add "~A + ~A" :f32.sub "~A - ~A" :f32.mul "~A * ~A" :f32.div "~A / ~A"
    :f32.min "rt_fminf(~A, ~A)" :f32.max "rt_fmaxf(~A, ~A)" :f32.copysign "__builtin_copysignf(~A, ~A)")
  (def (:f :f) :i
    :f32.eq "~A == ~A" :f32.ne "~A != ~A" :f32.lt "~A < ~A" :f32.gt "~A > ~A" :f32.le "~A <= ~A" :f32.ge "~A >= ~A")
  (def (:f) :f
    :f32.abs "__builtin_fabsf(~A)" :f32.neg "-~A" :f32.ceil "__builtin_ceilf(~A)" :f32.floor "__builtin_floorf(~A)"
    :f32.trunc "__builtin_truncf(~A)" :f32.nearest "__builtin_rintf(~A)" :f32.sqrt "__builtin_sqrtf(~A)")
  (def (:d :d) :d
    :f64.add "~A + ~A" :f64.sub "~A - ~A" :f64.mul "~A * ~A" :f64.div "~A / ~A"
    :f64.min "rt_fmin(~A, ~A)" :f64.max "rt_fmax(~A, ~A)" :f64.copysign "__builtin_copysign(~A, ~A)")
  (def (:d :d) :i
    :f64.eq "~A == ~A" :f64.ne "~A != ~A" :f64.lt "~A < ~A" :f64.gt "~A > ~A" :f64.le "~A <= ~A" :f64.ge "~A >= ~A")
  (def (:d) :d
    :f64.abs "__builtin_fabs(~A)" :f64.neg "-~A" :f64.ceil "__builtin_ceil(~A)" :f64.floor "__builtin_floor(~A)"
    :f64.trunc "__builtin_trunc(~A)" :f64.nearest "__builtin_rint(~A)" :f64.sqrt "__builtin_sqrt(~A)")
  (def (:f) :i :i32.trunc_f32_s "rt_i32_trunc_f32_s(~A)" :i32.trunc_f32_u "rt_i32_trunc_f32_u(~A)"
    :i32.trunc_sat_f32_s "rt_i32_trunc_sat_f32_s(~A)" :i32.trunc_sat_f32_u "rt_i32_trunc_sat_f32_u(~A)"
    :i32.reinterpret_f32 "rt_bits_f32(~A)")
  (def (:d) :i :i32.trunc_f64_s "rt_i32_trunc_f64_s(~A)" :i32.trunc_f64_u "rt_i32_trunc_f64_u(~A)"
    :i32.trunc_sat_f64_s "rt_i32_trunc_sat_f64_s(~A)" :i32.trunc_sat_f64_u "rt_i32_trunc_sat_f64_u(~A)")
  (def (:f) :l :i64.trunc_f32_s "rt_i64_trunc_f32_s(~A)" :i64.trunc_f32_u "rt_i64_trunc_f32_u(~A)"
    :i64.trunc_sat_f32_s "rt_i64_trunc_sat_f32_s(~A)" :i64.trunc_sat_f32_u "rt_i64_trunc_sat_f32_u(~A)")
  (def (:d) :l :i64.trunc_f64_s "rt_i64_trunc_f64_s(~A)" :i64.trunc_f64_u "rt_i64_trunc_f64_u(~A)"
    :i64.trunc_sat_f64_s "rt_i64_trunc_sat_f64_s(~A)" :i64.trunc_sat_f64_u "rt_i64_trunc_sat_f64_u(~A)"
    :i64.reinterpret_f64 "rt_bits_f64(~A)")
  (def (:i) :f :f32.convert_i32_s "(f32)(i32)~A" :f32.convert_i32_u "(f32)~A" :f32.reinterpret_i32 "rt_f32_bits(~A)")
  (def (:l) :f :f32.convert_i64_s "(f32)(i64)~A" :f32.convert_i64_u "(f32)~A")
  (def (:d) :f :f32.demote_f64 "(f32)~A")
  (def (:i) :d :f64.convert_i32_s "(f64)(i32)~A" :f64.convert_i32_u "(f64)~A")
  (def (:l) :d :f64.convert_i64_s "(f64)(i64)~A" :f64.convert_i64_u "(f64)~A" :f64.reinterpret_i64 "rt_f64_bits(~A)")
  (def (:f) :d :f64.promote_f32 "(f64)~A")
  (def (:v :v) :v
    :i64x2.add "~A + ~A" :i64x2.sub "~A - ~A" :i64x2.mul "~A * ~A"
    :v128.and "~A & ~A" :v128.or "~A | ~A" :v128.xor "~A ^ ~A" :v128.andnot "~A & ~~~A"
    :i32x4.add "(v128)((u32x4)~A + (u32x4)~A)" :i32x4.sub "(v128)((u32x4)~A - (u32x4)~A)"
    :i64x2.extmul_low_i32x4_u "rt_extmul_low_u(~A, ~A)" :i64x2.extmul_high_i32x4_u "rt_extmul_high_u(~A, ~A)"
    :i64x2.extmul_low_i32x4_s "rt_extmul_low_s(~A, ~A)" :i64x2.extmul_high_i32x4_s "rt_extmul_high_s(~A, ~A)")
  (def (:v) :v :v128.not "~~~A")
  (def (:v :i) :v
    :i64x2.shl "~A << (u64)(~A & 63)" :i64x2.shr_u "~A >> (u64)(~A & 63)"
    :i64x2.shr_s "(v128)((i64x2)~A >> (i64)(~A & 63))")
  (def (:l) :v :i64x2.splat "rt_i64x2_splat(~A)")
  (def (:i) :v :i32x4.splat "rt_i32x4_splat(~A)"))

(defun emit-simple (op)
  (destructuring-bind (fmt classes result) (gethash op *ops*)
    (let* ((args (reverse (loop repeat (length classes) collect (pop-val))))
           (r (push-val result)))
      (emit "~A = ~?;" r fmt args))))

(defparameter *loads*
  ;; op -> (class C-type-read conversion-format)
  '((:i32.load :i "u32" "~A") (:i64.load :l "u64" "~A") (:f32.load :f "f32" "~A") (:f64.load :d "f64" "~A")
    (:i32.load8_s :i "int8_t" "(u32)(i32)~A") (:i32.load8_u :i "u8" "(u32)~A")
    (:i32.load16_s :i "int16_t" "(u32)(i32)~A") (:i32.load16_u :i "u16" "(u32)~A")
    (:i64.load8_s :l "int8_t" "(u64)(i64)~A") (:i64.load8_u :l "u8" "(u64)~A")
    (:i64.load16_s :l "int16_t" "(u64)(i64)~A") (:i64.load16_u :l "u16" "(u64)~A")
    (:i64.load32_s :l "i32" "(u64)(i64)~A") (:i64.load32_u :l "u32" "(u64)~A")
    (:v128.load :v "v128" "~A")))

(defparameter *stores*
  '((:i32.store "u32") (:i64.store "u64") (:f32.store "f32") (:f64.store "f64")
    (:i32.store8 "u8") (:i32.store16 "u16") (:i64.store8 "u8") (:i64.store16 "u16") (:i64.store32 "u32")
    (:v128.store "v128")))

;;; ------------------------------------------------------------
;;; References
;;; ------------------------------------------------------------

(defun ref-test-code (v ht nullable)
  "A C expression: whether the reference V is of the heap type HT."
  (let ((test
          (cond ((integerp ht)
                 (if (eq (wtype-kind (mtype ht)) :func)
                     (format nil "(~A != 0)" v)
                     (destructuring-bind (lo . hi) (aref *tids* ht)
                       (if (= lo hi)
                           (format nil "RT_IS_TID(~A, ~D)" v lo)
                           (format nil "RT_IN_TIDS(~A, ~D, ~D)" v lo (- hi lo))))))
                (t (ecase ht
                     ((:eq :any :func :extern :exn) (format nil "(~A != 0)" v))
                     (:i31 (format nil "RT_IS_I31(~A)" v))
                     (:struct (format nil "RT_IN_TIDS(~A, 1, ~D)" v (- *nstruct-tids* 2)))
                     (:array (format nil "RT_IN_TIDS(~A, ~D, ~D)" v *nstruct-tids* (- *ntids* *nstruct-tids* 1)))
                     ((:none :nofunc :noextern :noexn) "0"))))))
    (when (and *integer-box-type*
               (or (eq ht :struct)
                   (and (integerp ht) (not (eq (wtype-kind (mtype ht)) :func))
                        (let ((id (car (aref *tids* *integer-box-type*)))
                              (range (aref *tids* ht)))
                          (<= (car range) id (cdr range))))))
      (setf test (format nil "(RT_WIDE_P(~A) || ~A)" v test)))
    (if nullable (format nil "(~A == 0 || ~A)" v test) test)))

(defun field-offset (type-index field) (aref (aref *layouts* type-index) field))
(defun field-storage (type-index field) (first (nth field (wtype-fields (mtype type-index)))))
(defun array-storage (type-index) (first (first (wtype-fields (mtype type-index)))))

(defun store-code (st place value)
  (format nil "~A = (~A)~A;" place (storage-ctype st) value))

;;; ------------------------------------------------------------
;;; Instructions
;;; ------------------------------------------------------------

(defun emit-body (instrs)
  "Emits the instructions; :UNREACHABLE when the code after them cannot be reached."
  (dolist (ins instrs nil)
    (when (eq (emit-instr ins) :unreachable)
      (return :unreachable))))

(defparameter *gpr-args* 6 "Integer arguments passed in registers (x86-64; arm64 has 8)")
(defparameter *fpr-args* 8 "Floating-point arguments passed in registers")

(defun param-passing (classes)
  "How the parameters of the classes CLASSES are passed: a list of :REG, or
the index in rt_xargs of a parameter passed there (one that a register would
not take: so that no argument is on the stack, and every call can be a tail
call)."
  (let ((g 0) (fp 0) (x 0))
    (mapcar (lambda (c)
              (if (member c '(:f :d :v))
                  (if (< fp *fpr-args*) (progn (incf fp) :reg) (prog1 x (incf x)))
                  (if (< g *gpr-args*) (progn (incf g) :reg) (prog1 x (incf x)))))
            classes)))

(defun xarg-store (class value)
  (ecase class
    ((:i :l :r) (format nil "(u64)~A" value))
    (:d (format nil "rt_bits_f64(~A)" value))
    (:f (format nil "(u64)rt_bits_f32(~A)" value))))

(defun xarg-load (class k)
  (ecase class
    (:i (format nil "(u32)rt_xargs[~D]" k))
    ((:l :r) (format nil "rt_xargs[~D]" k))
    (:d (format nil "rt_f64_bits(rt_xargs[~D])" k))
    (:f (format nil "rt_f32_bits((u32)rt_xargs[~D])" k))))

(defun emit-call (fname ty &key tail ref import)
  "A call of the function named FNAME (a C expression) of the type TY.  REF:
the function is a reference on the stack above the arguments.  IMPORT: the
function is the host's (all its arguments are C arguments)."
  (let* ((fnexpr (if ref
                     (let ((f (pop-val)))
                       (format nil "((~A)~A)" (fnptr-type ty) f))
                     fname))
         (classes (mapcar #'vclass (wtype-params ty)))
         (args (reverse (loop repeat (length classes) collect (pop-val))))
         (passing (if import (mapcar (constantly :reg) classes) (param-passing classes)))
         (results (mapcar #'vclass (wtype-results ty)))
         (call (format nil "~A(~{~A~^, ~})" fnexpr
                       (loop for a in args for p in passing when (eq p :reg) collect a))))
    (loop for a in args for p in passing for c in classes
          unless (eq p :reg) do (emit "rt_xargs[~D] = ~A;" p (xarg-store c a)))
    (cond ((and tail (not *has-try*))
           (emit "~A~A return ~A;" (if *tries* (restore-handler-code nil) "") *musttail* call)
           :unreachable)
          (t
           (cond ((null results) (emit "~A;" call))
                 ((= 1 (length results)) (emit "~A = ~A;" (push-val (first results)) call))
                 (t (let ((tmp (new-label "mr")))
                      (emit "{ ~A ~A = ~A;" (mr-type-of ty) tmp call)
                      (loop for c in results for i from 0
                            do (emit "~A = ~A.v~D;" (push-val c) tmp i))
                      (emit "}"))))
           (when tail
             (emit "~A" (return-code))
             :unreachable)))))

(defun mr-type-of (ty)
  (mr-type (position ty (wmod-types *m*))))

(defun c-result-type (ty)
  (let ((rs (wtype-results ty)))
    (cond ((null rs) "void")
          ((= 1 (length rs)) (ctype (vclass (first rs))))
          (t (mr-type-of ty)))))

(defun fnptr-type (ty)
  (let ((classes (mapcar #'vclass (wtype-params ty))))
    (format nil "~A(*)(~{~A~^, ~})" (c-result-type ty)
            (or (loop for c in classes for p in (param-passing classes)
                      when (eq p :reg) collect (ctype c))
                '("void")))))

(defun func-c-name (i)
  (let ((f (mfunc i)))
    (if (wfunc-import f)
        (import-c-name f)
        (format nil "w~D" i))))

;;; Small functions are also written into module.h as static inline copies
;;; (wN_i), which direct calls name: each part is compiled on its own, so
;;; without them a call of a small function of another part (FIXNUMP,
;;; CHARACTERP...) could not be inlined.
(defvar *inline-funcs* (make-hash-table) "The indices of the functions with an inline copy")
(defvar *inline-copy* nil "True while the inline copy of a function is written")
(defparameter *inline-max-instructions* 40)

(defun inline-candidate-p (i)
  (let* ((f (mfunc i)) (ty (func-type f)) (n 0))
    (and (not (wfunc-import f))
         (every (lambda (p) (eq p :reg)) (param-passing (mapcar #'vclass (wtype-params ty))))
         (labels ((walk (instrs)
                    (dolist (ins instrs t)
                      (when (> (incf n) *inline-max-instructions*) (return nil))
                      (case (if (consp ins) (car ins) ins)
                        ((:try_table :return_call :return_call_ref :return_call_indirect :throw :throw_ref)
                         (return nil))
                        ((:block :loop) (unless (walk (cddr ins)) (return nil)))
                        (:if (unless (and (walk (third ins)) (walk (fourth ins))) (return nil)))))))
           (walk (wfunc-body f))))))

(defun call-c-name (i &optional tail)
  (cond ((and (not tail) (eql i (car (first *binding-functions*)))) "rt_bind")    ; (inline: clysm-rt.h)
        ((and (not tail) (eql i (car (second *binding-functions*)))) "rt_unbind")
        ((gethash i *inline-funcs*) (format nil "w~D_i" i))
        (t (func-c-name i))))

(defun import-c-name (f)
  (if (c-import-p f)
      (format nil "imp_~A~D" (car (wfunc-import f)) (wfunc-index f))
      (format nil "imp_~A_~A" (c-ident (car (wfunc-import f))) (c-ident (cdr (wfunc-import f))))))

;;; ------------------------------------------------------------
;;; Calls of C (the imports of the modules "c", "cptr" and "cop" that
;;; SYS::%C-CALL, %C-CALL-POINTER and %C-OP make, src/prims.lisp)
;;; ------------------------------------------------------------

(defun c-import-p (f)
  (member (car (wfunc-import f)) '("c" "cptr" "cop" "cb") :test #'string=))

(defun c-letter-ctype (c)
  (ecase c
    (#\c "int8_t") (#\C "uint8_t") (#\s "int16_t") (#\S "uint16_t") (#\i "int32_t") (#\I "uint32_t")
    (#\l "int64_t") (#\L "uint64_t") (#\p "void *") (#\f "float") (#\d "double") (#\o "R") (#\v "void")))

(defun c-letter-wasm-ctype (c)
  (ecase c
    ((#\c #\C #\s #\S #\i #\I) "u32") ((#\l #\L #\p) "u64") (#\f "f32") (#\d "f64") (#\o "R") (#\v "void")))

(defun c-sig (sig)
  "(values result params variadic-from) of a C signature \"r(params)\"."
  (let* ((inner (subseq sig 2 (1- (length sig))))
         (dot (position #\. inner)))
    (values (char sig 0) (coerce (remove #\. inner) 'list) dot)))

(defun c-arg-conv (c x)
  (if (char= c #\p) (format nil "(void *)(uintptr_t)~A" x) (format nil "(~A)~A" (c-letter-ctype c) x)))

(defun c-result-conv (c x)
  (ecase c
    ((#\c #\C #\s #\S #\i #\I) (format nil "(u32)~A" x))
    ((#\l #\L) (format nil "(u64)~A" x))
    (#\p (format nil "(u64)(uintptr_t)~A" x))
    ((#\f #\d #\o) x)))

(defparameter *c-ops*
  ;; op -> format of the C expression of the arguments (l0, l1...)
  '(("load" . :load) ("store" . :store)
    ("data" . "(u64)(l0 + 8)")              ; the address of the elements of an array
    ("address" . "(u64)l0")                 ; the address of an object
    ("object" . "(R)l0")                    ; the object at an address
    ("native" . "1")))                      ; 1 here, 0 on Node.js (host/run.mjs)

(defun emit-c-callback (f)
  "The definition of the import F of the module \"cb\" (\"NAME:sig\", made by
SYS::%C-CALLBACK): a C function of the signature that calls Lisp
(rt_lisp_callback, with its own address and that of 8 octets for its result
followed by its arguments, 8 octets each), and the import, which returns the
address of that function."
  (let* ((field (cdr (wfunc-import f)))
         (sig (subseq field (1+ (position #\: field :from-end t))))
         (k (wfunc-index f)))
    (multiple-value-bind (r params) (c-sig sig)
      (emit "static ~A cbfn~D(~{~A~^, ~}) {" (c-letter-ctype r) k
            (or (loop for c in params for i from 0 collect (format nil "~A a~D" (c-letter-ctype c) i)) '("void")))
      (emit "  u64 b[~D] = {0};" (1+ (length params)))
      (loop for c in params for i from 0
            do (emit "  *(~A *)&b[~D] = a~D;" (c-letter-ctype c) (1+ i) i))
      (emit "  void *parked = rt_callback_enter();")
      (emit "  rt_lisp_callback((u64)(uintptr_t)cbfn~D, (u64)(uintptr_t)b);" k)
      (emit "  if (parked) rt_park(parked);")
      (unless (char= r #\v)
        (emit "  return *(~A *)&b[0];" (c-letter-ctype r)))
      (emit "}")
      (emit "static inline u64 ~A(void) { return (u64)(uintptr_t)cbfn~D; }" (import-c-name f) k))))

(defun emit-c-import (f)
  "The definition (in module.h) of the function of a C import F."
  (when (string= (car (wfunc-import f)) "cb")
    (return-from emit-c-import (emit-c-callback f)))
  (let* ((module (car (wfunc-import f))) (field (cdr (wfunc-import f)))
         (colon (position #\: field))
         (what (if (string= module "cptr") nil (subseq field 0 colon)))
         (sig (if (string= module "cptr") field (subseq field (1+ colon))))
         (k (wfunc-index f)))
    (multiple-value-bind (r params variadic) (c-sig sig)
      (let* ((names (loop for i from 0 below (length params) collect (format nil "l~D" (+ i (if what 0 1)))))
             (wparams (append (unless what '("u64 l0"))
                              (loop for c in params for n in names
                                    collect (format nil "~A ~A" (c-letter-wasm-ctype c) n))))
             (cparams (append (mapcar #'c-letter-ctype (if variadic (subseq params 0 variadic) params))
                              (when variadic '("..."))))
             (cargs (loop for c in params for n in names collect (c-arg-conv c n)))
             (head (format nil "static inline ~A ~A(~{~A~^, ~})" (c-letter-wasm-ctype r) (import-c-name f)
                           (or wparams '("void"))))
             (proto (format nil "~{~A~^, ~}" (or cparams '("void")))))
        (flet ((ret (call)
                 (if (char= r #\v) (format nil "~A;" call) (format nil "return ~A;" (c-result-conv r call)))))
          (cond
            ((or (string= module "c") (string= module "cptr"))
             (when what
               (emit "extern ~A csym~D(~A) __asm__(RT_ASM_PREFIX \"~A\");" (c-letter-ctype r) k proto what))
             (let ((call (if what (format nil "csym~D(~{~A~^, ~})" k cargs)
                             (format nil "((~A (*)(~A))(uintptr_t)l0)(~{~A~^, ~})" (c-letter-ctype r) proto cargs))))
               ;; Stack switching and collector entry execute as active Lisp.
               (if (or (member what '("rt_gc" "rt_gc_idle" "rt_gc_set_nursery" "rt_gc_snapshot" "rt_gc_checkpoint" "rt_bytes_allocated" "clysm_os_start") :test #'equal)
                       (and what (eql 0 (search "clysm_coro_" what))))
                   (emit "~A { ~A }" head (ret call))
                   (progn
                     (emit "~A {" head)
                     ;; Keep even last-use pointer arguments visible throughout a wait.
                     (let ((roots (loop for n in names for c in params when (find c "polL") collect n)))
                       (emit "struct { jmp_buf regs; volatile R roots[~D]; } frame;"
                             (max 1 (length roots)))
                       (loop for n in roots for i from 0 do (emit "frame.roots[~D] = (R)~A;" i n)))
                     (emit "RT_FOREIGN_ENTER(frame.regs);")
                     (if (char= r #\v)
                         (emit "~A; rt_resume();" call)
                         (emit "~A result = ~A; rt_resume(); return result;"
                               (c-letter-wasm-ctype r) (c-result-conv r call)))
                     (emit "}")))))
            (t
             (let ((op (cdr (assoc what *c-ops* :test #'string=))))
               (unless op (error "wasm-c: no C operation ~S" what))
               (emit "~A { ~A }" head
                     (case op
                       (:load (format nil "~A value; memcpy(&value, (const void *)(uintptr_t)l0, sizeof value); return ~A;"
                                      (c-letter-ctype r) (c-result-conv r "value")))
                       (:store (format nil "~A value = ~A; memcpy((void *)(uintptr_t)l0, &value, sizeof value);"
                                       (c-letter-ctype (second params)) (c-arg-conv (second params) "l1")))
                       (t (format nil "return ~A;" op))))))))))))

(defun c-ident (s)
  (substitute-if #\_ (lambda (c) (not (or (alphanumericp c) (char= c #\_)))) s))

(defun emit-instr (ins)
  (let ((op (if (consp ins) (car ins) ins))
        (a (if (consp ins) (cdr ins) nil)))
    (when (gethash op *ops*)
      (emit-simple op)
      (return-from emit-instr nil))
    (let ((load (assoc op *loads*)))
      (when load
        (destructuring-bind (class ct conv) (rest load)
          (let* ((addr (pop-val)) (r (push-val class)))
            (emit "{ ~A t_; memcpy(&t_, rt_mem + (u64)~A + ~DULL, sizeof t_); ~A = ~?; }"
                  ct addr (first a) r conv '("t_"))))
        (return-from emit-instr nil)))
    (let ((store (assoc op *stores*)))
      (when store
        (let* ((v (pop-val)) (addr (pop-val)))
          (emit "{ ~A t_ = (~A)~A; memcpy(rt_mem + (u64)~A + ~DULL, &t_, sizeof t_); }"
                (second store) (second store) v addr (first a)))
        (return-from emit-instr nil)))
    (case op
      (:nop nil)
      (:unreachable (emit "rt_trap(\"unreachable\");") :unreachable)
      (:drop (pop-val) nil)
      ((:select :select-t)
       (let* ((c (pop-val)) (class (top-class)) (b (pop-val)) (x (pop-val)))
         (emit "~A = ~A ? ~A : ~A;" (push-val class) c x b))
       nil)
      (:local.get
       (emit "~A = ~A;" (push-val (nth (first a) *local-classes*)) (local-name (first a))) nil)
      (:local.set (emit "~A = ~A;" (local-name (first a)) (pop-val)) nil)
      (:local.tee
       (let ((v (pop-val)))
         (emit "~A = ~A;" (local-name (first a)) v)
         (push-val (nth (first a) *local-classes*)))
       nil)
      (:global.get
       (let ((g (aref (wmod-globals *m*) (first a))))
         (emit "~A = ~A;" (push-val (vclass (first g))) (aref *global-exprs* (first a))))
       nil)
      (:global.set (emit "~A = ~A;" (aref *global-exprs* (first a)) (pop-val)) nil)
      (:i32.const (emit "~A = ~DU;" (push-val :i) (ldb (byte 32 0) (first a))) nil)
      (:i64.const (emit "~A = ~DULL;" (push-val :l) (ldb (byte 64 0) (first a))) nil)
      (:f32.const (emit "~A = rt_f32_bits(~DU);" (push-val :f) (first a)) nil)
      (:f64.const (emit "~A = rt_f64_bits(~DULL);" (push-val :d) (first a)) nil)
      (:v128.const
       (emit "~A = (v128){~DULL, ~DULL};" (push-val :v) (ldb (byte 64 0) (first a)) (ldb (byte 64 64) (first a)))
       nil)
      ;; control
      (:block (emit-block :block (first a) (rest a)))
      (:loop (emit-block :loop (first a) (rest a)))
      (:if (emit-if (first a) (second a) (third a)))
      (:try_table (emit-try (first a) (second a) (cddr a)))
      (:br (emit "~A" (branch-code (nth-label (first a)))) :unreachable)
      (:br_if
       (let ((c (pop-val)))
         (emit "if (~A) { ~A }" c (branch-code (nth-label (first a)))))
       nil)
      (:br_table
       (let ((i (pop-val)))
         (emit "switch (~A) {" i)
         (loop for l in (first a) for k from 0
               do (emit "case ~D: ~A" k (branch-code (nth-label l))))
         (emit "default: ~A }" (branch-code (nth-label (second a)))))
       :unreachable)
      (:br_on_null
       (let ((v (slot (1- (depth)) :r)))
         (pop-val)
         (emit "if (~A == 0) { ~A }" v (branch-code (nth-label (first a))))
         (push-val :r))
       nil)
      (:br_on_non_null
       (let ((v (slot (1- (depth)) :r)))
         (emit "if (~A != 0) { ~A }" v (branch-code (nth-label (first a))))
         (pop-val))
       nil)
      ((:br_on_cast :br_on_cast_fail)
       (destructuring-bind (label from to) a
         (declare (ignore from))
         (let* ((v (slot (1- (depth)) :r))
                (test (ref-test-code v (third to) (second to))))
           (emit "if (~:[!~;~]~A) { ~A }" (eq op :br_on_cast) test (branch-code (nth-label label)))))
       nil)
      (:return (emit "~A" (return-code)) :unreachable)
      (:call (emit-call (call-c-name (first a)) (func-type (mfunc (first a)))
                        :import (wfunc-import (mfunc (first a)))))
      (:return_call (emit-call (call-c-name (first a) t) (func-type (mfunc (first a))) :tail t
                               :import (wfunc-import (mfunc (first a)))))
      (:call_ref (emit-call nil (mtype (first a)) :ref t))
      (:return_call_ref (emit-call nil (mtype (first a)) :ref t :tail t))
      (:throw
       (let* ((tag (first a))
              (params (wtype-params (mtype (aref (wmod-tags *m*) tag))))
              (vals (reverse (loop repeat (length params) collect (pop-val)))))
         (emit "{ R e_ = rt_make_exn(~D, ~D);" tag (length vals))
         (loop for v in vals for p in params for i from 0
               do (emit "RT_EXN_SET(e_, ~D, ~A, ~A);" i (ctype (vclass p)) v))
         (emit "rt_throw(e_); }"))
       :unreachable)
      (:throw_ref (emit "rt_throw(~A);" (pop-val)) :unreachable)
      ;; references
      (:ref.null (emit "~A = 0;" (push-val :r)) nil)
      (:ref.is_null (let ((v (pop-val))) (emit "~A = ~A == 0;" (push-val :i) v)) nil)
      (:ref.as_non_null
       (let ((v (slot (1- (depth)) :r))) (emit "if (~A == 0) rt_trap(\"null reference\");" v)) nil)
      (:ref.eq (let* ((b (pop-val)) (x (pop-val))) (emit "~A = ~A == ~A;" (push-val :i) x b)) nil)
      (:ref.func (emit "~A = (R)&~A;" (push-val :r) (func-c-name (first a))) nil)
      (:ref.i31 (let ((v (pop-val))) (emit "~A = RT_I31(~A);" (push-val :r) v)) nil)
      (:i31.get_s (let ((v (pop-val))) (emit "~A = RT_I31_S(~A);" (push-val :i) v)) nil)
      (:i31.get_u (let ((v (pop-val))) (emit "~A = RT_I31_U(~A);" (push-val :i) v)) nil)
      ((:any.convert_extern :extern.convert_any) nil)
      (:ref.test
       (let ((v (pop-val)))
         (emit "~A = ~A;" (push-val :i) (ref-test-code v (second a) (first a))))
       nil)
      (:ref.cast
       (let ((v (slot (1- (depth)) :r)))
         (emit "if (!~A) rt_cast_fail(~A);" (ref-test-code v (second a) (first a)) v))
       nil)
      ;; structs
      ((:struct.new :struct.new_default)
       (let* ((ti (first a)) (ty (mtype ti)) (fields (wtype-fields ty))
              (vals (when (eq op :struct.new)
                      (reverse (loop repeat (length fields) collect (pop-val)))))
              (r (push-val :r)))
         (when (eql ti *integer-box-type*)
           (emit "~A = rt_wide_integer(~D, ~A);" r (car (aref *tids* ti)) (or (first vals) 0))
           (return-from emit-instr nil))
         ;; (into t_: the result's slot is the first field's)
         ;; struct.new writes every field: the cell needs no zeroing
         (emit "{ R t_ = ~A(~D, ~D);" (if vals "rt_alloc_nz" "rt_alloc_z")
               (car (aref *tids* ti)) (aref *struct-sizes* ti))
         (when (and (null vals) (> (length fields) 2) (= 4 (field-offset ti 2)))
           (emit "RT_FLD(u32, t_, 4) = 0;"))
         (loop for v in vals for f in fields for i from 0
               do (emit "~A" (store-code (first f) (format nil "RT_FLD(~A, t_, ~D)" (storage-ctype (first f))
                                                           (field-offset ti i))
                                         v)))
         (emit "~A = t_; }" r))
       nil)
      ((:struct.get :struct.get_s :struct.get_u)
       (destructuring-bind (ti fi) a
         (let* ((st (field-storage ti fi)) (o (pop-val))
                (place (format nil "RT_FLD(~A, ~A, ~D)" (storage-ctype st) o (field-offset ti fi)))
                (r (push-val (vclass st))))
           (emit "~A = ~A;" r
                 (case op
                   (:struct.get (cond ((eql ti *integer-box-type*) (format nil "rt_wide_value(~A)" o))
                                      ((and (eql ti *symbol-type*) (= fi 2))
                                       (format nil "rt_special_get(~A, &~A)" o place))
                                      (t place)))
                   (:struct.get_s (format nil "(u32)(i32)(~A)~A" (if (eq st :i8) "int8_t" "int16_t") place))
                   (t place)))))
       nil)
      (:struct.set
       (destructuring-bind (ti fi) a
         (let* ((st (field-storage ti fi)) (v (pop-val)) (o (pop-val))
                (place (format nil "RT_FLD(~A, ~A, ~D)" (storage-ctype st) o (field-offset ti fi))))
           (if (and (eql ti *symbol-type*) (= fi 2))
               (emit "rt_special_set(~A, &~A, ~A);" o place v)
               (progn
                 (emit "~A" (store-code st place v))
                 (when (eq (vclass st) :r) (emit "rt_wb(~A, &~A, ~A);" o place v))))))
       nil)
      ;; arrays
      ((:array.new :array.new_default)
       (let* ((ti (first a)) (st (array-storage ti)) (n (pop-val))
              (init (when (eq op :array.new) (pop-val)))
              (r (push-val :r)))
         (emit "{ R t_ = rt_alloc_array_nz(~D, ~A, ~D, ~D);" (car (aref *tids* ti)) n (storage-size st)
               (if init 0 1))
         (when init
           (emit "for (u32 i_ = 0; i_ < ~A; i_++) RT_AELT(~A, t_, i_) = (~A)~A;"
                 n (storage-ctype st) (storage-ctype st) init))
         (emit "~A = t_; }" r))
       nil)
      (:array.new_fixed
       (destructuring-bind (ti n) a
         (let* ((st (array-storage ti))
                (vals (reverse (loop repeat n collect (pop-val))))
                (r (push-val :r)))
           (emit "{ R t_ = rt_alloc_array_nz(~D, ~D, ~D, 0);" (car (aref *tids* ti)) n (storage-size st))
           (loop for v in vals for i from 0
                 do (emit "RT_AELT(~A, t_, ~D) = (~A)~A;" (storage-ctype st) i (storage-ctype st) v))
           (emit "~A = t_; }" r)))
       nil)
      (:array.new_data
       (destructuring-bind (ti d) a
         (let* ((st (array-storage ti)) (n (pop-val)) (off (pop-val)) (r (push-val :r)))
           (emit "~A = rt_array_new_data(~D, ~D, ~D, ~A, ~A);" r (car (aref *tids* ti)) (storage-size st) d off n)))
       nil)
      (:array.init_data
       (destructuring-bind (ti d) a
         (let* ((st (array-storage ti)) (n (pop-val)) (off (pop-val)) (i (pop-val)) (arr (pop-val)))
           (emit "rt_array_init_data(~A, ~D, ~D, ~A, ~A, ~A);" arr (storage-size st) d i off n)))
       nil)
      ((:array.get :array.get_s :array.get_u)
       (let* ((ti (first a)) (st (array-storage ti)) (i (pop-val)) (arr (pop-val)) (r (push-val (vclass st))))
         (emit "RT_ACHECK(~A, ~A); ~A = ~A;" arr i r
               (let ((place (format nil "RT_AELT(~A, ~A, ~A)" (storage-ctype st) arr i)))
                 (if (eq op :array.get_s)
                     (format nil "(u32)(i32)(~A)~A" (if (eq st :i8) "int8_t" "int16_t") place)
                     place))))
       nil)
      (:array.set
       (let* ((ti (first a)) (st (array-storage ti)) (v (pop-val)) (i (pop-val)) (arr (pop-val)))
         (let ((place (format nil "RT_AELT(~A, ~A, ~A)" (storage-ctype st) arr i)))
           (emit "RT_ACHECK(~A, ~A); ~A~:[~;~:* rt_wb(~A, &~A, ~A);~]" arr i (store-code st place v)
                 (and (eq (vclass st) :r) arr) place v)))
       nil)
      (:array.len (let ((arr (pop-val))) (emit "~A = RT_ALEN(~A);" (push-val :i) arr)) nil)
      (:array.fill
       (let* ((ti (first a)) (st (array-storage ti)) (n (pop-val)) (v (pop-val)) (i (pop-val)) (arr (pop-val)))
         (emit "RT_ARANGE(~A, ~A, ~A); for (u32 i_ = 0; i_ < ~A; i_++) RT_AELT(~A, ~A, ~A + i_) = (~A)~A;"
               arr i n n (storage-ctype st) arr i (storage-ctype st) v)
         (when (eq (vclass st) :r)
           (emit "rt_wb_range(~A, &RT_AELT(R, ~A, ~A), (u64)~A * 8);" arr arr i n)))
       nil)
      (:array.copy
       (destructuring-bind (dt sti) a
         (declare (ignore sti))
         (let* ((st (array-storage dt)) (n (pop-val)) (si (pop-val)) (src (pop-val)) (di (pop-val)) (dst (pop-val)))
           (emit "RT_ARANGE(~A, ~A, ~A); RT_ARANGE(~A, ~A, ~A); memmove(&RT_AELT(~A, ~A, ~A), &RT_AELT(~A, ~A, ~A), (u64)~A * ~D);"
                 dst di n src si n (storage-ctype st) dst di (storage-ctype st) src si n (storage-size st))
           (when (eq (vclass st) :r)
             (emit "rt_wb_range(~A, &RT_AELT(R, ~A, ~A), (u64)~A * 8);" dst dst di n))))
       nil)
      ;; tables, memory
      (:table.get (let ((i (pop-val))) (emit "~A = rt_table_get(~A);" (push-val :r) i)) nil)
      (:memory.size (emit "~A = rt_mem_pages;" (push-val :i)) nil)
      (:memory.grow (let ((n (pop-val))) (emit "~A = rt_mem_grow(~A);" (push-val :i) n)) nil)
      (:memory.init
       (let* ((n (pop-val)) (src (pop-val)) (dst (pop-val)))
         (emit "rt_memory_init(~D, ~A, ~A, ~A);" (first a) dst src n))
       nil)
      (:data.drop (emit "rt_data_len[~D] = 0;" (first a)) nil)
      (:memory.copy
       (let* ((n (pop-val)) (src (pop-val)) (dst (pop-val)))
         (emit "memmove(rt_mem + (u64)~A, rt_mem + (u64)~A, ~A);" dst src n))
       nil)
      (:memory.fill
       (let* ((n (pop-val)) (v (pop-val)) (dst (pop-val)))
         (emit "memset(rt_mem + (u64)~A, (int)~A, ~A);" dst v n))
       nil)
      ;; SIMD lanes
      (:i64x2.extract_lane
       (let ((v (pop-val))) (emit "~A = ~A[~D];" (push-val :l) v (first a))) nil)
      (:i32x4.extract_lane
       (let ((v (pop-val))) (emit "~A = ((u32x4)~A)[~D];" (push-val :i) v (first a))) nil)
      (t (error "wasm-c: no translation of ~S" ins)))))

(defun emit-block (kind bt body)
  (multiple-value-bind (params results) (block-arity bt)
    (let* ((base (- (depth) (length params)))
           (name (new-label "L"))
           (lab (make-lab :name name :kind kind :arity (if (eq kind :loop) params results)
                          :base base :tries *tries*))
           (entry *stack*))
      (declare (ignorable entry))
      (when (eq kind :loop) (emit "~A:; rt_safepoint();" name))
      (emit "{")
      (let ((*labels* (cons lab *labels*)))
        (emit-body body))
      (emit "}")
      (when (eq kind :block) (emit "~A:;" name))
      (setf *stack* (append (reverse results) (nthcdr (length params) entry)))
      nil)))

(defun emit-if (bt then else)
  (multiple-value-bind (params results) (block-arity bt)
    (let* ((c (pop-val))
           (base (- (depth) (length params)))
           (name (new-label "L"))
           (lab (make-lab :name name :kind :if :arity results :base base :tries *tries*))
           (entry *stack*))
      (emit "if (~A) {" c)
      (let ((*labels* (cons lab *labels*)) (*stack* entry))
        (emit-body then))
      (emit "} else {")
      (let ((*labels* (cons lab *labels*)) (*stack* entry))
        (emit-body else))
      (emit "}")
      (emit "~A:;" name)
      (setf *stack* (append (reverse results) (nthcdr (length params) entry)))
      nil)))

(defun emit-try (bt catches body)
  (multiple-value-bind (params results) (block-arity bt)
    (let* ((base (- (depth) (length params)))
           (name (new-label "L"))
           (h (car (push (new-label "h") *handlers*)))
           (lab (make-lab :name name :kind :try :arity results :base base :tries *tries*))
           (entry *stack*)
           (outer-labels *labels*)
           (outer-tries *tries*))
      (emit "{ ~A.prev = rt_handler; rt_handler = &~A;" h h)
      (emit "if (RT_SETJMP(~A.jb) == 0) {" h)
      (let ((*labels* (cons lab *labels*)) (*tries* (cons h *tries*)) (*stack* entry))
        (unless (emit-body body)
          (emit "rt_handler = ~A.prev;" h)))
      (emit "goto ~A; } else {" name)
      ;; landed here from rt_throw, which set rt_handler to h.prev
      (emit "R e_ = rt_exn; rt_exn = 0;")
      (dolist (c catches)
        (let ((*stack* (nthcdr (length params) entry)) (*labels* outer-labels) (*tries* outer-tries))
          (ecase (first c)
            ((:catch :catch_ref)
             (let* ((tag (second c)) (label (third c))
                    (tparams (wtype-params (mtype (aref (wmod-tags *m*) tag)))))
               (emit "if (RT_EXN_TAG(e_) == ~D) {" tag)
               (loop for p in tparams for i from 0
                     do (emit "~A = RT_EXN_GET(e_, ~D, ~A);" (push-val (vclass p)) i (ctype (vclass p))))
               (when (eq (first c) :catch_ref) (emit "~A = e_;" (push-val :r)))
               (emit "~A }" (branch-code (nth-label label)))))
            (:catch_all (emit "~A" (branch-code (nth-label (second c)))))
            (:catch_all_ref
             (emit "~A = e_;" (push-val :r))
             (emit "~A" (branch-code (nth-label (second c))))))))
      (emit "rt_throw(e_); } }")
      (emit "~A:;" name)
      (setf *stack* (append (reverse results) (nthcdr (length params) entry)))
      nil)))

;;; ------------------------------------------------------------
;;; Functions
;;; ------------------------------------------------------------

(defun locals-set-in-try (body)
  "The indices of the locals that are set in the body of a try_table of BODY."
  (let ((set nil))
    (labels ((walk (body in-try)
               (dolist (i body)
                 (when (consp i)
                   (case (car i)
                     ((:local.set :local.tee) (when in-try (pushnew (second i) set)))
                     ((:block :loop) (walk (cddr i) in-try))
                     (:if (walk (third i) in-try) (walk (fourth i) in-try))
                     (:try_table (setf *has-try* t) (walk (cdddr i) t)))))))
      (walk body nil))
    set))

(defun function-prototype (i &optional volatile)
  (let* ((f (mfunc i)) (ty (func-type f))
         (classes (mapcar #'vclass (wtype-params ty)))
         (passing (if (wfunc-import f) (mapcar (constantly :reg) classes) (param-passing classes))))
    (format nil "~:[~;static inline ~]~A ~A~:[~;_i~](~{~A~^, ~})" *inline-copy* (c-result-type ty) (func-c-name i)
            *inline-copy*
            (or (loop for c in classes for p in passing for k from 0
                      when (eq p :reg)
                        collect (format nil "~A ~:[~;volatile ~]~A" (ctype c) (member k volatile) (local-name k)))
                '("void")))))

(defun emit-function (i)
  (let* ((f (mfunc i)) (ty (func-type f))
         (*func* f)
         (*local-classes* (mapcar #'vclass (append (wtype-params ty) (wfunc-locals f))))
         (*stack* nil) (*tries* nil) (*slots* (make-hash-table :test 'equal))
         (*label-counter* 0) (*has-try* nil) (*handlers* nil)
         (*results* (mapcar #'vclass (wtype-results ty)))
         (*multi-result* (and (> (length (wtype-results ty)) 1) (mr-type-of ty)))
         (volatile (locals-set-in-try (wfunc-body f)))
         (fname (new-label "F"))
         (code (let ((*out* (make-string-output-stream)))
                 (let ((*labels* (list (make-lab :name fname :kind :function :arity *results* :base 0 :tries nil))))
                   (unless (emit-body (wfunc-body f))
                     (emit "~A" (return-code))))
                 (emit "~A:; ~A" fname (let ((*stack* (reverse *results*))) (return-code)))
                 (get-output-stream-string *out*))))
    ;; (on one line: the name of a function of a shaken module, (:INSTALL
    ;; SYMBOL N), is printed across lines when SYMBOL is long, and
    ;; WITHOUT-FIRST-LINE takes away the first line only)
    (emit "/* ~A */" (map 'string (lambda (c) (cond ((member c '(#\/ #\*)) #\_)
                                                     ((< (char-code c) 32) #\Space)
                                                     (t c)))
                          (or (wfunc-name f) "")))
    (emit "~A {" (function-prototype i volatile))
    (let* ((nparams (length (wtype-params ty)))
           (classes (subseq *local-classes* 0 nparams)))
      ;; the parameters passed in rt_xargs, first
      (loop for c in classes for p in (param-passing classes) for k from 0
            unless (eq p :reg)
              do (emit "~:[~;volatile ~]~A ~A = ~A;" (member k volatile) (ctype c) (local-name k) (xarg-load c p)))
      (loop for c in (nthcdr nparams *local-classes*) for k from nparams
            do (emit "~:[~;volatile ~]~A ~A = ~:[0~;{0}~];" (member k volatile) (ctype c) (local-name k) (eq c :v))))
    (let ((decls nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k decls)) *slots*)
      (setf decls (sort decls (lambda (x y) (< (car x) (car y)))))
      (dolist (d decls)
        (emit "~A s~D~(~A~);" (ctype (cdr d)) (car d) (cdr d))))
    (dolist (h *handlers*) (emit "RtHandler ~A;" h))
    (emit "rt_safepoint();")
    (let ((replacement (cdr (assoc i *binding-functions*))))
      (if replacement (emit "~A" replacement) (write-string code *out*)))
    (emit "}")))

;;; ------------------------------------------------------------
;;; The module
;;; ------------------------------------------------------------

(defun global-c-names ()
  (let* ((gs (wmod-globals *m*)) (v (make-array (length gs))) (nref 0)
         (roots (when *symbol-type*
                  (mapcar (lambda (name) (export-index name 3)) '("dyn" "mv_buf" "native_hash_key")))))
    (dotimes (i (length gs))
      (let ((slot (position i roots)))
        (setf (aref v i)
              (cond (slot (format nil "rt_local_roots[~D]" slot))
                    ((eq (vclass (first (aref gs i))) :r)
                     (prog1 (format nil "rt_gr[~D]" nref) (incf nref)))
                    (t (scalar-global-name i))))))
    (values v nref)))

(defun scalar-global-name (i)
  "The C variable of the global I (not a reference).  With *STABLE*, those of
each thread (*TLS-NUMBERS*) are named after their exports: a part names
them, and a thread-local variable cannot be an alias (aliases.ld)."
  (if (and *stable* (member i *tls-numbers*))
      (format nil "gt_~A" (c-ident (first (find-if (lambda (e) (and (= (second e) 3) (= (third e) i)))
                                                   (wmod-exports *m*)))))
      (format nil "g~D" i)))

(defun export-index (name kind)
  (third (find-if (lambda (e) (and (string= (first e) name) (= (second e) kind))) (wmod-exports *m*))))

(defun write-c-module (m dir)
  "Writes the C translation of the module M into the directory DIR: module.h,
init.c, globals-K.c, part-K.c and cold-K.c."
  (let* ((*m* m) (*inline-funcs* (make-hash-table))
         (*integer-box-type* (let ((g (export-index "native_integer_box" 3)))
                               (when g (third (first (aref (wmod-globals m) g))))))
         (*symbol-type* (when (export-index "native_bind" 0)
                          (third (first (aref (wmod-globals m) (export-index "nil_symbol" 3))))))
         (*binding-functions* (list (cons (export-index "native_bind" 0) "rt_bind(l0, l1);")
                                    (cons (export-index "native_unbind" 0) "rt_unbind(l0);")))
         (*tls-numbers* (mapcar (lambda (n) (export-index n 3))
                                '("poll_count" "mv_count" "ih_next" "native_hash_value" "native_acc_bits"))))
    (assign-tids)
    (compute-layouts)
    (when *integer-box-type*
      (let ((type (mtype *integer-box-type*)))
        (unless (and (eq (wtype-kind type) :struct)
                     (equal (wtype-fields type) '((:i64 nil)))
                     (null (wtype-super type))
                     (= (field-offset *integer-box-type* 0) 8))
          (error "native_integer_box must identify an immutable single-i64 structure"))))
    ;; (the value field of a symbol, where clysm-rt.h binds: RT_SYM_VALUE)
    (when (and *symbol-type* (/= (field-offset *symbol-type* 2) 24))
      (error "the value of a symbol is at ~D, not at RT_SYM_VALUE (24)" (field-offset *symbol-type* 2)))
    (multiple-value-bind (gexprs nref) (global-c-names)
      (let ((*global-exprs* gexprs))
        (ensure-directories-exist dir)
        (loop for i from (wmod-nimported-funcs m) below (length (wmod-funcs m))
              when (inline-candidate-p i) do (setf (gethash i *inline-funcs*) t))
        ;; (with *STABLE*, the header of everything is index.h, which init.c
        ;; and the globals' files include, and module.h has only what does
        ;; not depend on the numbers: write-stable-parts)
        (when *stable*
          (with-open-file (*out* (merge-pathnames "module.h" dir) :direction :output :if-exists :supersede)
            (write-stable-header)))
        (with-open-file (*out* (merge-pathnames (if *stable* "index.h" "module.h") dir)
                               :direction :output :if-exists :supersede)
          (write-header nref)
          ;; the inline copies of the small functions
          (let ((is (sort (loop for i being the hash-keys of *inline-funcs* collect i) #'<))
                (*inline-copy* t))
            (dolist (i is) (emit "~A;" (function-prototype i)))
            (dolist (i is) (emit-function i))))
        (with-open-file (*out* (merge-pathnames "init.c" dir) :direction :output :if-exists :supersede)
          (write-init nref))
        (if *stable*
            (let ((globals (make-c-files dir "globals" *part-bytes* "index.h"))
                  (cold (make-c-files dir "globals-cold" *cold-file-bytes* "index.h")))
              (unwind-protect (write-globals globals cold)
                (c-files-close globals)
                (c-files-close cold))
              (write-stable-parts dir))
            (let ((globals (make-c-files dir "globals" *part-bytes*))
                  (parts (make-c-files dir "part" *part-bytes*))
                  (cold (make-c-files dir "cold" *cold-file-bytes*)))
              (unwind-protect
                   (progn
                     (write-globals globals cold)
                     (loop for i from (wmod-nimported-funcs m) below (length (wmod-funcs m))
                           do (let ((code (with-output-to-string (*out*) (emit-function i))))
                                (c-files-write (if (cold-code-p code) cold parts) code))))
                (c-files-close globals)
                (c-files-close parts)
                (c-files-close cold))))))))

;;; The C files of the functions.  A C compiler takes time and memory that
;;; grow with the size of a file, and the files are compiled in parallel:
;;; the functions are put in files of about *PART-BYTES* characters, in
;;; order (part-K.c), so that no file is much larger than the others.
;;; The code that runs once gains little from optimization and takes the
;;; compiler long: native/build.sh compiles the initializers of the
;;; globals (globals-K.c) and cold-K.c at -O0.  The cold files have the
;;; pieces of the initializers that are cut into functions (constants of
;;; thousands of elements) and the huge functions without loops (those of
;;; a saved image that fill its arrays), so that a part has none of them.

(defparameter *part-bytes* 2000000 "The size of a part-K.c (characters)")
(defparameter *cold-file-bytes* 6000000 "The size of a cold-K.c")
(defparameter *cold-function-bytes* 1000000
  "A function without loops and tail calls of at least this size goes to a cold file")

(defun cold-code-p (code)
  (and (>= (length code) *cold-function-bytes*)
       (not (search ":; rt_safepoint();" code))   ; the head of a loop (emit-block)
       (not (search *musttail* code))))

(defstruct (c-files (:constructor make-c-files (dir prefix limit &optional (header "module.h"))))
  dir prefix limit header (stream nil) (size 0) (count 0))

(defun c-files-close (files)
  (when (c-files-stream files)
    (close (c-files-stream files))
    (setf (c-files-stream files) nil)))

(defun c-files-write (files code)
  "Writes CODE into the current file of FILES, or into a new one when the
current one would be larger than its limit."
  (when (and (c-files-stream files)
             (> (+ (c-files-size files) (length code)) (c-files-limit files)))
    (c-files-close files))
  (unless (c-files-stream files)
    (setf (c-files-stream files)
          (open (merge-pathnames (format nil "~A-~D.c" (c-files-prefix files) (c-files-count files))
                                 (c-files-dir files))
                :direction :output :if-exists :supersede)
          (c-files-size files) 0)
    (incf (c-files-count files))
    (format (c-files-stream files) "#include \"~A\"~%" (c-files-header files)))
  (write-string code (c-files-stream files))
  (incf (c-files-size files) (length code)))

(defun write-header (nref)
  (emit "#include \"clysm-rt.h\"")
  (emit "#define RT_NREF_GLOBALS ~D" nref)
  ;; the result structs of the functions of several results
  (loop for ty across (wmod-types *m*) for i from 0
        when (and (eq (wtype-kind ty) :func) (> (length (wtype-results ty)) 1))
          do (emit "~A" (mr-typedef i (mr-type i))))
  (loop for g across (wmod-globals *m*) for i from 0
        unless (eq (vclass (first g)) :r)
          do (emit "extern ~:[~;_Thread_local ~]~A ~A;" (member i *tls-numbers*) (ctype (vclass (first g)))
                   (scalar-global-name i)))
  (emit "#define RT_STR1(x) #x")
  (emit "#define RT_STR(x) RT_STR1(x)")
  (emit "#define RT_ASM_PREFIX RT_STR(__USER_LABEL_PREFIX__)")
  (loop for i from 0 below (length (wmod-funcs *m*))
        for f = (mfunc i)
        do (if (and (wfunc-import f) (c-import-p f))
               (emit-c-import f)
               (emit "~A;" (function-prototype i)))))

(defconstant +globals-per-function+ 200)

(defconstant +init-lines-per-function+ 20000)

(defun write-globals (files cold)
  "The initializers of the globals, in order: a function of each 200 globals
(init_globals_C), written into FILES; the pieces of a long one, into COLD."
  (let* ((gs (wmod-globals *m*)) (n (length gs)) (chunks (ceiling n +globals-per-function+)))
    (dotimes (c chunks)
      (let ((*func* (make-wfunc :index -1 :locals nil :body nil))
            (*local-classes* nil) (*tries* nil) (*has-try* nil) (*handlers* nil)
            (*slots* (make-hash-table :test 'equal)) (*label-counter* 0) (*results* nil)
            (*multi-result* nil) (*slot-arrays* t))
        (let ((code (with-output-to-string (*out*)
                      (loop for i from (* c +globals-per-function+)
                              below (min n (* (1+ c) +globals-per-function+))
                            for g = (aref gs i)
                            do (let ((*stack* nil) (*labels* nil))
                                 (emit-body (third g))
                                 (emit "~A = ~A;" (aref *global-exprs* i) (pop-val))))))
              (sizes nil))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (let ((e (assoc (cdr k) sizes)))
                       (if e (setf (cdr e) (max (cdr e) (1+ (car k))))
                           (push (cons (cdr k) (1+ (car k))) sizes))))
                   *slots*)
          ;; a long initializer (a constant list of many thousand elements)
          ;; is cut into functions of its own, which a C compiler takes in
          ;; time and memory linear in the size; they share the arrays of
          ;; the slots, and are spread over cold files
          (let* ((pieces (split-statements code +init-lines-per-function+))
                 (params (or (loop for (class) in sizes
                                   collect (format nil "~A *S~(~A~)" (ctype class) class))
                             '("void"))))
            (when (rest pieces)
              (loop for piece in pieces for j from 0
                    do (c-files-write cold (with-output-to-string (*out*)
                                             (emit "void init_globals_~D_~D(~{~A~^, ~}) {" c j params)
                                             (write-string piece *out*)
                                             (emit "}")))))
            (c-files-write
             files
             (with-output-to-string (*out*)
               (when (rest pieces)
                 (dotimes (j (length pieces))
                   (emit "void init_globals_~D_~D(~{~A~^, ~});" c j params)))
               (emit "void init_globals_~D(void) {" c)
               ;; (the arrays are on the stack, which the collector scans)
               (loop for (class . size) in sizes
                     do (emit "~A S~(~A~)[~D];" (ctype class) class size))
               (if (rest pieces)
                   (loop for j below (length pieces)
                         do (emit "init_globals_~D_~D(~{S~(~A~)~^, ~});" c j (mapcar #'car sizes)))
                   (write-string code *out*))
               (emit "}")))))))))

(defun split-statements (code limit)
  "CODE (lines of C statements) in pieces of about LIMIT lines, each cut
where no block is open (outside braces and strings)."
  (let ((pieces nil) (start 0) (depth 0) (lines 0) (in-string nil) (escape nil))
    (dotimes (i (length code))
      (let ((ch (char code i)))
        (cond (escape (setf escape nil))
              (in-string (case ch (#\\ (setf escape t)) (#\" (setf in-string nil))))
              (t (case ch
                   (#\" (setf in-string t))
                   (#\{ (incf depth))
                   (#\} (decf depth))
                   (#\Newline
                    (incf lines)
                    (when (and (zerop depth) (>= lines limit))
                      (push (subseq code start (1+ i)) pieces)
                      (setf start (1+ i) lines 0))))))))
    (when (< start (length code)) (push (subseq code start) pieces))
    (or (nreverse pieces) (list code))))

(defun write-init (nref)
  (emit "#include \"~:[module~;index~].h\"" *stable*)
  (emit "R rt_gr[~D];" (max nref 1))
  (emit "const u32 rt_nref_globals = ~D;" nref)
  (loop for g across (wmod-globals *m*) for i from 0
        unless (eq (vclass (first g)) :r)
          do (emit "~:[~;_Thread_local ~]~A ~A;" (member i *tls-numbers*) (ctype (vclass (first g)))
                   (scalar-global-name i)))
  (emit "void rt_worker_globals(void) {")
  (when *symbol-type*
    (let* ((dyn (third (first (aref (wmod-globals *m*) (export-index "dyn" 3)))))
           (vec (third (first (aref (wmod-globals *m*) (export-index "mv_buf" 3)))))
           (vt (car (aref *tids* vec)))
           (mv-size (second (first (third (aref (wmod-globals *m*) (export-index "mv_buf" 3)))))))
      (emit "R st = rt_alloc_array(~D, 64, sizeof(R));" vt)
      (emit "R dyn = rt_local_roots[0] = rt_alloc(~D, ~D);" (car (aref *tids* dyn)) (aref *struct-sizes* dyn))
      (emit "RT_FLD(R, dyn, 16) = st;")
      (emit "rt_local_roots[1] = rt_alloc_array(~D, ~D, sizeof(R));" vt mv-size)
      (dolist (name '("native_exit_tag" "native_exit_value"))
        (emit "rt_bind(~A, 0);" (aref *global-exprs* (export-index name 3))))))
  (emit "}")
  ;; weak definitions of the imports: those the runtime does not define trap
  (loop for f across (wmod-funcs *m*) for i from 0
        when (and (wfunc-import f) (not (c-import-p f)))
          do (let ((ty (func-type f)))
               (emit "__attribute__((weak)) ~A { rt_host_error(~D); ~A}"
                     (function-prototype i) i
                     (if (wtype-results ty)
                         (if (> (length (wtype-results ty)) 1)
                             (format nil "~A r_ = {0}; return r_; " (mr-type-of ty))
                             "return 0; ")
                         ""))))
  ;; what a host function that the runtime has not does: signals an error
  ;; (runtime/native.lisp) when the module has the Lisp function for it
  (emit "static const char *const import_names[~D] = {~{\"~A\"~^, ~}};" (max 1 (wmod-nimported-funcs *m*))
        (or (loop for i below (wmod-nimported-funcs *m*)
                  collect (let ((f (mfunc i))) (format nil "~A.~A" (car (wfunc-import f)) (cdr (wfunc-import f)))))
            '("")))
  (emit "const char *rt_import_name(u32 k) { return k < ~D ? import_names[k] : \"?\"; }" (wmod-nimported-funcs *m*))
  ;; (the Lisp of the callbacks of C, native_callback: runtime/native.lisp)
  (let ((e (export-index "native_callback" 0)))
    (emit "void rt_lisp_callback(u64 f, u64 frame) { ~:[rt_missing_import(\"native_callback\");~;~:*(void)~A(f, frame);~] }"
          (and e (func-c-name e))))
  (let ((e (export-index "native_host_error" 0)))
    (emit "void rt_host_error(u32 k) { ~@[~A(k); ~]rt_missing_import(rt_import_name(k)); }"
          (and e (func-c-name e))))
  ;; the type descriptors for the collector: per TID, the kind, size, and
  ;; the offsets of the traced fields (structs) or whether the elements are
  ;; traced (arrays)
  (let ((desc (make-array *ntids* :initial-element nil)) (offsets nil) (noff 0))
    (loop for ty across (wmod-types *m*) for i from 0
          for tids = (aref *tids* i)
          when tids
            do (setf (aref desc (car tids))
                     (ecase (wtype-kind ty)
                       (:struct
                        (let ((offs (loop for fld in (wtype-fields ty) for k from 0
                                          when (traced-storage-p (first fld))
                                            collect (aref (aref *layouts* i) k))))
                          (prog1 (list 1 (aref *struct-sizes* i) noff (length offs))
                            (setf offsets (append (reverse offs) offsets))
                            (incf noff (length offs)))))
                       (:array
                        (let ((st (first (first (wtype-fields ty)))))
                          (list 2 (storage-size st) (if (traced-storage-p st) 1 0) 0))))))
    (emit "const u32 rt_ntids = ~D;" *ntids*)
    (emit "const RtTypeDesc rt_types[~D] = {" *ntids*)
    (loop for d across desc
          do (emit "{~{~D~^, ~}}," (or d '(0 0 0 0))))
    (emit "};")
    (emit "const u16 rt_field_offsets[~D] = {~{~D~^,~}};" (max 1 noff) (or (reverse offsets) '(0))))
  ;; data segments
  (let ((datas (wmod-datas *m*)))
    (loop for d across datas for k from 0
          do (emit "static const u8 data~D[~D] = {~{~D~^,~}};" k (max 1 (length (third d)))
                   (or (coerce (third d) 'list) '(0))))
    (emit "const u8 *const rt_data[~D] = {~{data~D~^, ~}};" (max 1 (length datas))
          (or (loop for k below (length datas) collect k) '(0)))
    (emit "u32 rt_data_len[~D] = {~{~D~^, ~}};" (max 1 (length datas))
          (or (map 'list (lambda (d) (length (third d))) datas) '(0))))
  ;; the table of functions
  (let* ((table (first (wmod-tables *m*)))
         (size (if table (first (second table)) 0))
         (entries (make-array size :initial-element "0")))
    (dolist (e (wmod-elems *m*))
      (when (eq (first e) :active)
        (let ((off (second (first (third e)))))
          (loop for item in (fifth e) for k from off
                do (setf (aref entries k)
                         (let ((ins (first item)))
                           (if (eq (car ins) :ref.func)
                               (format nil "(R)&~A" (func-c-name (second ins)))
                               "0")))))))
    (emit "R rt_table[~D] = {~{~A~^,~%~}};" (max 1 size) (or (coerce entries 'list) '("0")))
    (emit "const u32 rt_table_size = ~D;" size))
  ;; memory
  (emit "const u32 rt_mem_initial_pages = ~D;" (if (wmod-memory *m*) (first (wmod-memory *m*)) 0))
  ;; the globals' initializers (globals-K.c)
  (let ((chunks (ceiling (length (wmod-globals *m*)) +globals-per-function+)))
    (dotimes (c chunks) (emit "void init_globals_~D(void);" c))
    (emit "void rt_init_globals(void) {")
    (dotimes (c chunks) (emit "init_globals_~D();" c))
    (emit "}"))
  ;; the entry points
  (let ((start (wmod-start *m*)) (main (export-index "_start" 0)))
    (emit "void rt_run_start(void) {")
    (when start (emit "~A();" (func-c-name start)))
    (when main (emit "~A();" (func-c-name main)))
    (emit "}")))

(defun translate-file (wasm dir &key (part-bytes *part-bytes*) stable)
  (let ((*part-bytes* part-bytes) (*stable* stable))
    (write-c-module (read-module-file wasm) (pathname dir))))

;;; ------------------------------------------------------------
;;; Parts that do not depend on the numbers (*STABLE*)
;;; ------------------------------------------------------------
;;;
;;; A small change of a program (a function of the application) moves the
;;; numbers of most functions and globals, so that every part-K.c would
;;; change, and native/build.sh would compile all of them again.  With
;;; *STABLE*, a part names what it uses by numbers of its own: its functions
;;; and those it calls are pXXX_fK, the globals pXXX_gK, the elements of
;;; rt_gr pXXX_rK, the result structs MRLK, the inline copies inlK, where
;;; XXX is the hash of its text.  Its text is then that of its functions
;;; alone, and the same after a change elsewhere, and native/build.sh takes
;;; its object file from the cache.  aliases.ld, given to the linker, says
;;; what each name is (pXXX_f3 = pYYY_f0, w123 = pYYY_f0, pXXX_r5 = rt_gr +
;;; 800...): the code is the same as with the numbers, no indirection.
;;; module.h has only what does not depend on the numbers (the runtime's
;;; header, the imports); index.h, the header of everything, is for init.c
;;; and the globals' files (globals-K.c, globals-cold-K.c), which are not
;;; cached.  The functions are put into parts where their contents say
;;; (CHUNKER-ADD), so that the parts after a changed function are cut as
;;; before.  (GNU ld and LLD read such a script; native/build.sh uses this
;;; on Linux only.)

(defvar *module-mr-types* nil
  "The type indices whose result struct (MRn) is in module.h: those of the imports")

(defun write-stable-header ()
  (emit "#include \"clysm-rt.h\"")
  (setf *module-mr-types*
        (loop for i below (wmod-nimported-funcs *m*)
              for ti = (wfunc-type-index (mfunc i))
              when (> (length (wtype-results (mtype ti))) 1) collect ti))
  (dolist (ti (remove-duplicates *module-mr-types*))
    (emit "~A" (mr-typedef ti (mr-type ti))))
  (dolist (i *tls-numbers*)
    (when i
      (emit "extern _Thread_local ~A ~A;" (ctype (vclass (first (aref (wmod-globals *m*) i))))
            (scalar-global-name i))))
  (emit "#define RT_STR1(x) #x")
  (emit "#define RT_STR(x) RT_STR1(x)")
  (emit "#define RT_ASM_PREFIX RT_STR(__USER_LABEL_PREFIX__)")
  (loop for i below (wmod-nimported-funcs *m*)
        for f = (mfunc i)
        do (if (c-import-p f)
               (emit-c-import f)
               (emit "~A;" (function-prototype i)))))

;;; The references in the C of a function: wN (a function), wN_i (its
;;; inline copy), gN (a global), rt_gr[N] (a global reference), MRN (a
;;; result struct)

(defun ident-char-p (c) (or (alphanumericp c) (char= c #\_)))

(defun digits-end (code p)
  (loop while (and (< p (length code)) (digit-char-p (char code p))) do (incf p))
  p)

(defun ref-at (code p)
  "The kind, the number and the end of the reference at P in CODE, or NIL."
  (let ((len (length code)))
    (flet ((num (s e) (parse-integer code :start s :end e))
           (boundary (e) (or (= e len) (not (ident-char-p (char code e))))))
      (case (char code p)
        (#\w (let ((e (digits-end code (1+ p))))
               (when (> e (1+ p))
                 (cond ((and (<= (+ e 2) len) (string= "_i" code :start2 e :end2 (+ e 2)) (boundary (+ e 2)))
                        (values :inline (num (1+ p) e) (+ e 2)))
                       ((boundary e) (values :func (num (1+ p) e) e))))))
        (#\g (let ((e (digits-end code (1+ p))))
               (when (and (> e (1+ p)) (boundary e))
                 (values :global (num (1+ p) e) e))))
        (#\M (when (and (< (1+ p) len) (char= (char code (1+ p)) #\R))
               (let ((e (digits-end code (+ p 2))))
                 (when (and (> e (+ p 2)) (boundary e))
                   (values :mr (num (+ p 2) e) e)))))
        (#\r (when (and (<= (+ p 6) len) (string= "rt_gr[" code :start2 p :end2 (+ p 6)))
               (let ((e (digits-end code (+ p 6))))
                 (when (and (> e (+ p 6)) (< e len) (char= (char code e) #\]))
                   (values :ref (num (+ p 6) e) (1+ e))))))))))

(defun scan-refs (code fn)
  "Calls FN with the kind, the number, the start and the end of each
reference in CODE, in order."
  (let ((len (length code)) (p 0))
    (loop while (< p len)
          do (let ((c (char code p)))
               (if (and (member c '(#\w #\g #\M #\r))
                        (or (= p 0) (not (ident-char-p (char code (1- p))))))
                   (multiple-value-bind (kind n end) (ref-at code p)
                     (cond (kind (funcall fn kind n p end) (setf p end))
                           (t (incf p))))
                   (incf p))))))

(defun normalized-hash (code)
  "A hash of CODE without the numbers of its references."
  (let ((h 0) (start 0))
    (flet ((mix (s e) (setf h (logand (+ (* h 31) (sxhash (subseq code s e))) most-positive-fixnum))))
      (scan-refs code (lambda (kind n s e)
                        (declare (ignore n e))
                        (mix start s)
                        (setf h (logand (+ (* h 31) (sxhash kind)) most-positive-fixnum))
                        (setf start e)))
      (mix start (length code)))
    h))

(defun without-first-line (code)
  "CODE without its first line (the comment with the function's name, whose
numbers change)."
  (subseq code (1+ (position #\Newline code))))

;;; The parts: functions are added in order; a part ends after a function
;;; whose hash says so (about once every TARGET characters), or when it is
;;; three times as large, never before a quarter of it

(defstruct (chunker (:constructor make-chunker (kind target)))
  kind target (items nil) (size 0) (count 0))

(defun chunker-add (ch i code parts)
  (push (cons i code) (chunker-items ch))
  (incf (chunker-size ch) (length code))
  (let ((target (chunker-target ch)) (size (chunker-size ch)))
    (when (and (>= size (floor target 4))
               (or (>= size (* 3 target))
                   (< (mod (normalized-hash code) 1000000)
                      (floor (* 1000000 (length code)) target))))
      (chunker-flush ch parts))))

(defun chunker-flush (ch parts)
  (when (chunker-items ch)
    (funcall parts (chunker-kind ch) (chunker-count ch) (reverse (chunker-items ch)))
    (incf (chunker-count ch))
    (setf (chunker-items ch) nil (chunker-size ch) 0)))

(defun write-stable-parts (dir)
  (let ((defs (make-hash-table))        ; function -> the name of its definition
        (aliases nil)                   ; (name kind number), of every part
        (seen (make-hash-table :test 'equal))
        (inline-texts (make-hash-table))
        (names nil))
    (labels ((inline-text (i)
               (or (gethash i inline-texts)
                   (setf (gethash i inline-texts)
                         (let ((*inline-copy* t))
                           (without-first-line (with-output-to-string (*out*) (emit-function i)))))))
             (part (kind k items)
               (multiple-value-bind (text locals) (stable-part-text items #'inline-text)
                 (let* ((salt 0)
                        (hash (loop (let ((h (part-hash text)))
                                      (unless (gethash h seen) (return h))
                                      (setf text (format nil "~A/* ~D */~%" text (incf salt))))))
                        (prefix (format nil "p~A" hash)))
                   (setf (gethash hash seen) t)
                   (with-open-file (out (merge-pathnames (format nil "~A-~D.c" kind k) dir)
                                        :direction :output :if-exists :supersede)
                     (write-string (replace-all text "@P@" prefix) out))
                   (loop for (i) in items
                         do (setf (gethash i defs) (format nil "~A_f~D" prefix (gethash (cons :func i) locals))))
                   (maphash (lambda (key k)
                              (destructuring-bind (kind . n) key
                                (when (and (member kind '(:func :global :ref))
                                           (not (and (eq kind :func) (find n items :key #'car))))
                                  (push (list (format nil "~A_~(~A~)~D" prefix
                                                      (ecase kind (:func "f") (:global "g") (:ref "r")) k)
                                              kind n)
                                        aliases))))
                            locals)))))
      (let ((normal (make-chunker "part" *part-bytes*))
            (cold (make-chunker "cold" *cold-file-bytes*)))
        (loop for i from (wmod-nimported-funcs *m*) below (length (wmod-funcs *m*))
              do (let ((code (with-output-to-string (*out*) (emit-function i))))
                   (push (cons i (subseq code 0 (position #\Newline code))) names)
                   (setf code (without-first-line code))
                   (chunker-add (if (cold-code-p code) cold normal) i code #'part)))
        (chunker-flush normal #'part)
        (chunker-flush cold #'part)))
    (with-open-file (out (merge-pathnames "aliases.ld" dir) :direction :output :if-exists :supersede)
      (format out "/* what the names of the parts are (native/wasm-c.lisp, write-stable-parts) */~%")
      ;; Assignments inside an output section preserve relocations for
      ;; addresses such as rt_gr + offset in a PIE's static pointer tables.
      (format out "SECTIONS { .clysm_aliases : {~%")
      (loop for i from (wmod-nimported-funcs *m*) below (length (wmod-funcs *m*))
            do (format out "w~D = ~A;~%" i (gethash i defs)))
      (loop for (name kind n) in (nreverse aliases)
            do (ecase kind
                 (:func (format out "~A = ~A;~%" name (gethash n defs)))
                 (:global (format out "~A = ~A;~%" name (scalar-global-name n)))
                 (:ref (format out "~A = rt_gr + ~D;~%" name (* 8 n)))))
      (format out "} } INSERT AFTER .bss;~%"))
    (with-open-file (out (merge-pathnames "names.txt" dir) :direction :output :if-exists :supersede)
      (loop for (i . comment) in (nreverse names)
            do (format out "w~D ~A ~A~%" i (gethash i defs) comment)))))

(defun part-hash (text)
  (let ((d (sb-md5:md5sum-string text :external-format :utf-8)))
    (format nil "~(~{~2,'0x~}~)" (coerce (subseq d 0 8) 'list))))

(defun replace-all (text old new)
  (with-output-to-string (out)
    (loop with start = 0
          for p = (search old text :start2 start)
          do (write-string text out :start start :end (or p (length text)))
             (if p
                 (progn (write-string new out) (setf start (+ p (length old))))
                 (return)))))

(defun stable-part-text (items inline-text)
  "The text of the part of the functions ITEMS ((index . code)...), with @P@
for its prefix, and the table of its local numbers ((kind . number) ->
local number)."
  (let ((locals (make-hash-table :test 'equal))
        (counts (make-hash-table))
        (inlines nil) (pending nil))
    (labels ((local (kind n)
               (let ((key (cons kind n)))
                 (or (gethash key locals)
                     (progn
                       (when (eq kind :inline) (push n pending) (push n inlines))
                       (setf (gethash key locals)
                             (prog1 (gethash kind counts 0) (incf (gethash kind counts 0))))))))
             (register (code)
               (scan-refs code (lambda (kind n s e) (declare (ignore s e))
                                 (unless (and (eq kind :mr) (member n *module-mr-types*))
                                   (local kind n)))))
             (rename (code out)
               (let ((start 0))
                 (scan-refs code
                            (lambda (kind n s e)
                              (write-string code out :start start :end s)
                              (setf start e)
                              (if (and (eq kind :mr) (member n *module-mr-types*))
                                  (write-string code out :start s :end e)
                                  (let ((k (gethash (cons kind n) locals)))
                                    (ecase kind
                                      (:func (format out "@P@_f~D" k))
                                      (:inline (format out "inl~D" k))
                                      (:global (format out "@P@_g~D" k))
                                      (:ref (format out "@P@_r~D" k))
                                      (:mr (format out "MRL~D" k)))))))
                 (write-string code out :start start))))
      (loop for (i) in items do (local :func i))
      (loop for (nil . code) in items do (register code))
      (loop while pending do (register (funcall inline-text (pop pending))))
      (setf inlines (nreverse inlines))
      ;; the prototypes: the functions' own, and those of the inline copies
      (let* ((funcs (sort (loop for key being the hash-keys of locals using (hash-value k)
                                when (eq (car key) :func) collect (cons k (cdr key)))
                          #'< :key #'car))
             (protos (loop for (nil . i) in funcs collect (function-prototype i)))
             (inline-protos (let ((*inline-copy* t)) (mapcar #'function-prototype inlines))))
        (mapc #'register protos)
        (mapc #'register inline-protos)
        (values
         (with-output-to-string (out)
           (format out "#include \"module.h\"~%")
           (let ((mrs nil) (globals nil) (refs nil))
             (maphash (lambda (key k)
                        (case (car key)
                          (:mr (push (cons k (cdr key)) mrs))
                          (:global (push (cons k (cdr key)) globals))
                          (:ref (push k refs))))
                      locals)
             (loop for (k . ti) in (sort mrs #'< :key #'car)
                   do (format out "~A~%" (mr-typedef ti (format nil "MRL~D" k))))
             (loop for (k . n) in (sort globals #'< :key #'car)
                   do (format out "extern ~A @P@_g~D;~%" (ctype (vclass (first (aref (wmod-globals *m*) n)))) k))
             (loop for k in (sort refs #'<)
                   do (format out "extern R @P@_r~D;~%" k)))
           (dolist (p protos) (rename p out) (format out ";~%"))
           (dolist (p inline-protos) (rename p out) (format out ";~%"))
           (dolist (i inlines) (rename (funcall inline-text i) out))
           (loop for (nil . code) in items do (rename code out)))
         locals)))))
