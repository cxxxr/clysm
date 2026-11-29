;;;; numbers.lisp — the numeric tower
;;;;
;;;; fixnum (i31), bignum (sign + base 2^32 magnitude digits), ratio,
;;;; single-float (f32), double-float (f64), complex.

(defconstant most-positive-fixnum 536870911)
(defconstant most-negative-fixnum -536870912)

;;; ------------------------------------------------------------
;;; type predicates
;;; ------------------------------------------------------------

(defun bignump (x) (%bignump x))
(defun integerp (x) (or (fixnump x) (%bignump x)))
(defun %integerp (x) (%integerp x))
(defun rationalp (x) (or (fixnump x) (%bignump x) (%ratiop x)))
(defun floatp (x) (or (%double-float-p x) (%single-float-p x)))
(defun realp (x) (or (fixnump x) (%bignump x) (%ratiop x) (%double-float-p x) (%single-float-p x)))
(defun numberp (x) (or (realp x) (%complexp x)))
(defun complexp (x) (%complexp x))
(defun ratiop (x) (%ratiop x))
(defun single-float-p (x) (%single-float-p x))
(defun double-float-p (x) (%double-float-p x))

(defun %check-number (x) (if (numberp x) x (%type-error x 'number)))
(defun %check-real (x) (if (realp x) x (%type-error x 'real)))
(defun %check-integer (x) (if (integerp x) x (%type-error x 'integer)))

;;; ------------------------------------------------------------
;;; magnitudes: limbs arrays of base 2^32 digits, little endian (Lisp code
;;; does not read the digits: they are not all fixnums)
;;; ------------------------------------------------------------
;;;
;;; The kernels are Wasm helpers (src/prims.lisp): %MAKE-INTEGER (sign and
;;; magnitude to a fixnum, an integer within 64 bits or a bignum), %INT-MAG,
;;; %INT-SIGN, %MAG-CMP, %INT-ADD-BIG, %INT-SUB-BIG, %INT-MUL-BIG,
;;; %INT-LOGOP-BIG, %MAG-SHL, %MAG-SHR, %MAG-BITLEN, %MAG-POPCOUNT, %MAG-CTZ.
;;; Integers within 64 bits never reach the functions below from the
;;; arithmetic operators: the generic helpers compute them in i64.

(defun %mag-length (m)
  ;; length without leading zero digits
  (%mag-len m))

(defun %mag-add (a b) (%mag-add-fast a b))

(defun %mag-sub (a b) (%mag-sub-fast a b))

(defun %mag-mul (a b) (%mag-mul-fast a b))

(defun %karatsuba-mul (a b)
  "A * B for integers of many digits (called by the product helper): with
B^K the digit base to half the digits, A = A1 B^K + A0 and B = B1 B^K + B0,
three products of halves, A1 B1, A0 B0 and (A1 + A0)(B1 + B0)."
  (let* ((sq (eq a b))
         (neg (not (eq (%int-minusp a) (%int-minusp b))))
         (a (if (%int-minusp a) (- a) a)) (b (if (%int-minusp b) (- b) b))
         (ma (%int-mag a)) (mb (%int-mag b))
         (la (%mag-length ma)) (lb (%mag-length mb))
         (k (%fxtruncate (%fx+ (if (%fx> la lb) la lb) 1) 2))
         (sh (%fx* k 32)))
    (flet ((lo (m l) (if (%fx<= l k) (%make-integer 0 m) (%make-integer 0 (%limbs-prefix m k))))
           (hi (m l) (if (%fx<= l k) 0 (%make-integer 0 (%mag-shr m sh)))))
      (let* ((a0 (lo ma la)) (a1 (hi ma la)) (b0 (lo mb lb)) (b1 (hi mb lb))
             (p (cond (sq (let* ((z2 (* a1 a1)) (z0 (* a0 a0)) (m (+ a1 a0))
                                 (z1 (- (* m m) z2 z0)))
                            (+ (ash z2 (%fx* 2 sh)) (ash z1 sh) z0)))
                      ((eql a1 0) (+ (ash (* a b1) sh) (* a b0)))
                      ((eql b1 0) (+ (ash (* a1 b) sh) (* a0 b)))
                      (t (let* ((z2 (* a1 b1)) (z0 (* a0 b0))
                                (z1 (- (* (+ a1 a0) (+ b1 b0)) z2 z0)))
                           (+ (ash z2 (%fx* 2 sh)) (ash z1 sh) z0))))))
        (if neg (- p) p)))))

(defun %mag-divmod (u v)
  "Returns (values quotient-mag remainder-mag)."
  (let ((n (%mag-length v)) (m0 (%mag-length u)))
    (cond ((%fx= n 0) (error 'division-by-zero :operation 'truncate :operands nil))
          ((%fx< m0 n) (values (%make-limbs 0) u))
          ((%fx= n 1)
           (multiple-value-bind (q r) (%mag-divmod-small u v)
             (values q (%int-mag r))))
          (t (%mag-divmod-knuth u v)))))

;;; ------------------------------------------------------------
;;; integer arithmetic
;;; ------------------------------------------------------------

(defun %int-add (a b) (or (%int64-op a b 0) (%int-add-big a b)))
(defun %int-sub (a b) (or (%int64-op a b 1) (%int-sub-big a b)))

(defun %int-negate (a)
  (if (fixnump a)
      (if (%fx= a most-negative-fixnum) 536870912 (%fx- 0 a))
      (%make-integer (%fx- 1 (%bignum-sign a)) (%bignum-mag a))))

(defun %int-mul (a b) (or (%int64-op a b 2) (%int-mul-big a b)))

(defun %int-truncate (a b)
  "Returns (values quotient remainder) of integers."
  (let ((q (%int64-op a b 6)))
    (when q (return-from %int-truncate (values q (%int64-op a b 7)))))
  (multiple-value-bind (q r) (%int-div-small a b)
    (when q (return-from %int-truncate (values q r))))
  (when (eql b 0) (error 'division-by-zero :operation 'truncate :operands (list a b)))
  (let ((sa (%int-sign a)) (sb (%int-sign b)) (ma (%int-mag a)) (mb (%int-mag b)))
    (if (%fx= (%mag-length mb) 1)
        ;; a divisor of one digit: no remainder magnitude
        (multiple-value-bind (q r) (%mag-divmod-small ma mb)
          (values (%make-integer (%fxlogxor sa sb) q) (if (%fx= sa 1) (- r) r)))
        (multiple-value-bind (q r) (%mag-divmod ma mb)
          (values (%make-integer (%fxlogxor sa sb) q) (%make-integer sa r))))))

(defun %int-cmp (a b)
  (or (%int64-op a b 8) (%int-cmp-big a b)))

(defun %int-rem (a b)
  "The remainder of truncating integer A by integer B."
  (or (%int64-op a b 7) (%int-rem-small a b) (nth-value 1 (%int-truncate a b))))

(defun %int-zerop (x) (eql x 0))
(defun %int-minusp (x) (if (fixnump x) (%fx< x 0) (%fx= (%bignum-sign x) 1)))

(defun %ash2 (n count) (%int-ash (%check-integer n) (%check-integer count)))
(defun %int-ash (x count)
  ;; (an integer within 64 bits whose result is one too is shifted by the helper)
  (cond ((eql x 0) 0)
        ((or (not (fixnump count)) (%fx= count most-negative-fixnum))
         (if (%int-minusp count)
             (if (%int-minusp x) -1 0)
             (error "ASH: the shift count ~S is too large" count)))
        ((%fx> count 0) (%make-integer (%int-sign x) (%mag-shl (%int-mag x) count)))
        ((%fx= count 0) x)
        (t (let* ((n (%fx- 0 count)) (m (%int-mag x)) (q (%make-integer 0 (%mag-shr m n))))
             (if (%int-minusp x)
                 ;; floor: -(q + 1) when a 1 bit is shifted out
                 (if (%fx< (%mag-ctz m) n) (- -1 q) (- q))
                 q)))))

(defun %logand2 (a b) (%int-logop-big (%check-integer a) (%check-integer b) 0))
(defun %logior2 (a b) (%int-logop-big (%check-integer a) (%check-integer b) 1))
(defun %logxor2 (a b) (%int-logop-big (%check-integer a) (%check-integer b) 2))

;;; ------------------------------------------------------------
;;; generic dispatch
;;; ------------------------------------------------------------

(defun %num-rank (x)
  (cond ((fixnump x) 0) ((%bignump x) 0) ((%ratiop x) 1)
        ((%single-float-p x) 2) ((%double-float-p x) 3) ((%complexp x) 4)
        (t (%type-error x 'number))))

(defun %to-double (x)
  (cond ((%double-float-p x) x)
        ((fixnump x) (%fixnum-to-double x))
        ((%single-float-p x) (%single-to-double x))
        ((%bignump x) (%bignum-to-double x))
        ((%ratiop x) (%ratio-to-double x))
        (t (%type-error x 'real))))

(defun %bignum-to-double (x)
  "The double nearest to the bignum X (one beyond 64 bits: the helper :to-f64
converts the others): its top 62 bits with a sticky bit, scaled."
  (let* ((m (%bignum-mag x)) (len (%mag-bitlen m)))
    (if (%fx<= len 62)
        (if (%int-minusp x)
            (%dneg (%exact-rational-to-double (- x) 1))
            (%exact-rational-to-double x 1))
        (let* ((shift (%fx- len 62))
               (top (%make-integer 0 (%mag-shr m shift)))
               (top (if (%fx< (%mag-ctz m) shift) (logior top 1) top))
               (d (%d* (float top 1d0) (%dexpt2 shift))))
          (if (%int-minusp x) (%dneg d) d)))))

(defun %ratio-to-double (x)
  (let ((n (%ratio-num x)) (d (%ratio-den x)))
    ;; fixnums convert exactly: one correctly rounded division
    (when (and (fixnump n) (fixnump d))
      (return-from %ratio-to-double (%d/ (%fixnum-to-double n) (%fixnum-to-double d))))
    (if (%int-minusp n)
        (%dneg (%exact-rational-to-double (- n) d))
        (%exact-rational-to-double n d))))

(defun %exact-rational-to-double (n d &optional (bits 53) (min-expo 1074))
  "The double nearest to N/D (N, D positive integers), rounding to even.
BITS 24 and MIN-EXPO 149: the single nearest to it, as a double (exact)."
  (let ((shift (min (- bits (- (integer-length n) (integer-length d))) min-expo)))
    (loop
      (multiple-value-bind (q r) (floor (if (>= shift 0) (ash n shift) n)
                                        (if (>= shift 0) d (ash d (- shift))))
        (if (and (> (integer-length q) bits) (> shift -2000))
            (setq shift (- shift 1))
            (let* ((twice (* 2 r))
                   (den (if (>= shift 0) d (ash d (- shift))))
                   (q (if (or (> twice den) (and (= twice den) (oddp q))) (+ q 1) q)))
              (return (%d* (%small-integer-to-double q) (%dexpt2 (- shift))))))))))

(defun %small-integer-to-double (q)
  ;; exact for |q| <= 2^53
  (if (fixnump q) (%fixnum-to-double q) (%int64-to-double q)))

(defun %dexpt2 (k)
  "2^K as a double (an infinity or zero beyond the range)."
  (cond ((> k 1023) (%d* (%dexpt2 1023) (%dexpt2 (min (- k 1023) 1023))))
        ((< k -1022) (%d* (%dexpt2 -1022) (%dexpt2 (max (+ k 1022) -1022))))
        (t (%make-double-from-parts 0 (+ k 1023) 0 0))))

(defun %to-single (x)
  (cond ((%single-float-p x) x)
        ((fixnump x) (%double-to-single (%fixnum-to-double x)))
        ((or (%ratiop x) (and (%bignump x) (> (integer-length x) 53)))
         ;; rounded once to a single (not to a double first)
         (let* ((n (numerator x)) (d (denominator x))
                (m (%exact-rational-to-double (abs n) d 24 149))
                (s (%double-to-single (if (minusp n) (%dneg m) m))))
           (if (%single-infinite-p s) (%single-overflow x s) s)))
        (t (let ((s (%double-to-single (%to-double x))))
             (if (%single-infinite-p s) (%single-overflow x s) s)))))
(defun %single-overflow (x s)
  ;; a finite number beyond the singles overflows (as in SBCL)
  (if (%float-infinite-p (%to-double x))
      s
      (error 'floating-point-overflow :operation (%weak-symbol coerce) :operands (list x))))

(defun %float-infinite-p (d)
  (and (%d= d (%d* d 2.0d0)) (not (%d= d 0.0d0))))

(defun %float-result (d rank &optional da db)
  "D as a float of RANK. An infinite result signals FLOATING-POINT-OVERFLOW
unless an operand DA or DB (doubles, when given) was already infinite: SBCL
traps an overflow, and the sum or product of an infinity is not one."
  (let ((r (if (= rank 2) (%double-to-single d) d)))
    (when (and (%float-infinite-p (%to-double r))
               (not (and da (%float-infinite-p da)))
               (not (and db (%float-infinite-p db))))
      (error 'floating-point-overflow :operation nil :operands nil))
    r))

(defun %contagion (a b)
  (let ((ra (%num-rank a)) (rb (%num-rank b)))
    (if (> ra rb) ra rb)))

(defun %generic-add (a b)
  (when (and (integerp a) (integerp b)) (return-from %generic-add (%int-add-big a b)))
  (let ((r (%contagion a b)))
    (cond ((= r 0) (%int-add a b))
          ((= r 1) (%ratio-add a b))
          ((< r 4) (let ((da (%to-double a)) (db (%to-double b))) (%float-result (%d+ da db) r da db)))
          (t (%complex-add a b)))))

(defun %generic-sub (a b)
  (when (and (integerp a) (integerp b)) (return-from %generic-sub (%int-sub-big a b)))
  (let ((r (%contagion a b)))
    (cond ((= r 0) (%int-sub a b))
          ((= r 1) (%ratio-add a (%negate b)))
          ((< r 4) (let ((da (%to-double a)) (db (%to-double b))) (%float-result (%d- da db) r da db)))
          (t (%complex-sub a b)))))

(defun %negate (x)
  (cond ((integerp x) (%int-negate x))
        ((%ratiop x) (%make-ratio (%int-negate (%ratio-num x)) (%ratio-den x)))
        ((%double-float-p x) (%dneg x))
        ((%single-float-p x) (%double-to-single (%dneg (%single-to-double x))))
        ((%complexp x) (%make-complex (%negate (%complex-real x)) (%negate (%complex-imag x))))
        (t (%type-error x 'number))))


;;; The float traps are SBCL's default ones: an infinite result of finite
;;; operands signals FLOATING-POINT-OVERFLOW (see %FLOAT-RESULT) and a zero
;;; divisor DIVISION-BY-ZERO; an underflow is not signalled (SBCL masks it
;;; by default): a result too small for a normalized float is the
;;; denormalized float or the zero that IEEE arithmetic gives.

(defun %generic-mul (a b)
  (when (and (integerp a) (integerp b)) (return-from %generic-mul (%int-mul-big a b)))
  (let ((r (%contagion a b)))
    (cond ((= r 0) (%int-mul a b))
          ((= r 1) (%ratio-mul a b))
          ((< r 4) (let ((da (%to-double a)) (db (%to-double b))) (%float-result (%d* da db) r da db)))
          (t (%complex-mul a b)))))

(defun %generic-div (a b)
  (let ((r (%contagion a b)))
    (cond ((<= r 1)
           (when (eql b 0) (error 'division-by-zero :operation '/ :operands (list a b)))
           (%ratio-mul a (%rational-reciprocal b)))
          ((< r 4)
           (let ((db (%to-double b)))
             (when (%d= db (%fixnum-to-double 0))
               ;; a zero (or NaN) divided by zero has no value: SBCL's
               ;; :INVALID trap; any other number, division by zero
               (let ((da (%to-double a)))
                 (error (if (or (%d= da (%fixnum-to-double 0)) (%double-nan-p da))
                            'floating-point-invalid-operation
                            'division-by-zero)
                        :operation '/ :operands (list a b))))
             (let ((da (%to-double a))) (%float-result (%d/ da db) r da db))))
          (t (%complex-div a b)))))

(defun %exact-compare-p (a b)
  "Rational vs float comparisons are done exactly (CLHS 12.1.4.1).  A fixnum
converts to a double exactly, so only bignums and ratios need it."
  (and (or (floatp a) (floatp b)) (not (and (floatp a) (floatp b)))
       (not (fixnump a)) (not (fixnump b))
       (realp a) (realp b)
       (not (%float-infinite-p (%to-double (if (floatp a) a b))))
       (not (%double-nan-p (%to-double (if (floatp a) a b))))))

(defun %generic-lt (a b)
  (let ((r (%contagion a b)))
    (cond ((and (< r 4) (%exact-compare-p a b)) (< (rational a) (rational b)))
          ((= r 0) (< (%int-cmp a b) 0))
          ((= r 1) (< (%int-cmp (* (numerator a) (denominator b)) (* (numerator b) (denominator a))) 0))
          ((< r 4) (%d< (%to-double a) (%to-double b)))
          (t (%type-error (if (complexp a) a b) 'real)))))

(defun %generic-le (a b)
  (let ((r (%contagion a b)))
    (cond ((and (< r 4) (%exact-compare-p a b)) (<= (rational a) (rational b)))
          ((= r 0) (<= (%int-cmp a b) 0))
          ((= r 1) (<= (%int-cmp (* (numerator a) (denominator b)) (* (numerator b) (denominator a))) 0))
          ((< r 4) (%d<= (%to-double a) (%to-double b)))
          (t (%type-error (if (complexp a) a b) 'real)))))

(defun %generic-num-eq (a b)
  (let ((r (%contagion a b)))
    (cond ((and (< r 4) (%exact-compare-p a b)) (= (rational a) (rational b)))
          ((= r 0) (= (%int-cmp a b) 0))
          ((= r 1) (and (= (numerator a) (numerator b)) (= (denominator a) (denominator b))))
          ((< r 4) (%d= (%to-double a) (%to-double b)))
          (t (and (= (realpart a) (realpart b)) (= (imagpart a) (imagpart b)))))))

(defun %eql-boxed (a b)
  (cond ((and (%bignump a) (%bignump b)) (%fx= (%int-cmp-big a b) 0))
        ((and (%double-float-p a) (%double-float-p b)) (%double-eql a b))
        ((and (%single-float-p a) (%single-float-p b)) (%single-eql a b))
        ((and (%ratiop a) (%ratiop b))
         (and (eql (%ratio-num a) (%ratio-num b)) (eql (%ratio-den a) (%ratio-den b))))
        ((and (%complexp a) (%complexp b))
         (and (eql (%complex-real a) (%complex-real b)) (eql (%complex-imag a) (%complex-imag b))))
        (t nil)))

;;; ratios
(defun numerator (x) (if (%ratiop x) (%ratio-num x) (%check-integer x)))
(defun denominator (x) (if (%ratiop x) (%ratio-den x) (progn (%check-integer x) 1)))

(defun %make-rational (n d)
  (when (eql d 0) (error 'division-by-zero :operation '/ :operands (list n d)))
  (when (%int-minusp d) (setq n (%int-negate n) d (%int-negate d)))
  (let ((g (gcd n d)))
    (unless (eql g 1)
      (setq n (truncate n g) d (truncate d g)))
    (if (eql d 1) n (%make-ratio n d))))

(defun %exact-quotient (a b)
  (if (eql b 1) a (or (%int-exact-small a b) (values (%int-truncate a b)))))
(defun %ratio-add (a b)
  ;; Knuth 4.5.1: the gcds are taken of the (small) common factors only
  (let* ((na (numerator a)) (da (denominator a)) (nb (numerator b)) (db (denominator b))
         (g1 (%gcd2 da db)))
    (if (eql g1 1)
        (%make-ratio-or-integer (+ (* na db) (* nb da)) (* da db))
        (let* ((da1 (%exact-quotient da g1))
               (tt (+ (* na (%exact-quotient db g1)) (* nb da1)))
               (g2 (%gcd2 tt g1)))
          (%make-ratio-or-integer (%exact-quotient tt g2) (* da1 (%exact-quotient db g2)))))))
(defun %make-ratio-or-integer (n d)
  ;; N/D in lowest terms with D > 0
  (if (eql d 1) n (%make-ratio n d)))
(defun %ratio-mul (a b)
  (let* ((na (numerator a)) (da (denominator a)) (nb (numerator b)) (db (denominator b))
         (g1 (%gcd2 na db)) (g2 (%gcd2 nb da)))
    (if (or (eql g1 0) (eql g2 0))
        0
        (%make-ratio-or-integer (* (%exact-quotient na g1) (%exact-quotient nb g2))
                                (* (%exact-quotient da g2) (%exact-quotient db g1))))))
(defun %rational-reciprocal (x)
  (%make-rational (denominator x) (numerator x)))

;;; complex
(defun complex (real &optional (imag 0))
  (cond ((and (rationalp real) (rationalp imag) (eql imag 0)) real)
        ((or (floatp real) (floatp imag))
         (let ((r (%contagion real imag)))
           (%make-complex (%float-result (%to-double real) r) (%float-result (%to-double imag) r))))
        (t (%make-complex real imag))))
(defun realpart (x) (if (%complexp x) (%complex-real x) (%check-real x)))
(defun imagpart (x) (if (%complexp x) (%complex-imag x) (* 0 (%check-real x))))
(defun conjugate (x) (if (%complexp x) (%make-complex (realpart x) (%negate (imagpart x))) x))
(defun %complex-add (a b)
  (cond ((and (%complex-d-p a) (%complex-d-p b))
         (%make-complex-d (+ (%cd-real a) (%cd-real b)) (+ (%cd-imag a) (%cd-imag b))))
        ((and (%complex-s-p a) (%complex-s-p b))
         (%make-complex-s (+ (%cs-real a) (%cs-real b)) (+ (%cs-imag a) (%cs-imag b))))
        (t (complex (+ (realpart a) (realpart b)) (+ (imagpart a) (imagpart b))))))
(defun %complex-sub (a b)
  (cond ((and (%complex-d-p a) (%complex-d-p b))
         (%make-complex-d (- (%cd-real a) (%cd-real b)) (- (%cd-imag a) (%cd-imag b))))
        ((and (%complex-s-p a) (%complex-s-p b))
         (%make-complex-s (- (%cs-real a) (%cs-real b)) (- (%cs-imag a) (%cs-imag b))))
        (t (%complex-add a (%negate b)))))
(defun %complex-mul (a b)
  (cond ((and (%complex-d-p a) (%complex-d-p b))
         (let ((ar (%cd-real a)) (ai (%cd-imag a)) (br (%cd-real b)) (bi (%cd-imag b)))
           (%make-complex-d (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br)))))
        ((and (%complex-s-p a) (%complex-s-p b))
         (let ((ar (%cs-real a)) (ai (%cs-imag a)) (br (%cs-real b)) (bi (%cs-imag b)))
           (%make-complex-s (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br)))))
        (t (let ((ar (realpart a)) (ai (imagpart a)) (br (realpart b)) (bi (imagpart b)))
             (complex (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br)))))))
(defun %complex-div (a b)
  (cond ((and (%complex-d-p a) (%complex-d-p b))
         (let ((ar (%cd-real a)) (ai (%cd-imag a)) (br (%cd-real b)) (bi (%cd-imag b)))
           (if (>= (abs br) (abs bi))
               (let* ((r (/ bi br)) (den (+ br (* bi r))))
                 (%make-complex-d (/ (+ ar (* ai r)) den) (/ (- ai (* ar r)) den)))
               (let* ((r (/ br bi)) (den (+ (* br r) bi)))
                 (%make-complex-d (/ (+ (* ar r) ai) den) (/ (- (* ai r) ar) den))))))
        ((and (%complex-s-p a) (%complex-s-p b))
         (let ((ar (%cs-real a)) (ai (%cs-imag a)) (br (%cs-real b)) (bi (%cs-imag b)))
           (if (>= (abs br) (abs bi))
               (let* ((r (/ bi br)) (den (+ br (* bi r))))
                 (%make-complex-s (/ (+ ar (* ai r)) den) (/ (- ai (* ar r)) den)))
               (let* ((r (/ br bi)) (den (+ (* br r) bi)))
                 (%make-complex-s (/ (+ (* ar r) ai) den) (/ (- (* ai r) ar) den))))))
        (t
         (let ((ar (realpart a)) (ai (imagpart a)) (br (realpart b)) (bi (imagpart b)))
           (if (and (rationalp ar) (rationalp ai) (rationalp br) (rationalp bi))
               (let ((den (+ (* br br) (* bi bi))))
                 (complex (/ (+ (* ar br) (* ai bi)) den) (/ (- (* ai br) (* ar bi)) den)))
               (if (>= (abs br) (abs bi))
                   (let* ((r (/ bi br)) (den (+ br (* bi r))))
                     (complex (/ (+ ar (* ai r)) den) (/ (- ai (* ar r)) den)))
                   (let* ((r (/ br bi)) (den (+ (* br r) bi)))
                     (complex (/ (+ (* ar r) ai) den) (/ (- (* ai r) ar) den)))))))))
(defun %hypot (r i)
  "The square root of R^2 + I^2 for doubles R, I >= 0, without intermediate overflow or underflow."
  (declare (type double-float r i))
  (let ((big (if (> r i) r i)) (small (if (> r i) i r)))
    (cond ((and (< big 1d150) (or (> small 1d-150) (= small 0d0)))
           (sqrt (+ (* r r) (* i i))))
          ((= big 0d0) 0d0)
          (t (let ((q (/ small big))) (* big (sqrt (+ 1d0 (* q q)))))))))
(defun %complex-abs (x)
  (cond ((%complex-d-p x) (%hypot (abs (%cd-real x)) (abs (%cd-imag x))))
        ((%complex-s-p x)
         (float (%hypot (abs (float (%cs-real x) 1d0)) (abs (float (%cs-imag x) 1d0))) 1.0))
        (t (sqrt (+ (* (realpart x) (realpart x)) (* (imagpart x) (imagpart x)))))))

;;; ------------------------------------------------------------
;;; public arithmetic
;;; ------------------------------------------------------------

(defun + (&rest nums)
  (let ((acc 0)) (dolist (n nums acc) (setq acc (+ acc n)))))
(defun * (&rest nums)
  (let ((acc 1)) (dolist (n nums acc) (setq acc (* acc n)))))
(defun - (num &rest more)
  (if (null more) (- num)
      (let ((acc num)) (dolist (n more acc) (setq acc (- acc n))))))
(defun / (num &rest more)
  (if (null more) (/ 1 num)
      (let ((acc num)) (dolist (n more acc) (setq acc (/ acc n))))))

(defun %compare-chain (pred nums)
  (do ((l nums (cdr l))) ((null (cdr l)) t)
    (unless (funcall pred (car l) (cadr l)) (return nil))))
(defun = (n &rest more) (if more (%compare-chain (lambda (a b) (= a b)) (cons n more)) (progn (%check-number n) t)))
(defun < (n &rest more) (if more (%compare-chain (lambda (a b) (< a b)) (cons n more)) (progn (%check-real n) t)))
(defun > (n &rest more) (if more (%compare-chain (lambda (a b) (> a b)) (cons n more)) (progn (%check-real n) t)))
(defun <= (n &rest more) (if more (%compare-chain (lambda (a b) (<= a b)) (cons n more)) (progn (%check-real n) t)))
(defun >= (n &rest more) (if more (%compare-chain (lambda (a b) (>= a b)) (cons n more)) (progn (%check-real n) t)))
(defun /= (n &rest more)
  (do ((l (cons n more) (cdr l))) ((null l) t)
    (dolist (m (cdr l)) (when (= (car l) m) (return-from /= nil)))))

(defmacro %fast-entries (name one two)
  "Give the function NAME entries for one and two arguments (FUNCALL #'< from
SORT and the like make no argument list)."
  ;; (NOTINLINE: #'NAME is the new function, not the one DEFUN made)
  `(progn (declaim (notinline ,name))
          (setf (fdefinition ',name) (%make-gf-closure (fdefinition ',name) ,one ,two))))
(%fast-entries + (lambda (a) (%check-number a)) (lambda (a b) (+ a b)))
(%fast-entries * (lambda (a) (%check-number a)) (lambda (a b) (* a b)))
(%fast-entries - (lambda (a) (- a)) (lambda (a b) (- a b)))
(%fast-entries / (lambda (a) (/ 1 a)) (lambda (a b) (/ a b)))
(%fast-entries = (lambda (a) (%check-number a) t) (lambda (a b) (= a b)))
(%fast-entries < (lambda (a) (%check-real a) t) (lambda (a b) (< a b)))
(%fast-entries > (lambda (a) (%check-real a) t) (lambda (a b) (> a b)))
(%fast-entries <= (lambda (a) (%check-real a) t) (lambda (a b) (<= a b)))
(%fast-entries >= (lambda (a) (%check-real a) t) (lambda (a b) (>= a b)))

(defun max (n &rest more)
  (let ((m (%check-real n)))
    (dolist (x more m)
      (when (> (%check-real x) m) (setq m x)))))
(defun min (n &rest more)
  (let ((m (%check-real n)))
    (dolist (x more m)
      (when (< (%check-real x) m) (setq m x)))))
;;; two arguments: a comparison (which checks the types) and no argument list;
;;; more: nested
(define-compiler-macro max (&whole form n &rest more)
  (cond ((null more) form)
        ((null (cdr more)) (let ((a (gensym "A")) (b (gensym "B"))) `(let ((,a ,n) (,b ,(car more))) (if (> ,b ,a) ,b ,a))))
        (t `(max (max ,n ,(car more)) ,@(cdr more)))))
(define-compiler-macro min (&whole form n &rest more)
  (cond ((null more) form)
        ((null (cdr more)) (let ((a (gensym "A")) (b (gensym "B"))) `(let ((,a ,n) (,b ,(car more))) (if (< ,b ,a) ,b ,a))))
        (t `(min (min ,n ,(car more)) ,@(cdr more)))))
;;; the entries of MAX and MIN for two arguments (FUNCALL #'MAX, REDUCE: see
;;; *ARITY-ENTRIES* in src/codegen.lisp)
(defun %max-2 (a b) (max a b))
(defun %min-2 (a b) (min a b))

;;; ABS is a primitive (fixnums, integers within 64 bits and doubles in Wasm)
(defun abs (x) (abs x))
(defun %abs-slow (x)
  (cond ((%complexp x) (%complex-abs x))
        ((floatp x) (if (= (%double-sign (%to-double x)) 1) (%negate x) x))
        ((minusp x) (%negate x))
        (t x)))

(defun signum (x)
  (cond ((rationalp x) (cond ((plusp x) 1) ((minusp x) -1) (t 0)))
        ((floatp x) (cond ((plusp x) (float 1 x)) ((minusp x) (float -1 x)) (t x)))
        (t (if (zerop x) x (/ x (abs x))))))

(defun evenp (x) (if (fixnump x) (%fx= (%fxlogand x 1) 0) (zerop (logand (%check-integer x) 1))))
(defun oddp (x) (not (evenp x)))

;;; GCD of two integers is the primitive %GCD (integers within 64 bits in Wasm)
(defun %gcd-big (a b)
  (setq a (abs (%check-integer a)) b (abs (%check-integer b)))
  (when (%fx< (%int-cmp a b) 0) (psetq a b b a))
  (loop
    ;; once B is within 64 bits, one remainder and the helper finish
    (cond ((eql b 0) (return a))
          ((%int64-op b b 8) (return (if (%int64-op a b 8) (%gcd a b) (%gcd b (%int-rem a b))))))
    ;; Lehmer's steps while the leading digits tell the quotients, then a remainder
    (multiple-value-setq (a b) (%lehmer a b))
    (unless (or (eql b 0) (%int64-op b b 8))
      (psetq a b b (%int-rem a b)))))
(defun %gcd2 (a b) (%gcd a b))
(defun gcd (&rest nums)
  (let ((acc 0))
    (dolist (n nums acc) (setq acc (%gcd acc n)))))
(define-compiler-macro gcd (&rest nums)
  (cond ((null nums) 0)
        ((null (cdr nums)) `(%gcd 0 ,(car nums)))
        ((null (cddr nums)) `(%gcd ,(car nums) ,(cadr nums)))
        (t `(gcd (%gcd ,(car nums) ,(cadr nums)) ,@(cddr nums)))))
(defun %lcm2 (a b)
  (%check-integer a) (%check-integer b)
  (if (or (eql a 0) (eql b 0))
      0
      (let ((a (abs a)) (b (abs b)))
        (* (truncate a (%gcd a b)) b))))
(defun lcm (&rest nums)
  (let ((acc 1))
    (dolist (n nums acc) (setq acc (%lcm2 acc n)))))
(define-compiler-macro lcm (&rest nums)
  (cond ((null nums) 1)
        ((null (cdr nums)) `(%lcm2 1 ,(car nums)))
        ((null (cddr nums)) `(%lcm2 ,(car nums) ,(cadr nums)))
        (t `(lcm (%lcm2 ,(car nums) ,(cadr nums)) ,@(cddr nums)))))

;;; division family
;;;
;;; TRUNCATE, FLOOR, CEILING and ROUND are primitives: the helper :divmod
;;; (src/prims.lisp) computes fixnums, integers within 64 bits and floats, and
;;; calls %DIVMOD-SLOW for bignums, ratios, mixed rational / float arguments
;;; and whatever signals.  MODE: 0 truncate, 1 floor, 2 ceiling, 3 round.
(defun %float-to-integer-big (d)
  "D is an integral double of magnitude 2^63 or more (or not finite)."
  (let ((expo (%double-exponent d)))
    (when (= expo 2047) (error "Cannot convert ~S to an integer" d))
    ;; the significand (an integer within 53 bits), negated, shifted
    (ash (if (= (%double-sign d) 1) (- (%double-mantissa d)) (%double-mantissa d)) (%fx- expo 1075))))

(defun %float-truncate-to-integer (d)
  "D is a double; returns the integer obtained by truncating it."
  (%double-to-integer d))

(defun %truncate-slow (number divisor)
  (cond ((and (integerp number) (integerp divisor)) (%int-truncate number divisor))
        ((and (rationalp number) (rationalp divisor))
         (when (eql divisor 0) (error 'division-by-zero :operation 'truncate :operands (list number divisor)))
         ;; n1/d1 / n2/d2: the integer quotient of n1*d2 by d1*n2
         (let ((iq (values (%int-truncate (* (numerator number) (denominator divisor))
                                          (* (denominator number) (numerator divisor))))))
           (values iq (- number (* iq divisor)))))
        (t (%float-divmod number divisor 0))))

(defun %float-divmod (number divisor mode)
  "A float among NUMBER and DIVISOR: both are converted to the format of the
result, and, as SBCL computes it, the quotient is the float quotient rounded
for MODE and the remainder number - quotient * divisor in that format."
  (let* ((single (%fx= (%contagion number divisor) 2))
         (x (if single (%to-single number) (%to-double number)))
         (y (if single (%to-single divisor) (%to-double divisor))))
    (when (zerop y)
      (error 'division-by-zero :operation (svref #(truncate floor ceiling round) mode)
                               :operands (list number divisor)))
    (let* ((z (%to-double (/ x y)))
           (qd (cond ((eql mode 0) (%dtrunc z)) ((eql mode 1) (%dfloor z))
                     ((eql mode 2) (%dceil z)) (t (%dround z))))
           (q (if single (%to-single qd) qd)))
      (values (%float-truncate-to-integer qd) (- x (* q y))))))

(defun %int-divmod (number divisor mode)
  "Integers (bignums): the division of MODE."
  (multiple-value-bind (q r) (%int-truncate number divisor)
    (cond ((or (eql r 0) (eql mode 0)) (values q r))
          ((eql mode 1)
           (if (eq (%int-minusp r) (%int-minusp divisor)) (values q r) (values (- q 1) (+ r divisor))))
          ((eql mode 2)
           (if (eq (%int-minusp r) (%int-minusp divisor)) (values (+ q 1) (- r divisor)) (values q r)))
          (t
           (let ((c (%int-cmp (abs (* 2 r)) (abs divisor))))
             (if (or (%fx> c 0) (and (%fx= c 0) (oddp q)))
                 (if (eq (%int-minusp number) (%int-minusp divisor))
                     (values (+ q 1) (- r divisor))
                     (values (- q 1) (+ r divisor)))
                 (values q r)))))))

(defun %divmod-slow (number divisor mode)
  (when (and (integerp number) (integerp divisor))
    (return-from %divmod-slow (%int-divmod number divisor mode)))
  (when (or (floatp number) (floatp divisor))
    (unless (realp number) (%type-error number 'real))
    (unless (realp divisor) (%type-error divisor 'real))
    (return-from %divmod-slow (%float-divmod number divisor mode)))
  (multiple-value-bind (q r) (%truncate-slow number divisor)
    (cond ((eql mode 0) (values q r))
          ((eql mode 1)
           (if (and (not (zerop r)) (if (minusp divisor) (plusp r) (minusp r)))
               (values (- q 1) (+ r divisor))
               (values q r)))
          ((eql mode 2)
           (if (and (not (zerop r)) (if (minusp divisor) (minusp r) (plusp r)))
               (values (+ q 1) (- r divisor))
               (values q r)))
          (t
           (let* ((twice (abs (* 2 r))) (ad (abs divisor)))
             (cond ((or (> twice ad) (and (= twice ad) (oddp q)))
                    (if (eq (minusp number) (minusp divisor))
                        (values (+ q 1) (- r divisor))
                        (values (- q 1) (+ r divisor))))
                   (t (values q r))))))))

(defun truncate (number &optional (divisor 1)) (truncate number divisor))
(defun floor (number &optional (divisor 1)) (floor number divisor))
(defun ceiling (number &optional (divisor 1)) (ceiling number divisor))
(defun round (number &optional (divisor 1)) (round number divisor))

(defun %mod-slow (n d)
  (if (and (integerp n) (integerp d))
      (let ((r (%int-rem n d)))
        (if (or (eql r 0) (eq (%int-minusp r) (%int-minusp d))) r (+ r d)))
      (nth-value 1 (floor n d))))
(defun %rem-slow (n d)
  (if (and (integerp n) (integerp d))
      (%int-rem n d)
      (nth-value 1 (truncate n d))))
(defun mod (n d) (mod n d))
(defun rem (n d) (rem n d))

(defun %float-of (x proto) (if (and proto (%single-float-p proto)) (%to-single x) (%to-double x)))
;;; the quotient as a float of the format of the remainder (a single-float
;;; when both arguments are rational)
(defun %fquotient (q r n d)
  "The values of FFLOOR (and the others) from those of FLOOR: the quotient as
a float of the format of the remainder (a single-float when both arguments
are rational).  A zero quotient of a negative quotient is -0.0, as the float
rounded toward zero is, and the remainder number - (-0.0 * divisor) then."
  (let ((f (if (%double-float-p r) (float q 1d0) (float q 1.0))))
    (if (and (eql q 0)
             (not (eq (if (floatp n) (minusp (float-sign n)) (minusp n))
                      (if (floatp d) (minusp (float-sign d)) (minusp d)))))
        (let ((z (if (%double-float-p f) -0d0 -0f0)))
          (values z (if (floatp r) (- n (* z d)) r)))
        (values f r))))
(defun ffloor (n &optional (d 1)) (multiple-value-bind (q r) (floor n d) (%fquotient q r n d)))
(defun fceiling (n &optional (d 1)) (multiple-value-bind (q r) (ceiling n d) (%fquotient q r n d)))
(defun ftruncate (n &optional (d 1)) (multiple-value-bind (q r) (truncate n d) (%fquotient q r n d)))
(defun fround (n &optional (d 1)) (multiple-value-bind (q r) (round n d) (%fquotient q r n d)))

;;; logical
(defun logand (&rest ns) (let ((a -1)) (dolist (n ns a) (setq a (logand a (%check-integer n))))))
(defun logior (&rest ns) (let ((a 0)) (dolist (n ns a) (setq a (logior a (%check-integer n))))))
(defun logxor (&rest ns) (let ((a 0)) (dolist (n ns a) (setq a (logxor a (%check-integer n))))))
(%fast-entries logand (lambda (a) (%check-integer a)) (lambda (a b) (logand a b)))
(%fast-entries logior (lambda (a) (%check-integer a)) (lambda (a b) (logior a b)))
(%fast-entries logxor (lambda (a) (%check-integer a)) (lambda (a b) (logxor a b)))
(defun lognot (n) (- -1 (%check-integer n)))
(defun logeqv (&rest ns)
  (let ((acc -1)) (dolist (n ns acc) (setq acc (lognot (logxor acc (%check-integer n)))))))
(defun lognand (a b) (lognot (logand a b)))
(defun lognor (a b) (lognot (logior a b)))
(defun logandc1 (a b) (logand (lognot a) b))
(defun logandc2 (a b) (logand a (lognot b)))
(defun logorc1 (a b) (logior (lognot a) b))
(defun logorc2 (a b) (logior a (lognot b)))
(defun logtest (a b) (not (zerop (logand a b))))
(define-compiler-macro logtest (a b) `(not (zerop (logand ,a ,b))))
;;; LOGBITP is a primitive (a fixnum index and an integer within 64 bits in Wasm)
(defun logbitp (index n) (logbitp index n))
(defun %logbitp-slow (index n)
  (unless (and (integerp index) (>= index 0)) (%type-error index 'unsigned-byte))
  (oddp (ash (%check-integer n) (- index))))
(defun ash (n count) (ash n count))

;;; INTEGER-LENGTH and LOGCOUNT of fixnums and integers within 64 bits are
;;; computed by the helpers (clz / popcnt)
(defun integer-length (n) (integer-length n))
(defun %integer-length-big (n)
  (unless (%bignump n) (%type-error n 'integer))
  (let* ((m (%bignum-mag n)) (len (%mag-bitlen m)))
    ;; of a negative integer: the length of |n| - 1
    (if (and (%fx= (%bignum-sign n) 1) (%fx= (%mag-popcount m) 1)) (%fx- len 1) len)))

(defun logcount (n) (logcount n))
(defun %logcount-big (n)
  (unless (%bignump n) (%type-error n 'integer))
  (let ((m (%bignum-mag n)))
    ;; of a negative integer: the 1 bits of |n| - 1
    (if (%fx= (%bignum-sign n) 1)
        (%fx+ (%fx- (%mag-popcount m) 1) (%mag-ctz m))
        (%mag-popcount m))))

(defconstant boole-clr 0) (defconstant boole-set 1) (defconstant boole-1 2) (defconstant boole-2 3)
(defconstant boole-c1 4) (defconstant boole-c2 5) (defconstant boole-and 6) (defconstant boole-ior 7)
(defconstant boole-xor 8) (defconstant boole-eqv 9) (defconstant boole-nand 10) (defconstant boole-nor 11)
(defconstant boole-andc1 12) (defconstant boole-andc2 13) (defconstant boole-orc1 14) (defconstant boole-orc2 15)
(defun boole (op a b)
  (%check-integer a) (%check-integer b)
  (unless (and (fixnump op) (<= 0 op 15)) (%type-error op '(integer 0 15)))
  (case op (0 0) (1 -1) (2 a) (3 b) (4 (lognot a)) (5 (lognot b)) (6 (logand a b)) (7 (logior a b))
    (8 (logxor a b)) (9 (logeqv a b)) (10 (lognand a b)) (11 (lognor a b)) (12 (logandc1 a b))
    (13 (logandc2 a b)) (14 (logorc1 a b)) (15 (logorc2 a b))))

;;; byte specifiers
(defun byte (size position) (cons size position))
(defun byte-size (b) (car b))
(defun byte-position (b) (cdr b))
(defun %ldb (size pos n) (logand (ash n (- pos)) (- (ash 1 size) 1)))
(defun %mask-field (size pos n) (logand n (ash (- (ash 1 size) 1) pos)))
(defun %dpb (new size pos n)
  (let ((mask (ash (- (ash 1 size) 1) pos)))
    (logior (logand n (lognot mask)) (logand (ash new pos) mask))))
(defun %deposit-field (new size pos n)
  (let ((mask (ash (- (ash 1 size) 1) pos)))
    (logior (logand n (lognot mask)) (logand new mask))))
(defun ldb (b n) (%ldb (byte-size b) (byte-position b) n))
(defun ldb-test (b n) (not (zerop (ldb b n))))
(defun mask-field (b n) (%mask-field (byte-size b) (byte-position b) n))
(defun dpb (new b n) (%dpb new (byte-size b) (byte-position b) n))
(defun deposit-field (new b n) (%deposit-field new (byte-size b) (byte-position b) n))
;;; with a literal (BYTE size position) no byte specifier is made
(define-compiler-macro ldb (&whole form b n)
  (flet ((literal (x)
           ;; the integer X is, when it is one or a constant variable whose
           ;; value is one (esrap's (BYTE +CHUNK-DIVISOR+ 0)), or NIL
           (cond ((integerp x) x)
                 ((and (symbolp x) x (not (keywordp x))
                       (not (eq (symbol-package x) (find-package "COMMON-LISP")))
                       (constantp x) (boundp x) (integerp (symbol-value x)))
                  (symbol-value x)))))
  (cond ((not (and (consp b) (eq (car b) 'byte) (= (length b) 3))) form)
        ;; a literal size and position: a shift and a mask (inline for integers of known range)
        ((let ((size (literal (second b))) (pos (literal (third b))))
           (and size pos (<= 0 size 62) (<= 0 pos 62)
                (if (= pos 0)
                    `(logand ,n ,(- (ash 1 size) 1))
                    `(logand (ash ,n ,(- pos)) ,(- (ash 1 size) 1))))))
        (t `(%ldb ,(second b) ,(third b) ,n)))))
(define-compiler-macro ldb-test (&whole form b n)
  (if (and (consp b) (eq (car b) 'byte) (= (length b) 3)) `(not (zerop (%ldb ,(second b) ,(third b) ,n))) form))
(define-compiler-macro mask-field (&whole form b n)
  (if (and (consp b) (eq (car b) 'byte) (= (length b) 3)) `(%mask-field ,(second b) ,(third b) ,n) form))
(define-compiler-macro dpb (&whole form new b n)
  (if (and (consp b) (eq (car b) 'byte) (= (length b) 3)) `(%dpb ,new ,(second b) ,(third b) ,n) form))
(define-compiler-macro deposit-field (&whole form new b n)
  (if (and (consp b) (eq (car b) 'byte) (= (length b) 3)) `(%deposit-field ,new ,(second b) ,(third b) ,n) form))

;;; ------------------------------------------------------------
;;; floats
;;; ------------------------------------------------------------

(defun float (x &optional (proto nil protop)) (if protop (float x proto) (float x)))
(defun %float2 (x proto)
  (cond ((%double-float-p proto) (%to-double x))
        ((%single-float-p proto) (%to-single x))
        (t (%type-error proto 'float))))

(defun coerce-to-double (x) (%to-double x))

(defconstant pi 3.141592653589793d0)
(defconstant most-positive-double-float 1.7976931348623157d308)
(defconstant most-negative-double-float -1.7976931348623157d308)
(defconstant most-positive-single-float 3.4028235e38)
(defconstant most-negative-single-float -3.4028235e38)
(defconstant least-positive-double-float 4.9406564584124654d-324)
(defconstant least-positive-single-float 1.4012985e-45)
(defconstant least-positive-normalized-double-float 2.2250738585072014d-308)
(defconstant least-positive-normalized-single-float 1.1754944e-38)
(defconstant least-negative-double-float -4.9406564584124654d-324)
(defconstant least-negative-single-float -1.4012985e-45)
(defconstant double-float-epsilon 1.1102230246251568d-16)
(defconstant single-float-epsilon 5.960465e-8)
(defconstant double-float-negative-epsilon 5.551115123125784d-17)
(defconstant single-float-negative-epsilon 2.9802326e-8)
(defconstant most-positive-short-float 3.4028235e38)
(defconstant most-negative-short-float -3.4028235e38)
(defconstant most-positive-long-float 1.7976931348623157d308)
(defconstant most-negative-long-float -1.7976931348623157d308)
;; the infinities, as the printer writes them (#.SYS::DOUBLE-FLOAT-POSITIVE-INFINITY):
;; the names SBCL gives them in SB-EXT, here in SYSTEM, a package every image has
(defconstant double-float-positive-infinity (%make-double-from-parts 0 #x7ff 0 0))
(defconstant double-float-negative-infinity (%make-double-from-parts 1 #x7ff 0 0))
(defconstant single-float-positive-infinity (%double-to-single double-float-positive-infinity))
(defconstant single-float-negative-infinity (%double-to-single double-float-negative-infinity))

(defun %math-op (x op)
  (let* ((d (%math1 (%to-double x) op))
         (r (if (%double-float-p x) d (%double-to-single d))))
    (when (and (%float-infinite-p (%to-double r)) (not (%float-infinite-p (%to-double x))))
      (error 'floating-point-overflow :operation op :operands (list x)))
    r))

(defun %fcomplex (z)
  "Z (a number) as a complex with float parts."
  (let* ((r (realpart z)) (i (imagpart z))
         (proto (if (or (%double-float-p r) (%double-float-p i)) 1d0 1.0)))
    (%make-complex (float r proto) (float i proto))))

(defun %csqrt (z)
  (let* ((z (%fcomplex z)) (x (realpart z)) (y (imagpart z)))
    (if (and (zerop x) (zerop y)) z
        (let* ((r (abs z)) (tt (sqrt (/ (+ r (abs x)) 2))))
          (if (>= (float-sign x) 0)
              (complex tt (/ y (* 2 tt)))
              (complex (/ (abs y) (* 2 tt)) (float-sign y tt)))))))

(defun %clog (z) (let ((z (%fcomplex z))) (complex (log (abs z)) (phase z))))

(defun sqrt (x) (sqrt x))
(defun %sqrt-slow (x)
  (cond ((%complexp x) (%csqrt x))
        ((minusp x) (complex 0 (sqrt (- x))))
        ((and (integerp x) (let ((r (isqrt x))) (and (= (* r r) x) (< x 16777216))))
         (float (isqrt x)))
        (t (let ((d (%dsqrt (%to-double x)))) (if (%double-float-p x) d (%double-to-single d))))))

;;; ISQRT is a primitive (integers within 64 bits in Wasm)
(defun isqrt (n) (isqrt n))
;;; The root of an integer beyond 64 bits is Zimmermann's ("Karatsuba Square
;;; Root"; Brent and Zimmermann, Modern Computer Arithmetic, algorithm 1.12,
;;; with digits of two bits, so that every operand is normalized): the root
;;; S1 and remainder R1 of the top half of the bits, then one division of
;;; (R1, the next quarter) by 2 S1, whose quotient Q is the low half of the
;;; root, at most one too large, which the sign of the remainder with the
;;; last quarter less Q^2 tells.  One division of half the size and one
;;; square a level, where Newton's iteration (as SBCL's) takes two divisions
;;; of the full size.
(defun %isqrt-rem (n)
  "The integer square root of N > 0 and N less its square."
  (let ((bits (integer-length n)))
    (if (<= bits 62)
        (let ((s (isqrt n))) (values s (- n (* s s))))
        (let* ((kb (* 2 (ash (ash (+ bits 1) -1) -2)))
               (mask (- (ash 1 kb) 1)))
          (multiple-value-bind (s1 r1) (%isqrt-rem (ash n (- (* 2 kb))))
            (multiple-value-bind (q u) (floor (+ (ash r1 kb) (logand (ash n (- kb)) mask)) (ash s1 1))
              (let ((s (+ (ash s1 kb) q))
                    (r (- (+ (ash u kb) (logand n mask)) (* q q))))
                (if (minusp r)
                    (values (- s 1) (+ r (ash s 1) -1))
                    (values s r)))))))))
(defun %isqrt-big (n)
  (unless (and (integerp n) (>= n 0)) (%type-error n '(integer 0)))
  (values (%isqrt-rem n)))

(defun exp (x) (exp x))
(defun %exp-slow (x)
  (if (%complexp x)
      (* (exp (realpart x)) (cis (imagpart x)))
      (%math-op x 6)))

(defun log (x &optional base)
  (if base (/ (log x) (log base)) (log x)))
(defun %log-slow (x)
  (cond ((%complexp x) (complex (log (abs x)) (phase x)))
        ((minusp x) (complex (log (- x)) (float pi (if (floatp x) x 1.0))))
        (t (%math-op x 7))))

(defun sin (x) (sin x))
(defun %sin-slow (x) (if (%complexp x) (let ((r (realpart x)) (i (imagpart x))) (complex (* (sin r) (cosh i)) (* (cos r) (sinh i)))) (%math-op x 0)))
(defun cos (x) (cos x))
(defun %cos-slow (x) (if (%complexp x) (let ((r (realpart x)) (i (imagpart x))) (complex (* (cos r) (cosh i)) (- (* (sin r) (sinh i))))) (%math-op x 1)))
(defun tan (x) (tan x))
(defun %tan-slow (x) (if (%complexp x) (/ (sin x) (cos x)) (%math-op x 2)))
(defun %casinh (z)
  ;; log(z + sqrt(1 + z^2)), using asinh(-z) = -asinh(z) to avoid cancellation
  (let* ((z (%fcomplex z)) (re (realpart z)) (im (imagpart z)))
    (if (or (minusp re) (and (zerop re) (minusp im)))
        (- (%casinh (- z)))
        (%clog (+ z (%csqrt (+ 1 (* z z))))))))
(defun %casin (z)
  ;; asin z = -i asinh(iz)
  (* #c(0 -1) (%casinh (* #c(0 1) (%fcomplex z)))))
(defun asin (x) (asin x))
(defun %asin-slow (x)
  (if (or (%complexp x) (> (abs (%check-real x)) 1)) (%casin x) (%math-op x 3)))
(defun acos (x) (acos x))
(defun %acos-slow (x)
  (if (or (%complexp x) (> (abs (%check-real x)) 1))
      (let ((z (%fcomplex x))) (- (float (/ pi 2) (realpart z)) (%casin z)))
      (%math-op x 4)))
(defun atan (y &optional (x nil xp)) (if xp (atan y x) (atan y)))
(defun %atan2-slow (y x)
  (%check-real y) (%check-real x)
  (let ((d (%math2 (%to-double y) (%to-double x) 1)))
    (if (or (%double-float-p x) (%double-float-p y)) d (%double-to-single d))))
(defun %atan-slow (y)
  (if (%complexp y)
      ;; (log(1+iz) - log(1-iz)) / 2i
      (let* ((z (%fcomplex y)) (iz (* #c(0 1) z)))
        (/ (- (%clog (+ 1 iz)) (%clog (- 1 iz))) #c(0 2)))
      (%math-op y 5)))
(defun sinh (x) (sinh x))
(defun %sinh-slow (x)
  (if (%complexp x)
      (let* ((z (%fcomplex x)) (a (realpart z)) (b (imagpart z)))
        (complex (* (sinh a) (cos b)) (* (cosh a) (sin b))))
      (%math-op x 9)))
(defun cosh (x) (cosh x))
(defun %cosh-slow (x)
  (if (%complexp x)
      (let* ((z (%fcomplex x)) (a (realpart z)) (b (imagpart z)))
        (complex (* (cosh a) (cos b)) (* (sinh a) (sin b))))
      (%math-op x 10)))
(defun tanh (x) (tanh x))
(defun %tanh-slow (x) (if (%complexp x) (/ (sinh x) (cosh x)) (%math-op x 11)))
(defun asinh (x) (asinh x))
(defun %asinh-slow (x)
  (if (%complexp x) (%casinh x) (%math-op x 12)))
(defun acosh (x) (acosh x))
(defun %acosh-slow (x)
  (if (or (%complexp x) (< (%check-real x) 1))
      (let ((z (%fcomplex x)))
        (* 2 (%clog (+ (%csqrt (/ (+ z 1) 2)) (%csqrt (/ (- z 1) 2))))))
      (%math-op x 13)))
(defun atanh (x) (atanh x))
(defun %atanh-slow (x)
  (if (or (%complexp x) (> (abs (%check-real x)) 1))
      (let ((z (%fcomplex x))) (/ (- (%clog (+ 1 z)) (%clog (- 1 z))) 2))
      (%math-op x 14)))
(defun cis (x) (complex (cos x) (sin x)))
(defun phase (x) (if (%complexp x) (atan (imagpart x) (realpart x)) (if (minusp x) (float pi (if (floatp x) x 1.0)) (* 0 (float x)))))

(defun expt (base power) (expt base power))
;;; small constant powers are products (the same products as the loop below makes)
(define-compiler-macro expt (&whole form base power)
  (cond ((eql power 2) (let ((b (gensym "B"))) `(let ((,b ,base)) (* ,b ,b))))
        ((eql power 3) (let ((b (gensym "B"))) `(let ((,b ,base)) (* ,b (* ,b ,b)))))
        ((eql power 4) (let ((b (gensym "B")) (c (gensym "C"))) `(let* ((,b ,base) (,c (* ,b ,b))) (* ,c ,c))))
        (t form)))
(defun %dexpt-fixnum (b p)
  "B a double, P a fixnum >= 0: by squaring."
  (declare (type double-float b) (type fixnum p))
  (let ((result 1d0))
    (do () ((eql p 0) result)
      (when (oddp p) (setq result (* result b)))
      (setq p (ash p -1))
      (unless (eql p 0) (setq b (* b b))))))
(defun %expt-slow (base power)
  (%check-number base) (%check-number power)
  (cond ((and (%double-float-p base) (fixnump power) (%fx> power 0)) (%dexpt-fixnum base power))
        ((eql power 0)
         (cond ((%complexp base) (if (floatp (realpart base)) (complex (float 1 (realpart base)) 0) 1))
               ((floatp base) (float 1 base))
               (t 1)))
        ((and (zerop power) (not (rationalp power)))
         ;; a float or complex zero power: 1 in the contagion type
         (let ((one (* 1 (realpart power) (realpart base))))
           (if (or (%complexp base) (%complexp power)) (complex (float 1 one) (float 0 one)) (float 1 one))))
        ((and (integerp power) (rationalp base))
         (if (minusp power)
             (/ 1 (expt base (- power)))
             ;; from the top bit of POWER down: squares, and products with
             ;; BASE (of a small base, a pass over the digits)
             (let ((result base))
               (do ((i (- (integer-length power) 2) (- i 1))) ((< i 0) result)
                 (setq result (* result result))
                 (when (logbitp i power) (setq result (* result base)))))))
        ((and (integerp power) (floatp base))
         (if (minusp power)
             ;; 1 / BASE^-POWER, unless that power is past the floats (the
             ;; result a denormalized float or zero, as SBCL's pow gives it)
             (let ((d (%to-double base)) (r 1d0) (b 0d0) (p (- power)))
               (setq b d)
               (loop (when (eql p 0) (return))
                     (when (oddp p) (setq r (%d* r b)))
                     (setq p (ash p -1))
                     (unless (eql p 0) (setq b (%d* b b))))
               (let ((q (if (or (%float-infinite-p r) (%double-nan-p r)
                                (and (%d= r 0d0) (not (%d= d 0d0))))
                            (%float-result (%math2 d (%to-double power) 0) 3)
                            (/ 1 (expt base (- power))))))
                 (if (%single-float-p base) (float q base) q)))
             (let ((result (float 1 base)) (b base) (p power))
               (do () ((eql p 0) result)
                 (when (oddp p) (setq result (* result b)))
                 (setq p (ash p -1))
                 (unless (eql p 0) (setq b (* b b)))))))
        ((and (integerp power) (%complexp base))
         (if (minusp power) (/ 1 (expt base (- power)))
             (let ((result 1)) (dotimes (i power result) (setq result (* result base))))))
        ((zerop base) (if (zerop power) 1 (* base power)))
        ((or (%complexp base) (%complexp power) (minusp base))
         (exp (* power (log base))))
        (t (let ((d (%math2 (%to-double base) (%to-double power) 0)))
             (if (or (%double-float-p base) (%double-float-p power)) d (%double-to-single d))))))

(defun decode-float (f)
  (let ((d (%to-double f)))
    (cond ((%d= d 0.0d0) (values (float 0 f) 0 (if (= (%double-sign d) 1) (float -1 f) (float 1 f))))
          ((eql (%double-exponent d) 0)
           ;; a denormalized double: decode it scaled by 2^64
           (multiple-value-bind (m e s) (decode-float (%d* d 18446744073709551616d0))
             (values m (- e 64) s)))
          (t (let* ((expo (%double-exponent d))
                    (e (- expo 1022))
                    (m (%make-double-from-parts 0 1022 (%double-mant-hi d) (%double-mant-lo d))))
               (values (if (%single-float-p f) (%double-to-single m) m) e
                       (if (= (%double-sign d) 1) (float -1 f) (float 1 f))))))))

(defun integer-decode-float (f)
  (let ((d (%to-double f)))
    (if (%d= d 0.0d0) (values 0 0 (if (= (%double-sign d) 1) -1 1))
        (let* ((expo (%double-exponent d))
               (mant (%double-mantissa d))
               (sign (if (= (%double-sign d) 1) -1 1))
               ;; (a denormalized double has the exponent of the smallest normal one)
               (e (%fx- (if (eql expo 0) 1 expo) 1075)))
          (if (%single-float-p f)
              ;; (a denormalized single: its significand of fewer bits, at
              ;; the exponent of the smallest one, as SBCL gives it)
              (let ((m (ash mant -29)) (e (%fx+ e 29)))
                (if (%fx< e -149)
                    (values (ash m (- e -149)) -149 sign)
                    (values m e sign)))
              (values mant e sign))))))

(defun scale-float (f k)
  (cond ((and (%double-float-p f) (fixnump k) (%fx<= -1022 k) (%fx<= k 1022))
         (* f (%dexpt2 k)))
        ((and (floatp f) (integerp k))
         ;; In steps: 2^K alone is no float when K is past the exponents of
         ;; normalized floats (a denormalized result, or a denormalized F).
         (let ((r f)
               (k (max -4400 (min 4400 k)))
               (up (expt (float 2 f) 100))
               (down (expt (float 2 f) -100)))
           (loop while (> k 100) do (setq r (* r up) k (- k 100)))
           (loop while (< k -100) do (setq r (* r down) k (+ k 100)))
           (* r (expt (float 2 f) k))))
        (t (* f (expt (float 2 f) k)))))
(defun float-radix (f) (declare (ignore f)) 2)
(defun float-sign (f &optional (g (float 1 f)))
  (if (= (%double-sign (%to-double f)) 1) (- (abs g)) (abs g)))
(defun float-digits (f) (if (%single-float-p f) 24 53))
(defun float-precision (f) (if (zerop f) 0 (float-digits f)))

;;; RATIONAL is a primitive (the helper makes integers and ratios within 62 bits)
(defun rational (x) (rational x))
(defun %rational-slow (x)
  (cond ((rationalp x) x)
        ((floatp x)
         (multiple-value-bind (m e s) (integer-decode-float x)
           (if (>= e 0) (* s m (ash 1 e)) (* s (/ m (ash 1 (- e)))))))
        (t (%type-error x 'real))))
(defun rationalize (x)
  ;; the simplest rational within half an ulp of X (the algorithm of CMUCL
  ;; and SBCL: the continued fraction between (2m-1)/2^(1-e) and
  ;; (2m+1)/2^(1-e), whose numerators are prime to the denominator)
  (cond ((rationalp x) x)
        ((floatp x)
         (multiple-value-bind (frac expo sign) (integer-decode-float x)
           (if (or (zerop frac) (>= expo 0))
               (if (minusp sign) (- (ash frac expo)) (ash frac expo))
               (let ((a (/ (- (* 2 frac) 1) (ash 1 (- 1 expo))))
                     (b (/ (+ (* 2 frac) 1) (ash 1 (- 1 expo))))
                     (p0 0) (q0 1) (p1 1) (q1 0))
                 (loop
                   (let ((c (ceiling a)))
                     (when (< c b)
                       (let ((top (+ (* c p1) p0)) (bot (+ (* c q1) q0)))
                         (return (/ (if (minusp sign) (- top) top) bot))))
                     (let* ((k (- c 1)) (p2 (+ (* k p1) p0)) (q2 (+ (* k q1) q0)))
                       (psetq a (/ (- b k)) b (/ (- a k)))
                       (setq p0 p1 q0 q1 p1 p2 q1 q2))))))))
        (t (%type-error x 'real))))

;;; ------------------------------------------------------------
;;; integer <-> string
;;; ------------------------------------------------------------

(defun %fixnum-to-string (n base)
  "N a fixnum other than MOST-NEGATIVE-FIXNUM, BASE in [2, 36]."
  (let* ((neg (%fx< n 0)) (x (if neg (%fx- 0 n) n)) (d 1))
    (do ((q (%fxtruncate x base) (%fxtruncate q base))) ((%fx= q 0)) (setq d (%fx+ d 1)))
    (let* ((len (if neg (%fx+ d 1) d)) (s (%make-string len #\0)))
      (when neg (%set-schar s 0 #\-))
      (do ((i (%fx- len 1) (%fx- i 1)) (k 0 (%fx+ k 1))) ((%fx= k d) s)
        (%set-schar s i (%digit-char (%fxrem x base)))
        (setq x (%fxtruncate x base))))))

;;; A large integer is printed in decimal by halves: divided by a power of
;;; ten of about half its digits, each part printed (recursively) and the low
;;; one padded with zeros.  The helper's passes by 10^9 are quadratic in
;;; divisions of an i64 (each pass over the whole number); the divisions here
;;; cost products of digits.
(defconstant +%decimal-split-bits+ 3000)
(defun %integer-to-string (n base)
  ;; (the helpers write integers within 64 bits, and of any size in base 10)
  (or (%int64-to-string n base)
      (if (eql base 10)
          (if (%fx> (integer-length n) +%decimal-split-bits+)
              (%big-decimal-string n)
              (%int-decimal-string n))
          (%bignum-to-string n base))))

(defun %big-decimal-string (n)
  (let ((neg (minusp n)))
    (let ((s (%big-decimal-digits (if neg (- n) n))))
      (if neg (concatenate 'string "-" s) s))))
(defun %integer-power (b k)
  "B^K of the integer B and the index K >= 0, by squaring (EXPT, which
takes every kind of number, is not kept for the printer of integers)."
  (let ((r 1))
    (loop
      (when (oddp k) (setq r (* r b)))
      (setq k (ash k -1))
      (when (zerop k) (return r))
      (setq b (* b b)))))
(defun %big-decimal-digits (n)
  (if (%fx<= (integer-length n) +%decimal-split-bits+)
      (%int-decimal-string n)
      (let ((k (floor (* (integer-length n) 1233) 8192))) ; about half the digits (log10 2 = 0.30103)
        (multiple-value-bind (q r) (truncate n (%integer-power 10 k))
          (let* ((hi (%big-decimal-digits q)) (lo (%big-decimal-digits r))
                 (s (make-string (+ (length hi) k) :initial-element #\0)))
            (replace s hi)
            (replace s lo :start1 (- (length s) (length lo)))
            s)))))

(defun %bignum-to-string (n base)
  "N a bignum (or MOST-NEGATIVE-FIXNUM), BASE in [2, 36].  The digits are
written from the end of a buffer: for a power of two they are bit fields of
the magnitude; otherwise a copy of the magnitude is divided in place by the
largest power of the base below 2^28 (10^8), each remainder giving that many
digits."
  (let* ((neg (%int-minusp n))
         (src (%int-mag n))
         (len (%mag-length src))
         (size (%fx+ 2 (%fxtruncate (%fx* len 32) (%fx- (integer-length base) 1))))
         (buf (%make-string size #\0))
         (pos size))
    (if (%fx= (%fxlogand base (%fx- base 1)) 0)
        ;; a power of two: K bits a digit
        (let ((k (%fx- (integer-length base) 1)) (nbits (%mag-bitlen src)))
          (do ((bit 0 (%fx+ bit k))) ((%fx>= bit nbits))
            (setq pos (%fx- pos 1))
            (%set-schar buf pos (%digit-char (%mag-bit-field src bit k)))))
        (let ((m (%limbs-prefix src len)) (chunk base) (chunk-digits 1))
          (do () ((%fx> chunk (%fxtruncate 268435455 base)))
            (setq chunk (%fx* chunk base) chunk-digits (%fx+ chunk-digits 1)))
          (do () ((%fx= len 0))
            (let ((r (if (%fx= base 10) (%mag-div-1e8 m len) (%mag-div-small m len chunk))))
              (setq len (%mag-len m))
              (if (%fx= len 0)
                  ;; the top chunk: no leading zeros
                  (do () ((%fx= r 0))
                    (setq pos (%fx- pos 1))
                    (%set-schar buf pos (%digit-char (%fxrem r base)))
                    (setq r (%fxtruncate r base)))
                  (dotimes (i chunk-digits)
                    (setq pos (%fx- pos 1))
                    (%set-schar buf pos (%digit-char (%fxrem r base)))
                    (setq r (%fxtruncate r base))))))))
    (when neg
      (setq pos (%fx- pos 1))
      (%set-schar buf pos #\-))
    (let ((s (%make-string (%fx- size pos) #\0)))
      (%string-copy s 0 buf pos (%fx- size pos))
      s)))

(defun %digit-char (d) (code-char (if (< d 10) (+ 48 d) (+ 55 d))))

;;; A Wasm helper parses a simple string (whitespace, sign, digits in an
;;; i64, the index); it gives up (%PARSE-INTEGER-FAIL) on other arguments,
;;; on an error to signal and on digits beyond 63 bits in a radix other
;;; than 10, which the Lisp function does.
(defmacro %parse-integer-call (string start end radix junk)
  (let ((s (gensym "S")) (st (gensym "START")) (e (gensym "END")) (r (gensym "RADIX")) (j (gensym "JUNK"))
        (v (gensym "V")) (i (gensym "I")))
    `(let ((,s ,string) (,st ,start) (,e ,end) (,r ,radix) (,j ,junk))
       (multiple-value-bind (,v ,i) (%parse-integer-fast ,s ,st ,e ,r ,j)
         (if (eq ,v '%parse-integer-fail)
             (%parse-integer ,s ,st ,e ,r ,j)
             (values ,v ,i))))))

(defun parse-integer (string &key (start 0) end (radix 10) junk-allowed)
  (%parse-integer-call string start end radix junk-allowed))

(defun %parse-integer (string start end radix junk-allowed)
  (when (and (%simple-string-p string) (fixnump start) (or (null end) (fixnump end))
             (fixnump radix) (<= 2 radix 36))
    (let ((e (or end (%string-length string))))
      (when (<= 0 start e (%string-length string))
        (return-from %parse-integer (%parse-integer-simple string start e radix junk-allowed)))))
  (let* ((end (or end (length string)))
         (i start) (neg nil) (value 0) (any nil)
         ;; the digits are gathered in chunks below 2^28: VALUE * MULT + CHUNK
         (chunk 0) (mult 1) (limit 0))
    (do () ((not (and (< i end) (%whitespace-char-p (char string i))))) (setq i (+ i 1)))
    (when (< i end)
      (cond ((char= (char string i) #\-) (setq neg t i (+ i 1)))
            ((char= (char string i) #\+) (setq i (+ i 1)))))
    (do () ((>= i end))
      (let ((d (digit-char-p (char string i) radix)))
        (unless d (return))
        (when (eql limit 0) (setq limit (%fxtruncate 268435455 radix)))
        (when (%fx> mult limit)
          (setq value (+ (* value mult) chunk) chunk 0 mult 1))
        (setq chunk (%fx+ (%fx* chunk radix) d) mult (%fx* mult radix) any t i (+ i 1))))
    (setq value (if (eql value 0) chunk (+ (* value mult) chunk)))
    ;; with JUNK-ALLOWED the index is that of the character after the digits
    (unless (and any junk-allowed)
      (do () ((not (and (< i end) (%whitespace-char-p (char string i))))) (setq i (+ i 1))))
    (cond ((and any (or junk-allowed (= i end))) (values (if neg (- value) value) i))
          (junk-allowed (values nil i))
          (t (error 'parse-error-simple :format-control "Cannot parse integer from ~S"
                                         :format-arguments (list string))))))

;;; For each radix: the number of digits that always make a fixnum, and RADIX
;;; to that power.  The tables are made when first needed.
(defvar *%fixnum-digit-capacities* nil)
(defvar *%fixnum-digit-powers* nil)

(defun %make-fixnum-digit-tables ()
  (let ((capacities (%make-simple-vector 37 0)) (powers (%make-simple-vector 37 1)))
    (do ((r 2 (+ r 1))) ((> r 36))
      (let ((limit (truncate most-positive-fixnum r)) (p 1) (k 0))
        (do () ((> p limit)) (setq p (* p r) k (+ k 1)))
        (%set-svref capacities r k)
        (%set-svref powers r p)))
    (setq *%fixnum-digit-powers* powers
          *%fixnum-digit-capacities* capacities)))

(defun %fixnum-digit-capacity (radix)
  "The number of digits in RADIX (2 to 36) that always make a fixnum."
  (%svref (or *%fixnum-digit-capacities* (%make-fixnum-digit-tables)) radix))

(defun %fixnum-power (radix k)
  "RADIX^K, a fixnum (K is at most the digit capacity of RADIX)."
  (declare (fixnum radix k))
  (if (eql k (the fixnum (%fixnum-digit-capacity radix)))
      (%svref *%fixnum-digit-powers* radix)
      (let ((p 1))
        (declare (fixnum p))
        (dotimes (i k p) (setq p (* p radix))))))

(defun %parse-integer-simple (string start end radix junk-allowed)
  "PARSE-INTEGER for a simple string and valid bounds."
  ;; The digits are accumulated in a fixnum (SMALL, of K digits); when it is
  ;; full, it is added to VALUE: an integer beyond the fixnums costs one
  ;; multiplication per group of digits, not one per digit.  Indices, codes
  ;; and SMALL are fixnums by construction (K < KMAX digits always make a
  ;; fixnum): their arithmetic is the unchecked one.
  ;; In base 10, more than 8 digits are read again at the end by a Wasm
  ;; helper, which gathers 18 in an i64 or makes the limbs at once.
  (let ((i start) (neg nil) (small 0) (k 0) (value nil) (any nil) (big nil) (dstart 0)
        (kmax (if (eql radix 10) 8 (%fixnum-digit-capacity radix))))
    (declare (fixnum dstart))
    (macrolet ((whitespace-p (code)
                 `(let ((code ,code)) (or (eql code 32) (and (%fx<= 9 code) (%fx<= code 13) (not (eql code 11))))))
               (skip-whitespace ()
                 `(do () ((not (and (%fx< i end) (whitespace-p (%char-code (%schar string i))))))
                    (setq i (%fx+ i 1)))))
      (skip-whitespace)
      (when (%fx< i end)
        (let ((c (%schar string i)))
          (cond ((eq c #\-) (setq neg t i (%fx+ i 1)))
                ((eq c #\+) (setq i (%fx+ i 1))))))
      (setq dstart i)
      (loop
        (when (%fx>= i end) (return))
        (let* ((code (%char-code (%schar string i)))
               (d (cond ((%fx< code 48) 99)
                        ((%fx<= code 57) (%fx- code 48))
                        ((%fx< code 65) 99)
                        ((%fx<= code 90) (%fx- code 55))
                        ((%fx< code 97) 99)
                        ((%fx<= code 122) (%fx- code 87))
                        (t 99))))
          (when (%fx>= d radix) (return))
          (when (eql k kmax)
            (if (eql radix 10)
                (setq big t small 0 k 0)
                (setq value (if value (+ (* value (%fixnum-power radix k)) small) small) small 0 k 0)))
          (setq small (%fx+ (%fx* small radix) d) k (%fx+ k 1))
          (setq any t i (%fx+ i 1))))
      (let ((dend i))
        (declare (fixnum dend))
        ;; with JUNK-ALLOWED the index is that of the character after the digits
        (unless (and any junk-allowed) (skip-whitespace))
        (cond ((and any (or junk-allowed (eql i end)))
               (values (if big
                           (%decimal-integer string dstart dend neg)
                           (let ((v (if value (+ (* value (%fixnum-power radix k)) small) small)))
                             (if neg (- v) v)))
                       i))
              (junk-allowed (values nil i))
              (t (error 'parse-error-simple :format-control "Cannot parse integer from ~S"
                                             :format-arguments (list string))))))))

;;; a call with literal keywords does not parse a keyword list
(define-compiler-macro parse-integer (&whole form string &rest keys)
  (let ((start 0) (end nil) (radix 10) (junk nil) (seen nil) (temps nil) (ok t))
    (do ((l keys (cddr l))) ((null l))
      (let ((key (car l)))
        (if (and (consp (cdr l)) (member key '(:start :end :radix :junk-allowed)) (not (member key seen)))
            (let ((g (gensym "V")))
              (push key seen)
              (push (list g (cadr l)) temps)
              (case key (:start (setq start g)) (:end (setq end g)) (:radix (setq radix g)) (t (setq junk g))))
            (progn (setq ok nil) (return)))))
    (if ok
        (let ((s (gensym "STRING")))
          `(let* ((,s ,string) ,@(nreverse temps))
             (%parse-integer-call ,s ,start ,end ,radix ,junk)))
        form)))

(defun %whitespace-char-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

