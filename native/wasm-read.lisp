;;;; native/wasm-read.lisp — a reader of WebAssembly binaries (the subset
;;;; that Clysm writes: GC types, exception handling with exnref, tail
;;;; calls, a few SIMD operators), for the native back end (native/wasm-c.lisp)
;;;;
;;;; The module is read into a WMOD; each function's code into a tree of
;;;; instructions, structured instructions holding their bodies:
;;;;   (:block BT . BODY) (:loop BT . BODY) (:if BT THEN ELSE)
;;;;   (:try_table BT CATCHES . BODY)
;;;; and the other instructions as (OP . IMMEDIATES), or OP alone.  A block
;;;; type BT is NIL (no values), a value type, or (:type INDEX).  A value
;;;; type is :i32 :i64 :f32 :f64 :v128 or (:ref NULLABLE HEAP-TYPE), a heap
;;;; type an index or one of :func :extern :any :eq :i31 :struct :array
;;;; :none :nofunc :noextern :exn :noexn.

(defpackage :clysm-native (:use :cl))
(in-package :clysm-native)

(defstruct wtype
  kind            ; :func :struct :array
  params results  ; of a :func
  fields          ; of a :struct: list of (storage-type mutable-p); of an :array, one
  super           ; the index of its supertype, or NIL
  final
  rec)            ; the index of the first type of its recursion group

(defstruct wfunc
  index name type-index
  import          ; (module . field) of an imported function
  locals          ; the value types of the locals after the parameters
  body)

(defstruct wmod
  (types (make-array 0 :adjustable t :fill-pointer 0))
  (funcs (make-array 0 :adjustable t :fill-pointer 0))     ; imported first
  (nimported-funcs 0)
  (globals (make-array 0 :adjustable t :fill-pointer 0))   ; (type mutable init import)
  (tags (make-array 0 :adjustable t :fill-pointer 0))      ; type index
  (tables nil)                                             ; list of (reftype min max init)
  (memory nil)                                             ; (min max) or NIL
  (memory-import nil)
  (exports nil)                                            ; (name kind index)
  (start nil)
  (elems nil)                                              ; (mode table offset-expr reftype items)
  (datas (make-array 0 :adjustable t :fill-pointer 0))     ; (mode offset-expr octets)
  (global-names (make-hash-table)))

;;; ------------------------------------------------------------
;;; Octets
;;; ------------------------------------------------------------

(defvar *octets*)
(defvar *pos*)
(declaim (type (simple-array (unsigned-byte 8) (*)) *octets*) (type fixnum *pos*))

(defun u8 () (prog1 (aref *octets* *pos*) (incf *pos*)))

(defun uleb ()
  (let ((result 0) (shift 0))
    (loop (let ((b (u8)))
            (setf result (logior result (ash (logand b #x7F) shift)))
            (incf shift 7)
            (when (< b #x80) (return result))))))

(defun sleb ()
  (let ((result 0) (shift 0) b)
    (loop (setf b (u8))
          (setf result (logior result (ash (logand b #x7F) shift)))
          (incf shift 7)
          (when (< b #x80) (return)))
    (if (logbitp 6 b) (- result (ash 1 shift)) result)))

(defun read-name ()
  (let* ((n (uleb))
         (s (sb-ext:octets-to-string *octets* :external-format :utf-8 :start *pos* :end (+ *pos* n))))
    (incf *pos* n)
    s))

(defun read-vec (fn) (loop repeat (uleb) collect (funcall fn)))

(defun fixed-octets (n) (prog1 (subseq *octets* *pos* (+ *pos* n)) (incf *pos* n)))

(defun le-integer (n)
  (let ((v 0)) (dotimes (i n v) (setf v (logior v (ash (u8) (* 8 i)))))))

;;; ------------------------------------------------------------
;;; Types
;;; ------------------------------------------------------------

(defparameter *abs-heap-types*
  '((#x70 . :func) (#x6F . :extern) (#x6E . :any) (#x6D . :eq) (#x6C . :i31) (#x6B . :struct)
    (#x6A . :array) (#x71 . :none) (#x72 . :noextern) (#x73 . :nofunc) (#x69 . :exn) (#x74 . :noexn)))

(defun heap-type-from (code)
  ;; CODE is the s33 read: a type index (>= 0) or an abstract type (negative)
  (if (>= code 0) code
      (or (cdr (assoc (logand code #x7F) *abs-heap-types*))
          (error "wasm-read: unknown heap type ~X" code))))

(defun read-heap-type () (heap-type-from (sleb)))

(defun read-valtype-from (b)
  (case b
    (#x7F :i32) (#x7E :i64) (#x7D :f32) (#x7C :f64) (#x7B :v128)
    (#x63 (list :ref t (read-heap-type)))
    (#x64 (list :ref nil (read-heap-type)))
    (t (let ((abs (cdr (assoc b *abs-heap-types*))))
         (if abs (list :ref t abs) (error "wasm-read: unknown value type ~X at ~D" b *pos*))))))

(defun read-valtype () (read-valtype-from (u8)))

(defun read-storage-type ()
  (let ((b (u8)))
    (case b (#x78 :i8) (#x77 :i16) (t (read-valtype-from b)))))

(defun read-field () (let ((st (read-storage-type))) (list st (= (u8) 1))))

(defun read-comptype (b)
  (ecase b
    (#x60 (make-wtype :kind :func :params (read-vec #'read-valtype) :results (read-vec #'read-valtype)))
    (#x5F (make-wtype :kind :struct :fields (read-vec #'read-field)))
    (#x5E (make-wtype :kind :array :fields (list (read-field))))))

(defun read-subtype (rec)
  (let* ((b (u8))
         (ty (case b
               ((#x50 #x4F)
                (let* ((supers (read-vec #'uleb)) (ty (read-comptype (u8))))
                  (setf (wtype-super ty) (first supers) (wtype-final ty) (= b #x4F))
                  ty))
               (t (let ((ty (read-comptype b))) (setf (wtype-final ty) t) ty)))))
    (setf (wtype-rec ty) rec)
    ty))

(defun read-type-section (m)
  (dotimes (i (uleb))
    (let ((types (wmod-types m)))
      (if (= (aref *octets* *pos*) #x4E)
          (progn (u8)
                 (let ((rec (fill-pointer types)))
                   (dotimes (j (uleb)) (vector-push-extend (read-subtype rec) types))))
          (vector-push-extend (read-subtype (fill-pointer types)) types)))))

(defun read-limits ()
  (let ((flags (u8)))
    (list (uleb) (if (logbitp 0 flags) (uleb) nil))))

;;; ------------------------------------------------------------
;;; Instructions
;;; ------------------------------------------------------------

(defparameter *numeric-ops*
  ;; 0x45 .. 0xC4
  #(:i32.eqz :i32.eq :i32.ne :i32.lt_s :i32.lt_u :i32.gt_s :i32.gt_u :i32.le_s :i32.le_u :i32.ge_s :i32.ge_u
    :i64.eqz :i64.eq :i64.ne :i64.lt_s :i64.lt_u :i64.gt_s :i64.gt_u :i64.le_s :i64.le_u :i64.ge_s :i64.ge_u
    :f32.eq :f32.ne :f32.lt :f32.gt :f32.le :f32.ge
    :f64.eq :f64.ne :f64.lt :f64.gt :f64.le :f64.ge
    :i32.clz :i32.ctz :i32.popcnt :i32.add :i32.sub :i32.mul :i32.div_s :i32.div_u :i32.rem_s :i32.rem_u
    :i32.and :i32.or :i32.xor :i32.shl :i32.shr_s :i32.shr_u :i32.rotl :i32.rotr
    :i64.clz :i64.ctz :i64.popcnt :i64.add :i64.sub :i64.mul :i64.div_s :i64.div_u :i64.rem_s :i64.rem_u
    :i64.and :i64.or :i64.xor :i64.shl :i64.shr_s :i64.shr_u :i64.rotl :i64.rotr
    :f32.abs :f32.neg :f32.ceil :f32.floor :f32.trunc :f32.nearest :f32.sqrt
    :f32.add :f32.sub :f32.mul :f32.div :f32.min :f32.max :f32.copysign
    :f64.abs :f64.neg :f64.ceil :f64.floor :f64.trunc :f64.nearest :f64.sqrt
    :f64.add :f64.sub :f64.mul :f64.div :f64.min :f64.max :f64.copysign
    :i32.wrap_i64 :i32.trunc_f32_s :i32.trunc_f32_u :i32.trunc_f64_s :i32.trunc_f64_u
    :i64.extend_i32_s :i64.extend_i32_u :i64.trunc_f32_s :i64.trunc_f32_u :i64.trunc_f64_s :i64.trunc_f64_u
    :f32.convert_i32_s :f32.convert_i32_u :f32.convert_i64_s :f32.convert_i64_u :f32.demote_f64
    :f64.convert_i32_s :f64.convert_i32_u :f64.convert_i64_s :f64.convert_i64_u :f64.promote_f32
    :i32.reinterpret_f32 :i64.reinterpret_f64 :f32.reinterpret_i32 :f64.reinterpret_i64
    :i32.extend8_s :i32.extend16_s :i64.extend8_s :i64.extend16_s :i64.extend32_s))

(defparameter *memory-ops*
  ;; 0x28 .. 0x3E
  #(:i32.load :i64.load :f32.load :f64.load :i32.load8_s :i32.load8_u :i32.load16_s :i32.load16_u
    :i64.load8_s :i64.load8_u :i64.load16_s :i64.load16_u :i64.load32_s :i64.load32_u
    :i32.store :i64.store :f32.store :f64.store :i32.store8 :i32.store16 :i64.store8 :i64.store16 :i64.store32))

(defparameter *simd-ops*
  '((#x0C . :v128.const) (#x11 . :i32x4.splat) (#x12 . :i64x2.splat)
    (#x1B . :i32x4.extract_lane) (#x1D . :i64x2.extract_lane)
    (#x4D . :v128.not) (#x4E . :v128.and) (#x4F . :v128.andnot) (#x50 . :v128.or) (#x51 . :v128.xor)
    (#xCE . :i64x2.add) (#xD1 . :i64x2.sub) (#xCB . :i64x2.shl) (#xCC . :i64x2.shr_s) (#xCD . :i64x2.shr_u)
    (#xD5 . :i64x2.mul) (#xAE . :i32x4.add) (#xB1 . :i32x4.sub)
    (#xDC . :i64x2.extmul_low_i32x4_s) (#xDD . :i64x2.extmul_high_i32x4_s)
    (#xDE . :i64x2.extmul_low_i32x4_u) (#xDF . :i64x2.extmul_high_i32x4_u)))

(defun read-blocktype ()
  (let ((b (aref *octets* *pos*)))
    (cond ((= b #x40) (u8) nil)
          ((or (member b '(#x7F #x7E #x7D #x7C #x7B #x63 #x64))
               (assoc b *abs-heap-types*))
           (read-valtype))
          (t (list :type (sleb))))))

(defun read-memarg ()
  (let ((align (uleb)))
    (when (logbitp 6 align) (uleb))     ; a memory index (multi-memory)
    (uleb)))

(defun read-expr ()
  "Instructions up to the END that closes them (which is read)."
  (multiple-value-bind (body end) (read-instrs)
    (assert (eq end :end))
    body))

(defun read-instrs ()
  "Instructions up to END or ELSE: (values instructions :end/:else)."
  (let ((out nil))
    (loop
      (let ((op (u8)))
        (case op
          (#x0B (return (values (nreverse out) :end)))
          (#x05 (return (values (nreverse out) :else)))
          (t (push (read-instr op) out)))))))

(defun read-instr (op)
  (cond
    ((<= #x45 op #xC4) (aref *numeric-ops* (- op #x45)))
    ((<= #x28 op #x3E) (list (aref *memory-ops* (- op #x28)) (read-memarg)))
    (t
     (case op
       (#x00 :unreachable) (#x01 :nop) (#x0F :return) (#x1A :drop) (#x1B :select) (#x0A :throw_ref)
       ((#x02 #x03)
        (let ((bt (read-blocktype)))
          (list* (if (= op 2) :block :loop) bt (read-expr))))
       (#x04
        (let ((bt (read-blocktype)))
          (multiple-value-bind (then end) (read-instrs)
            (list :if bt then (if (eq end :else) (read-expr) nil)))))
       (#x1F
        (let* ((bt (read-blocktype))
               (catches (read-vec (lambda ()
                                    (let ((kind (u8)))
                                      (ecase kind
                                        (0 (list :catch (uleb) (uleb)))
                                        (1 (list :catch_ref (uleb) (uleb)))
                                        (2 (list :catch_all (uleb)))
                                        (3 (list :catch_all_ref (uleb)))))))))
          (list* :try_table bt catches (read-expr))))
       (#x08 (list :throw (uleb)))
       (#x0C (list :br (uleb)))
       (#x0D (list :br_if (uleb)))
       (#x0E (let ((labels (read-vec #'uleb))) (list :br_table labels (uleb))))
       (#x10 (list :call (uleb)))
       (#x12 (list :return_call (uleb)))
       (#x14 (list :call_ref (uleb)))
       (#x15 (list :return_call_ref (uleb)))
       (#x1C (list :select-t (read-vec #'read-valtype)))
       (#x20 (list :local.get (uleb)))
       (#x21 (list :local.set (uleb)))
       (#x22 (list :local.tee (uleb)))
       (#x23 (list :global.get (uleb)))
       (#x24 (list :global.set (uleb)))
       (#x25 (list :table.get (uleb)))
       (#x26 (list :table.set (uleb)))
       (#x3F (u8) :memory.size)
       (#x40 (u8) :memory.grow)
       (#x41 (list :i32.const (sleb)))
       (#x42 (list :i64.const (sleb)))
       (#x43 (list :f32.const (le-integer 4)))
       (#x44 (list :f64.const (le-integer 8)))
       (#xD0 (list :ref.null (read-heap-type)))
       (#xD1 :ref.is_null)
       (#xD2 (list :ref.func (uleb)))
       (#xD3 :ref.eq)
       (#xD4 :ref.as_non_null)
       (#xD5 (list :br_on_null (uleb)))
       (#xD6 (list :br_on_non_null (uleb)))
       (#xFB (read-gc-instr (uleb)))
       (#xFC (read-fc-instr (uleb)))
       (#xFD (read-simd-instr (uleb)))
       (t (error "wasm-read: unknown opcode ~X at ~D" op *pos*))))))

(defun read-gc-instr (sub)
  (case sub
    (0 (list :struct.new (uleb)))
    (1 (list :struct.new_default (uleb)))
    (2 (list :struct.get (uleb) (uleb)))
    (3 (list :struct.get_s (uleb) (uleb)))
    (4 (list :struct.get_u (uleb) (uleb)))
    (5 (list :struct.set (uleb) (uleb)))
    (6 (list :array.new (uleb)))
    (7 (list :array.new_default (uleb)))
    (8 (list :array.new_fixed (uleb) (uleb)))
    (9 (list :array.new_data (uleb) (uleb)))
    (10 (list :array.new_elem (uleb) (uleb)))
    (11 (list :array.get (uleb)))
    (12 (list :array.get_s (uleb)))
    (13 (list :array.get_u (uleb)))
    (14 (list :array.set (uleb)))
    (15 :array.len)
    (16 (list :array.fill (uleb)))
    (17 (list :array.copy (uleb) (uleb)))
    (18 (list :array.init_data (uleb) (uleb)))
    (19 (list :array.init_elem (uleb) (uleb)))
    (20 (list :ref.test nil (read-heap-type)))
    (21 (list :ref.test t (read-heap-type)))
    (22 (list :ref.cast nil (read-heap-type)))
    (23 (list :ref.cast t (read-heap-type)))
    ((24 25)
     (let* ((flags (u8)) (label (uleb)) (h1 (read-heap-type)) (h2 (read-heap-type)))
       (list (if (= sub 24) :br_on_cast :br_on_cast_fail) label
             (list :ref (logbitp 0 flags) h1) (list :ref (logbitp 1 flags) h2))))
    (26 :any.convert_extern)
    (27 :extern.convert_any)
    (28 :ref.i31)
    (29 :i31.get_s)
    (30 :i31.get_u)
    (t (error "wasm-read: unknown GC opcode ~D" sub))))

(defun read-fc-instr (sub)
  (case sub
    (0 :i32.trunc_sat_f32_s) (1 :i32.trunc_sat_f32_u) (2 :i32.trunc_sat_f64_s) (3 :i32.trunc_sat_f64_u)
    (4 :i64.trunc_sat_f32_s) (5 :i64.trunc_sat_f32_u) (6 :i64.trunc_sat_f64_s) (7 :i64.trunc_sat_f64_u)
    (8 (prog1 (list :memory.init (uleb)) (u8)))
    (9 (list :data.drop (uleb)))
    (10 (u8) (u8) :memory.copy)
    (11 (u8) :memory.fill)
    (15 (list :table.grow (uleb)))
    (16 (list :table.size (uleb)))
    (17 (list :table.fill (uleb)))
    (t (error "wasm-read: unknown 0xFC opcode ~D" sub))))

(defun read-simd-instr (sub)
  (case sub
    (0 (list :v128.load (read-memarg)))
    (11 (list :v128.store (read-memarg)))
    (12 (list :v128.const (le-integer 16)))
    ((#x15 #x16 #x17 #x18 #x19 #x1A #x1B #x1C #x1D #x1E #x1F #x20 #x21 #x22)
     (list (or (cdr (assoc sub *simd-ops*)) (list :simd sub)) (u8)))
    (t (or (cdr (assoc sub *simd-ops*)) (error "wasm-read: unknown SIMD opcode ~X" sub)))))

;;; ------------------------------------------------------------
;;; Sections
;;; ------------------------------------------------------------

(defun read-module (octets)
  (let ((*octets* (coerce octets '(simple-array (unsigned-byte 8) (*))))
        (*pos* 8)
        (m (make-wmod))
        (func-types nil))
    (assert (equalp (subseq *octets* 0 4) #(0 #x61 #x73 #x6D)))
    (loop while (< *pos* (length *octets*)) do
      (let* ((id (u8)) (size (uleb)) (end (+ *pos* size)))
        (case id
          (0 (let ((name (read-name)))
               (when (string= name "name") (read-name-section m end))))
          (1 (read-type-section m))
          (2 (dotimes (i (uleb))
               (let* ((module (read-name)) (field (read-name)) (kind (u8)))
                 (ecase kind
                   (0 (let ((f (make-wfunc :index (fill-pointer (wmod-funcs m)) :type-index (uleb)
                                           :import (cons module field))))
                        (vector-push-extend f (wmod-funcs m))
                        (incf (wmod-nimported-funcs m))))
                   (1 (push (list (read-valtype) (read-limits) nil (cons module field)) (wmod-tables m)))
                   (2 (setf (wmod-memory m) (read-limits) (wmod-memory-import m) (cons module field)))
                   (3 (let* ((ty (read-valtype)) (mut (= (u8) 1)))
                        (vector-push-extend (list ty mut nil (cons module field)) (wmod-globals m))))
                   (4 (u8) (vector-push-extend (uleb) (wmod-tags m)))))))
          (3 (setf func-types (read-vec #'uleb)))
          (4 (dotimes (i (uleb))
               (if (= (aref *octets* *pos*) #x40)
                   (progn (u8) (u8)
                          (let* ((ty (read-valtype)) (lim (read-limits)))
                            (setf (wmod-tables m) (append (wmod-tables m) (list (list ty lim (read-expr)))))))
                   (let* ((ty (read-valtype)) (lim (read-limits)))
                     (setf (wmod-tables m) (append (wmod-tables m) (list (list ty lim nil))))))))
          (5 (dotimes (i (uleb)) (setf (wmod-memory m) (read-limits))))
          (6 (dotimes (i (uleb))
               (let* ((ty (read-valtype)) (mut (= (u8) 1)))
                 (vector-push-extend (list ty mut (read-expr) nil) (wmod-globals m)))))
          (7 (setf (wmod-exports m)
                   (read-vec (lambda () (let* ((name (read-name)) (kind (u8))) (list name kind (uleb)))))))
          (8 (setf (wmod-start m) (uleb)))
          (9 (setf (wmod-elems m) (read-vec #'read-elem)))
          (10 (let ((n (uleb)) (base (wmod-nimported-funcs m)))
                (assert (= n (length func-types)))
                (loop for ti in func-types for i from 0
                      do (let* ((body-size (uleb)) (body-end (+ *pos* body-size))
                                (locals (loop repeat (uleb)
                                              nconc (let ((count (uleb)) (ty (read-valtype)))
                                                      (make-list count :initial-element ty))))
                                (body (read-expr)))
                           (assert (= *pos* body-end))
                           (vector-push-extend (make-wfunc :index (+ base i) :type-index ti
                                                           :locals locals :body body)
                                               (wmod-funcs m))))))
          (11 (dotimes (i (uleb))
                (let ((flags (uleb)))
                  (ecase flags
                    (0 (let ((e (read-expr))) (vector-push-extend (list :active e (fixed-octets (uleb))) (wmod-datas m))))
                    (1 (vector-push-extend (list :passive nil (fixed-octets (uleb))) (wmod-datas m)))
                    (2 (uleb) (let ((e (read-expr)))
                                (vector-push-extend (list :active e (fixed-octets (uleb))) (wmod-datas m))))))))
          (12 (uleb))
          (13 (dotimes (i (uleb)) (u8) (vector-push-extend (uleb) (wmod-tags m)))))
        (setf *pos* end)))
    (when (wmod-tables m)
      ;; (imported tables were pushed in front, in reverse)
      (setf (wmod-tables m) (wmod-tables m)))
    m))

(defun read-elem ()
  (let ((flags (uleb)))
    (flet ((funcs () (mapcar (lambda (i) `((:ref.func ,i))) (read-vec #'uleb)))
           (exprs () (read-vec #'read-expr)))
      (ecase flags
        (0 (let ((off (read-expr))) (list :active 0 off '(:ref nil :func) (funcs))))
        (1 (u8) (list :passive nil nil '(:ref nil :func) (funcs)))
        (2 (let* ((tab (uleb)) (off (read-expr))) (u8) (list :active tab off '(:ref nil :func) (funcs))))
        (3 (u8) (list :declarative nil nil '(:ref nil :func) (funcs)))
        (4 (let ((off (read-expr))) (list :active 0 off '(:ref t :func) (exprs))))
        (5 (let ((ty (read-valtype))) (list :passive nil nil ty (exprs))))
        (6 (let* ((tab (uleb)) (off (read-expr)) (ty (read-valtype))) (list :active tab off ty (exprs))))
        (7 (let ((ty (read-valtype))) (list :declarative nil nil ty (exprs))))))))

(defun read-name-section (m end)
  (loop while (< *pos* end) do
    (let* ((id (u8)) (size (uleb)) (sub-end (+ *pos* size)))
      (case id
        (1 (dotimes (i (uleb))
             (let* ((idx (uleb)) (name (read-name)))
               (when (< idx (length (wmod-funcs m)))
                 (setf (wfunc-name (aref (wmod-funcs m) idx)) name)))))
        (7 (dotimes (i (uleb))
             (let* ((idx (uleb)) (name (read-name)))
               (setf (gethash idx (wmod-global-names m)) name)))))
      (setf *pos* sub-end))))

(defun read-module-file (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      (read-module v))))
