;;;; struct.lisp — DEFSTRUCT

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; slot spec: (name initform type read-only)
  (defun %parse-struct-slot (s)
    (if (consp s)
        (list (car s) (cadr s) (getf (cddr s) :type t) (getf (cddr s) :read-only))
        (list s nil t nil)))

  (defun %struct-opt (options key)
    (dolist (o options nil)
      (cond ((and (consp o) (eq (car o) key)) (return o))
            ((eq o key) (return (list o))))))

  (defun %struct-opts (options key)
    (let ((r nil))
      (dolist (o options (reverse r))
        (cond ((and (consp o) (eq (car o) key)) (push o r))
              ((eq o key) (push (list o) r))))))

  ;; A slot is matched with a BOA variable by name, not by symbol: an
  ;; included structure's slots may come from another package.
  (defun %slot-named (var slots)
    (dolist (s slots nil)
      (when (string= (symbol-name (car s)) (symbol-name var)) (return s))))

  (defun %boa-var-named (slot-name vars)
    (dolist (v vars nil)
      (when (string= (symbol-name v) (symbol-name slot-name)) (return v))))

  (defun %boa-lambda-list (ll slots)
    ;; supply slot initforms as defaults for optional/key params
    (let ((state nil) (r nil))
      (dolist (x ll (reverse r))
        (cond ((member x lambda-list-keywords) (setq state x) (push x r))
              ((and (member state '(&optional &key)) (symbolp x))
               (let ((sl (%slot-named x slots)))
                 (push (if sl (list x (cadr sl)) x) r)))
              ((and (member state '(&optional &key)) (consp x) (null (cdr x)))
               (let* ((var (if (consp (car x)) (cadr (car x)) (car x))) (sl (%slot-named var slots)))
                 (push (if sl (list (car x) (cadr sl)) x) r)))
              ((and (eq state '&aux) (symbolp x)) (push x r))
              (t (push x r))))))

  (defun %ll-bound-vars (ll)
    (let ((r nil))
      (dolist (x ll r)
        (unless (member x lambda-list-keywords)
          (let ((v (if (consp x) (car x) x)))
            (push (if (consp v) (cadr v) v) r))))))

  ;; A structure description, recorded at compile time for :INCLUDE:
  ;;   (type slots size names)
  ;; TYPE is NIL for structure classes, LIST or VECTOR otherwise; each slot is
  ;; (name initform type read-only index); NAMES is an alist (index . name) of
  ;; the names stored in a named typed structure (its own and included ones).
  (defun %struct-description (name) (get name '%struct-description))

  ;; A structure class of 1 to 32 slots keeps them in
  ;; fields of its own (the Wasm types $si1 ... in src/layout.lisp, whose
  ;; +STRUCT-INLINE-MAX+ this is), a larger one in a slot vector.
  (defun %struct-field-slots-p (size) (and (<= 1 size) (<= size 32)))
  (defun %double-slot-type-p (type) (member type '(double-float long-float)))
  (defun %slot-storage-kind (s)
    (let ((range (nth 6 s)))
      (cond ((%double-slot-type-p (third s)) :d)
            ((and (eq (nth 5 s) :integer) (not (eq (third s) 'fixnum))
                  (integerp (second range)) (integerp (third range))
                  (<= (- (ash 1 63)) (second range) (third range) (1- (ash 1 63)))
                  (or (< (second range) (- (ash 1 31))) (>= (third range) (ash 1 32))))
             :i)
            ((and (eq (nth 5 s) :integer)
                  (integerp (second range)) (integerp (third range))
                  (<= 0 (second range) (third range) (1- (ash 1 64)))
                  (>= (third range) (ash 1 63)))
             :u)
            (t :e))))
  ;; the number of field slots of a structure of the shape SHAPE (0: none)
  (defun %shape-field-slots (shape) (if (integerp shape) (mod shape 64) 0))

  ;; TYPE after the types defined by DEFTYPE (known now)
  (defun %slot-type-expansion (type)
    (let ((spec type))
      (dotimes (i 8 spec)
        (let ((head (if (consp spec) (car spec) spec)))
          (if (and (symbolp head) head (get head '%deftype))
              ;; (HANDLER-CASE is defined after this file: cond.lisp)
              (let ((r (and (fboundp '%deftype-expansion-list)
                            (funcall '%deftype-expansion-list head (if (consp spec) (cdr spec) nil)))))
                (if (and r (not (equal (car r) spec))) (setq spec (car r)) (return spec)))
              (return spec))))))

  ;; What a slot of TYPE holds that compiled reads trust, so that it is
  ;; checked where it is written: :ARRAY (a simple array), the name of a
  ;; structure class (SELF, the one being defined, whose shape is
  ;; SELF-FIELDS, or one defined before), else NIL.
  (defun %slot-check-kind (type &optional self)
    (let ((spec (%slot-type-expansion type)))
      (cond ((member (if (consp spec) (car spec) spec)
                     '(simple-array simple-vector simple-string simple-base-string))
             :array)
            ((and spec (symbolp spec) (not (eq spec t))
                  (or (eq spec self)
                      (let ((d (get spec '%struct-description))) (and (consp d) (null (car d))))))
             spec)
            ((%slot-integer-type spec) :integer)
            (t nil))))

  ;; An integer type as (INTEGER lo hi) (* for no bound), or NIL.  A FIXNUM
  ;; is SBCL's (62 bits; Clysm's are 30 bits, and code written for SBCL
  ;; stores larger integers in slots declared FIXNUM).
  (defun %slot-integer-type (spec)
    (when (and (consp spec) (eq (car spec) 'and) (cdr spec))
      (let ((lo '*) (hi '*))
        (dolist (part (cdr spec))
          (let ((range (%slot-integer-type (%slot-type-expansion part))))
            ;; A non-interval restriction, such as SATISFIES, must still
            ;; go through the original type handling.
            (unless range (return-from %slot-integer-type nil))
            (when (integerp (second range))
              (setq lo (if (integerp lo) (max lo (second range)) (second range))))
            (when (integerp (third range))
              (setq hi (if (integerp hi) (min hi (third range)) (third range))))))
        (return-from %slot-integer-type
          (unless (and (integerp lo) (integerp hi) (> lo hi))
            (list 'integer lo hi)))))
    (flet ((bound (b inc)
             (cond ((or (null b) (eq b '*)) '*)
                   ((integerp b) b)
                   ((and (consp b) (integerp (car b)) (null (cdr b))) (+ (car b) inc))
                   (t :bad))))
      (let* ((head (if (consp spec) (car spec) spec))
             (args (if (consp spec) (cdr spec) nil))
             (n (car args))
             (r (case head
                  (fixnum (and (null args) (list (- (expt 2 61)) (- (expt 2 61) 1))))
                  (bit (and (null args) (list 0 1)))
                  (integer (and (listp args) (<= (length args) 2)
                                (list (bound (car args) 1) (bound (cadr args) -1))))
                  (unsigned-byte (cond ((or (null args) (eq n '*)) (list 0 '*))
                                       ((and (integerp n) (plusp n) (null (cdr args))) (list 0 (- (expt 2 n) 1)))))
                  (signed-byte (cond ((or (null args) (eq n '*)) (list '* '*))
                                     ((and (integerp n) (plusp n) (null (cdr args)))
                                      (list (- (expt 2 (- n 1))) (- (expt 2 (- n 1)) 1)))))
                  (mod (and (integerp n) (plusp n) (null (cdr args)) (list 0 (- n 1)))))))
        (and r (not (member :bad r)) (cons 'integer r)))))

  ;; A slot entry (name initform type read-only index kind ctype): KIND is
  ;; what %SLOT-CHECK-KIND gives for the type CTYPE, which is checked where
  ;; the slot is written and trusted where it is read (NIL and NIL: none).
  ;; An included slot whose type the structure restates keeps the included
  ;; one's check unless its own is one (the included structure's accessors,
  ;; which check the included type, write it in its instances too).
  (defun %slot-check-ctype (kind type)
    (if (eq kind :integer) (%slot-integer-type (%slot-type-expansion type)) type))
  (defun %slot-with-check (s self)
    (let ((kind (%slot-check-kind (caddr s) self)))
      (append (subseq s 0 5) (if kind (list kind (%slot-check-ctype kind (caddr s))) (list nil nil)))))
  (defun %included-slot-with-check (s type)
    (declare (ignore type))
    ;; (the reads trust what the included structure's accessors check: they
    ;; write the slot of this structure's instances too; the constructors
    ;; check the type restated as well, %SLOT-CTOR-CHECK-FORM)
    (list (nth 5 s) (nth 6 s)))

  ;; The form of a constructor storing VAL into the slot S: checked as the
  ;; SETF of its accessor checks it, and of its own type when an included
  ;; slot's type is restated.
  (defun %slot-ctor-check-form (s val self self-fields)
    (let ((own (%slot-with-check s self)))
      (if (and (nth 5 own) (not (equal (nth 6 own) (nth 6 s))))
          (%slot-store-check-form own (%slot-store-check-form s val self self-fields) self self-fields)
          (%slot-store-check-form s val self self-fields))))

  ;; A slot declared a simple array or a structure class (after the types
  ;; defined by DEFTYPE): its value is checked where it is written, as SBCL
  ;; does, since compiled reads of it are typed (src/types.lisp,
  ;; STRUCT-SLOT-NODE-TY; the reads of an array test its storage kind too,
  ;; and they alone at the slots this does not see).  The form storing VAL
  ;; into the slot S (an entry, above) of the structure SELF (whose shape is
  ;; SELF-FIELDS); VAL itself at (SAFETY 0), where SBCL trusts it.
  (defun %slot-store-check-form (s val &optional self self-fields)
    (let ((kind (nth 5 s)) (type (nth 6 s)) (v (gensym "V")))
      (cond ((or (null kind) (eql *proclaimed-safety* 0)) val)
            ((eq kind :array)
             `(let ((,v ,val)) (if (typep ,v ',(%slot-array-test type)) ,v (%type-error ,v ',type))))
            ((eq kind :integer)
             `(let ((,v ,val)) (if (typep ,v ',type) ,v (%type-error ,v ',(caddr s)))))
            (t
             ;; a structure class: the test of its predicate
             (let ((fields (if (eq kind self) self-fields (nth 4 (get kind '%struct-description)))))
               `(let ((,v ,val))
                  (if (%structure-typep ,v (load-time-value (find-class ',kind)) ,@(when fields (list fields)))
                      ,v
                      (%type-error ,v ',type))))))))

  ;; the type tested of a slot of the simple array type TYPE (the element
  ;; type of a SIMPLE-ARRAY is left to the read's test: TYPEP of an element
  ;; type such as (OR (EQL 0) CHUNK) is decided by SUBTYPEP at run time)
  (defun %slot-array-test (type)
    (let ((spec (%slot-type-expansion type)))
      (if (and (consp spec) (eq (car spec) 'simple-array))
          `(simple-array * ,@(cddr spec))
          spec)))

  ;; (SETF SLOT-VALUE) of a slot of a structure: VALUE checked as the
  ;; constructors and the SETF of the accessors check it
  (defun %struct-slot-store-check (class name value)
    (let* ((d (%struct-description (%class-name class)))
           (s (and (consp d) (null (car d))
                   (dolist (s (cadr d) nil) (when (eq (car s) name) (return s)))))
           (kind (and s (nth 5 s))))
      (cond ((null kind) value)
            ((typep value (case kind (:array (%slot-array-test (nth 6 s))) (:integer (nth 6 s)) (t kind))) value)
            (t (%type-error value (nth 6 s))))))

  (defun %struct-error (control &rest args)
    (error 'simple-error :format-control control :format-arguments args)))

(defmacro defstruct (name-and-options &rest slot-descs)
  (let* ((name (if (consp name-and-options) (car name-and-options) name-and-options))
         (options (if (consp name-and-options) (cdr name-and-options) nil))
         (doc (when (stringp (car slot-descs)) (car slot-descs)))
         (slot-descs (if doc (cdr slot-descs) slot-descs))
         (conc-opt (%struct-opt options :conc-name))
         (conc-name (cond ((null conc-opt) (concatenate 'string (symbol-name name) "-"))
                          ((null (cdr conc-opt)) nil)
                          ((null (cadr conc-opt)) nil)
                          (t (string (cadr conc-opt)))))
         (include-opt (%struct-opt options :include))
         (include (cadr include-opt))
         (include-desc (when include
                         (or (%struct-description include)
                             (%struct-error "DEFSTRUCT ~S: cannot include the unknown structure ~S" name include))))
         (include-overrides (mapcar #'%parse-struct-slot (cddr include-opt)))
         (type-opt (%struct-opt options :type))
         (struct-type (cadr type-opt))
         (seq-kind (cond ((null type-opt) nil)
                         ((eq struct-type 'list) 'list)
                         ((or (eq struct-type 'vector)
                              (and (consp struct-type) (eq (car struct-type) 'vector)))
                          'vector)
                         (t (%struct-error "DEFSTRUCT ~S: invalid :TYPE ~S" name struct-type))))
         (element-type (if (consp struct-type) (cadr struct-type) t))
         (named (or (null seq-kind) (not (null (%struct-opt options :named)))))
         (initial-offset (or (cadr (%struct-opt options :initial-offset)) 0))
         (own-slots (mapcar #'%parse-struct-slot slot-descs))
         (pred-opt (%struct-opt options :predicate))
         (predicate (if (and pred-opt (cdr pred-opt))
                        (cadr pred-opt)
                        (intern (concatenate 'string (symbol-name name) "-P"))))
         (copier-opt (%struct-opt options :copier))
         (copier (if (and copier-opt (cdr copier-opt)) (cadr copier-opt)
                     (intern (concatenate 'string "COPY-" (symbol-name name)))))
         (ctor-opts (%struct-opts options :constructor))
         (default-ctor (intern (concatenate 'string "MAKE-" (symbol-name name))))
         (constructors (if ctor-opts
                           (remove nil (mapcar (lambda (o) (cond ((null (cdr o)) (list default-ctor))
                                                                 ((null (cadr o)) nil)
                                                                 (t (cons (cadr o) (cddr o)))))
                                               ctor-opts))
                           (list (list default-ctor))))
         (print-fn (cadr (%struct-opt options :print-function)))
         (print-obj (cadr (%struct-opt options :print-object)))
         (x (gensym "OBJ")) (v (gensym "VAL")))
    (when (and include (not (eq (car include-desc) seq-kind)))
      (%struct-error "DEFSTRUCT ~S: the included structure ~S has a different :TYPE" name include))
    (when (and pred-opt (cdr pred-opt) (cadr pred-opt) seq-kind (not named))
      (%struct-error "DEFSTRUCT ~S: :PREDICATE requires :NAMED for a typed structure" name))
    (when (and seq-kind named (eq seq-kind 'vector) (not (subtypep 'symbol element-type)))
      (%struct-error "DEFSTRUCT ~S: the name cannot be stored in a vector of ~S" name element-type))
    ;; layout: slots are (name initform type read-only index)
    (let* ((inherited (mapcar (lambda (s)
                                (let ((ov (assoc (car s) include-overrides)))
                                  (if ov
                                      (let ((type (if (eq (caddr ov) t) (caddr s) (caddr ov))))
                                        (append (list (car s) (cadr ov) type (or (cadddr ov) (cadddr s)) (nth 4 s))
                                                (if (equal type (caddr s))
                                                    (list (nth 5 s) (nth 6 s))
                                                    (%included-slot-with-check s type))))
                                      s)))
                              (cadr include-desc)))
           (base (+ (if include-desc (caddr include-desc) 0) (if seq-kind initial-offset 0)))
           (name-index (if (and seq-kind named) base nil))
           (first-own (+ base (if name-index 1 0)))
           (own (let ((i first-own))
                  (mapcar (lambda (s) (prog1 (%slot-with-check (append s (list i)) (and (null seq-kind) name)) (setq i (+ i 1)))) own-slots)))
           (all-slots (append inherited own))
           (size (+ first-own (length own)))
           (names (append (cadddr include-desc) (if name-index (list (cons name-index name)) nil)))
           ;; the number of structures it includes (its index in +CLASS-INHERITS+)
           (depth (if include-desc (+ 1 (or (nth 5 include-desc) 0)) 0))
           ;; the slots in fields of their own (unless the structure includes
           ;; one with a slot vector, or asks for one: (SYS::%SLOT-VECTOR)):
           ;; then its shape, SIZE + 64 DEPTH, which the compiled accesses take
           (inline-rep (and (null seq-kind) (%struct-field-slots-p size)
                            (or (not (%struct-opt options '%slot-vector))
                                (and include-desc (member (nth 6 include-desc) '(:fields :typed))))
                            (or (null include-desc) (eql (caddr include-desc) 0)
                                (member (nth 6 include-desc) '(:fields :typed)))))
           ;; more slots, including a structure of field slots: a big
           ;; structure, of the Wasm type of the structures it includes (its
           ;; first slots in fields, the others in an overflow vector,
           ;; %MAKE-BIG-STRUCT), so that their compiled accessors take it
           (big-rep (and (null seq-kind) (not inline-rep) include-desc
                         (member (nth 6 include-desc) '(:fields :big))))
           ;; An included prefix keeps the physical fields of its parent,
           ;; even when the child refines the declared type of a slot.
           (kinds (and inline-rep
                       (let ((ks (append (or (nth 8 include-desc)
                                             (mapcar (lambda (s) (if (%double-slot-type-p (third s)) :d :e))
                                                     (second include-desc)))
                                         (mapcar #'%slot-storage-kind own))))
                         (and (some (lambda (k) (not (eq k :e))) ks) ks))))
           (field-rep (and inline-rep (not kinds)))
           ;; (for a structure of a slot vector or of typed slots: its depth only)
           (fields (and (null seq-kind) (+ (cond (field-rep size) (big-rep 32) (t 0))
                                           (* 64 depth))))
           ;; (the last: the structures it includes, the nearest first; the
           ;; compiler takes an object known to be of the structure for one
           ;; of each of them, STRUCT-CLASS-INCLUDES-P in src/types.lisp)
           (desc (list seq-kind all-slots size names fields depth
                       (cond (kinds :typed) (field-rep :fields) (big-rep :big) (t :vector))
                       (and include (null seq-kind) (cons include (nth 7 include-desc))) kinds))
           (class-slots (mapcar (lambda (s) (subseq s 0 4)) all-slots))
           (predicate (and named predicate))
           (keyvars (mapcar (lambda (s) (declare (ignore s)) (gensym "SLOT")) all-slots)))
      (flet ((accessor (slot) (if conc-name
                                  (intern (concatenate 'string conc-name (symbol-name (car slot))))
                                  (car slot)))
             (make-form (vals)
               (if (null seq-kind)
                   (cond (kinds `(%make-tstruct (load-time-value (find-class ',name)) ',kinds ,@vals))
                         (field-rep `(%make-struct (load-time-value (find-class ',name)) ,@vals))
                         (big-rep `(%make-big-struct (load-time-value (find-class ',name)) ,@vals))
                         (t `(%make-instance (load-time-value (find-class ',name)) (vector ,@vals))))
                   (let ((cells (make-list size :initial-element nil)))
                     (dolist (n names) (setf (nth (car n) cells) `',(cdr n)))
                     (do ((s all-slots (cdr s)) (val vals (cdr val))) ((null s))
                       (setf (nth (nth 4 (car s)) cells) (car val)))
                     (if (eq seq-kind 'list)
                         `(list ,@cells)
                         `(%make-struct-vector ',element-type (list ,@cells)))))))
        `(progn
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (%put ',name '%struct-description ',desc)
             (%put ',name '%struct-slots ',class-slots))
           ;; the keyword constructor, used by the #S reader macro
           (%put ',name '%struct-constructor ',(car (find-if (lambda (c) (null (cdr c))) constructors)))
           ,@(unless seq-kind
               `((%define-structure-class ',name ',include ',class-slots
                                          ;; a function name is looked up when printing
                                          ;; (it may be defined after the structure)
                                          ,(cond ((and print-fn (symbolp print-fn)) `',print-fn)
                                                 (print-fn `(function ,print-fn))
                                                 ((and print-obj (symbolp print-obj)) `',print-obj)
                                                 (print-obj `(function ,print-obj))
                                                 (t nil))
                                          ,(if print-obj t nil))))
           ;; constructors
           ,@(mapcar
              (lambda (c)
                (let ((cname (car c)))
                  (if (cdr c)
                      (let ((ll (%boa-lambda-list (cadr c) all-slots))
                            (vars (%ll-bound-vars (cadr c)))
                            ;; (&AUX variables without a value: the slot is
                            ;; not initialized, 0 for an integer slot)
                            (bare (let ((after (member '&aux (cadr c))))
                                    (remove-if-not #'symbolp (cdr after)))))
                        `(defun ,cname ,ll
                           ,(make-form (mapcar (lambda (s)
                                                 (let ((var (%boa-var-named (car s) vars)))
                                                   (if (and var (member var bare) (eq (nth 5 s) :integer))
                                                       0
                                                       (%slot-ctor-check-form s (or var (cadr s)) name fields))))
                                               all-slots))))
                      `(defun ,cname (&key ,@(mapcar (lambda (s k)
                                                       (list (list (intern (symbol-name (car s)) "KEYWORD") k)
                                                             (cadr s)))
                                                     all-slots keyvars))
                         ,(make-form (mapcar (lambda (s k) (%slot-ctor-check-form s k name fields))
                                             all-slots keyvars))))))
              constructors)
           ;; a structure of typed slots: the functions by which generic code
           ;; (slot access by index, copying) handles its type
           ,@(when kinds
               (let ((cls `(load-time-value (find-class ',name))) (o (gensym "O")) (i (gensym "I"))
                     (val (gensym "V")))
                 `((%set-class-slot
                    (find-class ',name) +class-shape-ops+
                    (vector (lambda (,o ,i)
                              (case ,i ,@(loop for k below size collect `(,k (%struct-tref ,o ,cls ,k ',kinds)))))
                            (lambda (,o ,i ,val)
                              (case ,i ,@(loop for k below size collect `(,k (%struct-tset ,o ,cls ,k ,val ',kinds)))))
                            (lambda () (%make-tstruct-default ,cls ',kinds))
                            (lambda (,o) (%copy-tstruct ,o ,cls ',kinds)))))))
           ;; (for code compiled later in the running image: the type of a call)
           ,@(unless seq-kind
               (mapcar (lambda (c) `(%note-struct-inline :constructor ',(car c) ',name nil nil))
                       constructors))
           ;; predicate
           ,@(when (and predicate (null seq-kind))
               `((%note-struct-inline :predicate ',predicate ',name nil nil ,fields)))
           ,@(when predicate
               `((defun ,predicate (,x)
                   ,(cond ((null seq-kind)
                           `(%structure-typep ,x (load-time-value (find-class ',name)) ,fields))
                          ((eq seq-kind 'list) `(%typed-struct-list-p ,x ,name-index ',name))
                          (t `(%typed-struct-vector-p ,x ,name-index ',name))))))
           ;; copier
           ,@(when copier
               `((defun ,copier (,x) ,(cond ((eq seq-kind 'list) `(copy-list ,x))
                                            (seq-kind `(copy-seq ,x))
                                            (t `(%copy-structure-of ,x (load-time-value (find-class ',name))))))))
           ;; accessors
           ,@(let ((forms nil))
               (dolist (s all-slots (reverse forms))
                 (let ((acc (accessor s)) (idx (nth 4 s)))
                   (when (null seq-kind)
                     (push `(eval-when (:compile-toplevel)
                              (%host-inline-struct-accessor ,acc ,name ,idx ,(not (cadddr s)) ,fields ,kinds))
                           forms)
                     ;; (for code compiled later in the running image)
                     (push `(%note-struct-inline :accessor ',acc ',name ,idx ,(not (cadddr s)) ,fields ',kinds)
                           forms))
                   (push (cond ((null seq-kind)
                                `(defun ,acc (,x) ,(cond (kinds `(%struct-tref ,x (load-time-value (find-class ',name)) ,idx ',kinds))
                                                         ((or field-rep big-rep) `(%struct-iref ,x (load-time-value (find-class ',name)) ,idx ,fields))
                                                         (t `(%struct-ref ,x (load-time-value (find-class ',name)) ,idx ,fields)))))
                               ((eq seq-kind 'list) `(defun ,acc (,x) (nth ,idx ,x)))
                               (t `(defun ,acc (,x) (aref ,x ,idx))))
                         forms)
                   (unless (cadddr s)
                     (push (cond ((null seq-kind)
                                  `(defun (setf ,acc) (,v ,x)
                                     (setq ,v ,(%slot-store-check-form s v name fields))
                                     ,(cond (kinds `(%struct-tset ,x (load-time-value (find-class ',name)) ,idx ,v ',kinds))
                                            ((or field-rep big-rep) `(%struct-iset ,x (load-time-value (find-class ',name)) ,idx ,v ,fields))
                                            (t `(%struct-set ,x (load-time-value (find-class ',name)) ,idx ,v ,fields)))))
                                 ((eq seq-kind 'list) `(defun (setf ,acc) (,v ,x) (setf (nth ,idx ,x) ,v)))
                                 (t `(defun (setf ,acc) (,v ,x) (setf (aref ,x ,idx) ,v))))
                           forms)))))
           ,@(when doc `((%put ',name '%structure-documentation ,doc)))
           ',name)))))

;;; In an image with the compiler, the accessors and the predicate of a
;;; structure are compiled inline at call sites compiled after the DEFSTRUCT
;;; (the hook registers them with the compiler).
(defvar *struct-inline-hook* nil)
(defun %note-struct-inline (kind function-name name index writable &optional fields kinds)
  (when *struct-inline-hook*
    (funcall *struct-inline-hook* kind function-name name index writable fields kinds))
  function-name)

(defun %make-struct-vector (element-type cells)
  (let ((v (make-array (length cells) :element-type element-type)) (i 0))
    (dolist (c cells v)
      (when (or c (eq (upgraded-array-element-type element-type) t))
        (setf (aref v i) c))
      (setq i (+ i 1)))))

(defun %typed-struct-list-p (x index name)
  (do ((l x (cdr l)) (i 0 (+ i 1)))
      ((not (consp l)) nil)
    (when (= i index) (return (eq (car l) name)))))

(defun %typed-struct-vector-p (x index name)
  (and (vectorp x) (> (length x) index) (eq (aref x index) name)))

(defun %copy-structure-of (x class)
  (unless (%structure-typep x class) (%type-error x (%class-name class)))
  (%copy-instance x))

(defun %define-structure-class (name include slots printer print-object-p)
  ;; a structure redefined with another number of slots gets a new class: its
  ;; instances are of another Wasm type (see %STRUCT-FIELD-SLOTS-P), and the
  ;; old ones are then not taken for instances of the new
  (let ((old (find-class name nil)))
    (when (and old (eq (%class-slot old +class-kind+) :structure)
               (not (eql (length (%class-effective-slots old)) (length slots))))
      (%set-find-class name nil)))
  (let* ((super (if include (find-class include) (find-class 'structure-object)))
         (class (%ensure-class-object name (find-class 'structure-class) (list super)
                                      (mapcar (lambda (s)
                                                (%make-slotd (car s)
                                                             :initargs (list (intern (symbol-name (car s)) "KEYWORD"))
                                                             :initform (cadr s)
                                                             :type (caddr s)))
                                              ;; only the slots not inherited are direct
                                              (nthcdr (length (if include (get include '%struct-slots) nil)) slots))
                                      :structure)))
    (%set-class-slot class +class-extra+ (cons printer print-object-p))
    ;; the included structures by depth, itself last (for constant-time type tests)
    (%set-class-slot class +class-inherits+
                     (let ((up (and include (%class-slot super +class-inherits+))))
                       (concatenate 'simple-vector (or up #()) (vector class))))
    class))

;; (the functions of the primitives, for FUNCALL and the interpreter)
(defun %make-struct (layout &rest slots)
  (let ((n (length slots)))
    (if (%struct-field-slots-p n)
        (let ((x (%sinst-make n)) (i 0))
          (%set-instance-layout x layout)
          (dolist (v slots x) (%set-instance-gref x i v) (setq i (+ i 1))))
        (%make-instance layout (coerce slots 'simple-vector)))))

(defun %make-big-struct (layout &rest slots)
  (let ((x (%sinst-make (length slots))) (i 0))
    (%set-instance-layout x layout)
    (dolist (v slots x) (%set-instance-gref x i v) (setq i (+ i 1)))))

(defun %structure-typep (x class &optional size)
  (declare (ignore size))
  (and (%instancep x)
       (let ((l (%instance-layout x)))
         (or (eq l class) (and (%instancep l) (not (null (member class (%class-cpl l)))))))))

(defun %struct-ref (x class i &optional shape)
  (declare (ignore shape))
  (unless (%structure-typep x class) (%type-error x (%class-name class)))
  (%check-struct-slot x i)
  (%instance-gref x i))

(defun %struct-set (x class i v &optional shape)
  (declare (ignore shape))
  (unless (%structure-typep x class) (%type-error x (%class-name class)))
  (%check-struct-slot x i)
  (%set-instance-gref x i v))

;; an instance made before its structure was redefined with fewer slots
(defun %check-struct-slot (x i)
  (unless (< i (%instance-size x))
    (error 'simple-error :format-control "~S was made before its structure was redefined"
                         :format-arguments (list x))))

;; the number of slots of an instance
(defun %instance-size (x) (%instance-nslots x))

;;; Structures with typed slots: generic code reaches their slots by index
;;; through the functions of their class (made by DEFSTRUCT)
(defun %shape-ops (x)
  (or (%class-slot (%instance-layout x) +class-shape-ops+)
      (error "~S is not a structure of typed slots" x)))
(defun %tstruct-gref (x i) (funcall (svref (%shape-ops x) 0) x i))
(defun %tstruct-gset (x i v) (funcall (svref (%shape-ops x) 1) x i v))
(defun %tstruct-copy (x) (funcall (svref (%shape-ops x) 3) x))
(defun %signed-slot-value (v)
  (if (typep v '(signed-byte 64)) v (%type-error v '(signed-byte 64))))
(defun %unsigned-slot-value (v)
  (if (typep v '(unsigned-byte 64)) v (%type-error v '(unsigned-byte 64))))
;; (what the compiled code does, for the interpreter: where the class's
;; functions are interpreted too, the instances have a slot vector, which
;; the accessors take by their general way)
(defun %make-tstruct (layout kinds &rest slots)
  (let ((ops (%class-slot layout +class-shape-ops+)))
    (if ops
        (let ((x (funcall (svref ops 2))) (i 0))
          (dolist (v slots x) (%set-instance-gref x i v) (setq i (+ i 1))))
        (%make-tstruct-default layout kinds))))
(defun %make-tstruct-default (layout kinds)
  (let ((v (%make-simple-vector (length kinds) nil)) (i 0))
    (dolist (k kinds)
      (case k (:d (setf (svref v i) 0d0)) ((:i :u) (setf (svref v i) 0)))
      (setq i (+ i 1)))
    (%make-instance layout v)))
(defun %copy-tstruct-slow (x class kinds)
  (declare (ignore class kinds))
  (if (%sinstp x)
      (error "~S cannot be copied by the interpreter" x)
      (%make-instance (%instance-layout x) (copy-seq (%instance-slots x)))))

(defun copy-structure (x)
  (if (%instancep x) (%copy-instance x) (%type-error x 'structure-object)))
