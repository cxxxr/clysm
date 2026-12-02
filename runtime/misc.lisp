;;;; misc.lisp — random numbers, time, environment

;;; ------------------------------------------------------------
;;; random
;;; ------------------------------------------------------------

(defstruct (random-state (:constructor %make-random-state (s0 s1)))
  s0 s1)

(defvar *random-state* (%make-random-state 123456789 362436069))

;;; printed readably as #.(%MAKE-RANDOM-STATE s0 s1)
(defmethod print-object ((rs random-state) stream)
  (if *print-readably*
      (progn
        (unless *read-eval* (error 'print-not-readable :object rs))
        (write-string "#." stream)
        (let ((*print-base* 10) (*print-radix* nil))
          (write (list '%make-random-state (random-state-s0 rs) (random-state-s1 rs)) :stream stream)))
      (call-next-method))
  rs)

(defun make-random-state (&optional state)
  (cond ((null state) (%make-random-state (random-state-s0 *random-state*) (random-state-s1 *random-state*)))
        ;; (seeded by the host's own generator too: from the time alone, two
        ;; processes started in the same second had the same state, and made
        ;; the same names of temporary files, src/preinit.lisp)
        ((eq state t) (%make-random-state (%fresh-seed (get-universal-time)) (%fresh-seed 362436069)))
        (t (%make-random-state (random-state-s0 state) (random-state-s1 state)))))

(defun %fresh-seed (x)
  "A seed of 28 bits, not 0, from X, the time and the host's random numbers."
  (let ((host #+clysm-native (%native-random-seed)
              #-clysm-native (or (ignore-errors (floor (* (js:call (js:global "Math") "random") 268435456))) 0)))
    (max 1 (logand (logxor x (get-internal-real-time) host) 268435455))))

(defun %random-bits (state)
  ;; 28-bit xorshift-style generator on fixnums
  (let ((x (random-state-s0 state)) (y (random-state-s1 state)))
    (setq x (logand (logxor x (ash x 7)) 268435455))
    (setq x (logxor x (ash x -9)))
    (setq x (logand (logxor x (ash x 8)) 268435455))
    (setq y (logand (+ (* y 69069) 1) 268435455))
    (setf (random-state-s0 state) x (random-state-s1 state) y)
    (%fxlogand (%fxlogxor x y) 268435455)))

(defun random (limit &optional (state *random-state*))
  (cond ((and (integerp limit) (plusp limit))
         (if (<= limit 268435456)
             (mod (%random-bits state) limit)
             (let ((r 0) (bits 0) (n (integer-length limit)))
               (do () ((>= bits (+ n 28)))
                 (setq r (+ (ash r 28) (%random-bits state)) bits (+ bits 28)))
               (mod r limit))))
        ((and (floatp limit) (plusp limit))
         (* limit (/ (float (%random-bits state) limit) (float 268435456 limit))))
        (t (%type-error limit (quote (or (integer 1) (float (0.0))))))))

;;; ------------------------------------------------------------
;;; time
;;; ------------------------------------------------------------

(defconstant internal-time-units-per-second 1000)

(defun %now-ms () (%host-time 0))
(defun get-universal-time ()
  (+ +unix-epoch-offset+ (floor (%float-truncate-to-integer (%now-ms)) 1000)))
(defun get-internal-real-time () (%float-truncate-to-integer (%host-time 1)))
(defun get-internal-run-time () (%float-truncate-to-integer (%host-time 1)))

(defun %leap-year-p (y) (and (= (mod y 4) 0) (or (/= (mod y 100) 0) (= (mod y 400) 0))))
(defun %days-in-month (m y)
  (if (= m 2) (if (%leap-year-p y) 29 28) (svref #(0 31 28 31 30 31 30 31 31 30 31 30 31) m)))

(defun decode-universal-time (ut &optional (time-zone 0))
  (let* ((ut (- ut (* time-zone 3600)))
         (secs (mod ut 86400)) (days (floor ut 86400))
         (year 1900) (month 1))
    (loop
      (let ((ylen (if (%leap-year-p year) 366 365)))
        (if (>= days ylen) (setq days (- days ylen) year (+ year 1)) (return))))
    (loop
      (let ((mlen (%days-in-month month year)))
        (if (>= days mlen) (setq days (- days mlen) month (+ month 1)) (return))))
    (values (mod secs 60) (mod (floor secs 60) 60) (floor secs 3600) (+ days 1) month year
            (mod (floor ut 86400) 7) nil time-zone)))

(defun encode-universal-time (sec min hour date month year &optional (time-zone 0))
  (let ((days 0))
    (do ((y 1900 (+ y 1))) ((>= y year)) (setq days (+ days (if (%leap-year-p y) 366 365))))
    (do ((m 1 (+ m 1))) ((>= m month)) (setq days (+ days (%days-in-month m year))))
    (+ (* (+ days (- date 1)) 86400) (* hour 3600) (* min 60) sec (* time-zone 3600))))

(defun get-decoded-time () (decode-universal-time (get-universal-time)))

(defun sleep (seconds)
  (let ((end (+ (get-internal-real-time) (* seconds 1000))))
    ;; (an interrupt from a development environment can stop it, see %INTERRUPT-POLL)
    (if (%can-wait-p)
        ;; the other threads run meanwhile
        (%thread-sleep seconds)
        (loop (when (>= (get-internal-real-time) end) (return nil))
              #+clysm-native
              (when (= 1 (%c-op "native" "i()"))
                (%c-call "clysm_poll_fds" "v(pii)" 0 0
                         (min 10 (max 0 (ceiling (- end (get-internal-real-time)))))))
              (%interrupt-poll)))))

(defmacro time (form)
  (let ((start (gensym)))
    `(let ((,start (get-internal-real-time)))
       (multiple-value-prog1 ,form
         (format *trace-output* "~&Evaluation took:~%  ~,3F seconds of real time~%"
                 (/ (- (get-internal-real-time) ,start) 1000.0))))))

;;; pathnames: see pathname.lisp

;;; ------------------------------------------------------------
;;; environment
;;; ------------------------------------------------------------

(defun lisp-implementation-type () "Clysm")
(defvar *clysm-version* nil "The version and commit of the compiler that built this program, or NIL.")
(defun lisp-implementation-version () (or *clysm-version* "0.1.0"))
(defun machine-type () #+clysm-native (string-upcase (%native-processor-name)) #-clysm-native "WebAssembly")
(defun machine-version () "WasmGC")
(defun machine-instance () "wasm")
(defun software-type () "WebAssembly host")
(defun software-version () "")
(defun short-site-name () "")
(defun long-site-name () "")
(defvar *features* '(:clysm #+clysm-native :clysm-native :common-lisp :ansi-cl :wasm :ieee-floating-point
                     :package-local-nicknames))
(defvar *modules* nil)
(defun provide (name) (pushnew (string name) *modules* :test #'string=) t)
(defvar *module-provider-functions* nil
  "Functions called by REQUIRE (without pathnames) with the module name; one
that returns true has provided the module.  ASDF adds its own provider.
%MODULE-PROVIDE-CONTRIB is put at its end by the first REQUIRE (so that a
whole program that does not call REQUIRE leaves out LOAD and COMPILE-FILE,
which the contribs are loaded with).")
(defvar %contrib-provider-added nil)

(%defvar-host %decode-host-octets nil)
(%defvar-host %fasl-head-function nil)

(defun %fasl-head-from-host (native)
  "If the file NATIVE (a native file name) is a compiled file, (START N
SIZE), read by the host (__clysm_read_bytes): its modules are the N octets
from START, its text follows them to the end of the file, SIZE octets.  NIL
if it is not one or the host cannot tell."
  (ignore-errors
   (let ((read (js:get (js:global) "__clysm_read_bytes"))
         (fs (js:get (js:global) "__clysm_fs")))
     (when (and (js:js-value-p read) (js:js-value-p fs))
       (let ((head (js:funcall (or %fasl-head-function
                                   (setq %fasl-head-function
                                         (%js-helper "faslHead")))
                               read fs native)))
         (when (stringp head)
           (let* ((a (position #\Space head)) (b (position #\Space head :start (1+ a))))
             (list (parse-integer head :end a)
                   (parse-integer head :start (1+ a) :end b)
                   (parse-integer head :start (1+ b))))))))))

(defun %fasl-text-from-host (path offset length)
  "The UTF-8 text of the LENGTH octets at OFFSET of the file PATH, read and
decoded by the host (__clysm_read_bytes, which compiled files are read with,
and TextDecoder), or NIL if it cannot."
  (ignore-errors
   (let ((read (js:get (js:global) "__clysm_read_bytes")))
     (when (js:js-value-p read)
       (let ((text (js:funcall (or %decode-host-octets
                                   (setq %decode-host-octets
                                         (%js-helper "decodeOctets")))
                               read path offset length)))
         (and (stringp text) text))))))

(defun %clysm-root ()
  "The directory of the Clysm installation, from the host (or NIL)."
  (let ((root (ignore-errors (js:get (js:global) "__clysm_root"))))
    (and (stringp root) (pathname (if (char= (char root (1- (length root))) #\/)
                                      root
                                      (concatenate 'string root "/"))))))

(defun %unicode-names ()
  (when (null *%unicode-names*)
    (setq *%unicode-names* :none)
    ;; %CLYSM-ROOT is NIL when the host does not tell where Clysm is installed
    (let* ((root (%clysm-root))
           (file (and root (merge-pathnames "data/unicode-names.txt" root))))
      (when (and file (probe-file file))
        (let ((by-code (make-hash-table)) (by-name (make-hash-table :test 'equalp)))
          (with-open-file (in file)
            (loop
              (let ((line (read-line in nil nil)))
                (unless line (return))
                (let* ((sp (position #\Space line))
                       (code (parse-integer line :end sp :radix 16))
                       (name (subseq line (+ sp 1))))
                  (setf (gethash code by-code) name
                        (gethash name by-name) code)))))
          (setq *%unicode-names* (cons by-code by-name))))))
  (if (consp *%unicode-names*) *%unicode-names* nil))

(defun %load-bundled (relative)
  (let* ((root (%clysm-root))
         (file (and root (merge-pathnames relative root))))
    (when (and file (probe-file file))
      (load file)
      t)))

(defun %load-compiled-bundled (relative name)
  "Load the file RELATIVE of the Clysm installation; with the compiler in the
image, from a fasl compiled once per image build and cached in
~/.cache/common-lisp/clysm-asdf/ ($XDG_CACHE_HOME) as NAME-IMAGEID.fasl.
True if the file was there."
  (let* ((root (%clysm-root))
         (source (and root (probe-file (merge-pathnames relative root)))))
    (cond ((null source) nil)
          ((null *image-id*) (load source) t)
          (t (let* ((cache (let ((xdg (%getenv "XDG_CACHE_HOME")))
                             (if (and xdg (> (length xdg) 0))
                                 (pathname (concatenate 'string (string-right-trim "/" xdg) "/"))
                                 (merge-pathnames ".cache/" (user-homedir-pathname)))))
                    (prefix (concatenate 'string name "-"))
                    (fasl (merge-pathnames (format nil "common-lisp/clysm-asdf/~A~A.fasl" prefix *image-id*)
                                           cache)))
               (unless (and (probe-file fasl) (>= (file-write-date fasl) (file-write-date source)))
                 (handler-case
                     (let ((tmp (make-pathname :type "tmp" :defaults fasl)))
                       (ensure-directories-exist fasl)
                       (format *error-output* "~&; compiling ~A (once for this Clysm build)~%" relative)
                       (let ((*compile-verbose* nil) (*compile-print* nil))
                         (compile-file source :output-file tmp))
                       (rename-file tmp fasl)
                       ;; fasls of earlier builds are of no use any more, but
                       ;; other images (the REPL's, an application's) may be in
                       ;; use with theirs: only those of a month ago go
                       (let ((month-ago (- (get-universal-time) (* 30 24 3600))))
                         (dolist (old (directory (make-pathname :name :wild :type "fasl" :defaults fasl)))
                           (let ((old-name (pathname-name old)))
                             (unless (or (equal old-name (pathname-name fasl))
                                         (not (and (> (length old-name) (length prefix))
                                                   (string= prefix old-name :end2 (length prefix))
                                                   ;; (not asdf-hooks-... for asdf-)
                                                   (not (find #\- old-name :start (length prefix)))))
                                         (> (or (ignore-errors (file-write-date old)) 0) month-ago))
                               (ignore-errors (delete-file old)))))))
                   (error () nil)))
               (load (if (probe-file fasl) fasl source))
               t)))))

(defun %load-asdf ()
  "Load the bundled ASDF (see %LOAD-COMPILED-BUNDLED)."
  (%load-compiled-bundled "third_party/asdf/asdf.lisp" "asdf"))

(defun %quicklisp-setup-pathname ()
  "Where Quicklisp's setup.lisp is looked for: in $QUICKLISP_HOME, by default ~/quicklisp/."
  (let ((home (%getenv "QUICKLISP_HOME")))
    (merge-pathnames "setup.lisp"
                     (if (and home (> (length home) 0))
                         (pathname (if (char= (char home (1- (length home))) #\/)
                                       home (concatenate 'string home "/")))
                         (merge-pathnames "quicklisp/" (user-homedir-pathname))))))

(defun %quicklisp-setup-file () (probe-file (%quicklisp-setup-pathname)))

(defun %module-provide-contrib (name)
  "Modules shipped with Clysm: ASDF and UIOP (third_party/asdf/asdf.lisp),
QL-CLYSM (Quicklisp support, contrib/ql-clysm.lisp) and QUICKLISP (loads
$QUICKLISP_HOME/setup.lisp, by default ~/quicklisp/setup.lisp, with that
support)."
  (let ((name (string-upcase name)))
    (cond ((member name '("ASDF" "UIOP") :test #'string=)
           (when (%load-asdf)
             (provide "ASDF") (provide "UIOP")
             (%load-compiled-bundled "contrib/asdf-hooks.lisp" "asdf-hooks")
             t))
          ((string= name "QL-CLYSM")
           (when (%load-bundled "contrib/ql-clysm.lisp")
             (provide "QL-CLYSM")
             t))
          ((string= name "QUICKLISP")
           (let ((setup (%quicklisp-setup-file)))
             (unless setup
               (error "REQUIRE: Quicklisp is not installed: there is no ~A~%~
                       (set QUICKLISP_HOME to the Quicklisp directory, or install Quicklisp:~%~
                       download https://beta.quicklisp.org/quicklisp.lisp, then~%~
                       (load \"quicklisp.lisp\") (require :ql-clysm) (quicklisp-quickstart:install))"
                      (namestring (%quicklisp-setup-pathname))))
             (when setup
               (require "ASDF")
               (load setup)         ; the ASDF hook adds QL-CLYSM
               (provide "QUICKLISP")
               t))))))

(defun require (name &optional pathnames)
  (let ((name (string name)))
    (unless (member name *modules* :test #'string=)
      (cond (pathnames
             (dolist (p (if (listp pathnames) pathnames (list pathnames)))
               (load p)))
            ((progn
               (unless %contrib-provider-added
                 (setq %contrib-provider-added t
                       *module-provider-functions*
                       (append *module-provider-functions* (list '%module-provide-contrib))))
               (dolist (f *module-provider-functions* nil)
                 (when (funcall f name) (return t)))))
            (t (error "REQUIRE: don't know how to load module ~S" name))))
    nil))

(deftype string-designator () '(or string symbol character))

;;; Documentation strings live in a table keyed by (object doc-type); a
;;; function or class has one string for doc-types T/FUNCTION resp. T/TYPE.
(defvar %documentation-table (make-hash-table :test 'equal))
(defun %doc-key (x doc-type)
  (cond ((and (functionp x) (member doc-type '(t function))) (list x 'function))
        ((and (%class-p x) (member doc-type '(t type))) (list x 'type))
        (t (list x doc-type))))
(defgeneric documentation (x doc-type))
(defmethod documentation (x doc-type)
  (if (symbolp x)
      (%symbol-doc x doc-type)
      (values (gethash (%doc-key x doc-type) %documentation-table))))
(defgeneric (setf documentation) (new-value x doc-type))
(defmethod (setf documentation) (new-value x doc-type)
  (cond
    ((symbolp x) (%set-symbol-doc x doc-type new-value))
    (new-value
      (setf (gethash (%doc-key x doc-type) %documentation-table) new-value))
    (t (remhash (%doc-key x doc-type) %documentation-table)))
  new-value)
(defun %set-documentation (x doc-type new-value)
  (funcall (fdefinition '(setf documentation)) new-value x doc-type))

(defgeneric describe-object (object stream))
(defmethod describe-object (object stream)
  (format stream "~&~S~%  [~S]~%" object (type-of object))
  (when (symbolp object)
    (when (boundp object) (format stream "~&  Its value is ~S~%" (symbol-value object)))
    (when (fboundp object)
      (format stream "~&  It is ~A~%" (cond ((special-operator-p object) "a special operator")
                                            ((macro-function object) "a macro")
                                            (t "a function"))))
    (when (symbol-package object)
      (format stream "~&  It is in package ~A~%" (package-name (symbol-package object))))))
(defun describe (object &optional stream)
  (let ((s (%output-stream stream)))
    (describe-object object s)
    (values)))
(defun inspect (object) (describe object))
(defun room (&optional (x :default))
  (declare (ignore x))
  (format t "~&Memory is managed by the WebAssembly host's garbage collector;~%~
             no allocation statistics are available.~%")
  (values))
(defun ed (&optional x) (declare (ignore x)) nil)
(defun dribble (&optional x) (declare (ignore x)) nil)
(defun apropos-list (string &optional package)
  (let ((r nil))
    (dolist (p (if package (list (find-package package)) (list-all-packages)) r)
      (dolist (s (%package-symbol-list p :present))
        (when (search (string-upcase string) (symbol-name s)) (pushnew s r))))))
(defun apropos (string &optional package)
  (dolist (s (apropos-list string package)) (format t "~S~%" s))
  (values))
;;; TRACE replaces the function definition with a wrapper that reports calls
;;; and returns on *TRACE-OUTPUT*.  A generic function's wrapper shares its
;;; metaobject, so methods added later are still found.
(defvar %traced-functions nil "list of (name original wrapper)")
(defvar %trace-depth 0)

(defun %trace-entry-current-p (e)
  (and (fboundp (car e)) (eq (fdefinition (car e)) (third e))))

(defun %traced-names ()
  (setq %traced-functions (remove-if-not #'%trace-entry-current-p %traced-functions))
  (mapcar #'car %traced-functions))

(defun %trace-1 (name)
  (cond ((not (fboundp name)) (warn "~S is not a function; not traced" name))
        ((and (symbolp name) (or (special-operator-p name) (macro-function name)))
         (warn "~S is not a function; not traced" name))
        ((member name (%traced-names) :test #'equal)
         (warn "~S is already traced" name))
        (t
         (let* ((original (fdefinition name))
                (wrapper (lambda (&rest args)
                           (let ((depth %trace-depth))
                             (format *trace-output* "~&~V@T~D: ~S~%" (* 2 depth) depth (cons name args))
                             (let ((vals (let ((%trace-depth (+ depth 1)))
                                           (multiple-value-list (apply original args)))))
                               (format *trace-output* "~&~V@T~D: ~S returned~{ ~S~}~%"
                                       (* 2 depth) depth name vals)
                               (values-list vals))))))
           (%set-closure-name wrapper (or (%gf-info original) name))
           (%set-fdefinition name wrapper)
           (push (list name original wrapper) %traced-functions))))
  name)

(defun %untrace-1 (name)
  (let ((e (find name %traced-functions :key #'car :test #'equal)))
    (if e
        (progn (when (%trace-entry-current-p e) (%set-fdefinition name (second e)))
               (setq %traced-functions (remove e %traced-functions)))
        (warn "~S is not traced" name))
    name))

(defmacro trace (&rest names)
  (if names
      `(mapcar #'%trace-1 ',names)
      `(%traced-names)))
(defmacro untrace (&rest names)
  (if names
      `(mapcar #'%untrace-1 ',names)
      `(mapcar #'%untrace-1 (%traced-names))))
(defmacro step (form) form)
(defun gc (&key full) (declare (ignore full)) nil)
(defun function-lambda-expression (f) (values nil t (%closure-name f)))
(defun arithmetic-error-operation* (c) (arithmetic-error-operation c))
