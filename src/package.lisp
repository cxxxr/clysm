;;;; package.lisp — host-side packages of the Clysm cross compiler

(defpackage :clysm-wasm
  (:use :cl)
  (:export #:make-wasm-module #:wasm-module #:add-type #:add-func #:add-import-func
           #:add-global #:add-tag #:add-export #:add-data #:encode-module
           #:module-start #:type-index #:func-index #:global-index #:declare-func-ref
           #:wasm-func #:wasm-func-name #:wasm-func-type #:wasm-func-locals #:wasm-func-body
           #:wasm-func-local-names #:func-defined-p #:global-defined-p #:find-func
           #:add-import-global #:add-import-tag #:wasm-module-base-types #:wasm-module-nonnull-globals
           #:wasm-module-cast-rewrites #:wasm-module-image-defaults #:wasm-module-eager-funcs #:remove-unreachable-functions #:wasm-module-funcs
           #:wasm-module-memory #:wasm-module-memory-import #:wasm-module-table #:wasm-module-code-base #:wasm-module-globals #:shake-module #:*shake-why* #:*func-body-sizes* #:write-shake-why #:*func-source*
           #:*func-segment* #:wasm-func-segment #:wasm-func-refs #:wasm-func-uses #:wasm-module-early #:wasm-module-global-refs #:nref-gets #:*keep-instructions* #:body-refs #:wasm-func-p
           #:wasm-module-data #:wasm-func-ref-list #:order-functions-by-use
           #:*shake-heap-hook* #:*shake-mark* #:*shake-walking* #:shake-edge #:wasm-module-declared-refs
           #:adopt-func #:copy-module-types))

;;; Host package that holds the compiler itself.
(defpackage :clysm
  (:use :cl :clysm-wasm)
  (:export #:compile-program))

;;; Target system-internal package. Runtime library helpers live here.
;;; It is a *host* package whose symbols are also used as target symbols
;;; (mapped to the target package "SYSTEM").
(defpackage :clysm-sys
  (:use :cl)
  (:nicknames))

;;; The infinities of runtime/numbers.lisp, as the printer writes them
;;; (#.SYSTEM::DOUBLE-FLOAT-POSITIVE-INFINITY), for the reader of the
;;; compiler, which evaluates #. here: on SBCL, and in the compiler
;;; compiled to Wasm (build/clysmc.wasm), where CLYSM-SYS is not the
;;; runtime's SYSTEM (in the REPL image it is, and they are its own).
;;; Variables, not constants: compiling the runtime's DEFCONSTANTs sets the
;;; host's values (%CT-CONSTANT in src/hostenv.lisp).
#+sbcl
(progn
  (defvar clysm-sys::double-float-positive-infinity sb-ext:double-float-positive-infinity)
  (defvar clysm-sys::double-float-negative-infinity sb-ext:double-float-negative-infinity)
  (defvar clysm-sys::single-float-positive-infinity sb-ext:single-float-positive-infinity)
  (defvar clysm-sys::single-float-negative-infinity sb-ext:single-float-negative-infinity))
#-sbcl
(dolist (name '("DOUBLE-FLOAT-POSITIVE-INFINITY" "DOUBLE-FLOAT-NEGATIVE-INFINITY"
                "SINGLE-FLOAT-POSITIVE-INFINITY" "SINGLE-FLOAT-NEGATIVE-INFINITY"))
  (let ((sym (intern name :clysm-sys)) (runtime (find-symbol name "SYSTEM")))
    (unless (or (eq sym runtime) (null runtime) (boundp sym))
      (setf (symbol-value sym) (symbol-value runtime)))))
