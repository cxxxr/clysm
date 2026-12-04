;;;; native/translate.lisp — sbcl --script native/translate.lisp IN.wasm OUTDIR [PART-BYTES]
;;;; translates a module to C (native/wasm-c.lisp) in OUTDIR, in files of
;;;; about PART-BYTES characters (CLYSM_NATIVE_PART_BYTES); without
;;;; arguments, only compiles the translator
(require :sb-md5)
(defpackage :clysm-native-build (:use :cl))
(in-package :clysm-native-build)
(let* ((here (make-pathname :name nil :type nil :defaults *load-truename*))
       (fasls (merge-pathnames "../build/fasl/native/" here)))
  (ensure-directories-exist fasls)
  (let ((*compile-verbose* nil) (*compile-print* nil) (stale nil))
    (handler-bind ((warning #'muffle-warning))
      (dolist (f '("wasm-read" "wasm-c"))
        (let ((src (merge-pathnames (concatenate 'string f ".lisp") here))
              (fasl (merge-pathnames (concatenate 'string f ".fasl") fasls)))
          (when (or stale (not (probe-file fasl)) (> (file-write-date src) (file-write-date fasl)))
            (setf stale t)
            (compile-file src :output-file fasl))
          (load fasl))))))
(let ((args (cdr sb-ext:*posix-argv*)))
  ;; (no arguments: the translator compiled, nothing else)
  (unless args (sb-ext:exit :code 0))
  (handler-case
      (funcall (find-symbol "TRANSLATE-FILE" :clysm-native)
               (first args)
               (let ((d (second args))) (if (char= (char d (1- (length d))) #\/) d (concatenate 'string d "/")))
               :part-bytes (let ((n (or (third args) (sb-ext:posix-getenv "CLYSM_NATIVE_PART_BYTES"))))
                             (if (and n (plusp (length n)))
                                 (parse-integer n)
                                 (symbol-value (find-symbol "*PART-BYTES*" :clysm-native))))
               ;; CLYSM_NATIVE_STABLE=1: parts that do not depend on the
               ;; numbers, and aliases.ld (native/wasm-c.lisp, write-stable-parts)
               :stable (equal (sb-ext:posix-getenv "CLYSM_NATIVE_STABLE") "1"))
    (error (e) (format *error-output* "~&native translation failed: ~A~%" e) (sb-ext:exit :code 1))))
