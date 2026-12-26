;;; Run when compiling (--preinit-through): the stack size it sets stays in
;;; the program (%NATIVE-INIT-HOST, runtime/native.lisp).
(setf sys::*thread-stack-megabytes* 16)
(defvar *defined* :when-compiling)
