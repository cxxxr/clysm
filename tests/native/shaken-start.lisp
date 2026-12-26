;;; build: --shake
;;; run: one two
;;; What a shaken native program has from its start, which it starts from
;;; the runtime's heap made when compiling (src/preinit.lisp) and not from
;;; the runtime's toplevel forms: its arguments, the host's features and the
;;; working directory (%NATIVE-INIT-HOST, runtime/native.lisp).
(format t "~S~%" sys::*posix-argv*)
(format t "~S~%" (and (member :unix *features*) t))
(format t "~S~%" (and (probe-file "tests/native/run.sh") t))
