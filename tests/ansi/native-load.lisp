;;;; tests/ansi/native-load.lisp — the native program of ANSI_NATIVE=1 tests/ansi/run.sh:
;;;; it loads (evaluates) tests/ansi/driver.lisp with the rest of its arguments
(let ((args (sys::%command-line-arguments)))
  (setq sys::*posix-argv* (cons "load" (cdr args)))
  (load (first args)))
