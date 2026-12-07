;;; build: --shake --asd tests/native/shaken-long-names/shaken-long-names.asd --system shaken-long-names --eval (a-package-with-a-rather-long-name-for-the-test:a-main-function-whose-name-is-long-enough-to-be-printed-across-lines-in-its-name)
;;; With --shake each definition of a system is installed by a function of
;;; its own, named (:INSTALL SYMBOL N); with a long SYMBOL that name is
;;; printed across lines, and native/wasm-c.lisp writes it in a C comment of
;;; one line (tests/native/shaken-long-names/).
