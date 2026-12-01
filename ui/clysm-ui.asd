;;;; clysm-ui.asd — the GUI framework (ui/) as ASDF systems
;;;;
;;;;   clysm-ui           the framework without a backend: components, state,
;;;;                      commands, presentations, panes, dialogs, drawings
;;;;   clysm-ui/sexp      + the S-expression backend (tests)
;;;;   clysm-ui/dom       + the backend for the browser's DOM (WebAssembly only)
;;;;   clysm-ui/desktop   + the desktop application (Electron)
;;;;
;;;; A backend of another program (Clairn's ui-backend) depends on clysm-ui:
;;;;   clysm build --system clysm-ui/sexp --eval ...
;;;; contrib/asdf-hooks.lisp puts this directory in ASDF's registry.

(defsystem "clysm-ui"
  :description "Clysm's GUI framework, without a backend"
  :serial t
  :components ((:file "ui") (:file "command") (:file "present") (:file "pane")
               (:file "dialog") (:file "graphics") (:file "stream")
               (:static-file "ui.css")))

(defsystem "clysm-ui/sexp"
  :description "The framework with the backend of S-expressions (for tests)"
  :depends-on ("clysm-ui")
  :components ((:file "sexp")))

(defsystem "clysm-ui/dom"
  :description "The framework with the backend of the browser's DOM"
  :depends-on ("clysm-ui")
  :components ((:file "dom")))

(defsystem "clysm-ui/desktop"
  :description "The framework in the desktop application (Electron)"
  :depends-on ("clysm-ui/dom")
  :components ((:file "desktop")))
