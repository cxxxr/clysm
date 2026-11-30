;;;; tf-clysm.lisp — trivial-features for Clysm (WebAssembly is little-endian)
(pushnew :little-endian *features*)
(pushnew :unix *features*)
;;; a native program (docs/NATIVE.md): the operating system and the
;;; processor it runs on, which the image that builds it has too (as Node.js
;;; tells: the program is built where it runs)
#-clysm-native (pushnew :linux *features*)
#+clysm-native
(progn
  (sys::%init-host-features)
  (pushnew :64-bit *features*)
  (pushnew (sys::%host-processor) *features*))
