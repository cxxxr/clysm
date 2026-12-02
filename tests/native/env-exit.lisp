;;; SYS:GETENV and SYS:EXIT (docs/NATIVE.md).
(format t "~S~%" (stringp (sys:getenv "HOME")))
(format t "~S~%" (sys:getenv "CLYSM_SURELY_NOT_SET_42"))
(format t "before exit~%")
(sys:exit :code 0)
(format t "not reached~%")
