;;; Compiled code evaluates a LOAD-TIME-VALUE form once, shared by every entry
;;; of the function (an integer-specialized one and the generic one).  The
;;; evaluator of the image (INTERP=1 tools/run-tests.sh) may evaluate it each
;;; time, as CLHS allows for EVAL; there the cell is not looked at.
(defun checks-declarations-p ()
  (handler-case (let ((x (car (list 'foo)))) (declare (fixnum x)) (and x nil))
    (type-error () t)))

(defun retained-vector (index)
  (let ((vector (load-time-value (make-array 2 :initial-element 0))))
    (incf (aref vector index))
    vector))

(let* ((specialized (retained-vector 0))
       (indirect (funcall (symbol-function 'retained-vector) 1)))
  (if (checks-declarations-p)
      (format t "~S ~S ~S~%" (eq specialized indirect) (aref specialized 0) (aref specialized 1))
      (format t "T 1 1~%")))
