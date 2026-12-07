(declaim (notinline retained-vector))
(defun retained-vector (index)
  (let ((vector (load-time-value (make-array 2 :initial-element 0))))
    (incf (aref vector index))
    vector))

(let* ((specialized (retained-vector 0))
       (indirect (funcall (symbol-function 'retained-vector) 1)))
  (format t "~S ~S ~S~%" (eq specialized indirect) (aref specialized 0) (aref specialized 1)))
