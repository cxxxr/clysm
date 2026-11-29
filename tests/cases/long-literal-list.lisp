;;; A quoted list of many elements (as Flexi Streams' and Babel's tables of
;;; GBK, issue #146) is compiled in a time linear in its length: its tails
;;; are made from the last one, and whether one is a long constant is not
;;; tested again for each of them.  Its elements and its tails are as written.

(defparameter *table* '#.(loop for i below 40000 collect (list (+ #x8140 i) (+ #x4e00 i))))
(defparameter *mixed* '#.(append (loop for i below 300 collect i)
                                 (list (make-string 9500 :initial-element #\a))
                                 (loop for i below 300 collect (- i))))

(print (length *table*))
(print (list (first *table*) (nth 20000 *table*) (car (last *table*))))
(print (loop for (a b) in *table* sum (- a b)))
(print (list (length *mixed*) (length (nth 300 *mixed*)) (nth 299 *mixed*) (car (last *mixed*))))
