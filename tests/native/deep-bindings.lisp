;;; build: --shake
;;; Dynamic bindings after the first OS worker made them deep (native/rt/os.c,
;;; docs/OS-THREADS.md): the worker starts while the main thread has bindings
;;; (nested, of one symbol and of many), and then the bindings of the main
;;; thread, of green threads and of a worker are checked.
(defvar *a* :global-a)
(defvar *b* :global-b)
(defparameter *syms*
  (loop for i below 2500
        collect (let ((s (intern (format nil "DEEP-BINDINGS-~D" i))))
                  (proclaim `(special ,s))
                  (setf (symbol-value s) (- i))
                  s)))
(defun check (name ok) (format t "~:[FAIL~;ok  ~] ~A~%" ok name))

;; the first worker starts inside bindings: it sees the global values, and
;; the main thread its own bindings, before and after
(check "the first worker starts inside bindings"
       (let ((*a* 1))
         (let ((*a* 2) (*b* 3))
           (progv (subseq *syms* 0 100) (loop for i below 100 collect (* 10 i))
             (let* ((w (sys:make-os-thread
                        (lambda () (list *a* *b* (symbol-value (first *syms*)) (symbol-value (second *syms*))))))
                    (seen (sys:join-os-thread w)))
               (and (equal seen '(:global-a :global-b 0 -1))
                    (eql *a* 2) (eql *b* 3)
                    (loop for s in (subseq *syms* 0 100) for i from 0 always (eql (symbol-value s) (* 10 i)))
                    (eql (symbol-value (nth 100 *syms*)) -100)))))))
(check "the global values after the first worker"
       (and (eq *a* :global-a) (eq *b* :global-b)
            (loop for s in *syms* for i from 0 always (eql (symbol-value s) (- i)))))

;; many specials at once: symbols of one bucket
(check "2500 specials bound at once"
       (progv *syms* (loop for i below 2500 collect i)
         (loop for s in *syms* for i from 0 when (evenp i) do (set s (* 2 i)))
         (loop for s in *syms* for i from 0
               always (eql (symbol-value s) (if (evenp i) (* 2 i) i)))))
(check "their global values again"
       (loop for s in *syms* for i from 0 always (eql (symbol-value s) (- i))))

;; a deep recursion binding *a* and *b* at each level (the stack grows)
(defun deep (n)
  (if (zerop n)
      (list *a* *b*)
      (let ((*a* n) (*b* (list n *a*)))
        (let ((r (deep (1- n))))
          (unless (and (eql *a* n) (equal *b* (list n (if (= n 3000) :global-a (1+ n)))))
            (error "wrong binding at ~D" n))
          r))))
(check "a deep recursion of bindings" (equal (deep 3000) '(1 (1 2))))
(defun deep-throw (n)
  (let ((*a* n))
    (if (zerop n) (throw 'out (list *a* *b*)) (deep-throw (1- n)))))
(check "a throw out of bindings"
       (and (equal (catch 'out (let ((*b* :thrown)) (deep-throw 2000))) '(0 :thrown))
            (eq *a* :global-a) (eq *b* :global-b)))
(check "setq and makunbound of a bound special"
       (and (equal (let ((*a* 1)) (setq *a* 2) (let ((*a* 3)) (setq *a* 4)) (list *a*)) '(2))
            (eq *a* :global-a)
            (let ((*a* 1)) (makunbound '*a*) (not (boundp '*a*)))
            (eq *a* :global-a)))

;; green threads that take turns, each with its bindings
(defun walk (i n)
  (if (zerop n)
      (list *a* *b*)
      (let ((*a* (list i n)) (*b* n))
        (sys::thread-yield)
        (let ((r (walk i (1- n))))
          (if (and (equal *a* (list i n)) (eql *b* n)) r :wrong)))))
(check "green threads with their bindings"
       (let ((*a* :main))
         (let ((ths (loop for i below 3 collect (let ((i i)) (sys::make-thread (lambda () (walk i 300)))))))
           (and (equal (mapcar #'sys::join-thread ths) '(((0 1) 1) ((1 1) 1) ((2 1) 1)))
                (eq *a* :main)))))

;; workers binding the same symbols as the main thread, at the same time
(check "workers bind the symbols the main thread binds"
       (let* ((ws (loop for id below 2
                        collect (let ((id id))
                                  (sys:make-os-thread
                                   (lambda ()
                                     (dotimes (k 2000 t)
                                       (let ((*a* (list id k)))
                                         (progv (subseq *syms* 0 20) (loop repeat 20 collect id)
                                           (unless (and (equal *a* (list id k))
                                                        (eql (symbol-value (first *syms*)) id))
                                             (return nil))))))))))
              (mine (dotimes (k 2000 t)
                      (let ((*a* k))
                        (progv (subseq *syms* 0 20) (loop repeat 20 collect :main)
                          (unless (and (eql *a* k) (eq (symbol-value (first *syms*)) :main))
                            (return nil)))))))
         (and mine (every #'identity (mapcar #'sys:join-os-thread ws)) (eq *a* :global-a))))
