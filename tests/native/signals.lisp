;;; SYS:CATCH-SIGNALS and SYS:WAIT-SIGNAL (docs/NATIVE.md).
;;; build: --system bordeaux-threads --system uiop --eval (signals-test::main)
(defpackage :signals-test (:use :cl))
(in-package :signals-test)

(defun send (number)
  (sys::%c-call "kill" "i(ii)" (sys::%c-call "getpid" "i()") number))

(defun main ()
  (print (handler-case (sys:wait-signal) (error () :nothing-caught)))
  (print (plusp (sys:catch-signals 15 2)))
  (print (sys:wait-signal :timeout 0.05))
  ;; one that came before the wait
  (send 2)
  (print (sys:wait-signal))
  ;; one that comes while a thread waits, and the other threads run
  (let* ((steps 0)
         (waiter (bt:make-thread (lambda () (sys:wait-signal)))))
    (dotimes (i 3) (sleep 0.01) (incf steps))
    (send 15)
    (print (list (bt:join-thread waiter) steps)))
  ;; a program that is started has the signal as the system does
  (print (nth-value 2 (uiop:run-program '("sh" "-c" "kill -TERM $$; echo not reached")
                                        :ignore-error-status t)))
  (print (handler-case (sys:catch-signals 9) (error () :cannot-catch)))
  (terpri))
