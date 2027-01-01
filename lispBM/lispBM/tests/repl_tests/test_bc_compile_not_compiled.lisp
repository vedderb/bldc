; bc-compile returns its argument unchanged when it cannot compile it,
; and bc-compile-reason says why.

(defun with-lambda (lst) { (var n 0) (map (lambda (x) { (setq n x) (* x x) }) lst) })
(define captured (let ((k 10)) (lambda (x) (+ x k))))
; Created with eval so that it is an interpreted closure even when this
; file is itself compiled with lbmc (run_compiled_tests.sh).
(define ok (eval '(lambda (x) (+ x 1))))
(define okc (bc-compile ok))

(define r1 (bc-compile with-lambda))
(define r2 (bc-compile captured))
(define r3 (bc-compile 42))
(define r4 (bc-compile okc))

(if (and (eq r1 with-lambda) (eq (car r1) 'closure)
         (eq r2 captured)
         (eq r3 42)
         (eq r4 okc)
         (eq (bc-compile-reason with-lambda) "lambda that sets or reaches locals")
         (eq (bc-compile-reason captured) "closure captures local variables")
         (eq (bc-compile-reason 42) "not a closure")
         (eq (bc-compile-reason okc) "already bytecode")
         (eq (bc-compile-reason ok) "compiled")
         (eq (with-lambda '(1 2 3)) '(1 4 9))
         (eq (r2 1) 11))
    (print "SUCCESS")
    (print "FAILURE"))
