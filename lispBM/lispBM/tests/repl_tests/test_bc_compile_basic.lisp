; bc-compile: simple functions compile to bytecode and give the
; same results as the interpreted versions.

(defun add3 (a b c) (+ a b c))
(defun fact (n) (if (= n 0) 1 (* n (fact (- n 1)))))
(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defun sel (x) (cond ((< x 0) 'neg) ((= x 0) 'zero) (t 'pos)))
(defun lets (x) (let ((a (* x 2)) (b (+ x 1))) (list a b (* a b))))
(defun logic (a b) (list (and a b) (or a b) (and) (or) (not a)))

(define r-add3  (add3 1 2 3))
(define r-fact  (fact 10))
(define r-fib   (fib 15))
(define r-sel   (map sel '(-3 0 7)))
(define r-lets  (lets 5))
(define r-logic (logic 1 nil))

(define add3  (bc-compile add3))
(define fact  (bc-compile fact))
(define fib   (bc-compile fib))
(define sel   (bc-compile sel))
(define lets  (bc-compile lets))
(define logic (bc-compile logic))

(define compiled
  (and (eq (type-of add3) 'type-bytecode) (eq (type-of fact) 'type-bytecode) (eq (type-of fib) 'type-bytecode)
       (eq (type-of sel) 'type-bytecode) (eq (type-of lets) 'type-bytecode) (eq (type-of logic) 'type-bytecode)))

(if (and compiled
         (eq (add3 1 2 3) r-add3)
         (eq (fact 10) r-fact)
         (eq (fib 15) r-fib)
         (eq (map sel '(-3 0 7)) r-sel)
         (eq (lets 5) r-lets)
         (eq (logic 1 nil) r-logic))
    (print "SUCCESS")
    (print "FAILURE"))
