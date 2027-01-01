; bc-compile: var and let can take a list apart, as in the interpreter.
; A value sees the outer binding of the name it binds, also without a pattern.

(defun var-pair () { (var (w h) '(42 18)) (list w h) })
(defun var-nested (x) { (var (a (b c) d) (list x (list (+ x 1) (+ x 2)) (+ x 3))) (list a b c d) })
(defun var-skip (x) { (var (_ b nil d) x) (list b d) })
(defun var-extra (x) { (var (a b) x) (list a b) })
(defun var-self (x) { (var (a b) (list x (+ x 1))) (var (a b) (list b a)) (list a b) })
(defun let-pair (x) (let (((a b) x) (c 3)) (list a b c)))
(defun var-shadow (x) { (var x (+ x 1)) (var x (* x 10)) x })
(defun let-shadow (x) (let ((x (+ x 1)) (y (* x 10))) (list x y)))

(define r-pair   (var-pair))
(define r-nested (var-nested 1))
(define r-skip   (var-skip '(1 2 3 4)))
(define r-extra  (var-extra '(1 2 3)))
(define r-self   (var-self 5))
(define r-let    (let-pair '(1 2)))
(define r-vshadow (var-shadow 1))
(define r-lshadow (let-shadow 1))

(define var-pair   (bc-compile var-pair))
(define var-nested (bc-compile var-nested))
(define var-skip   (bc-compile var-skip))
(define var-extra  (bc-compile var-extra))
(define var-self   (bc-compile var-self))
(define let-pair   (bc-compile let-pair))
(define var-shadow (bc-compile var-shadow))
(define let-shadow (bc-compile let-shadow))

(define compiled
  (and (eq (type-of var-pair) 'type-bytecode) (eq (type-of var-nested) 'type-bytecode) (eq (type-of var-skip) 'type-bytecode)
       (eq (type-of var-extra) 'type-bytecode) (eq (type-of var-self) 'type-bytecode) (eq (type-of let-pair) 'type-bytecode)
       (eq (type-of var-shadow) 'type-bytecode) (eq (type-of let-shadow) 'type-bytecode)))

(if (and compiled
         (eq r-pair '(42 18))
         (eq (var-pair) r-pair)
         (eq (var-nested 1) r-nested)
         (eq (var-skip '(1 2 3 4)) r-skip)
         (eq (var-extra '(1 2 3)) r-extra)
         (eq (var-self 5) r-self)
         (eq (let-pair '(1 2)) r-let)
         (eq r-vshadow 20)
         (eq (var-shadow 1) r-vshadow)
         (eq (let-shadow 1) r-lshadow))
    (print "SUCCESS")
    (print "FAILURE"))
