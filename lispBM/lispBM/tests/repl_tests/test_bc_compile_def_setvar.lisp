; def is an alias of define and setvar an alias of set, so they compile
; the same way.

(define g 0)
(define x 100)
(defun defg (v) (def h v))
(defun setvg (v) (setvar 'g v))
(defun setvl (v) (let ((x 1)) (progn (setvar 'x v) x)))
(defun setvc (v) (let ((y 1)) (progn (setvar (if (> v 0) 'y 'g) v) y)))

(define defg (bc-compile defg))
(define setvg (bc-compile setvg))
(define setvl (bc-compile setvl))
(define setvc-c (bc-compile setvc))

(if (and (eq (type-of defg) 'type-bytecode) (eq (type-of setvg) 'type-bytecode) (eq (type-of setvl) 'type-bytecode)
         (eq setvc-c setvc)
         (eq (bc-compile-reason setvc) "uses eval/setvar/rest-args")
         (= (defg 4) 4) (= h 4)
         (= (setvg 5) 5) (= g 5)
         (= (setvl 9) 9)
         (= x 100) (= g 5)
         (= (setvc 3) 3))
    (print "SUCCESS")
    (print "FAILURE"))
