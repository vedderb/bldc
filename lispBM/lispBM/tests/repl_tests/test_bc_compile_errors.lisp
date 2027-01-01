; Errors in compiled code are the same errors as in interpreted code.

(hide-trapped-error)

(defun type-err (x) (+ x 'a))
(defun unbound () (+ no-such-variable 1))
(defun arity () (car 1 2 3))
(defun two-args (a b) (+ a b))

(define expected (list (trap (type-err 1)) (trap (unbound)) (trap (arity)) (trap (two-args 1))))

(define type-err (bc-compile type-err))
(define unbound (bc-compile unbound))
(define arity (bc-compile arity))
(define two-args (bc-compile two-args))

(define got (list (trap (type-err 1)) (trap (unbound)) (trap (arity)) (trap (two-args 1))))

(if (and (eq (type-of type-err) 'type-bytecode) (eq (type-of two-args) 'type-bytecode)
         (eq got expected)
         (eq (two-args 1 2 3) 3))   ; extra arguments are ignored, as for closures
    (print "SUCCESS")
    (print "FAILURE"))
