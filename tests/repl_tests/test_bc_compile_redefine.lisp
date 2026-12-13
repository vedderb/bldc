; Compiled code looks up globals at run time: redefining a callee takes
; effect. Bytecode objects are opaque and immutable, so attempts to
; inspect or mutate them from Lisp do not affect execution.

(hide-trapped-error)

(defun helper (x) (+ x 1))
(defun caller (x) (* (helper x) 2))
(define caller (bc-compile caller))
(define r1 (caller 1))
(defun helper (x) (+ x 100))
(define r2 (caller 1))

(defun victim (x) { (setcar victim [1 0 0 0 0 0 2 0 1 55]) (gc) (+ x 1) })
(define victim (bc-compile victim))
(define r3 (trap (victim 1)))
(define r4 (trap (victim 1)))
(define r5 (trap (car victim)))
(define r6 (trap (cdr victim)))
(define r7 (setcar victim 1))
(define r8 (setcdr victim 1))

(if (and (eq (type-of caller) 'type-bytecode) (eq r1 4) (eq r2 202)
         (eq r3 '(exit-ok 2)) (eq r4 '(exit-ok 2))
         (eq r5 '(exit-error type_error)) (eq r6 '(exit-error type_error))
         (eq r7 nil) (eq r8 nil))
    (print "SUCCESS")
    (print "FAILURE"))
