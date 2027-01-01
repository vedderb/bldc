; (set 'x v) compiles as (setq x v): locals stay locals and globals are
; set in the global environment. A set whose symbol is computed at run
; time needs the local environment, so that function stays interpreted.

(define g 0)
(define x 100)
(defun setg (v) (set 'g v))
(defun setl (v) (let ((x 1)) (progn (set 'x v) x)))
(defun setp (x v) (progn (set 'x v) x))
(defun setc (v) (let ((y 1)) (progn (set (if (> v 0) 'y 'g) v) y)))

(define setg (bc-compile setg))
(define setl (bc-compile setl))
(define setp (bc-compile setp))
(define setc-c (bc-compile setc))

(if (and (eq (type-of setg) 'type-bytecode) (eq (type-of setl) 'type-bytecode) (eq (type-of setp) 'type-bytecode)
         (eq setc-c setc)
         (eq (bc-compile-reason setc) "uses eval/setvar/rest-args")
         (= (setg 5) 5) (= g 5)
         (= (setl 9) 9)
         (= (setp 1 7) 7)
         (= x 100) (= g 5)
         (= (setc 3) 3))
    (print "SUCCESS")
    (print "FAILURE"))
