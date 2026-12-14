; bc-compile: trap gives the same results as in the interpreter, for errors
; in the body and in called functions, in and out of tail position. A trap
; nested in another stays interpreted, as the VM refuses it.

(defun inner (x) (car x))
(defun safe (x) (trap (+ 1 (inner x))))
(defun tl (x) (trap x))
(defun nested (x) (list (trap (list (trap (car x)) (cdr x))) 'end))

(defun run () (list (safe '(1)) (safe 1) (tl 5) (nested '(1 . 2)) (nested 1) (safe '(2))))

(define interpreted (run))

(define safe   (bc-compile safe))
(define tl     (bc-compile tl))
(define nested (bc-compile nested))

(define compiled
  (and (eq (type-of safe) 'type-bytecode) (eq (type-of tl) 'type-bytecode) (eq (car nested) 'closure)
       (eq (bc-compile-reason nested) "unsupported special form")))

(if (and compiled
         (eq interpreted '((exit-ok 2) (exit-error type_error) (exit-ok 5)
                           ((exit-ok ((exit-ok 1) 2)) end) ((exit-error type_error) end)
                           (exit-ok 3)))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
