; bc-compile: atomic gives the same results as in the interpreter, also for a
; nested atomic and for sleep in atomic, which are errors.

(defun val (x) (atomic (+ x 1)))
(defun none () (atomic))
(defun nested () (trap (atomic (atomic 1))))
(defun sl () (trap (atomic (sleep 0.01))))

(defun run () (list (val 1) (none) (car (nested)) (car (sl)) (val 2)))

(define interpreted (run))

(define val    (bc-compile val))
(define none   (bc-compile none))
(define nested (bc-compile nested))
(define sl     (bc-compile sl))

(if (and (eq (type-of val) 'type-bytecode) (eq (type-of none) 'type-bytecode) (eq (type-of nested) 'type-bytecode)
         (eq (type-of sl) 'type-bytecode)
         (eq interpreted '(2 nil exit-error exit-error 3))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
