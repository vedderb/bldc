; bc-compile: a break out of the body of a trap would skip the end of the trap,
; so the function is left to the interpreter.

(defun out (l) (loopforeach x l (trap (if (= x 2) (break 'b) x))))

(define interpreted (out '(1 2 3)))
(define out (bc-compile out))

(if (and (eq (car out) 'closure) (eq interpreted 'b) (eq (out '(1 2 3)) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
