; bc-compile: trap in a loop, setting a local of the function, gives the same
; results as in the interpreter.

(defun count (l) {
  (var n 0)
  (loopforeach x l (if (eq (car (trap (+ x 1))) 'exit-ok) (setq n (+ n 1))))
  n })

(define interpreted (count '(1 a 2 b 3)))
(define count (bc-compile count))

(if (and (eq (type-of count) 'type-bytecode) (eq interpreted 3) (eq (count '(1 a 2 b 3)) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
