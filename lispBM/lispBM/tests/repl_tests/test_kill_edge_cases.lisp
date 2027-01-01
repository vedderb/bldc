
(define r1 (trap (kill)))
(define r2 (trap (kill 'apa)))
(define r3 (kill 1 1)) ; made up nonexistent thread

(spawn-trap (fn () (kill (self) 'bye)))
(define r4 (recv-to 1 ((exit-ok _ (? r)) r)))

(print r3)

(if (and (eq r1 '(exit-error type_error))
         (eq r2 '(exit-error type_error))
         (eq r3 nil)
         (eq r4 'bye))
    (print "SUCCESS")
    (print "FAILURE"))
