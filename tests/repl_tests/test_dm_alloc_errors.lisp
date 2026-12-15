
(define dm (dm-create 1000))

(if (and (eq (trap (dm-alloc dm 0)) '(exit-error eval_error))
         (eq (type-of (dm-alloc dm 8)) type-array))
    (print "SUCCESS")
    (print "FAILURE"))
