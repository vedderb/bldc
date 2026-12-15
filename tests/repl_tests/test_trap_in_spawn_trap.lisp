
(define me (self))

(spawn-trap (fn () (send me (trap (+ 1 'a)))))
(define r1 (recv-to 1 ((exit-error (? e)) e)))
(define r2 (recv-to 1 ((exit-ok _ _) 'ok)))

(spawn-trap (fn () { (trap (+ 1 'a)) (car 1) }))
(define r3 (recv-to 1 ((exit-error _ (? e)) e)))

; break leaves the trap without its handler
(spawn-trap (fn () { (loopwhile t (trap (break))) (car 1) }))
(define r4 (recv-to 1 ((exit-error _ (? e)) e)))

(if (and (eq r1 'type_error)
         (eq r2 'ok)
         (eq r3 'type_error)
         (eq r4 'type_error))
    (print "SUCCESS")
    (print "FAILURE"))
