
(define x 'outer)

(send (self) '(1 2))
(define r (recv (((? x) 99) 'no) ((1 2) x)))

(if (eq r 'outer)
    (print "SUCCESS")
    (print "FAILURE"))
