
; Constant lists are used as they are, so this does not fill up the flash.

(define a (iota 200))
(move-to-flash a)

(define r (trap (looprange i 0 400 {
        (define b (list 1 a))
        (define c (cons 1 a))
        (move-to-flash b c)
        })))

(if (and (eq (ix r 0) 'exit-ok)
         (eq b (list 1 (iota 200)))
         (eq c (cons 1 (iota 200))))
    (print "SUCCESS")
    (print "FAILURE"))
