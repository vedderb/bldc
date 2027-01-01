
@const-start
(define a [| |])
(define b (list [| |] 1))
(define c [| [| |] 2 |])
@const-end

(if (and (= (length a) 0)
         (= (length (car b)) 0)
         (= (length (ix c 0)) 0)
         (= (ix c 1) 2)
         (eq (type-of a) 'type-lisparray))
    (print "SUCCESS")
    (print "FAILURE"))
