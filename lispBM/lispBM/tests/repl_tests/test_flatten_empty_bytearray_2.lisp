;; Zero-length byte arrays nested in lists and lisp arrays must round-trip,
;; without disturbing the values around them.

(define l (unflatten (flatten (list 1 [] [1 2] (bufcreate 0) 2))))
(define v (unflatten (flatten (list [| 1 2 3 |] "abc"))))
(define arr [| 1 2 3 |])
(setix arr 1 [])
(define la (unflatten (flatten arr)))

(if (and (eq (length l) 5)
         (eq (ix l 0) 1)
         (eq (buflen (ix l 1)) 0)
         (eq (ix l 2) [1 2])
         (eq (buflen (ix l 3)) 0)
         (eq (ix l 4) 2)
         (eq (ix la 0) 1)
         (eq (type-of (ix la 1)) 'type-array)
         (eq (buflen (ix la 1)) 0)
         (eq (ix la 2) 3)
         (eq (second v) "abc"))
    (print "SUCCESS")
    (print "FAILURE"))
