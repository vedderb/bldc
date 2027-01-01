;; Zero-length byte arrays at top level must flatten and round-trip.

(define a (unflatten (flatten [])))
(define b (unflatten (flatten (bufcreate 0))))

(if (and (eq (type-of a) 'type-array)
         (eq (buflen a) 0)
         (eq (type-of b) 'type-array)
         (eq (buflen b) 0))
    (print "SUCCESS")
    (print "FAILURE"))
