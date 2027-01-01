; Compiled code that allocates a lot: values on the bytecode stack must
; survive garbage collection.

(defun mk (n) { (var l nil) (looprange i 0 n (setq l (cons i l))) l })
(defun fsum (n) { (var acc 0.0) (looprange i 0 n (setq acc (+ acc 0.5))) acc })
(define mk (bc-compile mk))
(define fsum (bc-compile fsum))

(looprange i 0 50 (mk 500))
(define l (mk 1000))

(if (and (eq (type-of mk) 'type-bytecode) (eq (type-of fsum) 'type-bytecode)
         (eq (length l) 1000)
         (eq (foldl + 0 l) 499500)
         (eq (fsum 20000) 10000.0))
    (print "SUCCESS")
    (print "FAILURE"))
