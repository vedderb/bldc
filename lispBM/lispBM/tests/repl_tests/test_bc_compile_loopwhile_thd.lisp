; loopwhile-thd gives the same results compiled: at top level, where lbmc
; compiles the loop as a function of its own that is spawned in its place,
; and in a function, where the thread runs the closure the macro makes.

(define n 0)
(define m 0)
(loopwhile-thd 100 (< n 5) (setq n (+ n 1)))
(loopwhile-thd ("counter" 100) t { (setq m (+ m 1)) (if (>= m 3) (break)) })
(defun start (k) (loopwhile-thd 100 (< n k) (setq n (+ n k))))
(define start (bc-compile start))

(sleep 0.1)
(define before (list n m))
(start 15)
(sleep 0.1)

(if (and (eq (type-of start) 'type-bytecode) (eq before '(5 3)) (= n 20))
    (print "SUCCESS")
    (print "FAILURE"))
