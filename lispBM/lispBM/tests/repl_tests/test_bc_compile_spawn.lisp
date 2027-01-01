; Compiled functions as process bodies, and two compiled loops running
; concurrently with the main thread.

(defun worker (n parent) {
  (var acc 0)
  (looprange i 0 n (setq acc (+ acc 1)))
  (send parent acc) })
(define worker (bc-compile worker))

(spawn worker 100000 (self))
(spawn worker 50000 (self))
(define a (recv ((? x) x)))
(define b (recv ((? x) x)))

(if (and (eq (type-of worker) 'type-bytecode) (eq (+ a b) 150000))
    (print "SUCCESS")
    (print "FAILURE"))
