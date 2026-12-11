; bc-compile: no other thread runs in a compiled atomic block, while it does
; in the same loop outside of one.

(define c 0)
(spawn (fn () (loopwhile t (setq c (+ c 1)))))

(defun still (n) (atomic (let ((a c)) { (looprange i 0 n i) (= a c) })))
(defun moves (n) (let ((a c)) { (looprange i 0 n i) (= a c) }))

(define still (bc-compile still))
(define moves (bc-compile moves))

(if (and (eq (car still) 'bytecode) (eq (car moves) 'bytecode)
         (still 200000) (not (moves 200000)))
    (print "SUCCESS")
    (print "FAILURE"))
