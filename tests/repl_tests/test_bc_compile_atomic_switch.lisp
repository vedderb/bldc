; bc-compile: no other thread runs in a compiled atomic block, while it does
; in the same loop outside of one. The loop has to outlast the time quota
; of the evaluator (400 us in the REPL) many times over, or moves can
; finish before the other thread gets to run.

(define c 0)
(spawn (fn () (loopwhile t (setq c (+ c 1)))))

(defun still (n) (atomic (let ((a c)) { (looprange i 0 n i) (= a c) })))
(defun moves (n) (let ((a c)) { (looprange i 0 n i) (= a c) }))

(define still (bc-compile still))
(define moves (bc-compile moves))

(if (and (eq (type-of still) 'type-bytecode) (eq (type-of moves) 'type-bytecode)
         (still 5000000) (not (moves 5000000)))
    (print "SUCCESS")
    (print "FAILURE"))
