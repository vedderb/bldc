; Bytecode that the verifier cannot prove safe is refused when it is
; created, as there is no VM that checks it at run time.

; (trap nil)
(def one (bytecode [9 0 0 0 20 0 6 0 36 2 0 1 37 55] nil))
; (trap (trap nil))
(def two (trap (bytecode [9 0 0 0 20 0 10 0 36 6 0 36 2 0 1 37 37 55] nil)))

(if (and (eq (one) '(exit-ok nil))
         (eq two '(exit-error eval_error)))
    (print "SUCCESS")
    (print "FAILURE"))
