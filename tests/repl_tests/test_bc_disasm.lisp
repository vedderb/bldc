; bc-disasm prints compiled code and rejects other values.

(hide-trapped-error)

; f is created with eval so that it is an interpreted closure even when
; this file is itself compiled with lbmc (run_compiled_tests.sh).
(define f (eval '(lambda (x) (+ x 1))))
(define fc (bc-compile f))

(if (and (eq (bc-disasm fc) t)
         (eq (trap (bc-disasm f)) '(exit-error type_error))
         (eq (trap (bc-disasm 1)) '(exit-error type_error)))
    (print "SUCCESS")
    (print "FAILURE"))
