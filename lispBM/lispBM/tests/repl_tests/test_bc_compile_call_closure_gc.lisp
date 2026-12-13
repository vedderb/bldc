; repl-args: -M 32768
; The built-in compiler needs more lbm_memory for these functions than the default 10 KB.
; Compiled code calling an interpreted closure: the evaluator binds the
; arguments while the argument list is no longer on the stack. If GC
; runs during the binding, the arguments not yet bound must survive.
; Calls with many arguments plus allocation make a GC during the
; binding likely.

(defun spread (a b c d e f g h) (list a b c d e f g h))

(defun caller (n acc)
  (if (= n 0) acc
      (caller (- n 1)
              (if (eq (spread (list n) (list n) (list n) (list n)
                              (list n) (list n) (list n) (list n))
                      (list (list n) (list n) (list n) (list n)
                            (list n) (list n) (list n) (list n)))
                  acc
                  (+ acc 1)))))

; spread stays interpreted. (run_compiled_tests.sh compiles spread
; as well, then this is an ordinary bytecode to bytecode call.)
(define caller (bc-compile caller))

(define r (trap (caller 20000 0)))

(if (and (eq (type-of caller) 'type-bytecode) (eq r '(exit-ok 0)))
    (print "SUCCESS")
    (print "FAILURE"))
