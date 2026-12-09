; Compiled code looks up globals at run time: redefining a callee takes
; effect. Mutating a compiled function's code gives an error, not a
; crash.

(hide-trapped-error)

(defun helper (x) (+ x 1))
(defun caller (x) (* (helper x) 2))
(define caller (bc-compile caller))
(define r1 (caller 1))
(defun helper (x) (+ x 100))
(define r2 (caller 1))

(defun victim (x) { (setcar (cdr victim) [1 0 0 0 0 0 2 0 1 55]) (gc) (+ x 1) })
(define victim (bc-compile victim))
(define r3 (trap (victim 1)))
; The replaced code: PUSH_NIL RETURN (code length 2) when the code is
; inline. With split output (lbmc -o/-i) the function is an offset into
; a shared code array, and the offset is now past the end of the
; replaced array, so the call is an error instead.
(define r4 (trap (victim 1)))

; If the compiled code is in the constant heap (flash), setcar cannot
; change it: like for any constant data, setcar returns nil and leaves
; the cell as it is, so victim keeps running its original code.
(define mutation-ok
  (if (constant? victim)
      (and (eq r3 '(exit-ok 2)) (eq r4 '(exit-ok 2)))
      (and (eq r3 '(exit-error eval_error))
           (or (eq r4 '(exit-ok nil)) (eq r4 '(exit-error eval_error))))))

(if (and (eq (car caller) 'bytecode) (eq r1 4) (eq r2 202) mutation-ok)
    (print "SUCCESS")
    (print "FAILURE"))
