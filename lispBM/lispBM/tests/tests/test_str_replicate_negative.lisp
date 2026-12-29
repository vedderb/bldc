
(define eerr '(exit-error eval_error))

(defun pad (s n)
  (str-merge s (str-replicate (- n (str-len s)) 32)))

(define r1 (eq eerr (trap (str-replicate -1 65))))
(define r2 (eq eerr (trap (str-replicate -1.0 65))))
(define r3 (eq eerr (trap (str-replicate -1i64 65))))
(define r4 (eq eerr (trap (str-replicate 4294967295u32 65))))
(define r5 (eq eerr (trap (str-replicate -2 65))))
(define r6 (eq eerr (trap (str-replicate -2147483648i32 65))))
(define r7 (eq "text    " (pad "text" 8)))
(define r8 (eq "8 chars!" (pad "8 chars!" 8)))
(define r9 (eq eerr (trap (pad "too long!" 8))))

(check (and r1 r2 r3 r4 r5 r6 r7 r8 r9))
