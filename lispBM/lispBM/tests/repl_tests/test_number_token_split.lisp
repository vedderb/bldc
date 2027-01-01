; The reader ends a number where the number syntax ends and reads the
; rest of the token as a token of its own: 5e-3 is 5 and then the symbol
; e-3, and 5u8 is 5u and then 8. lbmc has to split the tokens the same
; way, or the compiled function differs from the interpreted one.

(defun f (x)
  (let ((e-3 2) (z 3))
    (list 5e-3 0x1fz 5u8 5i3 1.5e- -.5 1.5e-3 (* 5e-3 x))))

(if (eq (f 4) (list 5 2 31 3 5u 8 5 3 1.5 -0.5 0.0015 40))
    (print "SUCCESS")
    (print "FAILURE"))
