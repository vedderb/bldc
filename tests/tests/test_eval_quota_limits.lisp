
; Contexts make progress with any quota, and other contexts get their turn.

(defun sum (n acc) (if (= n 0) acc (sum (- n 1) (+ acc n))))

(defun run (quota)
  (let ((me (self)))
    (progn
      (set-eval-quota quota)
      (spawn (lambda () (send me (sum 50 0))))
      (spawn (lambda () (send me (sum 100 0))))
      (let ((a (sum 20 0))
            (b (recv ((? x) x)))
            (c (recv ((? x) x))))
        (progn
          (set-eval-quota 30)
          (and (= a 210) (= (+ b c) 6325)))))))

(check (and (run 0)
            (run 1)
            (run -1)
            (run 2147483647u32)
            (run 2147483648u32)
            (run 2147483649u32)
            (run 4000000000u32)))
