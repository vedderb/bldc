; Calls between compiled and interpreted code in all directions,
; higher-order use, apply, deep tail calls, apply-funs and extensions.

(defun sq (x) (* x x))
(define isq (lambda (x) (* x x)))                ; stays interpreted
(defun via-closure (x) (+ (isq x) 1))           ; compiled -> closure
(defun higher (f lst) (map f lst))              ; compiled, f from caller
(defun count-up (n acc) (if (= n 0) acc (count-up (- n 1) (+ acc 1))))
(defun with-sleep (x) { (sleep 0.001) (+ x 1) }) ; apply-fun
(defun strlen (s) (str-len s))                   ; extension

(define sq (bc-compile sq))
(define via-closure (bc-compile via-closure))
(define higher (bc-compile higher))
(define count-up (bc-compile count-up))
(define with-sleep (bc-compile with-sleep))
(define strlen (bc-compile strlen))

(define uses-compiled (lambda (x) (sq (+ x 1))))  ; closure -> compiled

(if (and (eq (type-of via-closure) 'type-bytecode) (eq (type-of count-up) 'type-bytecode)
         (eq (via-closure 4) 17)
         (eq (uses-compiled 2) 9)
         (eq (higher sq '(1 2 3)) '(1 4 9))
         (eq (higher isq '(1 2 3)) '(1 4 9))
         (eq (higher (fn (x) (+ x 1)) '(1 2 3)) '(2 3 4))
         (eq (map sq '(4 5)) '(16 25))
         (eq (apply sq '(7)) 49)
         (eq (count-up 100000 0) 100000)
         (eq (with-sleep 1) 2)
         (eq (strlen "hello") 5))
    (print "SUCCESS")
    (print "FAILURE"))
