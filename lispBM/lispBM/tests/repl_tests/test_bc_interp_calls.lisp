; repl-args: -M 524288
; Calls between interpreted and compiled code, deep recursion through
; an interpreted closure while other threads run, and globals changed by
; interpreted code that compiled code calls.

(defun small (x) (+ x 1))
(define small (bc-compile small))
(define r1 (let ((s 0)) (progn (looprange i 0 1000 (setq s (small s))) s)))

(defun ifs (x)
  (if (< x 1) 0 (if (< x 2) 1 (if (< x 3) 2 (if (< x 4) 3 (if (< x 5) 4
  (if (< x 6) 5 (if (< x 7) 6 (if (< x 8) 7 (if (< x 9) 8 (if (< x 10) 9 10)))))))))))
(define ifs (bc-compile ifs))
(define r2 (let ((s 0)) (progn (looprange i 0 1200 (setq s (+ s (ifs (mod i 12))))) s)))

(define icl (lambda (x) (+ x 1)))
(defun cloop (n) { (var s 0) (loopfor i 0 (< i n) (+ i 1) (setq s (icl s))) s })
(define cloop (bc-compile cloop))
(define r3 (cloop 1000))

; Compiled and interpreted frames alternate, and the interpreted ones
; yield now and then, while other threads run compiled code and GC.
(defun cdeep (n) (if (= n 0) 0 (+ 1 (ideep (- n 1)))))
(define ideep (lambda (n) { (if (= (mod n 97) 0) (yield 10)) (cdeep n) }))
(define cdeep (bc-compile cdeep))

(defun cdeep2 (n) (if (= n 0) 0 (+ (icl 0) (cdeep2 (- n 1)))))
(define cdeep2 (bc-compile cdeep2))

(defun churn (n) {
  (var s 0)
  (loopfor i 0 (< i n) (+ i 1) {
    (setq s (+ s (small i) (length (range 10))))
    (if (= (mod i 50) 0) (yield 10))
  })
  s
})
(define churn (bc-compile churn))

(define main-id (self))
(define bg (map (fn (i) (spawn 200 (fn () (send main-id (churn 2000))))) (range 3)))

(defun deep (f n) {
  (spawn 30000 (fn () (send main-id (list 'deep (f n)))))
  (recv ((deep (? v)) v))
})
(define r4 (deep cdeep 2000))
(define r5 (deep cdeep2 4000))
(define r6 (map (fn (i) (recv ((? v) v))) (range 3)))

; The interpreted callee changes the global the loop calls.
(define g (lambda (x) (+ x 1)))
(define switch-at (lambda (i) { (if (= i 5) (define g (lambda (x) (+ x 100)))) i }))
(defun gloop (n) { (var s 0) (loopfor i 0 (< i n) (+ i 1) (setq s (g (+ s (switch-at i) (- i))))) s })
(define gloop (bc-compile gloop))
(define r7 (gloop 10))
(define r8 (gloop 10))

(print (list r1 r2 r3 r4 r5 r6 r7 r8))

(if (and (= r1 1000)
         (= r2 (* 100 (+ 0 1 2 3 4 5 6 7 8 9 10 10)))
         (= r3 1000)
         (= r4 2000)
         (= r5 4000)
         (eq r6 (list 2021000 2021000 2021000))
         (= r7 (+ 5 (* 5 100)))
         (= r8 1000))
    (print "SUCCESS")
    (print "FAILURE"))
