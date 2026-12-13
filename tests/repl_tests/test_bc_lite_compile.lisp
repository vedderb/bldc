; bc-lite-compile: functions in its subset give the same results compiled as
; interpreted, and functions outside it are returned unchanged.

(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defun lp (n) (let ((s 0)) (progn (looprange i 0 n (setq s (+ s (* i 2)))) s)))
(defun cnt (n) { (var i 0) (var s 0) (loopwhile (< i n) { (setq s (+ s i)) (setq i (+ i 1)) }) s })
(defun brk (n) (looprange i 0 100 (if (> i n) (break (list 'stop i)) i)))
(defun lf (n) (let ((acc nil)) { (loopfor i 0 (< i n) (+ i 1) (setq acc (cons i acc))) acc }))
(defun cnd (x) (cond ((< x 0) 'neg) ((= x 0) 'zero) (t 'pos)))
(defun ao (a) (list (and a 1) (or a 2) (and) (or) (and 1 2 a) (or nil nil 3)))
(defun bf (v) (let ((b (bufcreate 4))) { (bufset-u16 b 0 v) (bufset-u8 b 2 7) (list (bufget-u16 b 0) (bufget-u8 b 2) (buflen b)) }))
(defun gl (x) { (define gv (+ x 1)) (setq gv (* gv 2)) gv })
(defun fl (x) (list 1.5 "str" 1000 -129 'sym (+ x 0.5) [1 2]))
(defun lpf (n) (loop ((i 0) (s 0)) (< i n) { (setq s (+ s i)) (setq i (+ i 1)) }))
(defun ap (l) (map (fn (x) (* x 2)) l))
(defun mt (x) (match x ((a . _) 1) (_ 2)))

(define fns '(fib lp cnt brk lf cnd ao bf gl fl lpf ap mt))
(define args '(10 100 10 5 5 3 nil 258 4 1 10 (1 2) (a)))

(defun run-all () (let ((r nil)) { (looprange i 0 (length fns) (setq r (cons ((eval (ix fns i)) (ix args i)) r))) (reverse r) }))

(define interpreted (run-all))
(define ap0 ap)
(define mt0 mt)
; The compiled test run has compiled the functions already, so ap and mt
; are only refused as forms when they are closures here
(define mt-reason (if (and (list? mt) (eq (car mt) 'closure)) "unsupported form" "not a closure"))
(loopforeach f fns { (gc) (set f (bc-lite-compile (eval f))) })

(if (and (eq (map (fn (f) (type-of (eval f))) (take fns 11))
             '(type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode type-bytecode))
         (eq ap ap0)
         (eq mt mt0)
         (eq (bc-lite-compile-reason mt) mt-reason)
         (eq (run-all) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
