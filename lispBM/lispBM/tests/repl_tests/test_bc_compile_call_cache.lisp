; The VM caches the target of the last global call. Rebinding that
; global from compiled code, in the middle of a loop that keeps calling
; it, must take effect at the next call. Also rebinding an unrelated
; global must not disturb the cached call.

(defun h1 (x) (+ x 1))
(defun h2 (x) (+ x 100))
(define h h1)
(define other 0)

(defun f-def (n) { (var s 0) (loopfor i 0 (< i n) (+ i 1) { (setq s (+ s (h i))) (if (= i 2) (define h h2) nil) }) s })
(defun f-setq (n) { (var s 0) (loopfor i 0 (< i n) (+ i 1) { (setq s (+ s (h i))) (if (= i 2) (setq h h2) nil) }) s })
(defun f-set (n) { (var s 0) (loopfor i 0 (< i n) (+ i 1) { (setq s (+ s (h i))) (if (= i 2) (set 'h h2) nil) }) s })
(defun f-other (n) { (var s 0) (loopfor i 0 (< i n) (+ i 1) { (setq s (+ s (h i))) (setq other i) (define other2 i) }) s })

(define f-def (bc-compile f-def))
(define f-setq (bc-compile f-setq))
(define f-set (bc-compile f-set))
(define f-other (bc-compile f-other))

; h1 for i = 0..2, then h2 for i = 3, 4: 1 + 2 + 3 + 103 + 104
(define r1 (progn (define h h1) (f-def 5)))
(define r2 (progn (define h h1) (f-setq 5)))
(define r3 (progn (define h h1) (f-set 5)))
(define r4 (progn (define h h1) (f-other 5)))

(if (and (eq (type-of f-def) 'type-bytecode) (eq (type-of f-setq) 'type-bytecode)
         (eq (type-of f-set) 'type-bytecode) (eq (type-of f-other) 'type-bytecode)
         (= r1 213) (= r2 213) (= r3 213)
         (= r4 15) (= other 4) (= other2 4))
    (print "SUCCESS")
    (print "FAILURE"))
