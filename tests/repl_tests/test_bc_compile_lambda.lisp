; bc-compile: a lambda in a function body becomes a closure as in the interpreter,
; with copies of the locals it uses. A local that is set anywhere stays shared,
; so then the function is left to the interpreter. So is a lambda that refers to
; the name it is bound to, or a later name of the same let: the interpreter's
; closure sees the value bound after it is made, a copy cannot.

(defun all-t (l) (map (fn (x) t) l))
(defun add-off (l off) (map (fn (x) (+ x off)) l))
(defun mul-var (l) { (var k 10) (map (lambda (x) (* x k)) l) })
(defun shadow (x l) (map (fn (x) (+ x 1)) l))
(defun per-iter () { (var fs nil) (looprange i 0 3 (setq fs (cons (fn () i) fs))) (map (fn (f) (f)) fs) })
(defun adder (n) (fn (x) (+ x n)))
(defun nested (n) (map (fn (x) (map (fn (y) (+ x y n)) '(1 2))) '(10 20)))
(defun set-after (n) { (var f (fn () n)) (setq n 5) (f) })
(defun set-inside (n) { ((fn () (setq n 5))) n })
(define g 'global-g)
(define od 'global-od)
(defun rec-var (n) { (var g (fn (k) (if (= k 0) 'done (g (- k 1))))) (g n) })
(defun rec-let (n) (let ((g (fn (k) (if (= k 0) 'done (g (- k 1)))))) (g n)))
(defun mutual (n) (let ((ev (fn (k) (if (= k 0) 'even (od (- k 1)))))
                        (od (fn (k) (if (= k 0) 'odd (ev (- k 1))))))
                    (list (ev n) (od n))))
(defun earlier (n) (let ((a (* n 2)) (h (fn () a))) (h)))
(defun outer-name (n) { (var h (fn () n)) (var n (+ n 1)) (list (h) n) })

(defun run () (list (all-t '(1 2 3)) (add-off '(1 2) 10) (mul-var '(1 2)) (shadow 100 '(1 2))
                    (per-iter) ((adder 5) 1) (nested 100) (set-after 1) (set-inside 1)
                    (rec-var 3) (rec-let 3) (mutual 4) (earlier 5) (outer-name 1)))

(define interpreted (run))

(define all-t      (bc-compile all-t))
(define add-off    (bc-compile add-off))
(define mul-var    (bc-compile mul-var))
(define shadow     (bc-compile shadow))
(define per-iter   (bc-compile per-iter))
(define adder      (bc-compile adder))
(define nested     (bc-compile nested))
(define set-after  (bc-compile set-after))
(define set-inside (bc-compile set-inside))
(define rec-var    (bc-compile rec-var))
(define rec-let    (bc-compile rec-let))
(define mutual     (bc-compile mutual))
(define earlier    (bc-compile earlier))
(define outer-name (bc-compile outer-name))

(define compiled
  (and (eq (type-of all-t) 'type-bytecode) (eq (type-of add-off) 'type-bytecode) (eq (type-of mul-var) 'type-bytecode)
       (eq (type-of shadow) 'type-bytecode) (eq (type-of per-iter) 'type-bytecode) (eq (type-of adder) 'type-bytecode)
       (eq (type-of nested) 'type-bytecode)
       (eq (type-of earlier) 'type-bytecode) (eq (type-of outer-name) 'type-bytecode)
       (eq (car set-after) 'closure) (eq (car set-inside) 'closure)
       (eq (car rec-var) 'closure) (eq (car rec-let) 'closure) (eq (car mutual) 'closure)))

(if (and compiled
         (eq interpreted '((t t t) (11 12) (10 20) (2 3) (2 1 0) 6 ((111 112) (121 122)) 5 5
                           done done (even odd) 10 (1 2)))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
