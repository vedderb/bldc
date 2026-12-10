; bc-compile: rest-args gives the extra arguments of a call, as in the interpreter,
; from interpreted and compiled callers, in tail calls and through apply.

(defun sum-rest (x y) (apply + (cons x (cons y (rest-args)))))
(defun nth-rest (i) (rest-args i))
(defun assoc-rest (k) (assoc (rest-args) k))
(defun with-var (x) { (var a (+ x 1)) (list a (rest-args)) })
(defun count-down (n) (if (= n 0) (rest-args) (count-down (- n 1) n)))
(defun tail-call (x) (sum-rest x 1 2 3))
(defun non-tail (x) (list (sum-rest x 1 2) (nth-rest 1 'a 'b)))

(defun run () (list (sum-rest 1 2) (sum-rest 1 2 3 4) (nth-rest 0) (nth-rest 1 'a 'b 'c)
                    (assoc-rest 'b '(a . 1) '(b . 2)) (with-var 1 'x 'y) (with-var 1)
                    (count-down 3) (tail-call 10) (non-tail 10) (apply sum-rest '(1 2 3 4))))

(define interpreted (run))

(define sum-rest   (bc-compile sum-rest))
(define nth-rest   (bc-compile nth-rest))
(define assoc-rest (bc-compile assoc-rest))
(define with-var   (bc-compile with-var))
(define count-down (bc-compile count-down))
(define tail-call  (bc-compile tail-call))
(define non-tail   (bc-compile non-tail))

(define compiled
  (and (eq (car sum-rest) 'bytecode) (eq (car nth-rest) 'bytecode) (eq (car assoc-rest) 'bytecode)
       (eq (car with-var) 'bytecode) (eq (car count-down) 'bytecode) (eq (car tail-call) 'bytecode)
       (eq (car non-tail) 'bytecode)))

(if (and compiled
         (eq interpreted '(3 10 nil b 2 (2 (x y)) (2 nil) (1) 16 (13 b) 10))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
