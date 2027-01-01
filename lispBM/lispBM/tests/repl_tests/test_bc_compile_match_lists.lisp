; bc-compile: match on lists gives the same results as in the interpreter:
; lengths must agree, a binder can take the tail, and patterns nest.
; The functions are small, as bc-compile works in the REPL's small lbm_memory.

(defun ok-val (r) (match r ((exit-ok (? a)) a) (_ 'other)))
(defun err-val (r) (match r ((exit-error (? e)) e) (_ 'other)))
(defun tl (l) (match l ((a ? more) more) (_ 'no)))
(defun nest (l) (match l ((x ((? b) (? c))) (list b c))))
(defun empty (l) (match l (nil 'empty) ((? x) 'full)))

(defun run () (list (ok-val '(exit-ok 5)) (ok-val 5) (ok-val nil) (ok-val '(exit-ok)) (ok-val '(exit-ok 1 2))
                    (err-val (trap (car 1))) (tl '(a 1 2)) (tl '(a)) (tl '(b 1))
                    (nest '(x (2 3))) (nest '(x (2 3 4))) (nest '(y (2 3))) (empty nil) (empty '(1))))

(define interpreted (run))

(define ok-val  (bc-compile ok-val))
(define err-val (bc-compile err-val))
(define tl      (bc-compile tl))
(define nest    (bc-compile nest))
(define empty   (bc-compile empty))

(define compiled
  (and (eq (type-of ok-val) 'type-bytecode) (eq (type-of err-val) 'type-bytecode) (eq (type-of tl) 'type-bytecode)
       (eq (type-of nest) 'type-bytecode) (eq (type-of empty) 'type-bytecode)))

(if (and compiled
         (eq interpreted '(5 other other other other type_error (1 2) nil no (2 3) no_match no_match empty full))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
