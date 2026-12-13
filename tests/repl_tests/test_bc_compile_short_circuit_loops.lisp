; repl-args: -M 32768
; The built-in compiler needs more lbm_memory for these functions than the default 10 KB.
; bc-compile: short-circuit and/or/not in jump contexts, loopforeach UNCONS_JMP,
; variable-step loopfor (ADD_JLT_LLL), MUL_I8, commuted +/* i8, PUSH_MADD_LLL.

(define side-cnt 0)
(defun bump (v) { (setq side-cnt (+ side-cnt 1)) v })

(defun sc-if-and (a b) (if (and a (bump b)) 'yes 'no))
(defun sc-if-or  (a b) (if (or  a (bump b)) 'yes 'no))
(defun sc-if-not (a b) (if (not (and a (not (bump b)))) 'yes 'no))
(defun sc-if-empty () (list (if (and) 1 2) (if (or) 3 4)))
(defun sc-if-void (a b) {
  (var r 0)
  (if (and a (bump b)) (setq r 1))
  (if (or a (bump b)) nil (setq r (+ r 10)))
  r
})
(defun sc-cond (a b c)
  (cond ((and a (bump b)) 1)
        ((or b (bump c)) 2)
        (t 3)))
(defun sc-match-guard (x y)
  (match x
    ((? v) (and (> v 0) (bump y)) (+ v 10))
    (_ 0)))
(defun sc-while (n) {
  (var i n)
  (var s 0)
  (loopwhile (and (>= i 0) (> (bump i) 0)) {
    (setq s (+ s i))
    (setq i (- i 1))
  })
  s
})
(defun sc-nan () {
  (var nb (bufcreate 4))
  (bufset-u32 nb 0 0x7FC00000u32)
  (var nan (bufget-f32 nb 0))
  (list (if (or (< nan 1.0f32) nil) 1 2)
        (if (not (< nan 1.0f32)) 3 4)
        (if (and (not (< nan 1.0f32)) (not (>= nan 1.0f32))) 5 6))
})

; loopforeach edge cases
(defun fe-sum-void (ls) {
  (var s 0)
  (loopforeach x ls (setq s (+ s x)))
  s
})
(defun fe-last-val (ls) (loopforeach x ls (+ x 10)))
(defun fe-mut-it (ls) {
  (var s 0)
  (loopforeach x ls {
    (setq s (+ s x))
    (setq x 999)
  })
  s
})
(defun fe-dotted-break (ls) {
  (setq side-cnt 0)
  (loopforeach x ls {
    (setq side-cnt (+ side-cnt 1))
    (break x)
  })
})
(defun fe-eval-twice (ls) {
  (setq side-cnt 0)
  (var s 0)
  (loopforeach x (bump ls) (setq s (+ s x)))
  (list s side-cnt)
})

; variable-step loopfor (ADD_JLT_LLL and non-numeric fallback)
(defun vf-nested (n) {
  (var s 0)
  (looprange i 1 5
    (loopfor k i (< k n) (+ k i)
      (setq s (+ s k))))
  s
})
(defun vf-imm-var (n) {
  (var st 3)
  (var s 0)
  (loopfor k 0 (< k n) (+ k st) (setq s (+ s k)))
  s
})
(defun vf-double (n) {
  (var s 0)
  (loopfor k 1 (< k n) (+ k k) (setq s (+ s k)))
  s
})
(defun vf-param-step (n st) {
  (setq side-cnt 0)
  (loopfor k 0 (< k n) (+ k st) {
    (setq side-cnt (+ side-cnt 1))
    (if (= k 0) (break 42))
  })
})
(defun vf-mut-lim (n) {
  (var lim n)
  (var s 0)
  (var st 2)
  (loopfor k 0 (< k lim) (+ k st) {
    (setq s (+ s k))
    (if (= k 4) (setq lim 'bad))
  })
  s
})
(defun vf-float () {
  (var st 0.5f32)
  (var lim 3.0f32)
  (var s 0.0f32)
  (loopfor k 0.0f32 (< k lim) (+ k st) (setq s (+ s k)))
  s
})

; MUL_I8, commuted +/* i8, PUSH_MADD_LLL
(defun arith-fused (a b c)
  (list (* (+ (* a b) c) 4)
        (* 2 (+ a b))
        (+ 3 (* a b))
        (* (+ a 1) -3)
        (+ (* a b) c)))

(defun run-all () {
  (var r1 nil)
  (setq side-cnt 0)
  (var t1 (list (sc-if-and nil t) side-cnt (sc-if-and t t) side-cnt))
  (setq side-cnt 0)
  (var t2 (list (sc-if-or t nil) side-cnt (sc-if-or nil t) side-cnt))
  (setq side-cnt 0)
  (var t3 (list (sc-if-not nil t) side-cnt (sc-if-not t nil) side-cnt (sc-if-not t t) side-cnt))
  (var t4 (sc-if-empty))
  (setq side-cnt 0)
  (var t5 (list (sc-if-void nil nil) side-cnt (sc-if-void t t) side-cnt))
  (setq side-cnt 0)
  (var t6 (list (sc-cond nil nil t) side-cnt (sc-cond t t nil) side-cnt))
  (setq side-cnt 0)
  (var t7 (list (sc-match-guard -1 t) side-cnt (sc-match-guard 5 t) side-cnt))
  (setq side-cnt 0)
  (var t8 (list (sc-while 4) side-cnt))
  (var t9 (sc-nan))
  (var t10 (list (fe-sum-void nil)
                 (fe-sum-void '(7))
                 (fe-sum-void '(1 2 3 4 5))
                 (fe-sum-void '(1 2 nil 4 5))
                 (fe-last-val nil)
                 (fe-last-val '(7))
                 (fe-last-val '(1 2 3))
                 (fe-last-val '(1 2 nil 9))
                 (fe-mut-it '(10 20 30))))
  (var t11 (list (trap (fe-dotted-break (cons 1 42))) side-cnt
                 (trap (fe-sum-void 42))
                 (fe-eval-twice '(3 4 5))))
  (var t12 (list (vf-nested 20) (vf-imm-var 20) (vf-double 50) (vf-float)
                 (trap (vf-param-step 10 'bad)) side-cnt
                 (trap (vf-mut-lim 20))))
  (var t13 (list (arith-fused 3 4 5)
                 (arith-fused 1.5f32 2.0f32 0.25f32)
                 (trap (arith-fused 'bad 2 3))
                 (trap (arith-fused 2 3 'bad))))
  (list t1 t2 t3 t4 t5 t6 t7 t8 t9 t10 t11 t12 t13)
})

(define interp-res (run-all))

(define sc-if-and (bc-compile sc-if-and))
(define sc-if-or (bc-compile sc-if-or))
(define sc-if-not (bc-compile sc-if-not))
(define sc-if-empty (bc-compile sc-if-empty))
(define sc-if-void (bc-compile sc-if-void))
(define sc-cond (bc-compile sc-cond))
(define sc-match-guard (bc-compile sc-match-guard))
(define sc-while (bc-compile sc-while))
(define sc-nan (bc-compile sc-nan))
(define fe-sum-void (bc-compile fe-sum-void))
(define fe-last-val (bc-compile fe-last-val))
(define fe-mut-it (bc-compile fe-mut-it))
(define fe-dotted-break (bc-compile fe-dotted-break))
(define fe-eval-twice (bc-compile fe-eval-twice))
(define vf-nested (bc-compile vf-nested))
(define vf-imm-var (bc-compile vf-imm-var))
(define vf-double (bc-compile vf-double))
(define vf-param-step (bc-compile vf-param-step))
(define vf-mut-lim (bc-compile vf-mut-lim))
(define vf-float (bc-compile vf-float))
(define arith-fused (bc-compile arith-fused))

(define all-bc
  (and (eq (type-of sc-if-and) 'type-bytecode)
       (eq (type-of sc-if-or) 'type-bytecode)
       (eq (type-of sc-if-not) 'type-bytecode)
       (eq (type-of sc-if-empty) 'type-bytecode)
       (eq (type-of sc-if-void) 'type-bytecode)
       (eq (type-of sc-cond) 'type-bytecode)
       (eq (type-of sc-match-guard) 'type-bytecode)
       (eq (type-of sc-while) 'type-bytecode)
       (eq (type-of sc-nan) 'type-bytecode)
       (eq (type-of fe-sum-void) 'type-bytecode)
       (eq (type-of fe-last-val) 'type-bytecode)
       (eq (type-of fe-mut-it) 'type-bytecode)
       (eq (type-of fe-dotted-break) 'type-bytecode)
       (eq (type-of fe-eval-twice) 'type-bytecode)
       (eq (type-of vf-nested) 'type-bytecode)
       (eq (type-of vf-imm-var) 'type-bytecode)
       (eq (type-of vf-double) 'type-bytecode)
       (eq (type-of vf-param-step) 'type-bytecode)
       (eq (type-of vf-mut-lim) 'type-bytecode)
       (eq (type-of vf-float) 'type-bytecode)
       (eq (type-of arith-fused) 'type-bytecode)))

(define comp-res (run-all))

(if (and all-bc (eq interp-res comp-res))
    (print "SUCCESS")
    (progn
      (print "INTERP:" interp-res)
      (print "COMP:  " comp-res)
      (print "FAILURE")))
