; repl-args: -H 400000
; Regression tests for bytecode compiler and CLI audit fixes.

; --- Deep nesting in bc-compile and bc-lite-compile ---
; 100000 levels overflow the C stack in any walker that recurses without
; a depth limit. A quoted constant is data and still compiles.
(define deep nil)
(looprange i 0 100000 (setq deep (list deep)))
(define deep-q (type-of (bc-compile (eval (list 'lambda '() (list 'quote deep))))))
(setq deep 1)
(gc)
(looprange i 0 100000 (setq deep (list '+ 1 deep)))
(define deep-call (type-of (bc-compile (eval (list 'lambda '() deep)))))
(setq deep 1)
(gc)
(looprange i 0 100000 (setq deep (list 'and deep 1)))
(define deep-if (type-of (bc-lite-compile (eval (list 'lambda '() (list 'if deep 1 2))))))
(setq deep nil)
(gc)
(define deep-ok (and (eq deep-q 'type-bytecode)
                     (not (eq deep-call 'type-bytecode))
                     (not (eq deep-if 'type-bytecode))))

; --- Cyclic lists in bc-compile and bc-lite-compile ---
(define cyc (list '+ 1))
(setcdr (cdr cyc) cyc)
(define cyc-fn (eval (list 'lambda '() cyc)))
(define cyc-bc   (bc-compile cyc-fn))
(define cyc-lite (bc-lite-compile cyc-fn))
(setcdr (cdr cyc) nil)
(define cyc-ok (and (not (eq (type-of cyc-bc) 'type-bytecode))
                    (not (eq (type-of cyc-lite) 'type-bytecode))))
(setq cyc nil)
(setq cyc-fn nil)
(setq cyc-bc nil)
(setq cyc-lite nil)

; --- recv-to evaluates its timeout once ---
; (progn 'tmo) is the symbol tmo, a type error. Evaluated a second time
; it is 0.001 and the receive times out instead.
(define tmo 0.001)
(defun rtq () (recv-to (progn 'tmo) ((never (? x)) x)))
(define rtq (bc-compile rtq))
(define rto-ok (and (eq (type-of rtq) 'type-bytecode)
                    (eq (trap (rtq)) '(exit-error type_error))))

; --- Direct references to env-dependent builtins stay interpreted ---
(define fc-eval (eval '(lambda () eval)))
(define fc-set  (eval '(lambda () setvar)))
(define fc-setq (eval '(lambda () setq)))
(define fc-ok (and (not (eq (type-of (bc-compile fc-eval)) 'type-bytecode))
                   (not (eq (type-of (bc-compile fc-set))  'type-bytecode))
                   (not (eq (type-of (bc-compile fc-setq)) 'type-bytecode))
                   (not (eq (type-of (bc-lite-compile fc-eval)) 'type-bytecode))
                   (not (eq (type-of (bc-lite-compile fc-set))  'type-bytecode))
                   (not (eq (type-of (bc-lite-compile fc-setq)) 'type-bytecode))))

; --- setq of a let/var binding from its own or a later value stays interpreted ---
(define pend-let-fn  (eval '(lambda () (let ((x (setq x 1))) x))))
(define pend-let2-fn (eval '(lambda () (let ((a (setq b 1)) (b 2)) b))))
(define pend-var-fn  (eval '(lambda () (progn (var x (setq x 1)) x))))
(define pend-ok (and (not (eq (type-of (bc-compile pend-let-fn))  'type-bytecode))
                     (not (eq (type-of (bc-compile pend-let2-fn)) 'type-bytecode))
                     (not (eq (type-of (bc-compile pend-var-fn))  'type-bytecode))
                     (not (eq (type-of (bc-lite-compile pend-let-fn))  'type-bytecode))
                     (not (eq (type-of (bc-lite-compile pend-let2-fn)) 'type-bytecode))
                     (not (eq (type-of (bc-lite-compile pend-var-fn))  'type-bytecode))))

; --- bc-lite loopfor with a step wider than 32 bits ---
(define lf-big (eval '(lambda () { (var c 0) (loopfor i 0 (< i 3) (+ i 4294967296) (setq c (+ c 1))) c })))
(define lf-big-c (bc-lite-compile lf-big))
(define lf-ok (and (eq (type-of lf-big-c) 'type-bytecode)
                   (= (lf-big-c) (lf-big))))

; --- Loop hygiene poisons the actual macro names (a01, a02, a04) ---
(define hyg-fn (eval '(lambda () (looprange i 0 3 (setq a01 1)))))
(define hyg-ok (not (eq (type-of (bc-compile hyg-fn)) 'type-bytecode)))

; --- Destructuring let rejects nil and short lists with type_error ---
(defun destr-let (v) (let (((a b) v)) (list a b)))
(define destr-let (bc-compile destr-let))
(define destr-ok (and (eq (type-of destr-let) 'type-bytecode)
                      (eq (trap (destr-let nil))  '(exit-error type_error))
                      (eq (trap (destr-let '(1))) '(exit-error type_error))
                      (eq (destr-let '(1 2)) '(1 2))))

; --- rest-args with a non-numeric argument returns the whole list ---
(defun ra-fn (k) (rest-args k))
(define ra-fn (bc-compile ra-fn))
(define ra-ok (and (eq (type-of ra-fn) 'type-bytecode)
                   (= (ra-fn 1 10 20 30) 20)
                   (eq (ra-fn 'x 10 20 30) '(10 20 30))
                   (eq (ra-fn nil 10 20 30) '(10 20 30))))

; --- An unnamed runtime symbol is not compiled as a literal ---
(define anon-sym (u2sym 0x4FFFFu))
(eval (list 'define anon-sym 55))
(define anon-fn (eval (list 'lambda '() anon-sym)))
(define anon-bc (bc-compile anon-fn))
(define anon-ok (and (not (eq (type-of anon-bc) 'type-bytecode))
                     (= (anon-bc) 55)))

; --- lbmc_cli: float syntax, case folding, dotted destructuring, forward
;     and def macros, array scanning, char escapes, loopwhile-thd nil ---
(defun cli-floats () (list 1.5e-3 1.5e3 -.5 1.5e3f64 -0.0 -0.0f64 1.0e200f64 1.0e-200f64))
(defun cli-case (X) (IF X (Let ((Y 2)) (+ X y)) 9))
(defun cli-dot-let (p) (let (((a . b) p)) (list a b)))
(defun cli-dot-var (p) { (var (a b . c) p) (list a b c) })
(define m-cnt 0)
(defun cli-fwd-m () { (setq m-cnt 0) (m-fwd (setq m-cnt (+ m-cnt 1))) m-cnt })
(defmacro m-fwd (e) `(progn ,e ,e))
(def m-def (macro (e) `(progn ,e ,e)))
(defun cli-def-m () { (setq m-cnt 0) (m-def (setq m-cnt (+ m-cnt 1))) m-cnt })
(defun cli-arr-esc () (list [| "]" 1 |] [| \#] 2 |] (list \#\0 \#\a \#\b \#\t \#\n \#\v \#\f \#\r \#\e \#\s \#\" \#\\ \#\d)))
(define thd-v 0)
(loopwhile-thd nil (= thd-v 0) (setq thd-v 19))
(loopwhile (= thd-v 0) (yield 100))
(define fl (cli-floats))
(define cli-ok (and (= (ix fl 0) 1.5e-3)
                    (= (ix fl 1) 1.5e3)
                    (= (ix fl 2) -.5)
                    (= (ix fl 3) 1.5e3f64)
                    (eq (str-from-n (ix fl 4) "%.1f") "-0.0")
                    (eq (str-from-n (ix fl 5) "%.1f") "-0.0")
                    (= (ix fl 6) 1.0e200f64)
                    (= (ix fl 7) 1.0e-200f64)
                    (= (cli-case 5) 7)
                    (= (cli-case nil) 9)
                    (eq (cli-dot-let '(1 2 3)) '(1 (2 3)))
                    (eq (cli-dot-let '(1 . 2)) '(1 2))
                    (eq (cli-dot-var '(1 2 3 4)) '(1 2 (3 4)))
                    (= (cli-fwd-m) 2)
                    (= (cli-def-m) 2)
                    (eq (ix (cli-arr-esc) 0) [| "]" 1 |])
                    (eq (ix (cli-arr-esc) 1) [| \#] 2 |])
                    (eq (ix (cli-arr-esc) 2) (list 0b 7b 8b 9b 10b 11b 12b 13b 27b 32b 34b 92b 127b))
                    (= thd-v 19)))

(if (and deep-ok cyc-ok rto-ok fc-ok pend-ok lf-ok hyg-ok destr-ok ra-ok anon-ok cli-ok)
    (print "SUCCESS")
    (print "FAILURE"))
