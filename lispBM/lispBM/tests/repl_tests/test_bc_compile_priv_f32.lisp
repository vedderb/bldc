; repl-args: -M 32768
; The built-in compiler needs more lbm_memory for these functions than the default 10 KB.
; bc-compile: private unaliased f32 accumulators (FBOX_LOCAL, FMA_LC_LOCAL, MADD_LOCAL)
; including exact IEEE-754 non-FMA bit equality, repeated-call isolation,
; mixed numeric types, and adversarial alias/escape cases that must NOT alias.

(define fbits-buf (bufcreate 4))
(defun fbits (f) {
  (bufset-f32 fbits-buf 0 f)
  (bufget-u32 fbits-buf 0)
})

(defun fma-loop (n) {
  (var x 0.0f32)
  (looprange i 0 n (setq x (+ (* x 0.999f32) 1.5f32)))
  x
})

(defun fma-comm (n) {
  (var x 1.25f32)
  (looprange i 0 n (setq x (+ 0.5f32 (* 0.75f32 x))))
  x
})

(defun fma-with-val-read (n) {
  (var x 0.0f32)
  (var cnt 0)
  (looprange i 0 n {
    (setq x (+ (* x 0.9f32) 1.0f32))
    (if (> (+ x 0.5f32) 5.0f32) (setq cnt (+ cnt 1)))
  })
  (list (fbits x) cnt)
})

(defun madd-buf (a b n) {
  (var out (bufcreate 4))
  {
    (var s 0.0f32)
    (looprange k 0 n
      (setq s (+ s (* (bufget-f32 a (* k 4)) (bufget-f32 b (* k 4))))))
    (bufset-f32 out 0 s)
  }
  (bufget-u32 out 0)
})

(defun madd-collect (n) {
  (var out-ls nil)
  (looprange i 0 n {
    (var s 0.0f32)
    (looprange k 0 4
      (setq s (+ s (* (+ i 1.0f32) (+ k 0.5f32)))))
    (setq out-ls (cons s out-ls))
  })
  (var bits nil)
  (loopforeach x out-ls (setq bits (cons (fbits x) bits)))
  bits
})

(defun madd-mixed (a b) {
  (var s 0.0f32)
  (looprange k 0 3
    (setq s (+ s (* a b))))
  s
})

; Adversarial escape cases — aliases MUST NOT observe later mutations!
(defun adv-alias-var () {
  (var x 0.0f32)
  (var y x)
  (looprange i 0 5 (setq x (+ (* x 0.5f32) 1.0f32)))
  (list (fbits x) (fbits y))
})

(defun adv-alias-setq () {
  (var x 0.0f32)
  (var y 0.0f32)
  (looprange i 0 5 {
    (setq x (+ (* x 0.5f32) 1.0f32))
    (if (= i 2) (setq y x))
  })
  (list (fbits x) (fbits y))
})

(defun adv-alias-cons () {
  (var x 0.0f32)
  (var g nil)
  (looprange i 0 5 {
    (setq x (+ (* x 0.5f32) 1.0f32))
    (if (= i 1) (setq g (cons x g)))
  })
  (list (fbits (car g)) (fbits x))
})

(defun adv-alias-break () {
  (var x 0.0f32)
  (var saved (looprange i 0 5 {
    (setq x (+ (* x 0.5f32) 1.0f32))
    (if (= i 2) (break x))
  }))
  (setq x (+ (* x 0.5f32) 1.0f32))
  (list (fbits saved) (fbits x))
})

(defun adv-shadow () {
  (var x 0.0f32)
  (looprange i 0 5 {
    (setq x (+ (* x 0.5f32) 1.0f32))
    (let ((x 99.0f32))
      (setq x (+ (* x 0.5f32) 1.0f32)))
  })
  (fbits x)
})

(define ba (bufcreate 32))
(define bb (bufcreate 32))
(looprange i 0 8 {
  (bufset-f32 ba (* i 4) (* (+ i 1) 0.5f32))
  (bufset-f32 bb (* i 4) (- 1.0f32 (* i 0.25f32)))
})

(defun run-all () {
  ; Repeated-call isolation: r1 must not change when fma-loop runs again
  (var r1 (fma-loop 10))
  (var r2 (fma-loop 200))
  (var r3 (fma-loop 2000))
  (list (fbits r1) (fbits r2) (fbits r3)
        (fbits (fma-comm 20))
        (fma-with-val-read 20)
        (madd-buf ba bb 8)
        (madd-collect 5)
        (fbits (madd-mixed 2 3))
        (madd-mixed 1.5f64 2.0f64)
        (trap (madd-mixed 'bad 2.0f32))
        (adv-alias-var)
        (adv-alias-setq)
        (adv-alias-cons)
        (adv-alias-break)
        (adv-shadow))
})

(define interp-res (run-all))

(define fma-loop (bc-compile fma-loop))
(define fma-comm (bc-compile fma-comm))
(define fma-with-val-read (bc-compile fma-with-val-read))
(define madd-buf (bc-compile madd-buf))
(define madd-collect (bc-compile madd-collect))
(define madd-mixed (bc-compile madd-mixed))
(define adv-alias-var (bc-compile adv-alias-var))
(define adv-alias-setq (bc-compile adv-alias-setq))
(define adv-alias-cons (bc-compile adv-alias-cons))
(define adv-alias-break (bc-compile adv-alias-break))
(define adv-shadow (bc-compile adv-shadow))

(define all-bc
  (and (eq (type-of fma-loop) 'type-bytecode)
       (eq (type-of fma-comm) 'type-bytecode)
       (eq (type-of fma-with-val-read) 'type-bytecode)
       (eq (type-of madd-buf) 'type-bytecode)
       (eq (type-of madd-collect) 'type-bytecode)
       (eq (type-of madd-mixed) 'type-bytecode)
       (eq (type-of adv-alias-var) 'type-bytecode)
       (eq (type-of adv-alias-setq) 'type-bytecode)
       (eq (type-of adv-alias-cons) 'type-bytecode)
       (eq (type-of adv-alias-break) 'type-bytecode)
       (eq (type-of adv-shadow) 'type-bytecode)))

(define comp-res (run-all))

(if (and all-bc (eq interp-res comp-res))
    (print "SUCCESS")
    (progn
      (print "INTERP:" interp-res)
      (print "COMP:  " comp-res)
      (print "FAILURE")))
