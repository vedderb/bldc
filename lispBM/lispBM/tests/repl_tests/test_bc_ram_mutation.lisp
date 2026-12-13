; Bytecode in RAM is opaque and immutable: mutating or freeing the
; source arrays passed to (bytecode ...) or attempting to mutate the
; bytecode object while one of its frames waits for an interpreted call,
; a sleep or a yield cannot change the running function.

(hide-trapped-error)

; A fresh copy, as a literal in a function body is one shared array.
(defun copy (src) {
  (var b (bufcreate (buflen src)))
  (bufcpy b 0 src 0 (buflen src))
  b
})

; Format 8 bytecode (lbmc -d lists it):
;    0: GET_LOCAL     0
;    2: CALL_GLOBAL   c0, 1 arg    <- returns to 5
;    5: PUSH_I8       16
;    7: POP
;    8: RETURN
(defun mk-a (m) {
  (var code (copy [8 1 1 0 8 0 9 0 16 0 51 0 1 3 16 6 55]))
  (var consts (array m))
  (list (bytecode code consts 0) code consts)
})

;    0: GET_LOCAL     0
;    2: CALL_GLOBAL   c0, 1 arg
;    5: POP
;    6: CALL_EXT      c1, 0 args
;    9: RETURN
(defun mk-b (m) {
  (var code (copy [8 1 1 0 8 0 10 0 16 0 51 0 1 6 49 1 0 55]))
  (var consts (array m 'systime))
  (list (bytecode code consts 0) code consts)
})

(defun run (f x) {
  (spawn-trap (fn () (f x)))
  (recv ((exit-error (? tid) (? e)) (list 'error e))
        ((exit-ok (? tid) (? v)) (list 'ok v)))
})

; Corrupting the source code bytearray after (bytecode ...) does not
; affect the bytecode object.
(defun break-code (code) {
  (bufset-u8 code 13 16)
  (bufset-u8 code 14 9)
})

(define m-id (fn (x) x))
(define a0 (mk-a 'm-id))
(define r-id (run (ix a0 0) 7))

; Mutate source code bytearray while frame is active.
(define m-buf (fn (x) { (break-code (ix a1 1)) x }))
(define a1 (mk-a 'm-buf))
(define r-buf (run (ix a1 0) 7))

; Mutate source constants lisparray while frame is active.
(define m-setix (fn (x) { (setix (ix b1 2) 1 100000000) x }))
(define b1 (mk-b 'm-setix))
(define r-setix (run (ix b1 0) 7))

; Direct mutation attempts on the bytecode object itself fail cleanly.
(define m-direct (fn (x) {
  (setcar (ix a2 0) 1)
  (setcdr (ix a2 0) 1)
  x
}))
(define a2 (mk-a 'm-direct))
(define r-direct (run (ix a2 0) 7))
(define r-reject
  (and (eq (trap (setix (ix a2 0) 0 1)) '(exit-error type_error))
       (eq (trap (bufset-u8 (ix a2 0) 0 1)) '(exit-error type_error))))

; Freeing the source code bytearray while frame is active.
(define m-free (fn (x) { (free (ix a3 1)) x }))
(define a3 (mk-a 'm-free))
(define r-free (run (ix a3 0) 7))

; Another thread mutates source code while the frame sleeps or yields.
(define m-sleep (fn (x) { (sleep 0.05) x }))
(define a4 (mk-a 'm-sleep))
(spawn (fn () { (sleep 0.01) (break-code (ix a4 1)) }))
(define r-sleep (run (ix a4 0) 7))

(define m-yield (fn (x) { (yield 50000) x }))
(define a5 (mk-a 'm-yield))
(spawn (fn () { (sleep 0.01) (break-code (ix a5 1)) }))
(define r-yield (run (ix a5 0) 7))

; Running many other RAM bytecode objects while a frame is active and
; mutating its source buffer still returns cleanly.
(define fill (map (fn (i) (bytecode [8 1 1 0 1 0 3 0 16 0 55] nil 0)) (range 64)))
(define ev-calls 0)
(define m-evict (fn (x) {
  (setq ev-calls (+ ev-calls 1))
  (if (= ev-calls 1) {
    (map (fn (g) (g 1)) fill)
    (break-code (ix a7 1))
    ((ix a7 0) 1)
  } nil)
  x
}))
(define a7 (mk-a 'm-evict))
(define r-evict (run (ix a7 0) 7))
(define fill nil)

(print (list r-id r-buf r-setix r-direct r-free r-sleep r-yield r-evict))

(if (and (eq r-id '(ok 7))
         (eq r-buf '(ok 7))
         (eq (car r-setix) 'ok)
         (eq r-direct '(ok 7))
         r-reject
         (eq r-free '(ok 7))
         (eq r-sleep '(ok 7))
         (eq r-yield '(ok 7))
         (eq r-evict '(ok 7)))
    (print "SUCCESS")
    (print "FAILURE"))
