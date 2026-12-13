; Bytecode in RAM changed while one of its frames waits for an
; interpreted call, a sleep or a yield. The frame must be checked again
; when the VM returns to it.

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
(defun mk-a (m) (list 'bytecode (copy [8 1 1 0 8 0 9 0 16 0 51 0 1 3 16 6 55]) (list-to-array (list m)) 0))

;    0: GET_LOCAL     0
;    2: CALL_GLOBAL   c0, 1 arg
;    5: POP
;    6: CALL_EXT      c1, 0 args
;    9: RETURN
(defun mk-b (m) (list 'bytecode (copy [8 1 1 0 8 0 10 0 16 0 51 0 1 6 49 1 0 55]) (list-to-array (list m 'systime)) 0))

(defun run (f x) {
  (spawn-trap (fn () (f x)))
  (recv ((exit-error (? tid) (? e)) (list 'error e))
        ((exit-ok (? tid) (? v)) (list 'ok v)))
})

(defun is-err (r) (eq (car r) 'error))

; PUSH_I8 16 becomes GET_LOCAL 9, outside the frame.
(defun break-a (f) {
  (bufset-u8 (ix f 1) 13 16)
  (bufset-u8 (ix f 1) 14 9)
})

(define m-id (fn (x) x))
(define a0 (mk-a 'm-id))
(define r-id (run a0 7))

(define m-buf (fn (x) { (break-a a1) x }))
(define a1 (mk-a 'm-buf))
(define r-buf (run a1 7))

; The extension symbol becomes a number.
(define m-setix (fn (x) { (setix (ix b1 2) 1 100000000) x }))
(define b1 (mk-b 'm-setix))
(define r-setix (run b1 7))

; Too short for the return address.
(define m-setcar (fn (x) { (setcar (cdr a2) [8 1 1 0 8 0 3 0 16 0 55]) x }))
(define a2 (mk-a 'm-setcar))
(define r-setcar (run a2 7))

(define m-free (fn (x) { (free (ix a3 1)) x }))
(define a3 (mk-a 'm-free))
(define r-free (run a3 7))

; Another thread changes the code while the frame sleeps or yields.
(define m-sleep (fn (x) { (sleep 0.05) x }))
(define a4 (mk-a 'm-sleep))
(spawn (fn () { (sleep 0.01) (break-a a4) }))
(define r-sleep (run a4 7))

(define m-yield (fn (x) { (yield 50000) x }))
(define a5 (mk-a 'm-yield))
(spawn (fn () { (sleep 0.01) (break-a a5) }))
(define r-yield (run a5 7))

; Changed while out of the cache. Calling it again caches the new code,
; which is valid, but 5 is now inside an instruction:
;    0: GET_LOCAL 0
;    2: PUSH_I8 5
;    4: PUSH_I8 16
;    6: POP
;    7: POP
;    8: RETURN
(define fill (map (fn (i) (list 'bytecode [8 1 1 0 1 0 3 0 16 0 55] nil 0)) (range 256)))
(define ev-calls 0)
(define m-evict (fn (x) {
  (setq ev-calls (+ ev-calls 1))
  (if (= ev-calls 1) {
    (map (fn (g) (g 1)) fill)
    (var c (ix a7 1))
    (looprange i 0 7 (bufset-u8 c (+ 10 i) (ix '(3 5 3 16 6 6 55) i)))
    (a7 1)
  } nil)
  x
}))
(define a7 (mk-a 'm-evict))
(define r-evict (run a7 7))
(define fill nil)

; The same, one frame further down: the VM returns from b8 into a8
; without leaving the VM.
(define m-deep (fn (x) {
  (var c (ix a8 1))
  (looprange i 0 7 (bufset-u8 c (+ 10 i) (ix '(3 5 3 16 6 6 55) i)))
  (a8 1)
  x
}))
(define b8 (mk-a 'm-deep))
(define a8 (mk-a 'b8))
(define r-deep (run a8 7))

; Stores into other arrays do not change the result.
(define other [1 2 3])
(define m-other (fn (x) { (bufset-u8 other 0 9) (setix (ix b1 2) 0 'm-id) x }))
(define a6 (mk-a 'm-other))
(define r-other (run a6 7))

; RAM caller evicted by a colliding flash callee that tail-calls another
; flash callee, which mutates the caller and re-caches it (evicting only
; the flash callee, not bumping bc_epoch). Returning must still verify
; the caller at ret_pc.
(define cur-f1 nil)
(define f3-cur nil)
(define f2-cur nil)
(define m-coll (fn (x) {
  (var c (ix cur-f1 1))
  (looprange i 0 7 (bufset-u8 c (+ 10 i) (ix '(3 5 3 16 6 6 55) i)))
  (cur-f1 1)
  x
}))
; f2: GET_LOCAL 0; TAIL_CALL_GLOBAL f3-cur, 1
; f3: GET_LOCAL 0; CALL_GLOBAL m-coll, 1; RETURN
(define f2-code [8 1 1 0 8 0 5 0 16 0 52 0 1])
(define f3-code [8 1 1 0 8 0 6 0 16 0 51 0 1 55])
(define f2-pool (map (fn (i) (list 'bytecode f2-code [| f3-cur |] 0)) (range 16)))
(define f3-pool (map (fn (i) (list 'bytecode f3-code [| m-coll |] 0)) (range 4)))
(move-to-flash f2-pool f3-pool)
(define coll-ok t)
(looprange i 0 16
  (looprange j 0 4 {
    (setq f3-cur (ix f3-pool j))
    (setq f2-cur (ix f2-pool i))
    (setq cur-f1 (mk-a 'f2-cur))
    (if (not (is-err (run cur-f1 7))) (setq coll-ok nil))
  }))

; Mutating the head cell's cdr via eval with a custom environment + GC.
(define m-eval (fn (x) {
  (eval (list a9) '(setq bytecode (list [8 1 1 0 8 0 3 0 16 0 55])))
  (gc)
  x
}))
(define a9 (mk-a 'm-eval))
(define r-eval (run a9 7))

(print (list r-id r-buf r-setix r-setcar r-free r-sleep r-yield r-evict r-deep r-other coll-ok r-eval))

(if (and (eq r-id '(ok 7))
         (is-err r-buf)
         (is-err r-setix)
         (is-err r-setcar)
         (is-err r-free)
         (is-err r-sleep)
         (is-err r-yield)
         (is-err r-evict)
         (is-err r-deep)
         (eq r-other '(ok 7))
         coll-ok
         (is-err r-eval))
    (print "SUCCESS")
    (print "FAILURE"))
