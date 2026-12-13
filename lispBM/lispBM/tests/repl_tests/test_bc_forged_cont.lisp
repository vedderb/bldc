; A continuation captured while bytecode frames are on the stack is an
; array that Lisp code can change. Running it must not trust the frames
; in it, for chunks in RAM as well as for chunks in flash, which stay
; cached when the VM is entered again.

(hide-trapped-error)

(define kk nil)
(define g (lambda (x) (call-cc (lambda (k) { (setq kk k) x }))))

; f2 and h2 call g. f1 and h1, format 8 bytecode (lbmc -d lists it):
;    0: GET_LOCAL     0
;    2: CALL_GLOBAL   f2 (or h2), 1 arg    <- returns to 5
;    5: PUSH_I8       16
;    7: POP
;    8: RETURN
; Returning to 6 instead runs the operand 16 as GET_LOCAL 6, outside
; the frame. Verification rejects 6 as a return address, the checked VM
; rejects the local.
(defun f2 (x) (+ (g x) 1))
(defun h2 (x) (+ (g x) 1))
(define f2 (bc-compile f2))
(define h2 (bc-compile h2))
(define f1 (list 'bytecode [8 1 1 0 4 0 9 0 16 0 51 0 1 3 16 6 55] [| f2 |] 0))
(define h1 (list 'bytecode [8 1 1 0 4 0 9 0 16 0 51 0 1 3 16 6 55] [| h2 |] 0))
(move-to-flash h1 h2)

; Set the return address in the header of the frame of callee.
(defun forge (k callee ret) {
  (var a (cdr k))
  (var done nil)
  (looprange i 0 (- (length a) 1)
    (if (and (not done) (eq (ix a i) callee) (eq (type-of (ix a (+ i 1))) 'type-u)) {
      (setix a (+ i 1) ret)
      (setq done t)
    }))
  done
})

; Runs in a thread of its own, as the continuation does not return to
; the caller of run. Created with eval so that it stays interpreted when
; this file is compiled with lbmc (run_compiled_tests.sh): compiled, cnt
; would be on the stack, and running the continuation would set it back
; to 0 and forge again forever.
(define scenario (eval '(lambda (top callee ret) {
  (var cnt 0)
  (var r (top 1))
  (setq cnt (+ cnt 1))
  (if (= cnt 1) (if (forge kk callee ret) (kk 5) 'not-forged) r)
})))

(defun run (top callee ret) {
  (spawn-trap scenario top callee ret)
  (recv ((exit-error (? tid) (? e)) (list 'error e))
        ((exit-ok (? tid) (? v)) (list 'ok v)))
})

(define ok-ram    (run f1 f2 5u))  ; (5 + 1)
(define bad-ram   (run f1 f2 6u))
(define far-ram   (run f1 f2 60000u))
(define ok-flash  (run h1 h2 5u))
(define bad-flash (run h1 h2 6u))
(define far-flash (run h1 h2 60000u))

(if (and (eq ok-ram '(ok 6))
         (eq ok-flash '(ok 6))
         (eq bad-ram '(error eval_error))
         (eq bad-flash '(error eval_error))
         (eq far-ram '(error eval_error))
         (eq far-flash '(error eval_error)))
    (print "SUCCESS")
    (print (list "FAILURE" ok-ram bad-ram far-ram ok-flash bad-flash far-flash)))
