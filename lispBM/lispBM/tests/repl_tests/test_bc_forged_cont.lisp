; A continuation captured while bytecode frames are on the stack stores
; the stack in an opaque LBM_TYPE_CONT_STACK object. Lisp code cannot
; inspect or rewrite saved frames in it, for chunks in RAM or in flash,
; and restoring the continuation runs cleanly.

(hide-trapped-error)

(define kk nil)
(define g (lambda (x) (call-cc (lambda (k) { (setq kk k) x }))))

; f2 and h2 call g. f1 and h1, format 8 bytecode (lbmc -d lists it):
;    0: GET_LOCAL     0
;    2: CALL_GLOBAL   f2 (or h2), 1 arg    <- returns to 5
;    5: PUSH_I8       16
;    7: POP
;    8: RETURN
(defun f2 (x) (+ (g x) 1))
(defun h2 (x) (+ (g x) 1))
(define f2 (bc-compile f2))
(define h2 (bc-compile h2))
(define f1 (bytecode [8 1 1 0 4 0 9 0 16 0 51 0 1 3 16 6 55] [| f2 |] 0))
(define h1 (bytecode [8 1 1 0 4 0 9 0 16 0 51 0 1 3 16 6 55] [| h2 |] 0))
(move-to-flash h1 h2)

; Attempting to read or mutate the saved continuation stack fails because
; it is an opaque LBM_TYPE_CONT_STACK object.
(defun try-forge (k ret) {
  (var a (cdr k))
  (and (eq (type-of a) 'type-cont-stack)
       (eq (ix a 0) nil)
       (eq (setcar a ret) nil)
       (eq (setcdr a ret) nil))
})

; Runs in a thread of its own, as the continuation does not return to
; the caller of run. Created with eval so that it stays interpreted when
; this file is compiled with lbmc (run_compiled_tests.sh): compiled, cnt
; would be on the stack, and running the continuation would set it back
; to 0 and loop forever.
(define scenario (eval '(lambda (top ret) {
  (var cnt 0)
  (var r (top 1))
  (setq cnt (+ cnt 1))
  (if (= cnt 1)
      (if (try-forge kk ret) (kk 5) 'forge-not-blocked)
      r)
})))

(defun run (top ret) {
  (spawn-trap scenario top ret)
  (recv ((exit-error (? tid) (? e)) (list 'error e))
        ((exit-ok (? tid) (? v)) (list 'ok v)))
})

(define ok-ram    (run f1 6u))
(define ok-flash  (run h1 6u))
(define far-ram   (run f1 60000u))
(define far-flash (run h1 60000u))

; On the main thread (outside spawn-trap), confirm setix and car reject
; the captured LBM_TYPE_CONT_STACK with type_error.
(define reject-setix (eq (trap (setix (cdr kk) 0 6u)) '(exit-error type_error)))
(define reject-car   (eq (trap (car (cdr kk))) '(exit-error type_error)))

(if (and (eq ok-ram '(ok 6))
         (eq ok-flash '(ok 6))
         (eq far-ram '(ok 6))
         (eq far-flash '(ok 6))
         reject-setix
         reject-car)
    (print "SUCCESS")
    (print (list "FAILURE" ok-ram ok-flash far-ram far-flash reject-setix reject-car)))
