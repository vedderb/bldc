; repl-args: -M 131072
; Opaque immutable LBM_TYPE_BYTECODE and LBM_TYPE_CONT_STACK:
; construction, verification at creation, immutability, flatten/unflatten,
; move-to-flash (including defrag/cont rejection), continuation stack
; protection, and many-function scaling without cache collisions.

(hide-trapped-error)

; --- 1. Construction, type-of, print, identity, opacity, immutability ---

; (fn (x) (+ x k0)) -> LOAD_LOCAL 0, PUSH_CONST 0, ADD, RETURN
; The bytecode objects here are made with def: run_compiled_tests.sh --const
; puts each (define x (bytecode ...)) in a const block, so they would be in
; flash and not in RAM as the test expects.
(define src-code [8 1 1 0 2 0 6 0 16 0 4 0 64 55])
(define src-consts [| 10 |])
(def f1 (bytecode src-code src-consts))
(def f2 (bytecode src-code src-consts))

; Mutating source arrays after construction does not affect f1.
(bufset-u8 src-code 8 255)
(setix src-consts 0 999)

(define ok-basic
  (and (eq (type-of f1) 'type-bytecode)
       (not (constant? f1))
       (eq (to-str f1) "~BYTECODE~")
       (eq f1 f1)
       (not (eq f1 f2))
       (= (f1 5) 15)
       (= (f2 5) 15)
       (eq (trap (car f1)) '(exit-error type_error))
       (eq (trap (cdr f1)) '(exit-error type_error))
       (eq (ix f1 0) nil)
       (eq (trap (setix f1 0 1)) '(exit-error type_error))
       (eq (trap (bufset-u8 f1 0 0)) '(exit-error type_error))
       (eq (setcar f1 1) nil)
       (eq (setcdr f1 1) nil)
       (= (f1 7) 17)))

; Zero-constant bytecode: (fn () 42)
(define zero-code [8 0 0 0 1 0 3 0 3 42 55])
(def f0 (bytecode zero-code nil))
(define ok-zero
  (and (eq (type-of f0) 'type-bytecode)
       (= (f0) 42)))

; --- 2. Malformed bytecode rejected at creation ---

(define ok-malformed
  (and (eq (trap (bytecode [8 0 0] nil)) '(exit-error eval_error))                ; truncated header
       (eq (trap (bytecode [99 0 0 0 1 0 3 0 3 1 55] nil)) '(exit-error eval_error)) ; bad version
       (eq (trap (bytecode [8 2 1 0 1 0 3 0 3 1 55] nil)) '(exit-error eval_error))  ; nlocals < nparams
       (eq (trap (bytecode [8 0 0 0 1 0 0 0] nil)) '(exit-error eval_error))         ; empty code
       (eq (trap (bytecode [8 0 0 0 1 0 1 0 255] nil)) '(exit-error eval_error))     ; invalid opcode
       (eq (trap (bytecode [8 0 0 0 1 0 3 0 16 0 55] nil)) '(exit-error eval_error)) ; local OOB
       (eq (trap (bytecode [8 0 0 0 1 0 3 0 4 0 55] nil)) '(exit-error eval_error))  ; const OOB
       (eq (trap (bytecode [8 0 0 0 1 0 1 0 55] nil)) '(exit-error eval_error))      ; stack underflow on RETURN
       (eq (trap (bytecode [8 0 0 0 1 0 3 0 32 99 0] nil)) '(exit-error eval_error)) ; jump OOB
       (eq (trap (bytecode 123 nil)) '(exit-error type_error))                       ; bad code arg
       (eq (trap (bytecode zero-code 123)) '(exit-error type_error))                 ; bad consts arg
       (eq (trap (bytecode zero-code nil -1)) '(exit-error type_error))              ; negative offset
       (eq (trap (bytecode zero-code)) '(exit-error type_error))))                   ; wrong arity

; --- 3. Flatten / unflatten round-trip and untrusted flat-value rejection ---

(define f0-rt (unflatten (flatten f0)))
(define f1-rt (unflatten (flatten f1)))
; Bytecode with nested bytecode, list, float, and string in its constants
(define nested-code [8 1 1 0 3 0 10 0 4 0 16 0 53 1 4 1 78 55]) ; (cons (k0 x) k1)
(def fnested (bytecode nested-code (array f1 (list 1.5 "hi"))))
(define fnested-rt (unflatten (flatten fnested)))

; Untrusted unflatten must reject S_CONSTANT_REF (0x10) and S_BYTECODE_REF (0x11 0x01)
(define bad-const-ref [0x10 0 0 0 0 0 0 0 0])
(define bad-bc-ref    [0x11 0x01 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 11])
; Untrusted unflatten must reject malformed inline S_BYTECODE (invalid opcode 255)
(define bad-bc-inline [0x11 0x00 0 0 0 0 0 0 0 9 8 0 0 0 1 0 1 0 255])

(define ok-flatten
  (and (eq (type-of f0-rt) 'type-bytecode)
       (= (f0-rt) 42)
       (eq (type-of f1-rt) 'type-bytecode)
       (= (f1-rt 5) 15)
       (eq (type-of fnested-rt) 'type-bytecode)
       (eq (fnested-rt 5) (cons 15 (list 1.5 "hi")))
       (eq (unflatten bad-const-ref) nil)
       (eq (unflatten bad-bc-ref) nil)
       (eq (unflatten bad-bc-inline) nil)))

; --- 4. move-to-flash (RAM, borrowed flash code, nested consts, and rejections) ---

(define fm0 f0)
(define fm1 f1)
(define fmn fnested)
(move-to-flash fm0 fm1 fmn)

; Borrowed code from constant bytearray (offset slice)
(define const-blob [8 0 0 0 1 0 3 0 3 77 55])
(move-to-flash const-blob)
(def fborrow (bytecode const-blob nil 0))
(define fborrow-fl fborrow)
(move-to-flash fborrow-fl)

; move-to-flash must reject bytecode holding a defrag pool or defrag array
(define dm (dm-create 128))
(define dm-arr (bufcreate dm 16))
(def f-dm     (bytecode [8 0 0 0 1 0 3 0 4 0 55] (array dm)))
(def f-dm-arr (bytecode [8 0 0 0 1 0 3 0 4 0 55] (array dm-arr)))

(define ok-flash
  (and (constant? fm0) (eq (type-of fm0) 'type-bytecode) (= (fm0) 42)
       (constant? fm1) (eq (type-of fm1) 'type-bytecode) (= (fm1 5) 15)
       (constant? fmn) (eq (type-of fmn) 'type-bytecode) (eq (fmn 5) (cons 15 (list 1.5 "hi")))
       (not (constant? fborrow)) (= (fborrow) 77)
       (constant? fborrow-fl) (= (fborrow-fl) 77)
       ; Flattening a flash bytecode object and unflattening works
       (= ((unflatten (flatten fm1)) 8) 18)
       ; Reject defrag pool and defrag array in move-to-flash
       (eq (trap (move-to-flash f-dm)) '(exit-error eval_error))
       (eq (trap (move-to-flash f-dm-arr)) '(exit-error eval_error))
       (not (constant? f-dm))
       (not (constant? f-dm-arr))))

; --- 5. Opaque LBM_TYPE_CONT_STACK and stack-size check ---

(define saved-k nil)
(define main-id (self))

; Capture continuation on a 512-word stack inside compiled code
(defun cap-fn (x)
  (+ x (call-cc (fn (k) { (setq saved-k k) 10 }))))
(define cap-fn (bc-compile cap-fn))

(spawn 512 (fn () (send main-id (cap-fn 5))))
(define cap-r1 (recv ((? v) v)))

(define k-stack (cdr saved-k))
(define ok-cont-opaque
  (and (= cap-r1 15)
       (eq (type-of k-stack) 'type-cont-stack)
       (eq (to-str k-stack) "~CONTINUATION~")
       (eq (ix k-stack 0) nil)
       (eq (trap (setix k-stack 0 1)) '(exit-error type_error))
       (eq (trap (car k-stack)) '(exit-error type_error))
       (eq (car (trap (flatten saved-k))) 'exit-error)
       (eq (trap (move-to-flash saved-k)) '(exit-error eval_error))))

; Restoring a 512-word continuation on a 64-word stack must fail with out_of_stack
(spawn 64 (fn () (send main-id (trap (saved-k 20)))))
(define cap-small (recv ((? v) v)))

; Restoring on a 512-word stack succeeds and sends 5 + 20 = 25
(spawn 512 (fn () (saved-k 20)))
(define cap-same (recv ((? v) v)))

(define ok-cont-restore
  (and (eq cap-small '(exit-error out_of_stack))
       (= cap-same 25)))

; --- 6. Scaling past 8 functions (no chunk-cache thrashing) ---

; Build 32 distinct RAM bytecode functions (fn (x) (+ x i)) and call all 32 in a loop
(define fns-32
  (map (fn (i)
         (bytecode [8 1 1 0 2 0 6 0 16 0 4 0 64 55] (array i)))
       (range 32)))

(defun run-32 (arr n) {
  (var s 0)
  (var tmp (bufcreate 8))
  (loopfor r 0 (< r n) (+ r 1)
    (loopforeach f arr {
      (setq s (f s))
      (bufset-u8 tmp 0 (mod r 255))
    }))
  s
})
(define run-32 (bc-compile run-32))
(define r32 (run-32 fns-32 20))
; Each pass adds 0+1+...+31 = 496; 20 passes = 9920
(define ok-scale (= r32 9920))

(print (list ok-basic ok-zero ok-malformed ok-flatten ok-flash ok-cont-opaque ok-cont-restore ok-scale))

(if (and ok-basic ok-zero ok-malformed ok-flatten ok-flash ok-cont-opaque ok-cont-restore ok-scale)
    (print "SUCCESS")
    (print "FAILURE"))
