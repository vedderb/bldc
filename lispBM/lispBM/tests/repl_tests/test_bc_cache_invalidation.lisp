; The VM caches verified bytecode and returns to a caller at its saved
; return address without checks. In these cases the code, or the place
; of a bytecode object, changes behind a cache entry while the VM runs.
; The functions are given as format 8 bytecode (lbmc -d lists it) and
; are put together with list, so they are in RAM in every test run.

(hide-trapped-error)

; 1. A function overwrites the code its callers return to. The new code
;    is valid where the function is running, but the return address of
;    the callers is now in the middle of an instruction: returning there
;    is an error, the callers are not resumed at that address.
;
;    (defun f (n buf)
;      (if (= n 0) (progn (bufset-u32 buf 33 101057297) 0)
;          (+ 1 (f (- n 1) buf))))
;
;    The write replaces CALL_GLOBAL f, ADD (the return address) at the
;    end of f with POP, POP, PUSH_I8 17.
(define f-code [8 2 2 0 8 0 30 0 92 0 0 13 0 16 1 3 33 4 1 51 0 3 6 3 0 55 3 1 85 0 1 16 1 51 2 2 64 55])
(define f (list 'bytecode f-code [| bufset-u32 101057297 f |] 0))
(define r1 (trap (f 3 f-code)))
(define r2 (trap (f 3 f-code)))  ; runs the new code

; 2. GC frees a bytecode object and another one is made in the same cell
;    while the VM runs: it is not run as the one that was there before.
;
;    (defun mk (code) (cons 'bytecode (cons code nil)))
;    (defun drv (n ca cb)
;      (let ((bad 0))
;        (progn
;          (looprange i 0 n
;            (progn
;              (if (= ((mk ca)) 1) nil (setq bad (+ bad 1)))
;              (gc)
;              (if (= ((mk cb)) 2) nil (setq bad (+ bad 1)))
;              (gc)))
;          bad)))
(define ca [8 0 0 0 1 0 3 0 3 1 55])  ; (fn () 1)
(define cb [8 0 0 0 1 0 3 0 3 2 55])  ; (fn () 2)
(define mk (list 'bytecode [8 1 1 0 3 0 8 0 4 0 16 0 1 78 78 55] [| bytecode |] 0))
(define drv (list 'bytecode [8 3 5 0 6 0 64 0 107 3 0 107 4 0 96 4 0 50 0 16 1 51 0 1 53 0 3 1 69 75 33 4 0 81 3 3 1 48 1 0 6 16 2 51 0 1 53 0 3 2 69 75 33 4 0 81 3 3 1 48 1 0 6 108 4 1 0 206 255 16 3 55] [| mk gc |] 0))
(define r3 (drv 50 ca cb))

; 3. (bufcreate dm n) compacts the defrag memory to make room and moves
;    the code of the function that is running.
;
;    (defun g (dm a b) (progn (bufcreate dm 400) (+ (* a 10) b)))
(define g-src [8 3 3 0 2 0 15 0 16 0 4 1 48 0 2 6 86 1 10 16 2 64 55])
(define dm (dm-create 512))
(define filler (bufcreate dm 64))
(define g-code (bufcreate dm 64))
(bufcpy g-code 0 g-src 0 (buflen g-src))
(define g (list 'bytecode g-code [| bufcreate 400 |] 0))
; With filler gone there is room for 400 bytes only when g-code is moved.
(setq filler nil)
(gc)
(define r4 (trap (g dm 4 2)))

(if (and (eq r1 '(exit-error eval_error))
         (eq r2 '(exit-ok 17))
         (= r3 0)
         (eq r4 '(exit-ok 42)))
    (print "SUCCESS")
    (print "FAILURE"))
