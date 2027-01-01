; Dynamically loading a symbol (here defmacro and defun, used for the
; first time in this program) reads its definition with a reader of its
; own. That reader must not turn off the constant mode of the enclosing
; @const-start block, so the defined values end up in the constant heap.
;
; The defmacro comes first and r1 is not a function, so that the test
; also holds when run_compiled_tests.sh --const wraps each compiled
; function in a @const-start block of its own.

@const-start

(defmacro m1 (x) `(+ ,x 2))

(defun d1 (x) (+ x 1))

(define v1 (lambda (x) (+ x 3)))

@const-end

(define r1 (list 1 2))

(if (and (constant? m1)
         (constant? d1)
         (constant? v1)
         (not (constant? r1))
         (= (m1 1) 3)
         (= (d1 1) 2)
         (= (v1 1) 4))
    (print "SUCCESS")
    (print "FAILURE"))
