; Test that +, - and * compute in the promoted result type of all arguments,
; independent of argument order, and that float promotes correctly against
; 64 bit integers in all positions.

; Arithmetic happens in the result type, no overflow at intermediate types
(define order_test1 (eq (+ 200b 100b 1000) 1300))
(define order_test2 (eq (+ 1000 200b 100b) 1300))
(define order_test3 (eq (+ 4000000000u32 4000000000u32 1u64) 8000000001u64))
(define order_test4 (eq (+ 1u64 4000000000u32 4000000000u32) 8000000001u64))
(define order_test5 (eq (* 200b 200b 1) 40000))
(define order_test6 (eq (* 1 200b 200b) 40000))
(define order_test7 (eq (- 200b 100b 1000) -900))
(define order_test8 (eq (* -1 1u -1i64) 1i64))
(define order_test9 (eq (+ 10000000000u64 1.5f32 -2.0f64) 9999999999.5f64))

; Wrap around within a single type
(define wrap_test1 (eq (+ 200b 100b) 44b))
(define wrap_test2 (eq (- 0b 1b) 255b))
(define wrap_test3 (eq (+ 4000000000u32 4000000000u32) 3705032704u32))
(define wrap_test4 (eq (* 2147483647i32 2i32) -2i32))

; Float against 64 bit integers, float first and float second
(define flt_test1 (eq (- 1.5f32 1i64) 0.5f32))
(define flt_test2 (eq (- 1i64 1.5f32) -0.5f32))
(define flt_test3 (eq (- 1.5f32 1u64) 0.5f32))
(define flt_test4 (eq (/ 3.0f32 2i64) 1.5f32))
(define flt_test5 (eq (/ 3i64 2.0f32) 1.5f32))
(define flt_test6 (eq (mod 3.5f32 2i64) 1.5f32))
(define flt_test7 (eq (* 1.5f32 2i64) 3.0f32))
(define flt_test8 (eq (+ 1.5f32 1u64) 2.5f32))
(define flt_test9 (eq (type-of (- 1.5f32 1i64)) 'type-float))
(define flt_test10 (eq (type-of (- 1.5f32 1i64 1.0f64)) 'type-double))

; Comparisons with float first against 64 bit integers
(define cmp_test1 (eq (= 1.5f32 1i64) nil))
(define cmp_test2 (eq (> 1.5f32 1u64) t))
(define cmp_test3 (eq (< -0.5f32 0i64) t))
(define cmp_test4 (eq (= 2.0f32 2i64) t))

; Zero and one argument forms
(define arity_test1 (eq (+) 0b))
(define arity_test2 (eq (-) 0b))
(define arity_test3 (eq (*) 1b))
(define arity_test4 (eq (+ 5) 5))
(define arity_test5 (eq (- 5) -5))
(define arity_test6 (eq (* 5) 5))
(define arity_test7 (eq (- 1.5f32) -1.5f32))
(define arity_test8 (eq (- 5i64) -5i64))

; Type errors in any position
(define err '(exit-error type_error))
(define type_test1 (eq (trap (+ 1 2 'a)) err))
(define type_test2 (eq (trap (- 'a 1 2)) err))
(define type_test3 (eq (trap (* 1 "str" 2)) err))
(define type_test4 (eq (trap (- 'a)) err))

(if (and order_test1 order_test2 order_test3 order_test4 order_test5
         order_test6 order_test7 order_test8 order_test9
         wrap_test1 wrap_test2 wrap_test3 wrap_test4
         flt_test1 flt_test2 flt_test3 flt_test4 flt_test5
         flt_test6 flt_test7 flt_test8 flt_test9 flt_test10
         cmp_test1 cmp_test2 cmp_test3 cmp_test4
         arity_test1 arity_test2 arity_test3 arity_test4
         arity_test5 arity_test6 arity_test7 arity_test8
         type_test1 type_test2 type_test3 type_test4)
    (print "SUCCESS")
    (print "FAILURE"))
