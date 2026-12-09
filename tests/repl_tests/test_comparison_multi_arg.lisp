; Test multi-argument comparisons: expr1 is compared against all of expr2 ... exprN

(define err '(exit-error type_error))

; Less than (<)
(define lt_test1 (eq (< 1 5 3) t))
(define lt_test2 (eq (< 1 5 0) nil))
(define lt_test3 (eq (< 1 0 5) nil))
(define lt_test4 (eq (< 1 1 5) nil))
(define lt_test5 (eq (< 1 2 3 4 5 6) t))
(define lt_test6 (eq (< 1 2u 3i32 4u32 5i64 6u64 7.0f32 8.0f64) t))

; Greater than (>)
(define gt_test1 (eq (> 5 1 3) t))
(define gt_test2 (eq (> 5 1 9) nil))
(define gt_test3 (eq (> 5 9 1) nil))
(define gt_test4 (eq (> 5 5 1) nil))
(define gt_test5 (eq (> 9 1 2 3 4 5) t))
(define gt_test6 (eq (> 9.0f64 1 2u 3i32 4u32 5i64 6u64 7.0f32) t))

; Less than or equal (<=)
(define leq_test1 (eq (<= 1 5 3) t))
(define leq_test2 (eq (<= 1 1 3) t))
(define leq_test3 (eq (<= 1 5 0) nil))
(define leq_test4 (eq (<= 1 0 5) nil))
(define leq_test5 (eq (<= 1 1 1 1) t))

; Greater than or equal (>=)
(define geq_test1 (eq (>= 5 1 3) t))
(define geq_test2 (eq (>= 5 5 3) t))
(define geq_test3 (eq (>= 5 1 9) nil))
(define geq_test4 (eq (>= 5 9 1) nil))
(define geq_test5 (eq (>= 5 5 5 5) t))

; Too few arguments
(define arity_test1 (eq (trap (<)) err))
(define arity_test2 (eq (trap (< 1)) err))
(define arity_test3 (eq (trap (>)) err))
(define arity_test4 (eq (trap (> 1)) err))
(define arity_test5 (eq (trap (<=)) err))
(define arity_test6 (eq (trap (<= 1)) err))
(define arity_test7 (eq (trap (>=)) err))
(define arity_test8 (eq (trap (>= 1)) err))
(define arity_test9 (eq (trap (=)) err))
(define arity_test10 (eq (trap (= 1)) err))
(define arity_test11 (eq (trap (!=)) err))
(define arity_test12 (eq (trap (!= 1)) err))

; Quoted comparisons are still plain data
(define quote_test1 (eq (car '(=)) '=))
(define quote_test2 (eq (car '(< 1)) '<))
(define quote_test3 (eq '(!= 1) (list '!= 1)))

; Type errors in any position, also after the result is known
(define type_test1 (eq (trap (< 1 0 'a)) err))
(define type_test2 (eq (trap (> 1 9 'a)) err))
(define type_test3 (eq (trap (<= 1 0 'a)) err))
(define type_test4 (eq (trap (>= 1 9 'a)) err))
(define type_test5 (eq (trap (< 1 2 "str")) err))
(define type_test6 (eq (trap (< 'a 1 2)) err))

; Two argument comparisons agree with the legacy definitions
; (< a b) = (not (>= a b)) and (> a b) = (not (<= a b))
(define vals (list 0 1 -1 2 -100
                   0b 1b 255b
                   0u 1u 100u
                   0i32 -1i32 2i32
                   0u32 1u32 4000000000u32
                   0i64 -1i64 10000000000i64
                   0u64 1u64 10000000000u64
                   -0.5f32 0.0f32 1.5f32
                   -2.0f64 0.0f64 1.0f64))

(defun check-pair (a b)
  (and (eq (< a b) (not (>= a b)))
       (eq (> a b) (not (<= a b)))))

(defun check-row (a bs)
  (if (eq bs nil) t
    (if (check-pair a (car bs)) (check-row a (cdr bs)) nil)))

(defun check-all (as)
  (if (eq as nil) t
    (if (check-row (car as) vals) (check-all (cdr as)) nil)))

(define legacy_test1 (check-all vals))

(if (and lt_test1 lt_test2 lt_test3 lt_test4 lt_test5 lt_test6
         gt_test1 gt_test2 gt_test3 gt_test4 gt_test5 gt_test6
         leq_test1 leq_test2 leq_test3 leq_test4 leq_test5
         geq_test1 geq_test2 geq_test3 geq_test4 geq_test5
         arity_test1 arity_test2 arity_test3 arity_test4
         arity_test5 arity_test6 arity_test7 arity_test8
         arity_test9 arity_test10 arity_test11 arity_test12
         quote_test1 quote_test2 quote_test3
         type_test1 type_test2 type_test3 type_test4 type_test5 type_test6
         legacy_test1)
    (print "SUCCESS")
    (print "FAILURE"))
