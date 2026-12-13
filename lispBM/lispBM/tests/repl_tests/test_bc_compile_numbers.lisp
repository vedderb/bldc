; Compiled arithmetic and comparisons: i28 and f32 fast paths, i28
; wrap-around, mixed types through the fundamentals, NaN comparisons
; and constants of all number types. Each compiled function is checked
; against the interpreted original, one pair of arguments at a time.

(defun ar (a b) (list (+ a b) (- a b) (* a b)))
(defun cm (a b) (list (< a b) (> a b) (<= a b) (>= a b) (= a b)))
(defun br (a) (list (if (< a 2) 1 0) (if (> a 2) 1 0) (if (<= a 2) 1 0) (if (>= a 2) 1 0) (if (= a 2) 1 0)))
(defun consts () (list 1.5 0.000000000001 2u32 -3i64 4u64 5i32 6.25f64 \#a 300000))

(define ar-ref ar)
(define cm-ref cm)
(define br-ref br)
(define e-consts (consts))

(define ar (bc-compile ar))
(define cm (bc-compile cm))
(define br (bc-compile br))
(define consts (bc-compile consts))

(define nan (sqrt -1.0))
; NaN is not eq to itself, so it is only used where results are t/nil.
(define vals (list 1 2 -7 1.5 2.0 0.1 3u32 2.0f64 134217727))
(define cmp-vals (cons nan vals))

(define mismatches 0)
(defun miss () (setq mismatches (+ mismatches 1)))
(loopforeach a vals (loopforeach b vals (if (eq (ar a b) (ar-ref a b)) nil (miss))))
(loopforeach a cmp-vals (loopforeach b cmp-vals (if (eq (cm a b) (cm-ref a b)) nil (miss))))
(loopforeach a cmp-vals (if (eq (br a) (br-ref a)) nil (miss)))

(if (and (eq (type-of ar) 'type-bytecode) (eq (type-of cm) 'type-bytecode)
         (eq (type-of br) 'type-bytecode) (eq (type-of consts) 'type-bytecode)
         (= mismatches 0)
         (eq (consts) e-consts)
         (if (is-64bit)   ; i is 56 bits on 64-bit, 28 bits on 32-bit
             (eq (ar 36028797018963967 1) (list -36028797018963968 36028797018963966 36028797018963967))
             (eq (ar 134217727 1) (list -134217728 134217726 134217727)))
         (eq (cm nan 1) '(nil nil t t t)))     ; NaN compares as equal
    (print "SUCCESS")
    (print "FAILURE"))
