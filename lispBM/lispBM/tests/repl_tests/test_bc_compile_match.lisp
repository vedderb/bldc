; bc-compile: match gives the same results as in the interpreter for literals,
; _, binders with guards, strings, numbers of other types, in and out of
; tail position, and no_match when no clause matches.

(defun mode (x) (match x (0 'eco) (1 'normal) (2 'sport) (_ { (+ 1 1) 'other })))
(defun size (x) (match x ((? n) (> n 5) 'big) ((? n) (list 'small n))))
(defun str (s) (match s ("abc" 1) (_ 2)))
(defun none (x) (match x (1 'a)))
(defun num (x) (match x (1 'int) (1.0 'float) (_ 'other)))
(defun non-tail (x) (list (match x (1 'one) (_ 'many)) 'end))
(defun shadow (n) { (var v (match 5 ((? n) (* n 2)))) (list n v) })

(defun run () (list (mode 0) (mode 2) (mode 7) (size 9) (size 2) (str "abc") (str "abd") (none 2)
                    (num 1) (num 1.0) (num 1u) (non-tail 1) (non-tail 2) (shadow 1)))

(define interpreted (run))

(define mode     (bc-compile mode))
(define size     (bc-compile size))
(define str      (bc-compile str))
(define none     (bc-compile none))
(define num      (bc-compile num))
(define non-tail (bc-compile non-tail))
(define shadow   (bc-compile shadow))

(define compiled
  (and (eq (type-of mode) 'type-bytecode) (eq (type-of size) 'type-bytecode) (eq (type-of str) 'type-bytecode)
       (eq (type-of none) 'type-bytecode) (eq (type-of num) 'type-bytecode) (eq (type-of non-tail) 'type-bytecode)
       (eq (type-of shadow) 'type-bytecode)))

(if (and compiled
         (eq interpreted '(eco sport other big (small 2) 1 2 no_match int float other (one end) (many end) (1 10)))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
