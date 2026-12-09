; Compiled core loop macros, including break, give the same results
; as the interpreted macro expansions.

(defun lw (n) { (var acc 0) (loopwhile (> n 0) { (setq acc (+ acc n)) (setq n (- n 1)) }) acc })
(defun lr (n) { (var l nil) (looprange i 0 n (setq l (cons i l))) l })
(defun lf (n) { (var l nil) (loopfor i 0 (< i n) (+ i 2) (setq l (cons i l))) l })
(defun le (lst) { (var s 0) (loopforeach e lst (setq s (+ s e))) s })
(defun brk (lst) (loopforeach e lst (if (> e 5) (break (* e 10)) nil)))
(defun lval (n) (loopwhile (< n 10) (setq n (+ n 3))))
(defun lspecial (n) { (var acc 0) (loop ((i 0)) (< i n) { (setq acc (+ acc i)) (setq i (+ i 1)) }) acc })

(define expected (list (lw 100) (lr 5) (lf 9) (le '(1 2 3 4)) (brk '(1 7 9)) (brk '(1 2)) (lval 0) (lspecial 10)))

(define lw (bc-compile lw))
(define lr (bc-compile lr))
(define lf (bc-compile lf))
(define le (bc-compile le))
(define brk (bc-compile brk))
(define lval (bc-compile lval))
(define lspecial (bc-compile lspecial))

(define all-compiled
  (and (eq (car lw) 'bytecode) (eq (car lr) 'bytecode) (eq (car lf) 'bytecode)
       (eq (car le) 'bytecode) (eq (car brk) 'bytecode) (eq (car lval) 'bytecode)
       (eq (car lspecial) 'bytecode)))

(define got (list (lw 100) (lr 5) (lf 9) (le '(1 2 3 4)) (brk '(1 7 9)) (brk '(1 2)) (lval 0) (lspecial 10)))

(if (and all-compiled (eq got expected))
    (print "SUCCESS")
    (print "FAILURE"))
