; bc-compile: a loop condition that sets the loop variable. When it leaves
; a symbol there, the step (+ i 1) fails before the body runs, as in the
; interpreted macro expansion: the body does not run once more first.

(define cnt 0)

(defun lf (n) (loopfor i 0 (progn (if (= i 3) (setq i 'a)) (< cnt n)) (+ i 1) (setq cnt (+ cnt 1))))
(defun lr (n) (looprange i 0 (progn (if (= i 3) (setq i 'a)) n) (setq cnt (+ cnt 1))))
(defun lnum (n) { (var acc 0) (loopfor i 0 (progn (setq i (+ i 1)) (< i n)) (+ i 2) (setq acc (+ acc i))) acc })

(defun run (f n) { (setq cnt 0) (list (trap (f n)) cnt) })

(define expected '(((exit-error type_error) 3) ((exit-error type_error) 3) 70))

(define interpreted (list (run lf 10) (run lr 10) (lnum 20)))

(define lf (bc-compile lf))
(define lr (bc-compile lr))
(define lnum (bc-compile lnum))

(define all-compiled
  (and (eq (type-of lf) 'type-bytecode) (eq (type-of lr) 'type-bytecode) (eq (type-of lnum) 'type-bytecode)))

(define got (list (run lf 10) (run lr 10) (lnum 20)))

(if (and all-compiled (eq interpreted expected) (eq got expected))
    (print "SUCCESS")
    (print "FAILURE"))
