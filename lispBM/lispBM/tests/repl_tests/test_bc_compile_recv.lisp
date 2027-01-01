; bc-compile: recv, recv-to and (eval env expr) give the same results as in
; the interpreter. recv must leave the messages that no clause matches in the
; mailbox, and the clause bodies see the locals of the function.

(defun r1 (k) (recv ((ev (? a) (? b)) (+ a b k)) ((stop) (list 'stopped k))))
(defun only-ev () (recv ((ev (? a) _) a)))
(defun rst () (recv ((m (? a) . (? r)) (list r a))))
(defun rto (k) (recv-to 0.01 ((x (? v)) (+ v k))))
(defun ev (x) (eval nil (list '+ x 1)))

(defun run ()
  (progn
    (send (self) '(stop))
    (send (self) '(ev 1 2))
    (var a (only-ev))
    (var b (r1 10))
    (send (self) '(m 1 2 3))
    (send (self) '(x 5))
    (list a b (rst) (rto 1) (rto 1) (ev 2))))

(define interpreted (run))

(define r1      (bc-compile r1))
(define only-ev (bc-compile only-ev))
(define rst     (bc-compile rst))
(define rto     (bc-compile rto))
(define ev      (bc-compile ev))

(if (and (eq (type-of r1) 'type-bytecode) (eq (type-of only-ev) 'type-bytecode) (eq (type-of rst) 'type-bytecode)
         (eq (type-of rto) 'type-bytecode) (eq (type-of ev) 'type-bytecode)
         (eq interpreted '(1 (stopped 10) ((2 3) 1) 6 timeout 3))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
